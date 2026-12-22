"""Diagnostic reproducer for bug-610b8d3939 using an unmodified Frontend DUT."""

from __future__ import annotations

import json
import os
from pathlib import Path

import pytest

from env.core.transactions import ProgramImage
from env.model.golden_trace import GoldenTrace, TraceEntry
from env.runtime.artifact_provenance import file_sha256, load_frontend_build_manifest
from env.runtime.fixtures import run_artifact_path
from env.runtime.frontend_init import FrontendInitConfig
from env.runtime.pylib import frontend_build_root_path
from env.sequences import LoadProgramSequence
from tests.py.support.instructions import encode_jal_x0


_BASE = 0x80000000
_BPU = "Frontend_top.Frontend.inner_bpu."
_RAS = _BPU + "ras."
_STACK = _RAS + "RasStack."


def _program(rd: int, rs1: int, compressed: bool):
    """Outer call -> inner call -> swap -> inner return -> outer return.

    x6 holds the inner callee. x8 saves the outer link before the inner call.
    The inner call writes rs1; swap jumps through it and writes rd. The first
    return uses rd, then x1 is restored from x8 for the outer return.
    """
    outer, swap = _BASE + 0x100, _BASE + 0x300
    width = 2 if compressed else 4
    swap_instruction = 0x9282 if compressed else (rs1 << 15) | (rd << 7) | 0x67
    # (pc, instruction, size, kind, actual target), in architectural order.
    lap = [
        (_BASE, 0x00000317, 4, "normal", None),  # auipc x6,0
        (_BASE + 4, 0x30030313, 4, "normal", None),  # addi x6,x6,0x300
        (_BASE + 8, encode_jal_x0(outer - (_BASE + 8)) | (1 << 7), 4, "call", outer),
        (outer, 0x00008413, 4, "normal", None),  # addi x8,x1,0
        (outer + 4, (6 << 15) | (rs1 << 7) | 0x67, 4, "call", swap),
        (swap, swap_instruction, width, "jump_indirect", outer + 8),
        (outer + 8, (rd << 15) | 0x67, 4, "ret", swap + width),
        (swap + width, 0x00040093, 4, "normal", None),  # addi x1,x8,0
        (swap + width + 4, 0x00008067, 4, "ret", _BASE + 12),
        (_BASE + 12, encode_jal_x0(-12), 4, "jump", _BASE),
    ]
    payload = bytearray(b"\x01\x00" * 512)
    for pc, instruction, size, _, _ in lap:
        offset = pc - _BASE
        payload[offset:offset + size] = instruction.to_bytes(size, "little")
    entries = [TraceEntry(index, pc, instruction, size, kind, target is not None, target)
               for index, (pc, instruction, size, kind, target)
               in enumerate(lap * 512)]
    return bytes(payload), GoldenTrace(entries), lap


@pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires real DUT")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
@pytest.mark.parametrize("rd,rs1,compressed", [(1, 5, False), (5, 1, False), (1, 5, True)],
                         ids=["jalr_x1_x5", "jalr_x5_x1", "c_jalr_x5"])
def test_ras_coroutine_swap(env, rd, rs1, compressed):
    payload, trace, lap = _program(rd, rs1, compressed)
    root = run_artifact_path(frontend_build_root_path() / "artifacts")
    root.mkdir(parents=True, exist_ok=True)
    case = "c_jalr_x5" if compressed else f"jalr_x{rd}_x{rs1}"
    binary = root / f"{case}.bin"
    binary.write_bytes(payload)
    env.dut.SetCoverage(str(root / f"{case}.coverage.dat"))
    LoadProgramSequence(image=ProgramImage(payload=payload, base_addr=_BASE), step_cycles=0).run(env)
    env.icache_agent.configure(hit_latency=1, miss_latency=8, miss_rate=0.0, seed=610)
    env.initialize(reset_vector=_BASE, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(_BASE)
    env.backend_model.set_golden_trace(trace)

    end_to_instruction = {pc + size - 2: (pc, instruction, size) for pc, instruction, size, _, _ in lap}
    swap_pc = _BASE + 0x300
    first_return_pc = _BASE + 0x108
    new_top = swap_pc + (2 if compressed else 4)
    samples, predictions, transitions = [], [], []
    pins = {}
    signal_names = set(env.dut.GetInternalSignalList())

    def read(path):
        if path not in pins:
            parent, leaf = path.rsplit(".", 1)
            alias = parent + ".__Vtogcov__" + leaf
            selected = next((name for name in (path, alias) if name in signal_names), None)
            assert selected is not None, f"missing diagnostic signal: {path}"
            pins[path] = env.dut.GetInternalSignal(selected)
        return int(pins[path].value)

    def observe(cycle, _env):
        sample = {
            "cycle": cycle,
            "top": read(_STACK + "timingTop_retAddr_addr") << 1,
            "push": read(_STACK + "io_spec_pushValid"),
            "pop": read(_STACK + "io_spec_popValid"),
            "fire": read(_STACK + "io_spec_fire"),
            "enable": read(_RAS + "io_enable"),
            "near_overflow": read(_STACK + "specNearOverflowed"),
            "redirect": read(_STACK + "io_redirect_valid"),
            "ssp": read(_STACK + "ssp"),
            "sctr": read(_STACK + "sctr"),
        }
        samples.append(sample)
        if len(samples) > 1 and samples[-2].get("swap"):
            transitions.append({"before": samples[-2], "after": sample})
        if not read(_BPU + "s3_valid") or not read(_BPU + "s3_taken"):
            return
        start = read(_BPU + "s3_startPc_dup_2_addr") << 1
        end = (start & ~0x1F) + (read(_BPU + "s3_firstBlock_cfiPosition") << 1)
        location = end_to_instruction.get(end)
        if location is None:
            return
        pc, instruction, size = location
        prediction = {
            **sample, "pc": pc, "instruction": instruction, "width": size,
            "action": read(_BPU + "s3_firstBlock_attribute_rasAction"),
            "target": read(_BPU + "s3_firstBlock_target_addr") << 1,
            "ftq": [read(_BPU + "s3_ftqPtr_flag"), read(_BPU + "s3_ftqPtr_value")],
            "cursor": trace.cursor,
        }
        predictions.append(prediction)
        if pc == swap_pc and prediction["action"] == 3 and sample["fire"]:
            sample["swap"] = True

    env.register_cycle_observer(observe)
    try:
        for _ in range(2000):
            env.step(1)
            swaps = [p for p in predictions if p["pc"] == swap_pc and p["action"] == 3]
            returns = [p for p in predictions if p["pc"] == first_return_pc and p["action"] == 1]
            if trace.cursor >= 100 and len(swaps) >= 3 and len(returns) >= 3 and transitions:
                break
    finally:
        sim = os.getenv("TB_FRONTEND_SIM", "verilator")
        evidence = {
            "bug": "bug-610b8d3939", "case": case,
            "diagnostic_only": True, "canonical_promotion": False,
            "provenance": load_frontend_build_manifest(frontend_build_root_path(), simulator=sim),
            "test_sha256": file_sha256(Path(__file__)), "binary_sha256": file_sha256(binary),
            "program": [dict(pc=pc, instruction=instruction, size=size, kind=kind, target=target)
                        for pc, instruction, size, kind, target in lap],
            "expected_swap_top": new_top, "cursor": trace.cursor,
            "predictions": predictions, "swap_transitions": transitions,
            "monitor_errors": env.monitor.get_errors(), "environment_errors": env.get_errors(),
        }
        (root / f"{case}.evidence.json").write_text(json.dumps(evidence, indent=2) + "\n", encoding="utf-8")
        (root / f"{case}.cycles.jsonl").write_text(
            "".join(json.dumps(sample) + "\n" for sample in samples), encoding="utf-8")

    assert trace.cursor >= 100, f"architectural path did not progress: cursor={trace.cursor}"
    assert not env.monitor.get_errors() and not env.get_errors()
    qualified = [t for t in transitions
                 if t["before"]["enable"] and not t["before"]["near_overflow"]
                 and not t["before"]["redirect"] and not t["after"]["redirect"]]
    assert qualified, "no swap observed outside redirect/overflow protection"
    if all(t["before"]["push"] == 0 and t["before"]["pop"] == 0 for t in qualified):
        pytest.xfail("RAS coroutine PopAndPush is not implemented (bug-610b8d3939)")
    bad_controls = [t for t in qualified if not (t["before"]["push"] and t["before"]["pop"])]
    bad_top = [t for t in qualified if t["after"]["top"] != new_top]
    bad_returns = [p for p in predictions if p["pc"] == first_return_pc and p["action"] == 1
                   and p["enable"] and not p["near_overflow"] and not p["redirect"]
                   and p["target"] != new_top]
    assert not (bad_controls or bad_top or bad_returns), {
        "signature": "RAS_COROUTINE_SWAP", "case": case,
        "expected_top": hex(new_top), "bad_controls": bad_controls[:2],
        "bad_top": bad_top[:2], "bad_returns": bad_returns[:2],
        "evidence": str(root / f"{case}.evidence.json"),
    }
