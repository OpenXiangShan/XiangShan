from __future__ import annotations

import hashlib
import json
import os
from pathlib import Path

import pytest

from env.support import record_scenario, scenario_rng
from env.runtime.frontend_init import FrontendInitConfig
from env.funcov.py.ifu import mmio_nc_owner_funcov as owner_funcov
from env.support.signal_utils import read_first_signal
from tests.py.support.dut_support import _wait_for_resp_delta, read_dut_signal, run_until
from tests.py.support import uncache_scenarios as uncache
from tests.py.support.translation_faults import _capture_cfvec_deliveries
from tests.py.mmio.support import (
    capture_accepted_mmio_instructions,
    configure_random_mmio_latency,
    load_random_mmio_stream,
    make_single_beat_program,
)
from tests.py.uncache.support import prepare_sv39_cfi_stream

_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


_WAIT_LAST_COMMIT = 1
_SEND_REQ = 2


def _flow_snapshot(env, cache) -> dict[str, int]:
    def read(name):
        value = read_first_signal(env.dut, (name,), cache=cache)
        assert value is not None, {"missing_dut_signal": name}
        return value

    prefix = "Frontend_top.Frontend."
    pipeline_empty_signal = "inner_ifu.io_pipelineEmpty"
    if os.getenv("TB_FRONTEND_SIM", "verilator").strip().lower() == "vcs":
        pipeline_empty_signal = f"{prefix}inner_ifu.io_pipelineEmpty"
    ibuffer = f"{prefix}inner_ibuffer."
    enq_ptr = (
        read(f"{ibuffer}enqPtrDup_0_flag"),
        read(f"{ibuffer}enqPtrDup_0_value"),
    )
    deq_ptr = (
        read(f"{ibuffer}deqPtrVec_0_flag"),
        read(f"{ibuffer}deqPtrVec_0_value"),
    )
    return {
        "uncache_state": read(f"{prefix}inner_ifu.uncacheUnit.uncacheState"
        ),
        "pipeline_empty": read(pipeline_empty_signal),
        "ifu_stall": 1
        - read(f"{ibuffer}allowEnq"),
        "ibuffer_empty": int(
            enq_ptr == deq_ptr
            and read(f"{ibuffer}outputEntries_0_valid") == 0
        ),
        "backend_empty": read("io_backend_backendEmpty"),
        "backend_accept": read("io_backend_toIBuf_decodeCanAccept"
        ),
        "tl_a_valid": read("Frontend_top.auto_inner_instrUncache_client_out_a_valid"
        ),
    }


def _register_flow_snapshot_observer(env, enabled=lambda: True):
    snapshots: list[dict[str, int]] = []
    handles = {}

    def capture(cycle: int, active_env) -> None:
        if not enabled():
            return
        sample = _flow_snapshot(active_env, handles)
        sample["cycle"] = int(cycle)
        sample["cfvec_valid"] = int(
            any(int(signal.value) for signal in active_env.backend_cfvec_if.cfvec_valid)
        )
        snapshots.append(sample)

    env.register_cycle_observer(capture)
    return snapshots


def _prepare_random_flow_stream(env, scenario_label: str, *, initial_gate: str = "ibuffer"):
    base_seed, seed, rng = scenario_rng(scenario_label)
    rounds = []
    shapes = []
    for _ in range(rng.randint(32, 48)):
        if not shapes:
            shapes = [(gate, short, brief) for gate in ("ibuffer", "backend", "accept_fall")
                      for short in (False, True) for brief in (False, True)]
            rng.shuffle(shapes)
        gate, short, brief = shapes.pop()
        rounds.append({
            "gate": gate,
            "latency": (rng.randint(24, 48) if gate == "accept_fall" else
                        rng.randint(1, 8) if short else rng.randint(9, 24)),
            "hold_cycles": rng.randint(1, 16) if brief else rng.randint(48, 80),
            "instructions": rng.randint(64, 96),
            "stream_latency": rng.randint(1, 8),
        })
    first = next(index for index, parameters in enumerate(rounds) if parameters["gate"] == initial_gate)
    rounds[0], rounds[first] = rounds[first], rounds[0]
    payload, instructions = make_single_beat_program(
        rng, sum(parameters["instructions"] for parameters in rounds) + 1,
    )
    pc = load_random_mmio_stream(env, rng, bytes(payload))
    expected = [(pc + offset, instruction, is_rvc) for offset, instruction, is_rvc in instructions]
    record_scenario(
        env, scenario_label, base_seed=base_seed, seed=seed,
        parameters={
            "pc": pc, "initial_gate": initial_gate, "rounds": rounds, "expected": expected,
            "payload_sha256": hashlib.sha256(payload).hexdigest(),
            "expected_path": "mmio_commit_gate_stream",
        },
    )
    return expected, rounds


def _assert_flow_stream_delivery(env, expected, accepted):
    assert run_until(env, lambda: len(accepted) >= len(expected), max_cycles=2000)
    assert accepted == expected
    stats = env.uncache_agent.get_stats()
    assert int(stats["req_count"]) == int(stats["resp_count"]) == len(expected) >= 2049
    assert stats["request_addrs"] == [pc & ~7 for pc, _, _ in expected]
    assert stats["response_addrs"] == stats["request_addrs"]
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.funcov_bins("BIN-1022", "BIN-1028", "BIN-1029", "BIN-1031", "BIN-1046", "BIN-1047")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
@pytest.mark.parametrize("initial_gate", ("ibuffer", "backend", "accept_fall"))
def test_mmio_commit_gate_stream(env, initial_gate):
    """Mix commit gates and acceptance edges while checking every transaction."""
    scenario_label = f"gate/{initial_gate}"
    expected, rounds = _prepare_random_flow_stream(env, scenario_label, initial_gate=initial_gate)
    agent = env.uncache_agent
    default_empty = env.backend_model.backend_empty_for_dut
    backend_override = None
    env.backend_model.backend_empty_for_dut = lambda: (
        default_empty() if backend_override is None else int(backend_override)
    )
    sampling_gate = True
    snapshots = _register_flow_snapshot_observer(env, enabled=lambda: sampling_gate)
    response_samples = []

    def capture_response(cycle, active_env):
        if not sampling_gate:
            return
        dut = active_env.dut
        response_samples.append({
            "cycle": int(cycle),
            "resp_valid": owner_funcov._read_uncache(None, dut, "io_resp_valid"),
            "to_valid": owner_funcov._read_ifu(None, dut, "io_toIBuffer_valid"),
            "to_ready": owner_funcov._read_ifu(None, dut, "io_toIBuffer_ready"),
            "s2_req_uncache": owner_funcov._read_req_uncache(
                None, dut, valid_stem="s2_valid_valid", pmp_mmio_stem="s2_icacheMeta_0_pmpMmio",
                pbmt_stem="s2_icacheMeta_0_itlbPbmt",
            ),
            "s2_pmp_mmio": owner_funcov._read_ifu(None, dut, "s2_icacheMeta_0_pmpMmio"),
        })

    env.register_cycle_observer(capture_response)
    accepted = capture_accepted_mmio_instructions(env)
    results = []
    completed = False

    def select_gate(parameters):
        nonlocal backend_override
        backend_override = False if parameters["gate"] == "backend" else None
        env.backend_model.set_can_accept(int(parameters["gate"] != "ibuffer"))

    try:
        select_gate(rounds[0])
        agent.configure(latency=rounds[0]["latency"])
        uncache._initialize_mmio_fetch(env, reset_vector=expected[0][0])
        assert run_until(env, lambda: agent.req_count == 1, max_cycles=2000)
        cursor = 0
        for index, parameters in enumerate(rounds):
            context = {"round": index, "pc": expected[cursor][0], **parameters}
            request_count = cursor + 1
            assert agent.req_count == request_count, context
            start_cycle = env.current_cycle
            if parameters["gate"] == "accept_fall":
                assert snapshots[-1]["uncache_state"] != 0 and snapshots[-1]["cfvec_valid"] == 0, context
                edge_cursor = len(snapshots)
                env.backend_model.set_can_accept(0)
                assert run_until(
                    env,
                    lambda: any(
                        snapshots[position - 1]["backend_accept"] == 1
                        and snapshots[position]["backend_accept"] == 0
                        and snapshots[position]["cfvec_valid"] == snapshots[position]["tl_a_valid"] == 0
                        and snapshots[position]["uncache_state"] != 0
                        for position in range(edge_cursor, len(snapshots))
                    ), max_cycles=64,
                ), {**context, "snapshots": snapshots[-32:]}
                assert agent.req_count == request_count, context

            response_cursor = len(response_samples)
            assert run_until(env, lambda: agent.resp_count == request_count, max_cycles=512), context
            if parameters["gate"] != "backend":
                assert run_until(
                    env,
                    lambda: any(
                        sample["resp_valid"] == sample["to_valid"] == sample["to_ready"] == 1
                        and sample["s2_req_uncache"] == sample["s2_pmp_mmio"] == 1
                        for sample in response_samples[response_cursor:]
                    ), max_cycles=64,
                ), {**context, "snapshots": response_samples[-32:]}
            assert run_until(
                env,
                lambda: snapshots[-1]["uncache_state"] == _WAIT_LAST_COMMIT
                and (snapshots[-1]["backend_empty"] == 0 and snapshots[-1]["ibuffer_empty"] == 1
                     if parameters["gate"] == "backend"
                     else snapshots[-1]["ibuffer_empty"] == 0 and snapshots[-1]["cfvec_valid"] == 1),
                max_cycles=512,
            ), {**context, "snapshots": snapshots[-32:]}
            hold_cursor = len(snapshots)
            env.step(parameters["hold_cycles"])
            held = snapshots[hold_cursor:]
            assert len(held) == parameters["hold_cycles"], context
            assert all(
                sample["uncache_state"] == _WAIT_LAST_COMMIT and sample["tl_a_valid"] == 0
                and (sample["backend_empty"] == 0 and sample["ibuffer_empty"] == 1
                     if parameters["gate"] == "backend"
                     else sample["backend_accept"] == 0 and sample["ibuffer_empty"] == 0
                     and sample["cfvec_valid"] == 1)
                for sample in held
            ), {**context, "snapshots": held[-32:]}
            assert agent.req_count == request_count, context

            release_cycle = env.current_cycle
            if parameters["gate"] == "backend":
                backend_override = True
                assert run_until(
                    env,
                    lambda: snapshots[-1]["uncache_state"] == _WAIT_LAST_COMMIT
                    and snapshots[-1]["pipeline_empty"] == 1, max_cycles=512,
                ), {**context, "snapshots": snapshots[-32:]}
                assert run_until(
                    env,
                    lambda: snapshots[-1]["uncache_state"] == _SEND_REQ
                    and snapshots[-1]["pipeline_empty"] == 1
                    and snapshots[-1]["ifu_stall"] == snapshots[-1]["tl_a_valid"] == 0,
                    max_cycles=512,
                ), {**context, "snapshots": snapshots[-32:]}
            else:
                edge_cursor = len(snapshots)
                env.backend_model.set_can_accept(1)
                assert run_until(
                    env,
                    lambda: any(
                        snapshots[position - 1]["backend_accept"] == 0
                        and snapshots[position]["backend_accept"] == snapshots[position]["cfvec_valid"] == 1
                        for position in range(edge_cursor, len(snapshots))
                    ), max_cycles=512,
                ), {**context, "snapshots": snapshots[-32:]}
            assert agent.req_count == request_count, context
            backend_override = None
            sampling_gate = False
            agent.configure(latency=parameters["stream_latency"])
            cursor += parameters["instructions"]
            assert run_until(env, lambda: agent.req_count == cursor, max_cycles=parameters["instructions"] * 256), context
            sampling_gate = True
            if index + 1 < len(rounds):
                agent.configure(latency=rounds[index + 1]["latency"])
            assert run_until(env, lambda: agent.req_count == cursor + 1, max_cycles=2000), context
            results.append({**context, "start_cycle": start_cycle, "release_cycle": release_cycle,
                            "next_request_cycle": env.current_cycle})
            if index + 1 < len(rounds):
                select_gate(rounds[index + 1])
            if (index + 1) % 8 == 0:
                env.logger.info("MMIO gates: rounds=%d/%d checked_instructions=%d requests=%d",
                                index + 1, len(rounds), len(accepted), agent.req_count)

        agent.set_a_ready(0)
        backend_override = None
        env.backend_model.set_can_accept(1)
        assert run_until(env, lambda: agent.resp_count == len(expected), max_cycles=512)
        _assert_flow_stream_delivery(env, expected, accepted)
        completed = True
    finally:
        env.backend_model.backend_empty_for_dut = default_empty
        Path(env.waveform_path).with_suffix(".flow.json").write_text(json.dumps({
            "completed": completed, "random_scenarios": env.random_scenario_records,
            "completed_rounds": len(results), "planned_rounds": len(rounds), "rounds": results,
            "checked_instructions": len(accepted), "accepted": accepted,
            "uncache": agent.get_stats(), "errors": env.get_errors(),
        }, indent=2) + "\n", encoding="utf-8")


@pytest.mark.parametrize("tail_width", [2, 4], ids=["rvc", "rvi"])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_send_req_ibuffer_stall_suppresses_tl_a(env, tail_width):
    """Use a legal PBMT.NC request to hold SEND_REQ under IBuffer stall."""
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    latency = configure_random_mmio_latency(env, rng)
    expected, mapping = prepare_sv39_cfi_stream(env, rng, instr_count=4096)
    if tail_width == 4:
        for offset in range(uncache._FETCH_BLOCK_SIZE, 512, 4):
            env.memory.write_u32(mapping.paddr + offset, uncache._ADDI_X0_X0_0)
    hold_cycles = rng.randint(8, 24)
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "va": mapping.vaddr,
            "pa": mapping.paddr,
            "latency": latency,
            "hold_cycles": hold_cycles,
            "expected_path": "send_req_stall_suppresses_tl_a",
        },
    )
    snapshots = _register_flow_snapshot_observer(env)
    uncache._initialize_sv39_fetch(env, reset_vector=mapping.vaddr)
    uncache._configure_exec_attrs_16k(env, base_addr=mapping.paddr & ~0x3FFF)
    env.backend_model.set_can_accept(0)
    uncache._force_redirect_to(env, mapping.vaddr)

    assert run_until(
        env,
        lambda: bool(snapshots) and snapshots[-1]["uncache_state"] == _SEND_REQ
        and snapshots[-1]["ifu_stall"] == 1 and snapshots[-1]["tl_a_valid"] == 0,
        max_cycles=4000,
    ), {"snapshots": snapshots[-64:]}

    def ifu(name):
        return read_dut_signal(env, f"Frontend_top.Frontend.inner_ifu.{name}", required=True, wide=True)

    def stalled_owner():
        return (
            ifu("s2_fetchBlock_0_startVAddr_addr") << 1,
            ifu("s2_fetchBlock_0_ftqIdx_flag"),
            ifu("s2_fetchBlock_0_ftqIdx_value"),
        )

    owner = stalled_owner()
    assert uncache._FETCH_BLOCK_SIZE <= owner[0] - mapping.vaddr < 512, owner
    writebacks = []

    def observe_writeback(cycle, active_env):
        if ifu("io_toFtq_wbRedirect_valid") and not ifu("wbValid"):
            writebacks.append((
                ifu("io_toFtq_wbRedirect_bits_pc"),
                ifu("io_toFtq_wbRedirect_bits_ftqIdx_flag"),
                ifu("io_toFtq_wbRedirect_bits_ftqIdx_value"),
                ifu("io_toFtq_wbRedirect_bits_target"),
            ))

    env.register_cycle_observer(observe_writeback)
    accepted = _capture_cfvec_deliveries(env, accepted_only=True)
    request_count = env.uncache_agent.req_count
    hold_cursor = len(snapshots)
    for _ in range(hold_cycles):
        env.step(1)
        assert stalled_owner() == owner
        assert not ifu("io_toUncache_req_valid")
    assert not writebacks
    held = snapshots[hold_cursor:]
    assert len(held) == hold_cycles and all(
        sample["uncache_state"] == _SEND_REQ and sample["ifu_stall"] == 1
        and sample["tl_a_valid"] == sample["backend_accept"] == 0 for sample in held
    ), held
    assert env.uncache_agent.req_count == request_count
    assert not accepted, accepted
    release_cycle = int(env.current_cycle)
    env.backend_model.set_can_accept(1)
    assert uncache._wait_for_request_addr(env, mapping.paddr, max_cycles=6000)
    assert _wait_for_resp_delta(env, env.uncache_agent)
    assert uncache._wait_for_observed_pc(env, expected[0][0], max_cycles=12000)
    assert run_until(
        env, lambda: len(accepted) >= len(expected) or bool(env.get_errors()), max_cycles=12000,
    ), {"accepted": accepted, "errors": env.get_errors()}
    delivered = accepted[:len(expected)]
    assert [(item["pc"], item["instr"], item["is_rvc"]) for item in delivered] == expected, delivered
    assert all(item["cycle"] > release_cycle and not item["exception_bits"] for item in delivered), delivered
    # Older buffered instructions can drain before the blocked request even issues.
    assert run_until(env, lambda: any(item["pc"] == owner[0] for item in accepted), max_cycles=2000), owner
    matches = [item for item in accepted if item["pc"] == owner[0]]
    assert len(matches) == 1, matches
    result = matches[0]
    assert (result["ftq_flag"], result["ftq_value"]) == owner[1:], result
    assert result["is_rvc"] == (tail_width == 2) and not result["exception_bits"], result
    assert result["instr"] == uncache._ADDI_X0_X0_0, result
    assert [wb for wb in writebacks if wb[:3] == owner] == [(*owner, owner[0] + tail_width)], writebacks
    assert not env.monitor.get_errors()
    assert not env.get_errors()
    Path(env.waveform_path).with_suffix(".send-req-stall.json").write_text(json.dumps({
        "completed": True, "hold_cycles": hold_cycles, "held": held,
        "request_count_before_hold": request_count, "release_cycle": release_cycle,
        "stalled_delivery": result, "writebacks": writebacks,
        "checked_instructions": len(delivered), "accepted": delivered,
    }, indent=2) + "\n", encoding="utf-8")
