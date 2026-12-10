"""Fetch aligned RVC streams through an initially empty IBuffer."""

import hashlib
import json
import os
from pathlib import Path

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.support import record_scenario, require_sig, scenario_rng
from env.support.rvc_decoder import expand_rvc
from tests.py.icache.directed_dut.support import make_program_init_config
from tests.py.support.dut_support import run_until
from tests.py.support.translation_faults import _capture_cfvec_deliveries


@pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires real Frontend DUT")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
def test_ibuffer_empty_bypass_preserves_first_rvc_pc(env, frontend_init_config):
    cases = [_run_ibuffer_empty_bypass_case(env, offset) for offset in range(4)]
    Path(env.waveform_path).with_suffix(".ibuffer-stream.json").write_text(json.dumps({
        "completed": len(cases) == 4,
        "checked_instructions": sum(case["checked_instructions"] for case in cases),
        "cases": cases,
        "random_scenarios": env.random_scenario_records,
        "errors": env.get_errors(),
    }, indent=2) + "\n", encoding="utf-8")


def _run_ibuffer_empty_bypass_case(env, halfword_offset: int) -> dict:
    scenario_key = f"zhaoxinran/ibuffer/empty-bypass/{halfword_offset}"
    base_seed, seed, rng = scenario_rng(scenario_key)
    base = rng.randrange(0x8010_0000, 0x8018_0000, 0x1_0000)
    entry = base + 2 * halfword_offset
    instruction_count = rng.randint(2048, 4096)
    instructions = [((rng.randint(0, 31) << 2) | (rng.randint(1, 31) << 7) | 1)
                    for _ in range(instruction_count + halfword_offset + 64)]
    payload = b"".join(instruction.to_bytes(2, "little") for instruction in instructions)
    expected = [expand_rvc(instruction) for instruction in instructions[halfword_offset:halfword_offset + instruction_count]]
    hit_latency = rng.randint(1, 4)
    miss_latency = rng.randint(5, 16)
    miss_rate = rng.choice((0.0, 0.5, 1.0))
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "halfword_offset": halfword_offset,
            "base": base,
            "entry": entry,
            "instruction_count": instruction_count,
            "instructions": instructions,
            "payload_sha256": hashlib.sha256(payload).hexdigest(),
            "hit_latency": hit_latency,
            "miss_latency": miss_latency,
            "miss_rate": miss_rate,
        },
    )
    inputs = []

    def observe(cycle, active):
        prefix = "inner_ibuffer."
        if require_sig(active.dut, prefix + "io_in_valid") and require_sig(active.dut, prefix + "io_in_ready"):
            inputs.append({
                "cycle": int(cycle),
                "empty": require_sig(active.dut, prefix + "io_empty"),
                "accept": int(active.backend_to_ibuf_if.decode_can_accept.value),
            })

    env.register_pre_drive_cycle_observer(observe)
    accepted = _capture_cfvec_deliveries(env, accepted_only=True)
    initialize_frontend(env, make_program_init_config(
        env.config,
        reset_vector=entry,
        images=(ProgramImage(payload, base),),
        icache_parameters={
            "hit_latency": hit_latency,
            "miss_latency": miss_latency,
            "miss_rate": miss_rate,
            "seed": seed,
        },
    ))
    env.monitor.clear()
    env.monitor.set_expected_pc(entry)
    assert run_until(env, lambda: len(accepted) >= instruction_count or bool(env.get_errors()), max_cycles=12000)
    assert inputs and inputs[0]["empty"] == inputs[0]["accept"] == 1
    delivered = accepted[:instruction_count]
    assert [item["pc"] for item in delivered] == [entry + 2 * index for index in range(instruction_count)]
    assert [item["instr"] for item in delivered] == expected
    assert all(item["is_rvc"] and not item["exception_bits"] for item in delivered)
    assert not env.get_errors()
    return {
        "halfword_offset": halfword_offset,
        "checked_instructions": len(delivered),
        "first_input": inputs[0],
    }
