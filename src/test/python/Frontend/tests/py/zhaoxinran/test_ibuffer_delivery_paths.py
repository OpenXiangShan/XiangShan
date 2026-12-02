"""Fetch aligned RVC streams through an initially empty IBuffer."""

import os

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.support import require_sig
from tests.py.icache.directed_dut.support import make_program_init_config
from tests.py.support.dut_support import run_until


@pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires real Frontend DUT")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
@pytest.mark.parametrize("halfword_offset", range(4))
def test_ibuffer_empty_bypass_preserves_first_rvc_pc(env, halfword_offset):
    base = 0x8010_0000
    entry = base + 2 * halfword_offset
    inputs = []

    def observe(cycle, active):
        prefix = "Frontend_top.Frontend.inner_ibuffer."
        if require_sig(active.dut, prefix + "io_in_valid") and require_sig(active.dut, prefix + "io_in_ready"):
            inputs.append({
                "cycle": int(cycle),
                "empty": require_sig(active.dut, prefix + "io_empty"),
                "accept": int(active.backend_to_ibuf_if.decode_can_accept.value),
            })

    env.register_pre_drive_cycle_observer(observe)
    initialize_frontend(env, make_program_init_config(
        env.config,
        reset_vector=entry,
        images=(ProgramImage(b"\x01\x00" * 1024, base),),
        icache_parameters={"hit_latency": 1, "miss_latency": 8, "miss_rate": 0.0, "seed": 1},
    ))
    assert run_until(env, lambda: len(env.monitor.observations) >= 32, max_cycles=2000)
    assert inputs and inputs[0]["empty"] == inputs[0]["accept"] == 1
    delivered = env.monitor.observations[:32]
    assert [int(item.pc) for item in delivered] == [entry + 2 * index for index in range(32)]
    assert all(item.is_rvc and int(item.instr) == 0x13 for item in delivered)
    assert not env.get_errors()
