"""Exercise real ICache MSHR lifetimes while WFI blocks new acquires."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.support import require_sig
from tests.py.icache.directed_dut.support import (
    drive_soft_prefetch,
    make_cacheable_init_config,
)
from tests.py.support.dut_support import run_until
from tests.py.support import uncache_scenarios as uncache


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires real Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _observe_wfi(env):
    samples = []

    def capture(cycle, active):
        valid, issued = 0, 0
        for index in range(14):
            prefix = f"Frontend_top.Frontend.inner_icache.missUnit.allMshr_{index}."
            valid |= require_sig(active.dut, prefix + "valid") << index
            issued |= require_sig(active.dut, prefix + "issue") << index
        samples.append({
            "cycle": int(cycle),
            "reset": int(active.dut.reset.value),
            "req": require_sig(active.dut, "io_backend_wfi_wfiReq"),
            "delayed": require_sig(active.dut, "Frontend_top.Frontend._inner_wfiReq_delay_io_out"),
            "safe": require_sig(active.dut, "io_backend_wfi_wfiSafe"),
            "icache_safe": require_sig(active.dut, "Frontend_top.Frontend._inner_icache_io_wfi_wfiSafe"),
            "unissued": valid & ~issued,
            "issued": valid & issued,
            "a_valid": int(active.icache_if.a_valid.value),
            "redirect": require_sig(active.dut, "io_backend_toFtq_redirect_valid"),
        })

    env.register_pre_drive_cycle_observer(capture)
    return samples


@pytest.mark.parametrize("action", ["release", "redirect"])
def test_wfi_blocks_unissued_cacheable_and_prefetch_mshr(env, action):
    base = 0x8004_0000
    samples = _observe_wfi(env)
    env.icache_agent.set_a_ready(0)
    env.backend_model.set_wfi_req(1)
    initialize_frontend(env, make_cacheable_init_config(env.config, base, latency=32))
    drive_soft_prefetch(env, [base + 0x400, base + 0x800, base + 0xC00])
    assert run_until(
        env,
        lambda: samples and samples[-1]["delayed"] and samples[-1]["unissued"] >> 4,
        max_cycles=2000,
    ), samples[-16:]
    assert samples[-1]["a_valid"] == 0
    requests_before = env.icache_agent.req_count
    env.step(8)
    assert env.icache_agent.req_count == requests_before
    assert all(sample["a_valid"] == 0 for sample in samples[-8:])
    if action == "redirect":
        cursor = len(samples)
        uncache._force_redirect_to(env, base + 0x80)
        env.step(8)
        assert any(sample["delayed"] and sample["redirect"] for sample in samples[cursor:])
        assert env.icache_agent.req_count == requests_before
    env.icache_agent.set_a_ready(1)
    env.backend_model.set_wfi_req(0)
    assert run_until(env, lambda: env.icache_agent.req_count > requests_before, max_cycles=2000)
    assert run_until(env, lambda: bool(env.monitor.observations), max_cycles=2000)
    assert not env.get_errors()


def test_wfi_waits_for_multiple_issued_mshr_and_then_returns_safe(env):
    base = 0x8008_0000
    samples = _observe_wfi(env)
    initialize_frontend(env, make_cacheable_init_config(env.config, base, latency=128))
    drive_soft_prefetch(env, [base + 0x100, base + 0x200, base + 0x300])
    assert run_until(
        env, lambda: samples and samples[-1]["issued"].bit_count() >= 2, max_cycles=2000,
    ), samples[-16:]
    env.backend_model.set_wfi_req(1)
    assert run_until(
        env,
        lambda: samples[-1]["delayed"] and samples[-1]["issued"].bit_count() >= 2,
        max_cycles=16,
    ), samples[-16:]
    assert samples[-1]["icache_safe"] == samples[-1]["safe"] == 0
    assert run_until(
        env,
        lambda: samples[-1]["delayed"] and samples[-1]["issued"] == 0
        and samples[-1]["icache_safe"] == samples[-1]["safe"] == 1,
        max_cycles=2000,
    ), samples[-16:]
    env.backend_model.set_wfi_req(0)
    assert not env.get_errors()


def test_wfi_request_held_through_reset_returns_idle_safe(env):
    samples = _observe_wfi(env)
    # BackendAgent idles all its controls during reset. Hold this external WFI
    # input explicitly after its drive phase to exercise the reset condition.
    def hold_reset_wfi(cycle, active):
        if int(active.dut.reset.value):
            active.dut.io_backend_wfi_wfiReq.value = 1

    env.register_cycle_observer(hold_reset_wfi)
    env.backend_model.set_wfi_req(1)
    initialize_frontend(env, make_cacheable_init_config(env.config, 0x800C_0000, latency=16))
    assert any(sample["reset"] and sample["req"] for sample in samples)
    assert run_until(
        env, lambda: samples[-1]["delayed"] and samples[-1]["safe"], max_cycles=2000,
    ), samples[-16:]
    assert samples[-1]["a_valid"] == samples[-1]["issued"] == 0
    env.backend_model.set_wfi_req(0)
    assert run_until(env, lambda: bool(env.monitor.observations), max_cycles=2000)
    assert not env.get_errors()
