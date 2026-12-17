from __future__ import annotations

import os

import pytest

from tests.py.support import uncache_scenarios as uncache

_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


@pytest.mark.funcov_bins("BIN-1104")
@pytest.mark.skipif(
    not _RUN_DUT,
    reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration",
)
def test_cross_8b_resend_redirect_completes_without_old_delivery(env):
    uncache._prepare_cross_beat_rvi_stream(env)
    env.uncache_agent.configure(latency=2, mmio_latency=96)
    uncache._initialize_mmio_fetch(env, reset_vector=uncache._CROSS_BEAT_PC)

    assert uncache._wait_for_request_addr(env, uncache._MMIO_BASE)
    assert uncache._wait_for_request_addr(env, uncache._MMIO_BASE + 8)
    assert (uncache._MMIO_BASE + 8) not in env.uncache_agent.get_stats().get(
        "response_addrs", []
    )

    recovery_pc = uncache._MMIO_BASE + 0x40
    uncache._force_redirect_to(env, recovery_pc)
    for _ in range(4000):
        stats = env.uncache_agent.get_stats()
        if uncache._MMIO_BASE + 8 in stats.get("response_addrs", []):
            break
        env.step(1)
    stats = env.uncache_agent.get_stats()
    assert (uncache._MMIO_BASE + 8) in stats.get("response_addrs", [])
    assert stats["denied_resp_count"] == stats["corrupt_resp_count"] == 0
    assert uncache._wait_for_observed_pc(env, recovery_pc, max_cycles=4000)
    assert not any(
        int(observation.pc) == uncache._CROSS_BEAT_PC
        for observation in env.monitor.observations
    )
    assert not env.monitor.get_errors()
