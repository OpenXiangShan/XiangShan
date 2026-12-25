from __future__ import annotations

import os

import pytest

from Frontend_api import api_Frontend_inject_icache_ecc_ctrl
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from tests.py.icache.directed_dut.support import make_cacheable_init_config
from tests.py.support.dut_support import run_until
from tests.py.support.translation_faults import _capture_cfvec_deliveries


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_ICACHE_CONTROL_BASE = 0x38022080


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_full_frontend_icache_control_read_returns_reset_state(env) -> None:
    # The control node's synchronized reset releases after the top-level reset.
    env.step(4)
    env.icache_control_agent.request(
        opcode=4,
        address=_ICACHE_CONTROL_BASE,
        source=3,
    )
    for _ in range(64):
        env.step(1)
        if env.icache_control_agent.get_stats()["response_count"] == 1:
            break

    stats = env.icache_control_agent.get_stats()
    assert stats["accepted_request_count"] == 1
    assert stats["response_count"] == 1
    assert stats["outstanding"] is False
    response = stats["responses"][0]
    assert response["opcode"] == 1
    assert response["size"] == 3
    assert response["source"] == 3
    assert response["data"] & 1 == 1


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
@pytest.mark.parametrize("target", ["meta", "data"])
def test_public_ctrlunit_injection_poisons_resident_line(env, target) -> None:
    base = 0x80040000
    initialize_frontend(env, make_cacheable_init_config(env.config, base, latency=8))
    env.backend_model.set_can_accept(0)
    agent = env.icache_ecc_agent
    agent.wait_resident(base, max_cycles=4096)
    env.step(16)
    clean_meta = agent.read_resident_meta(base)
    clean_line = agent.read_resident_line(base)
    assert any(clean_line)

    with pytest.raises(RuntimeError, match="NotFound"):
        api_Frontend_inject_icache_ecc_ctrl(env, base + 0x4000, target=target)
    control = api_Frontend_inject_icache_ecc_ctrl(env, base, target=target)

    assert control == (0x21 if target == "meta" else 0x29)
    if target == "meta":
        tag = clean_meta >> 33
        assert agent.read_resident_meta(base) == (tag << 33) | (1 ^ (tag.bit_count() & 1))
        assert agent.read_resident_line(base) == clean_line
    else:
        assert agent.read_resident_meta(base) == clean_meta
        for bank in range(8):
            assert agent.read_resident_bank(base, bank=bank) == 0x2

    # Drop the prefetched clean copy without invalidating the poisoned line.
    env.backend_model.inject_redirect(base, "ctrl_redirect", delay_cycles=0)
    env.step(3)
    deliveries = _capture_cfvec_deliveries(env, accepted_only=True)
    env.backend_model.set_can_accept(1)
    assert run_until(env, lambda: bool(deliveries), max_cycles=2000), env.icache_agent.get_stats()
    first = deliveries[0]
    assert first["pc"] == base and not first["cross_page"], first
    assert first["exception_bits"] == (19,), first
    assert not env.get_errors()
