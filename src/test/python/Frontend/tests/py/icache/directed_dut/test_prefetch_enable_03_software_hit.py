"""ICache prefetch-enable software scenarios (directed_dut)."""

from __future__ import annotations

import os
from functools import partial

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    drive_soft_prefetch,
    make_pfen_init_config,
    pfen_check_query,
    pfen_matching,
    pfen_no_prefetch_miss,
    pfen_queries,
    pfen_target_records,
    pfen_wait,
    resident_masks,
    sample_pfen_cycle,
    stall_backend,
)


pytestmark = [
    pytest.mark.skipif(
        os.getenv("TB_ENABLE_DUT_TESTS") != "1",
        reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration",
    ),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize(
    "hit",
    [
        pytest.param(True, id="CCH-IC-PFEN-004", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-004")),
    ],
)
def test_prefetch_enable_03_software_hit(env, hit, record_property):
    case = DirectedDutCase(env)
    pc = CACHEABLE_BASE + 2 * LINE_BYTES
    seed = 0x5C0201
    latency = 56
    case.initialize(make_pfen_init_config(env, pc, seed=seed, latency=latency, enabled=True))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    with stall_backend(env, cycles=32):
        drive_soft_prefetch(env, (pc,))
        env.icache_ecc_agent.wait_resident(pc, max_cycles=512)
    with stall_backend(env, cycles=32), case.capture(partial(sample_pfen_cycle, line=pc & -LINE_BYTES, miss_unit=False)) as samples:
        SetIcachePrefetch(False).run(env)
        generation = env.current_cycle
        case.wait_until(samples, lambda rows: bool(
            rows and rows[-1] and rows[-1]["cycle"] > generation
            and not (rows[-1]["pf"]["pf_enable"] or rows[-1]["pf"]["s2_valid"])
        ), max_cycles=512, label="prefetch disabled and old S2 drained")
        start = samples[-1]["cycle"]
        mask = resident_masks(env, pc, 1)[0]
        assert mask
        assert not any(p.addr == pc & -LINE_BYTES for p in env.icache_agent.pending)
        request_count = len(pfen_target_records(case, pc, "request_records"))
        drive_soft_prefetch(env, (pc,))
        case.wait_until(samples, lambda rows: bool(pfen_queries(rows, pc, 1)),
                        max_cycles=512, label="target software request")
        accept, done, _ = pfen_check_query(case, samples, pc, 1, mask, start=start)
        following_pc = pc + LINE_BYTES
        drive_soft_prefetch(env, (following_pc,))
        pfen_wait(case, samples, lambda s: s in pfen_queries(samples, following_pc, 1), "following software request")
        pfen_check_query(case, samples, following_pc, 1, 0, start=done + 1)
        env.step(6)
        assert len([s for s in pfen_queries(samples, pc, 1) if s["cycle"] >= start]) == 1
        assert len(pfen_target_records(case, pc, "request_records")) == request_count
        assert not pfen_matching(samples, "main", lambda m: (
            m["ftq_valid"] and m["ftq_ready"] and m["req0_pc"] << 1 == pc
            or m["toifu_valid"] and m["toifu_ready"] and m["toifu_req0_pc"] << 1 == pc
        ))
        assert all(not s["pf"]["pf_enable"] for s in samples if s is not None and s["cycle"] >= start)
        pfen_no_prefetch_miss(samples, pc, start, env.current_cycle)
        assert resident_masks(env, pc, 1) == (mask,)
    case.assert_clean()
    evidence = {"pc": pc, "waymask": mask, "accept": accept, "query_done": done}
    record_property("icache_pfen", evidence)
