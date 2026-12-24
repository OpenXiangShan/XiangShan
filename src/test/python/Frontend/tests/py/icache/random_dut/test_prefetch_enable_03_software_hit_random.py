"""ICache prefetch-enable software scenarios (random_dut)."""

from __future__ import annotations

import os
from functools import partial

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from env.support.random_regression import read_seed
from tests.py.icache.random_dut.case_framework import RandomDutCase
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

_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")


@pytest.mark.parametrize(
    "hit",
    [
        pytest.param(True, id="CCH-IC-PFEN-004", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-004")),
    ],
)
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_prefetch_enable_03_software_hit_random(env, hit, ordinal, record_property):
    case = RandomDutCase(
        env, scenario_label=f"pfen-software-{hit}", ordinal=ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0201),
    )
    pc = CACHEABLE_BASE + case.rng.randrange(1, 16) * LINE_BYTES
    latency = case.rng.choice((48, 56, 64))
    case.record(dict(pc=pc, latency=latency, hit=hit))
    seed = case.seed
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
    record_property("icache_pfen", {**evidence, "seed": case.seed})
