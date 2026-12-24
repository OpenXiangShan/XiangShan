"""ICache prefetch-enable fetch scenarios (random_dut)."""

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
    pfen_check_fetch,
    pfen_target_records,
    redirect_from_live_cfi,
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
    "mode",
    [
        pytest.param('hit', id="CCH-IC-PFEN-001", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-001")),
    ],
)
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_prefetch_enable_01_ftq_hit_random(env, mode, ordinal, record_property):
    case = RandomDutCase(
        env, scenario_label=f"pfen-fetch-{mode}", ordinal=ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0201),
    )
    pc = CACHEABLE_BASE + case.rng.randrange(1, 16) * LINE_BYTES
    case.record(dict(pc=pc))
    seed = case.seed
    case.initialize(make_pfen_init_config(env, pc, seed=seed, latency=8, enabled=True))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    with stall_backend(env, cycles=32):
        drive_soft_prefetch(env, (pc,))
        env.icache_ecc_agent.wait_resident(pc, max_cycles=512)
    data = env.memory.read_block(pc & -LINE_BYTES, LINE_BYTES)
    assert resident_masks(env, pc, 1)[0]
    with case.capture(partial(sample_pfen_cycle, line=pc & -LINE_BYTES, miss_unit=False)) as samples:
        SetIcachePrefetch(False).run(env)
        generation = env.current_cycle
        case.wait_until(samples, lambda rows: bool(
            rows and rows[-1] and rows[-1]["cycle"] > generation
            and not (rows[-1]["pf"]["pf_enable"] or rows[-1]["pf"]["s2_valid"])
        ), max_cycles=512, label="prefetch disabled and old S2 drained")
        start = samples[-1]["cycle"]
        mask = resident_masks(env, pc, 1)[0]
        assert mask and not any(p.addr == pc & -LINE_BYTES for p in env.icache_agent.pending)
        redirect_from_live_cfi(env, pc, "pfen-hit-target", source_pc=PARK_PC)
        case.wait_until(samples, lambda rows: any(
            row is not None and row["cycle"] >= start and row["main"]["ftq_valid"]
            and row["main"]["ftq_ready"] and row["main"]["req0_pc"] << 1 == pc for row in rows
        ), max_cycles=512, label="target MainPipe acceptance")
        evidence, misses = pfen_check_fetch(case, samples, pc, data, mask, start=start)
        assert not misses
        assert not any(r["cycle"] >= start for r in pfen_target_records(case, pc, "request_records"))
    case.assert_clean()
    evidence = {"pc": pc, "waymask": mask, **evidence}
    record_property("icache_pfen", {**evidence, "seed": case.seed})
