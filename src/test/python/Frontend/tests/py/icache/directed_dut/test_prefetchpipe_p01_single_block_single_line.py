"""Directed P01 hit and miss scenarios for one FDIP block in one cache line."""

from __future__ import annotations

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.common.prefetchpipe import (
    P01_TP_IDS,
    check_single_block,
    completed_single_block,
    sample_prefetchpipe_cycle,
)
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    resident_masks,
    single_block_init_config,
)


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"

pytestmark = [
    pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _run_p01(env, *, hit: bool, seed: int, record_property) -> None:
    case = DirectedDutCase(env)
    pc = CACHEABLE_BASE
    tp_id = P01_TP_IDS[hit]
    case.initialize(single_block_init_config(env.config, pc=pc, seed=seed, miss_latency=8 if hit else 64))
    if hit:
        env.icache_ecc_agent.wait_resident(pc, max_cycles=4096)
        env.step(8)
    masks = resident_masks(env, pc, 1)
    assert bool(masks[0]) == hit, {"tp_id": tp_id, "waymasks": masks}
    with case.capture(sample_prefetchpipe_cycle) as samples:
        case.wait_until(
            samples,
            lambda current: completed_single_block(current, pc=pc, cross_line=False) is not None,
            max_cycles=1024,
            label=f"{tp_id} completed single-line FDIP transaction",
        )
        evidence = check_single_block(
            samples, pc=pc, masks=masks, tp_id=tp_id,
            response_records=env.icache_agent.get_stats()["response_records"],
        )
    record_property("icache_prefetchpipe", evidence)
    case.assert_clean()


def test_prefetchpipe_p01_h_single_block_single_line_cache_hit(env, record_property) -> None:
    _run_p01(env, hit=True, seed=0x501, record_property=record_property)


def test_prefetchpipe_p01_m_single_block_single_line_cache_miss(env, record_property) -> None:
    _run_p01(env, hit=False, seed=0x502, record_property=record_property)
