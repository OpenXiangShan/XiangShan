"""Replayable randomized P03 checks with the H/M state fixed per TP ID."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from env.support.random_regression import read_seed
from tests.py.icache.common.prefetchpipe import LINE_BYTES, P03_TP_IDS, sample_dual_prefetchpipe_cycle
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    SameLineLoop,
    check_same_line_run,
    prepare_same_line_pattern,
    same_line_init_config,
    same_line_transaction,
    trained_same_line_loop,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase


_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")

pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize("pattern", tuple(P03_TP_IDS), ids=P03_TP_IDS.__getitem__)
@pytest.mark.parametrize("case_ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_prefetchpipe_p03_dual_block_same_line_single_single_random(env, pattern, case_ordinal, record_property):
    case = RandomDutCase(
        env,
        scenario_label=f"prefetchpipe-p03-{pattern.lower()}-dual-block-same-line-single-single",
        ordinal=case_ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0001),
    )
    base = CACHEABLE_BASE + LINE_BYTES * case.rng.randrange(53)
    offset0 = case.rng.randrange(0, 16, 2)
    offset1 = case.rng.randrange(32, 48, 2)
    end0 = case.rng.randrange(offset0 + 4, 28, 2)
    end1 = case.rng.randrange(offset1 + 4, 60, 2)
    loop = SameLineLoop(base, (offset0, offset1), (end0, end1))
    latency = case.rng.choice((96, 112, 128, 144))
    case.record({
        "tp_id": P03_TP_IDS[pattern], "pattern": pattern, "base": base,
        "offsets": loop.offsets, "ends": loop.ends, "miss_latency": latency,
    })
    seed = case.seed
    pairs = loop.pairs(exclude_last_line=pattern == "HH")
    tp_id = P03_TP_IDS[pattern]
    case.initialize(same_line_init_config(env.config, loop, seed))
    with case.capture(sample_dual_prefetchpipe_cycle) as training:
        case.wait_until(
            training, lambda samples: trained_same_line_loop(env, loop, samples),
            max_cycles=2048, label=f"{tp_id} seed {seed:#x} trained and resident SameLine loop",
        )
    with case.capture(sample_dual_prefetchpipe_cycle) as samples:
        masks = prepare_same_line_pattern(env, loop, pattern=pattern, seed=seed, miss_latency=latency)
        first_sample = len(samples)
        case.wait_until(
            samples, lambda current: same_line_transaction(current, pairs, first_sample=first_sample) is not None,
            max_cycles=1024, label=f"{tp_id} seed {seed:#x} completed SameLine pair",
        )
        evidence = check_same_line_run(
            env, samples, first_sample=first_sample, loop=loop, pairs=pairs, masks=masks, pattern=pattern,
        )
    case.assert_clean()
    record_property("icache_prefetchpipe", {**evidence, "seed": case.seed})
