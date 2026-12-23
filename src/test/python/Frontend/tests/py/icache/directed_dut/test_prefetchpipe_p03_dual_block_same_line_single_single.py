"""Directed P03 checks for two single-line FDIP blocks sharing one line."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.common.prefetchpipe import LINE_BYTES, P03_TP_IDS, sample_dual_prefetchpipe_cycle
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    SameLineLoop,
    check_same_line_run,
    prepare_same_line_pattern,
    same_line_init_config,
    same_line_transaction,
    trained_same_line_loop,
)


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize("pattern", tuple(P03_TP_IDS), ids=P03_TP_IDS.__getitem__)
@pytest.mark.parametrize(
    "loop, overlap",
    [
        pytest.param(SameLineLoop(CACHEABLE_BASE), False, id="disjoint_banks"),
        pytest.param(
            SameLineLoop(CACHEABLE_BASE + LINE_BYTES, offsets=(8, 30), ends=(24, 56)),
            True,
            id="shared_bank",
        ),
    ],
)
def test_prefetchpipe_p03_dual_block_same_line_single_single(
    env, pattern: str, loop: SameLineLoop, overlap: bool, record_property,
) -> None:
    case = DirectedDutCase(env)
    seed, latency = 0x530, 128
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
        assert evidence["bank_ranges_overlap"] == overlap, evidence
    case.assert_clean()
    record_property("icache_prefetchpipe", evidence)
