"""Directed P02 scenarios for an FDIP block spanning two adjacent lines."""

from __future__ import annotations

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.common.prefetchpipe import (
    P02_TP_IDS,
    check_single_block,
    completed_single_block,
    sample_prefetchpipe_cycle,
)
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    prepare_cross_line_residency,
    single_block_init_config,
)


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_TARGET_PC = 0x80040420

pytestmark = [
    pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize("pattern", tuple(P02_TP_IDS))
def test_prefetchpipe_p02_single_block_cross_line(env, pattern: str, record_property) -> None:
    case = DirectedDutCase(env)
    pc = _TARGET_PC
    tp_id = P02_TP_IDS[pattern]
    case.initialize(single_block_init_config(env.config, pc=pc, seed=0x520, miss_latency=128, cross_line=True))
    masks = prepare_cross_line_residency(env, pc, pattern)

    with case.capture(sample_prefetchpipe_cycle) as samples:
        env.backend_model.inject_redirect(pc, "prefetchpipe-p02", delay_cycles=0)
        case.wait_until(
            samples,
            lambda current: completed_single_block(current, pc=pc, cross_line=True) is not None,
            max_cycles=1024,
            label=f"{tp_id} {pattern} completed cross-line FDIP transaction",
        )
        evidence = check_single_block(
            samples, pc=pc, masks=masks, tp_id=tp_id,
            response_records=env.icache_agent.get_stats()["response_records"],
        )
    record_property("icache_prefetchpipe", evidence)
    case.assert_clean()
