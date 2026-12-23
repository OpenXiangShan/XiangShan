"""Replayable randomized P02 scenarios with a fixed H/M state per TP ID."""

from __future__ import annotations

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from env.support.random_regression import read_seed
from tests.py.icache.common.prefetchpipe import (
    P02_TP_IDS,
    check_single_block,
    completed_single_block,
    sample_prefetchpipe_cycle,
)
from tests.py.icache.directed_dut.support import (
    prepare_cross_line_residency,
    single_block_init_config,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_TARGET_PAGE = 0x80040000
_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")

pytestmark = [
    pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _random_p02_parameters(case: RandomDutCase, pattern: str) -> dict[str, int | str]:
    # Keep the 256-byte image and the two target lines in the same 4 KiB page.
    line = _TARGET_PAGE + case.rng.randrange(61) * 64
    # The template has a 32-bit instruction starting at byte 62, so its
    # second half is not an eligible entry PC.
    pc = line + case.rng.randrange(32, 64, 2)
    return {
        "tp_id": P02_TP_IDS[pattern],
        "pattern": pattern,
        "target_pc": pc,
        "start_bank": (pc >> 3) & 7,
        "set_parity": (line >> 6) & 1,
        "miss_latency": case.rng.choice((96, 112, 128, 144)),
    }


@pytest.mark.parametrize("pattern", tuple(P02_TP_IDS))
@pytest.mark.parametrize("case_ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_prefetchpipe_p02_single_block_cross_line_random(env, pattern: str, case_ordinal: int, record_property) -> None:
    case = RandomDutCase(
        env,
        scenario_label=f"prefetchpipe-p02-{pattern.lower()}-single-block-cross-line",
        ordinal=case_ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0001),
    )
    params = _random_p02_parameters(case, pattern)
    case.record(params)
    pc = int(params["target_pc"])
    tp_id = P02_TP_IDS[pattern]
    case.initialize(single_block_init_config(
        env.config, pc=pc, seed=case.seed, miss_latency=int(params["miss_latency"]), cross_line=True,
    ))
    masks = prepare_cross_line_residency(env, pc, pattern)

    with case.capture(sample_prefetchpipe_cycle) as samples:
        env.backend_model.inject_redirect(pc, "prefetchpipe-p02-random", delay_cycles=0)
        case.wait_until(
            samples,
            lambda current: completed_single_block(current, pc=pc, cross_line=True) is not None,
            max_cycles=1024,
            label=f"{tp_id} {pattern} seed {case.seed:#x} completed cross-line FDIP transaction",
        )
        evidence = check_single_block(
            samples, pc=pc, masks=masks, tp_id=tp_id,
            response_records=env.icache_agent.get_stats()["response_records"],
        )
    record_property("icache_prefetchpipe", {**evidence, "seed": case.seed})
    case.assert_clean()
