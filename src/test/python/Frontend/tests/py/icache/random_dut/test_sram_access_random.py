"""Replayable Meta/Data SRAM reads through the real FTQ and ICache."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from env.support.random_regression import read_seed
from tests.py.icache.directed_dut.support import CACHEABLE_BASE, LINE_BYTES
from tests.py.icache.directed_dut.test_sram_access import SRAM_READ_LAYOUTS, SRAM_READ_POINTS, run_sram_read
from tests.py.icache.random_dut.case_framework import RandomDutCase


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]
_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")


@pytest.mark.parametrize("cross_line", SRAM_READ_LAYOUTS)
@pytest.mark.parametrize("case_ordinal", range(_COUNT), ids=lambda ordinal: f"n{ordinal}")
def test_sram_resident_read_random(env, cross_line, case_ordinal, record_property):
    case = RandomDutCase(
        env,
        scenario_label=f"sram-resident-{'cross-line' if cross_line else 'single-line'}",
        ordinal=case_ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A4D),
    )
    # Keep both the target lines and the backing program image in the same page.
    line = CACHEABLE_BASE + case.rng.randrange(2, 60) * LINE_BYTES
    offset = case.rng.randrange(32, 62, 2) if cross_line else case.rng.randrange(0, 32, 2)
    params = {
        "pc": line + offset,
        "cross_line": cross_line,
        "pattern": case.rng.randrange(32),
        "latency": case.rng.choice((8, 12, 16, 20)),
    }
    case.record({"tp_ids": SRAM_READ_POINTS[cross_line], **params})
    record_property("icache_sram", run_sram_read(case, seed=case.seed, **params))
