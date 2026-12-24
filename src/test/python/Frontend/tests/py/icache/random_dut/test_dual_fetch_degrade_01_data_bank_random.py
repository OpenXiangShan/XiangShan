"""Replayable legal address and response timing variations for Data bank conflicts."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from env.support.random_regression import read_seed
from tests.py.icache.directed_dut.support import CACHEABLE_BASE, LINE_BYTES
from tests.py.icache.directed_dut.test_dual_fetch_degrade_01_data_bank import bank_parameters, run_bank_case
from tests.py.icache.random_dut.case_framework import RandomDutCase


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]
_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")


@pytest.mark.parametrize("point", bank_parameters())
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_dual_fetch_degrade_data_bank_random(env, point, ordinal, record_property):
    case = RandomDutCase(
        env, scenario_label=point.node_id, ordinal=ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0xD301),
    )
    base = CACHEABLE_BASE + case.rng.randrange(1, 8) * LINE_BYTES
    latency = case.rng.choice((76, 88, 100))
    case.record(dict(base=base, latency=latency, windows=point.windows,
                     ways=point.ways, conflicts=point.conflicts))
    record_property("icache_degrade", run_bank_case(case, point, base=base, seed=case.seed, latency=latency))
