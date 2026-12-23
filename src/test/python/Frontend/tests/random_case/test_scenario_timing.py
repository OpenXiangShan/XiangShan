import pytest

from .scenario_timing import TimingPlan


@pytest.mark.parametrize("seed", [-1, 1 << 64])
def test_invalid_timing_seed_is_rejected(seed):
    with pytest.raises(ValueError):
        TimingPlan.from_seed(seed)
