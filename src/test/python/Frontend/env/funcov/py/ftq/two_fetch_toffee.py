from __future__ import annotations

from .two_fetch_funcov import (
    TWO_FETCH_COVERPOINTS,
    TWO_FETCH_SAMPLER_BIN_KEYS,
    evaluate_two_fetch_coverage,
    reset_ftq_coverage_state,
)
from ...native_toffee import NativeDomainToffeeCoverage


class TwoFetchToffeeCoverage(NativeDomainToffeeCoverage):
    """Native Toffee CovGroup sampling for the FTQ two-fetch domain."""

    def __init__(self, runtime, *, sink=None) -> None:
        super().__init__(
            runtime,
            keys=TWO_FETCH_SAMPLER_BIN_KEYS,
            coverpoints=TWO_FETCH_COVERPOINTS,
            evaluate=evaluate_two_fetch_coverage,
            reset=reset_ftq_coverage_state,
            sink=sink,
        )

    def expected_ibuffer_tags(self, cycle: int) -> tuple[tuple[int, int], ...]:
        expected = getattr(self, "_two_fetch_expected_cfvec", None)
        if expected is None or expected["cycle"] != cycle:
            return ()
        return expected["tags"]


__all__ = ["TwoFetchToffeeCoverage"]
