"""Shared framework for replayable randomized ICache DUT scenarios."""

from __future__ import annotations

from collections.abc import Callable
from typing import ContextManager
from typing import Any, TypeVar

from env.runtime.frontend_init import FrontendInitConfig
from env.support.random_regression import record_scenario, scenario_rng
from tests.py.icache.directed_dut.case_framework import DirectedDutCase


Sample = TypeVar("Sample")


class RandomDutCase:
    """Add deterministic generation and replay records to the shared DUT lifecycle."""

    def __init__(
        self,
        env: Any,
        *,
        scenario_label: str,
        ordinal: int,
        base_seed: int | None = None,
    ) -> None:
        self.env = env
        self.scenario_label = str(scenario_label)
        self.ordinal = int(ordinal)
        self.base_seed, self.seed, self.rng = scenario_rng(
            self.scenario_label,
            ordinal=self.ordinal,
            base_seed=base_seed,
        )
        self._dut_case = DirectedDutCase(env)

    def record(self, parameters: dict[str, Any]) -> dict[str, Any]:
        return record_scenario(
            self.env,
            self.scenario_label,
            base_seed=self.base_seed,
            seed=self.seed,
            ordinal=self.ordinal,
            parameters=parameters,
        )

    def initialize(self, init_config: FrontendInitConfig) -> Any:
        return self._dut_case.initialize(init_config)

    def capture(
        self, sampler: Callable[[int, Any], Sample]
    ) -> ContextManager[list[Sample]]:
        return self._dut_case.capture(sampler)

    def wait_until(
        self,
        samples: list[Sample],
        predicate: Callable[[list[Sample]], bool],
        *,
        max_cycles: int,
        label: str,
    ) -> None:
        self._dut_case.wait_until(
            samples,
            predicate,
            max_cycles=max_cycles,
            label=label,
        )

    def assert_clean(self) -> None:
        self._dut_case.assert_clean()
