"""Shared lifecycle helpers for directed Frontend DUT scenarios."""

from __future__ import annotations

from collections.abc import Callable, Iterator
from contextlib import contextmanager
from typing import Any, TypeVar

from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from tests.py.support.dut_support import run_until


Sample = TypeVar("Sample")


class DirectedDutCase:
    """Provide the common initialization, capture, wait, and clean-check flow."""

    def __init__(self, env: Any) -> None:
        self.env = env

    def initialize(self, init_config: FrontendInitConfig) -> Any:
        return initialize_frontend(self.env, init_config)

    @contextmanager
    def capture(self, sampler: Callable[[int, Any], Sample]) -> Iterator[list[Sample]]:
        samples: list[Sample] = []
        enabled = True

        def observe(cycle: int, active_env: Any) -> None:
            if enabled:
                samples.append(sampler(int(cycle), active_env))

        self.env.register_pre_drive_cycle_observer(observe)
        try:
            yield samples
        finally:
            enabled = False

    def wait_until(
        self,
        samples: list[Sample],
        predicate: Callable[[list[Sample]], bool],
        *,
        max_cycles: int,
        label: str,
    ) -> None:
        if run_until(
            self.env,
            lambda: predicate(samples),
            max_cycles=int(max_cycles),
        ):
            return

        raise AssertionError(
            {
                "reason": f"timeout while waiting for {label}",
                "cycle": int(self.env.current_cycle),
                "max_cycles": int(max_cycles),
                "last_samples": samples[-16:],
                "errors": self.env.get_errors(),
            }
        )

    def assert_clean(self) -> None:
        errors = self.env.get_errors()
        assert not errors, errors
