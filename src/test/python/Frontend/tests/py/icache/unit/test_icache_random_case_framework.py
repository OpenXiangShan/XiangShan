"""Unit and contract tests for randomized ICache DUT scenarios."""

from __future__ import annotations

import ast
from pathlib import Path

import pytest

from env.support.random_regression import scenario_test_context
from tests.py.icache.directed_dut.support import CACHEABLE_BASE
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.icache.random_dut.test_prefetchpipe_p01_single_block_single_line_random import (
    _random_p01_parameters,
)


class _CaseEnv:
    def __init__(self) -> None:
        self.current_cycle = 0
        self.errors = []
        self.observers = []

    def register_pre_drive_cycle_observer(self, observer) -> None:
        self.observers.append(observer)

    def step(self, cycles: int) -> None:
        for _ in range(int(cycles)):
            for observer in tuple(self.observers):
                observer(self.current_cycle, self)
            self.current_cycle += 1

    def get_errors(self) -> list[str]:
        return list(self.errors)


def _make_case(env: _CaseEnv, *, ordinal: int) -> RandomDutCase:
    return RandomDutCase(
        env,
        scenario_label="p01-h",
        ordinal=ordinal,
        base_seed=0x5A1C0001,
    )


def test_random_case_seed_and_generated_parameters_replay() -> None:
    with scenario_test_context("random-framework::replay"):
        first_case = _make_case(_CaseEnv(), ordinal=3)
        first_parameters = _random_p01_parameters(first_case, expected_hit=True)

    with scenario_test_context("random-framework::replay"):
        replay_case = _make_case(_CaseEnv(), ordinal=3)
        replay_parameters = _random_p01_parameters(replay_case, expected_hit=True)

    assert first_case.base_seed == replay_case.base_seed
    assert first_case.seed == replay_case.seed
    assert first_parameters == replay_parameters


def test_random_case_records_seed_ordinal_and_parameters() -> None:
    env = _CaseEnv()
    with scenario_test_context("random-framework::record"):
        case = _make_case(env, ordinal=5)
        record = case.record({"target_addr": 0x80040100, "expected_hit": True})

    assert record["scenario_label"] == "p01-h"
    assert record["base_seed"] == 0x5A1C0001
    assert record["seed"] == case.seed
    assert record["ordinal"] == 5
    assert record["parameters"] == {"target_addr": 0x80040100, "expected_hit": True}
    assert env.random_scenario_records == [record]


def test_random_case_reuses_bounded_capture_and_clean_checks() -> None:
    env = _CaseEnv()
    with scenario_test_context("random-framework::lifecycle"):
        case = _make_case(env, ordinal=0)
        with case.capture(lambda cycle, _active_env: int(cycle)) as samples:
            case.wait_until(
                samples,
                lambda current: len(current) == 2,
                max_cycles=2,
                label="two captured cycles",
            )
        case.assert_clean()

    assert samples == [0, 1]


@pytest.mark.parametrize("expected_hit", [True, False])
def test_random_p01_generator_keeps_the_single_block_single_line_shape(expected_hit: bool) -> None:
    observed_banks = set()
    observed_set_parities = set()
    with scenario_test_context("random-framework::p01-shape"):
        for ordinal in range(256):
            case = _make_case(_CaseEnv(), ordinal=ordinal)
            parameters = _random_p01_parameters(case, expected_hit=expected_hit)
            target_addr = int(parameters["target_addr"])
            line_offset = int(parameters["line_offset"])

            assert 0 <= line_offset <= (60 if expected_hit else 30) and line_offset % 2 == 0
            assert target_addr // 64 == int(parameters["line_index"]) + CACHEABLE_BASE // 64
            assert int(parameters["start_bank"]) == (target_addr >> 3) & 0x7
            assert int(parameters["vset"]) == (target_addr >> 6) & 0xFF
            assert parameters["expected_hit"] is expected_hit
            observed_banks.add(int(parameters["start_bank"]))
            observed_set_parities.add(int(parameters["set_parity"]))

    assert observed_banks == set(range(8 if expected_hit else 4))
    assert observed_set_parities == {0, 1}


def test_prefetchpipe_random_modules_use_the_random_case_framework() -> None:
    random_dut_dir = Path(__file__).resolve().parents[1] / "random_dut"
    test_modules = sorted(random_dut_dir.glob("test_prefetchpipe_*.py"))
    assert test_modules

    for path in test_modules:
        tree = ast.parse(path.read_text(encoding="utf-8"), filename=str(path))
        imports_framework = any(
            isinstance(node, ast.ImportFrom)
            and node.module == "tests.py.icache.random_dut.case_framework"
            and any(alias.name == "RandomDutCase" for alias in node.names)
            for node in ast.walk(tree)
        )
        constructs_framework = any(
            isinstance(node, ast.Call)
            and isinstance(node.func, ast.Name)
            and node.func.id == "RandomDutCase"
            for node in ast.walk(tree)
        )
        framework_methods = {
            node.func.attr
            for node in ast.walk(tree)
            if isinstance(node, ast.Call)
            and isinstance(node.func, ast.Attribute)
            and isinstance(node.func.value, ast.Name)
            and node.func.value.id == "case"
        }
        required_methods = {"record", "initialize", "capture", "wait_until", "assert_clean"}
        assert imports_framework and constructs_framework and required_methods <= framework_methods, {
            "test_module": str(path),
            "required_framework": "RandomDutCase",
            "missing_methods": sorted(required_methods - framework_methods),
        }
