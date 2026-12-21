"""Unit and contract tests for the shared directed ICache DUT framework."""

from __future__ import annotations

import ast
from pathlib import Path

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.directed_dut import case_framework
from tests.py.icache.directed_dut.case_framework import DirectedDutCase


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


def test_initialize_delegates_to_frontend_initializer(monkeypatch) -> None:
    env = _CaseEnv()
    config = FrontendInitConfig()
    result = object()
    calls = []

    def initialize(active_env, active_config):
        calls.append((active_env, active_config))
        return result

    monkeypatch.setattr(case_framework, "initialize_frontend", initialize)

    assert DirectedDutCase(env).initialize(config) is result
    assert calls == [(env, config)]


def test_capture_records_samples_and_stops_after_context_exit() -> None:
    env = _CaseEnv()
    case = DirectedDutCase(env)

    with case.capture(lambda cycle, _active_env: int(cycle)) as samples:
        case.wait_until(
            samples,
            lambda current: len(current) == 3,
            max_cycles=3,
            label="three captured cycles",
        )
        assert samples == [0, 1, 2]

    env.step(2)
    assert samples == [0, 1, 2]


def test_wait_until_reports_timeout_context() -> None:
    env = _CaseEnv()
    case = DirectedDutCase(env)

    with pytest.raises(AssertionError) as raised:
        with case.capture(lambda cycle, _active_env: int(cycle)) as samples:
            case.wait_until(
                samples,
                lambda _current: False,
                max_cycles=2,
                label="unreachable condition",
            )

    assert raised.value.args[0] == {
        "reason": "timeout while waiting for unreachable condition",
        "cycle": 2,
        "max_cycles": 2,
        "last_samples": [0, 1],
        "errors": [],
    }


def test_assert_clean_preserves_environment_errors() -> None:
    env = _CaseEnv()
    env.errors.append("checker failure")

    with pytest.raises(AssertionError) as raised:
        DirectedDutCase(env).assert_clean()

    assert raised.value.args[0] == ["checker failure"]


def test_directed_dut_modules_use_the_shared_case_framework() -> None:
    directed_dut_dir = Path(__file__).resolve().parents[1] / "directed_dut"
    test_modules = sorted(directed_dut_dir.glob("test_*.py"))
    assert test_modules

    for path in test_modules:
        tree = ast.parse(path.read_text(encoding="utf-8"), filename=str(path))
        imports_framework = any(
            isinstance(node, ast.ImportFrom)
            and node.module == "tests.py.icache.directed_dut.case_framework"
            and any(alias.name == "DirectedDutCase" for alias in node.names)
            for node in ast.walk(tree)
        )
        constructs_framework = any(
            isinstance(node, ast.Call)
            and isinstance(node.func, ast.Name)
            and node.func.id == "DirectedDutCase"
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
        required_methods = {"initialize", "capture", "wait_until", "assert_clean"}
        assert imports_framework and constructs_framework and required_methods <= framework_methods, {
            "test_module": str(path),
            "required_framework": "DirectedDutCase",
            "missing_methods": sorted(required_methods - framework_methods),
        }
