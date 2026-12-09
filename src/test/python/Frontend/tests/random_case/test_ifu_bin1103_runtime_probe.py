"""Offline controls for the BIN-1103 runtime observer pin picker."""
from __future__ import annotations

import pytest

from .ifu_bin1103 import RuntimeSignalPicker, RUNTIME_OBSERVER_PATHS


class InertPin:
    def __init__(self, value: int | None = 0):
        self.value = value


class InertDut:
    def __init__(self, signals: dict[str, InertPin]):
        self.signals = signals

    def GetInternalSignal(self, name):  # noqa: N802 - DUT API spelling
        return self.signals.get(name)


def observer_inventory():
    assert len(RUNTIME_OBSERVER_PATHS) == 16
    assert "Frontend_top.reset" in RUNTIME_OBSERVER_PATHS
    assert "Frontend_top.Frontend.inner_ifu.reset" not in RUNTIME_OBSERVER_PATHS
    return {name: InertPin(index & 1) for index, name in enumerate(RUNTIME_OBSERVER_PATHS)}


def test_preload_and_read_all_paths_through_top_reset_alias():
    signals = observer_inventory()
    signals.pop("Frontend_top.reset")
    signals["Frontend_top.Frontend.reset"] = InertPin(1)
    picker = RuntimeSignalPicker(InertDut(signals)).preload()
    assert set(RUNTIME_OBSERVER_PATHS).issubset(picker._pins)
    assert picker.read("Frontend_top.reset") == 1
    for name in RUNTIME_OBSERVER_PATHS:
        assert picker.read(name) in (0, 1)


def test_invalid_inner_ifu_reset_does_not_satisfy_top_reset_contract():
    signals = observer_inventory()
    signals.pop("Frontend_top.reset")
    signals["Frontend_top.Frontend.inner_ifu.reset"] = InertPin(1)
    with pytest.raises(AssertionError) as error:
        RuntimeSignalPicker(InertDut(signals)).preload()
    message = str(error.value)
    assert "missing_runtime_observer_signal" in message
    assert "Frontend_top.reset" in message


def test_missing_non_reset_observer_path_fails_before_collection():
    signals = observer_inventory()
    missing = "Frontend_top.Frontend.inner_ifu_io_pipelineEmpty_REG"
    signals.pop(missing)
    with pytest.raises(AssertionError, match="missing_runtime_observer_signal"):
        RuntimeSignalPicker(InertDut(signals)).preload()


def test_unreadable_pin_is_not_defaulted():
    signals = observer_inventory()
    signals["Frontend_top.reset"] = InertPin(None)
    picker = RuntimeSignalPicker(InertDut(signals)).preload()
    with pytest.raises(AssertionError, match="unreadable_runtime_observer_signal"):
        picker.read("Frontend_top.reset")
