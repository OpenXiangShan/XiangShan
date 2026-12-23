"""Exercise the trained-NC native reader without a compiled DUT."""

from types import SimpleNamespace

import pytest

from tests.py.jiabowen.test_ifu_nc_dual_suppression_v3_dut import _read_native_paths


class Recorder:
    def __init__(self, values):
        self.env = SimpleNamespace(dut=object())
        self.values = values
        self.read_paths = []

    def _try_read_dut_signal(self, dut, path):
        del dut
        self.read_paths.append(path)
        return self.values.get(path)


_CASES = {
    "req_ready": (
        "Frontend_top.Frontend.inner_icache.__Vtogcov__io_toIfu_req_ready",
        "inner_icache.io_toIfu_req_ready",
    ),
    "s0_fire": (
        "Frontend_top.Frontend.inner_icache.mainPipe.s0_fire",
        "inner_icache.mainPipe.s0_fire",
    ),
    "s0_valid": (
        "Frontend_top.Frontend.inner_ifu.__Vtogcov__s0_fetchBlock_0_valid",
        "inner_ifu.s0_fetchBlock_0_valid",
    ),
}


def _shadow_path(original):
    return original if "__Vtogcov__" in original else original.replace(".mainPipe.", ".mainPipe.__Vtogcov__")


@pytest.mark.parametrize("case", _CASES)
def test_trained_nc_consumer_uses_2958_native_when_shadow_disagrees(case):
    original, native = _CASES[case]
    recorder = Recorder({native: 1, _shadow_path(original): 0})

    value, paths = _read_native_paths(recorder, (original,))
    assert value == 1
    assert paths == {native: 1}
    assert all("__Vtogcov__" not in path for path in recorder.read_paths)


@pytest.mark.parametrize("case", ("req_ready", "s0_fire"))
def test_trained_nc_consumer_never_accepts_shadow_only(case):
    original, _ = _CASES[case]
    with pytest.raises(AssertionError, match="missing_native_probe"):
        _read_native_paths(Recorder({_shadow_path(original): 1}), (original,))


def test_trained_nc_consumer_rejects_semantic_alias_disagreement():
    original, alias = _CASES["s0_fire"]
    values = {original: 1, alias: 1}
    assert _read_native_paths(Recorder(values), (original,)) == (1, values)
    with pytest.raises(AssertionError, match="native_alias_disagreement"):
        _read_native_paths(Recorder({original: 1, alias: 0}), (original,))
