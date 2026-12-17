"""WaitLastCommit compares evaluated native pins across the same rise."""
from types import SimpleNamespace

import pytest

from tests.py.jiabowen import test_ifu_owner_path_transition_v3_dut as case


_IFU = "Frontend_top.Frontend.inner_ifu."
_BACKEND = "Frontend_top.io_backend_backendEmpty"
_IBUFFER = "Frontend_top.Frontend.inner_ibuffer.io_empty"
_DELAYED = "Frontend_top.Frontend.inner_ifu_io_pipelineEmpty_REG"
_PIPELINE = _IFU + "uncacheUnit.io_pipelineEmpty"
_STATE = _IFU + "uncacheUnit.uncacheState"
_FLUSH = _IFU + "uncacheUnit.io_flush"
_FIRST = _IFU + "isFirstInstr"


class _Environment:
    def __init__(self):
        self.falling = []
        self.dut = SimpleNamespace(
            reset=SimpleNamespace(value=0),
            io_backend_backendEmpty=SimpleNamespace(value=1),
            StepFal=self.falling.append, GetInternalSignal=lambda path: self.lookup(self.dut, path),
        )
        self.signals = {
            _STATE: 1, _FIRST: 0, _FLUSH: 0, _PIPELINE: 0,
            _BACKEND: 0, _IBUFFER: 1, _DELAYED: 1,
        }
        self.functional_coverage = SimpleNamespace(
            _lookup_dut_signal=self.lookup, _try_read_dut_signal=self.stale,
        )
        self.deliveries, self.gates, self.after = case._capture_path_evidence(self, [])

    def lookup(self, _dut, path):
        if path in self.signals:
            return SimpleNamespace(value=self.signals[path])
        return None

    def stale(self, *_args):
        raise AssertionError("gate comparison must use live picker storage")

    def register_cycle_observer(self, _callback):
        pass

    def set_gate(self, *, backend=1, ibuffer=1, delayed=1):
        for path, value in zip(
            (_BACKEND, _IBUFFER, _DELAYED, _PIPELINE),
            (backend, ibuffer, delayed, backend & ibuffer & delayed),
        ):
            self.signals[path] = value

    def fall(self, cycle):
        assert len(self.falling) == 1
        self.falling[0](cycle)


def test_gate_compares_backing_pin_when_backend_has_queued_a_different_drive():
    env = _Environment()
    env.fall(4)
    env.after(4)
    gate = env.gates[-1]
    assert (gate["backend_empty"], gate["pipeline_empty"], gate["queued_backend_empty"]) == (0, 0, 1)
    assert gate["signal_paths"]["backend_empty"] == _BACKEND


@pytest.mark.parametrize("component", ["backend", "ibuffer", "delayed"])
def test_nonfirst_cannot_release_on_late_or_incomplete_gate(component):
    env = _Environment()
    env.set_gate(**{component: 0})
    env.fall(7)
    env.set_gate()
    env.signals[_STATE] = 2
    with pytest.raises(AssertionError):
        env.after(7)
    assert not env.gates


@pytest.mark.parametrize("first,backend", [(0, 1), (1, 0)])
def test_release_uses_the_falling_inputs_for_the_same_rise(first, backend):
    env = _Environment()
    env.set_gate(backend=backend)
    env.signals[_FIRST] = first
    env.fall(9)
    env.set_gate(backend=0)
    env.signals[_FIRST] = 0
    env.signals[_STATE] = 2
    env.after(9)
    release = env.gates[-1]
    assert release["wait_last_commit_released"]
    assert release["pipeline_empty"] == 0
    inputs = release["release_inputs"]
    assert inputs["sample_phase"] == "falling_before_rise"
    assert (inputs["first"], inputs["pipeline_empty"]) == (first, backend)


def test_flush_blocks_wait_release_even_when_all_empty():
    env = _Environment()
    env.set_gate()
    env.signals[_FLUSH] = 1
    env.fall(7)
    env.signals[_FLUSH] = 0
    env.signals[_STATE] = 2
    with pytest.raises(AssertionError):
        env.after(7)


@pytest.mark.parametrize("field", [_BACKEND, _PIPELINE, _DELAYED])
def test_missing_native_probe_fails_after_step(field):
    env = _Environment()
    del env.signals[field]
    env.fall(7)
    with pytest.raises(AssertionError):
        env.after(7)


def test_actual_gate_mismatch_fails_even_with_native_probes():
    env = _Environment()
    env.set_gate()
    env.signals[_PIPELINE] = 0
    env.fall(8)
    with pytest.raises(AssertionError):
        env.after(8)


def test_nonadjacent_sample_cannot_release():
    env = _Environment()
    env.set_gate()
    env.fall(8)
    env.signals[_STATE] = 2
    with pytest.raises(AssertionError, match="falling_cycle"):
        env.after(9)


def test_reset_and_idle_do_not_join_to_new_send_req():
    env = _Environment()
    env.set_gate()
    env.fall(6)
    env.after(6)
    env.dut.reset.value = 1
    env.fall(7)
    env.after(7)
    env.dut.reset.value = 0
    env.signals[_STATE] = 0
    env.fall(8)
    env.signals[_STATE] = 2
    env.after(8)
    assert "wait_last_commit_released" not in env.gates[-1]


def test_post_step_observer_reads_after_simulation_without_rescheduling_writes():
    events = []

    class Env:
        current_cycle = 0

        def step(self, cycles):
            self.current_cycle += cycles
            events.append(("step", cycles))

    observed = case._PostStepObserverEnv(Env(), lambda cycle: events.append(("observe", cycle)))
    observed.step(1)
    assert events == [("step", 1), ("observe", 1)]
    with pytest.raises(ValueError):
        observed.step(2)


def test_current_design_and_generated_rtl_bind_three_gate_qualifiers():
    import re
    from pathlib import Path

    root = Path(__file__).resolve().parents[7]
    frontend_scala = (root / "src/main/scala/xiangshan/frontend/Frontend.scala").read_text()
    ifu_scala = (root / "src/main/scala/xiangshan/frontend/ifu/Ifu.scala").read_text()
    frontend_rtl = (root / "build-frontend/rtl/Frontend.sv").read_text()
    ifu_rtl = (root / "build-frontend/rtl/Ifu.sv").read_text()
    assert re.search(
        r"ifu\.io\.pipelineEmpty\s*:=\s*ibuffer\.io\.empty\s*&&\s*RegNext\(ibuffer\.io\.empty\)"
        r"\s*&&\s*io\.backend\.backendEmpty", frontend_scala,
    )
    assert re.search(r"uncacheUnit\.io\.pipelineEmpty\s*:=\s*io\.pipelineEmpty", ifu_scala)
    assert re.search(
        r"\.io_pipelineEmpty\s*\(\s*_inner_ibuffer_io_empty\s*&\s*inner_ifu_io_pipelineEmpty_REG"
        r"\s*&\s*io_backend_backendEmpty\s*\)", frontend_rtl,
    )
    assert re.search(r"\.io_pipelineEmpty\s*\(\s*io_pipelineEmpty\s*\)", ifu_rtl)
