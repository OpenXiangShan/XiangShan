"""Exercise metadata phase orchestration offline, without creating a DUT.

Subordinate diagnostics are replaced with bounded phases; the real one-run
entrypoint must publish their witnesses and preserve all error boundaries.
"""
from types import SimpleNamespace

import pytest


_COMPONENTS = (
    ("test_ifu_exception_metadata_satp_without_fault_diagnostic", {"satp_flush"}),
    ("test_ifu_exception_metadata_vs_nonleaf_gpf_diagnostic", {"gpaddr", "vs_nonleaf_pte"}),
    ("test_ifu_exception_metadata_cross_page_fault_diagnostic", {"cross_page"}),
    ("test_ifu_exception_metadata_backend_fault_diagnostic", {"backend_exception"}),
)


def _orchestration(monkeypatch, failure=None):
    from tests.py.jiabowen import test_ifu_exception_metadata_v3_dut as diagnostic

    run_errors, monitor_errors, clears, disarms, events, calls = [], [], [], [], [], []
    phase_args = []
    env = SimpleNamespace(
        current_cycle=10,
        backend_model=SimpleNamespace(commit_ptr_flag=0, commit_ptr_value=7),
        get_errors=lambda: list(run_errors),
        _emit_event=lambda name, payload: events.append((name, payload)),
    )

    def clear():
        clears.append(env.current_cycle)
        monitor_errors.clear()

    env.monitor = SimpleNamespace(clear=clear, get_errors=lambda: list(monitor_errors))
    env.translation_oracle = SimpleNamespace(
        get_stats=lambda: {"error_count": 0},
        disarm=lambda: disarms.append(env.current_cycle),
    )
    for index, (name, components) in enumerate(_COMPONENTS):
        def phase(
            active_env, *args, index=index, name=name, components=components
        ):
            assert active_env is env
            calls.append(name)
            phase_args.append((name, args))
            if failure == "monitor-before-clear" and index == 0:
                monitor_errors.append("retained monitor violation")
            active_env.monitor.clear()
            if failure == "phase-error" and index == 1:
                raise RuntimeError("subordinate diagnostic failed")
            active_env.current_cycle += 5
            if failure == "run-error" and index == 1:
                run_errors.append("retained checker violation")
        phase.__name__ = name
        monkeypatch.setattr(diagnostic, name, phase)
    return diagnostic, env, SimpleNamespace(
        calls=calls, phase_args=phase_args, clears=clears, disarms=disarms,
        events=events, run_errors=run_errors, monitor_errors=monitor_errors,
    )


def test_one_run_metadata_orchestration_publishes_same_run_phase_evidence(monkeypatch):
    diagnostic, env, seen = _orchestration(monkeypatch)
    frontend_init_config = object()
    diagnostic.test_ifu_exception_metadata_all_components_one_run(
        env, monkeypatch, frontend_init_config
    )

    assert seen.calls == [name for name, _ in _COMPONENTS]
    assert seen.phase_args[2][1] == (frontend_init_config,)
    assert len(seen.clears) == len(seen.disarms) == 4
    starts = [payload["phase"] for name, payload in seen.events
              if name == "ifu.exception_metadata_phase_start"]
    assert starts == seen.calls
    checkpoints = [payload for name, payload in seen.events
                   if name == "ifu.exception_metadata_one_run_checkpoint"]
    checkpoint, = checkpoints
    assert checkpoint["same_dut"] is True
    assert [item["phase"] for item in checkpoint["phases"]] == seen.calls
    assert all(item["monitor_errors"] == item["translation_error_count"] == 0
               for item in checkpoint["phases"])


@pytest.mark.parametrize("failure", [
    "monitor-before-clear", "phase-error", "run-error",
])
def test_one_run_metadata_orchestration_never_clears_or_accepts_failed_phase(monkeypatch, failure):
    diagnostic, env, seen = _orchestration(monkeypatch, failure)
    with pytest.raises(RuntimeError if failure == "phase-error" else AssertionError):
        diagnostic.test_ifu_exception_metadata_all_components_one_run(
            env, monkeypatch, object()
        )
    assert not any(name == "ifu.exception_metadata_one_run_checkpoint" for name, _ in seen.events)
    if failure == "monitor-before-clear":
        assert seen.monitor_errors == ["retained monitor violation"]
        assert seen.clears == seen.disarms == []
    elif failure in {"phase-error", "run-error"}:
        assert len(seen.calls) == 2 and len(seen.disarms) == 1
        if failure == "run-error":
            assert seen.run_errors == ["retained checker violation"]
