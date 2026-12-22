from __future__ import annotations

from types import SimpleNamespace

import pytest
from toffee.bundle import DummySignal

from env.checkers.fence_i_protocol_checker import FenceIProtocolChecker
from env.core.backend_model import BackendModel
from env.runtime.dut_factory import FakeDUTFrontend
from env.core.frontend_env import FrontendEnv
from env.model.backend_state import BackendEvent
from tests.py.support.backend_model_observation import Signal


def _driver_env(require_internal_probes: bool = True):
    model = BackendModel()
    model.current_cycle = 10
    dut = FakeDUTFrontend()
    clock_reset = SimpleNamespace(io_fencei=Signal())
    backend_to_ftq_if = SimpleNamespace(
        redirect_bits_pc=Signal(),
        redirect_bits_ftq_idx_flag=Signal(),
        redirect_bits_ftq_idx_value=Signal(),
    )
    env = SimpleNamespace(
        dut=dut,
        clock_reset=clock_reset,
        backend_to_ftq_if=backend_to_ftq_if,
        backend_model=model,
    )
    checker = FenceIProtocolChecker(require_internal_probes=require_internal_probes)
    checker.bind_env(env)
    return env, checker


def _queue_and_drive(env, checker):
    transaction = env.backend_model.queue_fence_i(
        transaction_id="fence-check",
        target_pc=0x80000100,
        redirect_delay_cycles=1,
        timeout_cycles=8,
    )
    checker.register_transaction(transaction)
    env.backend_model.current_cycle = transaction.fencei_assert_cycle
    assert env.backend_model._ready_fence_i_pulse_for_cycle() == transaction
    checker.expect_fencei_drive(transaction, env.backend_model.current_cycle)
    env.backend_model.current_cycle = transaction.redirect_cycle
    payload = env.backend_model._ready_redirect_for_cycle()
    assert payload is not None
    checker.expect_redirect_drive(transaction, payload, env.backend_model.current_cycle)
    return transaction, payload


def _snapshot(payload, *, valid: int = 1):
    return SimpleNamespace(
        redirect={
            "valid": int(valid),
            "target": int(payload["target_pc"]),
            "level": int(payload["level"]),
            "debug_is_ctrl": 1,
            "debug_is_mem_vio": 0,
        }
    )


def test_fence_i_checker_accepts_atomic_transaction_and_records_flush_contract() -> None:
    env, checker = _driver_env()
    transaction, payload = _queue_and_drive(env, checker)
    # Observe the fence.i input pulse one callback after its drive cycle.
    env.clock_reset.io_fencei.value = 1
    checker.on_clock_edge(12, _snapshot(payload, valid=0))
    assert checker.get_errors() == []
    assert checker.completed_record(transaction.transaction_id) is None

    # Observe the registered ICache fencei and the redirect input together.
    env.clock_reset.io_fencei.value = 0
    setattr(env.dut, "Frontend_top.Frontend.inner_icache_io_fencei_REG", Signal(1))
    setattr(
        env.dut,
        "Frontend_top.Frontend.inner_ftq.backendRedirect_valid",
        Signal(0),
    )
    checker.on_clock_edge(13, _snapshot(payload))
    assert checker.completed_record(transaction.transaction_id) is None

    # The FTQ redirect register and ICache redirectFlush follow one cycle later.
    setattr(
        env.dut,
        "Frontend_top.Frontend.inner_ftq.backendRedirect_valid",
        Signal(1),
    )
    checker.on_clock_edge(14, _snapshot(payload, valid=0))

    assert checker.get_errors() == []
    record = checker.completed_record(transaction.transaction_id)
    assert record is not None
    assert record["fencei_input_cycle"] == 12
    assert record["fencei_internal_cycle"] == 13
    assert record["redirect_input_cycle"] == 13
    assert record["redirect_internal_cycle"] == 14
    assert record["observed_cycle"] == 14
    assert record["icache_fencei"] == 1
    assert record["ftq_backend_redirect_valid"] == 1
    assert record["redirect_flush_proven_by_ftq_contract"] is True
    assert env.backend_model.fence_i_record(transaction.transaction_id)["state"] == "completed"


def test_fence_i_checker_rejects_orphan_pulse_without_component_scope() -> None:
    env, checker = _driver_env(require_internal_probes=False)
    env.clock_reset.io_fencei.value = 1

    checker.on_clock_edge(11, SimpleNamespace(redirect={"valid": 0}))

    assert [error["reason"] for error in checker.get_errors()] == ["orphan_fencei"]


def test_fence_i_checker_allows_only_explicit_component_scope() -> None:
    env, checker = _driver_env(require_internal_probes=False)
    env.clock_reset.io_fencei.value = 1
    checker.allow_component_fencei(True)

    checker.on_clock_edge(11, SimpleNamespace(redirect={"valid": 0}))
    assert checker.get_errors() == []

    checker.allow_component_fencei(False)
    checker.on_clock_edge(12, SimpleNamespace(redirect={"valid": 0}))
    assert [error["reason"] for error in checker.get_errors()] == ["orphan_fencei"]


def test_fence_i_checker_accepts_registered_backend_auto_pulse() -> None:
    env, checker = _driver_env(require_internal_probes=False)
    env.backend_model._auto_fencei_pulse_cycle = 10
    env.backend_model.pending_events.append(
        BackendEvent(
            kind="redirect",
            ready_cycle=12,
            payload={
                "reason": "fencei_sequential_redirect",
                "fence_redirect": True,
                "source_bound": True,
            },
        )
    )
    env.clock_reset.io_fencei.value = 1

    checker.on_clock_edge(11, SimpleNamespace(redirect={"valid": 0}))

    assert checker.get_errors() == []


def test_fence_i_checker_rejects_auto_marker_without_fence_redirect() -> None:
    env, checker = _driver_env(require_internal_probes=False)
    env.backend_model._auto_fencei_pulse_cycle = 10
    env.clock_reset.io_fencei.value = 1

    checker.on_clock_edge(11, SimpleNamespace(redirect={"valid": 0}))

    assert [error["reason"] for error in checker.get_errors()] == ["orphan_fencei"]


@pytest.mark.parametrize("exported", [True, False])
def test_fence_i_checks_redirect_class_only_on_exported_debug_pin(exported):
    env, checker = _driver_env(require_internal_probes=False)
    env.backend_to_ftq_if.redirect_bits_debug_is_ctrl = Signal() if exported else DummySignal()
    _, payload = _queue_and_drive(env, checker)
    env.clock_reset.io_fencei.value = 1
    checker.on_clock_edge(12, _snapshot(payload, valid=0))
    env.clock_reset.io_fencei.value = 0
    snapshot = _snapshot(payload)
    snapshot.redirect["debug_is_ctrl"] = 0
    checker.on_clock_edge(13, snapshot)
    if exported:
        assert checker.get_errors()[0]["reasons"] == ["redirect_class_mismatch"]
    else:
        assert checker.get_errors() == []


def test_fence_i_checker_rejects_transaction_without_backend_redirect() -> None:
    env, checker = _driver_env()
    transaction, payload = _queue_and_drive(env, checker)
    env.clock_reset.io_fencei.value = 1
    checker.on_clock_edge(12, _snapshot(payload, valid=0))
    env.clock_reset.io_fencei.value = 0
    checker.on_clock_edge(13, _snapshot(payload, valid=0))

    errors = checker.get_errors()
    assert errors and errors[0]["reason"] == "fence_i_transaction_mismatch"
    assert "missing_backend_redirect" in errors[0]["reasons"]
    assert env.backend_model.fence_i_record(transaction.transaction_id)["state"] == "failed"


def test_frontend_env_fence_i_api_drives_and_waits_for_one_transaction() -> None:
    env = FrontendEnv(FakeDUTFrontend())
    env.reset(cycles=2)

    transaction = env.issue_fence_i(
        transaction_id="fence-env",
        target_pc=0x80000100,
        timeout_cycles=8,
    )
    record = env.wait_fence_i(transaction, max_cycles=8)

    assert record["state"] == "completed"
    assert record["fencei_driven_cycle"] < record["redirect_driven_cycle"]
    assert record["observed_cycle"] == record["redirect_driven_cycle"] + 1
    assert env.get_errors() == []
