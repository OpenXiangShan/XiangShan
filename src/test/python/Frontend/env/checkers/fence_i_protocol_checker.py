from __future__ import annotations

from dataclasses import asdict
from typing import Callable, Dict, Optional

from toffee.bundle import DummySignal

from ..core.transactions import BackendRedirectClass, FenceITransaction
from ..support.signal_utils import read_first_signal


_PC_MASK = (1 << 50) - 1
_ICACHE_FENCEI_SIGNALS = (
    "Frontend_top.Frontend.inner_icache_io_fencei_REG",
    "Frontend_top.Frontend.inner_icache.io_fencei",
    "inner_icache_io_fencei_REG",
)
_FTQ_BACKEND_REDIRECT_SIGNALS = (
    "Frontend_top.Frontend.inner_ftq.backendRedirect_valid",
    "inner_ftq.backendRedirect_valid",
)
_REDIRECT_FLUSH_SIGNALS = (
    "Frontend_top.Frontend.inner_icache.io_fromFtq_redirectFlush",
    "Frontend_top.Frontend.inner_ftq.io_toICache_redirectFlush",
)


class FenceIProtocolChecker:
    """Correlate one fence.i pulse with the redirect from the same transaction.

    Fence.scala asserts ``fencei`` while FENCE.I executes, while the ROB emits
    the associated flushPipe redirect when that instruction commits.  The two
    pulses can therefore occur on different cycles.  A top-level input pulse is
    observed one callback later; registered ICache fencei and FTQ
    backendRedirect are observed one cycle after the top-level inputs.

    The backend model also drives the top-level fencei pulse automatically for
    architectural FENCE.I instructions and schedules the matching commit
    redirect itself.  Those internally generated pulses are correlated here by
    the model's auto-pulse cycle and pending ``fencei_sequential_redirect``.
    Any other unregistered pulse remains an orphan error.
    """

    def __init__(self, *, require_internal_probes: bool = True) -> None:
        self.env = None
        self.require_internal_probes = bool(require_internal_probes)
        self.event_sink: Optional[Callable[[Dict], None]] = None
        self.errors: list[dict] = []
        self.records: list[dict] = []
        self._transactions: Dict[str, dict] = {}
        self._completed: dict[str, dict] = {}
        self._component_hold_depth = 0

    def bind_env(self, env) -> None:
        self.env = env

    def set_event_sink(self, sink: Optional[Callable[[Dict], None]]) -> None:
        self.event_sink = sink

    def _emit(self, cycle: int, event_type: str, payload: dict, level: str = "INFO") -> None:
        if self.event_sink is None:
            return
        self.event_sink(
            {
                "type": event_type,
                "source": "fence_i_protocol_checker",
                "cycle": int(cycle),
                "level": level,
                "payload": dict(payload),
            }
        )

    @staticmethod
    def _read(signal, default: int = 0) -> int:
        try:
            value = getattr(signal, "value", None)
            return default if value is None else int(value)
        except Exception:
            return default

    def allow_component_fencei(self, active: bool) -> None:
        """Allow raw component-level fencei pulses inside an explicit scope."""
        if bool(active):
            self._component_hold_depth += 1
        elif self._component_hold_depth:
            self._component_hold_depth -= 1

    def register_transaction(self, transaction: FenceITransaction) -> None:
        if not isinstance(transaction, FenceITransaction):
            raise TypeError("fence.i checker requires a FenceITransaction")
        transaction_id = transaction.transaction_id
        if transaction_id in self._transactions:
            self._error(
                transaction.fencei_assert_cycle,
                "fence_i_duplicate_registration",
                transaction_id=transaction_id,
            )
            return
        self._transactions[transaction_id] = {
            "transaction": transaction,
            "status": "queued",
            "fencei_drive_cycle": None,
            "redirect_drive_cycle": None,
            "fencei_input_cycle": None,
            "redirect_input_cycle": None,
            "fencei_internal_cycle": None,
            "redirect_internal_cycle": None,
            "redirect_payload": None,
            "fencei_top": None,
            "icache_fencei": None,
            "backend_redirect_valid": None,
            "ftq_backend_redirect_valid": None,
            "icache_redirect_flush": None,
            "errors": [],
        }

    def _active_record(self, transaction_id: str) -> Optional[dict]:
        record = self._transactions.get(str(transaction_id))
        if record is None or record["status"] in ("completed", "failed", "cancelled"):
            return None
        return record

    def expect_fencei_drive(self, transaction: FenceITransaction, cycle: int) -> None:
        record = self._active_record(transaction.transaction_id)
        if record is None:
            self._error(
                cycle,
                "unregistered_fence_i_drive",
                transaction_id=transaction.transaction_id,
            )
            return
        if record["fencei_drive_cycle"] is not None:
            self._fail_record(record, cycle, ["duplicate_fence_i_drive"])
            return
        record["fencei_drive_cycle"] = int(cycle)
        record["status"] = "active"
        self._emit(
            cycle,
            "fence_i.expected_fencei_drive",
            {"transaction_id": transaction.transaction_id, "drive_cycle": int(cycle)},
            level="DEBUG",
        )

    def expect_redirect_drive(
        self,
        transaction: FenceITransaction,
        redirect_payload: dict,
        cycle: int,
    ) -> None:
        record = self._active_record(transaction.transaction_id)
        if record is None:
            self._error(
                cycle,
                "unregistered_fence_i_redirect",
                transaction_id=transaction.transaction_id,
            )
            return
        if record["redirect_drive_cycle"] is not None:
            self._fail_record(record, cycle, ["duplicate_fence_i_redirect_drive"])
            return
        if (
            int(redirect_payload.get("target_pc", -1)) != int(transaction.target_pc)
            or int(redirect_payload.get("level", -1)) != int(transaction.redirect_level)
            or redirect_payload.get("redirect_class") is not transaction.redirect_class
        ):
            self._fail_record(record, cycle, ["redirect_payload_transaction_mismatch"])
            return
        record["redirect_drive_cycle"] = int(cycle)
        record["redirect_payload"] = dict(redirect_payload)
        record["status"] = "active"
        self._emit(
            cycle,
            "fence_i.expected_redirect_drive",
            {"transaction_id": transaction.transaction_id, "drive_cycle": int(cycle)},
            level="DEBUG",
        )

    def on_hardware_reset(self, cycle: int) -> None:
        for record in list(self._transactions.values()):
            if record["status"] in ("queued", "active"):
                self._fail_record(record, cycle, ["hardware_reset_before_completion"])
                record["status"] = "cancelled"
        self._component_hold_depth = 0

    def _error(self, cycle: int, reason: str, **details) -> None:
        entry = {"cycle": int(cycle), "reason": str(reason), **details}
        self.errors.append(entry)
        self._emit(cycle, f"fence_i.{reason}", entry, level="WARNING")

    def _fail_record(self, record: dict, cycle: int, reasons: list[str]) -> None:
        transaction: FenceITransaction = record["transaction"]
        record["status"] = "failed"
        record["errors"] = list(reasons)
        self._error(
            cycle,
            "fence_i_transaction_mismatch",
            transaction_id=transaction.transaction_id,
            reasons=list(reasons),
        )
        model = getattr(self.env, "backend_model", None)
        if model is not None and hasattr(model, "fail_fence_i"):
            model.fail_fence_i(transaction.transaction_id, int(cycle), ",".join(reasons))

    def _validate_redirect_input(self, record: dict, cycle: int, redirect: dict) -> None:
        transaction: FenceITransaction = record["transaction"]
        reasons: list[str] = []
        redirect_valid = int(redirect.get("valid", 0))
        target = int(redirect.get("target", 0))
        level = int(redirect.get("level", 0))
        debug_is_ctrl = int(redirect.get("debug_is_ctrl", 0))
        top_pc = self._read(self.env.backend_to_ftq_if.redirect_bits_pc)
        top_ftq_flag = self._read(self.env.backend_to_ftq_if.redirect_bits_ftq_idx_flag)
        top_ftq_value = self._read(self.env.backend_to_ftq_if.redirect_bits_ftq_idx_value)
        if redirect_valid != 1:
            reasons.append("missing_backend_redirect")
        if (target & _PC_MASK) != (int(transaction.target_pc) & _PC_MASK):
            reasons.append("redirect_target_mismatch")
        if level != int(transaction.redirect_level):
            reasons.append("redirect_level_mismatch")
        expected_is_ctrl = int(transaction.redirect_class is BackendRedirectClass.CONTROL_FLOW)
        # The drive payload is checked even when RTL omits the optional debug pins.
        ctrl_pin = getattr(self.env.backend_to_ftq_if, "redirect_bits_debug_is_ctrl", None)
        if not isinstance(ctrl_pin, DummySignal) and debug_is_ctrl != expected_is_ctrl:
            reasons.append("redirect_class_mismatch")
        if transaction.source_pc is not None and int(top_pc) != int(transaction.source_pc):
            reasons.append("source_pc_mismatch")
        if (
            transaction.source_ftq_flag is not None
            and int(top_ftq_flag) != int(transaction.source_ftq_flag)
        ):
            reasons.append("source_ftq_flag_mismatch")
        if (
            transaction.source_ftq_value is not None
            and int(top_ftq_value) != int(transaction.source_ftq_value)
        ):
            reasons.append("source_ftq_value_mismatch")
        record.update(
            redirect_input_cycle=int(cycle),
            backend_redirect_valid=redirect_valid,
            target_port=target,
            source_pc_port=top_pc,
            source_ftq_flag_port=top_ftq_flag,
            source_ftq_value_port=top_ftq_value,
        )
        if reasons:
            self._fail_record(record, cycle, reasons)

    def _finish_internal_checks(self, record: dict, cycle: int) -> None:
        if record["fencei_internal_cycle"] is None:
            return
        if record["redirect_internal_cycle"] is None:
            return
        transaction: FenceITransaction = record["transaction"]
        completed = {
            "transaction": asdict(transaction),
            "fencei_drive_cycle": record["fencei_drive_cycle"],
            "redirect_drive_cycle": record["redirect_drive_cycle"],
            "fencei_input_cycle": record["fencei_input_cycle"],
            "redirect_input_cycle": record["redirect_input_cycle"],
            "fencei_internal_cycle": record["fencei_internal_cycle"],
            "redirect_internal_cycle": record["redirect_internal_cycle"],
            "observed_cycle": int(cycle),
            "top_fencei": record["fencei_top"],
            "icache_fencei": record["icache_fencei"],
            "backend_redirect_valid": record["backend_redirect_valid"],
            "ftq_backend_redirect_valid": record["ftq_backend_redirect_valid"],
            "icache_redirect_flush": record["icache_redirect_flush"],
            "redirect_flush_proven_by_ftq_contract": bool(
                record["ftq_backend_redirect_valid"] == 1
            ),
            "redirect_payload": record["redirect_payload"],
            "errors": [],
        }
        record["status"] = "completed"
        self.records.append(completed)
        self._completed[transaction.transaction_id] = completed
        model = getattr(self.env, "backend_model", None)
        if model is not None and hasattr(model, "mark_fence_i_observed"):
            model.mark_fence_i_observed(transaction.transaction_id, int(cycle))
        self._emit(cycle, "fence_i.completed", completed)

    def _is_backend_auto_fencei_pulse(self, cycle: int) -> bool:
        model = getattr(self.env, "backend_model", None)
        if model is None:
            return False
        auto_cycle = getattr(model, "_auto_fencei_pulse_cycle", None)
        if auto_cycle is None or int(auto_cycle) != int(cycle) - 1:
            return False
        for event in getattr(model, "pending_events", ()):
            if (
                event.kind == "redirect"
                and bool(event.payload.get("fence_redirect", False))
                and bool(event.payload.get("source_bound", False))
                and str(event.payload.get("reason", "")) == "fencei_sequential_redirect"
            ):
                return True
        return False

    def on_clock_edge(self, cycle: int, snapshot) -> None:
        if self.env is None:
            raise AssertionError("FenceIProtocolChecker is not bound to an environment")
        fencei_top = self._read(self.env.clock_reset.io_fencei)
        redirect = snapshot.redirect
        matched_fencei = False

        for record in list(self._transactions.values()):
            if record["status"] not in ("queued", "active"):
                continue
            transaction: FenceITransaction = record["transaction"]
            if record["fencei_drive_cycle"] == int(cycle) - 1:
                if fencei_top != 1:
                    self._fail_record(record, cycle, ["top_fencei_not_observed"])
                    continue
                matched_fencei = True
                record["fencei_top"] = 1
                record["fencei_input_cycle"] = int(cycle)
            if record["redirect_drive_cycle"] == int(cycle) - 1:
                self._validate_redirect_input(record, cycle, redirect)
                if record["status"] == "failed":
                    continue
            if record["fencei_input_cycle"] is not None:
                if self.require_internal_probes:
                    if (
                        record["fencei_internal_cycle"] is None
                        and int(cycle) == int(record["fencei_input_cycle"]) + 1
                    ):
                        value = read_first_signal(self.env.dut, _ICACHE_FENCEI_SIGNALS)
                        record["icache_fencei"] = None if value is None else int(value)
                        if value is None or int(value) != 1:
                            reason = (
                                "missing_icache_fencei_probe"
                                if value is None
                                else "icache_fencei_not_observed"
                            )
                            self._fail_record(record, cycle, [reason])
                            continue
                        record["fencei_internal_cycle"] = int(cycle)
                elif record["fencei_internal_cycle"] is None:
                    record["fencei_internal_cycle"] = int(cycle)
            if record["redirect_input_cycle"] is not None:
                if self.require_internal_probes:
                    if (
                        record["redirect_internal_cycle"] is None
                        and int(cycle) == int(record["redirect_input_cycle"]) + 1
                    ):
                        ftq_value = read_first_signal(
                            self.env.dut, _FTQ_BACKEND_REDIRECT_SIGNALS
                        )
                        flush_value = read_first_signal(
                            self.env.dut, _REDIRECT_FLUSH_SIGNALS
                        )
                        record["ftq_backend_redirect_valid"] = (
                            None if ftq_value is None else int(ftq_value)
                        )
                        effective_flush = 1 if ftq_value == 1 else flush_value
                        record["icache_redirect_flush"] = (
                            None if effective_flush is None else int(effective_flush)
                        )
                        if ftq_value is None and flush_value is None:
                            self._fail_record(
                                record,
                                cycle,
                                ["missing_ftq_backend_redirect_probe"],
                            )
                            continue
                        if (
                            (ftq_value is not None and int(ftq_value) != 1)
                            and flush_value != 1
                        ):
                            self._fail_record(
                                record,
                                cycle,
                                ["ftq_backend_redirect_not_observed"],
                            )
                            continue
                        record["redirect_internal_cycle"] = int(cycle)
                elif record["redirect_internal_cycle"] is None:
                    record["redirect_internal_cycle"] = int(cycle)
            self._finish_internal_checks(record, cycle)
            if (
                int(cycle) > int(transaction.timeout_cycle) + 2
                and record["status"] == "active"
            ):
                self._fail_record(record, cycle, ["fence_i_transaction_timeout"])

        if fencei_top and not matched_fencei:
            if self._is_backend_auto_fencei_pulse(cycle):
                self._emit(
                    cycle,
                    "fence_i.backend_auto_pulse",
                    {"fencei_top": 1, "auto_pulse_cycle": int(cycle) - 1},
                    level="DEBUG",
                )
            elif self._component_hold_depth > 0:
                self._emit(
                    cycle,
                    "fence_i.component_pulse",
                    {"fencei_top": 1, "component_hold_depth": self._component_hold_depth},
                    level="DEBUG",
                )
            else:
                self._error(cycle, "orphan_fencei", fencei_top=1)

    def completed_record(self, transaction_id: str) -> Optional[dict]:
        return self._completed.get(str(transaction_id))

    def get_errors(self) -> list[dict]:
        return list(self.errors)

    def get_stats(self) -> dict:
        active = sum(
            1
            for record in self._transactions.values()
            if record["status"] in ("queued", "active")
        )
        return {
            "errors": len(self.errors),
            "completed": len(self._completed),
            "active_transactions": active,
            "component_hold_depth": int(self._component_hold_depth),
        }


__all__ = ["FenceIProtocolChecker"]
