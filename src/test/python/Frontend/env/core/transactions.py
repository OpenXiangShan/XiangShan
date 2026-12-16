from __future__ import annotations

from dataclasses import dataclass
from enum import Enum
from typing import Optional, Sequence


@dataclass(frozen=True)
class ProgramImage:
    payload: bytes
    base_addr: int


@dataclass(frozen=True)
class GoldenTraceSource:
    path: str
    start_index: int = 0


class BackendRedirectClass(str, Enum):
    CONTROL_FLOW = "control_flow"
    MEMORY_VIOLATION = "memory_violation"
    # Synchronous exception delivery -> normal handler target (no target fault).
    TRAP_HANDLER = "trap_handler"
    OTHER = "other"


@dataclass(frozen=True)
class RedirectTxn:
    target_pc: int
    reason: str
    max_cycles: int = 1000
    source_pc: Optional[int] = None
    source_ftq_flag: Optional[int] = None
    source_ftq_value: Optional[int] = None
    source_ftq_offset: Optional[int] = None
    taken: int = 1
    level: int = 0
    backend_igpf: int = 0
    backend_ipf: int = 0
    backend_iaf: int = 0
    satp_flush: int = 0
    redirect_class: BackendRedirectClass = BackendRedirectClass.CONTROL_FLOW
    ftq_idx_ahead_flag: Optional[int] = None
    ftq_idx_ahead_value: Optional[int] = None

    def __post_init__(self) -> None:
        if not isinstance(self.redirect_class, BackendRedirectClass):
            raise TypeError("redirect_class must be a BackendRedirectClass")


@dataclass(frozen=True)
class FenceITransaction:
    """One backend-originated fence.i plus its redirect transaction.

    The top-level ``fencei`` input and the backend-to-FTQ redirect are driven
    in their own phases by BackendAgent.  The cycle fields record the logical
    drive cycle chosen by BackendModel, not the following observation cycle.
    """

    transaction_id: str
    target_pc: int
    source_pc: Optional[int] = None
    source_ftq_flag: Optional[int] = None
    source_ftq_value: Optional[int] = None
    source_ftq_offset: Optional[int] = None
    redirect_level: int = 0
    redirect_class: BackendRedirectClass = BackendRedirectClass.CONTROL_FLOW
    delay_cycles: int = 0
    redirect_delay_cycles: int = 1
    fencei_assert_cycle: int = 0
    redirect_cycle: int = 0
    timeout_cycles: int = 64
    timeout_cycle: int = 0

    def __post_init__(self) -> None:
        if not str(self.transaction_id).strip():
            raise ValueError("fence.i transaction_id must be non-empty")
        if int(self.target_pc) < 0 or int(self.target_pc) & 1:
            raise ValueError("fence.i target_pc must be a non-negative halfword address")
        if int(self.redirect_level) not in (0, 1):
            raise ValueError("fence.i redirect_level must be 0 or 1")
        if not isinstance(self.redirect_class, BackendRedirectClass):
            raise TypeError("fence.i redirect_class must be a BackendRedirectClass")
        if int(self.delay_cycles) < 0:
            raise ValueError("fence.i delay_cycles must be non-negative")
        if int(self.redirect_delay_cycles) < 0:
            raise ValueError("fence.i redirect_delay_cycles must be non-negative")
        if int(self.timeout_cycles) <= 0:
            raise ValueError("fence.i timeout_cycles must be positive")
        if int(self.redirect_cycle) < int(self.fencei_assert_cycle):
            raise ValueError("fence.i redirect cannot precede the fence.i pulse")
        if int(self.timeout_cycle) < int(self.redirect_cycle):
            raise ValueError("fence.i timeout must not precede its redirect cycle")


@dataclass(frozen=True)
class FtqIdxAheadTxn:
    ftq_flag: int
    ftq_value: int

    def __post_init__(self) -> None:
        if int(self.ftq_flag) not in (0, 1):
            raise ValueError("ftqIdxAhead flag must be 0 or 1")
        if not 0 <= int(self.ftq_value) < 64:
            raise ValueError("ftqIdxAhead value must be within [0, 63]")


@dataclass(frozen=True)
class CommitTarget:
    target_count: int
    max_cycles: int = 10000


@dataclass(frozen=True)
class PcSequenceExpectation:
    expected_pcs: Sequence[int]
    max_cycles: int = 5000


@dataclass(frozen=True)
class BpCtrlConfig:
    ubtb_enable: int = 1
    abtb_enable: int = 1
    mbtb_enable: int = 1
    tage_enable: int = 1
    sc_enable: int = 1
    ittage_enable: int = 1


@dataclass(frozen=True)
class IFUFetchTransaction:
    """Canonical IFU fetch observation used by the UVM-like pilot path.

    This is intentionally smaller than the historical SystemVerilog IFU xactions:
    it captures the common fetch item needed by the first Python bare-mode sample
    without forcing current agents/monitors into a full UVM hierarchy.
    """

    cycle: int
    pc: int
    instr: int
    is_rvc: bool
    valid: bool = True
    exception: Optional[str] = None
    fetch_path: str = "unknown"
    slot: int = 0
