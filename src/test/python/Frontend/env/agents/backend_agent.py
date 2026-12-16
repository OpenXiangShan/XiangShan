from __future__ import annotations

from typing import Iterable, Mapping, Optional

from ..bundles import BackendStatusBundle, BackendToFtqBundle, BackendToIBufBundle, BackendWfiBundle
from ..core.transactions import BackendRedirectClass, FenceITransaction, FtqIdxAheadTxn
from ..model.backend_state import FtqEntry, ResolveEntry


class BackendAgent:
    _PC_BITS = 50

    def __init__(self) -> None:
        self._drive_if = None
        self._to_ibuf_if = None
        self._status_if = None
        self._wfi_if = None
        self._fencei_signal = None
        self._commit_valid_driven = False
        self._redirect_valid_driven = False
        self._fencei_driven = False
        self._resolve_valid_channels: set[int] = set()
        self._ftq_idx_ahead_valid_driven = False

    @staticmethod
    def _write(signal, value: int) -> None:
        try:
            signal.value = int(value)
        except Exception:
            return

    def bind(self, *, to_ftq_if, to_ibuf_if, status_if, wfi_if, fencei_signal=None) -> None:
        if not isinstance(to_ftq_if, BackendToFtqBundle):
            raise TypeError(f"BackendAgent.bind requires BackendToFtqBundle, got {type(to_ftq_if).__name__}")
        if not isinstance(to_ibuf_if, BackendToIBufBundle):
            raise TypeError(f"BackendAgent.bind requires BackendToIBufBundle, got {type(to_ibuf_if).__name__}")
        if not isinstance(status_if, BackendStatusBundle):
            raise TypeError(f"BackendAgent.bind requires BackendStatusBundle, got {type(status_if).__name__}")
        if not isinstance(wfi_if, BackendWfiBundle):
            raise TypeError(f"BackendAgent.bind requires BackendWfiBundle, got {type(wfi_if).__name__}")
        self._drive_if = to_ftq_if
        self._to_ibuf_if = to_ibuf_if
        self._status_if = status_if
        self._wfi_if = wfi_if
        self._fencei_signal = fencei_signal
        self._commit_valid_driven = False
        self._redirect_valid_driven = False
        self._fencei_driven = False
        self._resolve_valid_channels.clear()
        self._ftq_idx_ahead_valid_driven = False

    @staticmethod
    def _encode_backend_addr(addr: int) -> int:
        return int(addr) >> 1

    @classmethod
    def _encode_guarded_pc(cls, addr: int) -> int:
        """Encode a 50-bit architectural PC for the 51-bit GuardedPc port."""
        pc_mask = (1 << cls._PC_BITS) - 1
        pc = int(addr) & pc_mask
        guard = (pc >> (cls._PC_BITS - 1)) & 1
        return pc | (guard << cls._PC_BITS)

    @classmethod
    def validate_guarded_target(cls, target_pc: int, guarded_target: int) -> int:
        """Validate an explicit 51-bit port value against its architectural PC."""
        target = int(guarded_target)
        if not 0 <= target < (1 << (cls._PC_BITS + 1)) or target & 1:
            raise ValueError("guarded_target must be a halfword-aligned 51-bit address")
        if target & ((1 << cls._PC_BITS) - 1) != int(target_pc):
            raise ValueError("guarded_target low 50 bits must match target_pc")
        return target

    def clear_one_shot_signals(self) -> None:
        assert self._drive_if is not None
        if self._redirect_valid_driven:
            self._write(self._drive_if.redirect_valid, 0)
            self._redirect_valid_driven = False
        if self._fencei_driven:
            if self._fencei_signal is None:
                raise AssertionError("BackendAgent cleared fence.i without a bound signal")
            self._write(self._fencei_signal, 0)
            self._fencei_driven = False
        for channel in self._resolve_valid_channels:
            self._write(self._drive_if.resolve_valid[channel], 0)
        self._resolve_valid_channels.clear()
        if self._ftq_idx_ahead_valid_driven:
            self._write(self._drive_if.ftq_idx_ahead_valid, 0)
            self._ftq_idx_ahead_valid_driven = False

    def drive_reset_idle(self) -> None:
        """Force every backend output idle at a hardware epoch boundary."""
        assert self._drive_if is not None
        self._drive_if.drive_idle()
        if self._to_ibuf_if is not None:
            self._to_ibuf_if.drive_idle()
        if self._status_if is not None:
            self._status_if.drive_idle()
        if self._wfi_if is not None:
            self._wfi_if.drive_idle()
        if self._fencei_signal is not None:
            self._write(self._fencei_signal, 0)
        self._commit_valid_driven = False
        self._redirect_valid_driven = False
        self._fencei_driven = False
        self._resolve_valid_channels.clear()
        self._ftq_idx_ahead_valid_driven = False

    def start_cycle(self, can_accept: int, wfi_req: int = 0, backend_empty: int = 1) -> None:
        assert self._to_ibuf_if is not None
        assert self._status_if is not None
        assert self._wfi_if is not None
        self._write(self._to_ibuf_if.decode_can_accept, int(can_accept))
        self._write(self._status_if.backend_empty, 1 if int(backend_empty) else 0)
        self.clear_one_shot_signals()
        self._write(self._wfi_if.wfi_req, 1 if int(wfi_req) else 0)

    def drive_vtype_commit(self, commit: Optional[tuple[int, bool]]) -> None:
        assert self._to_ibuf_if is not None
        self._write(self._to_ibuf_if.commit_vtype_valid, 0)
        self._write(self._to_ibuf_if.commit_vtype_has_vsetvl, 0)
        if commit is None:
            return
        raw, has_vsetvl = commit
        fields = {
            "illegal": (int(raw) >> 63) & 1,
            "vma": (int(raw) >> 7) & 1,
            "vta": (int(raw) >> 6) & 1,
            "vsew": (int(raw) >> 3) & 0x7,
            "vlmul": int(raw) & 0x7,
        }
        for name, value in fields.items():
            self._write(getattr(self._to_ibuf_if, f"commit_vtype_bits_{name}"), value)
            if has_vsetvl:
                self._write(getattr(self._to_ibuf_if, f"vsetvl_vtype_{name}"), value)
        self._write(self._to_ibuf_if.commit_vtype_valid, 1)
        self._write(self._to_ibuf_if.commit_vtype_has_vsetvl, int(has_vsetvl))

    def drive_ftq_idx_ahead(self, txn: Optional[FtqIdxAheadTxn]) -> None:
        assert self._drive_if is not None
        if txn is None:
            return
        self._write(self._drive_if.ftq_idx_ahead_flag, int(txn.ftq_flag))
        self._write(self._drive_if.ftq_idx_ahead_value, int(txn.ftq_value))
        if not self._ftq_idx_ahead_valid_driven:
            self._write(self._drive_if.ftq_idx_ahead_valid, 1)
            self._ftq_idx_ahead_valid_driven = True

    def drive_commit(self, entry: Optional[FtqEntry]) -> None:
        assert self._drive_if is not None
        if entry is None:
            if self._commit_valid_driven:
                self._write(self._drive_if.commit_valid, 0)
                self._commit_valid_driven = False
            return
        self._write(self._drive_if.commit_bits_flag, int(entry.ftq_flag))
        self._write(self._drive_if.commit_bits_value, int(entry.ftq_value))
        self._write(self._drive_if.commit_valid, 1)
        self._commit_valid_driven = True

    def drive_resolves(self, entries: Iterable[ResolveEntry]) -> None:
        assert self._drive_if is not None
        for channel, entry in enumerate(list(entries)[:3]):
            self._write(self._drive_if.resolve_bits_ftq_idx_flag[channel], int(entry.ftq_flag))
            self._write(self._drive_if.resolve_bits_ftq_idx_value[channel], int(entry.ftq_value))
            self._write(self._drive_if.resolve_bits_ftq_offset[channel], int(entry.ftq_offset))
            self._write(self._drive_if.resolve_bits_pc_addr[channel], self._encode_backend_addr(entry.pc))
            self._write(self._drive_if.resolve_bits_target_addr[channel], self._encode_backend_addr(entry.target))
            self._write(self._drive_if.resolve_bits_taken[channel], int(entry.taken))
            self._write(self._drive_if.resolve_bits_mispredict[channel], int(entry.mispredict))
            self._write(self._drive_if.resolve_bits_attribute_branch_type[channel], int(entry.branch_type))
            self._write(self._drive_if.resolve_bits_attribute_ras_action[channel], int(entry.ras_action))
            if channel not in self._resolve_valid_channels:
                self._write(self._drive_if.resolve_valid[channel], 1)
                self._resolve_valid_channels.add(channel)

    def drive_redirect(self, payload: Mapping[str, object]) -> None:
        assert self._drive_if is not None
        redirect_class = payload.get("redirect_class")
        debug_encoding = {
            BackendRedirectClass.CONTROL_FLOW: (1, 0),
            BackendRedirectClass.MEMORY_VIOLATION: (0, 1),
            BackendRedirectClass.TRAP_HANDLER: (0, 0),
            BackendRedirectClass.OTHER: (0, 0),
        }
        if not isinstance(redirect_class, BackendRedirectClass):
            raise ValueError("redirect payload requires a valid BackendRedirectClass")
        target = self._encode_guarded_pc(int(payload.get("target_pc", 0)))
        if payload.get("guarded_target") is not None:
            target = self.validate_guarded_target(int(payload["target_pc"]), payload["guarded_target"])
        debug_is_ctrl, debug_is_mem_vio = debug_encoding[redirect_class]
        self._write(self._drive_if.redirect_bits_pc, int(payload.get("pc", 0)))
        self._write(
            self._drive_if.redirect_bits_target,
            target,
        )
        self._write(self._drive_if.redirect_bits_taken, int(payload.get("taken", 1)))
        self._write(self._drive_if.redirect_bits_ftq_idx_flag, int(payload.get("ftq_flag", 0)))
        self._write(self._drive_if.redirect_bits_ftq_idx_value, int(payload.get("ftq_value", 0)))
        self._write(self._drive_if.redirect_bits_ftq_offset, int(payload.get("ftq_offset", 0)))
        self._write(self._drive_if.redirect_bits_is_rvc, int(payload.get("is_rvc", 0)))
        self._write(self._drive_if.redirect_bits_attribute_branch_type, int(payload.get("branch_type", 0)))
        self._write(self._drive_if.redirect_bits_attribute_ras_action, int(payload.get("ras_action", 0)))
        self._write(self._drive_if.redirect_bits_level, int(payload.get("level", 0)))
        self._write(self._drive_if.redirect_bits_backend_igpf, int(payload.get("backend_igpf", 0)))
        self._write(self._drive_if.redirect_bits_backend_ipf, int(payload.get("backend_ipf", 0)))
        self._write(self._drive_if.redirect_bits_backend_iaf, int(payload.get("backend_iaf", 0)))
        self._write(self._drive_if.redirect_bits_satp_flush, int(payload.get("satp_flush", 0)))
        self._write(self._drive_if.redirect_bits_debug_is_ctrl, debug_is_ctrl)
        self._write(self._drive_if.redirect_bits_debug_is_mem_vio, debug_is_mem_vio)
        if not self._redirect_valid_driven:
            self._write(self._drive_if.redirect_valid, 1)
            self._redirect_valid_driven = True

    def drive_fence_i(
        self,
        transaction: FenceITransaction,
        redirect_payload: Optional[Mapping[str, object]] = None,
    ) -> None:
        """Drive the fence.i pulse, optionally with its transaction redirect."""
        if not isinstance(transaction, FenceITransaction):
            raise TypeError("drive_fence_i requires a FenceITransaction")
        if self._fencei_signal is None:
            raise AssertionError("BackendAgent has no fence.i signal bound")
        if redirect_payload is not None:
            if int(redirect_payload.get("target_pc", -1)) != int(transaction.target_pc):
                raise AssertionError("fence.i redirect target does not match its transaction")
            if int(redirect_payload.get("level", -1)) != int(transaction.redirect_level):
                raise AssertionError("fence.i redirect level does not match its transaction")
            if redirect_payload.get("redirect_class") is not transaction.redirect_class:
                raise AssertionError("fence.i redirect class does not match its transaction")
            self.drive_redirect(redirect_payload)
        self._write(self._fencei_signal, 1)
        self._fencei_driven = True
