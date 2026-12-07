"""Native probe mapping and per-edge binding for IFU priority calibration."""
from dataclasses import dataclass
from pathlib import Path
import re

from env.support.signal_utils import read_first_signal

from .ifu_priority import (
    DeliveredLane, Delivery, ExceptionType, FetchBlock, FetchWindow,
    PredFault, Redirect, Writeback, check,
)


_SCOPE = "Frontend_top.Frontend.inner_ifu."
_SLOTS = 35  # Ifu.scala hardwires the final element of the 36-lane vector.
_WB = "io_toFtq_wbRedirect_"
_PRED = "predChecker."
_CACHE_DATA = ("s1_firstICacheData", "s1_secondICacheData")
_STATE = (
    "s0_fire", "s0_flush", "s0_prevEndIsHalfRvi", "io_fromICache_req_valid",
    "io_fromICache_req_ready", "s1_valid", "s1_ready", "s1_fire", "s1_flush",
    "s2_valid_valid", "s2_ready", "s2_fire", "s2_flush", "s2_useUncacheFetch",
    "wbEnable", "wbValid", "io_toIBuffer_valid", "io_toIBuffer_ready",
    _WB + "valid", _PRED + "io_resp_stage2Out_checkerRedirect_valid",
)
_FETCH_FIELDS = ("valid", "ftqIdx_flag", "ftqIdx_value", "startVAddr_addr",
                 "size", "takenCfiOffset_valid")
_MAP_FIELDS = {
    "wb_slot": _PRED + "mispredIdxNext_bits",
    "wb_split": _PRED + "finalIsCrossBlockInstrNext",
    "wb_block": _PRED + "finalBlockSelNext",
    "wb_branch": _PRED + "finalAttributeNext_branchType",
    "wb_ras": _PRED + "finalAttributeNext_rasAction",
    "wb_invalid": _PRED + "invalidTakenNext",
    "wb_not_cfi": _PRED + "notCfiTakenNext",
    "wb_offset": _WB + "bits_ftqOffset",
    "wb_start": _WB + "bits_pc",
    "wb_target": _WB + "bits_target",
    "wb_taken": _WB + "bits_taken",
}
_LANE_FIELDS = (
    "s2_alignedInstrPcVec_{lane}_addr",
    "io_toIBuffer_bits_ftqPtr_{lane}_flag",
    "io_toIBuffer_bits_ftqPtr_{lane}_value",
    "io_toIBuffer_bits_instrEndOffset_{lane}_offset",
)


def probe_names() -> tuple[str, ...]:
    """Every required stem, including lanes that are only read when enqueued."""
    return (
        "reset", *_STATE, *_MAP_FIELDS.values(), _WB + "bits_ftqIdx_flag", _WB + "bits_ftqIdx_value",
        "s2_prevIBufEnqPtr_value", "s1_prevIBufEnqPtrDup_dup_0_value",
        "s1_prevEndHalfRviInfo_valid", "s2_prevEndIsHalfRviInfo_valid",
        "io_toIBuffer_bits_valid", "io_toIBuffer_bits_enqEnable",
        "io_toIBuffer_bits_exceptionType_value", "io_toIBuffer_bits_exceptionMask",
        *(f"{stage}_fetchBlock_{b}_{field}"
          for stage in ("s0", "s1", "s2") for b in range(2) for field in _FETCH_FIELDS),
        *(f"wbAlignFetchBlock_{b}_{field}" for b in range(2)
          for field in ("ftqIdx_flag", "ftqIdx_value", "startVAddr_addr")),
        *_CACHE_DATA,
        *(f"{stage}_icacheMeta_{b}_exception_value" for stage in ("s1", "s2") for b in range(2)),
        *(f"{meta}_0_{field}" for meta in ("s1_icacheMetaIn", "s2_icacheMeta")
          for field in ("pmpMmio", "itlbPbmt")),
        *(field.format(lane=lane) for field in _LANE_FIELDS for lane in range(_SLOTS)),
    )


def aliases(stem: str) -> tuple[str, ...]:
    if stem == "reset":
        return "reset", "Frontend_top.reset"
    scope, _, leaf = stem.rpartition(".")
    if scope:
        scope += "."
    return _SCOPE + stem, "inner_ifu." + stem, _SCOPE + scope + "__Vtogcov__" + leaf


def inventory_paths(offset_yaml: Path) -> dict[str, str]:
    """Inventory only. The live resolver still requires a readable handle."""
    name = re.compile(r'^\s*- name: "?([^"\s]+)"?\s*$')
    with offset_yaml.open() as stream:
        registered = {match[1] for line in stream if (match := name.match(line))}
    return {
        stem: path for stem in probe_names()
        if (path := next((path for path in aliases(stem) if path in registered), None))
    }


class NativeProbes:
    def __init__(self, dut):
        self.dut = dut
        self.handles = {}
        self.paths = {}

    def __call__(self, stem: str, *, wide: bool = False) -> int:
        if stem not in self.paths:
            for path in aliases(stem):
                value = read_first_signal(self.dut, (path,), wide=wide, cache=self.handles)
                if value is not None:
                    self.paths[stem] = path
                    return value
            raise AssertionError(f"missing native IFU probe {stem}: {aliases(stem)}")
        value = read_first_signal(self.dut, (self.paths[stem],), wide=wide, cache=self.handles)
        if value is None:
            raise AssertionError(f"lost native IFU probe {self.paths[stem]}")
        return value


@dataclass(frozen=True)
class Request:
    ftq: tuple[int, int]
    pc: int
    size: int
    taken: bool


@dataclass
class _Transfer:
    sequence: int
    source_cycle: int
    requests: tuple[Request, ...]
    selected: bool
    data: tuple[bytes, ...] = ()
    data_cycle: int | None = None
    saved_half: bool = False
    stage1_cycle: int | None = None
    window: FetchWindow | None = None
    delivery_cycle: int | None = None
    delivery: Delivery | None = None
    writeback_cycle: int | None = None
    writeback: Writeback | None = None


class NativeCollector:
    """Track all stage ownership from reset and check only selected windows."""

    def __init__(self, dut, *, select_source, select_window):
        self.read = NativeProbes(dut)
        self.select_source = select_source
        self.select_window = select_window
        self.last_cycle = None
        self.s1 = self.s2 = self.wb = None
        self.sequence = 0
        self.completed = []
        self.discarded = []
        self.source_candidates = 0
        self.window_candidates = 0
        self.wb_pcs = ()

    def _requests(self, stage) -> tuple[Request, ...]:
        requests = []
        for block in range(2):
            base = f"{stage}_fetchBlock_{block}_"
            if not self.read(base + "valid"):
                assert block == 1, f"{stage} missing active block 0"
                break
            requests.append(Request(
                (self.read(base + "ftqIdx_flag"), self.read(base + "ftqIdx_value")),
                self.read(base + "startVAddr_addr") << 1, self.read(base + "size"),
                bool(self.read(base + "takenCfiOffset_valid")),
            ))
        return tuple(requests)

    def _sample_source(self, cycle):
        requests = self._requests("s0")
        self.sequence += 1
        selected = self.select_source(requests)
        transfer = _Transfer(self.sequence, cycle, requests, selected)
        if selected:
            self.source_candidates += 1
            transfer.saved_half = bool(self.read("s0_prevEndIsHalfRvi"))
        return transfer

    def _sample_s1_data(self, cycle, transfer):
        # Ifu.scala registers both data vectors and the complete descriptor
        # under s0_fire. The caller has checked S1 valid and that descriptor.
        assert cycle == transfer.source_cycle + 1, "missing first S1 cache data sample"
        data = []
        for request, stem in zip(transfer.requests, _CACHE_DATA):
            assert 1 <= request.size <= 32, request
            packed = self.read(stem, wide=True)
            assert 0 <= packed < 1 << 512, f"invalid 64-byte ICache vector from {stem}"
            line = packed.to_bytes(64, "little")
            start = request.pc % 64
            data.append((line + line)[start:start + 2 * request.size])
        transfer.data = tuple(data)
        transfer.data_cycle = cycle

    def _metadata(self, stage, requests):
        # ICache supplies one shared PMP result. Accepted two-fetch requests
        # use the same virtual page and exclude MMIO in MainPipe.
        base = "s1_icacheMetaIn_0_" if stage == "s1" else "s2_icacheMeta_0_"
        assert not self.read(base + "pmpMmio"), "MMIO outside calibration scope"
        assert self.read(base + "itlbPbmt") == 0, "expected default cacheable PBMT"
        return tuple(ExceptionType(self.read(f"{stage}_icacheMeta_{block}_exception_value"))
                     for block in range(len(requests)))

    def _sample_s1(self, cycle, transfer):
        transfer.stage1_cycle = cycle
        if not transfer.selected:
            return
        assert transfer.data_cycle == transfer.source_cycle + 1, "S1 cache data lacks source binding"
        faults = self._metadata("s1", transfer.requests)
        if not self.select_window(transfer.requests, transfer.data, faults):
            return
        self.window_candidates += 1
        assert not transfer.saved_half and not self.read("s1_prevEndHalfRviInfo_valid"), (
            "saved half outside calibration scope"
        )
        transfer.window = FetchWindow(
            transfer.sequence, self.read("s1_prevIBufEnqPtrDup_dup_0_value") & 3,
            tuple(FetchBlock(req.ftq, req.pc, data, req.taken, fault)
                  for req, data, fault in zip(transfer.requests, transfer.data, faults, strict=True)),
        )

    def _sample_delivery(self, cycle, transfer):
        read = self.read
        window = transfer.window
        valid = read("io_toIBuffer_bits_valid")
        enq = read("io_toIBuffer_bits_enqEnable")
        assert 0 <= enq < 1 << _SLOTS, f"out-of-range enqueue mask {enq:#x}"
        lanes = tuple(
            DeliveredLane(slot, pc << 1, (flag, value), offset)
            for slot in range(_SLOTS) if enq & (1 << slot)
            for pc, flag, value, offset in [
                tuple(read(field.format(lane=slot)) for field in _LANE_FIELDS)
            ]
        )
        transfer.delivery_cycle = cycle
        transfer.delivery = Delivery(
            window.identity, True, valid, enq,
            ExceptionType(read("io_toIBuffer_bits_exceptionType_value")),
            read("io_toIBuffer_bits_exceptionMask"), lanes,
        )

    def _sample_writeback(self, cycle, transfer, state):
        read = self.read
        for block, request in enumerate(transfer.requests):
            base = f"wbAlignFetchBlock_{block}_"
            owner = read(base + "ftqIdx_flag"), read(base + "ftqIdx_value")
            assert (owner, read(base + "startVAddr_addr") << 1) == (request.ftq, request.pc), (
                "writeback owner does not match registered source", block, transfer.sequence
            )
        pred_valid = state[_PRED + "io_resp_stage2Out_checkerRedirect_valid"]
        assert state[_WB + "valid"] == pred_valid, "PredChecker/FTQ writeback valid mismatch"
        redirect = None
        if pred_valid:
            fields = {name: read(stem) for name, stem in _MAP_FIELDS.items()}
            slot = fields["wb_slot"]
            assert 0 <= slot < len(self.wb_pcs), "missing registered redirect source lane"
            if fields["wb_branch"] == 2:
                fault = PredFault.JAL
            elif fields["wb_branch"] == 3:
                fault = PredFault.RETURN if fields["wb_ras"] & 1 else PredFault.JALR
            elif fields["wb_not_cfi"]:
                fault = PredFault.NON_CFI_TAKEN
            else:
                assert fields["wb_invalid"], "missing PredChecker fault classification"
                fault = PredFault.INVALID_TAKEN
            redirect = Redirect(
                slot, self.wb_pcs[slot], fields["wb_target"],
                (read(_WB + "bits_ftqIdx_flag"), read(_WB + "bits_ftqIdx_value")),
                fields["wb_start"], fields["wb_offset"], fault, bool(fields["wb_taken"]),
                fields["wb_block"], bool(fields["wb_split"]),
            )
        transfer.writeback_cycle = cycle
        transfer.writeback = Writeback(transfer.window.identity, redirect)

    def _check_complete(self, transfer):
        if transfer is not None and transfer.delivery is not None and transfer.writeback is not None:
            if not any(item is transfer for item in self.completed):
                check(transfer.window, transfer.delivery, transfer.writeback)
                self.completed.append(transfer)

    def on_cycle(self, cycle, _env=None):
        read = self.read
        if self.last_cycle is not None:
            assert cycle == self.last_cycle + 1, "missing or repeated IFU clock sample"
        self.last_cycle = cycle
        if read("reset"):
            self.s1 = self.s2 = self.wb = None
            self.wb_pcs = ()
            return
        signal = {stem: read(stem) for stem in _STATE}
        assert all(value in (0, 1) for value in signal.values()), "invalid handshake sample"
        assert signal["s0_fire"] == (
            signal["io_fromICache_req_valid"] and signal["io_fromICache_req_ready"]
            and not signal["s0_flush"]
        ), "S0 accepted transfer disagrees with valid/ready/flush"
        assert signal["s1_fire"] == (signal["s1_valid"] and signal["s2_ready"]), "S1 fire mismatch"
        assert signal["s1_ready"] == (signal["s1_fire"] or not signal["s1_valid"]), "S1 ready mismatch"
        assert signal["s2_fire"] == (
            signal["io_toIBuffer_valid"] and signal["io_toIBuffer_ready"]
        ), "S2 IBuffer handshake mismatch"
        assert not signal["s2_useUncacheFetch"], "uncache transfer outside calibration scope"
        assert not signal["s2_fire"] or not signal["s2_flush"], "flushed window reached IBuffer"
        assert signal["io_toIBuffer_valid"] == (
            signal["s2_valid_valid"] and not signal["s2_flush"]
        ), "cacheable IBuffer valid disagrees with S2 and flush"
        assert signal["s2_ready"] == (
            signal["io_toIBuffer_ready"] or not signal["s2_valid_valid"]
        ), "cacheable S2 ready mismatch"

        for stage, transfer, valid in (
            ("s1", self.s1, signal["s1_valid"]), ("s2", self.s2, signal["s2_valid_valid"]),
            ("wb", self.wb, signal["wbValid"]),
        ):
            assert bool(transfer) == bool(valid), f"{stage} validity lost clock-edge binding"
            if transfer is not None and stage != "wb":
                assert self._requests(stage) == transfer.requests, (stage, "source descriptor mismatch")

        if (self.s1 is not None and self.s1.selected and self.s1.data_cycle is None
                and not signal["s1_flush"]):
            self._sample_s1_data(cycle, self.s1)

        if self.wb is not None and self.wb.window is not None:
            self._sample_writeback(cycle, self.wb, signal)
            self._check_complete(self.wb)

        next_wb = None
        next_wb_pcs = ()
        new_s2 = self.s2 is not None and self.s2.stage1_cycle == cycle - 1
        assert signal["wbEnable"] == (new_s2 and not signal["s2_flush"]), (
            "writeback enable does not match registered S1 transfer"
        )
        if signal["wbEnable"]:
            next_wb = self.s2
            if next_wb.window is not None:
                next_wb_pcs = tuple(read(f"s2_alignedInstrPcVec_{slot}_addr") << 1
                                    for slot in range(_SLOTS))

        if self.s2 is not None and self.s2.window is not None:
            window = self.s2.window
            assert self._metadata("s2", self.s2.requests) == tuple(
                block.exception for block in window.blocks
            ), "S2 exception metadata does not match S1"
            assert read("s2_prevIBufEnqPtr_value") & 3 == window.alignment
            assert not read("s2_prevEndIsHalfRviInfo_valid") and not signal["s2_useUncacheFetch"]
            if signal["s2_fire"]:
                self._sample_delivery(cycle, self.s2)
                self._check_complete(self.s2)
            elif signal["s2_flush"]:
                self.discarded.append((window.identity, cycle, "s2 flush"))

        next_s2 = self.s2
        if signal["s2_fire"] or signal["s2_flush"]:
            next_s2 = None
        if signal["s1_fire"] and not signal["s1_flush"]:
            self._sample_s1(cycle, self.s1)
            next_s2 = self.s1
        next_s1 = None if signal["s1_fire"] or signal["s1_flush"] else self.s1
        if signal["s0_fire"]:
            next_s1 = self._sample_source(cycle)
        self.s1, self.s2, self.wb = next_s1, next_s2, next_wb
        self.wb_pcs = next_wb_pcs
