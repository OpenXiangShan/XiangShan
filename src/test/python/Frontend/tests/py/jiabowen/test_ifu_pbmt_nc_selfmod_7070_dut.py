"""Directed Frontend DUT producers for TODO-02 (#7070 / #7102).

The primary PBMT.NC producer changes a 2-byte ``c.j`` at B into a 4-byte
``jal x0,+8`` while keeping the same architectural target B+8.  The retained
2-byte control and cacheable invalidTaken/recovery control isolate:

* 32-bit NC fetch end position 1 versus stale S3 position 0;
* cacheable PredChecker ``invalidTaken`` recovery and stitched RVI position 0;
* return actual position less than, equal to, and greater than predicted,
  with both RAS-enabled and RAS-disabled equality paths.

Every final scenario is checked through one ``ftqIdx``: full S3 MBTB metadata
(rawHit, position, attribute), effective S3 selection, IFU delivery/writeback,
backend resolve/redirect/commit inputs, and the fixed ISA trace result.  No
design source or shared environment helper is modified by these tests.
"""

from __future__ import annotations

from dataclasses import asdict, replace
import os

import pytest

from env.core.transactions import ProgramImage
from env.model.golden_trace import GoldenTrace, TraceEntry
from env.sequences import LoadProgramSequence
from tests.py.support import uncache_scenarios as uncache
from tests.py.support.pbmt_nc_selfmod_7070 import (
    BLAME_BTB,
    BRANCH_DIRECT,
    BRANCH_INDIRECT,
    BRANCH_NONE,
    C_JR_RA,
    C_NOP,
    MBTB_META_COUNT,
    PAGE_PA,
    PAGE_SIZE,
    PAGE_VA,
    QUIET_EXIT_PA,
    QUIET_EXIT_VA,
    RAS_NONE,
    RAS_POP,
    RET_RVI,
    RETURN_CALL_T0_PA,
    RETURN_CALL_T0_VA,
    RETURN_CALL_T1_VA,
    RETURN_TRAINING_LAPS,
    RVI_NOP,
    S3_FALLTHROUGH,
    S3_ITTAGE,
    S3_MBTB,
    S3_RAS,
    S3_SC,
    S3_TAGE,
    SCENARIOS,
    BpuPerfMeta,
    BranchAttribute,
    BranchObservation,
    MbtbMetaEntry,
    cfi_position_from_halfword_pc,
    encode_c_j,
    encode_jal,
    encode_jal_x0,
    evaluate_blame,
    mbtb_taken_mask_and_oh,
)

_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_IFU = "Frontend_top.Frontend.inner_ifu."
_FTQ = "Frontend_top.Frontend.inner_ftq."
_BPU = "Frontend_top.Frontend.inner_bpu."
_FRONTEND_SIGNAL_PREFIX = "Frontend_top.Frontend."
_OBSERVABLE_IBUF_LANES = 35
_FINAL_QUIET_NOPS = 192
_MAX_CHAIN_EVENTS = 4096
_MAX_S3_PER_FTQ = 32


def _probe_alias_candidates(full: str) -> tuple[str, ...]:
    """Return registered aliases for one canonical probe path.

    The instrumented DUT exposes some buses under their full hierarchical
    path, some under ``inner_ifu.``/``inner_ftq.`` names, and some only through
    the generated flat or ``__Vtogcov__`` aliases.  All candidates are tried in
    a deterministic order; a missing probe still fails closed.
    """

    full = str(full)
    candidates: list[str] = [full]
    if full.startswith("TOP."):
        candidates.append(full[len("TOP."):])
    if full.startswith("Frontend_top.") and not full.startswith(_FRONTEND_SIGNAL_PREFIX):
        candidates.append(full[len("Frontend_top."):])
    if full.startswith(_FRONTEND_SIGNAL_PREFIX):
        rest = full[len(_FRONTEND_SIGNAL_PREFIX):]
        module, _, stem = rest.partition(".")
        candidates.append(rest)
        if module in {"inner_ifu", "inner_ftq", "inner_bpu"}:
            candidates.extend((
                f"{module}.{stem}",
                f"{module}.__Vtogcov__{stem}",
                f"{_FRONTEND_SIGNAL_PREFIX}_{module}_{stem}",
                f"{_FRONTEND_SIGNAL_PREFIX}{module}.__Vtogcov__{stem}",
            ))
            # Only the backend->FTQ inputs have intentional bare direct aliases
            # in the 625 offset inventory.  Never fall back to an arbitrary
            # bare stem: "io_toBpu_commit_valid" would collide with BPU RAS.
            if module == "inner_ftq" and stem.startswith("io_fromBackend_"):
                candidates.append(stem)
            if module == "inner_ifu" and stem.startswith("predChecker."):
                sub = stem[len("predChecker."):]
                candidates.extend((
                    f"{_FRONTEND_SIGNAL_PREFIX}inner_ifu.predChecker.__Vtogcov__{sub}",
                    f"inner_ifu.predChecker.__Vtogcov__{sub}",
                    f"predChecker.{sub}",
                ))
    # Preserve order while deduplicating.
    out: list[str] = []
    seen: set[str] = set()
    for candidate in candidates:
        if not candidate or candidate in seen:
            continue
        seen.add(candidate)
        out.append(candidate)
    return tuple(out)


class _ProbeReader:
    """Resolve and read registered internal probes without silent defaults."""

    def __init__(self, env):
        self.env = env
        self.recorder = getattr(env, "functional_coverage", None)
        self._resolved: dict[str, str] = {}

    def _fallback_read(self, candidate: str) -> int | None:
        pin = getattr(self.env.dut, candidate, None)
        if pin is None:
            getter = getattr(self.env.dut, "GetInternalSignal", None)
            if callable(getter):
                try:
                    pin = getter(candidate)
                except Exception:
                    pin = None
        if pin is None:
            return None
        value = getattr(pin, "value", None)
        if value is None:
            try:
                raw = pin.GetBytes()
                value = int.from_bytes(bytes(raw), byteorder="little", signed=False)
            except Exception:
                return None
        return int(value)

    def get(self, full: str) -> int:
        full = str(full)
        resolved = self._resolved.get(full)
        if resolved is not None:
            if self.recorder is not None:
                value = self.recorder._try_read_dut_signal(self.env.dut, resolved)
            else:
                value = self._fallback_read(resolved)
            if value is None:
                raise AssertionError({
                    "reason": "missing_probe_value",
                    "probe": full,
                    "resolved_path": resolved,
                })
            return int(value)

        candidates = _probe_alias_candidates(full)
        for candidate in candidates:
            if self.recorder is not None:
                value = self.recorder._try_read_dut_signal(self.env.dut, candidate)
            else:
                value = self._fallback_read(candidate)
            if value is not None:
                self._resolved[full] = candidate
                return int(value)
        raise AssertionError({
            "reason": "missing_probe",
            "probe": full,
            "candidates": list(candidates),
        })

    def resolved_path(self, full: str) -> str:
        if full not in self._resolved:
            self.get(full)
        return self._resolved[full]


def _mbtb_entry_from_dict(entry: dict) -> MbtbMetaEntry:
    return MbtbMetaEntry(
        raw_hit=int(entry["raw_hit"]),
        position=int(entry["position"]),
        attribute=BranchAttribute(
            branch_type=int(entry["branch_type"]),
            ras_action=int(entry["ras_action"]),
        ),
    )


def _perf_from_dict(perf: dict) -> BpuPerfMeta:
    return BpuPerfMeta(
        sc_used=int(perf["sc_used"]),
        s1_prediction_position=int(perf["s1_prediction_position"]),
        s1_prediction_taken=int(perf["s1_prediction_taken"]),
        s2_prediction_position=int(perf["s2_prediction_position"]),
        s2_prediction_taken=int(perf["s2_prediction_taken"]),
        s3_prediction_position=int(perf["s3_prediction_position"]),
        s3_prediction_taken=int(perf["s3_prediction_taken"]),
        s3_source=int(perf["s3_source"]),
        s2_override=int(perf["s2_override"]),
        s3_override=int(perf["s3_override"]),
        mbtb_entries=tuple(_mbtb_entry_from_dict(entry) for entry in perf["mbtb"]),
    )


def _perf_dict(perf: BpuPerfMeta) -> dict:
    return {
        "sc_used": int(perf.sc_used),
        "s1_prediction_position": int(perf.s1_prediction_position),
        "s1_prediction_taken": int(perf.s1_prediction_taken),
        "s2_prediction_position": int(perf.s2_prediction_position),
        "s2_prediction_taken": int(perf.s2_prediction_taken),
        "s3_prediction_position": int(perf.s3_prediction_position),
        "s3_prediction_taken": int(perf.s3_prediction_taken),
        "s3_source": int(perf.s3_source),
        "s2_override": int(perf.s2_override),
        "s3_override": int(perf.s3_override),
        "mbtb": [
            {
                "raw_hit": int(entry.raw_hit),
                "position": int(entry.position),
                "branch_type": int(entry.attribute.branch_type),
                "ras_action": int(entry.attribute.ras_action),
            }
            for entry in perf.mbtb_entries
        ],
    }


def _mbtb_entry_dict(entry: MbtbMetaEntry) -> dict:
    return {
        "raw_hit": int(entry.raw_hit),
        "position": int(entry.position),
        "branch_type": int(entry.attribute.branch_type),
        "ras_action": int(entry.attribute.ras_action),
    }


class _ChainRecorder:
    """Capture one live same-ftqIdx S3 -> IFU -> backend -> commit chain."""

    def __init__(self, env, *, watched_starts: set[int], max_events: int = _MAX_CHAIN_EVENTS):
        self.env = env
        self.reader = _ProbeReader(env)
        self._native_perf = any(
            self.reader._fallback_read(path) is not None
            for path in _probe_alias_candidates(_FTQ + "io_fromBpu_perfMeta_scUsed")
        )
        self._s2_predictions = None
        self._ftq_predictions: dict[int, tuple[int, BpuPerfMeta]] = {}
        self.watched_starts = {int(pc) for pc in watched_starts}
        self.max_events = int(max_events)
        self.s3_events: list[dict] = []
        self._s3_by_ftq: dict[tuple[int, int], list[dict]] = {}
        self.ifu_wb_events: list[dict] = []
        self.checker_events: list[dict] = []
        self.ibuf_events: list[dict] = []
        self.redirect_events: list[dict] = []
        self.resolve_events: list[dict] = []
        self.backend_commit_inputs: list[dict] = []
        self.commit_events: list[dict] = []
        self.train_events: list[dict] = []
        self.golden_matches: dict[int, dict] = {}
        self._golden_match_min_cycle: int | None = None
        self.fence_cycles: list[int] = []
        self.sfence_cycles: list[int] = []
        self._signal_paths: dict[str, str] = {}
        # (cycle, metadata) of the S2 packet sampled on the immediately
        # preceding edge.  PredChecker stage2 and wbValid are registered one
        # cycle after that packet, so checker writeback must use this snapshot
        # rather than the S2 registers which may already hold the next packet.
        self._s2_after_edge: tuple[int, dict[str, int]] | None = None
        # s1_prevEndHalfRviInfo is consumed by S1 on edge k and visible on
        # S2/IBuffer after edge k+1.  Keep the prior post-edge snapshot so a
        # delivery at cycle k+1 is paired with the state that constructed it,
        # rather than the next fetch's register value.
        self._s1_prev_half_after_edge: tuple[int, dict[str, int]] | None = None
        self._reset_active = False

    def read(self, full: str) -> int:
        value = self.reader.get(full)
        self._signal_paths[str(full)] = self.reader.resolved_path(str(full))
        return value

    def _append(self, items: list[dict], item: dict) -> None:
        if len(items) < self.max_events:
            items.append(item)

    def _read_mbtb(self, prefix: str, saved: BpuPerfMeta | None = None) -> tuple[MbtbMetaEntry, ...]:
        entries = []
        for index in range(MBTB_META_COUNT):
            bank, way = divmod(index, 5)
            base = prefix + f"{bank}_{way}_"
            # The VBTB way carries hit and position but no attribute through FTQ.
            attr = None
            attr_base = base + "attribute_"
            if not self._native_perf and way == 4:
                if saved is not None:
                    attr = saved.mbtb_entries[index].attribute
                else:
                    attr_base = _BPU + f"s3_mbtbResult_{index}_bits_attribute_"
            entries.append(MbtbMetaEntry(
                raw_hit=self.read(base + "rawHit"),
                position=self.read(base + "position"),
                attribute=attr or BranchAttribute(
                    branch_type=self.read(attr_base + "branchType"),
                    ras_action=self.read(attr_base + "rasAction"),
                ),
            ))
        return tuple(entries)

    def _read_perf(self, prefix: str) -> BpuPerfMeta:
        def r(stem: str) -> int:
            return self.read(prefix + stem)

        entries = self._read_mbtb(prefix + "mbtbMeta_entries_")
        return BpuPerfMeta(
            sc_used=r("scUsed"),
            s1_prediction_position=r("s1Prediction_cfiPosition"),
            s1_prediction_taken=r("s1Prediction_taken"),
            s2_prediction_position=r("s2Prediction_cfiPosition"),
            s2_prediction_taken=r("s2Prediction_taken"),
            s3_prediction_position=r("s3Prediction_cfiPosition"),
            s3_prediction_taken=r("s3Prediction_taken"),
            s3_source=r("bpSource_s3Source"),
            s2_override=r("bpSource_s2Override"),
            s3_override=r("bpSource_s3Override"),
            mbtb_entries=entries,
        )

    def _read_s3_perf_meta(self, cycle: int) -> BpuPerfMeta:
        if self._native_perf:
            return self._read_perf(_FTQ + "io_fromBpu_perfMeta_")

        # S3 retains only part of the earlier predictions in synthesis RTL.
        assert self._s2_predictions is not None and self._s2_predictions[0] == cycle - 1
        _, s1_position, s1_taken, s2_position = self._s2_predictions
        taken = self.read(_BPU + "s3_taken")
        attr = BranchAttribute(
            self.read(_BPU + "s3_firstBlock_attribute_branchType"),
            self.read(_BPU + "s3_firstBlock_attribute_rasAction"),
        )
        sc_used = sum(self.read(_BPU + f"s3_scUsed_{i}") << i for i in range(MBTB_META_COUNT))
        # Bpu.scala s3_predictionSource priority encoder.
        if not taken:
            source = S3_FALLTHROUGH
        elif attr.is_return and self.read(_BPU + "ras.io_enable"):
            source = S3_RAS
        elif attr.is_indirect and not (attr.ras_action & RAS_POP) and self.read(_BPU + "ittage.io_prediction_hit"):
            source = S3_ITTAGE
        elif attr.is_conditional:
            first = sum(self.read(_BPU + f"s3_firstTakenBranchOH_{i}") << i for i in range(MBTB_META_COUNT))
            source = S3_SC if first & sc_used else S3_TAGE
        else:
            source = S3_MBTB
        return BpuPerfMeta(
            sc_used=sc_used,
            s1_prediction_position=s1_position,
            s1_prediction_taken=s1_taken,
            s2_prediction_position=s2_position,
            s2_prediction_taken=self.read(_BPU + "s3_s2Predictions_0_bits_taken"),
            s3_prediction_position=self.read(_BPU + "s3_firstBlock_cfiPosition"),
            s3_prediction_taken=taken,
            s3_source=source,
            s2_override=self.read(_BPU + "s3_s2Override"),
            s3_override=self.read(_BPU + "s3_override"),
            mbtb_entries=self._read_mbtb(_FTQ + "io_fromBpu_meta_bits_resolveMeta_mbtb_entries_"),
        )

    def _read_perf_queue(self, flag: int, value: int) -> BpuPerfMeta:
        if self._native_perf:
            return self._read_perf(_FTQ + f"perfQueue_{value}_bpuPerf_")
        # Check the physical FTQ entry independently of the S3 input snapshot.
        saved = self._ftq_predictions.get(value)
        assert saved is not None and saved[0] == flag, {
            "reason": "missing_s3_generation", "ftq": (flag, value),
        }
        entries = self._read_mbtb(_FTQ + f"metaQueueResolve_{value}_mbtb_entries_", saved[1])
        return replace(saved[1], mbtb_entries=entries)

    def _find_s3_chain(
        self,
        ftq_flag: int,
        ftq_value: int,
        perf: BpuPerfMeta,
        *,
        before_cycle: int | None = None,
    ) -> dict | None:
        key = (int(ftq_flag), int(ftq_value))
        wanted = _perf_dict(perf)
        for summary in reversed(self._s3_by_ftq.get(key, [])):
            if before_cycle is not None and int(summary["cycle"]) >= int(before_cycle):
                continue
            if summary["perf_dict"] == wanted:
                return summary
        return None

    def _capture_s3(self, cycle: int) -> None:
        start_pc = self.read(_BPU + "s3_startPc_dup_0_addr") << 1
        ftq_flag = self.read(_FTQ + "io_fromBpu_s3FtqPtr_flag")
        ftq_value = self.read(_FTQ + "io_fromBpu_s3FtqPtr_value")
        perf = self._read_s3_perf_meta(cycle)
        if not self._native_perf:
            self._ftq_predictions[ftq_value] = (ftq_flag, perf)
        perf_dict = _perf_dict(perf)
        summary = {
            "cycle": int(cycle),
            "kind": "s3",
            "s3_bpu_valid": self.read(_BPU + "s3_valid"),
            "start_pc": int(start_pc),
            "ftq_flag": int(ftq_flag),
            "ftq_value": int(ftq_value),
            "predicted_position": self.read(_BPU + "s3_firstBlock_cfiPosition"),
            "predicted_branch_type": self.read(_BPU + "s3_firstBlock_attribute_branchType"),
            "predicted_ras_action": self.read(_BPU + "s3_firstBlock_attribute_rasAction"),
            "predicted_taken": self.read(_BPU + "s3_taken"),
            "ras_enable": self.read(_BPU + "ras.io_enable"),
            "taken_mask": sum(
                self.read(_BPU + f"s3_takenMask_{index}") << index
                for index in range(10)
            ),
            "first_taken_oh": sum(
                self.read(_BPU + f"s3_firstTakenBranchOH_{index}") << index
                for index in range(10)
            ),
            "s2_override": int(perf.s2_override),
            "s3_override": int(perf.s3_override),
            "s3_source": int(perf.s3_source),
            "s1_prediction_position": int(perf.s1_prediction_position),
            "s2_prediction_position": int(perf.s2_prediction_position),
            "s3_prediction_position": int(perf.s3_prediction_position),
            "bp_pred_position": int(perf.bp_pred_position),
            "bp_pred_taken": int(perf.bp_pred_taken),
            "mbtb_meta": list(perf_dict["mbtb"]),
            "perf_dict": perf_dict,
        }
        key = (int(ftq_flag), int(ftq_value))
        entries = self._s3_by_ftq.setdefault(key, [])
        entries.append(summary)
        if len(entries) > _MAX_S3_PER_FTQ:
            del entries[0:len(entries) - _MAX_S3_PER_FTQ]
        if int(start_pc) in self.watched_starts:
            self._append(self.s3_events, summary)

    def _capture_checker(self, cycle: int) -> None:
        checker_base = _IFU + "predChecker.io_resp_stage2Out_checkerRedirect_"
        self._append(self.checker_events, {
            "cycle": int(cycle),
            "kind": "checker_redirect",
            "target": self.read(checker_base + "bits_target_addr") << 1,
            "taken": self.read(checker_base + "bits_taken"),
            "invalid_taken": self.read(checker_base + "bits_invalidTaken"),
            "not_cfi_taken": self.read(checker_base + "bits_notCfiTaken"),
            "is_rvc": self.read(checker_base + "bits_isRVC"),
            "block_sel": self.read(checker_base + "bits_blockSel"),
            "is_cross_block": self.read(checker_base + "bits_isCrossBlockInstr"),
            "attr_type": self.read(checker_base + "bits_attribute_branchType"),
            "attr_ras": self.read(checker_base + "bits_attribute_rasAction"),
            "end_offset": self.read(checker_base + "bits_endOffset"),
        })

    def _capture_ifu_wb(self, cycle: int) -> None:
        base = _IFU + "io_toFtq_wbRedirect_"
        checker_base = _IFU + "predChecker.io_resp_stage2Out_checkerRedirect_"
        checker_valid = self.read(checker_base + "valid")
        wb_from_checker = self.read(_IFU + "wbValid")
        if wb_from_checker == 1 and checker_valid != 1:
            raise AssertionError({
                "reason": "checker_writeback_missing_checker_redirect",
                "cycle": int(cycle),
            })
        if wb_from_checker == 1:
            assert self._s2_after_edge is not None, {
                "reason": "checker_writeback_missing_previous_s2",
                "cycle": int(cycle),
            }
            s2_cycle, s2_meta = self._s2_after_edge
            assert int(s2_cycle) == int(cycle) - 1, {
                "reason": "checker_writeback_s2_not_adjacent",
                "cycle": int(cycle),
                "s2_cycle": int(s2_cycle),
            }
        else:
            # uncacheFlushWb is combinational from the current S2 packet.
            s2_meta = {
                "use_uncache": self.read(_IFU + "s2_useUncacheFetch"),
                "pbmt": self.read(_IFU + "s2_icacheMeta_0_itlbPbmt"),
                "pmp_mmio": self.read(_IFU + "s2_icacheMeta_0_pmpMmio"),
            }
        wb = {
            "cycle": int(cycle),
            "kind": "ifu_writeback",
            "wb_from_checker": int(wb_from_checker),
            "ftq_flag": self.read(base + "bits_ftqIdx_flag"),
            "ftq_value": self.read(base + "bits_ftqIdx_value"),
            "pc": self.read(base + "bits_pc"),
            "taken": self.read(base + "bits_taken"),
            "is_mispred": self.read(base + "bits_isMisPred"),
            "can_train": self.read(base + "bits_canTrain"),
            "ftq_offset": self.read(base + "bits_ftqOffset"),
            "is_rvc": self.read(base + "bits_isRVC"),
            "attr_type": self.read(base + "bits_attribute_branchType"),
            "attr_ras": self.read(base + "bits_attribute_rasAction"),
            "target": self.read(base + "bits_target"),
            "s2_use_uncache": s2_meta["use_uncache"],
            "s2_pbmt": s2_meta["pbmt"],
            "s2_pmp_mmio": s2_meta["pmp_mmio"],
            "first_half_valid": self.read(_IFU + "wbFirstEndHalfRvi_valid"),
            "first_half_pc": self.read(_IFU + "wbFirstEndHalfRvi_bits_pc_addr") << 1,
            "first_half_data": self.read(_IFU + "wbFirstEndHalfRvi_bits_data"),
        }
        self._append(self.ifu_wb_events, wb)

    def _capture_ifu_delivery(self, cycle: int) -> None:
        enq = self.read(_IFU + "io_toIBuffer_bits_enqEnable")
        valid = self.read(_IFU + "io_toIBuffer_bits_valid")
        fire_mask = int(enq) & int(valid)
        if not fire_mask:
            return
        prev_half = self._s1_prev_half_after_edge
        assert prev_half is not None, {
            "reason": "previous_cycle_s1_prev_half_missing",
            "cycle": int(cycle),
        }
        prev_cycle, prev_half_state = prev_half
        assert int(prev_cycle) == int(cycle) - 1, {
            "reason": "s1_prev_half_snapshot_not_adjacent",
            "cycle": int(cycle),
            "snapshot_cycle": int(prev_cycle),
        }
        lanes = []
        for lane in range(_OBSERVABLE_IBUF_LANES):
            if not ((fire_mask >> lane) & 1):
                continue
            lanes.append({
                "lane": lane,
                "pc": self.read(_IFU + f"s2_alignedInstrPcVec_{lane}_addr") << 1,
                "instr": self.read(_IFU + f"io_toIBuffer_bits_instrs_{lane}"),
                "is_rvc": self.read(_IFU + f"io_toIBuffer_bits_isRvc_{lane}"),
                "ftq_flag": self.read(_IFU + f"io_toIBuffer_bits_ftqPtr_{lane}_flag"),
                "ftq_value": self.read(_IFU + f"io_toIBuffer_bits_ftqPtr_{lane}_value"),
                "end_offset": self.read(
                    _IFU + f"io_toIBuffer_bits_instrEndOffset_{lane}_offset"
                ),
                "pred_taken": self.read(
                    _IFU + f"io_toIBuffer_bits_instrEndOffset_{lane}_predTaken"
                ),
                "s2_data": self.read(_IFU + f"s2_alignedInstrVec_{lane}_data"),
                "s2_is_rvc": self.read(_IFU + f"s2_alignedInstrVec_{lane}_isRvc"),
                "s2_end_offset": self.read(_IFU + f"s2_alignedInstrVec_{lane}_endOffset"),
                "s2_pred_taken": self.read(_IFU + f"s2_alignedInstrVec_{lane}_isPredTaken"),
                "s2_invalid_taken": self.read(
                    _IFU + f"s2_alignedInstrVec_{lane}_invalidTaken"
                ),
                "branch_type": self.read(
                    _IFU + f"s2_alignedPdInfoVec_{lane}_brAttribute_branchType"
                ),
                "ras_action": self.read(
                    _IFU + f"s2_alignedPdInfoVec_{lane}_brAttribute_rasAction"
                ),
            })
        self._append(self.ibuf_events, {
            "cycle": int(cycle),
            "kind": "ibuffer_delivery",
            "enq_enable": int(enq),
            "valid_mask": int(valid),
            "untracked_lane_mask": int(fire_mask) >> _OBSERVABLE_IBUF_LANES,
            "s2_valid": self.read(_IFU + "s2_valid_valid"),
            "s2_fire": self.read(_IFU + "s2_fire"),
            "s2_flush": self.read(_IFU + "s2_flush"),
            "s2_use_uncache": self.read(_IFU + "s2_useUncacheFetch"),
            "s2_pbmt": self.read(_IFU + "s2_icacheMeta_0_itlbPbmt"),
            "s2_pmp_mmio": self.read(_IFU + "s2_icacheMeta_0_pmpMmio"),
            "fetch0_ftq_flag": self.read(_IFU + "s2_fetchBlock_0_ftqIdx_flag"),
            "fetch0_ftq_value": self.read(_IFU + "s2_fetchBlock_0_ftqIdx_value"),
            "fetch0_start_pc": self.read(_IFU + "s2_fetchBlock_0_startVAddr_addr") << 1,
            "s1_prev_half_valid": int(prev_half_state["valid"]),
            "s1_prev_half_pc": int(prev_half_state["pc"]),
            "s1_prev_half_data": int(prev_half_state["data"]),
            "lanes": lanes,
        })

    def _capture_redirect(self, cycle: int) -> None:
        if self.read(_FTQ + "redirect_1_valid") != 1:
            raise AssertionError("backendRedirect_valid high with redirect_1_valid low")
        if self._native_perf:
            pc_hw = self.read(_FTQ + "redirect_1_bits_pc")
        else:
            ahead = self.read(_FTQ + "aheadIdxMatch")
            pc_hw = self.read(_FTQ + ("io_fromBackend_redirect_bits_pc" if ahead else "redirectReg_bits_pc")) >> 1
        ftq_offset = self.read(_FTQ + "redirect_1_bits_ftqOffset")
        ftq_flag = self.read(_FTQ + "redirect_1_bits_ftqIdx_flag")
        ftq_value = self.read(_FTQ + "redirect_1_bits_ftqIdx_value")
        branch_type = self.read(_FTQ + "io_toBpu_redirect_bits_attribute_branchType")
        ras_action = self.read(_FTQ + "io_toBpu_redirect_bits_attribute_rasAction")
        taken = self.read(_FTQ + "io_toBpu_redirect_bits_taken")
        target_halfword = self.read(_FTQ + "io_toBpu_redirect_bits_target_addr")
        actual_position = cfi_position_from_halfword_pc(pc_hw, ftq_offset)
        if self._native_perf:
            rtl_cfi_position = self.read(_FTQ + "redirectCfiOffset_fullPosition")
        else:
            cfi_pc = self.read(_FTQ + "io_toBpu_redirect_bits_cfiPc_addr")
            rtl_cfi_position = (cfi_pc - (pc_hw & ~0xF)) & 0x1F

        perf = self._read_perf_queue(ftq_flag, ftq_value)
        perf_dict = _perf_dict(perf)
        s3 = self._find_s3_chain(ftq_flag, ftq_value, perf, before_cycle=int(cycle))
        ras_enable = (
            int(s3["ras_enable"]) if s3 is not None
            else self.read(_BPU + "ras.io_enable")
        )
        branch = BranchObservation(
            position=int(actual_position),
            attribute=BranchAttribute(int(branch_type), int(ras_action)),
            taken=int(taken),
            target=int(target_halfword) << 1,
        )
        decision = evaluate_blame(perf, branch, ras_enable=ras_enable, en=1)

        consistency_errors = []
        if int(actual_position) != int(rtl_cfi_position):
            consistency_errors.append({
                "field": "redirect_cfi_position",
                "model": int(actual_position),
                "rtl": int(rtl_cfi_position),
            })
        # Synthesis builds remove the performance-only blame circuit.
        rtl_evidence = None
        if self._native_perf:
            base = _FTQ + "perf_backendRedirectBlame"
            rtl_evidence = {
                "pred_cfi_position": self.read(base + "_pred_cfiPosition"),
                "match_mask": [self.read(base + f"_isMatchMask_{i}") for i in range(MBTB_META_COUNT)],
                "match_branch_oh": self.read(base + "_matchBranchOH_enc"),
                "match_branch_use_sc": self.read(base + "_matchBranchUseSc"),
                "blame": self.read(base),
            }
            expected = {
                "pred_cfi_position": decision.bp_pred_position,
                "match_mask": list(decision.match_mask),
                "match_branch_oh": 0 if decision.match_branch_index is None else 1 << decision.match_branch_index,
                "match_branch_use_sc": decision.match_branch_use_sc,
                "blame": decision.blame,
            }
            for field, value in expected.items():
                if value != rtl_evidence[field]:
                    consistency_errors.append({"field": field, "model": value, "rtl": rtl_evidence[field]})

        self._append(self.redirect_events, {
            "cycle": int(cycle),
            "kind": "backend_redirect",
            "ftq_flag": int(ftq_flag),
            "ftq_value": int(ftq_value),
            "pc_halfword": int(pc_hw),
            "pc": int(pc_hw) << 1,
            "ftq_offset": int(ftq_offset),
            "actual_position": int(actual_position),
            "rtl_cfi_position": int(rtl_cfi_position),
            "branch_type": int(branch_type),
            "ras_action": int(ras_action),
            "taken": int(taken),
            "target": int(target_halfword) << 1,
            "ras_enable": int(ras_enable),
            "perf_dict": perf_dict,
            "metadata_source": "perfQueue" if self._native_perf else "S3 + metaQueueResolve",
            "perf_queue": {
                **perf_dict,
                "bp_pred_position": int(perf.bp_pred_position),
                "bp_pred_taken": int(perf.bp_pred_taken),
            },
            "s3_chain": s3,
            "decision": {
                **asdict(decision),
                "asserted_pos_error": decision.asserted_pos_error,
                "asserted_ret_error": decision.asserted_ret_error,
                "asserted_legacy_pos_error": decision.asserted_legacy_pos_error,
            },
            "rtl_blame": rtl_evidence,
            "rtl_consistency_errors": consistency_errors,
        })

    def _capture_resolve(self, cycle: int, channel: int) -> None:
        base = _FTQ + f"io_fromBackend_resolve_{channel}_"
        if self.read(base + "valid") != 1:
            return
        self._append(self.resolve_events, {
            "cycle": int(cycle),
            "kind": "backend_resolve",
            "channel": int(channel),
            "ftq_flag": self.read(base + "bits_ftqIdx_flag"),
            "ftq_value": self.read(base + "bits_ftqIdx_value"),
            "ftq_offset": self.read(base + "bits_ftqOffset"),
            "pc": self.read(base + "bits_pc_addr") << 1,
            "target": self.read(base + "bits_target_addr") << 1,
            "taken": self.read(base + "bits_taken"),
            "mispredict": self.read(base + "bits_mispredict"),
            "branch_type": self.read(base + "bits_attribute_branchType"),
            "ras_action": self.read(base + "bits_attribute_rasAction"),
        })

    def _capture_commit(self, cycle: int) -> None:
        # The FTQ->BPU commit output is not individually registered in the
        # 625 offset inventory, and the bare "io_toBpu_commit_valid" alias in
        # the signals section belongs to BPU RAS.  Reconstruct the FTQ commit
        # exactly from the RTL expression on registered pointers and the
        # top-level backend commit input:
        #   commit = (commitPtr.flag ^ robCommitPtr.flag) ^
        #            (commitPtr.value <= robCommitPtr.value)
        commit_flag = self.read(_FTQ + "commitPtr_ptrs_0_flag")
        commit_value = self.read(_FTQ + "commitPtr_ptrs_0_value")
        backend_valid = self.read(_FTQ + "io_fromBackend_commit_valid")
        backend_flag = self.read(_FTQ + "io_fromBackend_commit_bits_flag")
        backend_value = self.read(_FTQ + "io_fromBackend_commit_bits_value")
        if backend_valid == 1:
            rob_flag = int(backend_flag)
            rob_value = int(backend_value)
            self._append(self.backend_commit_inputs, {
                "cycle": int(cycle),
                "kind": "backend_commit_input",
                "ftq_flag": int(backend_flag),
                "ftq_value": int(backend_value),
            })
        else:
            rob_flag = self.read(_FTQ + "robCommitPtr_r_flag")
            rob_value = self.read(_FTQ + "robCommitPtr_r_value")
        commit = bool(
            (int(commit_flag) ^ int(rob_flag))
            ^ int(int(commit_value) <= int(rob_value))
        )
        if not commit:
            return
        perf = self._read_perf_queue(commit_flag, commit_value)
        perf_dict = _perf_dict(perf)
        self._append(self.commit_events, {
            "cycle": int(cycle),
            "kind": "ftq_to_bpu_commit",
            "commit_ptr_flag": int(commit_flag),
            "commit_ptr_value": int(commit_value),
            "from_backend_valid": int(backend_valid),
            "from_backend_flag": int(backend_flag),
            "from_backend_value": int(backend_value),
            "rob_commit_flag": int(rob_flag),
            "rob_commit_value": int(rob_value),
            "perf_dict": perf_dict,
            "metadata_source": "perfQueue" if self._native_perf else "S3 + metaQueueResolve",
            "perf_queue": {
                **perf_dict,
                "bp_pred_position": int(perf.bp_pred_position),
                "bp_pred_taken": int(perf.bp_pred_taken),
            },
            "s3_chain": self._find_s3_chain(
                commit_flag, commit_value, perf, before_cycle=int(cycle)
            ),
        })

    def _capture_train(self, cycle: int) -> None:
        if self.read(_FTQ + "io_toBpu_train_valid") != 1:
            return
        branches = []
        base = _FTQ + "io_toBpu_train_bits_branches_"
        for index in range(8):
            if self.read(base + f"{index}_valid") != 1:
                continue
            branches.append({
                "slot": index,
                "position": self.read(base + f"{index}_bits_cfiPosition"),
                "taken": self.read(base + f"{index}_bits_taken"),
                "mispredict": self.read(base + f"{index}_bits_mispredict"),
                "branch_type": self.read(base + f"{index}_bits_attribute_branchType"),
                "ras_action": self.read(base + f"{index}_bits_attribute_rasAction"),
            })
        if branches:
            self._append(self.train_events, {
                "cycle": int(cycle),
                "kind": "bpu_train",
                "branches": branches,
            })

    def _start_fence_epoch(self, cycle: int) -> None:
        # Record the pulse without dropping in-flight observations.  The
        # backend redirect is driven a few cycles later, so pre-flush S3 /
        # writeback traffic may still appear after the pulse.  Scenario checks
        # filter by fence time and bind the initial S3 to the exact FTQ
        # generation that produced the invalidTaken writeback.
        self.fence_cycles.append(int(cycle))

    def _read_pre_drive_pin(self, *, name: str, full: str) -> int:
        # The recorder's normal read path uses the per-cycle smoked snapshot.
        # A pre-drive callback runs before that snapshot is refreshed, so read
        # the bound top-level XData pin directly to avoid stale-cycle cache
        # hits.  Pure unit tests may provide no DUT and override read().
        dut = getattr(self.env, "dut", None)
        pin = getattr(dut, name, None) if dut is not None else None
        if pin is not None:
            value = getattr(pin, "value", None)
            if value is not None:
                self._signal_paths[full] = full
                return int(value)
        return self.read(full)

    def clear_arch_matches(self, *, min_cycle: int | None = None) -> None:
        self.golden_matches.clear()
        self._golden_match_min_cycle = (
            None if min_cycle is None else int(min_cycle)
        )

    def _capture_golden_matches(self, cycle: int) -> None:
        model = getattr(self.env, "backend_model", None)
        queue = getattr(model, "_cfvec_queue", ())
        for entry in list(queue):
            index = getattr(entry, "golden_index", None)
            if index is None:
                continue
            if (
                str(getattr(entry, "path_state", "")) != "correct"
                or str(getattr(entry, "golden_match_state", "")) != "matched"
            ):
                continue
            entry_cycle = int(getattr(entry, "cycle", cycle))
            if (
                self._golden_match_min_cycle is not None
                and entry_cycle < int(self._golden_match_min_cycle)
            ):
                continue
            self.golden_matches[int(index)] = {
                "cycle": entry_cycle,
                "pc": int(entry.pc),
                "instr": int(entry.instr),
                "is_rvc": bool(entry.is_rvc),
            }

    def observe_inputs(self, cycle: int, _active_env) -> None:
        """Sample top-level inputs before the environment drives the next cycle.

        Cycle observers run after backend inputs are driven for the following
        rising edge.  Reading io_fencei/io_sfence_valid there would classify a
        pulse one cycle early relative to post-edge internal S2/S3 state.  The
        pre-drive observer sees the inputs that were actually sampled on the
        current edge, matching the waveform/postgate time base.
        """

        cycle = int(cycle)
        self._reset_active = self._read_pre_drive_pin(
            name="reset", full="Frontend_top.reset"
        ) == 1
        if self._reset_active:
            self._ftq_predictions.clear()
            self._s2_predictions = None
            self._s1_prev_half_after_edge = None
            self._s2_after_edge = None
            return
        if self._read_pre_drive_pin(
            name="io_sfence_valid", full="Frontend_top.io_sfence_valid"
        ) == 1:
            self.sfence_cycles.append(cycle)
        if self._read_pre_drive_pin(
            name="io_fencei", full="Frontend_top.io_fencei"
        ) == 1:
            self._start_fence_epoch(cycle)

    def observe(self, cycle: int, _active_env) -> None:
        cycle = int(cycle)
        if self._reset_active:
            return
        self._capture_golden_matches(cycle)

        # Capture perfQueue consumers before appending S3 of this cycle: the
        # register observed after edge k reflects the S3 accepted earlier.
        if self.read(_FTQ + "backendRedirect_valid") == 1:
            self._capture_redirect(cycle)
        checker_valid = self.read(
            _IFU + "predChecker.io_resp_stage2Out_checkerRedirect_valid"
        )
        if checker_valid == 1:
            self._capture_checker(cycle)
        if self.read(_IFU + "io_toFtq_wbRedirect_valid") == 1:
            self._capture_ifu_wb(cycle)
        if (
            self.read(_IFU + "io_toIBuffer_valid") == 1
            and self.read(_IFU + "io_toIBuffer_ready") == 1
        ):
            self._capture_ifu_delivery(cycle)
        for channel in range(3):
            self._capture_resolve(cycle, channel)
        self._capture_commit(cycle)
        self._capture_train(cycle)
        if self.read(_FTQ + "io_fromBpu_meta_valid") == 1:
            self._capture_s3(cycle)
        if not self._native_perf and self.read(_BPU + "s2_valid"):
            self._s2_predictions = (
                cycle,
                self.read(_BPU + "s2_s1Predictions_0_bits_cfiPosition"),
                self.read(_BPU + "s2_s1Predictions_0_bits_taken"),
                self.read(_BPU + "s2_firstBlock_cfiPosition"),
            )
        if self.read(_IFU + "s2_valid_valid") == 1:
            self._s2_after_edge = (cycle, {
                "use_uncache": self.read(_IFU + "s2_useUncacheFetch"),
                "pbmt": self.read(_IFU + "s2_icacheMeta_0_itlbPbmt"),
                "pmp_mmio": self.read(_IFU + "s2_icacheMeta_0_pmpMmio"),
            })
        else:
            self._s2_after_edge = None
        self._s1_prev_half_after_edge = (cycle, {
            "valid": self.read(_IFU + "s1_prevEndHalfRviInfo_valid"),
            "pc": self.read(_IFU + "s1_prevEndHalfRviInfo_bits_pc_addr") << 1,
            "data": self.read(_IFU + "s1_prevEndHalfRviInfo_bits_data"),
        })

    def begin_final_phase(self) -> None:
        """Drop training epochs before the transition begins.

        Training evidence is copied by the caller first.  Keeping events that
        occur during the fence.i redirect and after release ensures the initial
        stale S3/invalidTaken sequence is captured.
        """

        self.s3_events.clear()
        self._s3_by_ftq.clear()
        self.ifu_wb_events.clear()
        self.checker_events.clear()
        self.ibuf_events.clear()
        self.redirect_events.clear()
        self.resolve_events.clear()
        self.backend_commit_inputs.clear()
        self.commit_events.clear()
        self.train_events.clear()
        self.golden_matches.clear()
        self._golden_match_min_cycle = None
        self.fence_cycles.clear()
        self.sfence_cycles.clear()
        self._s2_after_edge = None

    def s3_records(self, start_pc: int | None = None) -> list[dict]:
        all_events = [
            event for events in self._s3_by_ftq.values() for event in events
        ]
        all_events.sort(key=lambda event: int(event["cycle"]))
        if start_pc is None:
            return all_events
        return [event for event in all_events if int(event["start_pc"]) == int(start_pc)]

    def find_backend_commit(
        self, event: dict
    ) -> tuple[dict | None, dict | None]:
        key = (int(event["ftq_flag"]), int(event["ftq_value"]))
        inputs = [
            item for item in self.backend_commit_inputs
            if (int(item["ftq_flag"]), int(item["ftq_value"])) == key
            and int(item["cycle"]) >= int(event["cycle"])
        ]
        commits = [
            item for item in self.commit_events
            if (int(item["commit_ptr_flag"]), int(item["commit_ptr_value"])) == key
            and item["perf_dict"] == event["perf_dict"]
            and int(item["cycle"]) >= int(event["cycle"])
        ]
        if not inputs or not commits:
            return (inputs[0] if inputs else None, commits[0] if commits else None)
        backend_commit = min(inputs, key=lambda item: int(item["cycle"]))
        ftq_commit = min(commits, key=lambda item: int(item["cycle"]))
        return backend_commit, ftq_commit

    def signal_paths(self) -> dict[str, str]:
        return dict(sorted(self._signal_paths.items()))


def _has_raw_hit(
    event: dict,
    *,
    position: int,
    branch_type: int,
    ras_action: int,
) -> bool:
    return any(
        int(entry["raw_hit"]) == 1
        and int(entry["position"]) == int(position)
        and int(entry["branch_type"]) == int(branch_type)
        and int(entry["ras_action"]) == int(ras_action)
        for entry in event.get("mbtb_meta", [])
    )


def _wait_until(env, predicate, *, max_cycles: int, reason: str, diagnostics) -> None:
    for _ in range(int(max_cycles)):
        env.step(1)
        if predicate():
            return
    raise AssertionError({
        "reason": reason,
        "cycles": int(max_cycles),
        "diagnostics": diagnostics() if callable(diagnostics) else diagnostics,
    })


def _write_u32(payload: bytearray, va: int, value: int) -> None:
    offset = int(va) - PAGE_VA
    payload[offset:offset + 4] = int(value).to_bytes(4, "little")


def _direct_position_program() -> bytes:
    """Return the direct c.j loop at B and B+8."""

    payload = bytearray(C_NOP.to_bytes(2, "little") * (PAGE_SIZE // 2))
    _write_u32(payload, PAGE_VA, encode_c_j(8) | (C_NOP << 16))
    _write_u32(payload, PAGE_VA + 8, encode_c_j(-8) | (C_NOP << 16))
    return bytes(payload)


def _direct_training_trace(laps: int = 64) -> GoldenTrace:
    entries: list[TraceEntry] = []
    for _ in range(int(laps)):
        for pc, instruction, target in (
            (PAGE_VA, encode_c_j(8), PAGE_VA + 8),
            (PAGE_VA + 8, encode_c_j(-8), PAGE_VA),
        ):
            entries.append(TraceEntry(
                len(entries), pc, instruction, 2, "jump", True, target,
            ))
    return GoldenTrace(entries)


def _direct_final_trace(laps: int = 64) -> GoldenTrace:
    entries: list[TraceEntry] = []
    for _ in range(int(laps)):
        for pc, instruction, size, kind, target in (
            (PAGE_VA, encode_jal_x0(8), 4, "jump", PAGE_VA + 8),
            (PAGE_VA + 8, encode_c_j(-8), 2, "jump", PAGE_VA),
        ):
            entries.append(TraceEntry(
                len(entries), pc, instruction, size, kind, True, target,
            ))
    return GoldenTrace(entries)


def _return_position_program(second_offset: int) -> bytes:
    """Legal call/return training loop with architectural x1 values.

    T1: ``jal x1, B+second`` sets x1=T0 and calls the second return.
    T0: ``jal x1, B`` sets x1=QUIET and calls the first return.
    QUIET: ``jal x0, T1`` loops back for MBTB training.
    """

    if second_offset not in (2, 4):
        raise ValueError("second_offset must be 2 or 4")
    payload = bytearray(C_NOP.to_bytes(2, "little") * (PAGE_SIZE // 2))
    payload[0:2] = int(C_JR_RA).to_bytes(2, "little")
    payload[int(second_offset):int(second_offset) + 2] = int(C_JR_RA).to_bytes(2, "little")
    _write_u32(
        payload,
        RETURN_CALL_T1_VA,
        encode_jal(1, (PAGE_VA + int(second_offset)) - RETURN_CALL_T1_VA),
    )
    _write_u32(
        payload,
        RETURN_CALL_T0_VA,
        encode_jal(1, PAGE_VA - RETURN_CALL_T0_VA),
    )
    _write_u32(
        payload,
        QUIET_EXIT_VA,
        encode_jal_x0(RETURN_CALL_T1_VA - QUIET_EXIT_VA),
    )
    return bytes(payload)


def _return_training_trace(
    second_offset: int,
    *,
    laps: int = RETURN_TRAINING_LAPS,
) -> GoldenTrace:
    if second_offset not in (2, 4):
        raise ValueError("second_offset must be 2 or 4")
    entries: list[TraceEntry] = []
    for _ in range(int(laps)):
        for pc, instruction, size, kind, target in (
            (
                RETURN_CALL_T1_VA,
                encode_jal(1, (PAGE_VA + int(second_offset)) - RETURN_CALL_T1_VA),
                4,
                "call",
                PAGE_VA + int(second_offset),
            ),
            (
                PAGE_VA + int(second_offset),
                C_JR_RA,
                2,
                "ret",
                RETURN_CALL_T0_VA,
            ),
            (
                RETURN_CALL_T0_VA,
                encode_jal(1, PAGE_VA - RETURN_CALL_T0_VA),
                4,
                "call",
                PAGE_VA,
            ),
            (
                PAGE_VA,
                C_JR_RA,
                2,
                "ret",
                QUIET_EXIT_VA,
            ),
            (
                QUIET_EXIT_VA,
                encode_jal_x0(RETURN_CALL_T1_VA - QUIET_EXIT_VA),
                4,
                "jump",
                RETURN_CALL_T1_VA,
            ),
        ):
            entries.append(TraceEntry(
                len(entries), pc, instruction, size, kind, True, target,
            ))
    return GoldenTrace(entries)


def _return_final_trace(relation: str) -> GoldenTrace:
    """Final trace after replacing QUIET with NOPs and optionally T0."""

    entries: list[TraceEntry] = []
    if relation == "eq":
        entries.extend((
            TraceEntry(
                0,
                RETURN_CALL_T0_VA,
                encode_jal(1, (PAGE_VA + 2) - RETURN_CALL_T0_VA),
                4,
                "call",
                True,
                PAGE_VA + 2,
            ),
            TraceEntry(
                1,
                PAGE_VA + 2,
                C_JR_RA,
                2,
                "ret",
                True,
                QUIET_EXIT_VA,
            ),
        ))
    else:
        entries.extend((
            TraceEntry(
                0,
                RETURN_CALL_T0_VA,
                encode_jal(1, PAGE_VA - RETURN_CALL_T0_VA),
                4,
                "call",
                True,
                PAGE_VA,
            ),
            TraceEntry(
                1,
                PAGE_VA,
                RET_RVI,
                4,
                "ret",
                True,
                QUIET_EXIT_VA,
            ),
        ))
    entries.append(TraceEntry(
        len(entries), QUIET_EXIT_VA, RVI_NOP, 4, "normal", False, None,
    ))
    for index in range(_FINAL_QUIET_NOPS):
        entries.append(TraceEntry(
            len(entries),
            QUIET_EXIT_VA + 4 + 2 * index,
            C_NOP,
            2,
            "normal",
            False,
            None,
        ))
    return GoldenTrace(entries)


def _prepare_mapped_page(
    env,
    *,
    pa: int,
    payload: bytes,
    pbmt: int,
    reset_vector: int,
    ras_enable: int,
    training_trace: GoldenTrace,
) -> None:
    """Configure SV39, PMA/PMP and BPU while PTW ready is held low."""

    env.page_table.clear()
    env.page_table.map_page(PAGE_VA >> 12, int(pa) >> 12, v=1, r=1, x=1, pbmt=int(pbmt))
    env.ptw_agent.configure(
        mode="sv39",
        response_source="model",
        compare_drive_source="model",
        req_ready_strategy="periodic",
        req_ready_high_cycles=0,
        req_ready_low_cycles=1,
    )
    LoadProgramSequence(
        image=ProgramImage(payload=payload, base_addr=int(pa)),
        step_cycles=0,
    ).run(env)
    env.uncache_agent.configure(latency=4, mmio_latency=4)
    env.icache_agent.configure(
        hit_latency=1, miss_latency=2, miss_rate=0.0, seed=0x7070
    )
    uncache._initialize_sv39_fetch(env, reset_vector=int(reset_vector))
    env.step(8)
    uncache._configure_exec_pmp_4k(env, base_addr=int(pa))
    uncache._configure_exec_cacheable_pma_4k(env, base_addr=int(pa))
    env.set_bp_ctrl_enable(
        # S1 consumes MicroBtb prediction bits even when its valid output is gated.
        ubtb_enable=1,
        abtb_enable=0,
        mbtb_enable=1,
        tage_enable=0,
        sc_enable=0,
        ittage_enable=0,
        ras_enable=int(ras_enable),
    )
    env.step(4)
    env.monitor.clear()
    env.monitor.set_expected_pc(int(reset_vector))
    env.backend_model.set_golden_trace(training_trace)
    env.backend_model.set_can_accept(1)
    env.ptw_agent.configure(req_ready_strategy="always")


def _transition_after_selfmod(
    env,
    *,
    replacements: tuple[tuple[int, int], ...],
    redirect_target: int,
    transaction_id: str,
    final_trace: GoldenTrace,
    remap_pbmt: int | None = None,
    bind_live_source_ftq: bool = False,
) -> None:
    """Drive a real fence.i, patch backing memory before redirect, retarget ISA trace."""

    # Once canAccept falls, no new cfVec source can enter the backend.
    fence_source_ftq = _live_fence_source_ftq(env) if bind_live_source_ftq else None
    env.backend_model.set_can_accept(0)
    env.step(2)
    assert not env.monitor.get_errors(), env.monitor.get_errors()
    # golden_trace currently forces auto_bin; only the explicit fence.i
    # transaction requires the explicit-injection-capable mode.
    env.backend_model.set_backend_mode("auto_python")

    if remap_pbmt is not None:
        uncache._remap_sv39_page_pbmt(
            env, vaddr=PAGE_VA, paddr=PAGE_PA, pbmt=int(remap_pbmt)
        )
        uncache._pulse_sfence(env, addr=PAGE_VA, rs1=1, rs2=0, cycles=1)
        env.step(4)
        assert not env.monitor.get_errors(), env.monitor.get_errors()

    fence_kwargs = {}
    if fence_source_ftq is not None:
        fence_kwargs = {
            "source_ftq_flag": int(fence_source_ftq["ftq_flag"]),
            "source_ftq_value": int(fence_source_ftq["ftq_value"]),
            "source_ftq_offset": int(fence_source_ftq["ftq_offset"]),
        }
    transaction = env.issue_fence_i(
        transaction_id=str(transaction_id),
        target_pc=int(redirect_target),
        **fence_kwargs,
        delay_cycles=0,
        redirect_delay_cycles=2,
        timeout_cycles=72,
    )
    env.wait_fence_i_drive(transaction, max_cycles=72)
    # The ICache has seen the fence.i pulse; let it propagate through the
    # registered Frontend input before replacing the backing bytes.
    env.step(2)
    for address, value in replacements:
        env.memory.write_u32(int(address), int(value))

    env.backend_model.set_golden_trace(final_trace)
    env.monitor.clear()
    env.monitor.set_expected_pc(int(redirect_target))
    env.wait_fence_i(transaction, max_cycles=72)
    env.step(2)
    env.backend_model.set_can_accept(1)


def _live_fence_source_ftq(env, *, max_wait_cycles: int = 16) -> dict:
    """Return a live, non-stale FTQ context for an explicit fence.i redirect."""

    model = env.backend_model
    for attempt in range(int(max_wait_cycles) + 1):
        context = model._latest_non_stale_redirect_drive_context()
        if context is not None:
            ftq_flag = int(context["ftq_flag"])
            ftq_value = int(context["ftq_value"])
            assert not model._redirect_drive_ftq_is_stale_relative_to_commit(
                ftq_flag, ftq_value
            ), {
                "reason": "fence_i_selected_stale_ftq_context",
                "ftq": [ftq_flag, ftq_value],
                "commit_ptr": [int(model.commit_ptr_flag), int(model.commit_ptr_value)],
            }
            return {
                "ftq_flag": ftq_flag,
                "ftq_value": ftq_value,
                "ftq_offset": int(context.get("ftq_offset", 0)),
            }
        if attempt < int(max_wait_cycles):
            env.step(1)
    raise AssertionError({
        "reason": "fence_i_live_source_ftq_missing",
        "wait_cycles": int(max_wait_cycles),
        "commit_ptr": [int(model.commit_ptr_flag), int(model.commit_ptr_value)],
        "monitor_errors": env.monitor.get_errors(),
    })


def _find_lane(
    delivery: dict,
    *,
    pc: int,
    instr: int,
) -> dict | None:
    for lane in delivery.get("lanes", []):
        if int(lane["pc"]) == int(pc) and int(lane["instr"]) == int(instr):
            return lane
    return None


def _delivery_for_ftq(
    chain: _ChainRecorder,
    *,
    event: dict,
    pc: int,
    instr: int,
) -> dict | None:
    event_cycle = int(event["cycle"])
    for delivery in reversed(chain.ibuf_events):
        if not (event_cycle - 256 <= int(delivery["cycle"]) <= event_cycle):
            continue
        lane = _find_lane(delivery, pc=pc, instr=instr)
        if lane is None:
            continue
        if (
            int(lane["ftq_flag"]) == int(event["ftq_flag"])
            and int(lane["ftq_value"]) == int(event["ftq_value"])
        ):
            return delivery
    return None


def _assert_s3_prefix(
    event: dict,
    *,
    expected_start_pc: int,
    expected_sources: tuple[int, ...],
    expected_position: int,
    expected_branch_type: int,
    expected_ras_action: int,
    required_raw_hits: tuple[int, ...],
    expected_ras_enable: int,
) -> dict:
    s3 = event.get("s3_chain")
    assert s3 is not None, {
        "reason": "missing_s3_chain",
        "ftq": [event["ftq_flag"], event["ftq_value"]],
        "event": event,
    }
    assert int(s3["s3_bpu_valid"]) == 1, s3
    assert (
        int(s3["ftq_flag"]), int(s3["ftq_value"])
    ) == (int(event["ftq_flag"]), int(event["ftq_value"])), s3
    assert s3["perf_dict"] == event["perf_dict"], {
        "reason": "s3_perfqueue_metadata_mismatch",
        "s3": s3,
        "perfqueue": event["perf_dict"],
    }
    assert int(s3["start_pc"]) == int(expected_start_pc), s3
    assert int(s3["s3_source"]) in expected_sources, s3
    assert int(s3["ras_enable"]) == int(expected_ras_enable), s3
    assert int(s3["predicted_position"]) == int(expected_position), s3
    assert int(s3["predicted_taken"]) == 1, s3
    assert (
        int(s3["predicted_branch_type"]), int(s3["predicted_ras_action"])
    ) == (int(expected_branch_type), int(expected_ras_action)), s3
    for position in required_raw_hits:
        assert _has_raw_hit(
            s3,
            position=int(position),
            branch_type=expected_branch_type,
            ras_action=expected_ras_action,
        ), {"missing_raw_hit": int(position), "s3": s3}
    assert ((int(s3["start_pc"]) >> 5) & 1) == 0, s3
    start_offset = (int(s3["start_pc"]) >> 1) & 0xF
    perf = _perf_from_dict(s3["perf_dict"])
    expected_mask, expected_oh, expected_selected_pos = mbtb_taken_mask_and_oh(
        perf, start_offset=start_offset
    )
    assert int(s3["taken_mask"]) == int(expected_mask), {
        "reason": "s3_taken_mask_mismatch",
        "expected": expected_mask,
        "actual": s3["taken_mask"],
        "s3": s3,
    }
    assert int(s3["first_taken_oh"]) == int(expected_oh), {
        "reason": "s3_first_taken_oh_mismatch",
        "expected": expected_oh,
        "actual": s3["first_taken_oh"],
        "s3": s3,
    }
    assert expected_selected_pos == int(expected_position), s3
    assert int(s3["first_taken_oh"]) != 0, s3
    selected_index = int(s3["first_taken_oh"]).bit_length() - 1
    selected = s3["mbtb_meta"][selected_index]
    assert int(selected["raw_hit"]) == 1, s3
    assert int(selected["position"]) == int(expected_position), s3
    assert int(selected["branch_type"]) == int(expected_branch_type), s3
    assert int(selected["ras_action"]) == int(expected_ras_action), s3
    decision = event["decision"]
    assert int(decision["bp_pred_position"]) == int(s3["predicted_position"]), event
    assert int(decision["bp_pred_taken"]) == int(s3["predicted_taken"]), event
    assert not event["rtl_consistency_errors"], event["rtl_consistency_errors"]
    return s3


def _assert_decision(
    event: dict,
    *,
    kind: str,
    expected_match_position: int | None,
    expected_pos_error: bool,
    expected_ret_error: bool,
    expected_legacy_pos_error: bool,
    expected_target: int,
) -> None:
    decision = event["decision"]
    assert int(event["taken"]) == 1, event
    assert int(event["target"]) == int(expected_target), {
        "reason": "architecture_target_mismatch",
        "expected": int(expected_target),
        "event": event,
    }
    if expected_match_position is None:
        assert not decision["is_match_in_mbtb"], event
    else:
        assert decision["is_match_in_mbtb"], event
        index = decision["match_branch_index"]
        assert index is not None, event
        perf = _perf_from_dict(event["perf_dict"])
        assert 0 <= int(index) < MBTB_META_COUNT, event
        matched = perf.mbtb_entries[int(index)]
        assert matched.raw_hit == 1, event
        assert matched.position == int(expected_match_position), event
        assert matched.attribute.branch_type == int(event["branch_type"]), event
        assert matched.attribute.ras_action == int(event["ras_action"]), event
    assert bool(decision["pos_error"]) is bool(expected_pos_error), event
    assert bool(decision["ret_error"]) is bool(expected_ret_error), event
    assert bool(decision["legacy_pos_error"]) is bool(expected_legacy_pos_error), event
    expected_source = "return" if kind == "return" else "direct_or_none"
    if kind in {"return", "direct"}:
        if expected_match_position is None:
            assert decision["source_branch"] == "no_mbtb_match", event
        else:
            assert decision["source_branch"] == expected_source, event


def _assert_nc_ifu_chain(
    chain: _ChainRecorder,
    event: dict,
    *,
    expected_instr: int,
    expected_is_rvc: bool,
    expected_end_offset: int,
) -> dict:
    s3_chain = event.get("s3_chain")
    assert s3_chain is not None, {
        "reason": "nc_ifu_missing_s3_identity",
        "event": event,
    }
    s3_cycle = int(s3_chain["cycle"])
    delivery = _delivery_for_ftq(
        chain, event=event, pc=int(event["pc"]), instr=int(expected_instr)
    )
    assert delivery is not None, {
        "reason": "nc_ifu_delivery_missing",
        "event": event,
        "deliveries": chain.ibuf_events[-16:],
    }
    assert int(delivery["cycle"]) > s3_cycle, {
        "reason": "nc_ifu_delivery_before_s3",
        "delivery": delivery,
        "s3": s3_chain,
    }
    lane = _find_lane(delivery, pc=int(event["pc"]), instr=int(expected_instr))
    assert lane is not None
    assert int(delivery["s2_valid"]) == 1, delivery
    assert int(delivery["s2_fire"]) == 1, delivery
    assert int(delivery["s2_flush"]) == 0, delivery
    assert int(delivery["s2_use_uncache"]) == 1, delivery
    assert int(delivery["s2_pbmt"]) == 1, delivery
    assert int(delivery["s2_pmp_mmio"]) == 0, delivery
    assert int(delivery["fetch0_start_pc"]) == int(event["pc"]), delivery
    assert int(lane["is_rvc"]) == int(bool(expected_is_rvc)), delivery
    assert int(lane["end_offset"]) == int(expected_end_offset), delivery
    assert int(lane["pred_taken"]) == 0, delivery
    assert int(delivery["untracked_lane_mask"]) == 0, delivery

    event_cycle = int(event["cycle"])
    writebacks = [
        wb for wb in chain.ifu_wb_events
        if int(wb["ftq_flag"]) == int(event["ftq_flag"])
        and int(wb["ftq_value"]) == int(event["ftq_value"])
        and int(wb["pc"]) == int(event["pc"])
        and s3_cycle < int(wb["cycle"]) <= event_cycle
        and event_cycle - 256 <= int(wb["cycle"])
    ]
    assert writebacks, {
        "reason": "nc_ifu_writeback_missing",
        "event": event,
        "writebacks": chain.ifu_wb_events[-16:],
    }
    wb = writebacks[-1]
    expected_target = int(event["pc"]) + (2 if expected_is_rvc else 4)
    assert int(wb["wb_from_checker"]) == 0, wb
    assert int(wb["s2_use_uncache"]) == 1, wb
    assert int(wb["s2_pbmt"]) == 1, wb
    assert int(wb["s2_pmp_mmio"]) == 0, wb
    assert int(wb["is_rvc"]) == int(bool(expected_is_rvc)), wb
    assert int(wb["ftq_offset"]) == int(expected_end_offset), wb
    assert int(wb["is_mispred"]) == 0, wb
    assert int(wb["can_train"]) == 0, wb
    assert int(wb["attr_type"]) == int(event["branch_type"]), wb
    assert int(wb["attr_ras"]) == int(event["ras_action"]), wb
    assert int(wb["target"]) == expected_target, wb
    return {
        "delivery_cycle": int(delivery["cycle"]),
        "delivery_lane": int(lane["lane"]),
        "writeback_cycle": int(wb["cycle"]),
    }


def _assert_stitched_ifu_chain(
    chain: _ChainRecorder,
    event: dict,
    *,
    expected_instr: int,
    initial_s3_source: int,
    expected_ras_enable: int,
    required_raw_hits: tuple[int, ...],
) -> dict:
    delivery = _delivery_for_ftq(
        chain, event=event, pc=int(event["pc"]), instr=int(expected_instr)
    )
    assert delivery is not None, {
        "reason": "stitched_ifu_delivery_missing",
        "event": event,
        "deliveries": chain.ibuf_events[-16:],
    }
    lane = _find_lane(delivery, pc=int(event["pc"]), instr=int(expected_instr))
    assert lane is not None
    assert int(delivery["s2_valid"]) == 1, delivery
    assert int(delivery["s2_fire"]) == 1, delivery
    assert int(delivery["s2_flush"]) == 0, delivery
    assert int(delivery["s2_use_uncache"]) == 0, delivery
    assert int(delivery["s2_pbmt"]) == 0, delivery
    assert int(delivery["s2_pmp_mmio"]) == 0, delivery
    assert int(delivery["s1_prev_half_valid"]) == 1, delivery
    assert int(delivery["s1_prev_half_pc"]) == int(event["pc"]), delivery
    assert int(delivery["s1_prev_half_data"]) == (int(expected_instr) & 0xFFFF), delivery
    assert int(delivery["fetch0_start_pc"]) == int(event["pc"]) + 2, delivery
    assert int(lane["is_rvc"]) == 0, delivery
    assert int(lane["end_offset"]) == 0, delivery
    assert int(lane["pred_taken"]) == 0, delivery
    assert int(delivery["untracked_lane_mask"]) == 0, delivery

    fence_candidates = [
        int(item) for item in chain.fence_cycles
        if int(item) < int(event["cycle"])
    ]
    assert fence_candidates, {
        "reason": "fence_i_pulse_missing_before_event",
        "fence_cycles": chain.fence_cycles,
        "event_cycle": int(event["cycle"]),
    }
    fence_cycle = max(fence_candidates)
    initial_s3_candidates = []
    for s3 in chain.s3_records(int(event["pc"])):
        if int(s3["cycle"]) <= fence_cycle:
            continue
        if (
            int(s3["predicted_position"]) != 0
            or int(s3["predicted_taken"]) != 1
            or int(s3["s3_source"]) != int(initial_s3_source)
            or int(s3["ras_enable"]) != int(expected_ras_enable)
            or int(s3["predicted_branch_type"]) != int(event["branch_type"])
            or int(s3["predicted_ras_action"]) != int(event["ras_action"])
        ):
            continue
        if not all(
            _has_raw_hit(
                s3,
                position=int(position),
                branch_type=int(event["branch_type"]),
                ras_action=int(event["ras_action"]),
            )
            for position in required_raw_hits
        ):
            continue
        initial_perf = _perf_from_dict(s3["perf_dict"])
        start_offset = (int(s3["start_pc"]) >> 1) & 0xF
        exp_mask, exp_oh, exp_pos = mbtb_taken_mask_and_oh(
            initial_perf, start_offset=start_offset
        )
        if (
            int(s3["taken_mask"]) != int(exp_mask)
            or int(s3["first_taken_oh"]) != int(exp_oh)
            or exp_pos != 0
        ):
            continue
        initial_s3_candidates.append(s3)
    assert initial_s3_candidates, {
        "reason": "initial_stale_s3_missing",
        "pc": int(event["pc"]),
        "fence_cycle": fence_cycle,
        "s3": chain.s3_events[-16:],
    }

    invalid_wbs = [
        wb for wb in chain.ifu_wb_events
        if int(wb["cycle"]) > fence_cycle
        and int(wb["first_half_valid"]) == 1
        and int(wb["first_half_pc"]) == int(event["pc"])
        and int(wb["target"]) == int(event["pc"]) + 2
        and int(wb["is_mispred"]) == 1
        and int(wb["can_train"]) == 1
        and int(wb["wb_from_checker"]) == 1
        and int(wb["is_rvc"]) == 0
        and int(wb["ftq_offset"]) == 1
        and int(wb["attr_type"]) == BRANCH_NONE
        and int(wb["attr_ras"]) == RAS_NONE
        and int(wb["s2_use_uncache"]) == 0
        and int(wb["s2_pbmt"]) == 0
    ]
    paired = []
    for invalid_wb in invalid_wbs:
        key = (int(invalid_wb["ftq_flag"]), int(invalid_wb["ftq_value"]))
        same_ftq = [
            s3 for s3 in initial_s3_candidates
            if (int(s3["ftq_flag"]), int(s3["ftq_value"])) == key
            and int(s3["cycle"]) < int(invalid_wb["cycle"])
        ]
        if same_ftq:
            paired.append((
                max(same_ftq, key=lambda item: int(item["cycle"])),
                invalid_wb,
            ))
    assert paired, {
        "reason": "invalid_taken_half_writeback_missing",
        "initial_s3_candidates": [int(s3["cycle"]) for s3 in initial_s3_candidates],
        "writebacks": chain.ifu_wb_events[-16:],
    }

    s3_final = event.get("s3_chain")
    assert s3_final is not None
    checker_seen = False
    order_failure: dict | None = None
    for initial_s3, invalid_wb in sorted(paired, key=lambda item: int(item[1]["cycle"])):
        initial_key = (int(initial_s3["ftq_flag"]), int(initial_s3["ftq_value"]))
        invalid_checkers = [
            checker for checker in chain.checker_events
            if int(checker["invalid_taken"]) == 1
            and int(checker["taken"]) == 0
            and int(checker["target"]) == int(event["pc"]) + 2
            and int(checker["is_rvc"]) == 0
            and int(checker["attr_type"]) == BRANCH_NONE
            and int(checker["attr_ras"]) == RAS_NONE
            and int(checker["end_offset"]) == 1
            and int(checker["cycle"]) == int(invalid_wb["cycle"])
            and int(initial_s3["cycle"]) < int(checker["cycle"])
        ]
        if not invalid_checkers:
            continue
        checker_seen = True
        checker = invalid_checkers[-1]
        if int(delivery["cycle"]) <= int(invalid_wb["cycle"]):
            order_failure = {
                "reason": "stitched_delivery_not_after_invalid_redirect",
                "delivery": delivery,
                "invalid_wb": invalid_wb,
            }
            continue
        if int(s3_final["cycle"]) <= int(invalid_wb["cycle"]):
            order_failure = {
                "reason": "final_s3_not_after_invalid_redirect",
                "s3_final": s3_final,
                "invalid_wb": invalid_wb,
            }
            continue
        if int(delivery["cycle"]) <= int(s3_final["cycle"]):
            order_failure = {
                "reason": "stitched_delivery_not_after_final_s3",
                "delivery": delivery,
                "s3_final": s3_final,
            }
            continue
        return {
            "delivery_cycle": int(delivery["cycle"]),
            "delivery_lane": int(lane["lane"]),
            "initial_s3_cycle": int(initial_s3["cycle"]),
            "initial_s3_ftq": list(initial_key),
            "initial_s3_candidates": [
                int(item["cycle"]) for item in sorted(
                    initial_s3_candidates, key=lambda item: int(item["cycle"])
                )
            ],
            "checker_cycle": int(checker["cycle"]),
            "invalid_writeback_cycle": int(invalid_wb["cycle"]),
        }
    if not checker_seen:
        assert False, {
            "reason": "invalid_taken_checker_missing",
            "pairs": [
                {
                    "s3_cycle": int(s3["cycle"]),
                    "wb_cycle": int(wb["cycle"]),
                    "ftq": [int(wb["ftq_flag"]), int(wb["ftq_value"])],
                }
                for s3, wb in paired
            ],
            "checkers": chain.checker_events[-16:],
        }
    assert order_failure is not None
    assert False, order_failure


def _assert_backend_chain(chain: _ChainRecorder, event: dict) -> dict:
    s3 = event.get("s3_chain")
    assert s3 is not None
    key = (int(event["ftq_flag"]), int(event["ftq_value"]))
    resolves = [
        item for item in chain.resolve_events
        if (int(item["ftq_flag"]), int(item["ftq_value"])) == key
        and int(item["ftq_offset"]) == int(event["ftq_offset"])
        and int(item["pc"]) == int(s3["start_pc"])
        and int(item["target"]) == int(event["target"])
        and int(item["taken"]) == int(event["taken"])
        and int(item["branch_type"]) == int(event["branch_type"])
        and int(item["ras_action"]) == int(event["ras_action"])
        and int(item["mispredict"]) == 1
        and int(item["cycle"]) >= int(s3["cycle"])
    ]
    assert resolves, {
        "reason": "backend_resolve_missing",
        "event": event,
        "resolves": chain.resolve_events[-16:],
    }
    resolve = min(resolves, key=lambda item: abs(int(item["cycle"]) - int(event["cycle"])))
    backend_commit, ftq_commit = chain.find_backend_commit(event)
    assert backend_commit is not None, {
        "reason": "backend_commit_input_missing",
        "event": event,
        "commit_inputs": chain.backend_commit_inputs[-16:],
    }
    assert ftq_commit is not None, {
        "reason": "ftq_commit_missing_or_perfqueue_changed",
        "event": event,
        "commits": chain.commit_events[-16:],
    }
    assert ftq_commit["perf_dict"] == event["perf_dict"], ftq_commit
    assert int(resolve["cycle"]) <= int(ftq_commit["cycle"]), (resolve, ftq_commit)
    assert int(backend_commit["cycle"]) <= int(ftq_commit["cycle"]), (backend_commit, ftq_commit)
    return {
        "resolve_cycle": int(resolve["cycle"]),
        "resolve_ftq_offset": int(resolve["ftq_offset"]),
        "backend_commit_input_cycle": int(backend_commit["cycle"]),
        "ftq_commit_cycle": int(ftq_commit["cycle"]),
    }


def _wait_for_backend_commit(
    env,
    chain: _ChainRecorder,
    event: dict,
    *,
    max_cycles: int = 256,
) -> None:
    _wait_until(
        env,
        lambda: all(item is not None for item in chain.find_backend_commit(event)),
        max_cycles=max_cycles,
        reason="backend commit chain did not complete for target redirect",
        diagnostics=lambda: {
            "event": event,
            "commit_inputs": chain.backend_commit_inputs[-16:],
            "commits": chain.commit_events[-16:],
            "monitor_errors": env.monitor.get_errors(),
        },
    )


def _retained_control_pair(chain: _ChainRecorder) -> tuple[dict, dict] | None:
    """Select B/B+8 controls that both completed backend and FTQ commits."""

    primary_candidates = sorted(
        (
            event for event in chain.redirect_events
            if int(event["pc"]) == PAGE_VA
            and int(event["branch_type"]) == BRANCH_DIRECT
            and int(event["actual_position"]) == 0
            and int(event["decision"]["bp_pred_position"]) == 0
        ),
        key=lambda event: int(event["cycle"]),
    )
    secondary_candidates = sorted(
        (
            event for event in chain.redirect_events
            if int(event["pc"]) == PAGE_VA + 8
            and int(event["branch_type"]) == BRANCH_DIRECT
            and int(event["actual_position"]) == 4
            and int(event["decision"]["bp_pred_position"]) == 4
        ),
        key=lambda event: int(event["cycle"]),
    )
    for primary in primary_candidates:
        for secondary in secondary_candidates:
            if int(secondary["cycle"]) <= int(primary["cycle"]):
                continue
            if all(
                item is not None
                for event in (primary, secondary)
                for item in chain.find_backend_commit(event)
            ):
                return primary, secondary
    return None


def _assert_no_unexpected_redirect_errors(
    chain: _ChainRecorder,
    *,
    since_cycle: int,
    allowed_pos_error_geometry: set[tuple[int, int, int]] | None = None,
) -> None:
    allowed = allowed_pos_error_geometry or set()
    for event in chain.redirect_events:
        if int(event["cycle"]) < int(since_cycle):
            continue
        assert not event["rtl_consistency_errors"], event
        geometry = (
            int(event["pc"]),
            int(event["actual_position"]),
            int(event["decision"]["bp_pred_position"]),
        )
        if geometry in allowed:
            continue
        assert not event["decision"]["pos_error"], {
            "reason": "unexpected_pos_error",
            "event": event,
        }
        assert not event["decision"]["ret_error"], {
            "reason": "unexpected_ret_error",
            "event": event,
        }


def _record_scenario_evidence(
    env,
    *,
    scenario_id: str,
    chain: _ChainRecorder,
    training_events: list[dict],
    extra: dict | None = None,
) -> dict:
    payload = {
        "scenario": scenario_id,
        "kind": SCENARIOS[scenario_id].kind,
        "training_s3_events": training_events[-128:],
        "training_s3_count": len(training_events),
        "s3_events": list(chain.s3_events),
        "ifu_writebacks": list(chain.ifu_wb_events),
        "checker_redirects": list(chain.checker_events),
        "ibuffer_deliveries": list(chain.ibuf_events),
        "backend_redirects": list(chain.redirect_events),
        "backend_resolves": list(chain.resolve_events),
        "backend_commit_inputs": list(chain.backend_commit_inputs),
        "backend_commits": list(chain.commit_events),
        "bpu_train_events": list(chain.train_events),
        "fence_cycles": list(chain.fence_cycles),
        "sfence_cycles": list(chain.sfence_cycles),
        "signal_paths": chain.signal_paths(),
        "monitor_observations": [
            {"pc": int(obs.pc), "instr": int(obs.instr), "is_rvc": bool(obs.is_rvc)}
            for obs in env.monitor.observations[-512:]
        ],
        "golden": {
            "cursor": (
                None if env.backend_model.golden_trace is None
                else int(env.backend_model.golden_trace.cursor)
            ),
            "entries": (
                None if env.backend_model.golden_trace is None
                else len(env.backend_model.golden_trace.entries)
            ),
        },
        "monitor_errors": list(env.monitor.get_errors()),
        "env_errors": list(env.get_errors()),
    }
    if extra:
        payload.update(extra)
    coverage = getattr(env, "functional_coverage", None)
    if coverage is not None:
        coverage.risk_observations.append({
            "risk": "todo02_pbmt_nc_selfmod_7070",
            **payload,
        })
    env._emit_event("ifu.todo02_pbmt_nc_selfmod_7070", payload)
    return payload


def _observe_monitor_program(
    env,
    chain: _ChainRecorder,
    *,
    expected_sequence: tuple[tuple[int, int, bool], ...],
    min_golden_cursor: int,
    max_cycles: int = 512,
) -> list[dict]:
    observations: list[dict] = []
    matched = 0
    for cycle_offset in range(int(max_cycles) + 1):
        observations = [
            {"pc": int(obs.pc), "instr": int(obs.instr), "is_rvc": bool(obs.is_rvc)}
            for obs in env.monitor.observations
        ]
        matched = 0
        for item in observations:
            if matched >= len(expected_sequence):
                break
            pc, instr, is_rvc = expected_sequence[matched]
            if (
                int(item["pc"]) == int(pc)
                and int(item["instr"]) == int(instr)
                and bool(item["is_rvc"]) is bool(is_rvc)
            ):
                matched += 1
        golden = env.backend_model.golden_trace
        cursor = -1 if golden is None else int(golden.cursor)
        if matched == len(expected_sequence) and cursor >= int(min_golden_cursor):
            break
        assert not env.monitor.get_errors(), env.monitor.get_errors()
        assert not env.get_errors(), env.get_errors()
        if cycle_offset < int(max_cycles):
            env.step(1)
    assert matched == len(expected_sequence), {
        "reason": "architectural_sequence_not_observed",
        "expected_sequence": [
            {"pc": int(pc), "instr": int(instr), "is_rvc": bool(is_rvc)}
            for pc, instr, is_rvc in expected_sequence
        ],
        "matched_prefix": matched,
        "last_observations": observations[-64:],
    }
    assert not env.monitor.get_errors(), env.monitor.get_errors()
    assert not env.get_errors(), env.get_errors()
    golden = env.backend_model.golden_trace
    assert golden is not None, "golden trace missing"
    assert int(golden.cursor) >= int(min_golden_cursor), {
        "reason": "golden_trace_did_not_advance",
        "cursor": int(golden.cursor),
        "required": int(min_golden_cursor),
    }
    for golden_index, (pc, instr, is_rvc) in enumerate(expected_sequence):
        matched = chain.golden_matches.get(golden_index)
        assert matched is not None, {
            "reason": "golden_matched_entry_missing",
            "golden_index": int(golden_index),
            "captured": chain.golden_matches,
        }
        assert (
            int(matched["pc"]) == int(pc)
            and int(matched["instr"]) == int(instr)
            and bool(matched["is_rvc"]) is bool(is_rvc)
        ), {
            "reason": "golden_matched_entry_mismatch",
            "golden_index": int(golden_index),
            "expected": {"pc": int(pc), "instr": int(instr), "is_rvc": bool(is_rvc)},
            "actual": matched,
        }
    return observations


def _train_direct_loop(
    env,
    chain: _ChainRecorder,
    *,
    pbmt: int,
) -> list[dict]:
    _prepare_mapped_page(
        env,
        pa=PAGE_PA,
        payload=_direct_position_program(),
        pbmt=int(pbmt),
        reset_vector=PAGE_VA,
        ras_enable=0,
        training_trace=_direct_training_trace(),
    )
    env.register_pre_drive_cycle_observer(chain.observe_inputs)
    env.register_cycle_observer(chain.observe)

    def trained() -> bool:
        # Let a training redirect recover before fence.i freezes backend commits.
        if pbmt == uncache._PBMT_PMA and env.backend_model._has_active_wrong_path_episode():
            return False
        return (
            any(
                _has_raw_hit(
                    s3,
                    position=0,
                    branch_type=BRANCH_DIRECT,
                    ras_action=RAS_NONE,
                )
                and _has_raw_hit(
                    s3,
                    position=4,
                    branch_type=BRANCH_DIRECT,
                    ras_action=RAS_NONE,
                )
                and int(s3["predicted_position"]) == 0
                and int(s3["s3_source"]) == S3_MBTB
                for s3 in chain.s3_records(PAGE_VA)
            )
            and any(
                _has_raw_hit(
                    s3,
                    position=4,
                    branch_type=BRANCH_DIRECT,
                    ras_action=RAS_NONE,
                )
                and int(s3["predicted_position"]) == 4
                for s3 in chain.s3_records(PAGE_VA + 8)
            )
        )

    _wait_until(
        env,
        trained,
        max_cycles=4000,
        reason="direct c.j loop did not train MBTB positions 0 and 4",
        diagnostics=lambda: {
            "s3": chain.s3_events[-32:],
            "redirects": chain.redirect_events[-32:],
            "monitor_errors": env.monitor.get_errors(),
        },
    )
    assert not env.monitor.get_errors(), env.monitor.get_errors()
    return list(chain.s3_events)


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run real Frontend DUT")
def test_pbmt_nc_selfmod_cj_to_jal_direct_gt(env) -> None:
    """#7070 direct producer: NC c.j(pos0) -> jal(pos1) raises posError."""

    chain = _ChainRecorder(env, watched_starts={PAGE_VA, PAGE_VA + 8})
    training_events = _train_direct_loop(env, chain, pbmt=uncache._PBMT_NC)
    chain.begin_final_phase()

    _transition_after_selfmod(
        env,
        replacements=((PAGE_PA, encode_jal_x0(8)),),
        redirect_target=PAGE_VA,
        transaction_id="todo02_nc_selfmod_cj_to_jal",
        final_trace=_direct_final_trace(),
        remap_pbmt=None,
    )
    chain.clear_arch_matches(min_cycle=env.current_cycle + 1)

    def both_phases_observed() -> bool:
        candidates = [
            event for event in chain.redirect_events
            if int(event["pc"]) == PAGE_VA
            and int(event["branch_type"]) == BRANCH_DIRECT
            and int(event["actual_position"]) == 1
            and int(event["decision"]["bp_pred_position"]) == 0
        ]
        return (
            any(not event["decision"]["is_match_in_mbtb"] for event in candidates)
            and any(
                event["decision"]["is_match_in_mbtb"]
                and event["decision"]["pos_error"]
                for event in candidates
            )
        )

    _wait_until(
        env,
        both_phases_observed,
        max_cycles=4000,
        reason="NC self-mod did not produce both first miss and post-training posError",
        diagnostics=lambda: {
            "redirects": chain.redirect_events[-24:],
            "s3": chain.s3_events[-24:],
            "monitor_errors": env.monitor.get_errors(),
        },
    )
    candidates = [
        event for event in chain.redirect_events
        if int(event["pc"]) == PAGE_VA
        and int(event["branch_type"]) == BRANCH_DIRECT
        and int(event["actual_position"]) == 1
        and int(event["decision"]["bp_pred_position"]) == 0
    ]
    first_miss = next(
        event for event in candidates if not event["decision"]["is_match_in_mbtb"]
    )
    _assert_s3_prefix(
        first_miss,
        expected_start_pc=PAGE_VA,
        expected_sources=(S3_MBTB,),
        expected_position=0,
        expected_branch_type=BRANCH_DIRECT,
        expected_ras_action=RAS_NONE,
        required_raw_hits=(0, 4),
        expected_ras_enable=0,
    )
    _assert_decision(
        first_miss,
        kind="direct",
        expected_match_position=None,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        expected_target=PAGE_VA + 8,
    )
    miss_ifu = _assert_nc_ifu_chain(
        chain,
        first_miss,
        expected_instr=encode_jal_x0(8),
        expected_is_rvc=False,
        expected_end_offset=1,
    )

    repro = next(
        event for event in candidates
        if event["decision"]["is_match_in_mbtb"]
        and event["decision"]["pos_error"]
        and int(event["cycle"]) > int(first_miss["cycle"])
    )
    _wait_for_backend_commit(env, chain, repro)
    _assert_s3_prefix(
        repro,
        expected_start_pc=PAGE_VA,
        expected_sources=(S3_MBTB,),
        expected_position=0,
        expected_branch_type=BRANCH_DIRECT,
        expected_ras_action=RAS_NONE,
        required_raw_hits=(0, 1, 4),
        expected_ras_enable=0,
    )
    _assert_decision(
        repro,
        kind="direct",
        expected_match_position=1,
        expected_pos_error=True,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        expected_target=PAGE_VA + 8,
    )
    repro_ifu = _assert_nc_ifu_chain(
        chain,
        repro,
        expected_instr=encode_jal_x0(8),
        expected_is_rvc=False,
        expected_end_offset=1,
    )
    backend = _assert_backend_chain(chain, repro)
    observations = _observe_monitor_program(
        env,
        chain,
        expected_sequence=(
            (PAGE_VA, encode_jal_x0(8), False),
            (PAGE_VA + 8, encode_jal_x0(-8), True),
        ),
        min_golden_cursor=2,
    )
    _assert_no_unexpected_redirect_errors(
        chain,
        since_cycle=0,
        allowed_pos_error_geometry={(PAGE_VA, 1, 0)},
    )
    _record_scenario_evidence(
        env,
        scenario_id="nc_selfmod_cj_to_jal_direct_gt",
        chain=chain,
        training_events=training_events,
        extra={
            "class": "REVIEW_REQUIRED_DIRECT_POS_ERROR_7070",
            "first_miss_cycle": int(first_miss["cycle"]),
            "first_miss_ftq": [int(first_miss["ftq_flag"]), int(first_miss["ftq_value"])],
            "first_miss_ifu": miss_ifu,
            "reproduced_cycle": int(repro["cycle"]),
            "reproduced_ftq": [int(repro["ftq_flag"]), int(repro["ftq_value"])],
            "reproduced_ifu": repro_ifu,
            "backend_chain": backend,
            "observed_program_tail": observations[-16:],
            "postgate_expected": {
                "pos_error": True,
                "ret_error": False,
                "predicted_position": 0,
                "actual_position": 1,
                "raw_hit_positions": [0, 1, 4],
                "target": PAGE_VA + 8,
            },
        },
    )


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run real Frontend DUT")
def test_cacheable_selfmod_cj_to_jal_control(env) -> None:
    """Cacheable c.j->jal control: invalidTaken recovery, clean direct < case."""

    chain = _ChainRecorder(env, watched_starts={PAGE_VA, PAGE_VA + 2, PAGE_VA + 8})
    training_events = _train_direct_loop(env, chain, pbmt=uncache._PBMT_PMA)
    chain.begin_final_phase()

    _transition_after_selfmod(
        env,
        replacements=((PAGE_PA, encode_jal_x0(8)),),
        redirect_target=PAGE_VA,
        transaction_id="todo02_cacheable_selfmod_control",
        final_trace=_direct_final_trace(),
        remap_pbmt=None,
        bind_live_source_ftq=True,
    )
    chain.clear_arch_matches(min_cycle=env.current_cycle + 1)

    def target_event() -> dict | None:
        for event in chain.redirect_events:
            if (
                int(event["pc"]) == PAGE_VA
                and int(event["branch_type"]) == BRANCH_DIRECT
                and int(event["actual_position"]) == 0
                and int(event["decision"]["bp_pred_position"]) == 4
            ):
                return event
        return None

    _wait_until(
        env,
        lambda: target_event() is not None,
        max_cycles=4000,
        reason="cacheable self-mod did not produce recovered JAL redirect actual0/pred4",
        diagnostics=lambda: {
            "s3": chain.s3_events[-24:],
            "checker": chain.checker_events[-16:],
            "writebacks": chain.ifu_wb_events[-16:],
            "deliveries": chain.ibuf_events[-16:],
            "redirects": chain.redirect_events[-16:],
            "monitor_errors": env.monitor.get_errors(),
        },
    )
    event = target_event()
    assert event is not None
    _wait_for_backend_commit(env, chain, event)
    _assert_s3_prefix(
        event,
        expected_start_pc=PAGE_VA + 2,
        expected_sources=(S3_MBTB,),
        expected_position=4,
        expected_branch_type=BRANCH_DIRECT,
        expected_ras_action=RAS_NONE,
        required_raw_hits=(0, 4),
        expected_ras_enable=0,
    )
    _assert_decision(
        event,
        kind="control",
        expected_match_position=0,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        expected_target=PAGE_VA + 8,
    )
    ifu = _assert_stitched_ifu_chain(
        chain,
        event,
        expected_instr=encode_jal_x0(8),
        initial_s3_source=S3_MBTB,
        expected_ras_enable=0,
        required_raw_hits=(0, 4),
    )
    backend = _assert_backend_chain(chain, event)
    observations = _observe_monitor_program(
        env,
        chain,
        expected_sequence=(
            (PAGE_VA, encode_jal_x0(8), False),
            (PAGE_VA + 8, encode_jal_x0(-8), True),
        ),
        min_golden_cursor=2,
    )
    _assert_no_unexpected_redirect_errors(chain, since_cycle=0)
    _record_scenario_evidence(
        env,
        scenario_id="cacheable_selfmod_cj_to_jal_control",
        chain=chain,
        training_events=training_events,
        extra={
            "class": "CONTROL_CACHEABLE_INVALID_TAKEN_RECOVERS",
            "matched_cycle": int(event["cycle"]),
            "matched_ftq": [int(event["ftq_flag"]), int(event["ftq_value"])],
            "ifu_chain": ifu,
            "backend_chain": backend,
            "observed_jal": [
                item for item in observations
                if item["pc"] == PAGE_VA
                and item["instr"] == encode_jal_x0(8)
                and item["is_rvc"] is False
            ][-4:],
        },
    )


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run real Frontend DUT")
def test_nc_retained_cj_control(env) -> None:
    """PBMT.NC retained c.j control covers direct equality at B and B+8."""

    chain = _ChainRecorder(env, watched_starts={PAGE_VA, PAGE_VA + 8})
    training_events = _train_direct_loop(env, chain, pbmt=uncache._PBMT_NC)
    chain.begin_final_phase()
    _transition_after_selfmod(
        env,
        replacements=(
            (PAGE_PA, encode_c_j(8) | (C_NOP << 16)),
        ),
        redirect_target=PAGE_VA,
        transaction_id="todo02_nc_retained_cj_control",
        final_trace=_direct_training_trace(),
        remap_pbmt=None,
    )
    chain.clear_arch_matches(min_cycle=env.current_cycle + 1)

    _wait_until(
        env,
        lambda: _retained_control_pair(chain) is not None,
        max_cycles=2000,
        reason=(
            "retained c.j did not produce committed equal-position redirects "
            "at B and B+8"
        ),
        diagnostics=lambda: {
            "redirects": chain.redirect_events[-16:],
            "commit_inputs": chain.backend_commit_inputs[-16:],
            "commits": chain.commit_events[-16:],
            "s3": chain.s3_events[-24:],
            "monitor_errors": env.monitor.get_errors(),
        },
    )
    pair = _retained_control_pair(chain)
    assert pair is not None
    primary, secondary = pair
    _wait_for_backend_commit(env, chain, primary)
    _wait_for_backend_commit(env, chain, secondary)

    _assert_s3_prefix(
        primary,
        expected_start_pc=PAGE_VA,
        expected_sources=(S3_MBTB,),
        expected_position=0,
        expected_branch_type=BRANCH_DIRECT,
        expected_ras_action=RAS_NONE,
        required_raw_hits=(0, 4),
        expected_ras_enable=0,
    )
    _assert_decision(
        primary,
        kind="control",
        expected_match_position=0,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        expected_target=PAGE_VA + 8,
    )
    primary_ifu = _assert_nc_ifu_chain(
        chain,
        primary,
        expected_instr=encode_jal_x0(8),
        expected_is_rvc=True,
        expected_end_offset=0,
    )
    primary_backend = _assert_backend_chain(chain, primary)

    _assert_s3_prefix(
        secondary,
        expected_start_pc=PAGE_VA + 8,
        expected_sources=(S3_MBTB,),
        expected_position=4,
        expected_branch_type=BRANCH_DIRECT,
        expected_ras_action=RAS_NONE,
        required_raw_hits=(0, 4),
        expected_ras_enable=0,
    )
    _assert_decision(
        secondary,
        kind="control",
        expected_match_position=4,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        expected_target=PAGE_VA,
    )
    secondary_ifu = _assert_nc_ifu_chain(
        chain,
        secondary,
        expected_instr=encode_jal_x0(-8),
        expected_is_rvc=True,
        expected_end_offset=0,
    )
    secondary_backend = _assert_backend_chain(chain, secondary)
    _observe_monitor_program(
        env,
        chain,
        expected_sequence=(
            (PAGE_VA, encode_jal_x0(8), True),
            (PAGE_VA + 8, encode_jal_x0(-8), True),
        ),
        min_golden_cursor=2,
    )
    _assert_no_unexpected_redirect_errors(chain, since_cycle=0)
    _record_scenario_evidence(
        env,
        scenario_id="nc_retained_cj_control",
        chain=chain,
        training_events=training_events,
        extra={
            "class": "CONTROL_RETAINED_CJ_EQUAL_POSITION_CLEAN",
            "primary_b": {
                "cycle": int(primary["cycle"]),
                "ftq": [int(primary["ftq_flag"]), int(primary["ftq_value"])],
                "ifu": primary_ifu,
                "backend": primary_backend,
            },
            "secondary_b_plus_8": {
                "cycle": int(secondary["cycle"]),
                "ftq": [int(secondary["ftq_flag"]), int(secondary["ftq_value"])],
                "ifu": secondary_ifu,
                "backend": secondary_backend,
            },
        },
    )


def _train_return_entries(
    env,
    *,
    second_offset: int,
    ras_enable: int,
) -> tuple[_ChainRecorder, list[dict]]:
    chain = _ChainRecorder(
        env,
        watched_starts={
            PAGE_VA,
            PAGE_VA + 2,
            PAGE_VA + 4,
            RETURN_CALL_T0_VA,
            RETURN_CALL_T1_VA,
            QUIET_EXIT_VA,
        },
    )
    _prepare_mapped_page(
        env,
        pa=PAGE_PA,
        payload=_return_position_program(second_offset),
        pbmt=uncache._PBMT_PMA,
        reset_vector=RETURN_CALL_T1_VA,
        ras_enable=int(ras_enable),
        training_trace=_return_training_trace(
            second_offset, laps=RETURN_TRAINING_LAPS
        ),
    )
    env.register_pre_drive_cycle_observer(chain.observe_inputs)
    env.register_cycle_observer(chain.observe)
    second_pos = int(second_offset) // 2
    expected_source = S3_RAS if ras_enable else S3_MBTB

    def trained() -> bool:
        return any(
            _has_raw_hit(
                s3,
                position=0,
                branch_type=BRANCH_INDIRECT,
                ras_action=RAS_POP,
            )
            and _has_raw_hit(
                s3,
                position=second_pos,
                branch_type=BRANCH_INDIRECT,
                ras_action=RAS_POP,
            )
            and int(s3["predicted_position"]) == 0
            and int(s3["s3_source"]) == int(expected_source)
            for s3 in chain.s3_records(PAGE_VA)
        )

    _wait_until(
        env,
        trained,
        max_cycles=4000,
        reason=(
            f"return call/return loop did not train MBTB pos0/pos{second_pos} "
            f"with RAS enable={ras_enable}"
        ),
        diagnostics=lambda: {
            "s3": chain.s3_events[-24:],
            "train": chain.train_events[-16:],
            "redirects": chain.redirect_events[-16:],
            "monitor_errors": env.monitor.get_errors(),
        },
    )
    assert not env.monitor.get_errors(), env.monitor.get_errors()
    return chain, list(chain.s3_events)


def _finish_return_test(
    env,
    chain: _ChainRecorder,
    *,
    scenario_id: str,
    replacements: tuple[tuple[int, int], ...],
    redirect_target: int,
    remap_pbmt: int | None,
    expected_pc: int,
    expected_actual_position: int,
    expected_predicted_position: int,
    expected_match_position: int,
    expected_s3_start_pc: int,
    expected_s3_source: int,
    expected_ras_enable: int,
    expected_instr: int,
    expected_is_rvc: bool,
    expected_end_offset: int,
    expected_pos_error: bool,
    expected_ret_error: bool,
    expected_legacy_pos_error: bool,
    nc_ifu: bool,
    allowed_pos_error_geometry: set[tuple[int, int, int]] | None = None,
) -> dict:
    _transition_after_selfmod(
        env,
        replacements=replacements,
        redirect_target=redirect_target,
        transaction_id="todo02_" + scenario_id,
        final_trace=_return_final_trace(
            "eq" if "_eq_" in scenario_id
            else ("lt" if scenario_id.endswith("_7102") else "gt")
        ),
        remap_pbmt=remap_pbmt,
        bind_live_source_ftq=True,
    )
    chain.clear_arch_matches(min_cycle=env.current_cycle + 1)

    def matched() -> bool:
        return any(
            int(event["pc"]) == int(expected_pc)
            and int(event["branch_type"]) == BRANCH_INDIRECT
            and int(event["actual_position"]) == int(expected_actual_position)
            and int(event["decision"]["bp_pred_position"]) == int(expected_predicted_position)
            and bool(event["decision"]["is_match_in_mbtb"])
            for event in chain.redirect_events
        )

    _wait_until(
        env,
        matched,
        max_cycles=4000,
        reason=f"return scenario {scenario_id} did not reach target geometry",
        diagnostics=lambda: {
            "redirects": chain.redirect_events[-16:],
            "s3": chain.s3_events[-24:],
            "checker": chain.checker_events[-16:],
            "writebacks": chain.ifu_wb_events[-16:],
            "deliveries": chain.ibuf_events[-16:],
            "monitor_errors": env.monitor.get_errors(),
        },
    )
    event = next(
        event for event in chain.redirect_events
        if int(event["pc"]) == int(expected_pc)
        and int(event["branch_type"]) == BRANCH_INDIRECT
        and int(event["actual_position"]) == int(expected_actual_position)
        and int(event["decision"]["bp_pred_position"]) == int(expected_predicted_position)
        and bool(event["decision"]["is_match_in_mbtb"])
    )
    _wait_for_backend_commit(env, chain, event)
    _assert_s3_prefix(
        event,
        expected_start_pc=expected_s3_start_pc,
        expected_sources=(expected_s3_source,),
        expected_position=int(expected_predicted_position),
        expected_branch_type=BRANCH_INDIRECT,
        expected_ras_action=RAS_POP,
        required_raw_hits=SCENARIOS[scenario_id].required_raw_hit_positions,
        expected_ras_enable=expected_ras_enable,
    )
    _assert_decision(
        event,
        kind="return",
        expected_match_position=int(expected_match_position),
        expected_pos_error=bool(expected_pos_error),
        expected_ret_error=bool(expected_ret_error),
        expected_legacy_pos_error=bool(expected_legacy_pos_error),
        expected_target=QUIET_EXIT_VA,
    )
    if nc_ifu:
        ifu = _assert_nc_ifu_chain(
            chain,
            event,
            expected_instr=expected_instr,
            expected_is_rvc=expected_is_rvc,
            expected_end_offset=expected_end_offset,
        )
    else:
        ifu = _assert_stitched_ifu_chain(
            chain,
            event,
            expected_instr=expected_instr,
            initial_s3_source=expected_s3_source,
            expected_ras_enable=expected_ras_enable,
            required_raw_hits=SCENARIOS[scenario_id].required_raw_hit_positions,
        )
    backend = _assert_backend_chain(chain, event)
    if scenario_id == "return_actual_eq_prediction_ras1" or scenario_id == "return_actual_eq_prediction_ras0":
        expected_sequence = (
            (
                redirect_target,
                encode_jal(1, (PAGE_VA + 2) - redirect_target),
                False,
            ),
            (PAGE_VA + 2, RET_RVI, True),
            (QUIET_EXIT_VA, RVI_NOP, False),
        )
    elif scenario_id == "return_actual_lt_prediction_7102":
        expected_sequence = (
            (redirect_target, encode_jal(1, PAGE_VA - redirect_target), False),
            (PAGE_VA, RET_RVI, False),
            (QUIET_EXIT_VA, RVI_NOP, False),
        )
    else:
        expected_sequence = (
            (redirect_target, encode_jal(1, PAGE_VA - redirect_target), False),
            (PAGE_VA, RET_RVI, False),
            (QUIET_EXIT_VA, RVI_NOP, False),
        )
    observations = _observe_monitor_program(
        env,
        chain,
        expected_sequence=expected_sequence,
        min_golden_cursor=3,
    )
    _assert_no_unexpected_redirect_errors(
        chain,
        since_cycle=0,
        allowed_pos_error_geometry=allowed_pos_error_geometry,
    )
    return {
        "event": event,
        "ifu": ifu,
        "backend": backend,
        "observations": observations,
    }


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run real Frontend DUT")
def test_cacheable_return_actual_lt_prediction_7102(env) -> None:
    """#7102: stitched cacheable return actual 0 < predicted 2 stays clean."""

    chain, training_events = _train_return_entries(
        env, second_offset=4, ras_enable=1
    )
    chain.begin_final_phase()
    result = _finish_return_test(
        env,
        chain,
        scenario_id="return_actual_lt_prediction_7102",
        replacements=(
            (PAGE_PA, RET_RVI),
            (QUIET_EXIT_PA, RVI_NOP),
        ),
        redirect_target=RETURN_CALL_T0_VA,
        remap_pbmt=None,
        expected_pc=PAGE_VA,
        expected_actual_position=0,
        expected_predicted_position=2,
        expected_match_position=0,
        expected_s3_start_pc=PAGE_VA + 2,
        expected_s3_source=S3_RAS,
        expected_ras_enable=1,
        expected_instr=RET_RVI,
        expected_is_rvc=False,
        expected_end_offset=0,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=True,
        nc_ifu=False,
    )
    event = result["event"]
    assert event["decision"]["blame"] == BLAME_BTB
    _record_scenario_evidence(
        env,
        scenario_id="return_actual_lt_prediction_7102",
        chain=chain,
        training_events=training_events,
        extra={
            "matched_cycle": int(event["cycle"]),
            "matched_ftq": [int(event["ftq_flag"]), int(event["ftq_value"])],
            "ifu_chain": result["ifu"],
            "backend_chain": result["backend"],
            "class": "CLEAN_7102_RETURN_LT_PREDICTION",
        },
    )


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run real Frontend DUT")
@pytest.mark.parametrize(
    "ras_enable,expected_source",
    [
        pytest.param(1, S3_RAS, id="ras-enabled"),
        pytest.param(0, S3_MBTB, id="ras-disabled"),
    ],
)
def test_pbmt_nc_return_actual_eq_prediction(
    env,
    ras_enable: int,
    expected_source: int,
) -> None:
    """PBMT.NC return at B+2: actual 1 == predicted 1, no pos/ret error."""

    chain, training_events = _train_return_entries(
        env, second_offset=2, ras_enable=int(ras_enable)
    )
    scenario_id = (
        "return_actual_eq_prediction_ras1"
        if int(ras_enable)
        else "return_actual_eq_prediction_ras0"
    )
    chain.begin_final_phase()
    result = _finish_return_test(
        env,
        chain,
        scenario_id=scenario_id,
        replacements=(
            (
                RETURN_CALL_T0_PA,
                encode_jal(1, (PAGE_VA + 2) - RETURN_CALL_T0_VA),
            ),
            (QUIET_EXIT_PA, RVI_NOP),
        ),
        redirect_target=RETURN_CALL_T0_VA,
        remap_pbmt=uncache._PBMT_NC,
        expected_pc=PAGE_VA + 2,
        expected_actual_position=1,
        expected_predicted_position=1,
        expected_match_position=1,
        expected_s3_start_pc=PAGE_VA + 2,
        expected_s3_source=int(expected_source),
        expected_ras_enable=int(ras_enable),
        expected_instr=RET_RVI,
        expected_is_rvc=True,
        expected_end_offset=0,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        nc_ifu=True,
    )
    event = result["event"]
    _record_scenario_evidence(
        env,
        scenario_id=scenario_id,
        chain=chain,
        training_events=training_events,
        extra={
            "matched_cycle": int(event["cycle"]),
            "matched_ftq": [int(event["ftq_flag"]), int(event["ftq_value"])],
            "ifu_chain": result["ifu"],
            "backend_chain": result["backend"],
            "class": "CLEAN_RETURN_EQUAL_POSITION",
        },
    )


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run real Frontend DUT")
def test_pbmt_nc_return_actual_gt_prediction(env) -> None:
    """PBMT.NC RVI return at B: actual 1 > predicted 0 raises posError."""

    chain, training_events = _train_return_entries(
        env, second_offset=2, ras_enable=1
    )
    chain.begin_final_phase()
    result = _finish_return_test(
        env,
        chain,
        scenario_id="return_actual_gt_prediction",
        replacements=(
            (PAGE_PA, RET_RVI),
            (QUIET_EXIT_PA, RVI_NOP),
        ),
        redirect_target=RETURN_CALL_T0_VA,
        remap_pbmt=uncache._PBMT_NC,
        expected_pc=PAGE_VA,
        expected_actual_position=1,
        expected_predicted_position=0,
        expected_match_position=1,
        expected_s3_start_pc=PAGE_VA,
        expected_s3_source=S3_RAS,
        expected_ras_enable=1,
        expected_instr=RET_RVI,
        expected_is_rvc=False,
        expected_end_offset=1,
        expected_pos_error=True,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        nc_ifu=True,
        allowed_pos_error_geometry={(PAGE_VA, 1, 0)},
    )
    event = result["event"]
    _record_scenario_evidence(
        env,
        scenario_id="return_actual_gt_prediction",
        chain=chain,
        training_events=training_events,
        extra={
            "matched_cycle": int(event["cycle"]),
            "matched_ftq": [int(event["ftq_flag"]), int(event["ftq_value"])],
            "ifu_chain": result["ifu"],
            "backend_chain": result["backend"],
            "class": "REPRODUCED_RETURN_GT_POSITION_ERROR",
        },
    )
