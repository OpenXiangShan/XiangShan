from __future__ import annotations

from typing import Any, Iterable, Optional

from ...native_toffee import BinEvidence
from .signal_contract import (
    MAIN_EXCEPTIONS,
    MAIN_PMP_INSTR,
    MAIN_PMP_MMIO,
    MAIN_S2_END_OFFSETS,
    MISS_RESPONSE_ERROR_PATHS,
    TO_IFU_MAP,
    half_aligned_cross_line,
)

from .flush_from_bpu import (
    BpuS3Flush,
    ftq_ptr_is_strictly_after_current,
    ftq_ptr_matches_or_before,
)


_MAIN = "Frontend_top.Frontend.inner_icache.mainPipe."
_ICACHE = "Frontend_top.Frontend.inner_icache."
_DATA_BANKS = 8
_MAYBE_RVC_WIDTH = 32
_MAYBE_RVC_MASK = (1 << _MAYBE_RVC_WIDTH) - 1

_S1_CROSS = (
    (_MAIN + "s1_req_0_isCrossLine", _MAIN + "accessTrace_crossLine"),
    (_MAIN + "s1_req_1_isCrossLine", _MAIN + "s1_isCrossLine_1"),
)
_S1_HITS = tuple(
    (
        _MAIN + f"s1_hits_{req}_{line}",
        _MAIN + "s1_hits_r" + (f"_{req * 2 + line}" if req * 2 + line else ""),
    )
    for req in range(2)
    for line in range(2)
)
_S2_CORRUPT = tuple(
    (
        f"Frontend_top.Frontend._inner_icache_io_toIfu_corrupt_{req}_{line}",
        _ICACHE + f"__Vtogcov__io_toIfu_corrupt_{req}_{line}",
        _MAIN + f"io_toIfu_corrupt_{req}_{line}",
    )
    for req in range(2)
    for line in range(2)
)


ICACHE_MAINPIPE_COVERPOINTS = {
    "icache_mainpipe_s0_entry": "entry_behavior",
    "icache_mainpipe_s0_flush": "flush_behavior",
    "icache_mainpipe_s1_sram": "hit_bank_behavior",
    "icache_mainpipe_maybe_rvc_align": "alignment_behavior",
    "icache_mainpipe_s1_backpressure": "stall_behavior",
    "icache_mainpipe_s1_flush": "flush_behavior",
    "icache_mainpipe_s1_refill": "refill_behavior",
    "icache_mainpipe_s1_miss": "miss_request_behavior",
    "icache_mainpipe_s1_protection": "protection_behavior",
    "icache_mainpipe_s2_ecc": "ecc_behavior",
}


ICACHE_MAINPIPE_SAMPLER_BIN_KEYS = frozenset(
    {
        ("icache_mainpipe_s0_entry", "single_request_latched"),
        ("icache_mainpipe_s0_entry", "ftq_waylookup_skew"),
        ("icache_mainpipe_s0_entry", "dual_request_data_read"),
        ("icache_mainpipe_s0_entry", "data_array_backpressure"),
        ("icache_mainpipe_s0_entry", "s1_busy_backpressure"),
        ("icache_mainpipe_s0_flush", "global_flush_cancels_entry"),
        ("icache_mainpipe_s0_flush", "bpu_match_cancels_entry"),
        ("icache_mainpipe_s0_flush", "bpu_miss_allows_entry"),
        ("icache_mainpipe_s1_sram", "single_line_sram_hit"),
        ("icache_mainpipe_s1_sram", "cross_line_dual_sram_hit"),
        ("icache_mainpipe_s1_sram", "single_line_bank_range"),
        ("icache_mainpipe_s1_sram", "dual_request_independent"),
        ("icache_mainpipe_maybe_rvc_align", "sram_req0_line0_shift_right"),
        ("icache_mainpipe_maybe_rvc_align", "sram_req0_line1_shift_left"),
        ("icache_mainpipe_maybe_rvc_align", "sram_req1_shift_right"),
        ("icache_mainpipe_maybe_rvc_align", "sram_req1_shift_left_zero"),
        ("icache_mainpipe_maybe_rvc_align", "sram_req1_line1_shift_left"),
        ("icache_mainpipe_maybe_rvc_align", "invalid_req1_masked"),
        ("icache_mainpipe_maybe_rvc_align", "mshr_request_line_alignment"),
        ("icache_mainpipe_maybe_rvc_align", "mixed_source_merge"),
        ("icache_mainpipe_s1_backpressure", "hit_response_stall"),
        ("icache_mainpipe_s1_backpressure", "refill_completion_stall"),
        ("icache_mainpipe_s1_backpressure", "pending_miss_blocks_upstream"),
        ("icache_mainpipe_s1_flush", "global_flush_clears_s1_hit"),
        ("icache_mainpipe_s1_flush", "global_flush_clears_s1_pending_miss"),
        ("icache_mainpipe_s1_flush", "bpu_match_clears_s1"),
        ("icache_mainpipe_s1_flush", "bpu_miss_keeps_s1"),
        ("icache_mainpipe_s1_flush", "late_refill_ignored_after_flush"),
        ("icache_mainpipe_s1_flush", "flush_wins_matching_refill"),
        ("icache_mainpipe_s1_flush", "flush_cancels_registered_refill"),
        ("icache_mainpipe_s1_refill", "clean_refill_match"),
        ("icache_mainpipe_s1_refill", "nonmatching_refill_ignored"),
        ("icache_mainpipe_s1_refill", "corrupt_refill_saved"),
        ("icache_mainpipe_s1_refill", "cross_line_split_refill"),
        ("icache_mainpipe_s1_refill", "refill_request_line_selective"),
        ("icache_mainpipe_s1_miss", "four_line_fixed_priority"),
        ("icache_mainpipe_s1_miss", "missunit_backpressure_stable"),
        ("icache_mainpipe_s1_miss", "has_send_no_duplicate"),
        ("icache_mainpipe_s1_miss", "invalid_line_no_miss"),
        ("icache_mainpipe_s1_protection", "itlb_over_pmp_priority"),
        ("icache_mainpipe_s1_protection", "pmp_exception_suppresses_miss"),
        ("icache_mainpipe_s1_protection", "pmp_mmio_suppresses_refill"),
        ("icache_mainpipe_s1_protection", "pbmt_uncache_suppresses_refill"),
        ("icache_mainpipe_s1_protection", "tl_error_to_exception"),
        ("icache_mainpipe_s2_ecc", "meta_code_mismatch_single_way"),
        ("icache_mainpipe_s2_ecc", "meta_multiway_hit"),
        ("icache_mainpipe_s2_ecc", "meta_code_mismatch_zero_way_ignored"),
        ("icache_mainpipe_s2_ecc", "meta_invalid_line_masked"),
        ("icache_mainpipe_s2_ecc", "data_ecc_selected_valid_sram_bank"),
        ("icache_mainpipe_s2_ecc", "data_ecc_unselected_bank_ignored"),
        ("icache_mainpipe_s2_ecc", "data_ecc_mshr_bypass_skips_sram_bank"),
        ("icache_mainpipe_s2_ecc", "data_ecc_port_miss_ignored"),
        ("icache_mainpipe_s2_ecc", "global_flush_clears_s2"),
        ("icache_mainpipe_s2_ecc", "bpu_s3_flush_keeps_s2"),
    }
)


_SIGNALS = {
    "ftq_valid": (_ICACHE + "__Vtogcov__io_fromFtq_toMainPipe_valid",),
    "ftq_ready": (
        "Frontend_top.Frontend._inner_icache_io_fromFtq_toMainPipe_ready",
        _ICACHE + "__Vtogcov__io_fromFtq_toMainPipe_ready",
    ),
    "from_valid": (_MAIN + "io_fromWayLookup_valid", _MAIN + "__Vtogcov__io_fromWayLookup_valid"),
    "from_ready": (_MAIN + "io_fromWayLookup_ready", _MAIN + "__Vtogcov__io_fromWayLookup_ready"),
    "data_ready": (
        _ICACHE + "dataArray.io_read_req_ready",
        _ICACHE + "dataArray.__Vtogcov__io_read_req_ready",
    ),
    "data_valid": (
        _ICACHE + "dataArray.io_read_req_valid",
        _ICACHE + "dataArray.__Vtogcov__io_read_req_valid",
    ),
    "data_req1_valid": (
        _ICACHE + "dataArray.io_read_req_bits_1_valid",
        # Both outputs are wired to MainPipe.s0_realTwoFetchValid in full RTL.
        "Frontend_top.Frontend._inner_icache_io_toFtq_fromMainPipe_realTwoFetchValid",
        _ICACHE + "__Vtogcov__io_toFtq_fromMainPipe_realTwoFetchValid",
    ),
    "io_flush": (
        "Frontend_top.Frontend.inner_ftq.redirect_1_valid",
        _ICACHE + "__Vtogcov__io_fromFtq_redirectFlush",
    ),
    "s0_flush": (_MAIN + "s0_flush", _MAIN + "__Vtogcov__s0_flush"),
    "bpu_valid": (
        "inner_icache.mainPipe.io_flushFromBpu_s3_valid",
        _ICACHE + "__Vtogcov__io_fromFtq_flushFromBpu_s3_valid",
        "inner_icache.io_fromFtq_flushFromBpu_s3_valid",
    ),
    "bpu_flag": (
        "inner_icache.mainPipe.io_flushFromBpu_s3_bits_flag",
        _ICACHE + "__Vtogcov__io_fromFtq_flushFromBpu_s3_bits_flag",
        "inner_icache.io_fromFtq_flushFromBpu_s3_bits_flag",
    ),
    "bpu_value": (
        "inner_icache.mainPipe.io_flushFromBpu_s3_bits_value",
        _ICACHE + "__Vtogcov__io_fromFtq_flushFromBpu_s3_bits_value",
        "inner_icache.io_fromFtq_flushFromBpu_s3_bits_value",
    ),
    "s1_ready": (_MAIN + "s1_ready", _MAIN + "__Vtogcov__s1_ready"),
    "s0_fire": (_MAIN + "s0_fire", _MAIN + "__Vtogcov__s0_fire"),
    "s1_valid": (_MAIN + "s1_valid", _MAIN + "__Vtogcov__s1_valid"),
    "s1_flush": (_MAIN + "s1_flush", _MAIN + "__Vtogcov__s1_flush"),
    "s0_ftq_flag": (
        _ICACHE + "__Vtogcov__io_fromFtq_toMainPipe_bits_req_0_ftqIdx_flag",
    ),
    "s0_ftq_value": (
        _ICACHE + "__Vtogcov__io_fromFtq_toMainPipe_bits_req_0_ftqIdx_value",
    ),
    "s1_ftq_flag": (
        _MAIN + "s1_req_0_ftqIdx_flag",
        _MAIN + "__Vtogcov__s1_req_0_ftqIdx_flag",
    ),
    "s1_ftq_value": (
        _MAIN + "s1_req_0_ftqIdx_value",
        _MAIN + "__Vtogcov__s1_req_0_ftqIdx_value",
    ),
    "req1_valid": (_MAIN + "s1_req_1_valid",),
    "req0_end_position": (_MAIN + "s1_req_0_endPosition",),
    "two_fetch_valid": (_MAIN + "s1_twoFetchValid",),
    "align_shift_right": (_MAIN + "s1_maybeRvcAlignInfo_shouldShiftRight",),
    "align_first_range": (_MAIN + "s1_maybeRvcAlignInfo_firstBlockRange",),
    "align_total_range": (_MAIN + "s1_maybeRvcAlignInfo_totalBlockRange",),
    "toifu_maybe_rvc_map": TO_IFU_MAP,
    "toifu_first_range": (
        _ICACHE + "__Vtogcov__io_toIfu_req_bits_firstRange",
        _MAIN + "s1_maybeRvcAlignInfo_firstBlockRange",
    ),
    "toifu_total_range": (
        _ICACHE + "__Vtogcov__io_toIfu_req_bits_totalRange",
        _MAIN + "s1_maybeRvcAlignInfo_totalBlockRange",
    ),
    "miss_resp_maybe_rvc_map": (
        _MAIN + "io_missResp_bits_maybeRvcMap",
        _MAIN + "__Vtogcov__io_missResp_bits_maybeRvcMap",
    ),
    "backend_exception": (_MAIN + "s1_req_0_hasBackendException",),
    "cross0": _S1_CROSS[0],
    "cross1": _S1_CROSS[1],
    "toifu_valid": (
        "Frontend_top.Frontend._inner_icache_io_toIfu_req_valid",
        _ICACHE + "__Vtogcov__io_toIfu_req_valid",
    ),
    "toifu_ready": (_ICACHE + "__Vtogcov__io_toIfu_req_ready",),
    "s1_fire": (_MAIN + "s1_fire",),
    "fetch_finish": (
        "Frontend_top.Frontend._inner_icache_io_toIfu_req_valid",
        _ICACHE + "__Vtogcov__io_toIfu_req_valid",
    ),
    "miss_req_valid": (_MAIN + "__Vtogcov__io_missReq_valid",),
    "miss_req_ready": (_MAIN + "__Vtogcov__io_missReq_ready",),
    "miss_req_vset": (
        _MAIN + "__Vtogcov__io_missReq_bits_vSetIdx",
        _ICACHE + "_mainPipe_io_missReq_bits_vSetIdx",
    ),
    "miss_req_paddr": (
        _MAIN + "__Vtogcov__io_missReq_bits_blkPAddr",
        _ICACHE + "_mainPipe_io_missReq_bits_blkPAddr",
    ),
    "miss_resp_valid": (
        _MAIN + "io_missResp_valid",
        _MAIN + "__Vtogcov__io_missResp_valid",
    ),
    "miss_resp_vset": (_MAIN + "__Vtogcov__io_missResp_bits_vSetIdx",),
    "miss_resp_paddr": (_MAIN + "__Vtogcov__io_missResp_bits_blkPAddr",),
    "s1_pTag": (_MAIN + "s1_pTag", _MAIN + "__Vtogcov__s1_pTag"),
    "miss_resp_corrupt": MISS_RESPONSE_ERROR_PATHS["corrupt"],
    "miss_resp_denied": MISS_RESPONSE_ERROR_PATHS["denied"],
    "mshr_reg": tuple(
        _MAIN + f"s1_mshrValidReg_{req}_{line}"
        for req in range(2)
        for line in range(2)
    ),
    "pmp_instr": MAIN_PMP_INSTR,
    "pmp_mmio": MAIN_PMP_MMIO,
    "itlb_exception": (
        _MAIN + "s1_exceptionInfo_0_itlbException_value",
        _MAIN + "__Vtogcov__s1_exceptionInfo_0_itlbException_value",
    ),
    "exception": MAIN_EXCEPTIONS[0],  # Protection bins describe request 0.
    "req1_exception": MAIN_EXCEPTIONS[1],
    "is_mmio": (_MAIN + "s1_isMmio",),
    "pbmt": (_MAIN + "s1_wayLookupEntry_0_itlbPbmt",),
    "s2_valid": (),
    "error_valid": (_MAIN + "io_error_valid", _MAIN + "__Vtogcov__io_error_valid"),
    "error_meta": (_MAIN + "io_error_bits_source_tag",),
    "error_data": (_MAIN + "io_error_bits_source_data",),
}

_EVIDENCE_SCALARS = frozenset(
    {
        "ftq_valid",
        "ftq_ready",
        "from_valid",
        "from_ready",
        "data_ready",
        "data_valid",
        "io_flush",
        "s0_flush",
        "bpu_valid",
        "bpu_flag",
        "bpu_value",
        "s1_ready",
        "s0_fire",
        "s1_valid",
        "s1_flush",
        "s0_ftq_flag",
        "s0_ftq_value",
        "s1_ftq_flag",
        "s1_ftq_value",
        "req1_valid",
        "two_fetch_valid",
        "align_shift_right",
        "align_first_range",
        "align_total_range",
        "toifu_maybe_rvc_map",
        "toifu_first_range",
        "toifu_total_range",
        "miss_resp_maybe_rvc_map",
        "backend_exception",
        "cross0",
        "cross1",
        "toifu_valid",
        "toifu_ready",
        "s1_fire",
        "fetch_finish",
        "miss_req_valid",
        "miss_req_ready",
        "miss_req_vset",
        "miss_resp_valid",
        "miss_resp_corrupt",
        "miss_resp_denied",
        "pmp_instr",
        "pmp_mmio",
        "itlb_exception",
        "exception",
        "req1_exception",
        "is_mmio",
        "pbmt",
        "s2_valid",
        "error_valid",
        "error_meta",
        "error_data",
    }
)


def _read(recorder, key: str) -> Optional[int]:
    dut = getattr(getattr(recorder, "env", None), "dut", None)
    if dut is None:
        return None
    return recorder._read_first_dut_signal(dut, _SIGNALS[key])


def _read_names(recorder, names: Iterable[str]) -> tuple[Optional[int], ...]:
    dut = getattr(getattr(recorder, "env", None), "dut", None)
    if dut is None:
        return tuple(None for _ in names)
    return tuple(recorder._read_first_dut_signal(dut, (name,)) for name in names)


def _read_candidates(recorder, candidates: Iterable[Iterable[str]]) -> tuple[Optional[int], ...]:
    dut = getattr(getattr(recorder, "env", None), "dut", None)
    if dut is None:
        return tuple(None for _ in candidates)
    return tuple(recorder._read_first_dut_signal(dut, names) for names in candidates)


def _selected_aligned_maps(recorder) -> tuple[Optional[int], ...]:
    """Read the DataHoldBypass mux output used by toIfu.maybeRvcMap."""
    selected = []
    for index, comb_suffix, enable_suffix in (
        (0, "", "_1"), (1, "_3", "_4"),
        (2, "_6", "_7"), (3, "_9", "_10"),
    ):
        enable = _read_candidates(recorder, ((
            _MAIN + f"_s1_alignedMaybeRvcMapVec_T{enable_suffix}",
        ),))[0]
        comb = _read_candidates(recorder, ((
            _MAIN + f"_s1_alignedMaybeRvcMapVec_T{comb_suffix}",
        ),))[0]
        held = _read_candidates(recorder, ((
            _MAIN + "s1_alignedMaybeRvcMapVec_r" + ("" if index == 0 else f"_{index}"),
        ),))[0]
        if enable is None:
            selected.append(_read_candidates(recorder, ((
                _MAIN + "s1_alignedMaybeRvcMapVec_REG" + ("" if index == 0 else f"_{index}"),
            ),))[0])
        else:
            selected.append(comb if int(enable) else held)
    return tuple(selected)


def _vec(
    recorder,
    stem: str,
    count: int,
    *,
    first_unsuffixed: bool = False,
) -> tuple[Optional[int], ...]:
    names = []
    for index in range(count):
        suffix = "" if first_unsuffixed and index == 0 else f"_{index}"
        names.append(_MAIN + stem + suffix)
    return _read_names(recorder, names)


def _on(value: Optional[int]) -> bool:
    return value is not None and int(value) != 0


def _off(value: Optional[int]) -> bool:
    return value is not None and int(value) == 0


def _known(values: Iterable[Optional[int]]) -> bool:
    return all(value is not None for value in values)


def _bits(values: Iterable[Optional[int]]) -> tuple[int, ...]:
    return tuple(int(value or 0) for value in values)


def _parity(value: Optional[int]) -> Optional[int]:
    if value is None:
        return None
    return int(value).bit_count() & 1


def _ecc_mismatch(data: Optional[int], code: Optional[int]) -> bool:
    parity = _parity(data)
    return parity is not None and code is not None and parity != (int(code) & 1)


def _meta_ecc_mismatch(
    ptag: Optional[int], maybe_rvc_map: Optional[int], code: Optional[int]
) -> bool:
    tag_parity = _parity(ptag)
    rvc_parity = _parity(maybe_rvc_map)
    return (
        tag_parity is not None
        and rvc_parity is not None
        and code is not None
        and (tag_parity ^ rvc_parity) != (int(code) & 1)
    )


def _s2_valid_lines(prev: Optional[dict[str, Any]], s: dict[str, Any]) -> tuple[bool, ...]:
    if not prev or not _on(prev["s1_fire"]):
        return (False, False, False, False)
    req1_valid = _on(prev["req1_valid"])
    cross = s["s2_cross"]
    return (
        True,
        _on(cross[0]),
        req1_valid,
        req1_valid and _on(cross[1]),
    )


def _s2_bank_selected(
    offset: Optional[int], end_offset: Optional[int], line: int, bank: int, cross: bool
) -> Optional[bool]:
    if offset is None or end_offset is None:
        return None
    bank_low = (int(offset) >> 3) & (_DATA_BANKS - 1)
    bank_high = (int(end_offset) >> 3) & (_DATA_BANKS - 1)
    if line == 0:
        return bank >= bank_low and (cross or bank <= bank_high)
    return cross and bank <= bank_high


def _valid_requests_exception_free(s: dict[str, Any]) -> bool:
    """Require known clean exceptions only for requests participating in s1."""
    return _off(s["exception"]) and (
        _off(s["req1_valid"])
        or (_on(s["req1_valid"]) and _off(s["req1_exception"]))
    )


def _pure_cache_hit(
    s: dict[str, Any],
    hits: tuple[Optional[int], ...],
    mshr_reg: tuple[Optional[int], ...],
) -> bool:
    """Return true only when every valid fetch line is a non-refill hit."""
    if not _on(s["s1_valid"]) or not _off(s["s1_flush"]):
        return False
    if not _off(s["pmp_mmio"]) or not _off(s["is_mmio"]):
        return False
    if not _off(s["itlb_exception"]) or not _valid_requests_exception_free(s):
        return False
    if not _known((s["cross0"], s["cross1"], s["req1_valid"])):
        return False
    if not _known(hits) or not _known(mshr_reg):
        return False

    # MainPipe has one mandatory line for request 0; the remaining lines are
    # present only for cross-line/request-1 fetches.
    valid_lines = [True, _on(s["cross0"]), _on(s["req1_valid"]),
                   _on(s["req1_valid"]) and _on(s["cross1"])]
    hit_bits = _bits(hits)
    mshr_reg_bits = _bits(mshr_reg)
    return all(not valid_lines[index] or hit_bits[index] for index in range(4)) and not any(
        mshr_reg_bits[index] for index in range(4)
    )


def _all_valid_lines_cache_hit(
    s: dict[str, Any], hits: tuple[Optional[int], ...]
) -> bool:
    """Return true when every valid s1 line is a cache hit without protection faults."""
    if not _on(s["s1_valid"]) or any(_bits(s["should"])):
        return False
    if not _off(s["pmp_mmio"]) or not _off(s["is_mmio"]):
        return False
    if not _off(s["itlb_exception"]) or not _valid_requests_exception_free(s):
        return False
    if not _known((s["cross0"], s["cross1"], s["req1_valid"])):
        return False

    valid_lines = (
        True,
        _on(s["cross0"]),
        _on(s["req1_valid"]),
        _on(s["req1_valid"]) and _on(s["cross1"]),
    )
    return all(not valid or _on(hits[index]) for index, valid in enumerate(valid_lines))


def _last_pending_refill(should: tuple[int, ...], mshr: tuple[int, ...]) -> int | None:
    """Return the sole outstanding line completed by this refill response."""
    pending = [index for index, value in enumerate(should) if value]
    matches = [index for index in pending if mshr[index]]
    if len(pending) == 1 and len(matches) == 1:
        return matches[0]
    return None


def _s1_bank_sram_names(req: int, bank: int) -> tuple[str, ...]:
    if bank < _DATA_BANKS - 1:
        return (_MAIN + f"s1_bankSramValid_{req}_{bank}",)
    if req == 0:
        return (_MAIN + "s1_sramRespValid",)
    return (_MAIN + "s1_sramValid_1_0",)


def _bpu_s3_flush(s: dict[str, Any]) -> BpuS3Flush:
    return BpuS3Flush(
        valid=s.get("bpu_valid"),
        flag=s.get("bpu_flag"),
        value=s.get("bpu_value"),
    )


def _ftq_ptr_from_snapshot(s: dict[str, Any], prefix: str) -> tuple[int, int] | None:
    flag = s.get(f"{prefix}_ftq_flag")
    value = s.get(f"{prefix}_ftq_value")
    if flag is None or value is None:
        return None
    return int(flag), int(value)


def _bpu_flush_matches_or_before_current(
    s: dict[str, Any], prefix: str
) -> bool | None:
    return ftq_ptr_matches_or_before(_bpu_s3_flush(s), _ftq_ptr_from_snapshot(s, prefix))


def _bpu_flush_is_after_current(s: dict[str, Any], prefix: str) -> bool | None:
    return ftq_ptr_is_strictly_after_current(
        _bpu_s3_flush(s), _ftq_ptr_from_snapshot(s, prefix)
    )


def _mark(
    recorder,
    group: str,
    bin_name: str,
    cycle: int,
    condition: bool,
    evidence: dict[str, Any],
) -> None:
    flags = getattr(recorder, "_pending_mainpipe_flags", None)
    if flags is not None:
        flags[bin_name] = bool(condition)
        pending_evidence = getattr(recorder, "_pending_mainpipe_evidence", None)
        if isinstance(pending_evidence, dict):
            if pending_evidence is not evidence:
                pending_evidence.clear()
                pending_evidence.update(evidence)
            if condition and isinstance(pending_evidence, BinEvidence):
                pending_evidence.capture(group, bin_name, evidence)
        return
    if condition:
        recorder.mark(
            group,
            bin_name,
            cycle,
            evidence,
            coverpoint=ICACHE_MAINPIPE_COVERPOINTS[group],
        )


def reset_icache_mainpipe_coverage_state(recorder) -> None:
    recorder._icache_mainpipe_cov_state = {
        "prev": None,
        # ICacheMainPipe.s2_valid is optimized out of the generated
        # Verilator model.  Mirror its ValidHold(s1_fire, false, io.flush)
        # state from observable DUT signals.  This is the value before the
        # current cycle's sequential update, matching the RTL cover intent.
        "s2_valid_shadow": False,
        "four_line_ready_cycles": 0,
        "miss_backpressure_cycles": 0,
        "ftq_waylookup_skew_pending": False,
        "ftq_waylookup_join_pending": False,
        "refill_completion_pending": None,
        "hit_stall_active": False,
        "registered_refill_pending": None,
        "req1_left_zero_modes_seen": set(),
        "mshr_alignment_cases_seen": set(),
    }


def _snapshot(recorder) -> dict[str, Any]:
    scalar = {key: _read(recorder, key) for key in _SIGNALS}
    scalar.update(
        {
            "hits": _read_candidates(recorder, _S1_HITS),
            "sram_valid": _read_names(
                recorder,
                (
                    _MAIN + "s1_sramRespValid",
                    _MAIN + "s1_sramValid_0_1",
                    _MAIN + "s1_sramValid_1_0",
                    _MAIN + "s1_sramValid_1_1",
                ),
            ),
            "waymask": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s1_wayLookupEntry_{req}_waymask_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "start_vaddr": _read_names(
                recorder,
                (
                    _MAIN + "s1_req_0_vAddr_0_addr",
                    _MAIN + "s1_req_1_vAddr_0_addr",
                ),
            ),
            "align_shift_num": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s1_maybeRvcAlignInfo_shiftNum_{index}"
                    for index in range(4)
                ),
            ),
            "sram_raw_maps": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s1_wayLookupEntry_{req}_maybeRvcMap_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "sram_aligned_maps": _read_names(
                recorder,
                tuple(
                    _MAIN
                    + f"s1_maybeRvcAlignInfo_sramAlignedMaybeRvcMap_{req}_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "aligned_masks": _read_names(
                recorder,
                tuple(
                    _MAIN
                    + f"s1_maybeRvcAlignInfo_alignedMaybeRvcMaskVec_{req}_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "mshr_aligned_maps": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s1_mshrAlignedMaybeRvcMapReg_{req}"
                    for req in range(2)
                ),
            ),
            "aligned_map_vec": _selected_aligned_maps(recorder),
            "bank_sram": _read_names(
                recorder,
                tuple(
                    name
                    for req in range(2)
                    for bank in range(_DATA_BANKS)
                    for name in _s1_bank_sram_names(req, bank)
                ),
            ),
            "mshr": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s1_mshrValid_{req}_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "bank_mshr": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s1_bankMshrValid_{req}_{bank}"
                    for req in range(2)
                    for bank in range(_DATA_BANKS)
                ),
            ),
            "bank_mshr_reg": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s1_bankMshrValidReg_{req}_{bank}"
                    for req in range(2)
                    for bank in range(_DATA_BANKS)
                ),
            ),
            "should": _vec(recorder, "s1_shouldFetch", 4),
            "has_send": _vec(recorder, "s1_hasSend_valid", 4, first_unsuffixed=True),
            "arb_valid": _read_names(
                recorder,
                tuple(
                    _MAIN + f"toMissArbiter.io_in_{index}_valid"
                    for index in range(4)
                ),
            ),
            "tl_corrupt": _vec(
                recorder,
                "s1_tlCorrupt_r",
                4,
                first_unsuffixed=True,
            ),
            "tl_denied": _read_names(
                recorder,
                (
                    _MAIN + "s1_tlDenied_0_0",
                    _MAIN + "s1_tlDenied_r_1",
                    _MAIN + "s1_tlDenied_r_2",
                    _MAIN + "s1_tlDenied_r_3",
                ),
            ),
            "vset": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s1_req_{req}_vSetIdx_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "s2_corrupt": _read_candidates(recorder, _S2_CORRUPT),
            "s2_meta_hitnum": _read_names(
                recorder,
                tuple(
                    _MAIN
                    + "s2_corruptInfo_metaCorrupt_hitNum"
                    + ("" if index == 0 else f"_{index}")
                    for index in range(4)
                ),
            ),
            "s2_meta_maps": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s2_wayLookupEntry_{req}_maybeRvcMap_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "s2_meta_codes": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s2_wayLookupEntry_{req}_metaCodes_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "s2_ptag": _read_names(recorder, (_MAIN + "s2_pTag",)),
            "s2_cross": _read_names(
                recorder,
                tuple(_MAIN + f"s2_isCrossLine_{req}" for req in range(2)),
            ),
            "s2_end_offset": _read_candidates(recorder, MAIN_S2_END_OFFSETS),
            "s2_offset": _read_names(
                recorder,
                tuple(_MAIN + f"s2_offset_{req}" for req in range(2)),
            ),
            "s2_sram_data": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s2_sramDatas_{req}_{bank}"
                    for req in range(2)
                    for bank in range(_DATA_BANKS)
                ),
            ),
            "s2_sram_code": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s2_sramCodes_{req}_{bank}"
                    for req in range(2)
                    for bank in range(_DATA_BANKS)
                ),
            ),
            "s2_bank_sram": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s2_bankSramValid_{req}_{bank}"
                    for req in range(2)
                    for bank in range(_DATA_BANKS)
                ),
            ),
            "s2_sram_hits": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s2_sramHits_{req}_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "s2_waymask": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s2_wayMask_{req}_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
            "mshr_reg": _read_names(
                recorder,
                tuple(
                    _MAIN + f"s1_mshrValidReg_{req}_{line}"
                    for req in range(2)
                    for line in range(2)
                ),
            ),
        }
    )
    if scalar["cross0"] is None and _known(
        (scalar["start_vaddr"][0], scalar["req0_end_position"])
    ):
        scalar["cross0"] = half_aligned_cross_line(
            scalar["start_vaddr"][0], scalar["req0_end_position"]
        )
    return scalar


def shared_icache_cycle_view(recorder) -> dict[str, Any]:
    """Build the main-pipe view once for this cycle."""
    return recorder.domain_cycle_view("icache.mainpipe", lambda: _snapshot(recorder))


def evaluate_icache_mainpipe_coverage(
    recorder, env, cycle: int
) -> tuple[dict[str, bool], dict[str, Any]]:
    """Update MainPipe history and return same-cycle flags/evidence without marking."""
    flags = {bin_name: False for _, bin_name in ICACHE_MAINPIPE_SAMPLER_BIN_KEYS}
    evidence: dict[str, Any] = BinEvidence()
    recorder._pending_mainpipe_flags = flags
    recorder._pending_mainpipe_evidence = evidence
    try:
        sample_icache_mainpipe_coverage(recorder, env, cycle)
    finally:
        recorder._pending_mainpipe_flags = None
        recorder._pending_mainpipe_evidence = None
    return flags, evidence


def sample_icache_mainpipe_coverage(recorder, env, cycle: int) -> None:
    del env
    state = getattr(recorder, "_icache_mainpipe_cov_state", None)
    if state is None:
        reset_icache_mainpipe_coverage_state(recorder)
        state = recorder._icache_mainpipe_cov_state

    s = shared_icache_cycle_view(recorder)
    prev = state["prev"]
    should = _bits(s["should"])
    hits = _bits(s["hits"])
    mshr = _bits(s["mshr"])
    mshr_reg = _bits(s["mshr_reg"])
    has_send = _bits(s["has_send"])
    corrupt = tuple(
        None if value is None else int(value) for value in s["s2_corrupt"]
    )
    evidence = {
        key: value
        for key, value in s.items()
        if key in _EVIDENCE_SCALARS and value is not None
    }
    evidence.update(
        {
            "should_fetch": should,
            "hits": hits,
            "mshr_valid": mshr,
            "mshr_valid_reg": mshr_reg,
            "has_send": has_send,
            "sram_valid": tuple(s["sram_valid"]),
            "waymask": tuple(s["waymask"]),
            "s2_corrupt": corrupt,
        }
    )

    s2_valid_shadow_before = bool(state["s2_valid_shadow"])
    if _on(s["io_flush"]):
        s2_valid_shadow_after = False
    elif _on(s["s1_fire"]):
        s2_valid_shadow_after = True
    else:
        s2_valid_shadow_after = s2_valid_shadow_before
    s2_valid_observed = s["s2_valid"]
    evidence.update(
        {
            "s2_valid_shadow_before": int(s2_valid_shadow_before),
            "s2_valid_shadow_after": int(s2_valid_shadow_after),
            "s2_valid_shadow_source": "s1_fire_hold_until_global_flush",
            "s2_valid_observed": s2_valid_observed,
            "s2_valid_shadow_matches_observed": (
                None
                if s2_valid_observed is None
                else int(_on(s2_valid_observed) == s2_valid_shadow_before)
            ),
        }
    )

    shift_num = s["align_shift_num"]
    raw_maps = s["sram_raw_maps"]
    sram_aligned_maps = s["sram_aligned_maps"]
    aligned_masks = s["aligned_masks"]
    mshr_aligned_maps = s["mshr_aligned_maps"]
    aligned_map_vec = s["aligned_map_vec"]
    evidence.update(
        {
            "align_shift_num": shift_num,
            "sram_raw_maps": raw_maps,
            "sram_aligned_maps": sram_aligned_maps,
            "aligned_masks": aligned_masks,
            "mshr_aligned_maps": mshr_aligned_maps,
            "aligned_map_vec": aligned_map_vec,
        }
    )
    if _known((*shift_num, *raw_maps, s["align_shift_right"])):
        expected_sram_aligned = (
            int(raw_maps[0]) >> int(shift_num[0]),
            (int(raw_maps[1]) << (int(shift_num[1]) + 1)) & _MAYBE_RVC_MASK,
            (
                int(raw_maps[2]) >> int(shift_num[2])
                if _on(s["align_shift_right"])
                else (int(raw_maps[2]) << int(shift_num[2])) & _MAYBE_RVC_MASK
            ),
            (int(raw_maps[3]) << (int(shift_num[3]) + 2)) & _MAYBE_RVC_MASK,
        )
        evidence["expected_sram_aligned_maps"] = expected_sram_aligned
        if _known(sram_aligned_maps):
            evidence["sram_alignment_matches"] = (
                _bits(sram_aligned_maps) == expected_sram_aligned
            )
    if _known((*aligned_masks, *aligned_map_vec, s["two_fetch_valid"])):
        effective_masks = list(_bits(aligned_masks))
        if not _on(s["two_fetch_valid"]):
            effective_masks[2:] = (0, 0)
        expected_output_map = 0
        for aligned_map, mask in zip(aligned_map_vec, effective_masks):
            expected_output_map |= int(aligned_map) & int(mask)
        expected_output_map &= _MAYBE_RVC_MASK
        evidence["effective_aligned_masks"] = tuple(effective_masks)
        evidence["expected_toifu_maybe_rvc_map"] = expected_output_map
        if s["toifu_maybe_rvc_map"] is not None:
            evidence["toifu_maybe_rvc_map_matches"] = (
                int(s["toifu_maybe_rvc_map"]) == expected_output_map
            )
    if _known(
        (
            s["align_first_range"],
            s["align_total_range"],
            s["two_fetch_valid"],
            s["toifu_first_range"],
            s["toifu_total_range"],
        )
    ):
        expected_total_range = (
            int(s["align_total_range"])
            if _on(s["two_fetch_valid"])
            else int(s["align_first_range"])
        )
        evidence["range_output_matches"] = (
            int(s["toifu_first_range"]) == int(s["align_first_range"])
            and int(s["toifu_total_range"]) == expected_total_range
        )

    pending_miss = _on(s["s1_valid"]) and any(should)
    refill_match = _on(s["miss_resp_valid"]) and any(mshr)
    s1_vset = s["vset"][0]
    refill_vset = s["miss_resp_vset"]
    vset_mismatch = (
        _known((s1_vset, refill_vset)) and int(s1_vset) != int(refill_vset)
    )
    # A miss-response block address contains pTag followed by the page-local
    # cacheline index.  The ICache has 64-B lines and 4-KiB pages, so removing
    # its six cacheline-index bits yields the pTag compared by checkMshrHitVec.
    ptag_mismatch = (
        _known((s["s1_pTag"], s["miss_resp_paddr"]))
        and (int(s["miss_resp_paddr"]) >> 6) != int(s["s1_pTag"])
    )
    pure_cache_hit = _pure_cache_hit(s, hits, mshr_reg)
    all_valid_lines_cache_hit = _all_valid_lines_cache_hit(s, s["hits"])
    last_pending_line = (
        _last_pending_refill(should, mshr)
        if _on(s["s1_valid"]) and _on(s["miss_resp_valid"])
        else None
    )
    global_s0_flush = _on(s["io_flush"])
    global_s1_flush = _on(s["s1_flush"]) and _off(s["bpu_valid"])
    bpu_s1_flush = _on(s["s1_flush"]) and _on(s["bpu_valid"])
    s0_bpu_match = _bpu_flush_matches_or_before_current(s, "s0")
    s1_bpu_match = _bpu_flush_matches_or_before_current(s, "s1")
    previous_global_s0_candidate = (
        prev is not None
        and _on(prev["ftq_valid"])
        and _on(prev["from_valid"])
        and _on(prev["data_ready"])
        and _on(prev["s1_ready"])
        and _off(prev["io_flush"])
    )
    s0_bpu_miss = _bpu_flush_is_after_current(s, "s0")
    s1_bpu_miss = _bpu_flush_is_after_current(s, "s1")
    ftq_fire = _on(s["ftq_valid"]) and _on(s["ftq_ready"])
    from_fire = _on(s["from_valid"]) and _on(s["from_ready"])
    data_fire = _on(s["data_valid"]) and _on(s["data_ready"])

    # Most bins sample the testpoint Condition and keep Checkpoint signals as
    # evidence.  Bins that explicitly describe a temporal handshake, such as
    # ftq_waylookup_skew, track the required sequence in recorder state.
    s0_accept_condition = (
        _on(s["from_valid"])
        and _on(s["data_ready"])
        and _on(s["s1_ready"])
        and _off(s["s0_flush"])
    )

    if global_s0_flush:
        state["ftq_waylookup_skew_pending"] = False
        state["ftq_waylookup_join_pending"] = False
    _mark(
        recorder,
        "icache_mainpipe_s0_entry",
        "ftq_waylookup_skew",
        cycle,
        bool(state["ftq_waylookup_join_pending"]) and _on(s["s1_valid"]),
        {**evidence, "skew_join_observed_prev_cycle": True},
    )
    state["ftq_waylookup_join_pending"] = False
    skew_condition = (
        _known((s["ftq_valid"], s["from_valid"]))
        and (_on(s["ftq_valid"]) != _on(s["from_valid"]))
        and (_on(s["ftq_valid"]) or _on(s["from_valid"]))
        and _off(s["s0_flush"])
        and not ftq_fire
        and not from_fire
    )
    if skew_condition:
        state["ftq_waylookup_skew_pending"] = True
    if (
        state["ftq_waylookup_skew_pending"]
        and ftq_fire
        and from_fire
        and data_fire
        and _off(s["s0_flush"])
    ):
        state["ftq_waylookup_join_pending"] = True
        state["ftq_waylookup_skew_pending"] = False

    _mark(
        recorder,
        "icache_mainpipe_s0_entry",
        "single_request_latched",
        cycle,
        s0_accept_condition and _off(s["data_req1_valid"]),
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s0_entry",
        "dual_request_data_read",
        cycle,
        s0_accept_condition and _on(s["data_req1_valid"]),
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s0_entry",
        "data_array_backpressure",
        cycle,
        _on(s["from_valid"])
        and _on(s["s1_ready"])
        and _off(s["data_ready"])
        and _off(s["s0_flush"]),
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s0_entry",
        "s1_busy_backpressure",
        cycle,
        _on(s["from_valid"])
        and _on(s["s1_valid"])
        and _off(s["s1_ready"]),
        evidence,
    )

    _mark(
        recorder,
        "icache_mainpipe_s0_flush",
        "global_flush_cancels_entry",
        cycle,
        (
            _on(s["ftq_valid"])
            and _on(s["from_valid"])
            and global_s0_flush
            and _on(s["data_ready"])
            and _on(s["s1_ready"])
        )
        or (
            previous_global_s0_candidate
            and global_s0_flush
            and _off(s["s0_fire"])
        ),
        {
            **evidence,
            "previous_global_s0_candidate": bool(previous_global_s0_candidate),
        },
    )
    _mark(
        recorder,
        "icache_mainpipe_s0_flush",
        "bpu_match_cancels_entry",
        cycle,
        _on(s["ftq_valid"])
        and _on(s["from_valid"])
        and _off(s["io_flush"])
        and _on(s["bpu_valid"])
        and s0_bpu_match is True
        and _on(s["data_ready"])
        and _on(s["s1_ready"]),
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s0_flush",
        "bpu_miss_allows_entry",
        cycle,
        _on(s["ftq_valid"])
        and _on(s["from_valid"])
        and _off(s["io_flush"])
        and _on(s["bpu_valid"])
        and s0_bpu_miss is True
        and _on(s["data_ready"])
        and _on(s["s1_ready"]),
        evidence,
    )

    line_valid = (
        1,
        int(_on(s["cross0"])),
        int(_on(s["req1_valid"])),
        int(_on(s["req1_valid"]) and _on(s["cross1"])),
    )
    protection_shape_known = _known((s["cross0"], s["req1_valid"])) and (
        not _on(s["req1_valid"]) or s["cross1"] is not None
    )
    valid_line_miss = protection_shape_known and all(
        not valid or hit is not None
        for valid, hit in zip(line_valid, s["hits"])
    ) and any(
        valid and _off(hit)
        for valid, hit in zip(line_valid, s["hits"])
    )
    no_backend_exception = _off(s["backend_exception"])
    req0_hits = hits[:2]
    req1_hits = hits[2:]
    req0_should = should[:2]
    req1_should = should[2:]
    _mark(
        recorder,
        "icache_mainpipe_s1_sram",
        "single_line_sram_hit",
        cycle,
        _on(s["s1_valid"])
        and _off(s["cross0"])
        and _known(s["sram_valid"][:1])
        and _on(s["sram_valid"][0])
        and _known(s["waymask"][:1])
        and int(s["waymask"][0]) != 0
        and _known(s["hits"][:1])
        and hits[0] == 1
        and _off(s["pmp_instr"]),
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_sram",
        "cross_line_dual_sram_hit",
        cycle,
        _on(s["s1_valid"])
        and _on(s["cross0"])
        and _known(s["sram_valid"][:2])
        and _bits(s["sram_valid"][:2]) == (1, 1)
        and _known(s["waymask"][:2])
        and all(int(value) != 0 for value in s["waymask"][:2])
        and _known(s["hits"][:2])
        and hits[:2] == (1, 1),
        evidence,
    )
    start_offset0 = (
        None if s["start_vaddr"][0] is None else int(s["start_vaddr"][0]) & 0x3F
    )
    bank_sram0 = s["bank_sram"][:_DATA_BANKS]
    start_bank0 = None if start_offset0 is None else (start_offset0 & 0x1C) >> 2
    expected_single_line_banks = (
        ()
        if start_bank0 is None
        else tuple(1 if bank >= start_bank0 else 0 for bank in range(_DATA_BANKS))
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_sram",
        "single_line_bank_range",
        cycle,
        _on(s["s1_valid"])
        and _off(s["cross0"])
        and start_offset0 is not None
        and start_offset0 >= 8
        and _known(bank_sram0)
        and _bits(bank_sram0) == expected_single_line_banks,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_sram",
        "dual_request_independent",
        cycle,
        _on(s["s1_valid"])
        and _on(s["req1_valid"])
        and _known(s["waymask"])
        and _known(s["hits"])
        and _known(s["should"])
        and _known((s["cross0"], s["cross1"]))
        and int(s["cross0"]) != int(s["cross1"])
        and (
            s["waymask"][:2] != s["waymask"][2:]
            or req0_hits != req1_hits
            or req0_should != req1_should
        ),
        evidence,
    )

    req0_line0_sram = (
        _on(s["s1_valid"])
        and _off(s["req1_valid"])
        and _off(s["cross0"])
        and _on(s["sram_valid"][0])
        and _known((s["waymask"][0], raw_maps[0], shift_num[0]))
        and int(s["waymask"][0]) != 0
        and int(raw_maps[0]) != 0
        and int(shift_num[0]) > 0
    )
    _mark(
        recorder,
        "icache_mainpipe_maybe_rvc_align",
        "sram_req0_line0_shift_right",
        cycle,
        req0_line0_sram,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_maybe_rvc_align",
        "sram_req0_line1_shift_left",
        cycle,
        _on(s["s1_valid"])
        and _on(s["cross0"])
        and _known(s["sram_valid"][:2])
        and _bits(s["sram_valid"][:2]) == (1, 1)
        and _known((raw_maps[1], shift_num[1]))
        and int(raw_maps[1]) != 0,
        evidence,
    )

    req1_line0_sram = (
        _on(s["s1_valid"])
        and _on(s["req1_valid"])
        and _on(s["sram_valid"][2])
        and _known(
            (s["waymask"][2], raw_maps[2], shift_num[2], s["align_shift_right"])
        )
        and int(s["waymask"][2]) != 0
        and int(raw_maps[2]) != 0
    )
    _mark(
        recorder,
        "icache_mainpipe_maybe_rvc_align",
        "sram_req1_shift_right",
        cycle,
        req1_line0_sram
        and _on(s["align_shift_right"])
        and int(shift_num[2]) > 0,
        evidence,
    )
    if req1_line0_sram and _off(s["align_shift_right"]):
        mode = "zero" if int(shift_num[2]) == 0 else "left"
        state["req1_left_zero_modes_seen"].add(mode)
    evidence["req1_left_zero_modes_seen"] = tuple(
        sorted(state["req1_left_zero_modes_seen"])
    )
    _mark(
        recorder,
        "icache_mainpipe_maybe_rvc_align",
        "sram_req1_shift_left_zero",
        cycle,
        state["req1_left_zero_modes_seen"] >= {"left", "zero"},
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_maybe_rvc_align",
        "sram_req1_line1_shift_left",
        cycle,
        _on(s["s1_valid"])
        and _on(s["req1_valid"])
        and _on(s["cross1"])
        and _on(s["sram_valid"][3])
        and _known((raw_maps[3], shift_num[3]))
        and int(raw_maps[3]) != 0,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_maybe_rvc_align",
        "invalid_req1_masked",
        cycle,
        _on(s["s1_valid"])
        and _off(s["req1_valid"])
        and _off(s["two_fetch_valid"])
        and _known((*raw_maps[2:], *aligned_masks[2:]))
        and any(int(value) != 0 for value in raw_maps[2:]),
        evidence,
    )

    mshr_reg_bits = _bits(s["mshr_reg"])
    if _on(s["s1_valid"]) and _known((*s["mshr_reg"], s["align_shift_right"])):
        if mshr_reg_bits[0]:
            state["mshr_alignment_cases_seen"].add("req0_line0")
        if mshr_reg_bits[1] and _on(s["cross0"]):
            state["mshr_alignment_cases_seen"].add("req0_line1")
        if mshr_reg_bits[2] and _on(s["req1_valid"]):
            direction = "right" if _on(s["align_shift_right"]) else "left_or_zero"
            state["mshr_alignment_cases_seen"].add(f"req1_line0_{direction}")
        if mshr_reg_bits[3] and _on(s["req1_valid"]) and _on(s["cross1"]):
            state["mshr_alignment_cases_seen"].add("req1_line1")
    required_mshr_cases = {
        "req0_line0",
        "req0_line1",
        "req1_line0_left_or_zero",
        "req1_line0_right",
        "req1_line1",
    }
    evidence["mshr_alignment_cases_seen"] = tuple(
        sorted(state["mshr_alignment_cases_seen"])
    )
    _mark(
        recorder,
        "icache_mainpipe_maybe_rvc_align",
        "mshr_request_line_alignment",
        cycle,
        state["mshr_alignment_cases_seen"] >= required_mshr_cases,
        evidence,
    )

    valid_lines = (
        True,
        _on(s["cross0"]),
        _on(s["req1_valid"]),
        _on(s["req1_valid"]) and _on(s["cross1"]),
    )
    # ``sram_valid`` is only the one-cycle SRAM response pulse.  MainPipe can
    # then hold that line through a long miss on its companion line, so at the
    # later MSHR-response cycle the retained SRAM source is represented by the
    # held hit plus the original non-zero WayLookup mask.  Requiring the SRAM
    # pulse and MSHR response in the same cycle made the intended mixed-source
    # transaction structurally impossible to sample.
    mixed_source_known = _known((*s["mshr_reg"], *s["hits"], *s["waymask"]))
    mshr_source_lines = tuple(
        valid and bool(mshr_reg_bits[index]) for index, valid in enumerate(valid_lines)
    )
    sram_source_lines = tuple(
        valid
        and not bool(mshr_reg_bits[index])
        and _on(s["hits"][index])
        and int(s["waymask"][index]) != 0
        for index, valid in enumerate(valid_lines)
    ) if mixed_source_known else (False, False, False, False)
    mixed_merge_known = _known(
        (*sram_aligned_maps, *mshr_aligned_maps, *aligned_masks,
         s["two_fetch_valid"], s["toifu_maybe_rvc_map"])
    )
    mixed_expected_map = None
    mixed_map_matches = False
    if mixed_merge_known:
        mixed_expected_map = 0
        for index, valid in enumerate(valid_lines):
            if not valid:
                continue
            req = index // 2
            selected = (
                mshr_aligned_maps[req]
                if mshr_reg_bits[index]
                else sram_aligned_maps[index]
            )
            mixed_expected_map |= int(selected) & int(aligned_masks[index])
        mixed_expected_map &= _MAYBE_RVC_MASK
        mixed_map_matches = int(s["toifu_maybe_rvc_map"]) == mixed_expected_map
    evidence["mshr_source_lines"] = mshr_source_lines
    evidence["sram_source_lines"] = sram_source_lines
    evidence["mixed_source_expected_map"] = mixed_expected_map
    evidence["mixed_source_map_matches"] = mixed_map_matches
    _mark(
        recorder,
        "icache_mainpipe_maybe_rvc_align",
        "mixed_source_merge",
        cycle,
        _on(s["s1_valid"])
        and mixed_source_known
        and any(mshr_source_lines)
        and any(sram_source_lines)
        and mixed_merge_known
        and mixed_map_matches
        and evidence.get("range_output_matches") is True,
        evidence,
    )

    hit_stall = (
        pure_cache_hit
        and _on(s["toifu_valid"])
        and _off(s["toifu_ready"])
    )
    hit_stall_start = hit_stall and not state["hit_stall_active"]
    if hit_stall and state["refill_completion_pending"] is None:
        state["hit_stall_active"] = True
    elif not hit_stall:
        state["hit_stall_active"] = False

    _mark(
        recorder,
        "icache_mainpipe_s1_backpressure",
        "hit_response_stall",
        cycle,
        hit_stall_start,
        evidence,
    )

    if last_pending_line is not None:
        state["refill_completion_pending"] = {
            "line": last_pending_line,
            "cycle": cycle,
        }
    refill_pending = state["refill_completion_pending"]
    refill_completion_stall = (
        refill_pending is not None
        and cycle == refill_pending["cycle"] + 1
        and _on(s["s1_valid"])
        and _off(s["s1_flush"])
        and _on(s["fetch_finish"])
        and _on(s["toifu_valid"])
        and _off(s["toifu_ready"])
        and mshr_reg[refill_pending["line"]] == 1
    )
    evidence["refill_completion_stall"] = refill_completion_stall
    _mark(
        recorder,
        "icache_mainpipe_s1_backpressure",
        "refill_completion_stall",
        cycle,
        refill_completion_stall,
        evidence,
    )
    if refill_completion_stall or (
        refill_pending is not None
        and (_on(s["s1_flush"]) or not _on(s["s1_valid"]))
    ):
        state["refill_completion_pending"] = None
    _mark(
        recorder,
        "icache_mainpipe_s1_backpressure",
        "pending_miss_blocks_upstream",
        cycle,
        pending_miss,
        evidence,
    )

    _mark(
        recorder,
        "icache_mainpipe_s1_flush",
        "global_flush_clears_s1_hit",
        cycle,
        global_s1_flush and all_valid_lines_cache_hit,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_flush",
        "global_flush_clears_s1_pending_miss",
        cycle,
        global_s1_flush and pending_miss,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_flush",
        "bpu_match_clears_s1",
        cycle,
        _on(s["s1_valid"])
        and _off(s["io_flush"])
        and bpu_s1_flush
        and s1_bpu_match is True,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_flush",
        "bpu_miss_keeps_s1",
        cycle,
        _on(s["s1_valid"])
        and _off(s["io_flush"])
        and _on(s["bpu_valid"])
        and _off(s["s1_flush"])
        and s1_bpu_miss is True,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_flush",
        "late_refill_ignored_after_flush",
        cycle,
        global_s1_flush and pending_miss and not refill_match,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_flush",
        "flush_wins_matching_refill",
        cycle,
        global_s1_flush and _on(s["s1_valid"]) and refill_match,
        evidence,
    )
    registered_refill = state["registered_refill_pending"]
    _mark(
        recorder,
        "icache_mainpipe_s1_flush",
        "flush_cancels_registered_refill",
        cycle,
        registered_refill is not None
        and cycle == registered_refill["cycle"] + 1
        and global_s1_flush
        and _on(s["s1_valid"])
        and mshr_reg[registered_refill["line"]] == 1,
        evidence,
    )
    if last_pending_line is not None and not global_s1_flush:
        state["registered_refill_pending"] = {
            "cycle": cycle,
            "line": last_pending_line,
        }
    elif registered_refill is not None and cycle >= registered_refill["cycle"] + 1:
        state["registered_refill_pending"] = None

    clean_refill = (
        refill_match
        and _off(s["miss_resp_corrupt"])
        and _off(s["miss_resp_denied"])
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_refill",
        "clean_refill_match",
        cycle,
        clean_refill,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_refill",
        "nonmatching_refill_ignored",
        cycle,
        _on(s["s1_valid"])
        and _on(s["miss_resp_valid"])
        and (vset_mismatch or ptag_mismatch),
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_refill",
        "corrupt_refill_saved",
        cycle,
        refill_match
        and _on(s["miss_resp_corrupt"])
        and _known((s["miss_resp_denied"],)),
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_refill",
        "cross_line_split_refill",
        cycle,
        _on(s["s1_valid"])
        and _on(s["cross0"])
        and should[0:2] == (1, 1),
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_refill",
        "refill_request_line_selective",
        cycle,
        _on(s["s1_valid"])
        and _on(s["req1_valid"])
        and _known((s["vset"][0], s["vset"][2]))
        and int(s["vset"][0]) != int(s["vset"][2]),
        evidence,
    )

    four_line_ready = (
        _on(s["s1_valid"])
        and _off(s["s1_flush"])
        and _on(s["req1_valid"])
        and _on(s["cross0"])
        and _on(s["cross1"])
        and should == (1, 1, 1, 1)
        and _on(s["miss_req_ready"])
    )
    state["four_line_ready_cycles"] = (
        min(int(state["four_line_ready_cycles"]) + 1, 4)
        if four_line_ready
        else 0
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_miss",
        "four_line_fixed_priority",
        cycle,
        state["four_line_ready_cycles"] >= 4,
        {
            **evidence,
            "four_line_ready_cycles": state["four_line_ready_cycles"],
        },
    )
    miss_backpressure = (
        _on(s["s1_valid"])
        and _off(s["s1_flush"])
        and any(should)
        and _off(s["miss_req_ready"])
    )
    state["miss_backpressure_cycles"] = (
        min(int(state["miss_backpressure_cycles"]) + 1, 2)
        if miss_backpressure
        else 0
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_miss",
        "missunit_backpressure_stable",
        cycle,
        state["miss_backpressure_cycles"] >= 2,
        {
            **evidence,
            "miss_backpressure_cycles": state["miss_backpressure_cycles"],
        },
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_miss",
        "has_send_no_duplicate",
        cycle,
        _on(s["s1_valid"]) and any(has_send) and _off(s["miss_resp_valid"]),
        evidence,
    )
    invalid_line_configured = _known(s["waymask"]) and any(
        not valid and int(s["waymask"][index] or 0) == 0
        for index, valid in enumerate(line_valid)
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_miss",
        "invalid_line_no_miss",
        cycle,
        _on(s["s1_valid"]) and invalid_line_configured,
        evidence,
    )

    _mark(
        recorder,
        "icache_mainpipe_s1_protection",
        "itlb_over_pmp_priority",
        cycle,
        _on(s["itlb_exception"])
        and _on(s["pmp_instr"]),
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_protection",
        "pmp_exception_suppresses_miss",
        cycle,
        _on(s["s1_valid"])
        and _off(s["s1_flush"])
        and _off(s["itlb_exception"])
        and _on(s["pmp_instr"])
        and no_backend_exception
        and valid_line_miss,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_protection",
        "pmp_mmio_suppresses_refill",
        cycle,
        _on(s["s1_valid"])
        and _off(s["s1_flush"])
        and _off(s["exception"])
        and no_backend_exception
        and _on(s["pmp_mmio"])
        and s["pbmt"] == 0
        and valid_line_miss,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_protection",
        "pbmt_uncache_suppresses_refill",
        cycle,
        _on(s["s1_valid"])
        and _off(s["s1_flush"])
        and _off(s["exception"])
        and no_backend_exception
        and _off(s["pmp_mmio"])
        and s["pbmt"] in (1, 2)
        and valid_line_miss,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s1_protection",
        "tl_error_to_exception",
        cycle,
        refill_match
        and _known((s["miss_resp_corrupt"], s["miss_resp_denied"]))
        and (_on(s["miss_resp_corrupt"]) or _on(s["miss_resp_denied"])),
        evidence,
    )
    prior_s1_fire = bool(prev) and _on(prev["s1_fire"])
    s2_active = (
        prior_s1_fire
        and _off(s["io_flush"])
        and (s2_valid_observed is None or _on(s2_valid_observed))
    )
    s2_context = s2_active
    valid_lines = _s2_valid_lines(prev, s)
    prior_req1_valid = prev["req1_valid"] if prev else None
    s2_context_evidence = {
        "prior_s1_fire": prior_s1_fire,
        "s2_valid_lines": tuple(valid_lines),
        "s2_prior_req1_valid": prior_req1_valid,
        "s2_cross_lines": tuple(s["s2_cross"]),
        "s2_offsets": tuple(s["s2_offset"]),
        "s2_block_end_offsets": tuple(s["s2_end_offset"]),
        "s2_context_source": (
            "observed_s2_valid"
            if s2_valid_observed is not None
            else "reconstructed_from_prior_s1_fire"
        ),
        "s2_valid_observed": s2_valid_observed,
        "s2_ecc_mode": "static_enabled_in_frontend_rtl",
        "s2_global_flush": s["io_flush"],
    }
    meta_single_way: list[int] = []
    meta_multiway: list[int] = []
    meta_zero_way: list[int] = []
    meta_invalid_line: list[int] = []
    ptag = s["s2_ptag"][0]
    for index, (hitnum, maybe_rvc_map, code) in enumerate(
        zip(s["s2_meta_hitnum"], s["s2_meta_maps"], s["s2_meta_codes"])
    ):
        if hitnum is None:
            continue
        count = int(hitnum)
        mismatch = _meta_ecc_mismatch(ptag, maybe_rvc_map, code)
        if valid_lines[index]:
            if count == 1 and mismatch:
                meta_single_way.append(index)
            elif count > 1:
                meta_multiway.append(index)
            elif count == 0 and mismatch:
                meta_zero_way.append(index)
        elif count > 1 or (count == 1 and mismatch):
            meta_invalid_line.append(index)

    for bin_name, matches in (
        ("meta_code_mismatch_single_way", meta_single_way),
        ("meta_multiway_hit", meta_multiway),
        ("meta_code_mismatch_zero_way_ignored", meta_zero_way),
        ("meta_invalid_line_masked", meta_invalid_line),
    ):
        _mark(
            recorder,
            "icache_mainpipe_s2_ecc",
            bin_name,
            cycle,
            s2_context and bool(matches),
            {
                **evidence,
                **s2_context_evidence,
                "s2_matching_lines": tuple(matches),
                "s2_invalid_line_reasons": tuple(
                    (
                        index,
                        "req_invalid"
                        if index >= 2 and not _on(prior_req1_valid)
                        else "non_cross_line",
                    )
                    for index in matches
                    if not valid_lines[index]
                ),
            },
        )

    selected_valid: list[tuple[int, int, int]] = []
    unselected: list[tuple[int, int, int]] = []
    mshr_bypass: list[tuple[int, int, int]] = []
    port_miss: list[tuple[int, int, int]] = []
    prior_bank_mshr = prev["bank_mshr_reg"] if prev else (None,) * (2 * _DATA_BANKS)
    for req in range(2):
        cross = _on(s["s2_cross"][req])
        for line in range(2):
            line_index = req * 2 + line
            if not valid_lines[line_index]:
                continue
            port_hit = s["s2_sram_hits"][line_index]
            for bank in range(_DATA_BANKS):
                bank_index = req * _DATA_BANKS + bank
                if not _ecc_mismatch(
                    s["s2_sram_data"][bank_index], s["s2_sram_code"][bank_index]
                ):
                    continue
                selected = _s2_bank_selected(
                    s["s2_offset"][req], s["s2_end_offset"][req], line, bank, cross
                )
                if selected is None:
                    continue
                bank_valid = s["s2_bank_sram"][bank_index]
                item = (req, line, bank)
                if selected and _on(bank_valid) and _on(port_hit):
                    selected_valid.append(item)
                if not selected and _on(bank_valid) and _on(port_hit):
                    unselected.append(item)
                if selected and _off(bank_valid) and _on(prior_bank_mshr[bank_index]):
                    mshr_bypass.append(item)
                if selected and _on(bank_valid) and _off(port_hit):
                    port_miss.append(item)

    for bin_name, matches in (
        ("data_ecc_selected_valid_sram_bank", selected_valid),
        ("data_ecc_unselected_bank_ignored", unselected),
        ("data_ecc_mshr_bypass_skips_sram_bank", mshr_bypass),
        ("data_ecc_port_miss_ignored", port_miss),
    ):
        _mark(
            recorder,
            "icache_mainpipe_s2_ecc",
            bin_name,
            cycle,
            s2_context and bool(matches),
            {
                **evidence,
                **s2_context_evidence,
                "s2_matching_req_line_banks": tuple(matches),
                "s2_prior_bank_mshr_valid": tuple(prior_bank_mshr),
            },
        )

    _mark(
        recorder,
        "icache_mainpipe_s2_ecc",
        "global_flush_clears_s2",
        cycle,
        s2_valid_shadow_before
        and _on(s["io_flush"])
        and _off(s["bpu_valid"])
        and not s2_valid_shadow_after,
        evidence,
    )
    _mark(
        recorder,
        "icache_mainpipe_s2_ecc",
        "bpu_s3_flush_keeps_s2",
        cycle,
        s2_valid_shadow_before
        and _off(s["io_flush"])
        and _on(s["bpu_valid"])
        and s2_valid_shadow_after,
        evidence,
    )

    state["s2_valid_shadow"] = s2_valid_shadow_after
    state["prev"] = s

__all__ = (
    "ICACHE_MAINPIPE_COVERPOINTS",
    "ICACHE_MAINPIPE_SAMPLER_BIN_KEYS",
    "evaluate_icache_mainpipe_coverage",
    "reset_icache_mainpipe_coverage_state",
    "sample_icache_mainpipe_coverage",
)
