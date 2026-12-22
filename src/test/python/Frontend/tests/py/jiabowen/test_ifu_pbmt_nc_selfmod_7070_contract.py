"""Offline contracts for TODO-02 (#7070 / #7102).

These tests do not instantiate the DUT.  They pin legal instruction encodings,
the exact 625 RTL position arithmetic, the fixed scenario matrix, the
BlameBpuSource truth table, S3 way/position selection, and an independent ISA
interpreter check of every generated program/trace pair.
"""

from __future__ import annotations

from dataclasses import replace
from types import SimpleNamespace

import pytest

from env.support.rvc_decoder import expand_rvc
from tests.py.jiabowen.test_ifu_pbmt_nc_selfmod_7070_dut import (  # noqa: F401
    _ChainRecorder,
    _direct_final_trace,
    _direct_position_program,
    _direct_training_trace,
    _return_final_trace,
    _return_position_program,
    _return_training_trace,
)
from tests.py.support.pbmt_nc_selfmod_7070 import (
    BLAME_BTB,
    BLAME_RAS,
    BRANCH_DIRECT,
    BRANCH_INDIRECT,
    C_JR_RA,
    C_NOP,
    DIRECT_POSITION_TRUTH,
    MBTB_META_COUNT,
    PAGE_VA,
    QUIET_EXIT_VA,
    RAS_NONE,
    RAS_POP,
    RET_RVI,
    RETURN_CALL_T0_VA,
    RETURN_CALL_T1_VA,
    RETURN_POSITION_TRUTH_7102,
    RETURN_POSITION_TRUTH_PRE_7102,
    RVI_NOP,
    S3_MBTB,
    S3_RAS,
    SCENARIOS,
    BpuPerfMeta,
    BranchAttribute,
    BranchObservation,
    MbtbMetaEntry,
    cfi_position_carry_from_halfword_pc,
    cfi_position_from_halfword_pc,
    encode_c_j,
    encode_jal,
    encode_jal_x0,
    evaluate_blame,
    matched_mbtb_entry,
    mbtb_taken_mask_and_oh,
)


def _perf(
    *,
    s3_source: int,
    pred_position: int,
    pred_taken: int = 1,
    entries: list[MbtbMetaEntry] | None = None,
    s2_override: int = 0,
    s3_override: int = 0,
    sc_used: int = 0,
) -> BpuPerfMeta:
    padded = list(entries or []) + [
        MbtbMetaEntry(0, 0, BranchAttribute(0))
    ] * (MBTB_META_COUNT - len(entries or []))
    return BpuPerfMeta(
        sc_used=sc_used,
        s1_prediction_position=pred_position,
        s1_prediction_taken=pred_taken,
        s2_prediction_position=pred_position,
        s2_prediction_taken=pred_taken,
        s3_prediction_position=pred_position,
        s3_prediction_taken=pred_taken,
        s3_source=s3_source,
        s2_override=s2_override,
        s3_override=s3_override,
        mbtb_entries=tuple(padded[:MBTB_META_COUNT]),
    )


def test_resolve_queue_checks_generation_and_reads_live_metadata():
    chain = _ChainRecorder(SimpleNamespace(dut=SimpleNamespace()), watched_starts=set())
    entries = [MbtbMetaEntry(0, 0, BranchAttribute(0)) for _ in range(MBTB_META_COUNT)]
    entries[4] = MbtbMetaEntry(1, 3, BranchAttribute(BRANCH_INDIRECT, RAS_POP))
    perf = _perf(s3_source=S3_RAS, pred_position=3, entries=entries)
    chain._ftq_predictions[5] = (1, perf)
    with pytest.raises(AssertionError, match="missing_s3_generation"):
        chain._read_perf_queue(0, 5)

    def read(path):
        assert "metaQueueResolve_5_mbtb_entries_" in path
        assert "_4_attribute_" not in path
        if path.endswith("_0_4_position"):
            return 7
        return int(path.endswith("_0_4_rawHit"))

    chain.read = read
    queued = chain._read_perf_queue(1, 5)
    assert queued.mbtb_entries[4] == replace(entries[4], position=7)
    assert queued != perf


def _direct_attr() -> BranchAttribute:
    return BranchAttribute(BRANCH_DIRECT, RAS_NONE)


def _return_attr() -> BranchAttribute:
    return BranchAttribute(BRANCH_INDIRECT, RAS_POP)


def _signed(value: int, bits: int) -> int:
    mask = 1 << (bits - 1)
    return (value & (mask - 1)) - (value & mask)


def _decode_j_imm(instr: int) -> int:
    imm = (
        (((instr >> 31) & 1) << 20)
        | (((instr >> 12) & 0xFF) << 12)
        | (((instr >> 20) & 1) << 11)
        | (((instr >> 21) & 0x3FF) << 1)
    )
    return _signed(imm, 21)


def _decode_jalr_imm(instr: int) -> int:
    return _signed((instr >> 20) & 0xFFF, 12)


class _IsaHarness:
    """Tiny RV64IC interpreter for the instructions used by this matrix."""

    _MASK = (1 << 64) - 1

    def __init__(self, payload: bytes, base_addr: int = PAGE_VA) -> None:
        self.payload = bytearray(payload)
        self.base_addr = int(base_addr)
        self.regs = [0] * 32

    def _read_u16(self, pc: int) -> int:
        offset = int(pc) - self.base_addr
        assert 0 <= offset <= len(self.payload) - 2, (hex(pc), offset)
        return int.from_bytes(self.payload[offset:offset + 2], "little")

    def _read_u32(self, pc: int) -> int:
        offset = int(pc) - self.base_addr
        assert 0 <= offset <= len(self.payload) - 4, (hex(pc), offset)
        return int.from_bytes(self.payload[offset:offset + 4], "little")

    def write_u32(self, virtual_addr: int, value: int) -> None:
        offset = int(virtual_addr) - PAGE_VA
        self.payload[offset:offset + 4] = int(value).to_bytes(4, "little")

    def step(self, pc: int) -> dict:
        if pc & 1:
            raise AssertionError(f"misaligned PC {hex(pc)}")
        half = self._read_u16(pc)
        is_rvc = (half & 0x3) != 0x3
        if is_rvc:
            raw_instr = half
            instr = expand_rvc(half)
            size = 2
        else:
            raw_instr = self._read_u32(pc)
            instr = raw_instr
            size = 4
        opcode = instr & 0x7F
        rd = (instr >> 7) & 0x1F
        rs1 = (instr >> 15) & 0x1F
        taken = False
        target = None
        if opcode == 0x6F:  # JAL (including expanded C.J)
            taken = True
            target = (int(pc) + _decode_j_imm(instr)) & self._MASK
            if rd:
                self.regs[rd] = (int(pc) + 4) & self._MASK
        elif opcode == 0x67:  # JALR (including expanded C.JR)
            taken = True
            target = (self.regs[rs1] + _decode_jalr_imm(instr)) & ~1 & self._MASK
            if rd:
                self.regs[rd] = (int(pc) + 4) & self._MASK
        elif opcode == 0x13:  # ADDI / NOP (including C.NOP expansion)
            imm = _signed((instr >> 20) & 0xFFF, 12)
            self.regs[rd] = 0 if rd == 0 else (self.regs[rs1] + imm) & self._MASK
        else:
            raise AssertionError(f"unsupported opcode {opcode:#x} at {hex(pc)}")
        self.regs[0] = 0
        next_pc = int(target) if target is not None else (int(pc) + size) & self._MASK
        return {
            "pc": int(pc),
            "raw_instr": int(raw_instr),
            "expanded_instr": int(instr),
            "size": int(size),
            "is_rvc": bool(is_rvc),
            "opcode": int(opcode),
            "taken": bool(taken),
            "target": target,
            "next_pc": int(next_pc),
        }


def _assert_trace_matches_payload(
    payload: bytes,
    trace,
    *,
    start_pc: int,
) -> _IsaHarness:
    harness = _IsaHarness(payload)
    pc = int(start_pc)
    for index, entry in enumerate(trace.entries):
        assert int(entry.pc) == pc, {
            "entry": index,
            "expected_pc": hex(pc),
            "trace_pc": hex(int(entry.pc)),
        }
        step = harness.step(pc)
        assert int(entry.instr) == int(step["raw_instr"]), {
            "entry": index,
            "pc": hex(pc),
            "expected_instr": hex(step["raw_instr"]),
            "trace_instr": hex(int(entry.instr)),
        }
        assert int(entry.size) == int(step["size"]), (index, entry, step)
        if step["opcode"] in {0x6F, 0x67}:
            assert bool(entry.taken) is True, (index, entry, step)
            assert int(entry.target_pc) == int(step["target"]), {
                "entry": index,
                "pc": hex(pc),
                "expected_target": hex(int(step["target"])),
                "trace_target": hex(int(entry.target_pc)),
            }
        else:
            assert bool(entry.taken) is False, (index, entry, step)
            assert entry.target_pc is None, (index, entry, step)
        pc = int(step["next_pc"])
    return harness


def test_legal_instruction_encodings_and_attributes():
    assert C_NOP & 0x3 == 0x1
    assert C_JR_RA & 0x3 == 0x2
    assert (C_JR_RA >> 12) & 0xF == 0x8
    assert ((C_JR_RA >> 7) & 0x1F) == 1 and ((C_JR_RA >> 2) & 0x1F) == 0
    assert expand_rvc(C_JR_RA) == RET_RVI
    assert RET_RVI & 0x7F == 0x67
    assert (RET_RVI >> 7) & 0x1F == 0
    assert (RET_RVI >> 15) & 0x1F == 1
    assert expand_rvc(C_NOP) == RVI_NOP
    assert encode_c_j(8) & 0x3 == 0x1
    assert encode_jal(1, 8) & 0x7F == 0x6F
    assert ((encode_jal(1, 8) >> 7) & 0x1F) == 1
    assert encode_jal_x0(8) & 0x7F == 0x6F
    assert _return_attr().is_indirect and _return_attr().is_return
    assert _direct_attr().is_direct and not _direct_attr().is_return


def test_cfi_position_arithmetic_matches_rtl_half_align_helper():
    base_hw = PAGE_VA >> 1
    assert base_hw & 0xF == 0
    assert cfi_position_from_halfword_pc(base_hw, 0) == 0
    assert cfi_position_from_halfword_pc(base_hw, 1) == 1
    assert cfi_position_from_halfword_pc(base_hw + 1, 0) == 1
    assert cfi_position_from_halfword_pc(base_hw + 2, 0) == 2
    assert cfi_position_from_halfword_pc(base_hw + 4, 0) == 4
    # Wrap and carry out of the 5-bit position.
    assert cfi_position_from_halfword_pc(base_hw + 15, 16) == 31
    assert cfi_position_from_halfword_pc(base_hw + 15, 17) == 0
    assert cfi_position_carry_from_halfword_pc(base_hw + 15, 16) is False
    assert cfi_position_carry_from_halfword_pc(base_hw + 15, 17) is True
    # Second 32B half of a 64B block: getAlignedInstOffset uses halfword
    # bits[3:0] only.  byte PC 0x80401030 -> halfword 0x40200818 -> offset 8;
    # + ftqOffset 1 -> position 9, never 25.
    second_half_hw = (PAGE_VA + 0x1030) >> 1
    assert second_half_hw & 0xF == 8
    assert cfi_position_from_halfword_pc(second_half_hw, 1) == 9
    assert cfi_position_carry_from_halfword_pc(second_half_hw, 1) is False


def test_scenario_matrix_contains_all_required_axes_and_exact_geometry():
    required = {
        "nc_selfmod_cj_to_jal_direct_gt",
        "cacheable_selfmod_cj_to_jal_control",
        "nc_retained_cj_control",
        "return_actual_lt_prediction_7102",
        "return_actual_eq_prediction_ras1",
        "return_actual_eq_prediction_ras0",
        "return_actual_gt_prediction",
    }
    assert required <= set(SCENARIOS)
    direct = SCENARIOS["nc_selfmod_cj_to_jal_direct_gt"]
    assert (direct.expected_actual_position, direct.expected_prediction_position) == (1, 0)
    assert direct.required_raw_hit_positions == (0, 1, 4)
    assert direct.expected_pos_error and not direct.expected_legacy_pos_error
    assert direct.expected_target == PAGE_VA + 8
    assert direct.ifu_path == "nc_uncache"
    assert direct.requires_fence_i

    cache = SCENARIOS["cacheable_selfmod_cj_to_jal_control"]
    assert (cache.expected_actual_position, cache.expected_prediction_position) == (0, 4)
    assert cache.required_raw_hit_positions == (0, 4)
    assert not cache.expected_pos_error
    assert cache.expected_s3_start_pc == PAGE_VA + 2
    assert cache.ifu_path == "cacheable_invalid_taken_then_stitched"
    assert cache.requires_fence_i

    retained = SCENARIOS["nc_retained_cj_control"]
    assert retained.required_raw_hit_positions == (0, 4)
    assert retained.expected_actual_position == retained.expected_prediction_position == 0
    assert not retained.expected_pos_error
    assert retained.requires_fence_i
    assert retained.expected_delivery_is_rvc is True

    lt = SCENARIOS["return_actual_lt_prediction_7102"]
    assert (lt.expected_actual_position, lt.expected_prediction_position) == (0, 2)
    assert lt.required_raw_hit_positions == (0, 2)
    assert lt.expected_s3_sources == (S3_RAS,)
    assert lt.expected_pos_error is False and lt.expected_legacy_pos_error is True
    assert lt.ifu_path == "cacheable_invalid_taken_then_stitched"

    eq1 = SCENARIOS["return_actual_eq_prediction_ras1"]
    eq0 = SCENARIOS["return_actual_eq_prediction_ras0"]
    assert (eq1.expected_actual_position, eq1.expected_prediction_position) == (1, 1)
    assert (eq0.expected_actual_position, eq0.expected_prediction_position) == (1, 1)
    assert eq1.expected_s3_sources == (S3_RAS,)
    assert eq0.expected_s3_sources == (S3_MBTB,)
    assert eq1.expected_ras_enable == 1 and eq0.expected_ras_enable == 0
    assert not eq1.expected_pos_error and not eq0.expected_pos_error
    assert not eq1.expected_ret_error and not eq0.expected_ret_error

    gt = SCENARIOS["return_actual_gt_prediction"]
    assert (gt.expected_actual_position, gt.expected_prediction_position) == (1, 0)
    assert gt.required_raw_hit_positions == (0, 1)
    assert gt.expected_s3_sources == (S3_RAS,)
    assert gt.expected_pos_error is True and gt.expected_ret_error is False
    assert gt.expected_legacy_pos_error is False


def test_return_less_than_prediction_is_7102_specific_and_direct_is_unchanged():
    entries = [
        MbtbMetaEntry(1, 0, _return_attr()),
        MbtbMetaEntry(1, 2, _return_attr()),
    ]
    return_lt = evaluate_blame(
        _perf(s3_source=S3_RAS, pred_position=2, entries=entries),
        BranchObservation(0, _return_attr(), taken=1),
        ras_enable=1,
    )
    assert return_lt.match_mask[0] == 1
    assert return_lt.is_match_in_mbtb
    assert return_lt.match_branch_index == 0
    assert return_lt.pos_error is False
    assert return_lt.ret_error is False
    assert return_lt.legacy_pos_error is True
    assert RETURN_POSITION_TRUTH_7102 == {"less": False, "equal": False, "greater": True}
    assert RETURN_POSITION_TRUTH_PRE_7102 == {"less": True, "equal": False, "greater": True}

    direct_entries = [
        MbtbMetaEntry(1, 0, _direct_attr()),
        MbtbMetaEntry(1, 1, _direct_attr()),
    ]
    for relation, position, pred_position, expected in (
        ("less", 0, 1, False),
        ("equal", 1, 1, False),
        ("greater", 1, 0, True),
    ):
        decision = evaluate_blame(
            _perf(
                s3_source=S3_MBTB,
                pred_position=pred_position,
                entries=direct_entries,
            ),
            BranchObservation(position, _direct_attr(), taken=1),
            ras_enable=0,
        )
        assert decision.pos_error is expected, (relation, decision)
        assert decision.legacy_pos_error is False, (relation, decision)
        assert DIRECT_POSITION_TRUTH[relation] is expected


def test_return_equal_and_greater_sources_and_ras_gate():
    entries = [
        MbtbMetaEntry(1, 0, _return_attr()),
        MbtbMetaEntry(1, 1, _return_attr()),
    ]
    eq_ras = evaluate_blame(
        _perf(s3_source=S3_RAS, pred_position=1, entries=entries),
        BranchObservation(1, _return_attr(), taken=1),
        ras_enable=1,
    )
    assert eq_ras.pos_error is False
    assert eq_ras.ret_error is False
    assert eq_ras.blame == BLAME_RAS
    assert eq_ras.match_branch_index == 1

    eq_mbtb_ras_on = evaluate_blame(
        _perf(s3_source=S3_MBTB, pred_position=1, entries=entries),
        BranchObservation(1, _return_attr(), taken=1),
        ras_enable=1,
    )
    assert eq_mbtb_ras_on.pos_error is False
    assert eq_mbtb_ras_on.ret_error is True
    assert eq_mbtb_ras_on.blame == BLAME_BTB

    eq_mbtb_ras_off = evaluate_blame(
        _perf(s3_source=S3_MBTB, pred_position=1, entries=entries),
        BranchObservation(1, _return_attr(), taken=1),
        ras_enable=0,
    )
    assert eq_mbtb_ras_off.pos_error is False
    assert eq_mbtb_ras_off.ret_error is False

    gt_entries = [
        MbtbMetaEntry(1, 0, _return_attr()),
        MbtbMetaEntry(1, 1, _return_attr()),
    ]
    for source, ras_enable in ((S3_RAS, 1), (S3_MBTB, 0)):
        gt = evaluate_blame(
            _perf(s3_source=source, pred_position=0, entries=gt_entries),
            BranchObservation(1, _return_attr(), taken=1),
            ras_enable=ras_enable,
        )
        assert gt.is_match_in_mbtb
        assert gt.match_branch_index == 1
        assert gt.pos_error is True
        assert gt.ret_error is False
        assert gt.legacy_pos_error is False


def test_mbtb_match_selects_actual_way_not_fixed_low_index():
    entries = [MbtbMetaEntry(0, 0, BranchAttribute(0)) for _ in range(MBTB_META_COUNT)]
    entries[8] = MbtbMetaEntry(1, 9, BranchAttribute(BRANCH_INDIRECT, RAS_NONE))
    perf = _perf(
        s3_source=S3_MBTB,
        pred_position=9,
        entries=entries,
    )
    decision = evaluate_blame(
        perf,
        BranchObservation(9, BranchAttribute(BRANCH_INDIRECT, RAS_NONE), taken=1),
        ras_enable=0,
    )
    assert decision.match_mask[8] == 1
    assert decision.match_branch_index == 8
    matched = matched_mbtb_entry(decision, perf)
    assert matched is not None
    assert matched.raw_hit == 1
    assert matched.position == 9


def test_s3_taken_mask_and_first_oh_follow_positions_not_way_order():
    entries = [MbtbMetaEntry(0, 0, BranchAttribute(0)) for _ in range(MBTB_META_COUNT)]
    entries[0] = MbtbMetaEntry(1, 1, _direct_attr())
    entries[2] = MbtbMetaEntry(1, 4, _direct_attr())
    entries[3] = MbtbMetaEntry(1, 0, _direct_attr())
    perf = _perf(s3_source=S3_MBTB, pred_position=0, entries=entries)
    mask, oh, selected = mbtb_taken_mask_and_oh(perf, start_offset=0)
    assert mask == ((1 << 0) | (1 << 2) | (1 << 3))
    assert oh == (1 << 3)  # position 0 wins although it lives in a higher way index
    assert selected == 0
    mask_filtered, oh_filtered, selected_filtered = mbtb_taken_mask_and_oh(
        perf, start_offset=1
    )
    assert mask_filtered == ((1 << 0) | (1 << 2))
    assert oh_filtered == (1 << 0)  # position 1 wins after pos0 is filtered
    assert selected_filtered == 1


def test_rejection_conditions_fail_closed():
    # No MBTB rawHit at actual position -> no posError even when actual > pred.
    entries = [MbtbMetaEntry(1, 0, _direct_attr())]
    decision = evaluate_blame(
        _perf(s3_source=S3_MBTB, pred_position=0, entries=entries),
        BranchObservation(1, _direct_attr(), taken=1),
        ras_enable=0,
    )
    assert decision.is_match_in_mbtb is False
    assert decision.match_mask == (0,) * MBTB_META_COUNT
    assert decision.pos_error is False

    # Position matches but attribute does not -> still no MBTB match.
    wrong_attr_entries = [MbtbMetaEntry(1, 1, _direct_attr())]
    wrong_attr = evaluate_blame(
        _perf(s3_source=S3_MBTB, pred_position=0, entries=wrong_attr_entries),
        BranchObservation(1, _return_attr(), taken=1),
        ras_enable=1,
    )
    assert wrong_attr.is_match_in_mbtb is False
    assert wrong_attr.pos_error is False and wrong_attr.ret_error is False

    # Fallthrough source is not the RAS/ITTAGE/MBTB branch path.
    fallthrough = evaluate_blame(
        _perf(
            s3_source=5,
            pred_position=0,
            entries=[MbtbMetaEntry(1, 1, _direct_attr())],
        ),
        BranchObservation(1, _direct_attr(), taken=1),
        ras_enable=0,
    )
    assert fallthrough.pos_error is False

    # en=0 keeps raw candidate visible but suppresses the assertion gate.
    hit_at_actual = [MbtbMetaEntry(1, 1, _direct_attr())]
    gated = evaluate_blame(
        _perf(s3_source=S3_MBTB, pred_position=0, entries=hit_at_actual),
        BranchObservation(1, _direct_attr(), taken=1),
        ras_enable=0,
        en=0,
    )
    assert gated.pos_error is True
    assert gated.asserted_pos_error is False


def test_direct_program_and_traces_match_independent_isa():
    payload = _direct_position_program()
    training = _direct_training_trace(laps=4)
    _assert_trace_matches_payload(payload, training, start_pc=PAGE_VA)

    final_harness = _IsaHarness(payload)
    final_harness.write_u32(PAGE_VA, encode_jal_x0(8))
    final_trace = _direct_final_trace(laps=4)
    _assert_trace_matches_payload(
        bytes(final_harness.payload), final_trace, start_pc=PAGE_VA
    )

    bad_trace = _direct_final_trace(laps=1)
    bad_trace.entries[0] = replace(bad_trace.entries[0], target_pc=PAGE_VA + 16)
    with pytest.raises(AssertionError):
        _assert_trace_matches_payload(
            bytes(final_harness.payload), bad_trace, start_pc=PAGE_VA
        )


def test_return_training_trace_is_legal_call_return_loop():
    for second_offset in (2, 4):
        payload = _return_position_program(second_offset)
        trace = _return_training_trace(second_offset, laps=3)
        harness = _assert_trace_matches_payload(
            payload, trace, start_pc=RETURN_CALL_T1_VA
        )
        assert harness.regs[1] == QUIET_EXIT_VA
        assert len(trace.entries) == 5 * 3

    # Dropping the first T1 call would leave x1 uninitialized and cannot reach
    # the trace's first return target.
    payload = _return_position_program(2)
    trace = _return_training_trace(2, laps=1)
    harness = _IsaHarness(payload)
    with pytest.raises(AssertionError):
        _assert_trace_matches_payload(
            payload, trace, start_pc=RETURN_CALL_T1_VA + 4
        )
    assert harness.regs[1] == 0


def test_return_final_traces_match_architecture_and_reject_wrong_targets():
    for relation in ("lt", "gt", "eq"):
        if relation == "lt":
            second_offset = 4
            replacements = [(PAGE_VA, RET_RVI), (QUIET_EXIT_VA, RVI_NOP)]
        elif relation == "gt":
            second_offset = 2
            replacements = [(PAGE_VA, RET_RVI), (QUIET_EXIT_VA, RVI_NOP)]
        else:
            second_offset = 2
            replacements = [
                (
                    RETURN_CALL_T0_VA,
                    encode_jal(1, (PAGE_VA + 2) - RETURN_CALL_T0_VA),
                ),
                (QUIET_EXIT_VA, RVI_NOP),
            ]
        harness = _IsaHarness(_return_position_program(second_offset))
        for va, value in replacements:
            harness.write_u32(va, int(value))
        trace = _return_final_trace(relation)
        _assert_trace_matches_payload(
            bytes(harness.payload), trace, start_pc=RETURN_CALL_T0_VA
        )
        assert trace.entries[1].target_pc == QUIET_EXIT_VA
        if relation == "eq":
            assert trace.entries[1].pc == PAGE_VA + 2
        else:
            assert trace.entries[1].pc == PAGE_VA

        damaged = replace(trace.entries[1], target_pc=PAGE_VA + 0x40)
        trace.entries[1] = damaged
        with pytest.raises(AssertionError):
            _assert_trace_matches_payload(
                bytes(harness.payload), trace, start_pc=RETURN_CALL_T0_VA
            )
