"""Pure model and scenario matrix for TODO-02 (#7070 / #7102).

The module is deliberately free of DUT side effects.  It provides the legal
instruction encodings, the exact 32B-aligned position arithmetic used by
``HalfAlignHelper.getAlignedPosition``, and a direct transcription of
``BlameBpuSource`` from the 625 design baseline.  The directed DUT tests and
the independent FST postgate import this one model so that the stimulus
contract and the offline checker cannot drift apart.
"""

from __future__ import annotations

from dataclasses import dataclass

from tests.py.support.instructions import (
    encode_c_j as _encode_c_j,
    encode_jal_x0 as _encode_jal_x0,
)


FETCH_BLOCK_SIZE = 64
ALIGNED_BLOCK_SIZE = 32
FETCH_BLOCK_INST_NUM = 32
CFI_POSITION_MASK = FETCH_BLOCK_INST_NUM - 1
MBTB_ALIGN_BANKS = 2
MBTB_WAYS = 4
VBTB_WAYS_PER_ALIGN_BANK = 1
MBTB_META_COUNT = MBTB_ALIGN_BANKS * (MBTB_WAYS + VBTB_WAYS_PER_ALIGN_BANK)

# BranchAttribute encodings in xiangshan.frontend.bpu.BranchAttribute.
BRANCH_NONE = 0
BRANCH_CONDITIONAL = 1
BRANCH_DIRECT = 2
BRANCH_INDIRECT = 3

RAS_NONE = 0
RAS_POP = 1
RAS_PUSH = 2
RAS_POP_PUSH = 3

# BpuPredictionSource.Stage3 encodings.
S3_RAS = 0
S3_ITTAGE = 1
S3_SC = 2
S3_TAGE = 3
S3_MBTB = 4
S3_FALLTHROUGH = 5

# BlameBpuSource.BlameType encodings.
BLAME_BTB = 0
BLAME_TAGE = 1
BLAME_RAS = 2
BLAME_ITTAGE = 3
BLAME_SC = 4

# Legal RISC-V instruction encodings used by the matrix.
C_NOP = 0x0001
RVI_NOP = 0x00000013
# c.jr x1: compressed indirect jump with rs1=x1, rd=x0 -> return (rasAction=Pop).
C_JR_RA = 0x8082
# jalr x0, x1, 0: 4B non-link indirect jump through ra -> return (Pop).
RET_RVI = 0x00008067

# Dedicated SV39 virtual and physical pages.  All intra-page offsets below are
# measured from this 32B-aligned base.
PAGE_VA = 0x80000000
PAGE_PA = 0x80001000
PAGE_SIZE = 0x1000
QUIET_EXIT_VA = PAGE_VA + 0x100
QUIET_EXIT_PA = PAGE_PA + 0x100

# The scratch post target is intentionally in a different MBTB set so that
# loop routing cannot evict the return entries under test.
SCRATCH_VA = PAGE_VA + 0x200
SCRATCH_PA = PAGE_PA + 0x200

# Return training uses a legal call/return loop whose x1 values are produced by
# real ``jal x1`` instructions.  T0/T1 sit immediately below the quiet exit; the
# final transition overwrites QUIET and (for equality) T0 with ``jal x1``/NOPs.
RETURN_CALL_T0_VA = QUIET_EXIT_VA - 4
RETURN_CALL_T1_VA = QUIET_EXIT_VA - 8
RETURN_CALL_T0_PA = QUIET_EXIT_PA - 4
RETURN_CALL_T1_PA = QUIET_EXIT_PA - 8
RETURN_TRAINING_LAPS = 64


def encode_c_j(offset: int) -> int:  # local wrapper keeps the public matrix readable
    return _encode_c_j(offset)


def encode_jal_x0(offset: int) -> int:
    return _encode_jal_x0(offset)


def encode_jal(rd: int, offset: int) -> int:
    """RV64I JAL encoding for the call trampolines used by the return loop."""

    if not 0 <= int(rd) < 32:
        raise ValueError("rd must be in [0, 31]")
    if int(offset) % 2:
        raise ValueError("JAL offset must be 2-byte aligned")
    if not -(1 << 20) <= int(offset) < (1 << 20):
        raise ValueError("JAL offset out of range")
    imm = int(offset) & 0x1FFFFF
    return (
        (((imm >> 20) & 0x1) << 31)
        | (((imm >> 1) & 0x3FF) << 21)
        | (((imm >> 11) & 0x1) << 20)
        | (((imm >> 12) & 0xFF) << 12)
        | (int(rd) << 7)
        | 0x6F
    )


def cfi_position_from_halfword_pc(pc_halfword: int, ftq_offset: int) -> int:
    """RTL ``getAlignedPosition(pc, ftqOffset)`` result for a 2B-aligned PC.

    The design passes a ``PrunedAddr`` whose stored value is the halfword
    address.  ``getAlignedInstOffset`` extracts byte-address bits [4:1], which
    are bits [3:0] of ``pc_halfword``.  ``getAlignedPosition`` adds the 5-bit
    ``ftqOffset`` and keeps the low ``CfiPositionWidth`` bits.  The carry bit
    is not part of the position and is reported separately by the RTL.
    """

    return ((int(pc_halfword) & 0xF) + int(ftq_offset)) & CFI_POSITION_MASK


def cfi_position_carry_from_halfword_pc(pc_halfword: int, ftq_offset: int) -> bool:
    """RTL ``getAlignedPosition(...)._2`` carry out of the 5-bit position."""

    return bool(((int(pc_halfword) & 0xF) + int(ftq_offset)) & 0x20)


@dataclass(frozen=True)
class BranchAttribute:
    branch_type: int
    ras_action: int = RAS_NONE

    @property
    def is_none(self) -> bool:
        return self.branch_type == BRANCH_NONE

    @property
    def is_conditional(self) -> bool:
        return self.branch_type == BRANCH_CONDITIONAL

    @property
    def is_direct(self) -> bool:
        return self.branch_type == BRANCH_DIRECT

    @property
    def is_indirect(self) -> bool:
        return self.branch_type == BRANCH_INDIRECT

    @property
    def is_return(self) -> bool:
        # xiangshan.frontend.bpu.BranchAttribute.isReturn checks rasAction === Pop.
        # PopAndPush (3) is *not* classified as isReturn by this RTL.
        return self.ras_action == RAS_POP


@dataclass(frozen=True)
class MbtbMetaEntry:
    raw_hit: int
    position: int
    attribute: BranchAttribute

    def hit(self, branch_position: int) -> bool:
        return bool(self.raw_hit) and self.position == int(branch_position)


@dataclass(frozen=True)
class BpuPerfMeta:
    sc_used: int
    s1_prediction_position: int
    s1_prediction_taken: int
    s2_prediction_position: int
    s2_prediction_taken: int
    s3_prediction_position: int
    s3_prediction_taken: int
    s3_source: int
    s2_override: int
    s3_override: int
    mbtb_entries: tuple[MbtbMetaEntry, ...]

    def __post_init__(self) -> None:
        if len(self.mbtb_entries) != MBTB_META_COUNT:
            raise ValueError(
                f"expected {MBTB_META_COUNT} MBTB meta entries, "
                f"got {len(self.mbtb_entries)}"
            )

    @property
    def bp_pred_position(self) -> int:
        # BpuPerfMeta.bpPred = MuxCase(s1Prediction, Seq(
        #   s3Override -> s3Prediction, s2Override -> s2Prediction))
        if self.s3_override:
            return int(self.s3_prediction_position)
        if self.s2_override:
            return int(self.s2_prediction_position)
        return int(self.s1_prediction_position)

    @property
    def bp_pred_taken(self) -> int:
        if self.s3_override:
            return int(self.s3_prediction_taken)
        if self.s2_override:
            return int(self.s2_prediction_taken)
        return int(self.s1_prediction_taken)

    @property
    def s3_ras(self) -> bool:
        return self.s3_source == S3_RAS

    @property
    def s3_ittage(self) -> bool:
        return self.s3_source == S3_ITTAGE

    @property
    def s3_sc(self) -> bool:
        return self.s3_source == S3_SC

    @property
    def s3_tage(self) -> bool:
        return self.s3_source == S3_TAGE

    @property
    def s3_mbtb(self) -> bool:
        return self.s3_source == S3_MBTB

    @property
    def s3_fallthrough(self) -> bool:
        return self.s3_source == S3_FALLTHROUGH


@dataclass(frozen=True)
class BranchObservation:
    position: int
    attribute: BranchAttribute
    taken: int
    target: int = 0


@dataclass(frozen=True)
class BlameDecision:
    en: int
    bp_pred_position: int
    bp_pred_taken: int
    match_mask: tuple[int, ...]
    is_match_in_mbtb: bool
    match_branch_index: int | None
    match_branch_use_sc: int
    blame: int
    pos_error: bool
    ret_error: bool
    legacy_pos_error: bool
    source_branch: str

    @property
    def asserted_pos_error(self) -> bool:
        return bool(self.en and self.pos_error)

    @property
    def asserted_ret_error(self) -> bool:
        return bool(self.en and self.ret_error)

    @property
    def asserted_legacy_pos_error(self) -> bool:
        return bool(self.en and self.legacy_pos_error)


def _first_set_bit(value: int, width: int) -> int | None:
    for index in range(width):
        if (int(value) >> index) & 1:
            return index
    return None


def evaluate_blame(
    perf: BpuPerfMeta,
    branch: BranchObservation,
    *,
    ras_enable: int,
    en: int = 1,
) -> BlameDecision:
    """Transcribe ``BlameBpuSource`` from the 625 baseline.

    ``legacy_pos_error`` is the #7102-specific false-positive delta: it is
    true only for a return with ``actual < predicted``, which the pre-#7102
    nested-when code raised and current ``elsewhen`` code does not.  Direct
    positions and return actual >= predicted keep their original truth table.
    """

    attr = branch.attribute
    match_mask = tuple(
        int(entry.hit(branch.position) and entry.attribute == attr)
        for entry in perf.mbtb_entries
    )
    is_match_in_mbtb = any(match_mask)
    match_index = _first_set_bit(sum(bit << i for i, bit in enumerate(match_mask)), MBTB_META_COUNT)
    match_branch_use_sc = (
        0 if match_index is None else (int(perf.sc_used) >> match_index) & 1
    )

    blame = BLAME_BTB
    pos_error = False
    ret_error = False
    legacy_pos_error = False
    source_branch = "none"

    pred_pos = perf.bp_pred_position
    pred_taken = perf.bp_pred_taken

    if not is_match_in_mbtb:
        blame = BLAME_BTB
        source_branch = "no_mbtb_match"
    elif perf.s3_sc or perf.s3_tage:
        source_branch = "sc" if perf.s3_sc else "tage"
        if attr.is_conditional:
            if branch.position < pred_pos:
                blame = BLAME_SC if match_branch_use_sc else BLAME_TAGE
            elif branch.position == pred_pos:
                if branch.taken != pred_taken:
                    blame = BLAME_SC if perf.s3_sc else BLAME_TAGE
                else:
                    blame = BLAME_BTB
            else:
                blame = BLAME_SC if perf.s3_sc else BLAME_TAGE
        else:
            if branch.position <= pred_pos:
                blame = BLAME_BTB
            else:
                blame = BLAME_SC if perf.s3_sc else BLAME_TAGE
    elif perf.s3_ras or perf.s3_ittage or perf.s3_mbtb:
        source_branch = "ras_ittage_mbtb"
        if attr.is_conditional:
            if branch.position < pred_pos:
                blame = BLAME_SC if match_branch_use_sc else BLAME_TAGE
            elif branch.position == pred_pos:
                blame = BLAME_BTB
            else:
                pos_error = True
        elif attr.is_return:
            source_branch = "return"
            if branch.position < pred_pos:
                blame = BLAME_BTB
            elif branch.position == pred_pos:
                blame = BLAME_RAS if perf.s3_ras else BLAME_BTB
                ret_error = bool(perf.s3_mbtb and ras_enable)
            else:
                pos_error = True
            # Pre-#7102 fell through the second independent `when` for an
            # actual position smaller than predicted, producing an extra
            # posError that current RTL no longer raises.
            legacy_pos_error = bool(branch.position < pred_pos)
        elif attr.is_indirect:
            source_branch = "indirect"
            if branch.position < pred_pos:
                blame = BLAME_BTB
            elif branch.position == pred_pos:
                blame = BLAME_ITTAGE if (perf.s3_ittage or perf.s3_mbtb) else BLAME_BTB
            else:
                pos_error = True
        else:
            source_branch = "direct_or_none"
            if branch.position <= pred_pos:
                blame = BLAME_BTB
            else:
                pos_error = True
    else:
        source_branch = "s3_fallthrough"
        if attr.is_conditional:
            blame = BLAME_SC if match_branch_use_sc else BLAME_TAGE
        else:
            blame = BLAME_BTB

    return BlameDecision(
        en=int(en),
        bp_pred_position=int(pred_pos),
        bp_pred_taken=int(pred_taken),
        match_mask=match_mask,
        is_match_in_mbtb=is_match_in_mbtb,
        match_branch_index=match_index,
        match_branch_use_sc=int(match_branch_use_sc),
        blame=int(blame),
        pos_error=bool(pos_error),
        ret_error=bool(ret_error),
        legacy_pos_error=bool(legacy_pos_error),
        source_branch=source_branch,
    )


def matched_mbtb_entry(
    decision: BlameDecision,
    perf: BpuPerfMeta,
) -> MbtbMetaEntry | None:
    """Return the priority-selected entry, never assuming a fixed way index."""

    index = decision.match_branch_index
    if not decision.is_match_in_mbtb or index is None:
        return None
    if not 0 <= int(index) < len(perf.mbtb_entries):
        return None
    return perf.mbtb_entries[int(index)]


def mbtb_taken_mask_and_oh(
    perf: BpuPerfMeta,
    *,
    start_offset: int,
) -> tuple[int, int, int | None]:
    """Expected S3 taken mask/first-oh for our no-TAGE/SC, bank0-start cases.

    The scenarios start in physical align bank 0 of the FTQ lookup.  Bank 0
    entries are filtered by ``start_offset``; physical align bank 1 represents
    the following 32B block (positions 16..31), for which the offset filter is
    zero.  Direct/indirect MBTB entries are jump CFIs and therefore taken.
    ``firstTakenBranchOH`` selects the smallest taken cfiPosition; the selected
    way index is deliberately not hard-coded.
    """

    mask = 0
    candidates: list[tuple[int, int]] = []
    for index, entry in enumerate(perf.mbtb_entries):
        bank = index // (MBTB_WAYS + VBTB_WAYS_PER_ALIGN_BANK)
        offset_floor = int(start_offset) if bank == 0 else 0
        if (
            entry.raw_hit
            and entry.position >= offset_floor
            and entry.attribute.branch_type in (BRANCH_DIRECT, BRANCH_INDIRECT)
        ):
            mask |= 1 << index
            candidates.append((int(entry.position), index))
    if not candidates:
        return 0, 0, None
    position, index = min(candidates)
    return mask, 1 << index, position

@dataclass(frozen=True)
class ScenarioSpec:
    scenario_id: str
    kind: str
    fetch_pc: int
    expected_actual_position: int | None
    expected_prediction_position: int | None
    expected_s3_sources: tuple[int, ...]
    required_raw_hit_positions: tuple[int, ...]
    expected_match_position: int | None
    expected_pos_error: bool
    expected_ret_error: bool
    expected_legacy_pos_error: bool
    ifu_path: str
    notes: str
    expected_target: int | None = None
    expected_s3_start_pc: int | None = None
    expected_ras_enable: int | None = None
    expected_delivery_instr: int | None = None
    expected_delivery_is_rvc: bool | None = None
    expected_delivery_end_offset: int | None = None
    requires_fence_i: bool = False
    requires_sfence: bool = False


SCENARIOS: dict[str, ScenarioSpec] = {
    "nc_selfmod_cj_to_jal_direct_gt": ScenarioSpec(
        scenario_id="nc_selfmod_cj_to_jal_direct_gt",
        kind="direct",
        fetch_pc=PAGE_VA,
        expected_actual_position=1,
        expected_prediction_position=0,
        expected_s3_sources=(S3_MBTB,),
        required_raw_hit_positions=(0, 1, 4),
        expected_match_position=1,
        expected_pos_error=True,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        ifu_path="nc_uncache",
        notes=(
            "PBMT.NC self-mod c.j(pos0)->jal(pos1).  After the first jal "
            "trains pos1, S3 still selects pos0 while all MBTB rawHits include "
            "pos1; actual pos1 > predicted pos0 raises posError."
        ),
        expected_target=PAGE_VA + 8,
        expected_s3_start_pc=PAGE_VA,
        expected_ras_enable=0,
        expected_delivery_instr=encode_jal_x0(8),
        expected_delivery_is_rvc=False,
        expected_delivery_end_offset=1,
        requires_fence_i=True,
    ),
    "cacheable_selfmod_cj_to_jal_control": ScenarioSpec(
        scenario_id="cacheable_selfmod_cj_to_jal_control",
        kind="control",
        fetch_pc=PAGE_VA,
        expected_actual_position=0,
        expected_prediction_position=4,
        expected_s3_sources=(S3_MBTB,),
        required_raw_hit_positions=(0, 4),
        expected_match_position=0,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        ifu_path="cacheable_invalid_taken_then_stitched",
        notes=(
            "Same byte transition on a cacheable page.  The stale pos0 "
            "prediction triggers PredChecker invalidTaken; recovery fetches "
            "from B+2, S3 selects trained pos4 (B+8 c.j), and the stitched "
            "4B JAL at B (endOffset=0) is a direct actual(0) < pred(4) case "
            "with no backend position error."
        ),
        expected_target=PAGE_VA + 8,
        expected_s3_start_pc=PAGE_VA + 2,
        expected_ras_enable=0,
        expected_delivery_instr=encode_jal_x0(8),
        expected_delivery_is_rvc=False,
        expected_delivery_end_offset=0,
        requires_fence_i=True,
    ),
    "nc_retained_cj_control": ScenarioSpec(
        scenario_id="nc_retained_cj_control",
        kind="control",
        fetch_pc=PAGE_VA,
        expected_actual_position=0,
        expected_prediction_position=0,
        expected_s3_sources=(S3_MBTB,),
        required_raw_hit_positions=(0, 4),
        expected_match_position=0,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        ifu_path="nc_uncache",
        notes=(
            "Same PBMT.NC fence.i/redirect transition, but the backing bytes "
            "retain the original 2B c.j.  Prediction and actual end position "
            "are both 0; B+8 supplies the equal-position pos4 control.  This "
            "separates the JC->JAL length change from fence.i alone."
        ),
        expected_target=PAGE_VA + 8,
        expected_s3_start_pc=PAGE_VA,
        expected_ras_enable=0,
        expected_delivery_instr=encode_jal_x0(8),
        expected_delivery_is_rvc=True,
        expected_delivery_end_offset=0,
        requires_fence_i=True,
    ),
    "return_actual_lt_prediction_7102": ScenarioSpec(
        scenario_id="return_actual_lt_prediction_7102",
        kind="return",
        fetch_pc=PAGE_VA + 2,
        expected_actual_position=0,
        expected_prediction_position=2,
        expected_s3_sources=(S3_RAS,),
        required_raw_hit_positions=(0, 2),
        expected_match_position=0,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=True,
        ifu_path="cacheable_invalid_taken_then_stitched",
        notes=(
            "Recovered previous-half RVI return has cfiPosition 0 while S3 at "
            "B+2 selects the pos2 return; the rawHit at pos0 remains in MBTB "
            "meta.  #7102 requires no posError; the pre-fix legacy predicate "
            "would have raised it."
        ),
        expected_target=QUIET_EXIT_VA,
        expected_s3_start_pc=PAGE_VA + 2,
        expected_ras_enable=1,
        expected_delivery_instr=RET_RVI,
        expected_delivery_is_rvc=False,
        expected_delivery_end_offset=0,
        requires_fence_i=True,
    ),
    "return_actual_eq_prediction_ras1": ScenarioSpec(
        scenario_id="return_actual_eq_prediction_ras1",
        kind="return",
        fetch_pc=PAGE_VA + 2,
        expected_actual_position=1,
        expected_prediction_position=1,
        expected_s3_sources=(S3_RAS,),
        required_raw_hit_positions=(0, 1),
        expected_match_position=1,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        ifu_path="nc_uncache",
        notes=(
            "NC fetch at B+2 filters pos0 and selects pos1 return; RAS is "
            "enabled so source is RAS and retError's s3Mbtb term is false."
        ),
        expected_target=QUIET_EXIT_VA,
        expected_s3_start_pc=PAGE_VA + 2,
        expected_ras_enable=1,
        expected_delivery_instr=RET_RVI,
        expected_delivery_is_rvc=True,
        expected_delivery_end_offset=0,
        requires_fence_i=True,
        requires_sfence=True,
    ),
    "return_actual_eq_prediction_ras0": ScenarioSpec(
        scenario_id="return_actual_eq_prediction_ras0",
        kind="return",
        fetch_pc=PAGE_VA + 2,
        expected_actual_position=1,
        expected_prediction_position=1,
        expected_s3_sources=(S3_MBTB,),
        required_raw_hit_positions=(0, 1),
        expected_match_position=1,
        expected_pos_error=False,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        ifu_path="nc_uncache",
        notes=(
            "NC fetch at B+2 filters pos0 and selects pos1 return with RAS "
            "disabled; source is MBTB and perf.rasEnable is zero, so both "
            "posError and retError remain false."
        ),
        expected_target=QUIET_EXIT_VA,
        expected_s3_start_pc=PAGE_VA + 2,
        expected_ras_enable=0,
        expected_delivery_instr=RET_RVI,
        expected_delivery_is_rvc=True,
        expected_delivery_end_offset=0,
        requires_fence_i=True,
        requires_sfence=True,
    ),
    "return_actual_gt_prediction": ScenarioSpec(
        scenario_id="return_actual_gt_prediction",
        kind="return",
        fetch_pc=PAGE_VA,
        expected_actual_position=1,
        expected_prediction_position=0,
        expected_s3_sources=(S3_RAS,),
        required_raw_hit_positions=(0, 1),
        expected_match_position=1,
        expected_pos_error=True,
        expected_ret_error=False,
        expected_legacy_pos_error=False,
        ifu_path="nc_uncache",
        notes=(
            "PBMT.NC RVI return at B ends at pos1 while S3 selects pos0; the "
            "MBTB meta has a matching pos1 return rawHit, so both the fixed "
            "and legacy formulas raise posError (not the #7102 false alarm)."
        ),
        expected_target=QUIET_EXIT_VA,
        expected_s3_start_pc=PAGE_VA,
        expected_ras_enable=1,
        expected_delivery_instr=RET_RVI,
        expected_delivery_is_rvc=False,
        expected_delivery_end_offset=1,
        requires_fence_i=True,
        requires_sfence=True,
    ),
}

# Direct-position truth table for the pure contract test.  The #7102 change
# only affects return actual<Predicted; direct keeps its <= / > rule.
DIRECT_POSITION_TRUTH = {
    "less": False,
    "equal": False,
    "greater": True,
}
RETURN_POSITION_TRUTH_7102 = {
    "less": False,
    "equal": False,
    "greater": True,
}
RETURN_POSITION_TRUTH_PRE_7102 = {
    "less": True,
    "equal": False,
    "greater": True,
}
