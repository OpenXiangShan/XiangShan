from pathlib import Path
from types import SimpleNamespace

import pytest

from env.funcov.py.ifu.owner_v3_funcov import (
    OWNER_V3_BLOCKED_BIN_IDS,
    OWNER_V3_BIN_SPECS,
    OWNER_V3_EVENT_TYPE,
)
from env.funcov.py.ifu.owner_v3_toffee import OwnerV3ToffeeCoverage
from env.funcov.py.ifu.sampler import sample_cfvec_coverage
from env.funcov.py.ftq.two_fetch_toffee import TwoFetchToffeeCoverage
from env.funcov.py.ifu.cfvec_toffee import IfuCfvecToffeeCoverage
from env.funcov.py.ifu.compact_funcov import (
    _sample_frontend_trigger,
    _sample_reset_release_state,
)
from env.funcov.runtime_context import FrontendFuncovSampleHub, default_pilot_csv_path
from env.funcov.toffee_bridge import ToffeeCoverageSink
from env.funcov.toffee_runtime import create_toffee_runtime
from env.support.pc_utils import fold_pc
from env.support.rvc_decoder import expand_rvc


_PREFIX = "Frontend_top.Frontend.inner_ifu."
_FTQ_PREFIX = "Frontend_top.Frontend.inner_ftq."
_TRIGGER_PREFIX = "Frontend_top.Frontend.inner_ifu.frontendTrigger."
_IBUFFER_PREFIX = "Frontend_top.Frontend.inner_ibuffer."


class _Signal:
    def __init__(self, value=0):
        self.value = int(value)


class _FakeDut:
    def set(self, name, value):
        name = str(name).replace(".__Vtogcov__", ".")
        signal = getattr(self, str(name), None)
        if signal is None:
            signal = _Signal()
            setattr(self, str(name), signal)
        signal.value = int(value)


class _Memory:
    def __init__(self):
        self._bytes = {}

    def write16(self, address, value):
        self._write(address, value, 2)

    def write32(self, address, value):
        self._write(address, value, 4)

    def _write(self, address, value, width):
        for offset in range(int(width)):
            self._bytes[int(address) + offset] = (int(value) >> (8 * offset)) & 0xFF

    def read_u8(self, address):
        return self._bytes.get(int(address), 0)

    @staticmethod
    def is_mmio(_address):
        return False


def _make_recorder(tmp_path):
    dut = _FakeDut()
    memory = _Memory()
    env = SimpleNamespace(dut=dut, memory=memory)
    recorder = FrontendFuncovSampleHub.from_pilot_csv(
        default_pilot_csv_path(),
        testcase_name="ifu_compact_unit",
        artifact_tag="ifu_compact_unit",
        output_dir=tmp_path,
    )
    # Fake-DUT units have no compiled inventory; generated-ABI gates below
    # independently require the published inventory and every native parent.
    recorder._registered_internal_signals = None
    recorder.attach(env)
    sink = ToffeeCoverageSink.from_registry(default_pilot_csv_path())
    recorder.attach_toffee_sink(sink)
    return recorder, env, dut, memory


def _mark_source_bin(recorder, bin_id, cycle):
    definition = recorder.definition_by_bin_id[bin_id]
    recorder.mark(
        definition.coverage_group,
        definition.bin_name,
        cycle,
        {"unit_source_bin_id": bin_id},
        coverpoint=definition.coverpoint,
    )


def _set_reset_release_signals(dut, *, nonzero=None, omit=()):
    fields = (
        "s0_prevEndIsHalfRvi",
        "s1_prevEndHalfRviInfo_valid",
        "s1_prevEndHalfRviInfo_bits_data",
        "s1_prevEndHalfRviInfo_bits_pc_addr",
        "s1_prevIBufEnqPtrDup_dup_0_value",
        "s1_prevIBufEnqPtrDup_dup_1_value",
        "s1_valid",
        "s2_valid_valid",
    )
    for field in fields:
        if field not in omit:
            dut.set(_PREFIX + field, 1 if field == nonzero else 0)


def test_reset_release_owner_leaf_requires_complete_visible_zero_state(tmp_path):
    recorder, _env, dut, _memory = _make_recorder(tmp_path)
    _set_reset_release_signals(dut)
    recorder._reset_release_cycle = 7

    _sample_reset_release_state(recorder, dut, 7)

    assert recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_055")
    detail = recorder.hit_detail(
        "ifu_v3_pipeline_owner_model",
        "owner_leaf_055",
        coverpoint="verified_leaf_event",
    )
    assert detail is not None
    evidence = detail["evidence"][-1]
    assert evidence["producer"] == "ifu_reset_release_sampler"
    assert evidence["observations"]["reset_release_cycle"] == 7


@pytest.mark.parametrize(
    ("nonzero", "omit"),
    (
        ("s1_valid", ()),
        (None, ("s1_prevEndHalfRviInfo_bits_data",)),
    ),
)
def test_reset_release_owner_leaf_rejects_nonzero_or_missing_probe(
    tmp_path, nonzero, omit
):
    recorder, _env, dut, _memory = _make_recorder(tmp_path)
    _set_reset_release_signals(dut, nonzero=nonzero, omit=omit)
    recorder._reset_release_cycle = 7

    _sample_reset_release_state(recorder, dut, 7)

    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_055")
    assert recorder.risk_observations


def test_ifu_v3_owner_event_model_requires_checked_observations(tmp_path):
    recorder, _env, _dut, _memory = _make_recorder(tmp_path)
    model = OwnerV3ToffeeCoverage(recorder, sink=recorder.toffee_sink)
    first = OWNER_V3_BIN_SPECS[0]
    model.handle_event(
        {
            "type": OWNER_V3_EVENT_TYPE,
            "cycle": 1,
            "payload": {
                "bin_id": first.bin_id,
                "condition_met": True,
                "checkpoint_passed": True,
                "observations": {},
            },
        }
    )
    assert not recorder.key_hit(first.coverage_group, first.bin_name)

    for cycle, spec in enumerate(OWNER_V3_BIN_SPECS, start=2):
        model.handle_event(
            {
                "type": OWNER_V3_EVENT_TYPE,
                "cycle": cycle,
                "payload": {
                    "bin_id": spec.bin_id,
                    "condition_met": True,
                    "checkpoint_passed": True,
                    "observations": {"checked_leaf": spec.bin_id},
                    "producer": "test_ifu_v3_owner_event_model",
                },
            }
        )

    assert all(
        recorder.key_hit(spec.coverage_group, spec.bin_name)
        for spec in OWNER_V3_BIN_SPECS
        if spec.bin_id not in OWNER_V3_BLOCKED_BIN_IDS
    )
    assert all(
        not recorder.key_hit(spec.coverage_group, spec.bin_name)
        for spec in OWNER_V3_BIN_SPECS
        if spec.bin_id in OWNER_V3_BLOCKED_BIN_IDS
    )
    assert any(
        item.get("event") == "ifu_v3_owner_leaf_rejected"
        for item in recorder.risk_observations
    )


def test_ifu_v3_owner_source_rules_require_the_complete_canonical_evidence(tmp_path):
    recorder, _env, _dut, _memory = _make_recorder(tmp_path)

    _mark_source_bin(recorder, "BIN-1055", 1)
    assert recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_005")

    _mark_source_bin(recorder, "BIN-874", 2)
    assert recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_014")
    assert recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_063")

    for cycle, bin_id in enumerate(("BIN-832", "BIN-842"), start=3):
        _mark_source_bin(recorder, bin_id, cycle)
    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_035")
    _mark_source_bin(recorder, "BIN-898", 5)
    assert recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_035")

    for cycle, bin_id in enumerate(("BIN-814", "BIN-815"), start=6):
        _mark_source_bin(recorder, bin_id, cycle)
    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_054")

    for cycle, bin_id in enumerate(
        ("BIN-807", "BIN-808", "BIN-828", "BIN-866", "BIN-812", "BIN-814", "BIN-883", "BIN-884", "BIN-432", "BIN-886", "BIN-897"),
        start=8,
    ):
        _mark_source_bin(recorder, bin_id, cycle)
    for owner_leaf in ("owner_leaf_057", "owner_leaf_058", "owner_leaf_060"):
        assert not recorder.key_hit("ifu_v3_pipeline_owner_model", owner_leaf)

    exception_recorder, _env, _dut, _memory = _make_recorder(tmp_path / "exception")
    _mark_source_bin(exception_recorder, "BIN-762", 20)
    assert not exception_recorder.key_hit(
        "ifu_v3_pipeline_owner_model", "owner_leaf_007"
    )
    _mark_source_bin(exception_recorder, "BIN-942", 21)
    assert exception_recorder.key_hit(
        "ifu_v3_pipeline_owner_model", "owner_leaf_007"
    )

    _mark_source_bin(exception_recorder, "BIN-636", 22)
    assert not exception_recorder.key_hit(
        "ifu_v3_pipeline_owner_model", "owner_leaf_008"
    )


def _set_ifu_address_boundary_output(dut, entries, **kwargs):
    """Provide the complete valid-block/accepted-mask contract for BIN-900."""
    _set_ifu_output(dut, entries, **kwargs)
    dut.set(_PREFIX + "s2_fetchBlock_0_valid", 1)
    dut.set(_PREFIX + "s2_fetchBlock_1_valid", 0)
    dut.set(_PREFIX + "s2_icacheMeta_0_exception_value", kwargs.get("exception_type", 0))
    dut.set(_PREFIX + "s2_icacheMeta_1_exception_value", 0)


def test_ifu_owner_address_boundary_requires_low_and_high_in_one_run(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    low_pc = 0x1000
    high_pc = (1 << 50) - 0x2000
    entry = lambda pc: [(0, pc, 0x00000013, 0, 1, 0, 1, 0)]

    _set_ifu_address_boundary_output(dut, entry(low_pc), s2_fetch_block_start_pc=low_pc)
    sample_cfvec_coverage(recorder, env, 1)
    assert set(recorder._ifu_owner_address_boundary_witnesses) == {"low"}
    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_002")

    _set_ifu_address_boundary_output(dut, entry(high_pc), s2_fetch_block_start_pc=high_pc)
    sample_cfvec_coverage(recorder, env, 2)
    assert set(recorder._ifu_owner_address_boundary_witnesses) == {"low", "high"}
    assert recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_002")
    detail = recorder.hit_detail(
        "ifu_v3_pipeline_owner_model",
        "owner_leaf_002",
        coverpoint="verified_leaf_event",
    )
    assert detail is not None
    evidence = detail["evidence"][-1]
    assert evidence["producer"] == "ifu_address_boundary_sampler"
    assert evidence["observations"]["same_recorder_run"] is True


def test_ifu_owner_address_boundary_unguards_high_fetch_block_start(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    high_pc = (1 << 50) - 0x2000
    guarded_pc = (1 << 51) - 0x2000
    _set_ifu_address_boundary_output(
        dut,
        [(0, high_pc, 0x00000013, 0, 1, 0, 1, 0)],
        s2_fetch_block_start_pc=guarded_pc,
    )

    sample_cfvec_coverage(recorder, env, 1)

    assert set(recorder._ifu_owner_address_boundary_witnesses) == {"high"}
    assert recorder._ifu_owner_address_boundary_witnesses["high"]["start_pc"] == high_pc


@pytest.mark.parametrize("region", ("low", "high"))
def test_ifu_owner_address_boundary_single_region_does_not_hit(tmp_path, region):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    pc = 0x1000 if region == "low" else (1 << 50) - 0x2000
    _set_ifu_address_boundary_output(
        dut,
        [(0, pc, 0x00000013, 0, 1, 0, 1, 0)],
        s2_fetch_block_start_pc=pc,
    )

    sample_cfvec_coverage(recorder, env, 1)

    assert set(recorder._ifu_owner_address_boundary_witnesses) == {region}
    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_002")


@pytest.mark.parametrize(
    "failure",
    ("foldpc_mismatch", "pc_outside_region", "exception", "uncache", "missing_pc"),
)
def test_ifu_owner_address_boundary_rejects_unchecked_delivery(tmp_path, failure):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    pc = 0x1000
    delivered_pc = 0x4000 if failure == "pc_outside_region" else pc
    _set_ifu_address_boundary_output(
        dut,
        [(0, delivered_pc, 0x00000013, 0, 1, 0, 1, 0)],
        exception_type=1 if failure == "exception" else 0,
        s2_req_is_uncache=1 if failure == "uncache" else 0,
        s2_fetch_block_start_pc=pc,
    )
    if failure == "foldpc_mismatch":
        dut.set(_PREFIX + "io_toIBuffer_bits_foldpc_0", fold_pc(pc) ^ 1)
    elif failure == "missing_pc":
        delattr(dut, _PREFIX + "s2_alignedInstrPcVec_0_addr")

    sample_cfvec_coverage(recorder, env, 1)

    assert not getattr(recorder, "_ifu_owner_address_boundary_witnesses", {})
    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_002")
    if failure in {"foldpc_mismatch", "pc_outside_region", "missing_pc"}:
        assert any(
            item["event"] == "ifu_address_boundary_pc_reconstruction_mismatch"
            for item in recorder.contract_errors
        )


def _set_ifu_output(
    dut,
    entries,
    *,
    exception_type=0,
    is_backend_exception=0,
    has_satp_flush=0,
    exception_cross_page=0,
    gp_addr_mem_wen=0,
    gp_addr_mem_waddr=0,
    gp_addr=0,
    is_for_vs_nonleaf_pte=0,
    valid_mask_extra=0,
    prev_ibuf_enq_ptr=0,
    instr_count=None,
    s2_req_is_uncache=0,
    s2_prev_end_is_half_rvi=0,
    s2_prev_end_half_pc=0,
    s2_prev_end_half_data=0,
    s2_fetch_block_start_pc=None,
):
    enq_enable = 0
    valid_mask = 0
    dut.set(_PREFIX + "io_toIBuffer_ready", 1)
    dut.set(_PREFIX + "io_toIBuffer_valid", 1)
    dut.set(_PREFIX + "io_toIBuffer_bits_exceptionType_value", exception_type)
    dut.set(_PREFIX + "io_toIBuffer_bits_isBackendException", is_backend_exception)
    dut.set(_PREFIX + "io_toIBuffer_bits_hasSatpFlush", has_satp_flush)
    dut.set(_PREFIX + "io_toIBuffer_bits_exceptionCrossPage", exception_cross_page)
    dut.set(_PREFIX + "io_toBackend_gpAddrMem_wen", gp_addr_mem_wen)
    dut.set(_PREFIX + "io_toBackend_gpAddrMem_waddr", gp_addr_mem_waddr)
    dut.set(_PREFIX + "io_toBackend_gpAddrMem_wdata_gpaddr", gp_addr)
    dut.set(
        _PREFIX + "io_toBackend_gpAddrMem_wdata_isForVSnonLeafPTE",
        is_for_vs_nonleaf_pte,
    )
    dut.set(_PREFIX + "s2_icacheMeta_0_isBackendException", is_backend_exception)
    dut.set(_PREFIX + "s2_icacheMeta_0_hasSatpFlush", has_satp_flush)
    dut.set(_PREFIX + "s2_icacheMeta_0_gpAddr_addr", int(gp_addr) >> 1)
    dut.set(
        _PREFIX + "s2_icacheMeta_0_isForVSnonLeafPTE",
        is_for_vs_nonleaf_pte,
    )
    dut.set(_PREFIX + "s2_fetchBlock_0_ftqIdx_value", gp_addr_mem_waddr)
    exception_mask_value = 0
    for slot, pc, instr, is_rvc, end_offset, ftq_flag, ftq_value, exception_mask in entries:
        slot = int(slot)
        enq_enable |= 1 << slot
        valid_mask |= 1 << slot
        dut.set(_PREFIX + f"io_toIBuffer_bits_foldpc_{slot}", fold_pc(int(pc)))
        dut.set(_PREFIX + f"s2_alignedInstrPcVec_{slot}_addr", int(pc) >> 1)
        dut.set(_PREFIX + f"s2_alignedInstrVec_{slot}_data", instr)
        dut.set(_PREFIX + f"s2_alignedInstrVec_{slot}_isRvc", is_rvc)
        dut.set(_PREFIX + f"io_toIBuffer_bits_instrs_{slot}", instr)
        dut.set(_PREFIX + f"io_toIBuffer_bits_isRvc_{slot}", is_rvc)
        dut.set(_PREFIX + f"io_toIBuffer_bits_instrEndOffset_{slot}_offset", end_offset)
        dut.set(_PREFIX + f"io_toIBuffer_bits_instrEndOffset_{slot}_predTaken", slot == entries[-1][0])
        dut.set(_PREFIX.replace("__Vtogcov__", "") + f"io_toIBuffer_bits_isLastInFtqEntry_{slot}", slot == entries[-1][0])
        dut.set(_PREFIX + f"io_toIBuffer_bits_ftqPtr_{slot}_flag", ftq_flag)
        dut.set(_PREFIX + f"io_toIBuffer_bits_ftqPtr_{slot}_value", ftq_value)
        exception_mask_value |= (int(exception_mask) & 1) << slot
    dut.set(_PREFIX + "io_toIBuffer_bits_exceptionMask", exception_mask_value)
    dut.set(_PREFIX + "io_toIBuffer_bits_enqEnable", enq_enable)
    dut.set(_PREFIX + "io_toIBuffer_bits_valid", valid_mask | int(valid_mask_extra))
    dut.set(_PREFIX + "s2_prevIBufEnqPtr_value", prev_ibuf_enq_ptr)
    dut.set(_PREFIX + "s2_alignShiftNum", int(prev_ibuf_enq_ptr) & 0x3)
    dut.set(_PREFIX + "s2_instrCount", len(entries) if instr_count is None else instr_count)
    dut.set(_PREFIX + "s2_fire", 1)
    dut.set(_PREFIX + "s2_useUncacheFetch", s2_req_is_uncache)
    dut.set(
        _PREFIX + "s2_prevEndIsHalfRviInfo_valid", s2_prev_end_is_half_rvi
    )
    dut.set(
        _PREFIX + "s2_prevEndIsHalfRviInfo_bits_pc_addr",
        int(s2_prev_end_half_pc) >> 1,
    )
    dut.set(
        _PREFIX + "s2_prevEndIsHalfRviInfo_bits_data", s2_prev_end_half_data
    )
    if s2_fetch_block_start_pc is None:
        s2_fetch_block_start_pc = entries[0][1]
    dut.set(
        _PREFIX + "s2_fetchBlock_0_startVAddr_addr",
        int(s2_fetch_block_start_pc) >> 1,
    )
    dut.set(_PREFIX + "wbRedirect_valid", 0)
    dut.set(_PREFIX + "uncacheRedirect_valid", 0)


def _set_aligned_slot(
    dut,
    slot,
    entry,
    *,
    block_sel,
    branch_type,
    is_cross_block_instr=0,
    rd=0,
    rs=0,
):
    _slot, pc, instr, is_rvc, end_offset, _flag, _value, _exception = entry
    dut.set(_PREFIX + f"s2_alignedInstrVec_{slot}_valid", 1)
    dut.set(_PREFIX + f"s2_alignedInstrPcVec_{slot}_addr", int(pc) >> 1)
    dut.set(_PREFIX + f"s2_alignedInstrVec_{slot}_isRvc", is_rvc)
    dut.set(_PREFIX + f"s2_alignedInstrVec_{slot}_blockSel", block_sel)
    dut.set(
        _PREFIX + f"s2_alignedInstrVec_{slot}_isCrossBlockInstr",
        is_cross_block_instr,
    )
    dut.set(_PREFIX + f"s2_alignedInstrVec_{slot}_endOffset", end_offset)
    dut.set(_PREFIX + f"s2_expandedInstrDataVec_{slot}", instr)
    dut.set(_PREFIX + f"s2_alignedPdInfoVec_{slot}_brAttribute_branchType", branch_type)
    link_rd = int(rd) in {1, 5}
    link_rs = int(rs) in {1, 5}
    has_push = (int(branch_type) == 2 and link_rd and not int(is_rvc)) or (
        int(branch_type) == 3 and link_rd
    )
    has_pop = int(branch_type) == 3 and link_rs and int(rd) != int(rs)
    dut.set(
        _PREFIX + f"s2_alignedPdInfoVec_{slot}_brAttribute_rasAction",
        (int(has_push) << 1) | int(has_pop),
    )


def _set_predchecker_request(dut, entries):
    dut.set(_PREFIX + "predChecker.io_req_valid", 1)
    dut.set(_PREFIX + "predChecker.io_resp_stage2Out_checkerRedirect_valid", 0)
    for slot in range(36):
        dut.set(_PREFIX + f"predChecker.io_req_bits_instrVec_{slot}_valid", 0)
        dut.set(_PREFIX + f"predChecker.io_req_bits_instrVec_{slot}_invalidTaken", 0)
    for entry in entries:
        slot = int(entry["slot"])
        prefix = _PREFIX + f"predChecker.io_req_bits_instrVec_{slot}_"
        dut.set(prefix + "valid", entry.get("valid", 1))
        dut.set(prefix + "isPredTaken", entry.get("pred_taken", 0))
        dut.set(prefix + "invalidTaken", entry.get("invalid_taken", 0))
        dut.set(prefix + "isRvc", entry.get("is_rvc", 0))
        dut.set(prefix + "blockSel", entry.get("block_sel", 0))
        dut.set(
            prefix + "isCrossBlockInstr",
            entry.get("is_cross_block_instr", 0),
        )
        dut.set(prefix + "endOffset", entry.get("end_offset", slot))
        dut.set(
            _PREFIX
            + f"predChecker.io_req_bits_pdInfoVec_{slot}_brAttribute_branchType",
            entry.get("branch_type", 0),
        )
        dut.set(
            _PREFIX
            + f"predChecker.io_req_bits_pdInfoVec_{slot}_brAttribute_rasAction",
            entry.get("ras_action", 0),
        )
        dut.set(
            _PREFIX + f"predChecker.io_req_bits_instrPcVec_{slot}_addr",
            entry.get("pc_addr", 0x40000000 + slot * 2),
        )
        dut.set(
            _PREFIX + f"s2_alignedJumpOffsetVec_{slot}_addr",
            entry.get("jump_offset_addr", 4),
        )
        dut.set(
            _PREFIX + f"predChecker.io_resp_stage1Out_fixedInstrValid_{slot}",
            entry.get("fixed_valid", 1),
        )


def _set_predchecker_redirect(dut, pending, *, target):
    dut.set(_PREFIX + "predChecker.io_req_valid", 0)
    base = _PREFIX + "predChecker.io_resp_stage2Out_checkerRedirect_"
    dut.set(base + "valid", 1)
    dut.set(base + "bits_target_addr", target)
    dut.set(base + "bits_taken", 1)
    dut.set(base + "bits_invalidTaken", pending.get("invalid_taken", 0))
    dut.set(base + "bits_isRVC", pending.get("is_rvc", 0))
    dut.set(base + "bits_blockSel", pending.get("block_sel", 0))
    dut.set(
        base + "bits_isCrossBlockInstr",
        pending.get("is_cross_block_instr", 0),
    )
    dut.set(
        base + "bits_attribute_branchType",
        0 if pending.get("invalid_taken", 0) else pending.get("branch_type", 0),
    )
    dut.set(
        base + "bits_attribute_rasAction",
        0 if pending.get("invalid_taken", 0) else pending.get("ras_action", 0),
    )
    dut.set(base + "bits_endOffset", pending.get("end_offset", pending["slot"]))


def _set_predchecker_wb_half_rvi_redirect(
    dut,
    *,
    raw_block_sel,
    is_cross_block_instr,
    selected_half_valid=1,
):
    """Drive one observable V3 writeback redirect transaction for BIN-948."""

    raw_block_sel = int(raw_block_sel)
    is_cross_block_instr = int(is_cross_block_instr)
    effective_owner = raw_block_sel | is_cross_block_instr
    selected_half = "wbTotalEndHalfRvi" if raw_block_sel else "wbFirstEndHalfRvi"
    other_half = "wbFirstEndHalfRvi" if raw_block_sel else "wbTotalEndHalfRvi"
    base = _PREFIX + "predChecker.io_resp_stage2Out_checkerRedirect_"
    target = 0x80000244
    expected_ftq = (1, 0x19)
    expected_pc_addr = 0x40000100

    dut.set(base + "valid", 1)
    dut.set(_PREFIX + "predChecker.invalidTakenNext", 1)
    dut.set(base + "bits_invalidTaken", 1)
    dut.set(base + "bits_blockSel", raw_block_sel)
    dut.set(base + "bits_isCrossBlockInstr", is_cross_block_instr)
    # PredChecker carries GuardedPc.addr (without instruction-alignment bit);
    # toFtq.wbRedirect.target is the restored byte address.
    dut.set(base + "bits_target_addr", target >> 1)
    dut.set(base + "bits_taken", 1)
    dut.set(base + "bits_isRVC", 0)
    dut.set(base + "bits_attribute_branchType", 0)
    dut.set(base + "bits_attribute_rasAction", 0)
    dut.set(base + "bits_endOffset", 15)

    dut.set(_PREFIX + "wbRedirect_valid", 1)
    dut.set(_PREFIX + "io_toFtq_wbRedirect_valid", 1)
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_target", target)
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_taken", 1)
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_isRVC", 0)
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_attribute_branchType", 0)
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_attribute_rasAction", 0)
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_ftqOffset", 15)
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_ftqIdx_flag", expected_ftq[0])
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_ftqIdx_value", expected_ftq[1])
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_pc", expected_pc_addr << 1)

    for block in range(2):
        dut.set(
            _PREFIX + f"wbAlignFetchBlock_{block}_ftqIdx_flag",
            expected_ftq[0] if block == effective_owner else 0,
        )
        dut.set(
            _PREFIX + f"wbAlignFetchBlock_{block}_ftqIdx_value",
            expected_ftq[1] if block == effective_owner else 3,
        )
        dut.set(
            _PREFIX + f"wbAlignFetchBlock_{block}_startVAddr_addr",
            expected_pc_addr if block == effective_owner else 0x40000080,
        )

    dut.set(_PREFIX + f"{selected_half}_valid", selected_half_valid)
    dut.set(_PREFIX + f"{selected_half}_bits_pc_addr", 0x4000011F)
    dut.set(_PREFIX + f"{selected_half}_bits_data", 0xA5A5)
    dut.set(_PREFIX + f"{other_half}_valid", 0)
    dut.set(_PREFIX + f"{other_half}_bits_pc_addr", 0x4000007F)
    dut.set(_PREFIX + f"{other_half}_bits_data", 0x5A5A)
    return selected_half, effective_owner


@pytest.mark.parametrize(
    ("raw_block_sel", "is_cross_block_instr", "expected_half", "expected_owner"),
    (
        (0, 1, "wbFirstEndHalfRvi", 1),
        (1, 0, "wbTotalEndHalfRvi", 1),
    ),
)
def test_bin948_uses_raw_block_select_for_wb_half_and_effective_owner_for_ftq(
    tmp_path,
    raw_block_sel,
    is_cross_block_instr,
    expected_half,
    expected_owner,
):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    selected_half, effective_owner = _set_predchecker_wb_half_rvi_redirect(
        dut,
        raw_block_sel=raw_block_sel,
        is_cross_block_instr=is_cross_block_instr,
    )

    sample_cfvec_coverage(recorder, env, 1)

    assert selected_half == expected_half
    assert effective_owner == expected_owner
    assert recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_050")
    detail = recorder.hit_detail(
        "ifu_v3_pipeline_owner_model",
        "owner_leaf_050",
        coverpoint="verified_leaf_event",
    )
    assert detail is not None
    evidence = detail["evidence"][-1]["observations"]
    assert evidence["raw_block_sel"] == raw_block_sel
    assert evidence["effective_owner"] == expected_owner
    assert evidence["selected_half_record"] == expected_half
    assert evidence["selected_half_valid"] == 1
    assert evidence["checker_target"] == evidence["outbound_target"]
    assert evidence["expected_ftq_pc"] == evidence["outbound_payload"]["pc_addr"]
    assert evidence["payload_matches"] is True


def test_bin948_rejects_invalid_selected_wb_half_rvi(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_predchecker_wb_half_rvi_redirect(
        dut,
        raw_block_sel=0,
        is_cross_block_instr=0,
        selected_half_valid=0,
    )

    sample_cfvec_coverage(recorder, env, 1)

    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_050")
    assert any(
        item.get("event") == "ifu_predchecker_wb_half_rvi_selection_mismatch"
        for item in recorder.risk_observations
    )


def test_bin948_rejects_checker_to_ftq_payload_mismatch(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_predchecker_wb_half_rvi_redirect(
        dut,
        raw_block_sel=0,
        is_cross_block_instr=0,
    )
    dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_target", 0x80000248)

    sample_cfvec_coverage(recorder, env, 1)

    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_050")
    mismatch = next(
        item
        for item in recorder.risk_observations
        if item.get("event") == "ifu_predchecker_wb_half_rvi_selection_mismatch"
    )
    assert mismatch["payload_checks"]["target"] is False
    assert mismatch["payload_matches"] is False


def test_bin948_missing_selected_wb_half_rvi_probe_is_diagnostic_not_hit(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    selected_half, _effective_owner = _set_predchecker_wb_half_rvi_redirect(
        dut,
        raw_block_sel=1,
        is_cross_block_instr=0,
    )
    delattr(dut, _PREFIX + f"{selected_half}_bits_data")

    sample_cfvec_coverage(recorder, env, 1)

    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_050")
    assert any(
        item.get("event") == "ifu_predchecker_wb_half_rvi_probe_missing"
        and f"{selected_half}_bits_data" in item.get("missing", [])
        for item in recorder.risk_observations
    )


def test_ifu_predchecker_v3_tracks_correct_jalr_forms_and_taken_offsets(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    cycle = 1
    for ras_action in (0, 1, 2):
        for is_rvc in (0, 1):
            _set_predchecker_request(
                dut,
                [
                    {
                        "slot": 0,
                        "branch_type": 3,
                        "ras_action": ras_action,
                        "pred_taken": 1,
                        "is_rvc": is_rvc,
                        "end_offset": cycle - 1,
                    }
                ],
            )
            sample_cfvec_coverage(recorder, env, cycle)
            cycle += 1

    assert recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_075")
    candidates = [
        item
        for item in recorder.risk_observations
        if item.get("event") == "ifu_predchecker_correct_jalr_form_candidate"
    ]
    assert candidates
    assert candidates[-1]["observed_correct_jalr_forms"] == [
        ["call", 0],
        ["call", 1],
        ["jalr", 0],
        ["jalr", 1],
        ["ret", 0],
        ["ret", 1],
    ]
    assert candidates[-1]["coverage_promotion"] == "none"
    raw_forms = [
        item
        for item in recorder.risk_observations
        if item.get("event") == "ifu_predchecker_taken_jalr_form_observation"
    ]
    assert {
        tuple(form)
        for item in raw_forms
        for form in item["observed_taken_jalr_forms"]
    } == {
        tuple(form) for form in candidates[-1]["observed_correct_jalr_forms"]
    }
    assert all(item["eligible_for_bin973"] is True for item in raw_forms)

    for end_offset in range(16):
        _set_predchecker_request(
            dut,
            [
                {
                    "slot": 0,
                    "branch_type": 1,
                    "pred_taken": 1,
                    "end_offset": end_offset,
                }
            ],
        )
        sample_cfvec_coverage(recorder, env, cycle)
        cycle += 1

    assert recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_076")


def test_ifu_predchecker_v3_partial_jalr_form_is_diagnostic_not_hit(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_predchecker_request(
        dut,
        [{"slot": 0, "branch_type": 3, "ras_action": 0, "pred_taken": 1}],
    )

    sample_cfvec_coverage(recorder, env, 1)

    assert not recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_075")
    candidates = [
        item
        for item in recorder.risk_observations
        if item.get("event") == "ifu_predchecker_correct_jalr_form_candidate"
    ]
    assert len(candidates) == 1
    assert candidates[0]["observed_correct_jalr_forms"] == [["jalr", 0]]
    assert candidates[0]["taken_jalr_entries"][0]["fault"] is None
    assert candidates[0]["coverage_promotion"] == "none"


def test_ifu_predchecker_v3_taken_jalr_with_cofault_stays_diagnostic(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_predchecker_request(
        dut,
        [
            {"slot": 0, "branch_type": 2, "pred_taken": 0},
            {"slot": 1, "branch_type": 3, "ras_action": 0, "pred_taken": 1},
        ],
    )

    sample_cfvec_coverage(recorder, env, 1)

    assert not recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_075")
    raw_forms = [
        item
        for item in recorder.risk_observations
        if item.get("event") == "ifu_predchecker_taken_jalr_form_observation"
    ]
    assert raw_forms == [
        {
            "event": "ifu_predchecker_taken_jalr_form_observation",
            "cycle": 1,
            "observed_taken_jalr_forms": [["jalr", 0]],
            "same_request_faults": ["jal_not_taken"],
            "eligible_for_bin973": False,
            "coverage_promotion": "none",
        }
    ]


@pytest.mark.parametrize(
    ("branch_type", "pred_taken", "owner_leaf"),
    (
        (2, 0, "owner_leaf_078"),
        (3, 0, "owner_leaf_084"),
        (0, 1, "owner_leaf_087"),
    ),
)
def test_ifu_predchecker_v3_cross_block_bins_require_explicit_effective_owner(
    tmp_path, branch_type, pred_taken, owner_leaf
):
    recorder, env, dut, _memory = _make_recorder(tmp_path)

    _set_predchecker_request(
        dut,
        [
            {
                "slot": 15,
                "branch_type": branch_type,
                "pred_taken": pred_taken,
                "is_rvc": 0,
                "block_sel": 0,
                "is_cross_block_instr": 0,
                "end_offset": 16,
            }
        ],
    )
    sample_cfvec_coverage(recorder, env, 1)
    assert not recorder.key_hit("ifu_v3_boundary_owner_model", owner_leaf)

    _set_predchecker_request(
        dut,
        [
            {
                "slot": 15,
                "branch_type": branch_type,
                "pred_taken": pred_taken,
                "is_rvc": 0,
                "block_sel": 1,
                "is_cross_block_instr": 1,
                "end_offset": 0,
            }
        ],
    )
    sample_cfvec_coverage(recorder, env, 2)
    assert not recorder.key_hit("ifu_v3_boundary_owner_model", owner_leaf)

    _set_predchecker_request(
        dut,
        [
            {
                "slot": 15,
                "branch_type": branch_type,
                "pred_taken": pred_taken,
                "is_rvc": 0,
                "block_sel": 0,
                "is_cross_block_instr": 1,
                "end_offset": 0,
            }
        ],
    )
    sample_cfvec_coverage(recorder, env, 3)
    assert recorder.key_hit("ifu_v3_boundary_owner_model", owner_leaf)


def test_ifu_predchecker_v3_younger_cross_bin_requires_explicit_effective_owner(
    tmp_path,
):
    recorder, env, dut, _memory = _make_recorder(tmp_path)

    def sample_younger(
        cycle,
        *,
        block_sel,
        is_cross_block_instr,
        end_offset,
        pc_addr=0x4000000F,
    ):
        _set_predchecker_request(
            dut,
            [
                {"slot": 0, "branch_type": 2},
                {
                    "slot": 1,
                    "branch_type": 1,
                    "pred_taken": 1,
                    "is_rvc": 0,
                    "block_sel": block_sel,
                    "is_cross_block_instr": is_cross_block_instr,
                    "end_offset": end_offset,
                    "pc_addr": pc_addr,
                },
            ],
        )
        sample_cfvec_coverage(recorder, env, cycle)

    sample_younger(1, block_sel=0, is_cross_block_instr=0, end_offset=16)
    assert recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_079")
    assert not recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_080")

    sample_younger(2, block_sel=1, is_cross_block_instr=1, end_offset=0)
    assert not recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_080")

    sample_younger(
        3,
        block_sel=0,
        is_cross_block_instr=1,
        end_offset=0,
        pc_addr=0x4000000E,
    )
    assert not recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_080")

    sample_younger(4, block_sel=0, is_cross_block_instr=1, end_offset=0)
    assert recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_080")


@pytest.mark.parametrize("branch_halfword", (13, 15))
def test_jalr_priority_trace_matches_program_isa(branch_halfword):
    from tests.py.jiabowen.test_ifu_predchecker_jalr_priority_v3_dut import (
        _architectural_trace, _AUIPC_X6_ZERO, _JALR_X0_X6_60,
    )
    from tests.py.jiabowen.test_ifu_predchecker_v3_dut import (
        _BASE, _BRANCH_SAME_TARGET, _trained_block_end_loop,
    )

    program = bytearray(_trained_block_end_loop(branch_halfword, rvi_jal=branch_halfword != 15))
    for offset, instruction in ((4, _AUIPC_X6_ZERO), (8, _JALR_X0_X6_60)):
        program[offset:offset + 4] = instruction.to_bytes(4, "little")
    if branch_halfword == 15:
        program[30:34] = _BRANCH_SAME_TARGET.to_bytes(4, "little")
    pc, x6 = _BASE, None
    for entry in _architectural_trace(branch_halfword).entries:
        assert entry.pc == pc
        raw16 = int.from_bytes(program[pc - _BASE:pc - _BASE + 2], "little")
        size = 2 if raw16 & 3 != 3 else 4
        raw = int.from_bytes(program[pc - _BASE:pc - _BASE + size], "little")
        assert (entry.instr, entry.size) == (raw, size)
        instruction = expand_rvc(raw) if size == 2 else raw
        opcode = instruction & 0x7F
        next_pc = pc + size
        if opcode == 0x17:
            assert (instruction >> 7) & 31 == 6
            x6 = pc + (instruction & 0xFFFFF000)
        elif opcode == 0x67:
            assert (instruction >> 15) & 31 == 6 and x6 is not None
            immediate = instruction >> 20
            if immediate & 0x800:
                immediate -= 0x1000
            next_pc = (x6 + immediate) & ~1
        elif opcode == 0x6F:
            immediate = (((instruction >> 31) & 1) << 20
                         | ((instruction >> 12) & 255) << 12
                         | ((instruction >> 20) & 1) << 11
                         | ((instruction >> 21) & 1023) << 1)
            if immediate & (1 << 20):
                immediate -= 1 << 21
            next_pc = pc + immediate
        else:
            assert instruction == 0x13
        if opcode in (0x67, 0x6F):
            assert entry.taken and entry.target_pc == next_pc
        else:
            assert not entry.taken and entry.target_pc is None
        pc = next_pc


@pytest.mark.parametrize(
    "scenario",
    (
        "same_cycle",
        "stale",
        "reset",
        "backend_redirect",
        "bpu_s3_flush",
        "mainpipe_flush",
        "ifu_flush",
        "wrong_wrap_flag",
        "reversed_owners",
    ),
)
def test_native_compact_two_fetch_requires_current_ftq_handoff(tmp_path, scenario):
    recorder, _, dut, _ = _make_recorder(tmp_path)
    owners = ((0, 63), (1, 0))
    _set_ifu_output(
        dut,
        [
            (lane, 0x80000000 + 4 * lane, 0x00000013, 0, 1, *owner, 0)
            for lane, owner in enumerate(owners)
        ],
    )
    invalidating_signals = {
        "reset": "reset",
        "backend_redirect": "Frontend_top.io_backend_toFtq_redirect_valid",
        "bpu_s3_flush": "inner_icache.io_fromFtq_flushFromBpu_s3_valid",
        "mainpipe_flush": "Frontend_top.Frontend.inner_icache.mainPipe.s1_flush",
        "ifu_flush": _PREFIX + "s1_flush",
    }
    for signal in invalidating_signals.values():
        dut.set(signal, 0)
    dut.set(_PREFIX + "s2_valid_valid", 1)
    dut.set(_PREFIX + "s2_fetchBlock_1_valid", 1)
    dut.set("Frontend_top.Frontend._inner_ifu_io_toIBuffer_valid", 1)
    for block, (flag, value) in enumerate(owners):
        dut.set(_PREFIX + f"s2_fetchBlock_{block}_ftqIdx_flag", flag)
        dut.set(_PREFIX + f"s2_fetchBlock_{block}_ftqIdx_value", value)
    # The native FTQ evaluator also reads these fields through legacy aliases.
    for stem in (
        "io_toIBuffer_ready",
        "io_toIBuffer_bits_enqEnable",
        *(f"io_toIBuffer_bits_isRvc_{lane}" for lane in range(2)),
        *(f"io_toIBuffer_bits_ftqPtr_{lane}_{field}" for lane in range(2) for field in ("flag", "value")),
    ):
        setattr(dut, _PREFIX + "__Vtogcov__" + stem, getattr(dut, _PREFIX + stem))

    models = create_toffee_runtime(recorder, recorder.toffee_sink).cycle_models
    ftq = next(model for model in models if isinstance(model, TwoFetchToffeeCoverage))
    ifu = next(model for model in models if isinstance(model, IfuCfvecToffeeCoverage))
    recorder.begin_cycle_snapshot(1)
    ftq.on_cycle(1)
    assert ftq.expected_ibuffer_tags(1) == owners

    if scenario == "same_cycle":
        ifu.on_cycle(1)
    else:
        invalidating_signal = invalidating_signals.get(scenario)
        if invalidating_signal:
            dut.set(invalidating_signal, 1)
        if scenario == "wrong_wrap_flag":
            dut.set(_PREFIX + "io_toIBuffer_bits_ftqPtr_1_flag", 0)
        if scenario == "reversed_owners":
            for lane, (flag, value) in enumerate(reversed(owners)):
                dut.set(_PREFIX + f"io_toIBuffer_bits_ftqPtr_{lane}_flag", flag)
                dut.set(_PREFIX + f"io_toIBuffer_bits_ftqPtr_{lane}_value", value)

        recorder.begin_cycle_snapshot(2)
        if scenario != "stale":
            ftq.on_cycle(2)
        assert ftq.expected_ibuffer_tags(2) == ()
        ifu.on_cycle(2)

    counts = ifu.hit_counts()
    expected = int(scenario == "same_cycle")
    assert counts["ifu_cacheable_compact", "output_shape", "two_fetch_source_observed"] == expected
    assert counts["ifu_instr_compact_source", "source_mapping", "two_fetch_select_block"] == expected


def _setup_single_jal_predecode_case(dut, memory, instruction=0x000000EF):
    base = 0x80000000
    entry = (0, base, int(instruction), 0, 1, 0, 3, 0)
    memory.write32(base, entry[2])
    _set_ifu_output(dut, [entry])
    _set_aligned_slot(dut, 0, entry, block_sel=0, branch_type=2, rd=1)
    dut.set(_PREFIX + "s2_fetchBlock_0_valid", 1)
    dut.set(_PREFIX + "s2_fetchBlock_1_valid", 0)
    dut.set(_PREFIX + "s2_fetchBlock_0_ftqIdx_flag", 0)
    dut.set(_PREFIX + "s2_fetchBlock_0_ftqIdx_value", 3)


def test_ifu_cfi_offset_requires_current_s2_probe_and_exact_value(tmp_path):
    missing, missing_env, missing_dut, missing_memory = _make_recorder(
        tmp_path / "missing"
    )
    _setup_single_jal_predecode_case(missing_dut, missing_memory)
    missing_dut.set(
        _PREFIX + "predChecker.io_req_bits_jumpOffsetVec_0_addr", 0
    )
    sample_cfvec_coverage(missing, missing_env, 1)
    assert not missing.key_hit("ifu_predecode", "cfi_offset_correct")
    assert any(
        item.get("risk") == "ifu_predecode_cfi_offset_probe_missing"
        for item in missing.risk_observations
    )

    mismatch, mismatch_env, mismatch_dut, mismatch_memory = _make_recorder(
        tmp_path / "mismatch"
    )
    _setup_single_jal_predecode_case(mismatch_dut, mismatch_memory)
    mismatch_dut.set(_PREFIX + "s2_alignedJumpOffsetVec_0_addr", 1)
    sample_cfvec_coverage(mismatch, mismatch_env, 1)
    assert not mismatch.key_hit("ifu_predecode", "cfi_offset_correct")
    assert any(
        item.get("risk") == "ifu_predecode_cfi_offset_mismatch"
        for item in mismatch.risk_observations
    )

    correct, correct_env, correct_dut, correct_memory = _make_recorder(
        tmp_path / "correct"
    )
    _setup_single_jal_predecode_case(correct_dut, correct_memory)
    correct_dut.set(_PREFIX + "s2_alignedJumpOffsetVec_0_addr", 0)
    sample_cfvec_coverage(correct, correct_env, 1)
    assert correct.key_hit("ifu_predecode", "cfi_offset_correct")
    detail = correct.hit_detail(
        "ifu_predecode",
        "cfi_offset_correct",
        coverpoint="decode_coherence",
    )
    assert detail is not None
    assert detail["evidence"][-1]["signal_path"].endswith(
        "s2_alignedJumpOffsetVec_0_addr"
    )
    assert detail["evidence"][-1]["observed_byte_offset"] == 0

    negative, negative_env, negative_dut, negative_memory = _make_recorder(
        tmp_path / "negative"
    )
    _setup_single_jal_predecode_case(
        negative_dut, negative_memory, instruction=0xFFDFF06F
    )
    negative_dut.set(
        _PREFIX + "s2_alignedJumpOffsetVec_0_addr",
        (-2) & ((1 << 50) - 1),
    )
    sample_cfvec_coverage(negative, negative_env, 1)
    assert negative.key_hit("ifu_predecode", "cfi_offset_correct")
    negative_detail = negative.hit_detail(
        "ifu_predecode",
        "cfi_offset_correct",
        coverpoint="decode_coherence",
    )
    assert negative_detail is not None
    assert negative_detail["evidence"][-1]["decoded_byte_offset"] == -4
    assert negative_detail["evidence"][-1]["observed_byte_offset"] == -4


def _set_backend_checker_collision(dut, *, ahead=0):
    # Populate runtime probes before recorder path caching, then drive live state.
    _set_backend_checker_cleanup(dut)
    for stem in ("io_fromFtq_redirect_valid", "wbRedirect_valid", "io_toFtq_wbRedirect_valid",
                 "s0_flush", "s1_flush", "s2_flush"):
        dut.set(_PREFIX + stem, 1)
    for stem, value in {"ftqIdx_flag": 0, "ftqIdx_value": 5,
                        "ftqOffset": 1, "target": 0x80000200}.items():
        dut.set(_PREFIX + "io_toFtq_wbRedirect_bits_" + stem, value)
    for stem, value in {
        "backendRedirect_valid": 1, "aheadIdxMatch": ahead,
        "redirectReg_bits_target": 0x80000400,
        "resolveQueue_io_backendRedirectPtr_flag": 0,
        "resolveQueue_io_backendRedirectPtr_value": 1,
        "backendRedirect_bits_ftqOffset": 3,
        "redirect_1_valid": 1, "redirect_1_bits_ftqIdx_flag": 0,
        "redirect_1_bits_ftqIdx_value": 1, "redirect_1_bits_ftqOffset": 3,
        "io_toBpu_redirect_bits_target_addr": 0x40000200,
    }.items():
        dut.set(_FTQ_PREFIX + stem, value)
    dut.set("io_backend_toFtq_redirect_bits_target", 0x80000400)


def _set_backend_checker_cleanup(dut):
    for stem in ("io_fromFtq_redirect_valid", "wbRedirect_valid", "io_toFtq_wbRedirect_valid",
                 "s0_flush", "s1_flush", "s2_flush", "s1_valid", "s2_valid_valid",
                 "s0_prevEndIsHalfRvi", "s1_prevEndHalfRviInfo_valid",
                 "s1_prevEndHalfRviInfo_bits_data", "s1_prevEndHalfRviInfo_bits_pc_addr",
                 "s1_prevIBufEnqPtrDup_dup_0_value"):
        dut.set(_PREFIX + stem, 0)
    for stem in ("ifuRedirect_valid", "ifuResolve_valid", "backendRedirect_valid"):
        dut.set(_FTQ_PREFIX + stem, 0)


@pytest.mark.parametrize("reset_between", (False, True))
def test_backend_checker_priority_samples_inside_cfvec_recovery_guard(tmp_path, reset_between):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_backend_checker_collision(dut)
    dut.set("io_backend_toFtq_redirect_valid", 1)
    sample_cfvec_coverage(recorder, env, 10)
    assert recorder._ifu_redirect_skip_until_cycle == 11
    assert recorder._ifu_backend_checker_pending is not None
    if reset_between:
        recorder._clear_transient_sampling_state()
    _set_backend_checker_cleanup(dut)
    dut.set("io_backend_toFtq_redirect_valid", 0)
    sample_cfvec_coverage(recorder, env, 11)
    for group, leaf in (("ifu_v3_pipeline_owner_model", "owner_leaf_051"),
                        ("ifu_v3_boundary_owner_model", "owner_leaf_097")):
        assert recorder.key_hit(group, leaf) is (not reset_between)
    assert recorder._ifu_last_cfvec is None


def test_backend_checker_arbitration_generated_signal_contract():
    root = Path(__file__).resolve().parents[7]
    names = {line[len("  - name: "):].strip() for line in
             (root / "build-frontend/pylib-verilator/Frontend/Frontend_offset.yaml").read_text().splitlines()
             if line.startswith("  - name: ")}
    required = {_FTQ_PREFIX + stem for stem in (
        "backendRedirect_valid", "aheadIdxMatch", "redirectReg_bits_target",
        "resolveQueue_io_backendRedirectPtr_flag", "resolveQueue_io_backendRedirectPtr_value",
        "backendRedirect_bits_ftqOffset", "redirect_1_valid", "redirect_1_bits_ftqIdx_flag",
        "redirect_1_bits_ftqIdx_value", "redirect_1_bits_ftqOffset",
        "ifuRedirect_valid", "ifuResolve_valid",
    )}
    required.add("Frontend_top.Frontend._inner_ftq_io_toBpu_redirect_bits_target_addr")
    assert required <= names, sorted(required - names)


def test_second_block_suppression_requires_preclip_block_one_witness(tmp_path):
    recorder, env, dut, memory = _make_recorder(tmp_path)
    base = 0x80000000
    first_entries = [
        (0, base, 0x00000013, 0, 1, 0, 3, 0),
        (1, base + 4, 0x00000013, 0, 3, 0, 3, 0),
    ]
    for entry in first_entries:
        memory.write32(entry[1], entry[2])
    _set_ifu_output(dut, first_entries)
    for slot, entry in enumerate(first_entries):
        _set_aligned_slot(dut, slot, entry, block_sel=0, branch_type=0)
    dut.set(_PREFIX + "s2_alignedInstrVec_2_valid", 0)
    dut.set(_PREFIX + "s2_alignedInstrVec_2_blockSel", 0)
    dut.set(_PREFIX + "s2_fetchBlock_0_valid", 1)
    dut.set(_PREFIX + "s2_fetchBlock_1_valid", 1)

    sample_cfvec_coverage(recorder, env, 1)
    assert not recorder.key_hit("ifu_data_slice", "second_block_suppressed")
    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_014")
    assert not recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_063")
    assert any(
        item.get("event") == "ifu_second_block_preclip_witness_absent"
        for item in recorder.risk_observations
    )

    suppressed_entry = (2, base + 0x40, 0x00000013, 0, 1, 0, 4, 0)
    _set_aligned_slot(dut, 2, suppressed_entry, block_sel=1, branch_type=0)
    sample_cfvec_coverage(recorder, env, 2)

    assert recorder.key_hit("ifu_data_slice", "second_block_suppressed")
    assert recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_014")
    assert recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_063")
    detail = recorder.hit_detail_by_bin_id("BIN-874")
    assert detail is not None
    preclip_evidence = [
        item for item in detail["evidence"] if "preclip_second_block_slots" in item
    ]
    assert preclip_evidence[-1]["preclip_second_block_slots"] == [2]
    assert preclip_evidence[-1]["preclip_signal_paths"]["2"] == {
        "valid": _PREFIX + "s2_alignedInstrVec_2_valid",
        "block_sel": _PREFIX + "s2_alignedInstrVec_2_blockSel",
    }


def test_second_block_suppression_fails_closed_when_block_owner_probe_is_missing(
    tmp_path,
):
    recorder, env, dut, memory = _make_recorder(tmp_path)
    base = 0x80000000
    first_entries = [
        (0, base, 0x00000013, 0, 1, 0, 3, 0),
        (1, base + 4, 0x00000013, 0, 3, 0, 3, 0),
    ]
    for entry in first_entries:
        memory.write32(entry[1], entry[2])
    _set_ifu_output(dut, first_entries)
    for slot, entry in enumerate(first_entries):
        _set_aligned_slot(dut, slot, entry, block_sel=0, branch_type=0)
    suppressed_entry = (2, base + 0x40, 0x00000013, 0, 1, 0, 4, 0)
    _set_aligned_slot(dut, 2, suppressed_entry, block_sel=1, branch_type=0)
    delattr(dut, _PREFIX + "s2_alignedInstrVec_2_blockSel")
    dut.set(_PREFIX + "s2_fetchBlock_0_valid", 1)
    dut.set(_PREFIX + "s2_fetchBlock_1_valid", 1)

    sample_cfvec_coverage(recorder, env, 1)

    assert not recorder.key_hit("ifu_data_slice", "second_block_suppressed")
    assert not recorder.key_hit("ifu_v3_pipeline_owner_model", "owner_leaf_014")
    assert not recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_063")
    assert any(
        item.get("event") == "ifu_second_block_preclip_probe_unobservable"
        and "s2_alignedInstrVec_2_blockSel" in item.get("missing", [])
        for item in recorder.risk_observations
    )


def _set_invalid_taken_exception_s1(
    dut,
    *,
    instr_count=1,
    exception_type=3,
    ftq_flag=1,
    ftq_value=7,
    start_pc=0x80000000,
):
    _set_ibuffer_state(dut)
    dut.set(_PREFIX + "s2_valid_valid", 0)
    dut.set(_PREFIX + "s2_flush", 0)
    dut.set(_PREFIX + "s2_useUncacheFetch", 0)
    dut.set(_PREFIX + "s2_fetchBlock_0_ftqIdx_flag", 0)
    dut.set(_PREFIX + "s2_fetchBlock_0_ftqIdx_value", 0)
    dut.set(_PREFIX + "s2_icacheMeta_0_exception_value", 0)
    dut.set(_PREFIX + "s2_instrCount", 0)
    dut.set(_PREFIX + "io_toIBuffer_valid", 0)
    dut.set(_PREFIX + "io_toIBuffer_ready", 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_enqEnable", 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_valid", 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_exceptionType_value", 0)
    dut.set(_PREFIX + "s2_alignedInstrPcVec_0_addr", 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_foldpc_0", 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_ftqPtr_0_flag", 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_ftqPtr_0_value", 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_exceptionMask", 0)
    dut.set(_PREFIX + "s1_valid", 1)
    dut.set(_PREFIX + "s1_fire", 1)
    dut.set(_PREFIX + "s1_invalidTaken_0", 1)
    dut.set(_PREFIX + "s1_icacheMeta_0_exception_value", exception_type)
    dut.set(_PREFIX + "s1_instrCount", instr_count)
    dut.set(_PREFIX + "s1_flush", 0)
    dut.set(_PREFIX + "s1_fetchBlock_0_ftqIdx_flag", ftq_flag)
    dut.set(_PREFIX + "s1_fetchBlock_0_ftqIdx_value", ftq_value)
    dut.set(_PREFIX + "s1_fetchBlock_0_startVAddr_addr", start_pc >> 1)
    dut.set(_PREFIX + "s1_prevEndHalfRviInfo_valid", 0)
    dut.set(_PREFIX + "s1_prevEndHalfRviInfo_bits_pc_addr", 0)


def _set_ibuffer_state(
    dut,
    *,
    num_valid=3,
    enq_pointer=(0, 11),
    deq_pointer=(0, 8),
    head_valid=1,
    head_pc=0x7FFFFFE0,
    head_ftq=(0, 6),
    head_offset=3,
    head_instr=0x00000013,
    flush=0,
    backend_can_accept=0,
):
    dut.set(_IBUFFER_PREFIX + "numValid", num_valid)
    dut.set(_IBUFFER_PREFIX + "enqPtrDup_0_flag", enq_pointer[0])
    dut.set(_IBUFFER_PREFIX + "enqPtrDup_0_value", enq_pointer[1])
    dut.set(_IBUFFER_PREFIX + "deqPtrVec_0_flag", deq_pointer[0])
    dut.set(_IBUFFER_PREFIX + "deqPtrVec_0_value", deq_pointer[1])
    dut.set(_IBUFFER_PREFIX + "outputEntries_0_valid", head_valid)
    dut.set(_IBUFFER_PREFIX + "outputEntries_0_bits_foldpc", fold_pc(head_pc))
    dut.set(_IBUFFER_PREFIX + "outputEntries_0_bits_ftqPtr_flag", head_ftq[0])
    dut.set(_IBUFFER_PREFIX + "outputEntries_0_bits_ftqPtr_value", head_ftq[1])
    dut.set(_IBUFFER_PREFIX + "outputEntries_0_bits_instrEndOffset", head_offset)
    dut.set(_IBUFFER_PREFIX + "outputEntries_0_bits_inst", head_instr)
    dut.set("Frontend_top.Frontend.inner_needFlush", flush)
    dut.set("Frontend_top.io_backend_toIBuf_decodeCanAccept", backend_can_accept)


def _set_invalid_taken_exception_s2(
    dut,
    *,
    entries,
    exception_type=3,
    ftq_flag=1,
    ftq_value=7,
):
    _set_ifu_output(
        dut,
        entries,
        exception_type=exception_type,
        instr_count=len(entries),
    )
    dut.set(_PREFIX + "s1_valid", 0)
    dut.set(_PREFIX + "s2_valid_valid", 1)
    dut.set(_PREFIX + "s2_flush", 0)
    dut.set(_PREFIX + "s2_useUncacheFetch", 0)
    dut.set(_PREFIX + "s2_fetchBlock_0_ftqIdx_flag", ftq_flag)
    dut.set(_PREFIX + "s2_fetchBlock_0_ftqIdx_value", ftq_value)
    dut.set(_PREFIX + "s2_icacheMeta_0_exception_value", exception_type)


def test_invalid_taken_fetch_exception_requires_same_transaction_delivery(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_invalid_taken_exception_s1(dut, exception_type=0)

    sample_cfvec_coverage(recorder, env, 1)
    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")

    _set_invalid_taken_exception_s1(dut)
    sample_cfvec_coverage(recorder, env, 2)
    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")

    entry = (0, 0x80000000, 0x00000013, 0, 1, 1, 7, 1)
    _set_invalid_taken_exception_s2(dut, entries=[entry])
    sample_cfvec_coverage(recorder, env, 3)
    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")

    _set_ibuffer_state(dut, num_valid=4, enq_pointer=(0, 12))
    sample_cfvec_coverage(recorder, env, 4)

    assert recorder.key_hit("ifu_invalid_taken_exception", "observed")
    detail = recorder.hit_detail(
        "ifu_invalid_taken_exception",
        "observed",
        coverpoint="stimulus_cross",
    )
    assert detail is not None
    assert detail["evidence"][-1]["old_unconsumed_entry_preserved"]
    assert detail["evidence"][-1]["ibuffer_pointer_update_correct"]


def test_invalid_taken_fetch_exception_rejects_bad_count_and_younger_delivery(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_invalid_taken_exception_s1(dut, instr_count=4)
    sample_cfvec_coverage(recorder, env, 1)

    entry = (0, 0x80000000, 0x00000013, 0, 1, 1, 7, 1)
    _set_invalid_taken_exception_s2(dut, entries=[entry])
    sample_cfvec_coverage(recorder, env, 2)
    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")
    assert any(
        item.get("risk") == "ifu_invalid_taken_exception_not_truncated_in_s1"
        for item in recorder.risk_observations
    )

    _set_invalid_taken_exception_s1(dut)
    sample_cfvec_coverage(recorder, env, 3)
    younger = (1, 0x80000004, 0x00000013, 0, 3, 1, 7, 0)
    _set_invalid_taken_exception_s2(dut, entries=[entry, younger])
    sample_cfvec_coverage(recorder, env, 4)

    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")
    assert any(
        item.get("risk") == "ifu_invalid_taken_exception_checkpoint_failed"
        for item in recorder.risk_observations
    )


def test_invalid_taken_fetch_exception_survives_backpressure_until_fire(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_invalid_taken_exception_s1(dut)
    sample_cfvec_coverage(recorder, env, 1)

    entry = (0, 0x80000000, 0x00000013, 0, 1, 1, 7, 1)
    _set_invalid_taken_exception_s2(dut, entries=[entry])
    dut.set(_PREFIX + "io_toIBuffer_ready", 0)
    sample_cfvec_coverage(recorder, env, 2)
    sample_cfvec_coverage(recorder, env, 3)

    pending = recorder._ifu_invalid_taken_exception_pending
    assert pending is not None
    assert pending["held_cycles"] == 2
    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")
    assert not any(
        item.get("risk") == "ifu_invalid_taken_exception_checkpoint_failed"
        for item in recorder.risk_observations
    )

    dut.set(_PREFIX + "io_toIBuffer_ready", 1)
    sample_cfvec_coverage(recorder, env, 4)
    assert recorder._ifu_invalid_taken_exception_pending["phase"] == "await_ibuffer_post"

    _set_ibuffer_state(dut, num_valid=4, enq_pointer=(0, 12))
    sample_cfvec_coverage(recorder, env, 5)
    assert recorder.key_hit("ifu_invalid_taken_exception", "observed")


def test_invalid_taken_fetch_exception_does_not_replace_pending_transaction(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    # This test asserts a globally empty risk list; provide the unrelated
    # trigger config so its intentionally incomplete FakeDut is not a gap.
    for slot in range(4):
        _set_frontend_trigger_config(dut, slot)
    _set_invalid_taken_exception_s1(dut, ftq_value=7)
    sample_cfvec_coverage(recorder, env, 1)

    _set_invalid_taken_exception_s1(dut, ftq_value=9)
    _set_ibuffer_state(
        dut,
        num_valid=0,
        enq_pointer=(0, 8),
        deq_pointer=(0, 8),
        head_valid=0,
    )
    sample_cfvec_coverage(recorder, env, 2)

    pending = recorder._ifu_invalid_taken_exception_pending
    assert pending is not None
    assert pending["s1_cycle"] == 1
    assert pending["ftq_identity"] == (1, 7)
    assert not recorder.risk_observations


def test_invalid_taken_fetch_exception_rejects_stale_identity_and_timeout(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_invalid_taken_exception_s1(dut)
    sample_cfvec_coverage(recorder, env, 1)

    entry = (0, 0x80000000, 0x00000013, 0, 1, 1, 8, 1)
    _set_invalid_taken_exception_s2(dut, entries=[entry], ftq_value=8)
    sample_cfvec_coverage(recorder, env, 2)
    assert recorder._ifu_invalid_taken_exception_pending is None
    assert any(
        item.get("risk") == "ifu_invalid_taken_exception_s2_identity_mismatch"
        for item in recorder.risk_observations
    )

    timeout_recorder, timeout_env, timeout_dut, _memory = _make_recorder(
        tmp_path / "timeout"
    )
    _set_invalid_taken_exception_s1(timeout_dut)
    sample_cfvec_coverage(timeout_recorder, timeout_env, 10)
    timeout_dut.set(_PREFIX + "s1_valid", 0)
    timeout_dut.set(_PREFIX + "s2_valid_valid", 0)
    for cycle in range(11, 28):
        sample_cfvec_coverage(timeout_recorder, timeout_env, cycle)
    assert timeout_recorder._ifu_invalid_taken_exception_pending is None
    assert any(
        item.get("risk") == "ifu_invalid_taken_exception_s2_timeout"
        for item in timeout_recorder.risk_observations
    )


def test_invalid_taken_fetch_exception_rejects_ibuffer_pointer_mismatch(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_invalid_taken_exception_s1(dut)
    sample_cfvec_coverage(recorder, env, 1)

    entry = (0, 0x80000000, 0x00000013, 0, 1, 1, 7, 1)
    _set_invalid_taken_exception_s2(dut, entries=[entry])
    sample_cfvec_coverage(recorder, env, 2)
    _set_ibuffer_state(dut, num_valid=3, enq_pointer=(0, 11))
    sample_cfvec_coverage(recorder, env, 3)

    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")
    assert any(
        item.get("risk") == "ifu_invalid_taken_exception_checkpoint_failed"
        and not item.get("ibuffer_pointer_update_correct", True)
        for item in recorder.risk_observations
    )


@pytest.mark.parametrize("probe", ["io_toIBuffer_bits_foldpc_0", "s2_alignedInstrPcVec_0_addr"])
@pytest.mark.parametrize("missing", [False, True])
def test_invalid_taken_fetch_exception_rejects_unverified_pc(tmp_path, probe, missing):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_invalid_taken_exception_s1(dut)
    sample_cfvec_coverage(recorder, env, 1)
    _set_invalid_taken_exception_s2(dut, entries=[(0, 0x80000000, 0x13, 0, 1, 1, 7, 1)])
    if missing:
        delattr(dut, _PREFIX + probe)
        recorder._dut_signal_cache.pop(_PREFIX + probe, None)
    else:
        dut.set(_PREFIX + probe, 17)
    sample_cfvec_coverage(recorder, env, 2)
    _set_ibuffer_state(dut, num_valid=4, enq_pointer=(0, 12))
    sample_cfvec_coverage(recorder, env, 3)
    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")
    assert any(item.get("risk") == "ifu_invalid_taken_exception_checkpoint_failed"
               and not item.get("foldpc_matches_pc", True) for item in recorder.risk_observations)


@pytest.mark.parametrize("field", ["foldpc", "ftqPtr_flag", "ftqPtr_value", "instrEndOffset", "inst"])
def test_invalid_taken_fetch_exception_rejects_changed_old_head(tmp_path, field):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_invalid_taken_exception_s1(dut)
    sample_cfvec_coverage(recorder, env, 1)
    _set_invalid_taken_exception_s2(dut, entries=[(0, 0x80000000, 0x13, 0, 1, 1, 7, 1)])
    sample_cfvec_coverage(recorder, env, 2)
    _set_ibuffer_state(dut, num_valid=4, enq_pointer=(0, 12))
    dut.set(_IBUFFER_PREFIX + "outputEntries_0_bits_" + field, 17)
    sample_cfvec_coverage(recorder, env, 3)
    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")
    assert any(item.get("risk") == "ifu_invalid_taken_exception_checkpoint_failed"
               and not item.get("old_unconsumed_entry_preserved", True) for item in recorder.risk_observations)


def test_invalid_taken_fetch_exception_does_not_default_missing_old_head_pc(tmp_path):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    _set_invalid_taken_exception_s1(dut)
    delattr(dut, _IBUFFER_PREFIX + "outputEntries_0_bits_foldpc")
    sample_cfvec_coverage(recorder, env, 1)
    assert recorder._ifu_invalid_taken_exception_pending is None
    assert not recorder.key_hit("ifu_invalid_taken_exception", "observed")
    assert recorder.risk_observations


def _set_frontend_trigger_config(
    dut,
    slot,
    *,
    match_type=0,
    select=0,
    timing=0,
    action=0,
    chain=0,
    tdata2=0,
):
    values = {
        "matchType": match_type,
        "select": select,
        "timing": timing,
        "action": action,
        "chain": chain,
        "tdata2": tdata2,
    }
    for field, value in values.items():
        dut.set(_TRIGGER_PREFIX + f"tdataVec_{slot}_{field}", value)
    return values


def _set_frontend_trigger_lane(
    dut,
    *,
    pc,
    hits,
    can_fire,
    triggered=15,
    valid=True,
):
    dut.set(_PREFIX + "s2_valid_valid", int(valid))
    dut.set(_PREFIX + "s2_flush", 0)
    dut.set(_PREFIX + "s2_alignedInstrValid", 1 if valid else 0)
    dut.set(_PREFIX + "s2_alignedInstrPcVec_0_addr", int(pc) >> 1)
    dut.set(_PREFIX + "io_toIBuffer_bits_pc_0_addr", int(pc) >> 1)
    dut.set(_PREFIX + "io_toIBuffer_bits_foldpc_0", fold_pc(pc))
    # Keep a complete registered S2 transaction available to the trigger
    # producer; trigger-only tests still use the same deterministic payload.
    dut.set(_PREFIX + "s2_alignedInstrVec_0_data", 0x0001)
    dut.set(_PREFIX + "s2_alignedInstrVec_0_isRvc", 1)
    dut.set(_PREFIX + "s2_alignedInstrVec_0_isPredTaken", 0)
    dut.set(_PREFIX + "s2_alignedInstrVec_0_invalidTaken", 0)
    dut.set(_PREFIX + "s2_alignedInstrVec_0_blockSel", 0)
    dut.set(_PREFIX + "s2_alignedInstrVec_0_endOffset", 0)
    dut.set(_PREFIX + "s2_alignedInstrVec_0_isCrossBlockInstr", 0)
    dut.set(_PREFIX + "s2_alignedPdInfoVec_0_isRVC", 1)
    dut.set(_PREFIX + "s2_alignedPdInfoVec_0_brAttribute_branchType", 0)
    dut.set(_PREFIX + "s2_alignedPdInfoVec_0_brAttribute_rasAction", 0)
    dut.set(_PREFIX + "s2_alignedJumpOffsetVec_0_addr", 0)
    dut.set(_PREFIX + "s2_expandedInstrDataVec_0", 0x0001)
    dut.set(_PREFIX + "io_toIBuffer_bits_exceptionMask", 0)
    for slot in range(4):
        dut.set(_TRIGGER_PREFIX + f"triggerHitVec_0_{slot}", hits[slot])
        dut.set(_TRIGGER_PREFIX + f"triggerCanFireVec_{slot}", can_fire[slot])
    dut.set(_PREFIX + "io_toIBuffer_valid", int(valid))
    dut.set(_PREFIX + "io_toIBuffer_ready", 1)
    dut.set(_PREFIX + "io_toIBuffer_bits_enqEnable", 1 if valid else 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_triggered_0", triggered)


@pytest.fixture(params=[True, False], ids=["timing-readable", "timing-absent"])
def trigger_timing_readable(request, monkeypatch):
    if not request.param:
        original_set = _FakeDut.set

        def set_without_timing(self, name, value):
            if not name.endswith("_timing"):
                original_set(self, name, value)

        monkeypatch.setattr(_FakeDut, "set", set_without_timing)
    return request.param


@pytest.mark.parametrize("corrupt", ["ftq", "pc", "foldpc"])
def test_frontend_trigger_sampler_requires_held_pc_ftq_identity_at_redirect_flush(
    tmp_path, trigger_timing_readable, corrupt,
):
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    target = 0x80000100
    for slot in range(4):
        _set_frontend_trigger_config(dut, slot)
        dut.set(_TRIGGER_PREFIX + f"triggerEnableVec_{slot}", int(slot == 0))
    _set_frontend_trigger_config(dut, 0, tdata2=target)
    dut.set(_PREFIX + "io_frontendTrigger_tUpdate_valid", 0)
    dut.set(_PREFIX + "io_frontendTrigger_debugMode", 0)
    dut.set(_PREFIX + "io_frontendTrigger_triggerCanRaiseBpExp", 1)
    dut.set(_PREFIX + "io_fromFtq_redirect_valid", 0)
    _set_frontend_trigger_lane(
        dut,
        pc=target,
        hits=(1, 0, 0, 0),
        can_fire=(1, 0, 0, 0),
        triggered=0,
    )
    dut.set(_PREFIX + "io_toIBuffer_ready", 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_ftqPtr_0_flag", 0)
    dut.set(_PREFIX + "io_toIBuffer_bits_ftqPtr_0_value", 7)
    _sample_frontend_trigger(recorder, dut, 1)

    dut.set(_PREFIX + "io_fromFtq_redirect_valid", 1)
    dut.set(_PREFIX + "s2_flush", 1)
    dut.set(_PREFIX + "io_toIBuffer_valid", 0)
    broken_stem, wrong_value, right_value = {
        "ftq": ("io_toIBuffer_bits_ftqPtr_0_value", 8, 7),
        "pc": ("s2_alignedInstrPcVec_0_addr", (target + 2) >> 1, target >> 1),
        "foldpc": ("io_toIBuffer_bits_foldpc_0", fold_pc(target) ^ 1, fold_pc(target)),
    }[corrupt]
    dut.set(_PREFIX + broken_stem, wrong_value)
    _sample_frontend_trigger(recorder, dut, 2)
    assert not recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_105")

    dut.set(_PREFIX + "io_fromFtq_redirect_valid", 0)
    dut.set(_PREFIX + "s2_flush", 0)
    dut.set(_PREFIX + "io_toIBuffer_valid", 1)
    dut.set(_PREFIX + "io_toIBuffer_bits_ftqPtr_0_value", 7)
    dut.set(_PREFIX + broken_stem, right_value)
    _sample_frontend_trigger(recorder, dut, 3)

    dut.set(_PREFIX + "io_fromFtq_redirect_valid", 1)
    dut.set(_PREFIX + "s2_flush", 1)
    dut.set(_PREFIX + "io_toIBuffer_valid", 0)
    recorder._ifu_redirect_skip_until_cycle = 5
    sample_cfvec_coverage(recorder, env, 4)
    assert recorder.key_hit("ifu_v3_boundary_owner_model", "owner_leaf_105")


def test_ifu_compact_sampler_signals_are_present_in_generated_contract():
    root = Path(__file__).resolve().parents[7]
    offset = root / "build-frontend/pylib-verilator/Frontend/Frontend_offset.yaml"
    from env.funcov.registry import decode_signal_inventory_name
    names = {
        decode_signal_inventory_name(line[len("  - name: ") :])
        for line in offset.read_text(encoding="utf-8").splitlines()
        if line.startswith("  - name: ")
    }
    required = {
        _PREFIX + "io_toIBuffer_ready",
        _PREFIX + "io_toIBuffer_valid",
        _PREFIX + "io_toIBuffer_bits_enqEnable",
        _PREFIX + "io_toIBuffer_bits_valid",
        _PREFIX + "io_toIBuffer_bits_foldpc_0",
        _PREFIX + "io_toIBuffer_bits_instrs_0",
        _PREFIX + "io_toIBuffer_bits_isRvc_0",
        _PREFIX + "io_toIBuffer_bits_instrEndOffset_0_offset",
        _PREFIX + "io_toIBuffer_bits_instrEndOffset_0_predTaken",
        "Frontend_top.Frontend.inner_ifu.predChecker.fixedTakenVec_0",
        # Ifu.scala output is optimized away; all native expression parents remain required.
        "Frontend_top.Frontend.inner_ifu.io_toIBuffer_bits_enqEnable_0",
        "Frontend_top.Frontend.inner_ifu.select_0",
        "Frontend_top.Frontend.inner_ifu.select_1",
        _PREFIX + "io_toIBuffer_bits_exceptionType_value",
        _PREFIX + "io_toIBuffer_bits_exceptionMask",
        _PREFIX + "io_toIBuffer_bits_ftqPtr_0_flag",
        _PREFIX + "io_toIBuffer_bits_ftqPtr_0_value",
        _PREFIX + "s1_valid",
        _PREFIX + "s1_invalidTaken_0",
        _PREFIX + "s1_icacheMeta_0_exception_value",
        _PREFIX + "s1_instrCount",
        _PREFIX + "s1_fetchBlock_0_ftqIdx_flag",
        _PREFIX + "s1_fetchBlock_0_ftqIdx_value",
        _PREFIX + "s1_fetchBlock_0_startVAddr_addr",
        _PREFIX + "s1_fire",
        _PREFIX + "s1_flush",
        _PREFIX + "s1_useUncacheFetch",
        _PREFIX + "s1_icacheMetaIn_0_pmpMmio",
        _PREFIX + "s1_icacheMetaIn_0_itlbPbmt",
        _PREFIX + "s1_totalEndIsHalfRvi",
        _PREFIX + "s1_totalEndHalfRvi_bits_pc_addr",
        _PREFIX + "s1_totalEndHalfRvi_bits_data",
        _PREFIX + "s1_rawInstrValid",
        _PREFIX + "s1_totalRange",
        _PREFIX + "s1_firstRange",
        _PREFIX + "s1_mergedPredTakenMask",
        _PREFIX + "s1_fetchBlock_0_valid",
        _PREFIX + "s1_fetchBlock_1_valid",
        _PREFIX + "s1_fetchBlock_0_takenCfiOffset_valid",
        _PREFIX + "s1_fetchBlock_1_takenCfiOffset_valid",
        _PREFIX + "s1_firstEndIsHalfRvi",
        _PREFIX + "s2_prevIBufEnqPtr_value",
        _PREFIX + "s2_instrCount",
        _PREFIX + "s2_icacheMeta_0_exception_value",
        "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_flag",
        "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_value",
        _PREFIX + "s2_fire",
        _PREFIX + "s2_useUncacheFetch",
        _PREFIX + "s2_icacheMeta_0_pmpMmio",
        _PREFIX + "s2_icacheMeta_0_itlbPbmt",
        _PREFIX + "s2_flush",
        _PREFIX + "s2_alignShiftNum",
        _PREFIX + "s2_prevEndIsHalfRviInfo_valid",
        _PREFIX + "s2_prevEndIsHalfRviInfo_bits_pc_addr",
        _PREFIX + "s2_prevEndIsHalfRviInfo_bits_data",
        _PREFIX + "s2_fetchBlock_0_startVAddr_addr",
        _PREFIX + "wbRedirect_valid",
        _PREFIX + "wbFirstEndHalfRvi_valid",
        _PREFIX + "wbFirstEndHalfRvi_bits_pc_addr",
        _PREFIX + "wbFirstEndHalfRvi_bits_data",
        _PREFIX + "wbTotalEndHalfRvi_valid",
        _PREFIX + "wbTotalEndHalfRvi_bits_pc_addr",
        _PREFIX + "wbTotalEndHalfRvi_bits_data",
        _PREFIX + "wbAlignFetchBlock_0_ftqIdx_flag",
        _PREFIX + "wbAlignFetchBlock_0_ftqIdx_value",
        _PREFIX + "wbAlignFetchBlock_0_startVAddr_addr",
        _PREFIX + "wbAlignFetchBlock_1_ftqIdx_flag",
        _PREFIX + "wbAlignFetchBlock_1_ftqIdx_value",
        _PREFIX + "wbAlignFetchBlock_1_startVAddr_addr",
        _PREFIX + "uncacheRedirect_valid",
        _PREFIX + "io_fromFtq_redirect_valid",
        _PREFIX + "io_toFtq_wbRedirect_valid",
        _PREFIX + "io_toFtq_wbRedirect_bits_ftqIdx_flag",
        _PREFIX + "io_toFtq_wbRedirect_bits_ftqIdx_value",
        _PREFIX + "io_toFtq_wbRedirect_bits_ftqOffset",
        _PREFIX + "io_toFtq_wbRedirect_bits_pc",
        _PREFIX + "io_toFtq_wbRedirect_bits_target",
        _PREFIX + "io_toFtq_wbRedirect_bits_taken",
        _PREFIX + "io_toFtq_wbRedirect_bits_isRVC",
        _PREFIX + "io_toFtq_wbRedirect_bits_attribute_branchType",
        _PREFIX + "io_toFtq_wbRedirect_bits_attribute_rasAction",
        _PREFIX + "s0_flush",
        _PREFIX + "s2_flush",
        _PREFIX + "s0_prevEndIsHalfRvi",
        _PREFIX + "s1_prevEndHalfRviInfo_valid",
        _PREFIX + "s1_prevEndHalfRviInfo_bits_data",
        _PREFIX + "s1_prevEndHalfRviInfo_bits_pc_addr",
        _PREFIX + "s1_prevIBufEnqPtrDup_dup_0_value",
        _PREFIX + "s2_valid_valid",
        _PREFIX + "s2_alignedInstrValid",
        _PREFIX + "s2_alignedInstrVec_0_blockSel",
        _PREFIX + "s2_alignedInstrVec_0_isCrossBlockInstr",
        _PREFIX + "io_frontendTrigger_tUpdate_valid",
        _PREFIX + "io_frontendTrigger_tUpdate_bits_addr",
        _PREFIX + "io_frontendTrigger_debugMode",
        _PREFIX + "io_frontendTrigger_triggerCanRaiseBpExp",
        "Frontend_top.Frontend.inner_ifu.predChecker.invalidTakenNext",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_valid",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_invalidTaken",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_target_addr",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_taken",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_isRVC",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_attribute_branchType",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_attribute_rasAction",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_endOffset",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_blockSel",
        "Frontend_top.Frontend.inner_ifu.predChecker.io_resp_stage2Out_checkerRedirect_bits_isCrossBlockInstr",
        _FTQ_PREFIX + "ifuResolve_valid",
        _FTQ_PREFIX + "ifuResolve_bits_ftqIdx_value",
        _FTQ_PREFIX + "resolveQueue.io_bpuTrain_valid",
        _FTQ_PREFIX + "resolveQueue.io_bpuTrain_ready",
        _FTQ_PREFIX + "trainCache_valid",
        "Frontend_top.io_backend_fromIfu_gpAddrMem_wen",
        "Frontend_top.io_backend_fromIfu_gpAddrMem_waddr",
        "Frontend_top.io_backend_fromIfu_gpAddrMem_wdata_gpaddr",
        "Frontend_top.io_backend_fromIfu_gpAddrMem_wdata_isForVSnonLeafPTE",
        "Frontend_top.io_backend_toIBuf_decodeCanAccept",
        _IBUFFER_PREFIX + "numValid",
        _IBUFFER_PREFIX + "enqPtrDup_0_flag",
        _IBUFFER_PREFIX + "enqPtrDup_0_value",
        _IBUFFER_PREFIX + "deqPtrVec_0_flag",
        _IBUFFER_PREFIX + "deqPtrVec_0_value",
        _IBUFFER_PREFIX + "outputEntries_0_valid",
        _IBUFFER_PREFIX + "outputEntries_0_bits_foldpc",
        _IBUFFER_PREFIX + "outputEntries_0_bits_ftqPtr_flag",
        _IBUFFER_PREFIX + "outputEntries_0_bits_ftqPtr_value",
        _IBUFFER_PREFIX + "outputEntries_0_bits_instrEndOffset",
        _IBUFFER_PREFIX + "outputEntries_0_bits_inst",
        "Frontend_top.Frontend.inner_needFlush",
    }
    required |= {
        _FTQ_PREFIX + f"resolveQueue.io_bpuTrain_bits_branches_{index}_{field}"
        for index in range(8)
        for field in ("valid", "bits_cfiPosition", "bits_mispredict")
    }
    required |= {
        _PREFIX + f"io_frontendTrigger_tUpdate_bits_tdata_{field}"
        for field in ("matchType", "select", "action", "chain", "tdata2")
    }
    required |= {
        _TRIGGER_PREFIX + f"tdataVec_{slot}_{field}"
        for slot in range(4)
        # This checks only the emitted subset, not runtime sampler readiness:
        # the legacy sampler still requires timing and must visibly reject
        # this build until its per-feature contract has been reviewed/migrated.
        for field in ("matchType", "select", "action", "chain", "tdata2")
    }
    required |= {
        _TRIGGER_PREFIX + f"triggerEnableVec_{slot}" for slot in range(4)
    }
    required |= {
        _TRIGGER_PREFIX + f"triggerHitVec_{lane}_{slot}"
        for lane in range(36)
        for slot in range(3)
    }
    required |= {
        _TRIGGER_PREFIX
        + (f"triggerCanFireVec_{slot}" if lane == 0 else f"triggerCanFireVec_{lane}_{slot}")
        for lane in range(36)
        for slot in range(4)
    }
    required |= {
        _PREFIX + f"s2_alignedInstrPcVec_{lane}_addr" for lane in range(36)
    }
    required |= {
        _PREFIX + f"io_toIBuffer_bits_triggered_{lane}" for lane in range(36)
    }
    required |= {
        _FTQ_PREFIX + f"trainCache_bits_branches_{index}_valid"
        for index in range(8)
    }
    required |= {
        _PREFIX + f"s2_alignedJumpOffsetVec_{index}_addr"
        for index in range(35)
    }
    missing = {name for name in required
               if not ({name, name.removeprefix("Frontend_top.Frontend.")} & names)}
    assert not missing, {"missing_native_signals": sorted(missing)}


def test_frontend_trigger_timing_is_absent_from_signal_inventory():
    repo_root = Path(__file__).resolve().parents[7]
    names = {line[len("  - name: "):].strip() for line in
             (repo_root / "build-frontend/pylib-verilator/Frontend/Frontend_offset.yaml").read_text().splitlines()
             if line.startswith("  - name: ")}
    assert not any("frontend_trigger_tUpdate_bits_tdata_timing" in name
                   or "frontendTrigger_tUpdate_bits_tdata_timing" in name
                   or ("frontendTrigger." in name and name.endswith("_timing"))
                   for name in names)



def test_compact_internal_prefers_native_and_rejects_shadow_only(tmp_path):
    from env.funcov.py.ifu.compact_funcov import _read_ifu_internal_with_path
    recorder, env, dut, _memory = _make_recorder(tmp_path)
    stem = "s2_valid_valid"
    semantic = "Frontend_top.Frontend.inner_ifu." + stem
    shadow = "Frontend_top.Frontend.inner_ifu.__Vtogcov__" + stem
    dut.set(semantic, 1)
    setattr(dut, shadow, _Signal(0))
    assert _read_ifu_internal_with_path(recorder, dut, stem) == (1, semantic)
    delattr(dut, semantic)
    recorder._dut_signal_cache.clear()
    assert _read_ifu_internal_with_path(recorder, dut, stem) == (None, None)
