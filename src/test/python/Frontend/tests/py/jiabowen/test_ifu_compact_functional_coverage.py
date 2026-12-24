from pathlib import Path
from types import SimpleNamespace

import pytest

from env.funcov.runtime_context import FrontendFuncovSampleHub, default_pilot_csv_path
from env.funcov.toffee_bridge import ToffeeCoverageSink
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
