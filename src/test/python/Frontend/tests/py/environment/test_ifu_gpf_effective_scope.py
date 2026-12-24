"""GPF witness must belong to a valid accepted entry in this cycle, offline only."""
import pytest
from tests.py.jiabowen.test_ifu_compact_functional_coverage import _PREFIX, _make_recorder, _set_ifu_output


def _valid_gpf(dut, block=1, lane=0):
    _set_ifu_output(dut, [(lane, 0x80002000, 0x13, 0, 0, 0, 8, 1)],
                    exception_type=2, gp_addr_mem_wen=1, gp_addr_mem_waddr=8,
                    gp_addr=0x90602000, is_for_vs_nonleaf_pte=1)
    for i in range(2):
        for field, value in {"valid": 1, "ftqIdx_flag": 0, "ftqIdx_value": 8 if i == block else 7,
                             "startVAddr_addr": 0x80002000 >> 1}.items():
            dut.set(_PREFIX + f"s2_fetchBlock_{i}_{field}", value)
        for field, value in {"exception_value": 2 if i == block else 0,
                             "gpAddr_addr": 0x90602000 >> 1, "isForVSnonLeafPTE": 1,
                             "isBackendException": 0, "hasSatpFlush": 0}.items():
            dut.set(_PREFIX + f"s2_icacheMeta_{i}_{field}", value)
    dut.set(_PREFIX + f"s2_alignedInstrVec_{lane}_blockSel", block)
    dut.set(_PREFIX + f"s2_alignedInstrVec_{lane}_isCrossBlockInstr", 0)


@pytest.mark.parametrize("invalid", [None, "block-valid", "exception-mask", "ftq-flag"])
def test_gpf_diagnostic_uses_same_effective_scope(tmp_path, monkeypatch, invalid):
    from tests.py.jiabowen import test_ifu_exception_metadata_v3_dut as diagnostic
    hub, _env, dut, _ = _make_recorder(tmp_path)
    _valid_gpf(dut, 1)
    def read(stem):
        return int(getattr(dut, _PREFIX + stem).value)
    stems = (
        "io_toIBuffer_valid", "io_toIBuffer_ready", "io_toIBuffer_bits_valid",
        "io_toIBuffer_bits_enqEnable", "io_toIBuffer_bits_exceptionMask",
        "io_toIBuffer_bits_exceptionType_value", "s2_icacheMeta_0_exception_value",
        "s2_icacheMeta_1_exception_value", "s2_fetchBlock_1_valid",
        "s2_fetchBlock_1_ftqIdx_flag", "s2_fetchBlock_1_ftqIdx_value",
        "s2_fetchBlock_1_startVAddr_addr", "s2_icacheMeta_1_gpAddr_addr",
        "s2_icacheMeta_1_isForVSnonLeafPTE", "s2_alignedInstrVec_0_blockSel",
        "s2_alignedInstrVec_0_isCrossBlockInstr", "io_toIBuffer_bits_ftqPtr_0_flag",
        "io_toIBuffer_bits_ftqPtr_0_value",
    )
    record = {stem: read(stem) for stem in stems}
    va = diagnostic._VS_NONLEAF_GPF_VA
    expected_pte_gpa = diagnostic._VS_NONLEAF_GPF_TABLE_GPA + ((va >> 12) & 0x1FF) * 8
    record["gpaddr"] = {"wen": 1, "waddr": 8, "addr": expected_pte_gpa, "nonleaf": 1}
    record["s2_icacheMeta_1_gpAddr_addr"] = expected_pte_gpa >> 1
    record["s2_fetchBlock_1_startVAddr_addr"] = va >> 1
    if invalid == "block-valid":
        record["s2_fetchBlock_1_valid"] = 0
    elif invalid == "exception-mask":
        record["io_toIBuffer_bits_exceptionMask"] = 1 << 16
    elif invalid == "ftq-flag":
        record["io_toIBuffer_bits_ftqPtr_0_flag"] = 1
    monkeypatch.setattr(diagnostic, "_capture_metadata", lambda env: [record])
    monkeypatch.setattr(diagnostic.gstage, "run_gstage_provenance", lambda *args: None)
    saved = []
    monkeypatch.setattr(diagnostic, "_save_review", lambda *args: saved.append(args[-1]))
    if invalid:
        with pytest.raises(AssertionError, match="no accepted effective GPF metadata"):
            diagnostic.test_ifu_exception_metadata_vs_nonleaf_gpf_diagnostic(object())
        assert not saved
    else:
        diagnostic.test_ifu_exception_metadata_vs_nonleaf_gpf_diagnostic(object())
        assert saved == ["vs_nonleaf_gpf"]
        assert record["effective_gpf_scope"]["selected_block_valid"]
