from env.funcov.py.ifu import mmio_nc_owner_funcov as owner
from env.funcov.runtime_context import decode_signal_inventory_name
from env.support import fold_pc


class _Recorder:
    def __init__(self, signals=None):
        self.signals = dict(signals or {})

    def _read_first_dut_signal(self, _dut, names):
        return next(
            (self.signals[name] for name in names if name in self.signals), None
        )


def _empty_snapshot():
    return owner._snapshot(_Recorder(), object())


def test_signal_inventory_name_decoder_handles_yaml_quoted_aliases():
    assert decode_signal_inventory_name(
        '"uncacheUnit.io_req_bits_isMmio"'
    ) == "uncacheUnit.io_req_bits_isMmio"
    assert decode_signal_inventory_name(
        "'uncacheUnit.io_req_bits_pbmt'"
    ) == "uncacheUnit.io_req_bits_pbmt"
    assert decode_signal_inventory_name(
        "Frontend_top.Frontend.inner_ifu.s2_valid"
    ) == "Frontend_top.Frontend.inner_ifu.s2_valid"


def test_ifu_readers_prefer_semantic_storage_over_toggle_shadow():
    semantic = "Frontend_top.Frontend.inner_ifu.s2_flush"
    shadow = "Frontend_top.Frontend.inner_ifu.__Vtogcov__s2_flush"

    recorder = _Recorder({semantic: 0, shadow: 1})
    assert owner._read_ifu(recorder, object(), "s2_flush") == 0

    recorder = _Recorder({shadow: 1})
    assert owner._read_ifu(recorder, object(), "s2_flush") == 1


def test_snapshot_reads_current_verilator_derived_aliases():
    recorder = _Recorder(
        {
            "uncacheUnit.io_req_ready": 1,
            "uncacheUnit.io_resp_valid": 1,
            "uncacheUnit.io_resp_bits_uncacheData": 0x1234,
            "uncacheUnit.io_ifuStall": 0,
            "uncacheUnit.io_toUncache_req_valid": 1,
            "uncacheUnit.uncachePAddr_addr": 0x2080,
            "uncacheUnit.io_emptyAfter": 1,
            "Frontend_top.Frontend.inner_ifu.uncacheUnit.uncacheFinish": 1,
            "Frontend_top.Frontend.inner_ifu.s2_uncacheData": 0xAABBCCDD,
            "Frontend_top.Frontend.inner_ifu.s2_alignShiftNum": 0,
            "Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_0_addr": 0x400,
            "Frontend_top.Frontend.inner_ifu.io_toIBuffer_bits_enqEnable": 1,
            "Frontend_top.Frontend.inner_ifu.io_toIBuffer_bits_foldpc_0": fold_pc(0x800),
            "Frontend_top.Frontend.inner_ifu.__Vtogcov__s2_flush": 1,
            "Frontend_top.Frontend.inner_ifu.__Vtogcov__wbRedirect_valid": 1,
            "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_ready": 1,
            "Frontend_top.Frontend.inner_ifu.io_toIBuffer_valid": 1,
            "Frontend_top.Frontend.inner_instrUncache.entries_0.state": owner._IDLE,
            "Frontend_top.Frontend.inner_ifu.uncacheUnit.__Vtogcov__io_resp_valid": 1,
            "Frontend_top.Frontend._inner_instrUncache_io_toIfu_resp_valid": 1,
            "Frontend_top.Frontend._inner_instrUncache_io_toIfu_resp_bits_data": 0x5678,
            "Frontend_top.Frontend._inner_instrUncache_io_toIfu_resp_bits_corrupt": 0,
            "Frontend_top.Frontend._inner_instrUncache_io_toIfu_resp_bits_denied": 1,
            "Frontend_top.Frontend._inner_instrUncache_io_toIfu_resp_bits_needResend": 0,
            "inner_ibuffer.io_empty": 1,
            "inner_icache.wayLookup.io_toMainPipe_valid": 1,
            "inner_icache.wayLookup.io_toMainPipe_bits_wayLookupInfo_0_bits_entry_waymask_0": 3,
            "inner_icache.wayLookup.io_toMainPipe_bits_wayLookupInfo_0_bits_entry_waymask_1": 0,
        }
    )

    snapshot = owner._snapshot(recorder, object())
    timing = owner.read_nc_timing_runtime_snapshot(recorder, object())

    assert snapshot["req_ready"] == 1
    assert snapshot["resp_valid"] == 1
    assert snapshot["resp_data"] == 0x1234
    assert snapshot["ifu_stall"] == 0
    assert snapshot["to_uncache_valid"] == 1
    assert snapshot["to_uncache_ready"] == 1
    assert snapshot["to_uncache_addr"] == 0x2080
    assert snapshot["empty_after"] == 1
    assert snapshot["finish"] == 1
    assert snapshot["s2_uncache_data"] == 0xAABBCCDD
    assert snapshot["s2_instr_pc"] == 0x400
    assert snapshot["to_foldpc"] == fold_pc(0x800)
    assert snapshot["ifu_flush"] == 1
    assert snapshot["checker_redirect"] == 1
    assert snapshot["to_valid"] == 1
    assert snapshot["to_ready"] == 1
    assert snapshot["instr_resp_valid"] == 1
    assert snapshot["instr_resp_data"] == 0x5678
    assert snapshot["instr_resp_corrupt"] == 0
    assert snapshot["instr_resp_denied"] == 1
    assert snapshot["instr_resp_need_resend"] == 0
    assert snapshot["ibuffer_empty"] == 1
    assert snapshot["waylookup_valid"] == 1
    assert snapshot["waymask_0"] == 3
    assert snapshot["waymask_1"] == 0
    assert timing["ifu_flush"] == 1
    assert timing["resp_valid"] == 1
    assert timing["instr_resp_valid"] == 1
    assert timing["to_valid"] == 1
    assert timing["to_ready"] == 1
    assert timing["checker_redirect"] == 1


def test_nc_pending_reconstructs_optimized_sv_wire_from_runtime_state():
    snapshot = _empty_snapshot()
    assert not owner.derive_nc_pending(snapshot, nc_active=False)

    snapshot.update(
        {
            "s2_valid": 1,
            "s2_req_uncache": 1,
            "s2_pmp_mmio": 0,
            "s2_pbmt": owner._PBMT_NC,
        }
    )
    assert owner.derive_nc_pending(snapshot, nc_active=False)

    snapshot.update(
        {
            "s2_valid": 0,
            "uncache_busy": 1,
            "uncache_state": owner._WAIT_RESP,
        }
    )
    assert owner.derive_nc_pending(snapshot, nc_active=False)

    snapshot.update({"uncache_busy": 0, "uncache_state": owner._IDLE})
    assert owner.derive_nc_pending(snapshot, nc_active=True)
