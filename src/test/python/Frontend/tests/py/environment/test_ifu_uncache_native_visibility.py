"""Check instruction uncache response signal selection."""

from types import SimpleNamespace


from env.funcov.toffee_runtime import create_toffee_runtime
from tests.py.jiabowen.test_ifu_compact_functional_coverage import _make_recorder


_IFU = "Frontend_top.Frontend.inner_ifu."
_UNCACHE = "Frontend_top.Frontend.inner_ifu.uncacheUnit."
_INSTR = "Frontend_top.Frontend.inner_instrUncache."
_ENTRY = "Frontend_top.Frontend.inner_instrUncache.entries_0."
_FIELDS = {
    **{field: _UNCACHE + signal for field, signal in {
        "req_valid": "io_req_valid", "req_ready": "io_req_ready",
        "req_is_mmio": "io_req_bits_isMmio", "req_pbmt": "io_req_bits_pbmt",
    }.items()},
    **{field: _IFU + signal for field, signal in {
        "s2_ftq_flag": "s2_fetchBlock_0_ftqIdx_flag",
        "s2_ftq_value": "s2_fetchBlock_0_ftqIdx_value",
        "s2_instr_pc": "s2_alignedInstrPcVec_0_addr",
        "to_valid": "io_toIBuffer_valid", "to_ready": "io_toIBuffer_ready",
        "to_enq": "io_toIBuffer_bits_enqEnable",
        "to_ftq_flag": "io_toIBuffer_bits_ftqPtr_0_flag",
        "to_ftq_value": "io_toIBuffer_bits_ftqPtr_0_value",
        "to_foldpc": "io_toIBuffer_bits_foldpc_0",
        "to_exception": "io_toIBuffer_bits_exceptionType_value",
    }.items()},
    **{field: _ENTRY + signal for field, signal in {
        "entry_state": "state", "entry_req_addr": "reqReg_addr_addr",
        "entry_resending": "resending",
    }.items()},
    **{field: "auto_inner_instrUncache_client_out_" + signal for field, signal in {
        "tl_a_valid": "a_valid", "tl_a_ready": "a_ready", "tl_a_addr": "a_bits_address",
        "tl_d_valid": "d_valid", "tl_d_data": "d_bits_data",
        "tl_d_corrupt": "d_bits_corrupt", "tl_d_denied": "d_bits_denied",
    }.items()},
    **{field: _INSTR + signal for field, signal in {
        "instr_resp_valid": "io_toIfu_resp_valid", "instr_resp_data": "io_toIfu_resp_bits_data",
        "instr_resp_corrupt": "io_toIfu_resp_bits_corrupt",
        "instr_resp_denied": "io_toIfu_resp_bits_denied",
        "instr_resp_need_resend": "io_toIfu_resp_bits_needResend",
    }.items()},
    "backend_redirect": "Frontend_top.Frontend.inner_ftq.backendRedirect_valid",
}


def _runtime(tmp_path):
    hub, env, dut, _ = _make_recorder(tmp_path)
    runtime = create_toffee_runtime(hub, hub.toffee_sink)
    model = next(m for m in runtime.cycle_models if type(m).__name__ == "MmioNcOwnerToffeeCoverage")
    for path in _FIELDS.values():
        dut.set(path, 0)
    dut.set(_IFU + "s2_alignShiftNum", 0)
    for slot in range(36):
        dut.set(_IFU + f"io_toIBuffer_bits_isRvc_{slot}", 0)
    dut.set("reset", 1)
    hub.begin_cycle_snapshot(0)
    hub.on_cycle(0, env)
    model.on_cycle(0)
    return hub, env, dut, model


def test_instr_uncache_response_prefers_current_direct_short_alias(tmp_path):
    from env.funcov.py.ifu.mmio_nc_owner_funcov import _read_instr_uncache

    hub, _env, dut, _model = _runtime(tmp_path)
    short = "inner_instrUncache.io_toIfu_resp_bits_data"
    stale_toggle = "Frontend_top.Frontend.inner_instrUncache.__Vtogcov__io_toIfu_resp_bits_data"
    dut.set(short, 0x12340013)
    dut.set(stale_toggle, 0xFFFFFFFF)
    hub._dut_signal_cache.clear()
    hub._first_signal_candidate_cache.clear()
    hub.begin_cycle_snapshot(1)
    assert _read_instr_uncache(hub, dut, "io_toIfu_resp_bits_data") == 0x12340013


def test_instr_uncache_response_missing_remains_unknown(tmp_path):
    from env.funcov.py.ifu.mmio_nc_owner_funcov import _read_instr_uncache

    hub, _env, dut, _model = _runtime(tmp_path)
    delattr(dut, _INSTR + "io_toIfu_resp_bits_data")
    # Keep a stale toggle under its literal alias; _FakeDut.set() folds the
    # toggle spelling into the canonical name and would recreate the probe.
    stale_toggle = "Frontend_top.Frontend.inner_instrUncache.__Vtogcov__io_toIfu_resp_bits_data"
    setattr(dut, stale_toggle, SimpleNamespace(value=0xFFFFFFFF))
    hub._dut_signal_cache.clear()
    hub._first_signal_candidate_cache.clear()
    hub.begin_cycle_snapshot(1)
    assert _read_instr_uncache(hub, dut, "io_toIfu_resp_bits_data") is None
