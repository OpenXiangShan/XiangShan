"""Independent program and signal-contract checks for the NC canary."""

import pytest

from tests.py.jiabowen.test_ifu_nc_dual_suppression_v3_dut import (
    _BASE, _candidate_paths, _nc_loop_trace, _second_block_taken_loop,
    _dual_nc_candidate, _check_single_nc_response,
)


def test_nc_loop_trace_is_independent_and_matches_program():
    payload, trace = _second_block_taken_loop(), _nc_loop_trace(laps=2)
    assert len(trace.entries) == 120
    for i, entry in enumerate(trace.entries):
        offset = entry.pc - _BASE
        assert int.from_bytes(payload[offset:offset + entry.size], "little") == entry.instr
        assert entry.pc >> 12 == _BASE >> 12
        if i + 1 < len(trace.entries):
            assert trace.entries[i + 1].pc == (entry.target_pc if entry.taken else entry.pc + entry.size)


def test_nc_canary_signal_paths_do_not_invent_defaults():
    assert _candidate_paths(("top.mainPipe.foo",)) == ("top.mainPipe.foo",)
    assert _candidate_paths(("top.__Vtogcov__foo",)) == ("top.foo",)
    assert _candidate_paths(("Frontend_top.Frontend.inner_icache.mainPipe.foo",)) == (
        "Frontend_top.Frontend.inner_icache.mainPipe.foo", "inner_icache.mainPipe.foo")
    assert _candidate_paths(()) == ()


@pytest.mark.parametrize("missing", [None, "mainpipe_fire", "second_requested", "second_waylookup_valid",
                                    "first_mmio", "second_mmio"])
@pytest.mark.parametrize("value", [None, 0])
def test_dual_nc_requires_actual_ftq_second_request(missing, value):
    snapshot = dict.fromkeys(("mainpipe_fire", "second_requested", "second_waylookup_valid",
                              "first_mmio", "second_mmio"), 1)
    if missing:
        snapshot[missing] = value
    assert _dual_nc_candidate(snapshot) == (missing is None)


@pytest.mark.parametrize("wrong", [None, "valid0", "valid1", "pbmt", "pmp_mmio", "exception", "flag", "index", "start"])
def test_nc_response_must_be_single_and_keep_input_identity(wrong):
    request = dict(first_ftq_flag=0, first_ftq_value=27, first_start=0x40000030)
    response = dict(valid0=1, valid1=0, pbmt=1, pmp_mmio=0, exception=0, flag=0, index=27, start=0x40000030)
    if wrong:
        response[wrong] ^= 1
        with pytest.raises(AssertionError):
            _check_single_nc_response(request, response)
    else:
        _check_single_nc_response(request, response)
