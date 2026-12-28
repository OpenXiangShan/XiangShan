"""Offline positive/negative controls for the page-tail NC JALR (#7146)."""

from __future__ import annotations

import copy
from types import SimpleNamespace

import pytest

from tests.py.jiabowen import test_ifu_page_tail_jalr_7146_dut as jalr
from tests.py.jiabowen.test_ifu_page_tail_jalr_7146_dut import (
    _LOW_HALF,
    _P,
    _PA0,
    _PA1,
    _PA2,
    _PA3,
    _PAGE,
    _VA0,
    _VA2,
    _VA3,
    _analyze_7146,
    _classify_7146,
    _decode_program,
    _new_evidence,
    _observe_7146,
    _plan,
)


@pytest.fixture(params=["x3", "x1"])
def case(request):
    return request.param


def _s2(pc, pa, ftq):
    return dict(
        pc=pc, pa=pa, ftq=ftq, s2_valid=1, block_valid=1, flush=0, exception=0, uncached=1, pbmt=1, mmio=0
    )


def _response(raw, s2, cycle, data, assembled, *, need=0, prev=0, pc=_P, top=0):
    raw["inputs"].append(
        dict(
            **s2,
            cycle=cycle - 1,
            resp_valid=1,
            resp_need=need,
            data=data,
            denied=0,
            corrupt=0,
            uncache_pc=pc,
            ras_top=top,
        )
    )
    raw["responses"].append(
        dict(
            **s2,
            cycle=cycle,
            unit_valid=1,
            need_resend=need,
            uncache_need=need,
            data=data,
            unit_exception=0,
            uncache_pc=pc,
            assembled=assembled,
            prev_valid=prev,
        )
    )


def _redirect(raw, cycle, pc, ftq, target, branch, action, top):
    attrs = dict(branch_type=branch, ras_action=action, taken=0)
    raw["wbs"].append(dict(cycle=cycle, pc=pc, ftq=ftq, offset=0, target=pc + 2, is_rvc=0, **attrs))
    raw["ftq_ifu_redirects"].append(
        dict(cycle=cycle + 1, pc=pc, ftq=ftq, offset=0, target=target, is_rvc=0, **attrs)
    )
    for key in ("ftq_to_bpu_redirects", "bpu_redirects"):
        raw[key].append(dict(cycle=cycle + 1, cfi_pc=pc, target=target, **attrs))
    raw["ras_redirects"].append(dict(cycle=cycle + 1, action=action, cfi_pc=pc, top=top))


def _fixture(case, *, bug, shift=0):
    """Reconstruct the transaction rows of 78bb attempt-20261227-122859.

    The bug branch uses the two observed FSTs and their event JSON, including
    the differing wrong-page data and diagnostics. The healthy branch replaces
    the premature return with a neutral redirect and a real second-page fetch.
    """
    plan = _plan(case)
    x3 = case == "x3"
    need, delivery, last, f0 = (651, 670, 688, 3) if x3 else (644, 662, 679, 2)
    need, delivery, last = need + shift, delivery + shift, last + shift
    f1 = f0 + 1
    top, top_pa = (_VA0 + 8, _PA0 + 8) if x3 else (_VA3, _PA3)
    raw = _new_evidence()
    raw.update(case=case, missing_probes=[], step_error=None, monitor_errors=[], env_errors=[])
    raw["request_addrs"] = [_PA0, _PA0] + ([_PA0 + 8, _PA0 + 16] if x3 else [_PA2 + 0xFF8])
    raw["request_addrs"].append(_PA0 + 0xFF8)
    _response(raw, _s2(_P, _PA0 + 0xFFE, f0), need + 1, 0x8067, 0x8067, need=1, top=top)
    if bug:
        pc, pa = top, top_pa
        data, word = (0x10001, 0x18067) if x3 else (0x6F, 0x6F8067)
        _redirect(raw, need + 1, _P, f0, top, 3, 1, top)
    else:
        pc, pa = _P + 2, _PA1
        data, word = (0x10001, 0x18067) if x3 else (0x10000, 0x8067)
        _redirect(raw, need + 1, _P, f0, pc, 0, 0, top)
    raw["request_addrs"].append(pa)
    consumer = _s2(pc, pa, f1)
    raw["saved_halves"] = [
        dict(**consumer, cycle=c, saved_pc=_P, data=0x8067) for c in range(delivery - 9, delivery + 1)
    ]
    _response(raw, consumer, delivery, data, word, prev=1, top=0 if bug else top)
    raw["outputs"].append(
        dict(
            cycle=delivery,
            slot=0,
            mask=1,
            valid_mask=1,
            enq_mask=1,
            pc=_P,
            instr=word,
            is_rvc=0,
            ftq=f1,
            offset=0,
            exception=0,
        )
    )
    if not bug:
        raw["wbs"].append(
            dict(
                cycle=delivery,
                pc=pc,
                target=pc + 2,
                ftq=f1,
                offset=0,
                taken=0,
                is_rvc=0,
                branch_type=3,
                ras_action=0 if x3 else 1,
            )
        )
        raw["resolves"].append(
            dict(
                cycle=delivery + 8,
                port=0,
                pc=_P,
                target=_VA2 if x3 else _VA3,
                taken=1,
                branch_type=3,
                ras_action=0 if x3 else 1,
                ftq=f1,
                offset=0,
            )
        )
        return plan, raw

    _redirect(raw, delivery, top, f1, top + 2, 3, 0, 0)
    raw["checker_redirects"] = [
        dict(cycle=c, target=_P + 4, end_offset=0, branch_type=3, ras_action=1)
        for c in range(delivery - 8, delivery + 2)
    ]
    if x3:
        raw["checker_redirects"].extend(
            dict(cycle=c, target=_VA0 + 24, end_offset=7, branch_type=0, ras_action=0)
            for c in range(last - 8, last + 1)
        )
    else:
        for key in ("monitor_errors", "env_errors"):
            raw[key].append(
                dict(
                    actual=0x6F8067,
                    expected=0x8067,
                    cycle=delivery + 1,
                    kind="INSTR_MISMATCH",
                    pc=_P,
                    slot=0,
                )
            )
    raw["request_addrs"].append(top_pa)
    data = 0x10001 if x3 else 0x10000
    _response(raw, _s2(top + 2, top_pa + 2, f1 + 1), last, data, data, pc=top + 2)
    raw["wbs"].append(
        dict(
            cycle=last,
            pc=top + 2,
            ftq=f1 + 1,
            offset=0,
            target=top + 4,
            is_rvc=1,
            taken=0,
            branch_type=0,
            ras_action=0,
        )
    )
    raw["outputs"].append(
        dict(
            cycle=last,
            slot=1,
            mask=2,
            valid_mask=2,
            enq_mask=2,
            pc=top + 2,
            instr=0x13 if x3 else 0x10000,
            is_rvc=1,
            ftq=f1 + 1,
            offset=0,
            exception=0 if x3 else 4,
        )
    )
    raw["step_error"] = dict(
        cycle=last + 1,
        exception=f"AssertionError('redirect recovery first cfvec is not target: slot=0 "
        f"actual_pc={top + 2:#x} target_pc=0x80000ffe cycle={last + 1} cursor={3 if x3 else 2}')",
    )
    return plan, raw


def _fail(plan, raw, reason):
    verdict = _classify_7146(plan, raw)
    assert verdict["status"] == "FAIL", verdict
    assert not verdict["known_7146_signature"]
    assert reason in verdict["failures"], verdict


def test_program_bytes(case):
    plan = _plan(case)
    entry = int.from_bytes(plan["pages"][_PA0][:4], "little")
    assert (entry & 0x7F) == (0x17 if case == "x3" else 0x6F)
    assert int.from_bytes(plan["pages"][_PA0][-2:], "little") == _LOW_HALF
    assert int.from_bytes(plan["pages"][_PA1][:2], "little") == int(case == "x3")
    assert _PA1 - _PA0 != _PAGE
    decoded = _decode_program(plan)
    assert decoded["rs1"] == (3 if case == "x3" else 1)
    assert decoded["base"] == decoded["target"] == (_VA2 if case == "x3" else _VA3)


@pytest.mark.parametrize("part", ["entry", "link", "high", "target", "trace_word"])
def test_program_disagreement(case, part):
    plan = _plan(case)
    trace = plan["trace"].entries
    jalr = next(r for r in trace if r.pc == _P)
    if part == "target":
        jalr.target_pc ^= 2
    elif part == "trace_word":
        jalr.instr ^= 1 << 20
    else:
        pa, offset = {
            "entry": (_PA0, 0),
            "high": (_PA1, 0),
            "link": (_PA0, 4) if case == "x3" else (_PA2, 0xFFC),
        }[part]
        page = bytearray(plan["pages"][pa])
        page[offset] ^= 0x80 if part == "link" else 1
        plan["pages"][pa] = bytes(page)
    with pytest.raises(
        AssertionError,
        match={
            "entry": "expected AUIPC|expected JAL",
            "link": "program/trace mismatch",
            "high": "wrong JALR source",
            "target": "program/trace mismatch",
            "trace_word": "program/trace mismatch",
        }[part],
    ):
        _decode_program(plan)


def test_consistently_wrong_golden_target(case):
    plan = _plan(case)
    jalr = next(r for r in plan["trace"].entries if r.pc == _P)
    plan["target"] = jalr.target_pc = _P + 2
    with pytest.raises(AssertionError, match="architectural target mismatch"):
        _decode_program(plan)


@pytest.mark.parametrize("bug", [False, True])
@pytest.mark.parametrize("shift", [0, 143])
def test_transaction(case, bug, shift):
    plan, raw = _fixture(case, bug=bug, shift=shift)
    before = copy.deepcopy(raw)
    analysis = _analyze_7146(plan, raw)
    assert raw == before
    summary, verdict = analysis["summary"], analysis["verdict"]
    assert verdict["status"] == ("XFAIL_7146" if bug else "PASS"), verdict
    assert verdict["known_7146_signature"] is bug
    assert summary["low_responses"][0]["ftq"] == summary["f0"]
    assert summary["f1"] == raw["saved_halves"][0]["ftq"]
    if bug:
        assert summary["continuation"] is None and not summary["resolves_at_p"]
        assert verdict["failures"][:4] == [
            "early_ftq_wrong_target",
            "early_bpu_wrong_target",
            "premature_branch_or_ras_wb",
            "premature_ras_pop",
        ]
    else:
        assert not verdict["failures"]
        assert summary["continuation"]["ftq"] == summary["outputs_at_p"][0]["ftq"] == summary["f1"]


@pytest.mark.parametrize("bug", [False, True])
@pytest.mark.parametrize(
    "stream,index,field,value,reason",
    [
        ("inputs", 0, "resp_valid", 0, "valid_need_count"),
        ("inputs", 0, "resp_need", 0, "valid_need_count"),
        ("inputs", 0, "corrupt", 1, "independent_f0_low_half"),
        ("inputs", 0, "ras_top", 0, "ras_not_warm"),
        ("responses", 0, "ftq", 63, "independent_f0_low_half"),
        ("responses", 0, "unit_valid", 0, "independent_f0_low_half"),
        ("responses", 0, "s2_valid", 0, "independent_f0_low_half"),
        ("responses", 0, "block_valid", 0, "independent_f0_low_half"),
        ("responses", 0, "flush", 1, "independent_f0_low_half"),
        ("responses", 0, "unit_exception", 1, "independent_f0_low_half"),
        ("responses", 0, "data", 0x8063, "independent_f0_low_half"),
        ("responses", 0, "pbmt", 2, "independent_f0_low_half"),
        ("wbs", 0, "target", _P + 4, "need_wb_target_not_p_plus_2"),
        ("wbs", 0, "ftq", 17, "f0_wb_identity_or_target"),
        ("ftq_ifu_redirects", 0, "target", _P + 8, "ftq_source_identity_or_target"),
        ("ftq_ifu_redirects", 0, "pc", _P + 2, "ftq_source_identity_or_target"),
        ("ftq_ifu_redirects", 0, "ftq", 31, "ftq_source_identity_or_target"),
        ("ftq_ifu_redirects", 0, "offset", 1, "ftq_source_identity_or_target"),
        ("ftq_ifu_redirects", 0, "branch_type", 2, "ftq_source_identity_or_target"),
        ("ftq_ifu_redirects", 0, "ras_action", 2, "ftq_source_identity_or_target"),
        ("ftq_to_bpu_redirects", 0, "target", _P + 8, "ftq_to_bpu_identity_or_target"),
        ("bpu_redirects", 0, "target", _P + 8, "bpu_input_identity_or_target"),
        ("bpu_redirects", 0, "cfi_pc", _P + 2, "bpu_input_identity_or_target"),
        ("ras_redirects", 0, "top", 0, "ras_identity_or_target"),
        ("ras_redirects", 0, "action", 2, "ras_identity_or_target"),
        ("saved_halves", 0, "ftq", 13, "saved_half_f1_binding"),
        ("saved_halves", 0, "saved_pc", _P + 2, "saved_half_f1_binding"),
        ("saved_halves", 0, "data", 0x8063, "saved_half_f1_binding"),
        ("responses", 1, "ftq", 15, "f1_response_identity_or_data"),
        ("responses", 1, "s2_valid", 0, "f1_response_identity_or_data"),
        ("responses", 1, "exception", 1, "f1_response_identity_or_data"),
        ("responses", 1, "unit_exception", 1, "f1_response_identity_or_data"),
        ("responses", 1, "flush", 1, "f1_response_identity_or_data"),
        ("responses", 1, "pa", _PA0, "f1_response_identity_or_data"),
        ("responses", 1, "data", 0xBEEF, "f1_response_identity_or_data"),
        ("responses", 1, "assembled", 0xBEEF8067, "assembled_data_mismatch"),
        ("wbs", 1, "offset", 1, "post_stitch_wb_identity_or_offset"),
        ("wbs", 1, "ftq", 9, "post_stitch_wb_identity_or_offset"),
        ("outputs", 0, "offset", 1, "delivery_identity_or_data"),
        ("outputs", 0, "ftq", 9, "delivery_identity_or_data"),
        ("outputs", 0, "instr", 0x8063, "delivery_identity_or_data"),
    ],
)
def test_field_controls(case, bug, stream, index, field, value, reason):
    plan, raw = _fixture(case, bug=bug)
    raw[stream][index][field] = value
    _fail(plan, raw, reason)


@pytest.mark.parametrize(
    "stream,reason",
    [
        ("inputs", "valid_need_count"),
        ("responses", "independent_f0_low_half"),
        ("wbs", "f0_wb_count"),
        ("ftq_ifu_redirects", "ftq_source_count"),
        ("ftq_to_bpu_redirects", "ftq_to_bpu_count"),
        ("bpu_redirects", "bpu_input_count"),
        ("ras_redirects", "ras_count"),
        ("outputs", "unique_output_count"),
    ],
)
@pytest.mark.parametrize("duplicate", [False, True])
def test_missing_or_duplicate(case, stream, reason, duplicate):
    plan, raw = _fixture(case, bug=True)
    if duplicate:
        raw[stream].append(raw[stream][0].copy())
    else:
        raw[stream].pop(0)
    _fail(plan, raw, reason)


@pytest.mark.parametrize("delta", [-3, -1, 1])
@pytest.mark.parametrize(
    "stream,reason",
    [
        ("responses", "need_low_wb_phase"),
        ("wbs", "need_low_wb_phase"),
        ("ftq_ifu_redirects", "ftq_source_phase"),
        ("ftq_to_bpu_redirects", "ftq_to_bpu_phase"),
        ("bpu_redirects", "bpu_input_phase"),
        ("ras_redirects", "ras_phase"),
    ],
)
def test_bad_phase(case, stream, reason, delta):
    plan, raw = _fixture(case, bug=True)
    raw[stream][0]["cycle"] += delta
    _fail(plan, raw, reason)


@pytest.mark.parametrize(
    "stream,reason",
    [
        ("from_ftq_redirects", "early_from_ftq_redirects"),
        ("backend_redirects", "early_backend_redirects"),
        ("checker_redirects", "early_checker_redirect"),
        ("flushes", "early_flushes"),
        ("monitor_errors", "unexpected_monitor_errors"),
        ("env_errors", "unexpected_env_errors"),
    ],
)
def test_additional_fault(case, stream, reason):
    plan, raw = _fixture(case, bug=True)
    raw[stream].append(dict(cycle=raw["wbs"][0]["cycle"] + 1, kind="unrelated"))
    _fail(plan, raw, reason)


@pytest.mark.parametrize("bug", [False, True])
def test_unrelated_step_error(case, bug):
    plan, raw = _fixture(case, bug=bug)
    raw["step_error"] = dict(cycle=raw["outputs"][-1]["cycle"] + 1, exception="AssertionError('unrelated')")
    _fail(plan, raw, "unrelated_step_error" if bug else "execution_or_checker_error")


def test_wrong_recovery_cycle(case):
    plan, raw = _fixture(case, bug=True)
    raw["step_error"]["cycle"] += 1
    _fail(plan, raw, "unrelated_step_error")


def test_after_redirect_checker_not_blanket_allowed(case):
    plan, raw = _fixture(case, bug=True)
    raw["checker_redirects"][0]["target"] ^= 2
    _fail(plan, raw, "unrelated_checker_redirect")


def test_early_violation_precedes_incomplete_evidence(case):
    plan, raw = _fixture(case, bug=True)
    raw["saved_halves"].clear()
    raw["responses"].clear()
    raw["inputs"].clear()
    verdict = _classify_7146(plan, raw)
    assert verdict["status"] == "FAIL"
    assert "early_ftq_wrong_target" in verdict["failures"][:2]
    assert verdict["failures"].index("premature_ras_pop") < verdict["failures"].index("valid_need_count")


def test_second_page_in_bug(case):
    plan, raw = _fixture(case, bug=True)
    raw["request_addrs"].append(_PA1)
    _fail(plan, raw, "unexpected_continuation_or_resolve")


def test_missing_probe(case):
    plan, raw = _fixture(case, bug=True)
    raw["missing_probes"].append("ifuRedirect_bits_pc")
    _fail(plan, raw, "missing_probes")


@pytest.mark.parametrize("field,value", [("ftq", 55), ("target", _P + 4), ("offset", 1), ("taken", 0)])
def test_bad_resolve(case, field, value):
    plan, raw = _fixture(case, bug=False)
    raw["resolves"][0][field] = value
    _fail(plan, raw, "wrong_resolve_identity_or_target")


@pytest.mark.parametrize("delta", [-1, 0, 1, 2])
def test_resolve_must_follow_delivery(case, delta):
    plan, raw = _fixture(case, bug=False)
    raw["outputs"][0]["cycle"] += 2
    raw["wbs"][1]["cycle"] += 2
    raw["resolves"][0]["cycle"] = raw["responses"][1]["cycle"] + delta
    _fail(plan, raw, "premature_resolve_at_p")


def test_resolve_in_bug(case):
    plan, raw = _fixture(case, bug=True)
    raw["resolves"] = _fixture(case, bug=False)[1]["resolves"]
    _fail(plan, raw, "unexpected_continuation_or_resolve")


def test_observer_separates_pre_and_post_arbitration():
    raw = _new_evidence()
    pins = {
        "inner_ftq.ifuRedirect_valid": 1,
        "inner_ftq.ifuRedirect_bits_pc": _P,
        "inner_ftq.ifuRedirect_bits_target": _P + 2,
        "inner_ftq.ifuRedirect_bits_ftqIdx_value": 3,
        "inner_ftq.ifuRedirect_bits_ftqOffset": 0,
        "inner_ftq.redirect_1_bits_ftqIdx_value": 7,
        "inner_ftq.io_toBpu_redirect_valid": 1,
        "inner_ftq.io_toBpu_redirect_bits_target_addr": _VA2 >> 1,
        "inner_bpu.io_fromFtq_redirect_valid": 1,
        "inner_bpu.io_fromFtq_redirect_bits_target_addr": _VA3 >> 1,
    }
    _observe_7146(
        12,
        lambda name: int(name == "io_fromFtq_redirect_valid"),
        lambda name: pins.get(name.removeprefix("Frontend_top.Frontend."), 0),
        raw,
    )
    assert raw["ftq_ifu_redirects"][0]["ftq"] == 3
    assert raw["ftq_ifu_redirects"][0]["pc"] == _P
    assert raw["ftq_ifu_redirects"][0]["target"] == _P + 2
    assert raw["ftq_to_bpu_redirects"][0]["target"] == _VA2
    assert raw["bpu_redirects"][0]["target"] == _VA3
    assert raw["from_ftq_redirects"] == [{"cycle": 12}]


@pytest.mark.parametrize("bug", [False, True])
@pytest.mark.parametrize("key", ["inputs", "responses"])
@pytest.mark.parametrize("delta", [0, 1])
def test_duplicate_continuation(case, bug, key, delta):
    plan, raw = _fixture(case, bug=bug)
    row = raw[key][1].copy()
    row["cycle"] += delta
    raw[key].append(row)
    _fail(plan, raw, "duplicate_f1_response")


@pytest.mark.parametrize(
    "key,reason",
    [
        ("inputs", "unexpected_post_pop_top"),
        ("responses", "unexpected_recovery_response"),
        ("outputs", "unexpected_recovery_instruction"),
        ("wbs", "unexpected_recovery_wb"),
        ("checker_redirects", "duplicate_checker_redirect"),
    ],
)
def test_unrelated_tail_anomaly(case, key, reason):
    plan, raw = _fixture(case, bug=True)
    if key == "inputs":
        raw[key][-1]["ras_top"] = plan["ras_top"]
    elif key == "responses":
        raw[key][-1]["unit_exception"] = 1
    elif key == "outputs":
        raw[key][-1]["exception"] ^= 1
    elif key == "wbs":
        raw[key][-1]["ftq"] ^= 1
    else:
        raw[key].append(raw[key][-1].copy())
    _fail(plan, raw, reason)


def test_both_high_half_samples_wrong(case):
    plan, raw = _fixture(case, bug=False)
    raw["inputs"][1]["data"] ^= 1
    raw["responses"][1]["data"] ^= 1
    _fail(plan, raw, "f1_response_identity_or_data")


def test_unsourced_early_redirect(case):
    plan, raw = _fixture(case, bug=True)
    raw["ftq_ifu_redirects"][0]["target"] = _P + 2
    _fail(plan, raw, "ftq_source_identity_or_target")


def test_no_saved_half(case):
    plan, raw = _fixture(case, bug=True)
    raw["saved_halves"].clear()
    _fail(plan, raw, "saved_half_f1_binding")


def test_wrong_auipc_and_trace():
    plan = _plan("x3")
    # A matching golden entry must not legitimize the old RV64 LUI stimulus.
    page = bytearray(plan["pages"][_PA0])
    page[:4] = (0x800021B7).to_bytes(4, "little")
    plan["pages"][_PA0] = bytes(page)
    plan["trace"].entries[0].instr = 0x800021B7
    with pytest.raises(AssertionError, match="expected AUIPC"):
        _decode_program(plan)


def test_held_checker_gap_in_first_fetch(case):
    plan, raw = _fixture(case, bug=True)
    # Same attributes and legal phase on both sides of one deasserted cycle.
    raw["checker_redirects"].pop(4)
    _fail(plan, raw, "checker_hold_gap")


@pytest.mark.parametrize("shift", [0, 143])
def test_held_checker_sparse_reentry(shift):
    plan, raw = _fixture("x3", bug=True, shift=shift)
    held = raw["checker_redirects"]
    assert [r["cycle"] for r in held[-9:]] == list(range(680 + shift, 689 + shift))
    held.append(dict(held[-1], cycle=674 + shift))
    _fail(plan, raw, "checker_hold_gap")


def test_held_checker_gap_in_recovery():
    plan, raw = _fixture("x3", bug=True)
    raw["checker_redirects"].pop(-2)
    _fail(plan, raw, "checker_hold_gap")


def test_separate_contiguous_holds_allow_idle_between_fetches():
    plan, raw = _fixture("x3", bug=True)
    held = raw["checker_redirects"]
    # The second hold can start earlier if it is continuous through C688.
    held[10:10] = [dict(held[-1], cycle=cycle) for cycle in range(674, 680)]
    assert _classify_7146(plan, raw)["status"] == "XFAIL_7146"


def _delayed_delivery(case, delay):
    plan, raw = _fixture(case, bug=False)
    raw["outputs"][0]["cycle"] += delay
    raw["wbs"][1]["cycle"] += delay
    assert raw["resolves"][0]["cycle"] > raw["outputs"][0]["cycle"]
    return plan, raw


def test_two_cycle_delay_without_intervening_delivery(case):
    plan, raw = _delayed_delivery(case, 2)
    summary = _analyze_7146(plan, raw)["summary"]
    assert summary["verdict"]["status"] == "PASS"
    assert summary["outputs_before_delivery"] == []
    assert summary["delivery_cycle"] == summary["continuation"]["cycle"] + 2


@pytest.mark.parametrize("relative_cycle", [-1, 0, 1])
def test_standalone_p_plus_2_before_complete_delivery(case, relative_cycle):
    plan, raw = _delayed_delivery(case, 2)
    f1 = raw["responses"][1]
    extra = dict(raw["outputs"][0], cycle=f1["cycle"] + relative_cycle, pc=_P + 2, slot=0, mask=1)
    assert extra["ftq"] == f1["ftq"]
    raw["outputs"].append(extra)
    summary = _analyze_7146(plan, raw)["summary"]
    assert summary["outputs_before_delivery"] == [extra]
    assert summary["verdict"]["status"] == "FAIL"
    assert summary["verdict"]["failures"] == ["output_before_complete_delivery"]


@pytest.mark.parametrize("relative_cycle", [0, 1, 2])
def test_other_lane_cannot_overtake_stalled_p(case, relative_cycle):
    plan, raw = _delayed_delivery(case, 3)
    response = raw["responses"][1]
    raw["outputs"].insert(
        0,
        dict(
            raw["outputs"][0],
            cycle=response["cycle"] + relative_cycle,
            ftq=response["ftq"] + 1,
            pc=_P + 4,
            slot=1,
            mask=2,
            valid_mask=2,
            enq_mask=2,
        ),
    )
    _fail(plan, raw, "output_before_complete_delivery")


@pytest.mark.parametrize("delay", [0, 3])
@pytest.mark.parametrize("slot", [0, 1, 2, 3])
def test_one_hot_delivery_and_guard_end(case, delay, slot):
    plan, raw = _delayed_delivery(case, delay)
    output = raw["outputs"][0]
    output.update(slot=slot, mask=1 << slot, valid_mask=1 << slot, enq_mask=1 << slot)
    cycle = output["cycle"]
    # The protected interval includes acceptance. Activity after it is legal.
    for key in ("flushes", "from_ftq_redirects", "backend_redirects", "checker_redirects"):
        raw[key].append({"cycle": cycle + 1})
    summary = _analyze_7146(plan, raw)["summary"]
    assert summary["verdict"]["status"] == "PASS", summary["verdict"]
    assert summary["protected_through"] == cycle == summary["delivery_cycle"]
    assert summary["continuation"]["cycle"] == cycle - delay


@pytest.mark.parametrize("delay", [0, 3])
@pytest.mark.parametrize("mask", [0, 2, 3, 1 | (1 << 35), None])
def test_bad_delivery_mask_even_if_only_one_lane_recorded(case, delay, mask):
    plan, raw = _delayed_delivery(case, delay)
    raw["outputs"][0]["mask"] = mask
    _fail(plan, raw, "delivery_not_one_hot")


@pytest.mark.parametrize("delay", [0, 3])
@pytest.mark.parametrize("mask", [1, 3])
def test_extra_p_plus_2_lane_on_delivery(case, delay, mask):
    plan, raw = _delayed_delivery(case, delay)
    output = raw["outputs"][0]
    output["mask"] = mask
    raw["outputs"].append(dict(output, slot=1, pc=_P + 2))
    _fail(plan, raw, "delivery_not_one_hot")


@pytest.mark.parametrize("index,reason", [(0, "delivery_not_one_hot"), (1, "recovery_not_one_hot")])
def test_bad_mask_blocks_xfail(case, index, reason):
    plan, raw = _fixture(case, bug=True)
    raw["outputs"][index]["mask"] = 3
    _fail(plan, raw, reason)


@pytest.mark.parametrize("delay,relative_cycle", [(0, 0), (3, 0), (3, 1), (3, 3)])
@pytest.mark.parametrize(
    "stream,reason",
    [
        ("flushes", "early_flushes"),
        ("backend_redirects", "early_backend_redirects"),
        ("from_ftq_redirects", "early_from_ftq_redirects"),
        ("checker_redirects", "early_checker_redirect"),
        ("ftq_ifu_redirects", "pre_delivery_ftq_ifu_redirects"),
        ("ftq_to_bpu_redirects", "pre_delivery_ftq_to_bpu_redirects"),
        ("bpu_redirects", "pre_delivery_bpu_redirects"),
        ("ras_redirects", "pre_delivery_ras_redirects"),
    ],
)
def test_redirect_or_flush_through_delivery(case, delay, relative_cycle, stream, reason):
    plan, raw = _delayed_delivery(case, delay)
    cycle = raw["responses"][1]["cycle"] + relative_cycle
    assert cycle <= raw["outputs"][0]["cycle"]
    raw[stream].append(dict(cycle=cycle, pc=_P + 2, cfi_pc=_P + 2))
    _fail(plan, raw, reason)


@pytest.mark.parametrize("valid,enq,slots", [(3, 3, [0, 1]), (3, 2, [1]), (1 << 35, 1 << 35, [35])])
def test_observer_keeps_effective_delivery_mask(valid, enq, slots):
    raw = _new_evidence()
    pins = {
        "io_toIBuffer_valid": 1,
        "io_toIBuffer_ready": 1,
        "io_toIBuffer_bits_valid": valid,
        "io_toIBuffer_bits_enqEnable": enq,
        "s2_alignedInstrPcVec_0_addr": _P >> 1,
        "s2_alignedInstrPcVec_1_addr": (_P + 2) >> 1,
    }
    _observe_7146(7, lambda key: pins.get(key, 0), lambda _: 0, raw)
    assert [r["slot"] for r in raw["outputs"]] == slots
    assert all(r["mask"] == valid & enq for r in raw["outputs"])
    assert all(r["valid_mask"] == valid and r["enq_mask"] == enq for r in raw["outputs"])


@pytest.mark.parametrize("drop", ["first", "last", "whole", "all"])
@pytest.mark.parametrize("shift", [0, 17])
def test_stitched_hold_needs_both_endpoints(case, drop, shift):
    plan, raw = _fixture(case, bug=True, shift=shift)
    held = raw["checker_redirects"]
    if drop == "all":
        held.clear()
    elif drop == "whole":
        del held[:10]
    else:
        held.pop(0 if drop == "first" else 9)
    _fail(plan, raw, "checker_hold_bounds")


@pytest.mark.parametrize("drop", ["last", "whole"])
def test_recovery_hold_must_reach_recovery_delivery(drop):
    plan, raw = _fixture("x3", bug=True)
    del raw["checker_redirects"][10 if drop == "whole" else -1 :]
    _fail(plan, raw, "checker_recovery_bounds")


@pytest.mark.parametrize("relative", [0, 1, 2])
def test_no_foreign_wb_before_or_on_delivery(case, relative):
    plan, raw = _delayed_delivery(case, 2)
    wb = raw["wbs"][1]
    raw["wbs"].append(dict(wb, pc=_P + 4, ftq=wb["ftq"] + 1, cycle=wb["cycle"] - 2 + relative))
    _fail(plan, raw, "unexpected_pre_delivery_wb")


def test_foreign_wb_after_delivery_is_outside_guard(case):
    plan, raw = _delayed_delivery(case, 2)
    wb = raw["wbs"][1]
    raw["wbs"].append(dict(wb, pc=_P + 4, ftq=wb["ftq"] + 1, cycle=wb["cycle"] + 1))
    assert _classify_7146(plan, raw)["status"] == "PASS"


@pytest.mark.parametrize("delta", [-1, 1])
def test_nc_wb_must_coincide_with_acceptance(case, delta):
    plan, raw = _delayed_delivery(case, 2)
    raw["wbs"][1]["cycle"] += delta
    _fail(plan, raw, "post_stitch_wb_identity_or_offset")


@pytest.mark.parametrize(
    "bug,index,reason",
    [
        (False, 0, "delivery_not_one_hot"),
        (True, 0, "delivery_not_one_hot"),
        (True, 1, "recovery_not_one_hot"),
    ],
)
@pytest.mark.parametrize("field", ["valid_mask", "enq_mask"])
@pytest.mark.parametrize("value", [None, 0, 3, 1 << 35])
def test_raw_masks_must_individually_match_slot(case, bug, index, reason, field, value):
    plan, raw = _fixture(case, bug=bug)
    raw["outputs"][index][field] = value
    _fail(plan, raw, reason)


@pytest.mark.parametrize("slot", [4, 35])
def test_nc_alignment_is_two_bits(case, slot):
    plan, raw = _fixture(case, bug=False)
    raw["outputs"][0].update(slot=slot, valid_mask=1 << slot, enq_mask=1 << slot, mask=1 << slot)
    _fail(plan, raw, "delivery_not_one_hot")


@pytest.mark.parametrize("valid,enq", [(0, 1), (1, 0), (1, 2), (0, 0)])
def test_no_invisible_empty_handshake(case, valid, enq):
    plan, raw = _delayed_delivery(case, 2)
    pins = {
        "io_toIBuffer_valid": 1,
        "io_toIBuffer_ready": 1,
        "io_toIBuffer_bits_valid": valid,
        "io_toIBuffer_bits_enqEnable": enq,
    }
    _observe_7146(raw["responses"][1]["cycle"] + 1, lambda key: pins.get(key, 0), lambda _: 0, raw)
    _fail(plan, raw, "empty_delivery_mask")


@pytest.fixture
def probe_build(monkeypatch):
    monkeypatch.setenv("TB_FRONTEND_SIM", "verilator")
    hashes = {
        jalr.frontend_build_manifest_path(jalr.frontend_build_root_path()): jalr._MANIFEST_78BB,
        jalr.frontend_offset_path(): jalr._OFFSETS_78BB,
    }
    monkeypatch.setattr(jalr, "file_sha256", hashes.get)
    return hashes


@pytest.mark.parametrize("drift", ["manifest", "offsets", "simulator"])
def test_generated_names_are_build_local(probe_build, monkeypatch, drift):
    if drift == "simulator":
        monkeypatch.setenv("TB_FRONTEND_SIM", "vcs")
    elif drift == "manifest":
        probe_build[jalr.frontend_build_manifest_path(jalr.frontend_build_root_path())] = "other"
    else:
        probe_build[jalr.frontend_offset_path()] = "other"
    assert not jalr._redirect_sources_7146()


def test_redirect_native_nets_preserve_phase_and_units(probe_build):
    ftq, bpu, ras = jalr._FTQ_PREFIX, jalr._BPU_PREFIX, jalr._RAS_PREFIX
    values = {
        ftq + "redirect_1_valid": 1,
        ftq + "_GEN_7": (1 << 50) | 0x136,
        "Frontend_top.Frontend._inner_ftq_io_toBpu_redirect_bits_target_addr": (1 << 49) | 0x123,
        ftq + "redirect_1_bits_attribute_rasAction": 2,
        ras + "RasStack.timingTop_retAddr_addr": (1 << 49) | 0xAB,
        ftq + "ifuRedirect_valid": 0,
        ftq + "ifuRedirect_bits_pc": 0xABC,
        ras + "RasStack.io_redirect_valid": 0,
        ras + "redirect_next_bits_r_cfiPc_addr": 0xDEF,
    }
    pins = {key: SimpleNamespace(value=value) for key, value in values.items()}
    missing = set()
    named = jalr._make_named_reader_7146(
        SimpleNamespace(GetInternalSignal=pins.get), missing, jalr._redirect_sources_7146()
    )
    for prefix in (ftq + "io_toBpu_redirect_", bpu + "io_fromFtq_redirect_"):
        assert named(prefix + "valid") == 1
        assert named(prefix + "bits_cfiPc_addr") == (1 << 49) | 0x9B
        assert named(prefix + "bits_target_addr") == (1 << 49) | 0x123
    assert named(ras + "io_redirect_valid") == 1
    assert named(ras + "io_redirect_bits_cfiPc_addr") == (1 << 49) | 0x9B
    assert named(ras + "io_redirect_bits_attribute_rasAction") == 2
    assert named(ras + "io_topRetAddr_addr") == (1 << 49) | 0xAB
    assert named(ftq + "ifuRedirect_bits_pc") == 0xABC
    pins[ftq + "redirect_1_valid"].value = 0
    pins[ras + "RasStack.io_redirect_valid"].value = 1
    assert named(ras + "io_redirect_valid") == 0
    assert not missing


@pytest.mark.parametrize("bug", [True, False])
def test_missing_redirect_source_blocks_both_verdicts(case, bug, probe_build):
    plan, raw = _fixture(case, bug=bug)
    missing = set()
    sources = jalr._redirect_sources_7146()
    named = jalr._make_named_reader_7146(SimpleNamespace(), missing, sources)
    for path in sources:
        named(path)
    assert len(missing) == 10 and missing == set(sources)
    raw["missing_probes"] = sorted(missing)
    _fail(plan, raw, "missing_probes")
