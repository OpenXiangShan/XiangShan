"""Offline constraints and fail-closed checks for the native batch."""
from dataclasses import replace
from types import SimpleNamespace

import pytest

from env.support.rvc_decoder import expand_rvc
from tests.py.support.instructions import encode_c_j

from .ifu_priority import ExceptionType, FetchBlock, FetchWindow, predict
from .ifu_priority_batch import BASE, SEEDS, Family, Outcome, finish_status, make_case
from .ifu_priority_native import Request


def _inputs(case):
    requests = tuple(
        Request((0, 63) if i == 0 else (1, 0), pc,
                32 if case.family is Family.SINGLE_HWE else (
                    (case.target_pcs[1] - pc) // 2 if i == 0 else (case.branch_pc - pc) // 2 + 1
                ), i == 1)
        for i, pc in enumerate(case.target_pcs)
    )
    data = tuple(
        case.fetch_image[req.pc - BASE:req.pc - BASE + 2 * req.size] for req in requests
    )
    faults = ((ExceptionType.HARDWARE,) if case.family is Family.SINGLE_HWE
              else (ExceptionType.NONE, ExceptionType.NONE))
    return requests, data, faults


def _record(case):
    requests, data, faults = _inputs(case)
    window = FetchWindow(5, 3, tuple(
        FetchBlock(req.ftq, req.pc, payload, req.taken, fault)
        for req, payload, fault in zip(requests, data, faults, strict=True)
    ))
    delivery, writeback = predict(window)
    return SimpleNamespace(
        source_cycle=8, data_cycle=9, requests=requests, window=window,
        delivery=delivery, writeback=writeback,
    )


@pytest.mark.parametrize("family,seed", [(family, seed) for family in Family for seed in SEEDS[family]])
def test_seed_is_reproducible_and_window_has_legal_instruction_boundaries(family, seed):
    case = make_case(family, seed)
    assert case == make_case(family, seed)
    assert case.manifest_row() == make_case(family, seed).manifest_row()
    requests, data, faults = _inputs(case)
    assert case.select_source(requests)
    assert case.select_window(requests, data, faults)
    assert case.rvi_pcs
    assert sum(req.size for req in requests) <= 32
    branch_index = case.branch_pc - BASE
    branch = int.from_bytes(case.boot_image[branch_index:branch_index + 2], "little")
    target_pc = BASE + (64 if family is Family.SINGLE_HWE else 0x100)
    assert branch == encode_c_j(target_pc - case.branch_pc)
    assert expand_rvc(branch) & 0x7F == 0x6F
    offset = case.reset_pc - BASE
    seen_rvi = []
    while offset < branch_index:
        halfword = int.from_bytes(case.boot_image[offset:offset + 2], "little")
        if halfword & 3 == 3:
            assert case.boot_image[offset:offset + 4] == b"\x13\x00\x00\x00"
            seen_rvi.append(BASE + offset)
            offset += 4
        else:
            assert halfword == 1
            offset += 2
    assert offset == branch_index
    assert tuple(seen_rvi) == case.rvi_pcs
    case.check_completed(_record(case))


def test_batch_varies_requested_backpressure_and_split_position():
    two = [make_case(Family.TWO_OWNER, seed) for seed in SEEDS[Family.TWO_OWNER]]
    assert {case.split_pc for case in two} == {None, BASE + 0x5E}
    assert {case.branch_pc for case in two} == {BASE + 0x70, BASE + 0x76}
    for family in Family:
        cases = [make_case(family, seed) for seed in SEEDS[family]]
        assert len({case.blocked_cycles for case in cases}) == len(cases)
        for case in cases:
            length = case.blocked_cycles + case.ready_cycles
            expected = [0] * case.blocked_cycles + [1] * case.ready_cycles
            assert [case.backend_ready(cycle) for cycle in range(2 * length)] == expected * 2


@pytest.mark.parametrize("family", list(Family))
def test_wrong_s1_data_is_a_checker_error_and_absent_fault_shape_is_no_target(family):
    case = make_case(family, 2)
    requests, data, faults = _inputs(case)
    wrong = data[:-1] + (bytes((data[-1][0] ^ 1,)) + data[-1][1:],)
    with pytest.raises(AssertionError, match="S1 data differs"):
        case.select_window(requests, wrong, faults)
    assert not case.select_window(requests, data, (ExceptionType.PAGE,) + faults[1:])
    assert not case.select_source(tuple(replace(req, pc=req.pc + 2) for req in requests))


@pytest.mark.parametrize(("field", "value", "message"), [
    ("data_cycle", 10, "S0-to-S1"),
    ("delivery", None, "IBuffer acceptance"),
    ("writeback", None, "FTQ writeback"),
])
def test_missing_evidence_fails(field, value, message):
    case = make_case(Family.TWO_OWNER, 2)
    record = _record(case)
    setattr(record, field, value)
    with pytest.raises(AssertionError, match=message):
        case.check_completed(record)


def test_split_pc_must_be_owned_by_second_ftq_even_when_both_owners_are_present():
    case = make_case(Family.TWO_OWNER, 2)
    record = _record(case)
    lanes = tuple(
        replace(lane, ftq=record.requests[0].ftq) if lane.pc == case.split_pc else lane
        for lane in record.delivery.lanes
    )
    record.delivery = replace(record.delivery, lanes=lanes)
    with pytest.raises(AssertionError, match="split RVI belongs to second FTQ"):
        case.check_completed(record)


@pytest.mark.parametrize(("has_target", "pending", "completed", "expected"), [
    (0, None, [], Outcome.NO_TARGET_WINDOW),
    (0, SimpleNamespace(selected=False), [], Outcome.NO_TARGET_WINDOW),
    (0, SimpleNamespace(selected=True), [], Outcome.INCOMPLETE_EVIDENCE),
    (1, None, [], Outcome.INCOMPLETE_EVIDENCE),
    (1, None, [object()], Outcome.PASS),
])
def test_timeout_status_is_independent_of_checker_failures(has_target, pending, completed, expected):
    collector = SimpleNamespace(window_candidates=has_target, s1=pending, completed=completed)
    assert finish_status(collector) is expected
