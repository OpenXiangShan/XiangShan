"""Offline IFU priority checks with independently specified witnesses."""
from dataclasses import replace

import pytest

from .ifu_priority import (
    DeliveredLane, Delivery, ExceptionType, FetchBlock, FetchWindow, PredFault,
    Redirect, WindowIdentity, Writeback, check, predict,
)
from .ifu_priority_cases import Scenario, generate


_PC = 0x80000020
_OWNERS = ((0, 63), (1, 0))
_KEY = WindowIdentity(41, _OWNERS)
_CNOP = b"\x01\x00"
_NOP = b"\x13\x00\x00\x00"
_ILL = b"\x00\x00"
_JAL_PLUS_8 = b"\x6f\x00\x80\x00"
_RET = b"\x67\x80\x00\x00"


def _window(
    first, second, *, first_exception=ExceptionType.NONE,
    second_exception=ExceptionType.NONE, first_taken=False, second_taken=False,
):
    return FetchWindow(41, 2, (
        FetchBlock(_OWNERS[0], _PC, first, first_taken, first_exception),
        FetchBlock(_OWNERS[1], _PC + len(first), second, second_taken, second_exception),
    ))


def test_first_fetch_fault_truncates_both_blocks_and_masks_same_slot_illegal():
    window = _window(_ILL + _NOP, _ILL + _CNOP,
                     first_exception=ExceptionType.PAGE, second_exception=ExceptionType.ACCESS)
    delivery = Delivery(_KEY, True, 0b100, 0b100, ExceptionType.PAGE, 0b100,
                        (DeliveredLane(2, _PC, _OWNERS[0], 0),))
    check(window, delivery, Writeback(_KEY, None))


@pytest.mark.parametrize("first_code, exception, mask", [
    (_CNOP, ExceptionType.ACCESS, 0b10000),
    (_ILL, ExceptionType.ILLEGAL, 0b10100),
])
def test_second_fetch_priority_depends_on_which_block_has_illegal_rvc(first_code, exception, mask):
    window = _window(first_code + _NOP, _ILL + _CNOP, second_exception=ExceptionType.ACCESS)
    lanes = (
        DeliveredLane(2, _PC, _OWNERS[0], 0),
        DeliveredLane(3, _PC + 2, _OWNERS[0], 2),
        DeliveredLane(4, _PC + 6, _OWNERS[1], 0),
    )
    delivery = Delivery(_KEY, True, 0b11100, 0b11100, exception, mask, lanes)
    check(window, delivery, Writeback(_KEY, None))


def test_earlier_remask_keeps_its_lane_and_masks_delivery_of_later_fetch_fault():
    window = _window(_CNOP + _JAL_PLUS_8 + _NOP, _ILL + _CNOP,
                     second_exception=ExceptionType.HARDWARE)
    lanes = (
        DeliveredLane(2, _PC, _OWNERS[0], 0),
        DeliveredLane(3, _PC + 2, _OWNERS[0], 2),
    )
    delivery = Delivery(_KEY, True, 0b111100, 0b1100, ExceptionType.HARDWARE, 0b100000, lanes)
    redirect = Redirect(3, _PC + 2, _PC + 10, _OWNERS[0], _PC, 2, PredFault.JAL, True,
                        block_sel=0, crosses_block=False)
    check(window, delivery, Writeback(_KEY, redirect))
    assert delivery.exception_mask & delivery.enqueue_mask == 0


def test_split_rvi_uses_second_ftq_for_delivery_and_redirect_even_with_first_block_pc():
    window = _window(_CNOP + _JAL_PLUS_8[:2], _JAL_PLUS_8[2:] + _RET)
    lanes = (
        DeliveredLane(2, _PC, _OWNERS[0], 0),
        DeliveredLane(3, _PC + 2, _OWNERS[1], 0),
    )
    delivery = Delivery(_KEY, True, 0b11100, 0b1100, ExceptionType.NONE, 0, lanes)
    redirect = Redirect(3, _PC + 2, _PC + 10, _OWNERS[1], _PC + 4, 0, PredFault.JAL, True,
                        block_sel=0, crosses_block=True)
    check(window, delivery, Writeback(_KEY, redirect))


def test_invalid_taken_marker_wins_without_becoming_an_ibuffer_lane():
    window = _window(_CNOP, _CNOP + _NOP[:2], second_taken=True)
    lanes = (DeliveredLane(2, _PC, _OWNERS[0], 0), DeliveredLane(3, _PC + 2, _OWNERS[1], 0))
    delivery = Delivery(_KEY, True, 0b1100, 0b1100, ExceptionType.NONE, 0, lanes)
    redirect = Redirect(
        4, _PC + 4, _PC + 6, _OWNERS[1], _PC + 2, 2, PredFault.INVALID_TAKEN, False,
        block_sel=1, crosses_block=False,
    )
    check(window, delivery, Writeback(_KEY, redirect))


def test_prediction_priority_is_stream_order_even_if_the_later_ftq_pc_is_lower():
    first = _RET + _CNOP
    second = _JAL_PLUS_8 + _NOP
    window = _window(first, second, first_taken=True, second_taken=True)
    window = replace(window, blocks=(window.blocks[0], replace(window.blocks[1], pc=_PC - 16)))
    delivery = Delivery(_KEY, True, 0b111100, 0b100, ExceptionType.NONE, 0,
                        (DeliveredLane(2, _PC, _OWNERS[0], 1),))
    redirect = Redirect(2, _PC, _PC + 4, _OWNERS[0], _PC, 1, PredFault.RETURN, True,
                        block_sel=0, crosses_block=False)
    check(window, delivery, Writeback(_KEY, redirect))


@pytest.mark.parametrize("scenario", list(Scenario))
def test_seeded_windows_exercise_alignment_layout_and_owner_variation(scenario):
    alignments, layouts, outcomes = set(), set(), set()
    block_counts = set()
    saw_wrap = False
    for seed in range(128):
        window = generate(seed, scenario, sequence=seed)
        assert window == generate(seed, scenario, sequence=seed)
        delivery, writeback = predict(window)
        alignments.add(window.alignment)
        layouts.add(tuple(block.data for block in window.blocks))
        block_counts.add(len(window.blocks))
        if len(window.blocks) == 2:
            first, second = window.blocks
            saw_wrap |= first.ftq[0] != second.ftq[0]
            assert sum(len(block.data) for block in window.blocks) <= 64
            assert first.pc >> 12 == second.pc >> 12
            assert all(block.exception not in (ExceptionType.PAGE, ExceptionType.GUEST_PAGE)
                       for block in window.blocks)
        outcomes.add((delivery.exception, writeback.redirect is not None))
        assert delivery.enqueue_mask & ~delivery.valid_mask == 0
        assert delivery.enqueue_mask.bit_count() == len(delivery.lanes)
        if scenario == Scenario.FIRST_FETCH_FAULT:
            assert delivery.valid_mask.bit_count() == 1
        if scenario == Scenario.SECOND_FETCH_FAULT:
            assert delivery.lanes[-1].ftq == window.blocks[1].ftq
            assert delivery.exception_mask == 1 << delivery.lanes[-1].slot
        if scenario == Scenario.EARLIER_ILLEGAL:
            assert delivery.exception == ExceptionType.ILLEGAL
            assert any(delivery.exception_mask & (1 << lane.slot)
                       for lane in delivery.lanes if lane.ftq == window.blocks[0].ftq)
        if scenario == Scenario.REMASK_BEFORE_EXCEPTION:
            assert delivery.exception_mask & delivery.enqueue_mask == 0
        if scenario == Scenario.SPLIT_PREDICTION:
            assert window.blocks[1].pc == (window.blocks[0].pc & ~31) + 64
            assert writeback.redirect.ftq == delivery.lanes[-1].ftq == window.blocks[1].ftq
            assert delivery.lanes[-1].pc == window.blocks[1].pc - 2
        if scenario == Scenario.COMPETING_PREDICTIONS:
            assert writeback.redirect.ftq == window.blocks[0].ftq
    assert alignments == set(range(4))
    assert len(layouts) >= 24 and saw_wrap
    assert block_counts == ({1, 2} if scenario == Scenario.FIRST_FETCH_FAULT else {2})
    assert {has_redirect for _, has_redirect in outcomes} == {
        scenario not in (
            Scenario.FIRST_FETCH_FAULT, Scenario.SECOND_FETCH_FAULT, Scenario.EARLIER_ILLEGAL,
        ),
    }


@pytest.mark.parametrize("side, mutation", [
    ("delivery", lambda x: None),
    ("writeback", lambda x: None),
    ("delivery", lambda x: replace(x, accepted=False)),
    ("delivery", lambda x: replace(x, valid_mask=x.valid_mask | 1)),
    ("delivery", lambda x: replace(x, enqueue_mask=x.valid_mask)),
    ("delivery", lambda x: replace(x, exception_mask=1 << x.lanes[0].slot)),
    ("delivery", lambda x: replace(x, identity=replace(x.identity, sequence=1))),
    ("delivery", lambda x: replace(x, lanes=(*x.lanes[:-1], replace(x.lanes[-1], ftq=_OWNERS[0])))),
    ("writeback", lambda x: replace(x, redirect=None)),
    ("writeback", lambda x: replace(x, identity=replace(x.identity, owners=_OWNERS[::-1]))),
    ("writeback", lambda x: replace(x, redirect=replace(x.redirect, ftq=(0, 0)))),
    ("writeback", lambda x: replace(x, redirect=replace(x.redirect, ftq_start=_PC))),
    ("writeback", lambda x: replace(x, redirect=replace(x.redirect, end_offset=2))),
    ("writeback", lambda x: replace(x, redirect=replace(x.redirect, slot=x.redirect.slot + 1))),
    ("writeback", lambda x: replace(x, redirect=replace(x.redirect, target=x.redirect.target - 2))),
    ("writeback", lambda x: replace(x, redirect=replace(x.redirect, block_sel=1))),
    ("writeback", lambda x: replace(x, redirect=replace(x.redirect, crosses_block=False))),
])
def test_counterexamples_fail_closed(side, mutation):
    window = _window(_CNOP + _JAL_PLUS_8[:2], _JAL_PLUS_8[2:] + _RET)
    delivery, writeback = predict(window)
    if side == "delivery":
        delivery = mutation(delivery)
    else:
        writeback = mutation(writeback)
    with pytest.raises(AssertionError):
        check(window, delivery, writeback)


@pytest.mark.parametrize("change", [
    {"ftq": (0, 0)},
    {"pc": _PC + 4096},
    {"pc": _PC + 4},
    {"data": b""},
    {"exception": ExceptionType.ILLEGAL},
])
def test_rejects_unsupported_two_fetch_sources(change):
    window = _window(_CNOP, _CNOP)
    with pytest.raises(ValueError):
        predict(replace(window, blocks=(window.blocks[0], replace(window.blocks[1], **change))))
