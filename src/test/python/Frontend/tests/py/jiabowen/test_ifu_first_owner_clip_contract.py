"""Check first-owner clipping masks and recovery delivery."""

from copy import deepcopy

import pytest

from tests.py.jiabowen.test_ifu_first_owner_clip_v3_dut import (
    _accepted_cfvec_slots, _assert_clip_masks, _assert_recovery_prefix,
)


@pytest.mark.parametrize("mutation", [
    "positive", "second_enqueued", "first_dropped", "first_invalid",
    "no_second", "cross_owned", "second_before_fault",
])
def test_independent_mask_checker_rejects_bad_checkpoint(mutation):
    slots = [dict(slot=0, owner=0, cross=0), dict(slot=1, owner=0, cross=0),
             dict(slot=2, owner=1, cross=0)]
    values = dict(fixed=3, enq=3, valid=7)
    if mutation == "second_enqueued":
        values.update(fixed=7, enq=7)
    elif mutation == "first_dropped":
        values.update(fixed=1, enq=1)
    elif mutation == "first_invalid":
        values["valid"] = 5
    elif mutation == "no_second":
        slots.pop()
    elif mutation == "cross_owned":
        slots[1]["cross"] = 1
    elif mutation == "second_before_fault":
        slots[0]["owner"] = 1
    if mutation == "positive":
        assert len(_assert_clip_masks(slots, 1, **values)) == 2
    else:
        with pytest.raises(AssertionError):
            _assert_clip_masks(slots, 1, **values)


@pytest.mark.parametrize("mutation", ["positive", "short", "duplicate", "skip", "wrong_bits"])
def test_recovery_checker_does_not_filter_unexpected_delivery(mutation):
    expected = [(0x8000019A, 0x13), (0x8000019E, 0x13), (0x800001A0, 0x13)]
    actual = deepcopy(expected)
    if mutation == "short":
        actual.pop()
    elif mutation == "duplicate":
        actual.insert(1, actual[0])
    elif mutation == "skip":
        actual[1] = (0x800001C0, 0x13)
    elif mutation == "wrong_bits":
        actual[1] = (actual[1][0], 0x6F)
    if mutation == "positive":
        _assert_recovery_prefix(actual, expected)
    else:
        with pytest.raises(AssertionError):
            _assert_recovery_prefix(actual, expected)


@pytest.mark.parametrize("accept,valids,expected", [
    (0, [1] * 8, []),
    (1, [1] * 8, list(range(8))),
    (1, [1, 1, 0, 0, 0, 0, 0, 0], [0, 1]),
    (1, [0] * 8, []),
])
def test_cfvec_presented_valid_is_not_a_transfer_without_acceptance(accept, valids, expected):
    assert _accepted_cfvec_slots(accept, valids) == expected
