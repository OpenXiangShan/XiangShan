"""Before/after count and exact-consumer identity for the denied-refill test."""

import pytest

from tests.py.jiabowen import test_icache_mainpipe_miss_response as case


def _witness(raw=16, lane=0):
    source = {"cycle": 10, "s1_valid": 1, "s1_fire": 1, "s1_flush": 0,
              "s1_req_uncache": 0, "s1_merged_exception": 3,
              "s1_raw_candidate_count": raw, "s1_spec_instr_count": raw,
              "s1_instr_count": 1, "s1_ftq_flag": 0, "s1_ftq_value": 4}
    delivery = {"cycle": 12, "s2_valid": 1, "to_ibuffer_valid": 1,
                "to_ibuffer_ready": 1, "s2_instr_count": 1, "s2_exception": 3,
                "to_ibuffer_exception": 3, "s2_ftq_flag": 0, "s2_ftq_value": 4,
                "to_ibuffer_enq": 1 << lane, "to_ibuffer_valid_mask": 1 << lane,
                "exception_mask": 1 << lane}
    return source, delivery


@pytest.mark.parametrize("raw,lane", [(2, 35), (16, 0), (32, 17)])
def test_speculative_raw_count_is_independent_of_single_effective_delivery(raw, lane):
    source, delivery = _witness(raw, lane)
    case._check_bin907_truncation(source, delivery, (0, 4))


def test_single_raw_candidate_is_not_truncation():
    source, delivery = _witness(raw=1)
    assert not case._is_bin907_truncation_candidate(source, (0, 4))
    with pytest.raises(AssertionError):
        case._check_bin907_truncation(source, delivery, (0, 4))


@pytest.mark.parametrize("side,field,value", [
    (0, "s1_spec_instr_count", 15),
    (0, "s1_raw_candidate_count", 1), (0, "s1_instr_count", 2),
    (0, "s1_ftq_flag", 1), (0, "s1_ftq_value", 5),
    (0, "s1_valid", 0), (0, "s1_fire", 0), (0, "s1_flush", 1),
    (0, "s1_req_uncache", 1), (0, "s1_merged_exception", 0),
    (1, "cycle", 10), (1, "s2_valid", 0), (1, "to_ibuffer_valid", 0),
    (1, "to_ibuffer_ready", 0), (1, "s2_instr_count", 2),
    (1, "s2_exception", 1), (1, "to_ibuffer_exception", 1),
    (1, "s2_ftq_flag", 1), (1, "s2_ftq_value", 5),
    (1, "to_ibuffer_enq", 2), (1, "to_ibuffer_valid_mask", 3),
    (1, "exception_mask", 0), (1, "exception_mask", 2),
])
def test_wrong_stage_count_or_unconsumed_or_foreign_lane_is_rejected(side, field, value):
    witnesses = list(_witness())
    witnesses[side][field] = value
    with pytest.raises(AssertionError):
        case._check_bin907_truncation(*witnesses, (0, 4))


@pytest.mark.parametrize("mask", [0, 3, 1 << 36])
def test_matching_delivery_masks_must_select_one_physical_lane(mask):
    source, delivery = _witness()
    delivery.update(to_ibuffer_enq=mask, to_ibuffer_valid_mask=mask, exception_mask=mask)
    with pytest.raises(AssertionError):
        case._check_bin907_truncation(source, delivery, (0, 4))
