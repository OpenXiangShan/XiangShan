from dataclasses import replace
from types import SimpleNamespace

import pytest

from .ifu_hwe_multicycle import CASES, EdgeOffer, check_edges
from tests.random_case.ifu_hwe_pressure import (
    BASE, HweOffer, PressureSample, QueueEntry, QueueState, TARGET,
)
from tests.random_case.ifu_priority import ExceptionType, FetchBlock, FetchWindow, predict
from tests.random_case.ifu_priority_native import Request


def _witness(case):
    target = Request((0, 2), TARGET, 32, False)
    block = FetchBlock(target.ftq, TARGET, case.image[128:192], exception=ExceptionType.HARDWARE)
    window = FetchWindow(3, 3, (block,))
    delivery, writeback = predict(window)
    mask = 1 << 3
    payload = (mask, mask, 5, mask, 3, TARGET, 0, 2, 0)
    entry = QueueEntry(0x00010000, 1, (0, 2), 0)
    old = QueueEntry(0, 0, (0, 0), 0)
    tail = case.queue_tail_before
    start = QueueState(47, tail, (0, 8), 0, tail, 0, old)
    drained = QueueState(39, tail, (0, 16), 0, tail, 5, old)
    accepted = QueueState(32, (tail[0], tail[1] + 1), (0, 24), 1, tail, 5, entry)
    request1 = Request((0, 0), BASE, 32, False)
    request2 = Request((0, 1), BASE + 64, 32, False)
    launch = Request((0, 2), TARGET, 32, False)
    successor = (TARGET + 64, 0, 3, 32, 0) if case.min_s1_stalls else None
    samples = [
        PressureSample(10, 0, 0, 0, 0, 0, case.prefix_counts[0], 1, 1, 1,
                       case.prefix_counts[0], 1, (request1,)),
        PressureSample(12, 0, 0, case.prefix_counts[0] - 8, 8, 0, case.prefix_counts[1], 1, 1, 1,
                       case.prefix_counts[1], 2, (request2,)),
        PressureSample(14, 0, 0, 47, 8, 0, 32, 0, 1, 0, 0, 3, (launch,)),
        PressureSample(18, 0, 0, 47, 8, 0, 1, 0, 1, 1, 1, 3, (launch,), payload),
    ]
    record = SimpleNamespace(sequence=3, source_cycle=13, data_cycle=14, stage1_cycle=14,
                             delivery_cycle=18, writeback_cycle=16, requests=(target,), window=window,
                             delivery=delivery, writeback=writeback)

    def offer(cycle, ready, state, backend, num_out, s1):
        hwe = HweOffer(ready, payload, entry, int(s1 is not None), int(s1 is not None) * 0, state)
        return EdgeOffer(hwe, backend, num_out, (1,) * 8, 1, s1)

    offers = {
        16: offer(16, 0, start, 0, 0, successor),
        17: offer(17, 0, start, 0, 0, successor),
        18: offer(18, 0, start, 1, 8, successor),
        19: offer(19, 1, drained, 1, 8, successor),
    }
    updates = {16: start, 17: start, 18: drained, 19: accepted}
    return record, samples, offers, updates


@pytest.mark.parametrize("case", CASES, ids=lambda case: str(case.seed))
def test_reachable_near_full_multicycle_hold(case):
    record, samples, offers, updates = _witness(case)
    proof = check_edges(case, record, samples, offers, updates, release_cycle=17,
                        reason="observed_edges")
    assert proof["hold_edges"] == [16, 17, 18]
    assert proof["physical_enqueue_edge"] == 19
    assert proof["queue_before_after_accept"] == [39, 32]
    assert proof["tail_before_after_accept"] == [case.queue_tail_before, (case.queue_tail_before[0], case.queue_tail_before[1] + 1)]
    assert proof["decode_release_requested_after_edge"] == 17
    assert proof["decode_effective_cycle"] == 18
    assert proof["decode_effect_latency"] == 1
    assert proof["bin_883_condition_met"]
    assert proof["bin_885_condition_met"] == bool(case.min_s1_stalls)


@pytest.mark.parametrize(("defect", "message"), [
    ("zero-hold", "too few physical hold edges"),
    ("one-hold", "too few physical hold edges"),
    ("early-ready", "too few physical hold edges"),
    ("owner", "payload or owner changed"),
    ("truncated", "missing physical Hwe enqueue"),
    ("no-decode-recovery", "decode effect was not a contiguous final recovery window"),
    ("wrong-successor", "S1 stall was not on the younger successor transaction"),
    ("s1-vanished", "S1 work vanished during hold"),
    ("wrong-wrap", "target lacked the near-full prefix occupancy"),
])
def test_multicycle_fails_closed(defect, message):
    case = CASES[1]
    record, samples, offers, updates = _witness(case)
    if defect == "zero-hold":
        record.delivery_cycle = 15
        samples[-1] = replace(samples[-1], cycle=15)
        offers = {16: offers[19]}
        updates = {16: updates[19]}
    elif defect == "one-hold":
        record.delivery_cycle = 16
        samples[-1] = replace(samples[-1], cycle=16)
        offers = {16: offers[16], 17: offers[19]}
        updates = {16: updates[16], 17: updates[19]}
    elif defect == "early-ready":
        offers[17] = replace(offers[17], hwe=replace(offers[17].hwe, ready=1))
    elif defect == "owner":
        offers[16] = replace(offers[16], hwe=replace(
            offers[16].hwe, entry=replace(offers[16].hwe.entry, ftq=(0, 1))))
    elif defect == "truncated":
        offers.pop(19)
        updates.pop(19)
    elif defect == "no-decode-recovery":
        offers[18] = replace(offers[18], backend_ready=0, num_out=0)
    elif defect == "wrong-successor":
        offers[16] = replace(offers[16], s1_desc=(BASE, 0, 0, 32, 0))
    elif defect == "s1-vanished":
        offers[17] = replace(offers[17], hwe=replace(offers[17].hwe, s1_valid=0))
    elif defect == "wrong-wrap":
        offers[16] = replace(offers[16], hwe=replace(
            offers[16].hwe, state=replace(offers[16].hwe.state, tail=(0, 47))))
    else:
        offers[17] = replace(offers[17], hwe=replace(offers[17].hwe, s1_valid=0))
    with pytest.raises(AssertionError, match=message):
        check_edges(case, record, samples, offers, updates, release_cycle=17,
                    reason="observed_edges")


def test_control_cannot_claim_upstream_block_without_s1():
    seed113, seed115 = CASES
    record, samples, offers, updates = _witness(seed115)
    for cycle, offer in tuple(offers.items()):
        offers[cycle] = replace(offer, s1_desc=None,
                                hwe=replace(offer.hwe, s1_valid=0, s1_ready=1))
    with pytest.raises(AssertionError, match="active S1 stall window"):
        check_edges(seed115, record, samples, offers, updates, release_cycle=17,
                    reason="observed_edges")
