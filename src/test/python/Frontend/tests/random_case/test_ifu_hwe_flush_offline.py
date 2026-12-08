from dataclasses import replace

import pytest

from .ifu_hwe_flush import CASES, Edge, TargetPayload, check_flush
from tests.random_case.ifu_hwe_pressure import BASE, QueueEntry, QueueState, TARGET
from tests.random_case.ifu_priority import ExceptionType, WindowIdentity


OLD = QueueEntry(0x13, 0, (0, 1), 23)
EMPTY = QueueEntry(0, 0, (0, 0), 0)
TARGET_ENTRY = QueueEntry(0x00010000, 1, (0, 2), 0)


def witness():
    case = CASES[0]
    ready = QueueState(47, case.queue_tail_before, (0, 8), 0, case.queue_tail_before, 5, OLD)
    # firstException index/type are architecturally live only with valid=1.
    stale_metadata = replace(ready, first_exception_index=(1, 39), first_exception_type=0)
    reset = QueueState(0, (0, 0), (0, 0), 0, (0, 0), 0, EMPTY)
    payload = TargetPayload(8, 8, 5, 8, 3, TARGET, (0, 2), 0, 0x00010000, 1, 0)
    edges = [
        Edge(10, 1, 0, 0, 0, 0, 0, 0, 0, None, None, payload, ready, (1,) * 8, ready, (1,) * 8),
        Edge(11, 1, 0, 0, 0, 0, 0, 0, 0, None, None, payload, stale_metadata,
             (1,) * 8, stale_metadata, (1,) * 8),
        Edge(12, 1, 0, 0, 0, 0, 0, 0, 0, None, None, payload, stale_metadata,
             (1,) * 8, stale_metadata, (1,) * 8),
        Edge(13, 1, 0, 0, 0, 0, 0, 0, 0, None, None, payload, stale_metadata,
             (1,) * 8, stale_metadata, (1,) * 8),
        Edge(14, 1, 0, 0, 0, 1, 1, 0, 0, (0, 0), case.redirect_pc, payload, stale_metadata,
             (1,) * 8, stale_metadata, (1,) * 8),
        Edge(15, 0, 1, 1, 1, 0, 0, 1, 0, None, None, None, stale_metadata,
             (1,) * 8, reset, (0,) * 8),
    ]
    discarded = [(WindowIdentity(3, ((0, 2),)), 14, "s2 flush")]
    return case, edges, discarded


def test_flush_contract_accepts_held_target_and_clears_state():
    case, edges, discarded = witness()
    proof = check_flush(case, edges, discarded, inject_after_cycle=11)
    assert proof["hold_cycles"] == [10, 11]
    assert proof["redirect_cycle"] == 14
    assert proof["redirect_latency"] == 3
    assert proof["target_discard_cycle"] == proof["redirect_cycle"] == 14
    assert proof["ifu_flush_cycle"] == proof["ibuffer_flush_cycle"] == 15
    assert proof["post_flush_effective_cycle"] == 15
    assert proof["target_physical_write"] is False
    assert proof["bin_943_condition_met"] is True


@pytest.mark.parametrize(("defect", "message"), [
    ("no-hold", "did not remain held"),
    ("wrong-owner", "no causally bound redirect/flush pair"),
    ("wrong-target-owner", "target payload owner or lane mismatch"),
    ("wrong-redirect-class", "no causally bound redirect/flush pair"),
    ("leaked-interface", "IFU/IBuffer flush was not the next phase"),
    ("slow-redirect", "drive/FTQ register phases"),
    ("truncated", "no causally bound redirect/flush pair"),
    ("early-write", "held Hwe physically accepted before flush"),
    ("invalid-metadata-only", None),
    ("valid-exception-metadata-change", "target changed before redirect"),
    ("wrong-discard-owner", "recorded exactly once"),
    ("wrong-discard-cycle", "redirect-invalidating edge"),
    ("stale-exception", "flush left stale firstException"),
    ("duplicate-discard", "recorded exactly once"),
    ("restored-target", "flushed target owner appeared in a physical slot"),
])
def test_flush_contract_fails_closed(defect, message):
    case, edges, discarded = witness()
    if defect == "no-hold":
        for index in range(4):
            edges[index] = replace(edges[index], target_valid=0)
    elif defect == "wrong-owner":
        edges[4] = replace(edges[4], redirect_source=(0, 2))
    elif defect == "wrong-target-owner":
        edges[0] = replace(edges[0], payload=replace(edges[0].payload, ftq=(0, 1)))
    elif defect == "wrong-redirect-class":
        edges[4] = replace(edges[4], redirect_is_ctrl=0)
    elif defect == "leaked-interface":
        edges[4] = replace(edges[4], s2_flush=1)
    elif defect == "slow-redirect":
        edges[4] = replace(edges[4], cycle=15)
        edges[5] = replace(edges[5], cycle=16)
    elif defect == "truncated":
        edges.pop()
    elif defect == "early-write":
        edges[2] = replace(edges[2], target_ready=1)
    elif defect == "invalid-metadata-only":
        pass
    elif defect == "valid-exception-metadata-change":
        edges[1] = replace(edges[1], pre=replace(
            edges[0].pre, first_exception_valid=1,
            first_exception_index=(1, 7), first_exception_type=int(ExceptionType.HARDWARE),
        ))
    elif defect == "wrong-discard-owner":
        discarded = [(WindowIdentity(3, ((0, 3),)), 14, "s2 flush")]
    elif defect == "wrong-discard-cycle":
        discarded = [(WindowIdentity(3, ((0, 2),)), 13, "s2 flush")]
    elif defect == "stale-exception":
        edges[-1] = replace(edges[-1], post=replace(edges[-1].post, first_exception_valid=1))
    elif defect == "duplicate-discard":
        discarded = [*discarded, discarded[0]]
    else:
        restored = replace(edges[-1], cycle=16, target_valid=1, target_ready=1,
                           post=replace(edges[-1].post, count=1, tail=(0, 1),
                                        first_exception_valid=1, first_exception_type=5,
                                        entry=TARGET_ENTRY), post_output_valid=(1,) * 8)
        edges.append(restored)
    if message is None:
        check_flush(case, edges, discarded, inject_after_cycle=11)
        return
    with pytest.raises(AssertionError, match=message):
        check_flush(case, edges, discarded, inject_after_cycle=11)


def test_candidate_seed_and_control_are_fixed_and_distinct():
    flush, control = CASES
    assert flush.seed == 201 and flush.flush
    assert control.seed == 202 and not control.flush
    assert flush.redirect_pc == BASE + 0x100
    assert flush.image != control.image
    assert flush.queue_tail_before == control.queue_tail_before == (1, 7)
    assert flush.enqueue_slot == control.enqueue_slot == 7


def test_reset_flush_cannot_end_or_validate_the_candidate():
    case, edges, discarded = witness()
    pre = edges[0].pre
    reset_flush = Edge(2, 0, 1, 1, 1, 0, 0, 1, 0, None, None, None,
                       pre, (0,) * 8, replace(pre, count=0, tail=(0, 0), head=(0, 0),
                                               first_exception_valid=0, entry=EMPTY), (0,) * 8)
    proof = check_flush(case, [reset_flush, *edges], discarded, inject_after_cycle=11)
    assert proof["redirect_cycle"] == 14
    assert proof["ifu_flush_cycle"] == proof["ibuffer_flush_cycle"] == 15
