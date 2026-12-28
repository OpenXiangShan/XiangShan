from __future__ import annotations

from dataclasses import replace

import pytest

from env.model.backend_runtime import CfVecSlotSnapshot
from env.model.vtype import VTypeModel, VTypeState
from tests.py.vtype.support import (
    FocusAcceptTracker,
    validate_focus_accept_binding,
)


def _encode_vsetvli(zimm: int) -> int:
    return ((zimm & 0x7FF) << 20) | (7 << 12) | (1 << 7) | 0x57


def _encode_vsetivli(zimm: int) -> int:
    return 0xC0000000 | ((zimm & 0x3FF) << 20) | (4 << 15) | (7 << 12) | (1 << 7) | 0x57


def _slot(
    instr: int,
    *,
    lane: int = 0,
    ftq_flag: int = 0,
    ftq_value: int = 0,
    ftq_offset: int = 0,
) -> CfVecSlotSnapshot:
    return CfVecSlotSnapshot(
        slot=lane,
        valid=True,
        instr=instr,
        ftq_flag=ftq_flag,
        ftq_value=ftq_value,
        ftq_offset=ftq_offset,
    )


def _capture_identities(tracker: FocusAcceptTracker, pcs: set[int]):
    return {pc: tracker.current_identities[pc] for pc in pcs}


def test_vtype_config_controls_cover_vta_vma_and_legacy_sequence() -> None:
    a = _encode_vsetvli(0x10)
    b = _encode_vsetivli(0x50)
    c = _encode_vsetvli(0xD0)
    config = lambda instr: (instr >> 20) & 0xFF
    assert config(b) ^ config(a) == 0x40  # vta-only change
    assert config(c) ^ config(b) == 0x80  # vma-only change
    assert {instr >> 20 & 0x3F for instr in (a, b, c)} == {0x10}

    model = VTypeModel()
    states = [model.step(instr).vtype for instr in (a, b, c)]
    assert states == [
        VTypeState(False, False, False, 2, 0),
        VTypeState(False, False, True, 2, 0),
        VTypeState(False, True, True, 2, 0),
    ]

    legacy = [0xD0, 0x49, 0x9A]
    legacy_model = VTypeModel()
    legacy_states = [legacy_model.step(_encode_vsetvli(zimm)).vtype for zimm in legacy]
    assert all(not state.illegal for state in legacy_states)
    assert len({state for state in legacy_states}) == 3


def test_same_cycle_first_seen_and_accept_binding_uses_full_identity() -> None:
    pc_b, pc_c = 0x80000100, 0x80000108
    instr_b, instr_c = _encode_vsetivli(0x50), _encode_vsetvli(0xD0)
    slots = {
        pc_b: _slot(instr_b, lane=1, ftq_value=3),
        pc_c: _slot(instr_c, lane=2, ftq_value=3),
    }
    tracker = FocusAcceptTracker()
    events = tracker.observe_cycle(
        7,
        accept_enabled=True,
        flush=False,
        epoch_boundary=False,
        entries=list(slots.items()),
    )
    first_metadata = _capture_identities(tracker, {pc_b, pc_c})
    accepted = validate_focus_accept_binding(
        [(pc_b, instr_b), (pc_c, instr_c)],
        {pc_b: 7, pc_c: 7},
        first_metadata,
        events,
    )
    assert set(accepted) == {pc_b, pc_c}
    assert all(events_item.cycle == 7 for events_item in events)


def test_cross_cycle_first_seen_with_later_unique_accepts() -> None:
    pc_b, pc_c = 0x80000200, 0x80000210
    instr_b, instr_c = _encode_vsetvli(0xD0), _encode_vsetvli(0x9A)
    slot_b, slot_c = _slot(instr_b, lane=0, ftq_value=4), _slot(instr_c, lane=1, ftq_value=4)
    tracker = FocusAcceptTracker()
    events = []
    events.extend(tracker.observe_cycle(
        10, accept_enabled=False, flush=False, epoch_boundary=False,
        entries=[(pc_b, slot_b)],
    ))
    first_metadata = _capture_identities(tracker, {pc_b})
    events.extend(tracker.observe_cycle(
        11, accept_enabled=True, flush=False, epoch_boundary=False,
        entries=[(pc_b, slot_b)],
    ))
    events.extend(tracker.observe_cycle(
        12, accept_enabled=True, flush=False, epoch_boundary=False,
        entries=[(pc_c, slot_c)],
    ))
    first_metadata.update(_capture_identities(tracker, {pc_c}))
    accepted = validate_focus_accept_binding(
        [(pc_b, instr_b), (pc_c, instr_c)],
        {pc_b: 10, pc_c: 12},
        first_metadata,
        events,
    )
    assert accepted[pc_b].cycle == 11
    assert accepted[pc_c].cycle == 12


def test_rejects_out_of_order_first_seen() -> None:
    pc_b, pc_c = 0x80000300, 0x80000304
    instr_b, instr_c = _encode_vsetvli(0xD0), _encode_vsetvli(0x9A)
    slots = {pc_b: _slot(instr_b, lane=1), pc_c: _slot(instr_c, lane=0)}
    tracker = FocusAcceptTracker()
    events = []
    events.extend(tracker.observe_cycle(
        1, accept_enabled=True, flush=False, epoch_boundary=False,
        entries=[(pc_c, slots[pc_c])],
    ))
    first_metadata = _capture_identities(tracker, {pc_c})
    events.extend(tracker.observe_cycle(
        2, accept_enabled=True, flush=False, epoch_boundary=False,
        entries=[(pc_b, slots[pc_b])],
    ))
    first_metadata.update(_capture_identities(tracker, {pc_b}))
    with pytest.raises(AssertionError, match="out-of-order focus first presentation"):
        validate_focus_accept_binding(
            [(pc_b, instr_b), (pc_c, instr_c)],
            {pc_b: 2, pc_c: 1},
            first_metadata,
            events,
        )


def test_rejects_duplicate_and_missing_accepts() -> None:
    pc = 0x80000400
    instr = _encode_vsetvli(0xD0)
    slot = _slot(instr)
    tracker = FocusAcceptTracker()
    duplicate_events = []
    duplicate_events.extend(tracker.observe_cycle(
        1, accept_enabled=True, flush=False, epoch_boundary=False, entries=[(pc, slot)],
    ))
    duplicate_metadata = _capture_identities(tracker, {pc})
    duplicate_events.extend(tracker.observe_cycle(
        2, accept_enabled=True, flush=False, epoch_boundary=False, entries=[(pc, slot)],
    ))
    with pytest.raises(AssertionError, match="duplicate focus accept"):
        validate_focus_accept_binding(
            [(pc, instr)], {pc: 1}, duplicate_metadata, duplicate_events,
        )

    missing_tracker = FocusAcceptTracker()
    missing_events = missing_tracker.observe_cycle(
        3, accept_enabled=False, flush=False, epoch_boundary=False, entries=[(pc, slot)],
    )
    missing_metadata = _capture_identities(missing_tracker, {pc})
    with pytest.raises(AssertionError, match="missing focus accept"):
        validate_focus_accept_binding(
            [(pc, instr)], {pc: 3}, missing_metadata, missing_events,
        )


def test_rejects_owner_and_instruction_mismatch() -> None:
    pc = 0x80000500
    instr = _encode_vsetvli(0xD0)
    slot = _slot(instr, ftq_value=7)
    tracker = FocusAcceptTracker()
    events = tracker.observe_cycle(
        4, accept_enabled=True, flush=False, epoch_boundary=False, entries=[(pc, slot)],
    )
    lane, identity = tracker.current_identities[pc]
    with pytest.raises(AssertionError, match="identity mismatch"):
        validate_focus_accept_binding(
            [(pc, instr)],
            {pc: 4},
            {pc: (lane, replace(identity, ftq_value=6))},
            events,
        )

    wrong_instr = _encode_vsetvli(0x9A)
    wrong_tracker = FocusAcceptTracker()
    wrong_slot = _slot(wrong_instr)
    wrong_events = wrong_tracker.observe_cycle(
        4, accept_enabled=True, flush=False, epoch_boundary=False, entries=[(pc, wrong_slot)],
    )
    wrong_metadata = _capture_identities(wrong_tracker, {pc})
    with pytest.raises(AssertionError, match="instr mismatch"):
        validate_focus_accept_binding(
            [(pc, instr)],
            {pc: 4},
            wrong_metadata,
            wrong_events,
        )


def test_rejects_accept_after_empty_cycle_for_same_tuple() -> None:
    pc = 0x80000580
    instr = _encode_vsetvli(0xD0)
    slot = _slot(instr)
    tracker = FocusAcceptTracker()
    tracker.observe_cycle(
        1, accept_enabled=False, flush=False, epoch_boundary=False, entries=[(pc, slot)],
    )
    first_metadata = _capture_identities(tracker, {pc})
    tracker.observe_cycle(
        2, accept_enabled=False, flush=False, epoch_boundary=False, entries=[],
    )
    events = tracker.observe_cycle(
        3, accept_enabled=True, flush=False, epoch_boundary=False, entries=[(pc, slot)],
    )
    with pytest.raises(AssertionError, match="identity mismatch"):
        validate_focus_accept_binding(
            [(pc, instr)], {pc: 1}, first_metadata, events,
        )


def test_rejects_same_cycle_reverse_lane_accept_order() -> None:
    pc_b, pc_c = 0x800005c0, 0x800005c4
    instr_b, instr_c = _encode_vsetivli(0x50), _encode_vsetvli(0xD0)
    slot_b = _slot(instr_b, lane=0)
    slot_c = _slot(instr_c, lane=1)
    tracker = FocusAcceptTracker()
    tracker.observe_cycle(
        1,
        accept_enabled=False,
        flush=False,
        epoch_boundary=False,
        entries=[(pc_b, slot_b), (pc_c, slot_c)],
    )
    first_metadata = _capture_identities(tracker, {pc_b, pc_c})
    reversed_slot_b = _slot(instr_b, lane=1)
    reversed_slot_c = _slot(instr_c, lane=0)
    events = tracker.observe_cycle(
        2,
        accept_enabled=True,
        flush=False,
        epoch_boundary=False,
        entries=[(pc_c, reversed_slot_c), (pc_b, reversed_slot_b)],
    )
    with pytest.raises(AssertionError, match="out-of-order focus accept order"):
        validate_focus_accept_binding(
            [(pc_b, instr_b), (pc_c, instr_c)],
            {pc_b: 1, pc_c: 1},
            first_metadata,
            events,
        )


def test_epoch_boundary_creates_new_dynamic_sequence_for_same_identity() -> None:
    pc = 0x80000600
    instr = _encode_vsetvli(0x10)
    slot = _slot(instr, ftq_flag=1, ftq_value=2, ftq_offset=3)
    tracker = FocusAcceptTracker()
    first = tracker.observe_cycle(
        1, accept_enabled=True, flush=False, epoch_boundary=False, entries=[(pc, slot)],
    )
    second = tracker.observe_cycle(
        2, accept_enabled=True, flush=True, epoch_boundary=True, entries=[(pc, slot)],
    )
    assert len(first) == 1 and len(second) == 0

    third = tracker.observe_cycle(
        3, accept_enabled=True, flush=False, epoch_boundary=False, entries=[(pc, slot)],
    )
    assert len(third) == 1
    assert first[0].identity.epoch != third[0].identity.epoch
    assert first[0].identity.sequence != third[0].identity.sequence
