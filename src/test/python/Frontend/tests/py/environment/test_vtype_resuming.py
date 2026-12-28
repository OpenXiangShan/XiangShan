"""Synthetic pre-rise samples only. No Frontend instance or DUT fixture."""

from dataclasses import fields, replace
from types import SimpleNamespace

import pytest

from env.model.backend_runtime import CfVecSlotSnapshot
from env.support import fold_pc
from tests.py.vtype.resuming import (
    ResumeBeat, ResumeSlot, check_resume_hold, check_resume_window, resume_sampler,
)


def _row(cycle, pcs=(), **controls):
    # 0x102 and 0x108 are RVC. Cross the FTQ wrap at 0x108.
    slots = [ResumeSlot(i) for i in range(8)]
    for i, pc in enumerate(pcs):
        rvc = pc in (0x102, 0x108)
        owner = 127 if pc < 0x108 else 0
        offset = (pc - (0x100 if owner else 0x108)) // 2 + int(not rvc)
        slots[i] = ResumeSlot(
            i, valid=True, foldpc=fold_pc(pc), instr=0x13, is_rvc=rvc,
            ftq_flag=owner >> 6, ftq_value=owner & 63, ftq_offset=offset,
            specvtype_vma=i == 0, vtype_vta=i == 1,
            ftq_write=(owner >> 6, owner & 63, 0x100 if owner else 0x108),
        )
    return ResumeBeat(cycle, slots=tuple(slots), bypass=False, **controls)


def _deq(row):
    return tuple((s.ftq_flag, s.ftq_value, s.ftq_offset, s.foldpc, s.is_rvc, s.instr)
                 for s in row.slots if s.valid)


def _trace(held=(0x102, 0x104), new=(0x108, 0x10A, 0x10E)):
    pre = _row(0, held, resuming=False, accept=False, queued=0, num_out=0)
    first = replace(pre, cycle=1, resuming=True, accept=True, enqueued=True)
    second = replace(first, cycle=2, queued=len(new), enqueued=False)
    after = _row(4, new, resuming=False, accept=False, queued=0, num_out=0)
    release = replace(second, cycle=3, resuming=False, num_out=len(new), deq=_deq(after))
    return [pre, first, second, release, after]


def _check(rows):
    return check_resume_window(rows[0], rows[1:-2], rows[-2], rows[-1])


def _lane(row, lane, **changes):
    slots = list(row.slots)
    slots[lane] = replace(slots[lane], **changes)
    return replace(row, slots=tuple(slots))


def test_resume_018_needs_a_real_prefix_even_when_queued():
    rows = _trace()
    rows[1] = _lane(rows[1], 6, instr=0x57, ftq_flag=1, vtype_vma=True)
    rows[3] = _lane(rows[3], 7, instr=0xDEAD)
    assert _check(rows) == {"018", "019"}
    assert check_resume_hold(rows[0], [replace(r, queued=0, enqueued=False) for r in rows[1:3]],
                             replace(rows[3], queued=0, num_out=0, deq=()))
    assert _check(_trace(held=())) == {"019"}
    assert _check(_trace(held=(), new=(0x142,))) == {"019"}
    for index in (1, 2):
        changed = rows.copy()
        changed[index] = replace(rows[index], accept=False)
        assert _check(changed) == {"019"}
    rows[1] = replace(rows[1], enqueued=False)
    assert _check(rows) == {"018"}


@pytest.mark.parametrize("held", [(), (0x102, 0x104)])
@pytest.mark.parametrize("index", [1, 2])
@pytest.mark.parametrize("change", [dict(num_out=1), dict(bypass=True), dict(deq=((1,),))])
def test_no_dequeue_even_without_held(held, index, change):
    rows = _trace(held)
    rows[index] = replace(rows[index], **change)
    with pytest.raises(AssertionError, match="dequeue"):
        _check(rows)


@pytest.mark.parametrize("index", [1, 2, 3])
@pytest.mark.parametrize("change", [dict(instr=0x93), dict(vtype_vma=True), dict(specvtype_vma=False),
                                     dict(ftq_flag=0), dict(valid=False)])
def test_all_held_lanes_stable_through_t(index, change):
    rows = _trace()
    rows[index] = _lane(rows[index], 0, **change)
    with pytest.raises(AssertionError):
        _check(rows)


@pytest.mark.parametrize("new", [
    (0x102, 0x104), (0x104, 0x108), (0x108, 0x108), (0x10A, 0x108),
    (0x10A, 0x10E), (0x108, 0x10E), (0x108, 0x10A, 0x108),
])
def test_reject_old_duplicate_reverse_and_skipped_even_if_deq_agrees(new):
    with pytest.raises(AssertionError, match="nonsequential PC"):
        _check(_trace(new=new))


@pytest.mark.parametrize("held", [(), (0x102, 0x104)])
def test_release_is_bound_to_queue_data_and_owner(held):
    for change in (dict(ftq_flag=1), dict(instr=0x93), dict(ftq_offset=5), dict(is_rvc=False)):
        rows = _trace(held)
        rows[-1] = _lane(rows[-1], 0, **change)
        with pytest.raises(AssertionError, match="dequeued|FTQ"):
            _check(rows)
        rows[-2] = replace(rows[-2], deq=_deq(rows[-1]))
        if "ftq_flag" in change or "ftq_offset" in change:
            with pytest.raises(AssertionError, match="FTQ"):
                _check(rows)


@pytest.mark.parametrize("index,change", [
    (0, dict(resuming=True)), (1, dict(resuming=False)), (2, dict(resuming=False)),
    (3, dict(queued=0)), (3, dict(num_out=0)), (3, dict(num_out=2)), (3, dict(accept=False)),
    (3, dict(bypass=True)), (4, dict(cycle=5)), (4, dict(resuming=True)),
    (4, dict(slots=tuple(ResumeSlot(i) for i in range(8)))),
])
def test_no_early_late_or_vacuous_release(index, change):
    rows = _trace()
    rows[index] = replace(rows[index], **change)
    with pytest.raises(AssertionError):
        _check(rows)


def _partial_pre_fill():
    rows = _trace(new=(0x108, 0x10A, 0x10E, 0x112, 0x116, 0x11A, 0x11E, 0x122))
    rows[0] = _row(0, (0x102,), resuming=False, accept=False, queued=1, num_out=1,
                   deq=_deq(rows[1])[1:])
    rows[2] = replace(rows[2], queued=15)
    rows[3] = replace(rows[3], queued=15)
    return rows


def test_full_eight_lane_release_and_partial_pre_fill():
    rows = _partial_pre_fill()
    assert _check(rows) == {"018", "019"}
    rows[4] = _lane(rows[4], 7, instr=0x93)
    with pytest.raises(AssertionError, match="dequeued"):
        _check(rows)


@pytest.mark.parametrize("change", [
    dict(instr=0x93), dict(ftq_flag=0), dict(ftq_value=62), dict(ftq_offset=4), dict(is_rvc=True),
])
def test_stable_pre_fill_must_be_the_actual_dequeue(change):
    rows = _partial_pre_fill()
    assert rows[0].deq[0][-1] == 0x13
    for i in (1, 2, 3):
        rows[i] = _lane(rows[i], 1, **change)
    with pytest.raises(AssertionError, match="refill|FTQ"):
        _check(rows)


def test_partial_pre_fill_without_dequeue_cannot_qualify():
    rows = _partial_pre_fill()
    rows[0] = replace(rows[0], deq=())
    with pytest.raises(AssertionError, match="refill"):
        _check(rows)


def test_empty_pre_fill_only_qualifies_for_release():
    rows = _partial_pre_fill()
    rows[0] = _row(0, (), resuming=False, accept=False, queued=2, num_out=2, deq=_deq(rows[1]))
    assert _check(rows) == {"019"}
    rows[0] = replace(rows[0], deq=rows[0].deq[::-1])
    with pytest.raises(AssertionError, match="refill"):
        _check(rows)


@pytest.mark.parametrize("fault", ["missing", "extra", "reversed", "foldpc", "bypass", "short_queue", "underfill"])
def test_pre_fill_matches_each_dequeue_in_order(fault):
    rows = _trace(held=(0x102, 0x104, 0x108), new=(0x10A, 0x10E))
    suffix = _deq(rows[1])[1:]
    rows[0] = _row(0, (0x102,), resuming=False, accept=False, queued=2, num_out=2, deq=suffix)
    assert _check(rows) == {"018", "019"}
    changed = {
        "missing": dict(deq=suffix[:1]), "extra": dict(deq=suffix + suffix[:1]),
        "reversed": dict(deq=suffix[::-1]),
        "foldpc": dict(deq=(suffix[0], (*suffix[1][:3], suffix[1][3] ^ 1, *suffix[1][4:]))),
        "bypass": dict(bypass=True), "short_queue": dict(queued=1), "underfill": dict(queued=3),
    }
    rows[0] = replace(rows[0], **changed[fault])
    with pytest.raises(AssertionError, match="refill"):
        _check(rows)


@pytest.mark.parametrize("pcs", [
    (0x102, 0x108, 0x10A), (0x102, 0x104, 0x104), (0x102, 0x104, 0x102), (0x102, 0x104, 0x10A),
])
def test_pre_fill_order_checked_before_018_even_if_deq_agrees(pcs):
    rows = _trace(held=pcs)
    rows[0] = _row(0, (0x102,), resuming=False, accept=False, queued=2, num_out=2,
                   deq=_deq(rows[1])[1:])
    with pytest.raises(AssertionError, match="nonsequential PC"):
        check_resume_hold(rows[0], rows[1:3], rows[3])


def test_previous_accept_cannot_be_reused_as_held():
    rows = _trace()
    rows[0] = replace(rows[0], accept=True)
    with pytest.raises(AssertionError, match="previously accepted"):
        _check(rows)
    rows[0] = _row(0, resuming=False, accept=True, queued=2, num_out=2, deq=_deq(rows[1]))
    assert _check(rows) == {"019"}


def test_one_high_or_gap_or_hole_cannot_qualify():
    pre, first, second, release, after = _trace()
    with pytest.raises(AssertionError, match="two-rise"):
        _check([pre, first, replace(release, cycle=2), replace(after, cycle=3)])
    with pytest.raises(AssertionError, match="hole"):
        _check([pre, first, second, release, _lane(after, 1, valid=False)])
    with pytest.raises(AssertionError, match="boundary"):
        _check([pre, first, replace(second, cycle=3), release, after])


@pytest.mark.parametrize("index", range(5))
def test_boundaries_do_not_stitch_windows(index):
    for boundary in ("reset", "flush", "redirect", "replay", "walk", "walkToArch", "commit", "hasVsetvl"):
        rows = _trace()
        rows[index] = replace(rows[index], boundary=boundary)
        with pytest.raises(AssertionError):
            _check(rows)


def _sampler(old):
    falling, pins = [], {}
    proofs = {63: (1, 0x100, -1), 0: (0, 0x108, -1)}
    # Present only the global monitor fields. The three extra signals must be sampled.
    slots = tuple(CfVecSlotSnapshot(**{f.name: getattr(s, f.name) for f in fields(CfVecSlotSnapshot)})
                  for s in old.slots)
    snapshot = SimpleNamespace(cycle=old.cycle - 1, slots=slots)
    dut = SimpleNamespace(StepFal=falling.append, GetInternalSignal=pins.get)
    env = SimpleNamespace(dut=dut, current_cycle=snapshot.cycle, observed_cfvec_pc=old.pcs.__getitem__,
                          backend_model=SimpleNamespace(_ftq_write_proof_by_value=proofs),
                          monitor=SimpleNamespace(cycle_snapshot=SimpleNamespace(cfvec=snapshot)))

    def step(_):
        falling[0](env.current_cycle + 1)
        env.current_cycle += 1
        pins["inner_ibuffer.numOut"].value = 7
        env.monitor.cycle_snapshot.cfvec = SimpleNamespace(cycle=env.current_cycle, slots=slots)

    env.step = step
    for path in ("reset", "io_flush", "io_fromBackend_walkVType_valid", "io_fromBackend_walkToArchVType",
                 "io_fromBackend_commitVType_vtype_valid", "io_fromBackend_commitVType_hasVsetvl",
                 "numOut", "numValid", "useBypass", "io_in_valid", *(f"deqEntries_{i}_valid" for i in range(8))):
        pins["inner_ibuffer." + path] = SimpleNamespace(value=0)
    for path in ("io_backend_toFtq_redirect_valid", "inner_ifu.io_fromFtq_redirect_valid",
                 "inner_ifu.io_toFtq_wbRedirect_valid", "inner_ifu.uncacheNeedResend", "inner_ifu.s0_flushFromBpu"):
        pins[path] = SimpleNamespace(value=0)
    pins["inner_ibuffer.io_fromBackend_resumingVType"] = SimpleNamespace(value=int(old.resuming))
    pins["inner_ibuffer.io_fromBackend_decodeCanAccept"] = SimpleNamespace(value=int(old.accept))
    for lane in range(8):
        for name in ("trigger", "backendException", "satpFlushFirstFetchFault"):
            pins[f"io_backend_cfVec_{lane}_bits_{name}"] = SimpleNamespace(value=0)
    return resume_sampler(env), pins, proofs


def test_sampler_uses_pre_rise_payload_and_requires_live_probes():
    old = _trace()[1]
    capture, pins, _ = _sampler(old)
    assert capture() == replace(old, enqueued=False)
    pins["inner_ibuffer.numOut"].value = None
    with pytest.raises(AssertionError, match="required DUT signal"):
        capture()


@pytest.mark.parametrize("index", [0, 1, 2, 3])
@pytest.mark.parametrize("field,value", [("trigger", 8), ("backendException", 1), ("satpFlushFirstFetchFault", 1)])
def test_sampled_valid_metadata_must_hold(index, field, value):
    rows = _trace()
    capture, pins, _ = _sampler(rows[index])
    pins[f"io_backend_cfVec_1_bits_{field}"].value = value
    rows[index] = replace(rows[index], slots=capture().slots)
    with pytest.raises(AssertionError, match="held"):
        _check(rows)


def test_inactive_metadata_is_ignored_and_valid_metadata_required():
    old = _trace()[1]
    capture, pins, _ = _sampler(old)
    pins["io_backend_cfVec_7_bits_trigger"].value = 15
    assert capture().slots == old.slots
    pins["io_backend_cfVec_1_bits_backendException"].value = None
    with pytest.raises(AssertionError, match="required DUT signal"):
        capture()


@pytest.mark.parametrize("index", range(5))
def test_native_bpu_flush_breaks_resume_window(index):
    rows = _trace()
    capture, pins, _ = _sampler(rows[index])
    pins["inner_ifu.s0_flushFromBpu"].value = 1
    rows[index] = replace(rows[index], boundary=capture().boundary)
    with pytest.raises(AssertionError):
        _check(rows)


def test_empty_held_single_new_rejects_joint_deq_and_output_flag_flip():
    rows = _trace(held=(), new=(0x108,))
    assert _check(rows) == {"019"}
    rows[-1] = _lane(rows[-1], 0, ftq_flag=1)
    rows[-2] = replace(rows[-2], deq=_deq(rows[-1]))
    with pytest.raises(AssertionError, match="FTQ"):
        _check(rows)


def test_sampler_single_new_lane_with_real_ftq_write():
    rows = _trace(held=(), new=(0x108,))
    capture, _, _ = _sampler(rows[-1])
    rows[-1] = capture()
    assert _check(rows) == {"019"}


@pytest.mark.parametrize("proof", [None, (1, 0x108, 0), (0, 0x108, 4), (0, 0x10A, 0)])
def test_sampler_cannot_use_value_only_pc_for_single_new_lane(proof):
    rows = _trace(held=(), new=(0x108,))
    capture, _, proofs = _sampler(rows[-1])
    proofs[0] = proof
    with pytest.raises(AssertionError, match="FTQ"):
        rows[-1] = capture()
        _check(rows)
