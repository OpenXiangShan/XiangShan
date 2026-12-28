"""Edge samples for DLV-IB-VTYPE-018/019. A row is the state *before* its rise."""

from dataclasses import dataclass
from typing import Sequence

from env.agents.backend_agent import BackendAgent
from env.model.backend_runtime import CfVecSlotSnapshot
from env.support.pc_utils import pc_from_ftq_start, require_matching_foldpc
from tests.py.support.dut_support import read_dut_signal


@dataclass(frozen=True)
class ResumeSlot(CfVecSlotSnapshot):
    """Additional evidence local to 018/019. Keep the shared monitor unchanged."""
    trigger: int = 0
    backend_exception: int = 0
    satp_flush_first_fetch_fault: int = 0
    # Flag, value and start PC from the native FTQ write, independent of deq/cfVec.
    ftq_write: tuple[int, int, int] | None = None

    def checked_pc(self) -> int:
        assert self.ftq_write and self.ftq_write[:2] == (self.ftq_flag, self.ftq_value), (
            "unproven FTQ owner", self.slot, self.ftq_write, self.ftq_flag, self.ftq_value)
        pc = pc_from_ftq_start(self.ftq_write[2], self.ftq_offset, self.is_rvc)
        return require_matching_foldpc(pc & ((1 << BackendAgent._PC_BITS) - 1), self.foldpc)


@dataclass(frozen=True)
class ResumeBeat:
    cycle: int
    resuming: bool
    accept: bool
    queued: int
    num_out: int
    bypass: bool
    slots: tuple[ResumeSlot, ...]
    # The valid deqEntries at t are the expected registered identities at t+1.
    deq: tuple[tuple[int, ...], ...] = ()
    boundary: str = ""
    enqueued: bool = False

    @property
    def pcs(self) -> tuple[int, ...]:
        return tuple(slot.checked_pc() for slot in self.slots if slot.valid)

    def prefix(self) -> tuple[tuple[int, ResumeSlot], ...]:
        valid = tuple(slot for slot in self.slots if slot.valid)
        assert len(self.slots) == 8 and valid == self.slots[:len(valid)], (self.cycle, "cfVec hole")
        for lane, slot in enumerate(valid):
            assert slot.slot == lane, (self.cycle, "lane index", lane, slot)
        return tuple(zip(self.pcs, valid))


def _identity(slot: CfVecSlotSnapshot) -> tuple[int, ...]:
    return slot.ftq_flag, slot.ftq_value, slot.ftq_offset, slot.foldpc, slot.is_rvc, slot.instr


def _check_order(stream):
    for (pc, slot), (next_pc, nxt) in zip(stream, stream[1:]):
        assert next_pc == pc + (2 if slot.is_rvc else 4), ("nonsequential PC", pc, next_pc)
        owner = slot.ftq_flag * 64 + slot.ftq_value
        successor = nxt.ftq_flag * 64 + nxt.ftq_value
        if owner == successor:
            assert nxt.ftq_offset == slot.ftq_offset + (1 if nxt.is_rvc else 2), "wrong FTQ offset"
        else:
            assert successor == (owner + 1) % 128, "nonsequential FTQ owner"


def check_resume_hold(pre: ResumeBeat, high: Sequence[ResumeBeat], release: ResumeBeat) -> bool:
    """Check through t, returning 018 eligibility independently of queue occupancy."""
    assert len(high) >= 2 and not pre.resuming and not release.resuming, "need a two-rise resume window"
    assert not pre.boundary, (pre.cycle, pre.boundary)
    before = pre.prefix()
    held = high[0].prefix()
    if pre.accept:
        # The previous prefix has already been consumed. It cannot become held again.
        assert len(held) == pre.num_out, "reused previously accepted slot"
        if not pre.bypass:
            assert tuple(_identity(slot) for _, slot in held) == pre.deq, "wrong pre-edge dequeue"
        _check_order(before + held)
    else:
        # A previously stalled partial prefix may have been filled on the pre-edge.
        assert held[:len(before)] == before, "lost pre-held slot"
        suffix = held[len(before):]
        assert not pre.bypass and len(suffix) == pre.num_out == min(8 - len(before), pre.queued), (
            "wrong stalled refill count", len(suffix), pre.num_out, pre.queued)
        assert tuple(_identity(slot) for _, slot in suffix) == pre.deq, "wrong stalled refill dequeue"
        _check_order(held)
    for index, beat in enumerate((*high, release), 1):
        assert beat.cycle == pre.cycle + index and not beat.boundary, (beat.cycle, "boundary", beat.boundary)
        if index <= len(high):
            assert beat.resuming, (beat.cycle, "early release")
            assert beat.num_out == 0 and not beat.bypass and not beat.deq, (beat.cycle, "resume dequeue/bypass")
        assert beat.prefix() == held, (beat.cycle, "held prefix changed")
    return bool(before) and not pre.accept and all(beat.accept for beat in high)


def check_resume_window(
    pre: ResumeBeat, high: Sequence[ResumeBeat], release: ResumeBeat, after: ResumeBeat,
) -> set[str]:
    """Check both transitions. Only credit 019 with actual input during resume."""
    held_018 = check_resume_hold(pre, high, release)
    assert not release.resuming and release.accept and not release.boundary, "invalid release edge"
    assert not release.bypass and release.queued > 0, "release requires a nonempty queue"
    assert release.num_out == min(8, release.queued), "wrong release numOut"
    assert after.cycle == release.cycle + 1 and not after.boundary and not after.resuming, "invalid t+1"
    held, new = release.prefix(), after.prefix()
    assert len(new) == release.num_out, "missing or extra t+1 lanes"
    assert tuple(_identity(slot) for _, slot in new) == release.deq, "t+1 differs from dequeued owners/data"
    # With no held tail the first comparison is between the first two new PCs.
    _check_order(held + new)
    witnessed = {"018"} if held_018 else set()
    if any(beat.enqueued for beat in high):
        witnessed.add("019")
    return witnessed


def resume_sampler(env):
    """Pair settled controls and deqEntries with the cfVec registered on the preceding rise."""
    def read(path):
        return read_dut_signal(env, ("Frontend_top.Frontend." + path, path), required=True)

    def ib(name):
        return read("inner_ibuffer." + name)

    def resume_slot(slot, cycle):
        if not slot.valid:
            return ResumeSlot(slot.slot)
        # The general PC resolver also accepts value-only history. Here the
        # actual write must prove this generation even for a single new lane.
        proof = env.backend_model._ftq_write_proof_by_value.get(slot.ftq_value)
        assert proof is not None and proof[2] <= cycle, ("missing FTQ write", cycle, slot.ftq_value)
        base = f"io_backend_cfVec_{slot.slot}_bits_"
        return ResumeSlot(
            **vars(slot), ftq_write=(proof[0], slot.ftq_value, proof[1]),
            trigger=read(base + "trigger"), backend_exception=read(base + "backendException"),
            satp_flush_first_fetch_fault=read(base + "satpFlushFirstFetchFault"),
        )

    def sample(cycle):
        cf = env.monitor.cycle_snapshot.cfvec
        assert cf.cycle == cycle - 1, "stale cfVec snapshot"
        boundary = next((path for path in (
            "inner_ibuffer.reset", "inner_ibuffer.io_flush", "io_backend_toFtq_redirect_valid",
            "inner_ifu.io_fromFtq_redirect_valid", "inner_ifu.io_toFtq_wbRedirect_valid",
            "inner_ifu.s0_flushFromBpu", "inner_ifu.uncacheNeedResend", "inner_ibuffer.io_fromBackend_walkVType_valid",
            "inner_ibuffer.io_fromBackend_walkToArchVType", "inner_ibuffer.io_fromBackend_commitVType_vtype_valid",
            "inner_ibuffer.io_fromBackend_commitVType_hasVsetvl",
        ) if read(path)), "")
        lanes = [i for i in range(8) if ib(f"deqEntries_{i}_valid")]
        assert lanes == list(range(len(lanes))), (cycle, "deqEntries hole")
        deq = tuple(tuple(ib(f"deqEntries_{i}_bits_{name}") for name in (
            "ftqPtr_flag", "ftqPtr_value", "instrEndOffset", "foldpc", "isRvc", "inst",
        )) for i in lanes)
        return ResumeBeat(
            cycle=cycle, resuming=bool(ib("io_fromBackend_resumingVType")),
            accept=bool(ib("io_fromBackend_decodeCanAccept")), queued=ib("numValid"),
            num_out=ib("numOut"), bypass=bool(ib("useBypass")),
            slots=tuple(resume_slot(s, cf.cycle) for s in cf.slots),
            deq=deq, boundary=boundary,
            enqueued=bool(ib("io_in_valid") and ib("io_in_ready") and
                          (ib("io_in_bits_valid") & ib("io_in_bits_enqEnable"))),
        )

    pending = None

    def before_rise(cycle):
        if pending is not None:
            try:
                pending.append(sample(int(cycle)))
            except Exception as exc:
                pending.append(exc)

    env.dut.StepFal(before_rise)

    def step():
        nonlocal pending
        pending = []
        try:
            env.step(1)
            assert len(pending) == 1, "expected one falling-edge sample"
            row = pending[0]
            if isinstance(row, Exception):
                raise row
            assert row.cycle == env.current_cycle, "wrong falling-edge phase"
            return row
        finally:
            pending = None

    return step
