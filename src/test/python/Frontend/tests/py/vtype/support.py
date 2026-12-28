"""Bare-mode program placement for directed VType tests."""

from collections import defaultdict
from dataclasses import dataclass
import random
from itertools import product
from typing import Iterable, Mapping, Sequence

from env.support import random_pc, record_scenario, scenario_rng


def make_vtype_stream_program(rng: random.Random):
    kinds = ("vsetvli", "vsetivli", "vsetvli_reserved", "vsetivli_reserved")
    pairs = list(product(kinds, repeat=2))
    rng.shuffle(pairs)
    cases = [kind for pair in pairs for kind in pair]
    tail = ((["vsetvli", "vsetivli"] * 14) + (["vsetvli_reserved", "vsetivli_reserved"] * 2)) * rng.randint(32, 48)
    rng.shuffle(tail)
    cases.extend(tail)
    program = []
    gaps = []
    for kind in cases:
        zimm = rng.randrange(4) | (rng.randrange(4) << 3) | (rng.randrange(4) << 6)
        if kind.endswith("_reserved"):
            zimm |= 1 << 8
        rd, operand = rng.randrange(1, 32), rng.randrange(1, 32)
        program.append(
            (0xC0000000 if kind.startswith("vsetivli") else 0)
            | (zimm << 20) | (operand << 15) | (7 << 12) | (rd << 7) | 0x57
        )
        if not gaps:
            gaps = list(range(6))
            rng.shuffle(gaps)
        program.extend([0x13] * gaps.pop())
    return program + [0x13], cases


def make_vtype_followup_program(rng: random.Random) -> list[int]:
    program = []
    shapes = []
    for _ in range(rng.randint(32, 48)):
        if not shapes:
            shapes = [
                (immediate, setting)
                for immediate in (False, True) for setting in (0xD0, 0x49, 0x9A, 0x149)
            ]
            rng.shuffle(shapes)
        immediate, setting = shapes.pop()
        rd, operand = rng.randint(1, 31), rng.randint(1, 31)
        program.append(
            (0xC0000000 if immediate else 0) | (setting << 20) | (operand << 15) | (7 << 12) | (rd << 7) | 0x57
        )
    return program + [0x00000013]


@dataclass(frozen=True)
class FocusIdentity:
    epoch: int
    sequence: int
    ftq_flag: int
    ftq_value: int
    ftq_offset: int
    pc: int
    instr: int


@dataclass(frozen=True)
class FocusAcceptObservation:
    cycle: int
    lane: int
    identity: FocusIdentity


class FocusAcceptTracker:
    """Bind one accepted cfVec occurrence to its first-presentation identity.

    The caller keeps the existing first-seen observer.  This tracker only
    supplies the dynamic identity of focus accepts: epoch changes at a
    redirect/flush boundary and the monotonic sequence distinguishes a reused
    owner/offset/PC/instr tuple from a later occurrence.
    """

    def __init__(self) -> None:
        self.epoch = 0
        self._next_sequence = 0
        self._active: dict[tuple[int, int, int, int, int], FocusIdentity] = {}
        self.current_identities: dict[int, tuple[int, FocusIdentity]] = {}

    def observe_cycle(
        self,
        cycle: int,
        *,
        accept_enabled: bool,
        flush: bool,
        epoch_boundary: bool,
        entries: Iterable[tuple[int, object]],
    ) -> tuple[FocusAcceptObservation, ...]:
        if epoch_boundary:
            self.epoch += 1
            self._active.clear()
            if flush:
                self.current_identities = {}
                return ()

        self.current_identities = {}
        seen_bases: set[tuple[int, int, int, int, int]] = set()
        events: list[FocusAcceptObservation] = []
        for pc, slot in entries:
            if not bool(getattr(slot, "valid", False)):
                continue
            lane = int(getattr(slot, "slot", 0))
            base = (
                int(getattr(slot, "ftq_flag", 0)),
                int(getattr(slot, "ftq_value", 0)),
                int(getattr(slot, "ftq_offset", 0)),
                int(pc),
                int(getattr(slot, "instr", 0)),
            )
            identity = self._active.get(base)
            if identity is None:
                self._next_sequence += 1
                identity = FocusIdentity(self.epoch, self._next_sequence, *base)
                self._active[base] = identity
            seen_bases.add(base)
            self.current_identities[int(pc)] = (lane, identity)
            if accept_enabled and not flush:
                events.append(FocusAcceptObservation(int(cycle), lane, identity))

        # A gap means the next appearance is a new dynamic occurrence.  A
        # held/presented slot keeps the same identity across adjacent cycles.
        self._active = {
            base: identity for base, identity in self._active.items() if base in seen_bases
        }
        return tuple(events)


def validate_focus_accept_binding(
    focus_entries: Sequence[tuple[int, int]],
    first_seen: Mapping[int, int],
    first_metadata: Mapping[int, tuple[int, FocusIdentity]],
    accept_events: Sequence[FocusAcceptObservation],
) -> dict[int, FocusAcceptObservation]:
    """Require exactly one identity-matched accept for every focus item."""

    focus_pcs = [int(pc) for pc, _instr in focus_entries]
    if len(focus_pcs) != len(set(focus_pcs)):
        raise AssertionError("focus entries require unique PCs for first-seen binding")
    focus_by_pc = {int(pc): int(instr) for pc, instr in focus_entries}

    events_by_pc: dict[int, list[FocusAcceptObservation]] = defaultdict(list)
    for event in accept_events:
        identity = event.identity
        expected_instr = focus_by_pc.get(identity.pc)
        if expected_instr is None:
            continue
        if identity.instr != expected_instr:
            raise AssertionError(
                f"focus accept instr mismatch pc=0x{identity.pc:x}: "
                f"expected=0x{expected_instr:x} actual=0x{identity.instr:x}"
            )
        events_by_pc[identity.pc].append(event)

    accepted: dict[int, FocusAcceptObservation] = {}
    first_order: list[tuple[int, int]] = []
    accept_order: list[tuple[int, int]] = []
    for pc, instr in focus_entries:
        pc = int(pc)
        instr = int(instr)
        if pc not in first_seen:
            raise AssertionError(f"missing focus first-seen pc=0x{pc:x}")
        events = events_by_pc.get(pc, [])
        if not events:
            raise AssertionError(f"missing focus accept pc=0x{pc:x}")
        if len(events) != 1:
            cycles = [event.cycle for event in events]
            raise AssertionError(f"duplicate focus accept pc=0x{pc:x} cycles={cycles}")
        event = events[0]
        first_cycle = int(first_seen[pc])
        if event.cycle < first_cycle:
            raise AssertionError(
                f"focus accept before first-seen pc=0x{pc:x}: "
                f"accept={event.cycle} first={first_cycle}"
            )
        metadata = first_metadata.get(pc)
        if metadata is None:
            raise AssertionError(f"missing focus first metadata pc=0x{pc:x}")
        first_lane, expected_identity = metadata
        if event.identity != expected_identity:
            raise AssertionError(
                f"focus accept identity mismatch pc=0x{pc:x}: "
                f"expected={expected_identity} actual={event.identity}"
            )
        first_order.append((first_cycle, int(first_lane)))
        accept_order.append((event.cycle, int(event.lane)))
        accepted[pc] = event

    if first_order != sorted(first_order):
        raise AssertionError(f"out-of-order focus first presentation order={first_order}")
    if accept_order != sorted(accept_order):
        raise AssertionError(f"out-of-order focus accept order={accept_order}")
    return accepted


def vtype_entry(env, scenario_id: str, *, ordinal: int = 0) -> int:
    scenario_label = scenario_id
    base_seed, seed, rng = scenario_rng(scenario_label, ordinal=ordinal)
    placement = random_pc(
        rng,
        va_range=(0x80000000, 0x80020000),
        pa_range=(0x80000000, 0x80020000),
        offsets=(0,),
        same_address=True,
        instruction_bytes=4,
    )
    record_scenario(
        env, scenario_label, base_seed=base_seed, seed=seed, ordinal=ordinal,
        parameters={"pc": placement.pc, "pa": placement.pa},
    )
    return placement.pc
