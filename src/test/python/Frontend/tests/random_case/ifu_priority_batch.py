"""Reproducible programs and witness checks for the first native IFU batch."""
from dataclasses import dataclass
from enum import Enum
from hashlib import sha256
import random

from tests.py.support.instructions import encode_c_j
from tests.py.support.predchecker import _BASE as BASE, _trained_block_end_loop

from .ifu_priority import ExceptionType


class Family(str, Enum):
    SINGLE_HWE = "single-hwe"
    TWO_OWNER = "two-owner"


class Outcome(str, Enum):
    PASS = "PASS"
    NO_TARGET_WINDOW = "NO_TARGET_WINDOW"
    INCOMPLETE_EVIDENCE = "INCOMPLETE_EVIDENCE"
    CHECKER_ERROR = "CHECKER_ERROR"
    RUNTIME_ERROR = "RUNTIME_ERROR"


_C_NOP = b"\x01\x00"
_RVI_NOP = b"\x13\x00\x00\x00"
_ILLEGAL_WORD = b"\x00" * 4
_FIRST = 0x3E
_SECOND = 0x60
_LONG = 0x100
_LONG_BRANCH = 0x13E
SEEDS = {
    Family.SINGLE_HWE: (2, 1, 11),
    Family.TWO_OWNER: (2, 8, 11),
}


@dataclass(frozen=True)
class Case:
    family: Family
    seed: int
    boot_image: bytes
    reset_pc: int
    branch_pc: int
    rvi_pcs: tuple[int, ...]
    target_pcs: tuple[int, ...]
    blocked_cycles: int
    ready_cycles: int
    limit: int

    @property
    def name(self):
        return f"{self.family.value}-{self.seed:016x}"

    @property
    def fetch_image(self):
        if self.family is Family.SINGLE_HWE:
            return _ILLEGAL_WORD + self.boot_image[4:]
        return self.boot_image

    @property
    def split_pc(self):
        split = self.target_pcs[-1] - 2
        return split if self.family is Family.TWO_OWNER and split in self.rvi_pcs else None

    def backend_ready(self, cycle):
        return int(cycle % (self.blocked_cycles + self.ready_cycles) >= self.blocked_cycles)

    def select_source(self, requests):
        if tuple(req.pc for req in requests) != self.target_pcs:
            return False
        if self.family is Family.SINGLE_HWE:
            return True
        first, second = requests
        return (
            not first.taken and second.taken
            and first.size == (second.pc - first.pc) // 2
            and second.size == (self.branch_pc - second.pc) // 2 + 1
        )

    def select_window(self, requests, data, faults):
        expected = (ExceptionType.HARDWARE,) if self.family is Family.SINGLE_HWE else (
            ExceptionType.NONE, ExceptionType.NONE,
        )
        if faults != expected:
            return False
        for request, observed in zip(requests, data, strict=True):
            start = request.pc - BASE
            end = start + 2 * request.size
            assert 0 <= start < end <= len(self.fetch_image), "target range outside program image"
            assert observed == self.fetch_image[start:end], (
                f"seed {self.seed:#x} S1 data differs from program at {request.pc:#x}"
            )
        return True

    def check_completed(self, record):
        assert record.data_cycle == record.source_cycle + 1, "missing S0-to-S1 transfer"
        assert record.delivery is not None and record.delivery.accepted, "missing IBuffer acceptance"
        assert record.writeback is not None, "missing registered FTQ writeback"
        assert record.writeback.redirect is None, "unexpected PredChecker redirect"
        owners = tuple(request.ftq for request in record.requests)
        assert len(set(owners)) == len(self.target_pcs)
        assert {lane.ftq for lane in record.delivery.lanes} == set(owners), "missing FTQ owner in delivery"
        assert record.delivery.identity == record.writeback.identity == record.window.identity
        if self.family is Family.SINGLE_HWE:
            assert len(record.delivery.lanes) == 1
            assert record.delivery.exception is ExceptionType.HARDWARE
            assert record.delivery.exception_mask & record.delivery.enqueue_mask
        elif self.split_pc is not None:
            matches = [entry for entry in record.delivery.lanes if entry.pc == self.split_pc]
            assert len(matches) == 1, "missing or duplicate split RVI"
            lane = matches[0]
            assert (lane.ftq, lane.end_offset) == (owners[1], 0), "split RVI belongs to second FTQ"

    def manifest_row(self):
        return {
            "id": self.name,
            "family": self.family.value,
            "seed": self.seed,
            "boot_sha256": sha256(self.boot_image).hexdigest(),
            "fetch_sha256": sha256(self.fetch_image).hexdigest(),
            "reset_pc": hex(self.reset_pc),
            "branch_pc": hex(self.branch_pc),
            "target_pcs": [hex(pc) for pc in self.target_pcs],
            "rvi_pcs": [hex(pc) for pc in self.rvi_pcs],
            "split_pc": None if self.split_pc is None else hex(self.split_pc),
            "backend_blocked_cycles": self.blocked_cycles,
            "backend_ready_cycles": self.ready_cycles,
            "cycle_limit": self.limit,
        }


def _mix(image, start, stop, rng):
    offsets = []
    for offset in range(start, stop - 2, 4):
        if rng.randrange(3) != 0:
            image[offset:offset + 4] = _RVI_NOP
            offsets.append(offset)
    return offsets


def make_case(family: Family, seed: int) -> Case:
    if not isinstance(family, Family) or type(seed) is not int or not 0 <= seed < 2**64:
        raise ValueError("expected a native IFU family and uint64 seed")
    rng = random.Random(seed)
    blocked = rng.choice((0, 32, 96, 192))
    ready = rng.choice((32, 64))
    if family is Family.SINGLE_HWE:
        branch = 2 * rng.choice((11, 12, 13, 14))
        image = bytearray(_trained_block_end_loop(branch // 2))
        offsets = _mix(image, 4, branch, rng)
        reset, targets, limit = BASE, (BASE,), 2048
    else:
        image = bytearray(_C_NOP * (0x1C0 // 2))
        branch = rng.choice((0x70, 0x72, 0x74, 0x76))
        boundary_rvi = _SECOND + rng.choice((-6, -4, -2, 0, 2))
        image[boundary_rvi:boundary_rvi + 4] = _RVI_NOP
        offsets = sorted([
            *_mix(image, _FIRST, min(boundary_rvi, _SECOND), rng),
            boundary_rvi,
            *_mix(image, max(boundary_rvi + 4, _SECOND), branch, rng),
        ])
        image[branch:branch + 2] = encode_c_j(_LONG - branch).to_bytes(2, "little")
        image[_LONG_BRANCH:_LONG_BRANCH + 2] = encode_c_j(_FIRST - _LONG_BRANCH).to_bytes(2, "little")
        reset, targets, limit = BASE + _FIRST, (BASE + _FIRST, BASE + _SECOND), 4500
    return Case(family, seed, bytes(image), reset, BASE + branch,
                tuple(BASE + offset for offset in offsets), targets, blocked, ready, limit)


def finish_status(collector):
    if collector.completed:
        return Outcome.PASS
    # A selected S1 window or a still-pending eligible source leaves the end
    # of its transaction unobserved. An unrelated source can miss the target.
    if collector.window_candidates or (collector.s1 is not None and collector.s1.selected):
        return Outcome.INCOMPLETE_EVIDENCE
    return Outcome.NO_TARGET_WINDOW
