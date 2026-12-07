"""Seeded cacheable IFU windows for offline exception and redirect checks."""
from enum import Enum
import random

from tests.py.support.instructions import encode_jal_x0

from .ifu_priority import ExceptionType, FetchBlock, FetchWindow


class Scenario(str, Enum):
    FIRST_FETCH_FAULT = "first_fetch_fault"
    SECOND_FETCH_FAULT = "second_fetch_fault"
    EARLIER_ILLEGAL = "earlier_illegal"
    REMASK_BEFORE_EXCEPTION = "remask_before_exception"
    COMPETING_PREDICTIONS = "competing_predictions"
    SPLIT_PREDICTION = "split_prediction"
    INVALID_TAKEN = "invalid_taken"


_C_NOP = b"\x01\x00"
_ILLEGAL = b"\x00\x00"
_NOP = b"\x13\x00\x00\x00"
_JALR = b"\x67\x00\x01\x00"
_RETURN = b"\x67\x80\x00\x00"
_LATE_FETCH_FAULTS = (ExceptionType.ACCESS, ExceptionType.HARDWARE)


def generate(seed: int, scenario: Scenario, *, sequence: int = 0) -> FetchWindow:
    """Build fetch-region bytes and request metadata. No DUT setup is implied."""
    if type(seed) is not int or not 0 <= seed < 2**64:
        raise ValueError("seed must be a uint64")
    if not isinstance(scenario, Scenario):
        raise ValueError("unknown IFU priority scenario")
    rng = random.Random(seed)
    flag = rng.randrange(2)
    index = rng.choice((rng.randrange(63), 63))
    current_ftq = (flag, index)
    next_ftq = (flag ^ int(index == 63), (index + 1) % 64)
    alignment = rng.randrange(4)

    def padding(halfwords: int) -> bytes:
        data = bytearray()
        while halfwords:
            if halfwords >= 2 and rng.choice((False, True)):
                data.extend(_NOP)
                halfwords -= 2
            else:
                data.extend(_C_NOP)
                halfwords -= 1
        return bytes(data)

    def jump(offset: int) -> bytes:
        return encode_jal_x0(offset).to_bytes(4, "little")

    start = 0x80000100 + 2 * rng.randrange(16)
    second_pc = 0x80000180 + 2 * rng.randrange(8)
    first = padding(rng.randint(2, 6))
    second = padding(rng.randint(2, 6))
    jal = jump(rng.choice((-72, -18, 16, 46, 120)))
    unpredicted_jump = rng.choice((jal, _JALR, _RETURN))
    first_exception = second_exception = ExceptionType.NONE

    if scenario == Scenario.FIRST_FETCH_FAULT:
        first = _ILLEGAL + first
        if rng.choice((False, True)):
            first_exception = rng.choice((*_LATE_FETCH_FAULTS, ExceptionType.PAGE,
                                          ExceptionType.GUEST_PAGE))
            first += jump(second_pc - start - len(first))
            return FetchWindow(sequence, alignment, (
                FetchBlock(current_ftq, start, first, True, first_exception),
            ))
        # iTLB faults suppress two-fetch at ICache admission. Paired fetch
        # exception inputs model access or ECC errors after that admission.
        first_exception = rng.choice(_LATE_FETCH_FAULTS)
        second_exception = rng.choice((ExceptionType.NONE, *_LATE_FETCH_FAULTS))
        second = _ILLEGAL + second
    elif scenario == Scenario.SECOND_FETCH_FAULT:
        second = _ILLEGAL + second
        second_exception = rng.choice(_LATE_FETCH_FAULTS)
    elif scenario == Scenario.EARLIER_ILLEGAL:
        first += _ILLEGAL + padding(rng.randrange(4))
        second = _ILLEGAL + second
        second_exception = rng.choice(_LATE_FETCH_FAULTS)
    elif scenario == Scenario.REMASK_BEFORE_EXCEPTION:
        first += unpredicted_jump + padding(rng.randint(2, 6))
        second = _ILLEGAL + second
        second_exception = rng.choice(_LATE_FETCH_FAULTS)
    elif scenario == Scenario.COMPETING_PREDICTIONS:
        first += unpredicted_jump + padding(rng.randint(2, 6))
        second += rng.choice((jal, _JALR, _RETURN))
        # A taken prediction may visit a lower PC. Fetch order still wins.
        if rng.choice((False, True)):
            second_pc -= 256
    elif scenario == Scenario.INVALID_TAKEN and rng.choice((False, True)):
        first += unpredicted_jump

    first_taken = scenario != Scenario.SPLIT_PREDICTION
    if first_taken:
        first += jump(second_pc - start - len(first))
    else:
        # For the default 64-byte fetch and 32-byte BPU alignment, the
        # sequential fetch ends at aligned start + 64. Put the first half
        # of the JAL at that boundary and leave room for the second fetch.
        second_pc = 0x80000140
        start = second_pc - 2 * rng.randint(17, 22)
        first = padding((second_pc - start) // 2 - 1) + jal[:2]
        second = jal[2:] + padding(rng.randint(2, 4)) + _JALR

    second += _NOP[:2] if scenario == Scenario.INVALID_TAKEN else jump(64)
    return FetchWindow(sequence, alignment, (
        FetchBlock(current_ftq, start, first, first_taken, first_exception),
        FetchBlock(next_ftq, second_pc, second, True, second_exception),
    ))
