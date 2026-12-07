"""Independent IFU window oracle for the constrained random instruction corpus.

The inputs are instruction bytes, FTQ requests and ICache exception metadata.
Expected outcomes are derived without using PredChecker/IBuffer output signals.
"""
from dataclasses import dataclass
from enum import IntEnum

from env.support.rvc_decoder import expand_rvc


class ExceptionType(IntEnum):
    NONE = 0
    PAGE = 1
    GUEST_PAGE = 2
    ACCESS = 3
    ILLEGAL = 4
    HARDWARE = 5


class PredFault(IntEnum):
    JAL = 1
    RETURN = 2
    NON_CFI_TAKEN = 4
    INVALID_TAKEN = 5
    JALR = 6


@dataclass(frozen=True)
class FetchBlock:
    ftq: tuple[int, int]  # wrap flag, index
    pc: int
    data: bytes
    predicted_taken: bool = False
    exception: ExceptionType = ExceptionType.NONE


@dataclass(frozen=True)
class WindowIdentity:
    # Capture assigns a unique sequence at an accepted source transfer. It
    # propagates the same identity only through proven pipeline transfers.
    sequence: int
    owners: tuple[tuple[int, int], ...]


@dataclass(frozen=True)
class FetchWindow:
    sequence: int
    alignment: int
    blocks: tuple[FetchBlock, ...]

    @property
    def identity(self) -> WindowIdentity:
        return WindowIdentity(self.sequence, tuple(block.ftq for block in self.blocks))


@dataclass(frozen=True)
class DeliveredLane:
    slot: int
    pc: int
    ftq: tuple[int, int]
    end_offset: int  # halfwords from owning FTQ start


@dataclass(frozen=True)
class Redirect:
    slot: int
    pc: int
    target: int
    ftq: tuple[int, int]
    ftq_start: int
    end_offset: int
    fault: PredFault
    taken: bool
    block_sel: int
    crosses_block: bool


@dataclass(frozen=True)
class Delivery:
    identity: WindowIdentity
    accepted: bool
    valid_mask: int
    enqueue_mask: int
    exception: ExceptionType
    exception_mask: int
    lanes: tuple[DeliveredLane, ...]


@dataclass(frozen=True)
class Writeback:
    identity: WindowIdentity
    redirect: Redirect | None  # None means sampled valid=0


@dataclass(frozen=True)
class _Instruction:
    lane: DeliveredLane
    start_block: int
    owner: int
    width: int
    bits: int
    predicted_taken: bool
    complete: bool


def _validate(window: FetchWindow) -> None:
    if (type(window.sequence) is not int or window.sequence < 0
            or type(window.alignment) is not int or not 0 <= window.alignment <= 3):
        raise ValueError("invalid source sequence or IBuffer alignment")
    if not 1 <= len(window.blocks) <= 2:
        raise ValueError("expected one or two active fetch blocks")
    if sum(len(block.data) for block in window.blocks) > 64:
        raise ValueError("combined fetch exceeds 32 halfwords")
    for block in window.blocks:
        flag, index = block.ftq
        if flag not in (0, 1) or not 0 <= index < 64:
            raise ValueError("invalid FTQ pointer for the 64-entry FTQ")
        if block.pc <= 0 or block.pc % 2 or not block.data or len(block.data) % 2:
            raise ValueError("fetches require halfword-aligned, nonempty fragments")
        if block.pc >> 12 != (block.pc + len(block.data) - 1) >> 12:
            raise ValueError("cross-page fetch fragments are outside this oracle")
        if block.exception not in (
            ExceptionType.NONE, ExceptionType.PAGE, ExceptionType.GUEST_PAGE,
            ExceptionType.ACCESS, ExceptionType.HARDWARE,
        ):
            raise ValueError("expected fetch exception metadata")
    if len(window.blocks) == 2:
        first, second = window.blocks
        flag, index = first.ftq
        next_ftq = (flag ^ int(index == 63), (index + 1) % 64)
        if second.ftq != next_ftq or first.pc >> 12 != second.pc >> 12:
            raise ValueError("two-fetch requires consecutive FTQ entries on the same page")
        if not first.predicted_taken and second.pc != first.pc + len(first.data):
            raise ValueError("second fetch must follow a fall-through first fetch")


def _instructions(window: FetchWindow) -> tuple[_Instruction, ...]:
    """Walk instruction bytes in fetch order and assign ownership by the last halfword."""
    instructions = []
    offset = 0
    for block_index, block in enumerate(window.blocks):
        data = block.data
        while offset < len(data):
            low = int.from_bytes(data[offset:offset + 2], "little")
            width = 4 if low & 3 == 3 else 2
            end = offset + width
            owner = block_index
            owner_end = end
            raw = data[offset:end]
            complete = end <= len(data)
            if not complete and not block.predicted_taken and block_index + 1 < len(window.blocks):
                successor = window.blocks[block_index + 1]
                if block.exception or successor.exception:
                    raise ValueError("fetch exception with a split instruction is outside this oracle")
                raw += successor.data[:2]
                complete = True
                owner += 1
                owner_end = 2

            if not complete and not block.predicted_taken:
                raise ValueError("trailing saved-half RVI is outside this oracle")
            if not complete and block_index == 0 and len(window.blocks) == 2:
                raise ValueError("incomplete taken prediction in first block is outside this oracle")

            owning_block = window.blocks[owner]
            lane = DeliveredLane(
                window.alignment + len(instructions), block.pc + offset,
                owning_block.ftq, owner_end // 2 - 1,
            )
            instructions.append(_Instruction(
                lane, block_index, owner, width, int.from_bytes(raw, "little"),
                owning_block.predicted_taken and owner_end >= len(owning_block.data),
                complete,
            ))
            offset = end
        offset -= len(data)
    return tuple(instructions)


def _pred_fault(instruction: _Instruction) -> tuple[PredFault, int, bool] | None:
    pc, width, bits = instruction.lane.pc, instruction.width, instruction.bits
    if not instruction.complete:
        return PredFault.INVALID_TAKEN, pc + 2, False

    compressed_jump = width == 2 and bits & 0xE003 == 0xA001
    if compressed_jump or (width == 4 and bits & 0xFFF == 0x06F):
        if compressed_jump:
            bits = expand_rvc(bits)
        # C.J and JAL x0 share the JAL immediate after expansion.
        immediate = ((bits >> 31) << 20) | (((bits >> 12) & 0xFF) << 12)
        immediate |= (((bits >> 20) & 1) << 11) | (((bits >> 21) & 0x3FF) << 1)
        if immediate & (1 << 20):
            immediate -= 1 << 21
        return None if instruction.predicted_taken else (PredFault.JAL, pc + immediate, True)

    if width == 4 and bits in (0x00010067, 0x00008067):
        kind = PredFault.RETURN if bits == 0x00008067 else PredFault.JALR
        return None if instruction.predicted_taken else (kind, pc + 4, True)

    if (width, bits) not in ((2, 0), (2, 1), (4, 0x13)):
        raise ValueError(f"instruction outside the IFU priority corpus at PC {pc:#x}")
    if instruction.predicted_taken:
        return PredFault.NON_CFI_TAKEN, pc + width, False
    return None


def _mask(instructions: tuple[_Instruction, ...]) -> int:
    return sum(1 << instruction.lane.slot for instruction in instructions)


def predict(window: FetchWindow) -> tuple[Delivery, Writeback]:
    """Compute pre-remask validity, enqueued lanes, effective owner and writeback."""
    _validate(window)
    instructions = _instructions(window)
    faults = tuple(block.exception for block in window.blocks)
    fetch_owner = next(
        (owner for owner, exception in enumerate(faults) if exception), None,
    )
    fetch_lane = None
    last_slot = instructions[-1].lane.slot
    if fetch_owner is not None:
        fetch_lane = next((insn for insn in instructions if insn.owner == fetch_owner), None)
        if fetch_lane is None or not fetch_lane.complete:
            raise ValueError("fetch fault requires an explicit complete first lane")
        last_slot = fetch_lane.lane.slot

    valid = tuple(insn for insn in instructions if insn.complete and insn.lane.slot <= last_slot)
    # Incomplete-taken markers can be considered even outside instrValid.
    eligible = (insn for insn in instructions if not insn.complete or insn.lane.slot <= last_slot)
    winner = next(
        ((insn, fault) for insn in eligible if (fault := _pred_fault(insn)) is not None),
        None,
    )
    redirect = None
    delivered = valid
    if winner is not None:
        insn, (kind, target, taken) = winner
        lane = insn.lane
        owner = window.blocks[insn.owner]
        redirect = Redirect(
            lane.slot, lane.pc, target, lane.ftq, owner.pc, lane.end_offset,
            kind, taken, block_sel=insn.start_block, crosses_block=insn.start_block != insn.owner,
        )
        delivered = tuple(entry for entry in valid if entry.lane.slot <= lane.slot)

    illegal = tuple(insn for insn in delivered if insn.width == 2 and insn.bits == 0)
    # A block-0 fetch error precedes every expander error. A block-1 fetch
    # error precedes expander errors owned by block 1, including split lanes.
    earlier_illegal = fetch_owner == 1 and any(insn.owner == 0 for insn in illegal)
    if fetch_lane is not None and not earlier_illegal:
        exception, exception_mask = faults[fetch_owner], 1 << fetch_lane.lane.slot
    else:
        exception = ExceptionType.ILLEGAL if illegal else ExceptionType.NONE
        exception_mask = _mask(illegal)

    identity = window.identity
    delivery = Delivery(
        identity, True, _mask(valid), _mask(delivered), exception, exception_mask,
        tuple(insn.lane for insn in delivered),
    )
    return delivery, Writeback(identity, redirect)


def check(window: FetchWindow, delivery: Delivery | None, writeback: Writeback | None) -> None:
    """Fail closed on absent evidence, mismatched owner or incorrect output."""
    expected_delivery, expected_writeback = predict(window)
    if delivery is None or writeback is None:
        raise AssertionError("missing delivery or writeback observation")
    for name, observed, expected in (
        ("IBuffer delivery", delivery, expected_delivery),
        ("FTQ writeback", writeback, expected_writeback),
    ):
        if observed.identity != window.identity:
            raise AssertionError(f"{name} lacks source transaction identity: {observed.identity!r}")
        if observed != expected:
            raise AssertionError(f"{name}: expected {expected!r}, observed {observed!r}")
