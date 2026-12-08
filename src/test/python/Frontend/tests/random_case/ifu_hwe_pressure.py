"""Deterministic prefix and evidence for a single-fetch Hwe held at IBuffer."""
from dataclasses import asdict, dataclass
from hashlib import sha256
from random import Random

from env.support.signal_utils import read_first_signal

from .ifu_priority import ExceptionType


BASE = 0x80000000
TARGET = BASE + 0x80
CNOP = b"\x01\x00"
NOP = b"\x13\x00\x00\x00"
# Each block spans 32 halfwords. Its actual lane count is 24, 16, then 1
# after Hwe truncation of the third block's 32 speculative instruction starts.
IMAGE = CNOP * 16 + NOP * 24 + b"\x00\x00" + CNOP * 159
IBUFFER_SIZE = 48
OUTPUT_LANES = 8

# Keep the three neighboring occupancy points, a second layout at the strict
# equality boundary, and the calibrated two-prefix occupancy with shuffled bytes.
PRESSURE_SEEDS = {
    101: ((23,), 0),
    104: ((24,), 1),
    105: ((24,), 1),
    107: ((25,), 1),
    110: ((24, 16), 1),
}


@dataclass(frozen=True)
class PressureCase:
    seed: int
    prefix_counts: tuple[int, ...]
    expected_wait: int
    image: bytes

    @property
    def name(self):
        return f"hwe-pressure-{self.seed}"

    @property
    def target(self):
        return BASE + 64 * len(self.prefix_counts)

    def select_source(self, requests):
        return select_source(requests, target=self.target)

    def select_window(self, requests, data, faults):
        return select_window(requests, data, faults, target=self.target, image=self.image)

    def check_completed(self, samples, record, offers, updates):
        proof = check_pressure(samples, record, target=self.target, prefix_counts=self.prefix_counts,
                               expected_wait=self.expected_wait)
        first_offer = next(sample for sample in samples if sample.cycle == record.stage1_cycle + 1)
        return {
            **proof, "queue_at_first_offer": first_offer.queue,
            "free_at_first_offer": IBUFFER_SIZE - first_offer.queue,
            "output_at_first_offer": first_offer.output, "hwe_lane": record.delivery.lanes[0].slot,
            **check_physical_enqueue(record, offers, updates, sum(self.prefix_counts), self.expected_wait),
        }

    def manifest_row(self):
        prefix_total = sum(self.prefix_counts)
        queue = prefix_total - OUTPUT_LANES
        return {
            "id": self.name, "seed": self.seed, "target_pc": hex(self.target),
            "image_sha256": sha256(self.image).hexdigest(), "prefix_counts": list(self.prefix_counts),
            "queue_at_first_offer": queue, "free_at_first_offer": IBUFFER_SIZE - queue,
            "output_at_first_offer": OUTPUT_LANES, "hwe_lane": prefix_total % 4,
            "expected_ibuffer_wait_cycles": self.expected_wait,
        }


def make_pressure_case(seed):
    prefix_counts, expected_wait = PRESSURE_SEEDS[seed]
    rng = Random(seed)
    prefix = bytearray()
    for count in prefix_counts:
        # Every block spans 32 halfwords, with each RVI consuming two.
        instructions = [CNOP] * (2 * count - 32) + [NOP] * (32 - count)
        rng.shuffle(instructions)
        prefix.extend(b"".join(instructions))
    return PressureCase(seed, prefix_counts, expected_wait, bytes(prefix) + IMAGE[0x80:])

_IBUFFER = ("Frontend_top.Frontend.inner_ibuffer.", "inner_ibuffer.")


def ibuffer_aliases(stem):
    return tuple(prefix + stem for prefix in _IBUFFER)


_OUTPUT_VALID = tuple(f"outputEntries_{lane}_valid" for lane in range(OUTPUT_LANES))
IBUFFER_PROBES = {
    "io_fromBackend_decodeCanAccept": 1,
    "io_flush": 1,
    "numValid": 6,
    "numOut": 4,
    "io_in_bits_prevInstrCount": 6,
    "allowEnq": 1,
    "numTryEnq": 6,
    **dict.fromkeys(_OUTPUT_VALID, 1),
}


@dataclass(frozen=True)
class PressureSample:
    cycle: int
    backend_ready: int
    flush: int
    queue: int
    output: int
    deq: int
    next_count: int
    ready: int
    valid: int
    fire: int
    incoming: int
    sequence: int | None
    requests: tuple = ()
    payload: tuple = ()

    @property
    def owners(self):
        return tuple(req.ftq for req in self.requests)


def select_source(requests, *, target=TARGET):
    return len(requests) == 1 and requests[0].pc == target


def select_window(requests, data, faults, *, target=TARGET, image=IMAGE):
    if faults != (ExceptionType.HARDWARE,):
        return False
    request, = requests
    start = target - BASE
    assert request.pc == target, "unexpected Hwe fetch PC"
    assert request.size == 32 and not request.taken, "Hwe fetch must be a cold full cacheline"
    assert data == (image[start:start + 64],), "Hwe fetch data mismatch"
    return True


def attach(env, collector):
    """Read occupancy in the same pre-drive sample as the collector."""
    samples, handles = [], {}

    def read(stem):
        aliases = ibuffer_aliases(stem)
        value = read_first_signal(env.dut, aliases, cache=handles)
        assert value is not None, f"missing IBuffer pressure probe {stem}"
        width = IBUFFER_PROBES[stem]
        # xspcomm represents one-bit CFG signals as scalar XData with W() == 0.
        runtime_width = int(handles[aliases].W())
        if runtime_width == 0:
            runtime_width = 1
        assert runtime_width == width and 0 <= value < 1 << width, (
            f"invalid IBuffer pressure probe {stem}: width={runtime_width}, value={value}"
        )
        return value

    def observe(cycle, active_env):
        if collector.read("reset"):
            collector.on_cycle(cycle, active_env)
            return
        # The collector advances the tracked registers at the end of the
        # callback. This cursor still identifies the currently observed S2.
        s2 = collector.s2
        valid = collector.read("io_toIBuffer_valid")
        ready, fire = read("allowEnq"), collector.read("s2_fire")
        assert ready == collector.read("io_toIBuffer_ready"), "IFU and IBuffer ready disagree"
        payload = ()
        if s2 is not None and s2.window is not None and valid:
            masks = tuple(collector.read("io_toIBuffer_bits_" + field) for field in (
                "valid", "enqEnable", "exceptionType_value", "exceptionMask",
            ))
            enq = masks[1]
            assert enq.bit_count() == 1, "Hwe must offer exactly one lane"
            slot = enq.bit_length() - 1
            payload = (*masks, slot, collector.read(f"s2_alignedInstrPcVec_{slot}_addr") << 1,
                       collector.read(f"io_toIBuffer_bits_ftqPtr_{slot}_flag"),
                       collector.read(f"io_toIBuffer_bits_ftqPtr_{slot}_value"),
                       collector.read(f"io_toIBuffer_bits_instrEndOffset_{slot}_offset"))
        samples.append(PressureSample(
            cycle, read("io_fromBackend_decodeCanAccept"), read("io_flush"),
            read("numValid"), sum(map(read, _OUTPUT_VALID)),
            read("numOut"), read("io_in_bits_prevInstrCount"), ready, valid, fire,
            read("numTryEnq"), None if s2 is None else s2.sequence,
            () if s2 is None else s2.requests, payload,
        ))
        collector.on_cycle(cycle, active_env)

    env.register_pre_drive_cycle_observer(observe)
    return samples


def check_pressure(samples, record, *, target=TARGET, prefix_counts=(24, 16), expected_wait=1):
    """Check the settled StepRis offers and owner before checking the physical enqueue."""
    assert record.data_cycle == record.source_cycle + 1, "unbound S1 data"
    assert record.delivery is not None, "missing Hwe delivery"
    assert record.delivery.accepted and record.delivery.exception is ExceptionType.HARDWARE, (
        "the checked delivery must accept Hwe"
    )
    lane, = record.delivery.lanes
    request, = record.requests
    assert (request.pc, lane.pc, lane.ftq, lane.end_offset) == (target, target, request.ftq, 0), (
        "Hwe lane owner mismatch"
    )
    assert record.writeback is not None, "missing Hwe writeback"
    assert record.writeback.redirect is None, "unexpected Hwe writeback redirect"
    assert record.writeback_cycle == record.stage1_cycle + 2, "Hwe writeback edge mismatch"
    assert record.delivery.identity == record.writeback.identity == record.window.identity, (
        "Hwe delivery and writeback identity mismatch"
    )
    prefix_total = sum(prefix_counts)
    assert lane.slot == prefix_total % 4, "Hwe lane does not match accepted prefix alignment"
    assert record.delivery.valid_mask == record.delivery.enqueue_mask == 1 << lane.slot, (
        "Hwe must enqueue exactly the first valid lane"
    )
    assert record.delivery.exception_mask & record.delivery.enqueue_mask == 1 << lane.slot, (
        "accepted lane must carry Hwe"
    )

    accepted = [s for s in samples if s.cycle <= record.delivery_cycle and s.fire]
    expected_pcs = range(BASE, target + 1, 64)
    assert [tuple(req.pc for req in s.requests) for s in accepted] == [
        (pc,) for pc in expected_pcs
    ], "missing or extra accepted prefix or Hwe window"
    assert tuple(s.incoming for s in accepted) == (*prefix_counts, 1), "incorrect prefix fill or Hwe count"
    assert accepted[-1].cycle == record.delivery_cycle, "Hwe did not fire on the recorded delivery edge"
    assert all(s.requests[0].size == 32 and not s.requests[0].taken for s in accepted), (
        "expected complete fall-through fetch blocks"
    )
    assert len({owner for s in accepted for owner in s.owners}) == len(accepted), "prefix/Hwe FTQ owner reused"
    assert accepted[0].queue == accepted[0].output == 0, "IBuffer was occupied before the prefix"
    first_cycle = accepted[0].cycle
    chain = [s for s in samples if first_cycle <= s.cycle <= record.delivery_cycle]
    assert [s.cycle for s in chain] == list(range(first_cycle, record.delivery_cycle + 1)), (
        "missing or repeated IBuffer occupancy sample"
    )
    assert all(not s.backend_ready and not s.flush for s in chain), "decode released or queue flushed"
    assert all(s.fire == (s.valid and s.ready) for s in chain), "sampled IBuffer handshake mismatch"

    for earlier, later in zip(chain, chain[1:]):
        push = earlier.incoming if earlier.fire else 0
        assert later.queue == earlier.queue + push - earlier.deq, "IBuffer occupancy recurrence"
        assert later.output == earlier.output + earlier.deq, "IBuffer output occupancy recurrence"
        if earlier.valid or earlier.cycle == record.stage1_cycle:
            assert later.ready == (earlier.next_count < IBUFFER_SIZE - later.queue), (
                "registered IBuffer ready recurrence"
            )

    offers = [s for s in chain if s.sequence == record.sequence]
    assert offers and [s.cycle for s in offers] == list(range(record.stage1_cycle + 1, record.delivery_cycle + 1)), (
        "missing consecutive samples for the target S2 transaction"
    )
    first, last = offers[0], offers[-1]
    assert all(s.requests == record.requests and s.valid for s in offers), "target owner/valid changed"
    expected_payload = (record.delivery.valid_mask, record.delivery.enqueue_mask,
                        int(record.delivery.exception), record.delivery.exception_mask,
                        lane.slot, lane.pc, *lane.ftq, lane.end_offset)
    assert all(s.payload == expected_payload for s in offers), "held Hwe payload changed"
    assert all(not s.ready and not s.fire for s in offers[:-1]) and last.ready and last.fire, (
        "target must fire only on its final offer"
    )
    wait = sum(not s.ready for s in offers)
    assert wait == expected_wait, f"target IBuffer wait differs from expected: {wait} != {expected_wait}"
    assert all(s.queue == prefix_total - OUTPUT_LANES and s.output == OUTPUT_LANES and s.deq == 0
               for s in offers), (
        "target IBuffer occupancy differs from accepted prefix"
    )
    launch = next(s for s in chain if s.cycle == record.stage1_cycle)
    assert launch.next_count == 32, "expected full speculative count on Hwe launch"
    assert all(s.next_count == 1 for s in offers[:-1]), "expected actual Hwe count on every held edge"
    return {
        "s1_wait_cycles": record.stage1_cycle - record.data_cycle,
        "ibuffer_wait_cycles": wait,
        "prefix_accept_cycles": [s.cycle for s in accepted[:-1]],
        "first_hold_cycle": first.cycle if wait else None,
        "delivery_cycle": last.cycle,
        "ftq": request.ftq,
    }


@dataclass(frozen=True)
class QueueEntry:
    instr: int
    is_rvc: int
    ftq: tuple[int, int]
    end_offset: int


@dataclass(frozen=True)
class QueueState:
    count: int
    tail: tuple[int, int]
    head: tuple[int, int]
    first_exception_valid: int
    first_exception_index: tuple[int, int]
    first_exception_type: int
    entry: QueueEntry


@dataclass(frozen=True)
class HweOffer:
    ready: int
    payload: tuple
    entry: QueueEntry
    s1_valid: int
    s1_ready: int
    state: QueueState


class EnqueueProbes:
    """Sample the low phase of the IFU offer and registered IBuffer state."""

    def __init__(self, dut, ifu_read, target, index):
        self.dut = dut
        self.ifu = ifu_read
        self.target = target
        self.index = index
        self.handles = {}

    def read(self, stem):
        value = read_first_signal(self.dut, ibuffer_aliases(stem), cache=self.handles)
        assert value is not None, f"missing physical IBuffer probe {stem}"
        return value

    def state(self):
        read = self.read
        slot = f"ibuf_{self.index}_"
        return QueueState(
            read("numValid"), (read("enqPtrDup_0_flag"), read("enqPtrDup_0_value")),
            (read("deqPtrVec_0_flag"), read("deqPtrVec_0_value")), read("firstException_valid"),
            (read("firstExceptionIdx_flag"), read("firstExceptionIdx_value")),
            read("firstException_bits_exceptionType_value"),
            QueueEntry(read(slot + "inst"), read(slot + "isRvc"),
                       (read(slot + "ftqPtr_flag"), read(slot + "ftqPtr_value")),
                       read(slot + "instrEndOffset")),
        )

    def offer(self):
        read = self.ifu
        if (read("reset") or not read("io_toIBuffer_valid")
                or read("s2_fetchBlock_0_startVAddr_addr") << 1 != self.target
                or read("io_toIBuffer_bits_exceptionType_value") != ExceptionType.HARDWARE):
            return None
        assert not self.read("io_flush") and not self.read("io_fromBackend_decodeCanAccept"), (
            "target low phase lost decode pressure or was flushed"
        )
        valid = read("io_toIBuffer_bits_valid")
        enqueue = read("io_toIBuffer_bits_enqEnable")
        assert enqueue.bit_count() == 1, "expected a single Hwe lane before the rising edge"
        lane = enqueue.bit_length() - 1
        owner = (read(f"io_toIBuffer_bits_ftqPtr_{lane}_flag"),
                 read(f"io_toIBuffer_bits_ftqPtr_{lane}_value"))
        offset = read(f"io_toIBuffer_bits_instrEndOffset_{lane}_offset")
        payload = (valid, enqueue, int(ExceptionType.HARDWARE), read("io_toIBuffer_bits_exceptionMask"),
                   lane, read(f"s2_alignedInstrPcVec_{lane}_addr") << 1, *owner, offset)
        ready = read("io_toIBuffer_ready")
        assert ready == self.read("allowEnq") == read("s2_fire"), "low-phase handshake mismatch"
        return HweOffer(ready, payload, QueueEntry(read(f"io_toIBuffer_bits_instrs_{lane}"),
                                                  read(f"io_toIBuffer_bits_isRvc_{lane}"), owner, offset),
                        read("s1_valid"), read("s1_ready"), self.state())


def attach_physical_enqueue(env, collector, case, offers, updates):
    probes = EnqueueProbes(env.dut, collector.read, case.target, sum(case.prefix_counts))

    def on_falling(cycle):
        offer = probes.offer()
        if offer is not None:
            assert cycle == env.current_cycle + 1, "Hwe falling phase does not precede the paired rise"
            assert cycle not in offers, "duplicate pre-edge Hwe sample"
            offers[cycle] = offer

    def on_rising(cycle, _env):
        if cycle in offers and not collector.read("reset"):
            updates[cycle] = probes.state()

    env.dut.StepFal(on_falling)
    env.register_pre_drive_cycle_observer(on_rising)


def check_physical_enqueue(record, offers, updates, index, expected_wait):
    lane, = record.delivery.lanes
    cycle = record.delivery_cycle + 1
    assert cycle in offers and cycle in updates, "missing physical Hwe enqueue edge or post-edge state"
    expected_cycles = list(range(record.stage1_cycle + 2, cycle + 1))
    assert sorted(offers) == expected_cycles and set(updates) == set(offers), (
        "missing or extra physical Hwe offer edges"
    )
    accepted = offers[cycle]
    expected_payload = (record.delivery.valid_mask, record.delivery.enqueue_mask, int(record.delivery.exception),
                        record.delivery.exception_mask, lane.slot, lane.pc, *lane.ftq, lane.end_offset)
    assert accepted.ready and accepted.payload == expected_payload, "Hwe not eligible on the enqueue edge"
    waiting = expected_cycles[:-1]
    assert len(waiting) == expected_wait and all(not offers[edge].ready for edge in waiting), (
        "physical Hwe wait edges differ from expected"
    )
    assert all(offers[edge].payload == accepted.payload and offers[edge].entry == accepted.entry
               for edge in waiting), "physical Hwe payload changed between hold and acceptance"
    for edge in waiting:
        prior, held = offers[edge].state, updates[edge]
        assert (prior.count, prior.tail, prior.head, prior.entry, prior.first_exception_valid) == (
            held.count, held.tail, held.head, held.entry, held.first_exception_valid
        ), "IBuffer committed state changed on a held Hwe edge"
    before, after = accepted.state, updates[cycle]
    assert before.tail == (0, index) and after.tail == (0, index + 1), "Hwe enqueue pointer did not advance"
    assert before.count == index - OUTPUT_LANES and before.head == (0, OUTPUT_LANES), (
        "pre-edge queue occupancy does not match the accepted prefix"
    )
    assert after.count == before.count + 1 and after.head == before.head, "Hwe queue count or dequeue pointer mismatch"
    assert after.entry == accepted.entry and before.entry.ftq != after.entry.ftq, "Hwe queue entry owner/data not written"
    assert not before.first_exception_valid and after.first_exception_valid == 1, "Hwe exception was not registered"
    assert (after.first_exception_index, after.first_exception_type) == (before.tail, int(ExceptionType.HARDWARE)), (
        "Hwe exception register points to the wrong entry"
    )
    return {
        "physical_enqueue_cycle": cycle, "physical_hold_cycles": waiting,
        "s1_stalled_on_hold_cycles": [edge for edge in waiting if offers[edge].s1_valid and not offers[edge].s1_ready],
        "held_to_accept_payload": bool(waiting), "two_consecutive_hold_edges": len(waiting) >= 2,
        "enqueue_pre": asdict(accepted), "enqueue_post": asdict(after),
    }
