"""Independent Hwe recovery candidate using physical IBuffer edges."""
from dataclasses import asdict, dataclass
from hashlib import sha256
from random import Random

from .ifu_hwe_pressure import (
    BASE, CNOP, IBUFFER_SIZE, IMAGE, NOP, OUTPUT_LANES, TARGET,
    EnqueueProbes, HweOffer, QueueEntry, select_source, select_window,
)
from .ifu_priority import ExceptionType


@dataclass(frozen=True)
class Case:
    seed: int
    prefix_counts: tuple[int, int]
    min_holds: int
    min_s1_stalls: int

    @property
    def name(self):
        return f"hwe-multicycle-{self.seed}"

    @property
    def target(self):
        return TARGET

    @property
    def prefix_total(self):
        return sum(self.prefix_counts)

    @property
    def queue_tail_before(self):
        wraps, index = divmod(self.prefix_total, IBUFFER_SIZE)
        return wraps & 1, index

    @property
    def queue_head_before(self):
        return 0, OUTPUT_LANES

    @property
    def enqueue_slot(self):
        return self.queue_tail_before[1]

    @property
    def image(self):
        rng = Random(self.seed)
        data = bytearray()
        for count in self.prefix_counts:
            instructions = [CNOP] * (2 * count - 32) + [NOP] * (32 - count)
            rng.shuffle(instructions)
            data.extend(b"".join(instructions))
        return bytes(data) + IMAGE[0x80:]

    def select_source(self, requests):
        return select_source(requests)

    def select_window(self, requests, data, faults):
        return select_window(requests, data, faults, image=self.image)

    def manifest_row(self):
        return {
            "id": self.name, "seed": self.seed, "prefix_counts": list(self.prefix_counts),
            "image_sha256": sha256(self.image).hexdigest(), "target_pc": hex(TARGET),
            "successor_pc": hex(TARGET + 64), "queue_at_first_offer": 47,
            "free_at_first_offer": 1, "output_at_first_offer": OUTPUT_LANES, "hwe_lane": 3,
            "minimum_hold_edges": self.min_holds,
            "minimum_same_edge_s1_stalls": self.min_s1_stalls,
            "max_hold_before_recovery": MAX_HOLD, "max_test_steps": 2048,
        }


MAX_HOLD = 24
MAX_DECODE_EFFECT_LATENCY = 8
CASES = (Case(113, (24, 31), 2, 0), Case(115, (28, 27), 2, 2))


@dataclass(frozen=True)
class EdgeOffer:
    hwe: HweOffer
    backend_ready: int
    num_out: int
    output_valid: tuple[int, ...]
    next_count: int
    s1_desc: tuple | None


class RecoveryProbes(EnqueueProbes):
    """Read the same Hwe fields as the matrix and include backend recovery."""

    def edge_offer(self):
        read = self.ifu
        if (read("reset") or not read("io_toIBuffer_valid")
                or read("s2_fetchBlock_0_startVAddr_addr") << 1 != self.target
                or read("io_toIBuffer_bits_exceptionType_value") != ExceptionType.HARDWARE):
            return None
        assert not self.read("io_flush"), "target offer was flushed"
        valid, enq, exception_mask = (read(f"io_toIBuffer_bits_{stem}") for stem in (
            "valid", "enqEnable", "exceptionMask",
        ))
        assert enq.bit_count() == 1, "Hwe must offer a single lane"
        lane = enq.bit_length() - 1
        owner = (read(f"io_toIBuffer_bits_ftqPtr_{lane}_flag"),
                 read(f"io_toIBuffer_bits_ftqPtr_{lane}_value"))
        offset = read(f"io_toIBuffer_bits_instrEndOffset_{lane}_offset")
        entry = QueueEntry(read(f"io_toIBuffer_bits_instrs_{lane}"), read(f"io_toIBuffer_bits_isRvc_{lane}"),
                           owner, offset)
        pc = read(f"s2_alignedInstrPcVec_{lane}_addr") << 1
        ready = read("io_toIBuffer_ready")
        assert ready == self.read("allowEnq") == read("s2_fire"), "inconsistent low-phase Hwe handshake"
        s1_valid, s1_ready = read("s1_valid"), read("s1_ready")
        s1_desc = None
        if s1_valid:
            stem = "s1_fetchBlock_0_"
            s1_desc = (read(stem + "startVAddr_addr") << 1, read(stem + "ftqIdx_flag"),
                       read(stem + "ftqIdx_value"), read(stem + "size"), read("s1_fetchBlock_1_valid"))
        payload = (valid, enq, int(ExceptionType.HARDWARE), exception_mask, lane, pc, *owner, offset)
        hwe = HweOffer(ready, payload, entry, s1_valid, s1_ready, self.state())
        return EdgeOffer(hwe, self.read("io_fromBackend_decodeCanAccept"), self.read("numOut"),
                         tuple(self.read(f"outputEntries_{i}_valid") for i in range(OUTPUT_LANES)),
                         self.read("io_in_bits_prevInstrCount"), s1_desc)


def attach_edges(env, collector, case, offers, updates):
    probes = RecoveryProbes(env.dut, collector.read, case.target, case.enqueue_slot)

    def on_falling(cycle):
        offer = probes.edge_offer()
        if offer is not None:
            assert cycle == env.current_cycle + 1 and cycle not in offers, "unpaired Hwe low phase"
            offers[cycle] = offer

    def on_rising(cycle, _env):
        if cycle in offers and not collector.read("reset"):
            updates[cycle] = probes.state()

    env.dut.StepFal(on_falling)
    env.register_pre_drive_cycle_observer(on_rising)


def release_reason(case, offers, updates):
    held = [offer for cycle, offer in offers.items()
            if cycle in updates and not offer.hwe.ready and not offer.backend_ready]
    stalls = sum(offer.hwe.s1_valid and not offer.hwe.s1_ready for offer in held)
    if len(held) >= case.min_holds and stalls >= case.min_s1_stalls:
        return "observed_edges"
    if len(held) >= MAX_HOLD:
        return "s1_timeout"
    return None


def advance(pointer, count):
    flag, value = pointer
    wrapped, value = divmod(value + count, IBUFFER_SIZE)
    return flag ^ wrapped, value


def check_edges(case, record, samples, offers, updates, release_cycle, reason):
    lane, = record.delivery.lanes
    request, = record.requests
    assert record.data_cycle == record.source_cycle + 1 and record.writeback_cycle == record.stage1_cycle + 2
    assert record.delivery.identity == record.writeback.identity == record.window.identity
    assert record.writeback.redirect is None and record.delivery.accepted
    assert record.delivery.exception is ExceptionType.HARDWARE
    assert (lane.slot, lane.pc, lane.ftq, lane.end_offset) == (3, TARGET, request.ftq, 0)
    accepted = [s for s in samples if s.cycle <= record.delivery_cycle and s.fire]
    assert [tuple(r.pc for r in s.requests) for s in accepted] == [(BASE,), (BASE + 64,), (TARGET,)]
    assert tuple(s.incoming for s in accepted) == (*case.prefix_counts, 1)
    assert len({owner for sample in accepted for owner in sample.owners}) == 3
    by_cycle = {sample.cycle: sample for sample in samples}
    launch = by_cycle[record.stage1_cycle]
    assert launch.next_count == 32, "target launch lacked the 32-entry speculation"

    edge = record.delivery_cycle + 1
    assert edge in offers and edge in updates, "missing physical Hwe enqueue or following state"
    cycles = list(range(record.stage1_cycle + 2, edge + 1))
    assert sorted(offers) == cycles and set(updates) == set(offers), "Hwe lacks consecutive edge evidence"
    hold = cycles[:-1]
    assert len(hold) >= case.min_holds and all(not offers[c].hwe.ready for c in hold), "too few physical hold edges"
    first, last = offers[cycles[0]], offers[edge]
    assert last.hwe.ready, "Hwe was ineligible at the presumed accepting rise"
    expected = (record.delivery.valid_mask, record.delivery.enqueue_mask, int(ExceptionType.HARDWARE),
                record.delivery.exception_mask, lane.slot, lane.pc, *lane.ftq, lane.end_offset)
    assert all(offers[c].hwe.payload == expected and offers[c].hwe.entry == last.hwe.entry
               for c in cycles), "Hwe payload or owner changed on hold or acceptance"
    before_first = first.hwe.state
    assert (before_first.count, before_first.tail, before_first.head) == (
        case.prefix_total - OUTPUT_LANES, case.queue_tail_before, case.queue_head_before,
    ), (
        "target lacked the near-full prefix occupancy"
    )
    assert release_cycle is not None and sum(c <= release_cycle for c in hold) >= case.min_holds
    assert all(not offers[c].backend_ready for c in cycles if c <= release_cycle), "decode released before the stimulus"
    released = [c for c in hold if offers[c].backend_ready]
    assert released and released == list(range(released[0], hold[-1] + 1)), (
        "decode effect was not a contiguous final recovery window"
    )
    decode_effective_cycle = released[0]
    decode_effect_latency = decode_effective_cycle - release_cycle
    assert 1 <= decode_effect_latency <= MAX_DECODE_EFFECT_LATENCY, (
        f"decode effect latency out of range: {decode_effect_latency}"
    )
    assert all(offers[c].num_out == OUTPUT_LANES for c in released), "recovery hold did not dequeue full width"
    assert last.backend_ready and last.num_out == OUTPUT_LANES, "physical acceptance lacked decode recovery"
    assert all(offers[c].next_count == 1 for c in hold), "held Hwe did not use its actual lane count"

    for cycle in cycles:
        sample = offers[cycle]
        before, after = sample.hwe.state, updates[cycle]
        fire = int(cycle == edge)
        assert sample.output_valid == (1,) * OUTPUT_LANES
        assert (before.tail, before.first_exception_valid) == (case.queue_tail_before, 0)
        assert after.count == before.count + fire - sample.num_out, (
            f"queue count did not match physical enq/deq at {cycle}: {before.count}+{fire}-{sample.num_out} != {after.count}"
        )
        assert after.tail == advance(before.tail, fire), f"Hwe enqueue pointer mismatch at {cycle}"
        assert after.head == advance(before.head, sample.num_out), (
            f"Hwe dequeue pointer mismatch at {cycle}: {before.head}+{sample.num_out} != {after.head}"
        )
        if fire:
            assert after.entry == last.hwe.entry and after.entry.ftq != before.entry.ftq, "Hwe owner/data were not written"
            assert (after.first_exception_valid, after.first_exception_index, after.first_exception_type) == (
                1, before.tail, int(ExceptionType.HARDWARE),
            ), "Hwe exception was not registered with the inserted entry"
        else:
            assert after.entry == before.entry and not after.first_exception_valid, "Hwe committed while held"
            following = offers[cycle + 1].hwe.state
            assert (after.count, after.tail, after.head, after.entry) == (
                following.count, following.tail, following.head, following.entry,
            ), "queue state did not persist to the next low phase"

    upstream = [(c, offers[c].s1_desc) for c in hold if offers[c].hwe.s1_valid and not offers[c].hwe.s1_ready]
    for _, descriptor in upstream:
        pc, flag, value, size, second = descriptor
        assert (pc, size, second) == (TARGET + 64, 32, 0) and (flag, value) not in {s.owners[0] for s in accepted}, (
            "S1 stall was not on the younger successor transaction"
        )
    if upstream:
        assert [c for c, _ in upstream] == list(range(upstream[0][0], hold[-1] + 1)), "S1 work vanished during hold"
        assert len({descriptor for _, descriptor in upstream}) == 1, "S1 descriptor changed under stall"
    assert reason == "observed_edges" and sum(c <= release_cycle for c, _ in upstream) >= case.min_s1_stalls, (
        "active S1 stall window was not reached before recovery timeout"
    )
    return {
        "hold_edges": hold, "physical_hold_cycles": hold,
        "physical_enqueue_edge": edge, "physical_enqueue_cycle": edge,
        "wb_sample": record.writeback_cycle,
        "s1_data_wait": record.stage1_cycle - record.data_cycle,
        "s1_stalled_edges": [c for c, _ in upstream], "s1_successor": upstream[0][1] if upstream else None,
        "decode_release_requested_after_edge": release_cycle,
        "decode_effective_cycle": decode_effective_cycle,
        "decode_effect_latency": decode_effect_latency,
        "recovery_hold_edges": released, "dequeue_recovery_edge": edge,
        "bin_883_condition_met": True, "bin_885_condition_met": bool(upstream),
        "enqueue_pre": asdict(last.hwe), "enqueue_post": asdict(updates[edge]),
        "queue_before_after_accept": [last.hwe.state.count, updates[edge].count],
        "tail_before_after_accept": [last.hwe.state.tail, updates[edge].tail],
    }
