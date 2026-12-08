"""Deterministic prefix and evidence for a single-fetch Hwe held at IBuffer."""
from dataclasses import dataclass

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


def select_source(requests):
    return len(requests) == 1 and requests[0].pc == TARGET


def select_window(requests, data, faults):
    if faults != (ExceptionType.HARDWARE,):
        return False
    request, = requests
    assert request.size == 32 and not request.taken, "Hwe fetch must be a cold full cacheline"
    assert data == (IMAGE[0x80:0xC0],), "Hwe fetch data mismatch"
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


def check_pressure(samples, record):
    """Require both older windows, blocked Hwe delivery and registered recovery."""
    assert record.data_cycle == record.source_cycle + 1, "unbound S1 data"
    assert record.delivery is not None, "missing Hwe delivery"
    assert record.delivery.accepted and record.delivery.exception is ExceptionType.HARDWARE, (
        "the checked delivery must accept Hwe"
    )
    lane, = record.delivery.lanes
    request, = record.requests
    assert (lane.pc, lane.ftq, lane.end_offset) == (TARGET, request.ftq, 0), "Hwe lane owner mismatch"
    assert record.writeback is not None, "missing Hwe writeback"
    assert record.writeback.redirect is None, "unexpected Hwe writeback redirect"
    assert record.writeback_cycle == record.stage1_cycle + 2, "Hwe writeback edge mismatch"
    assert record.delivery.identity == record.writeback.identity == record.window.identity, (
        "Hwe delivery and writeback identity mismatch"
    )
    assert record.delivery.exception_mask & record.delivery.enqueue_mask == 1 << lane.slot, (
        "accepted lane must carry Hwe"
    )

    accepted = [s for s in samples if s.cycle <= record.delivery_cycle and s.fire]
    expected_pcs = (BASE, BASE + 64, TARGET)
    assert [tuple(req.pc for req in s.requests) for s in accepted] == [
        (pc,) for pc in expected_pcs
    ], "missing or extra accepted prefix or Hwe window"
    assert [s.incoming for s in accepted] == [24, 16, 1], "incorrect prefix fill or Hwe count"
    assert all(s.requests[0].size == 32 and not s.requests[0].taken for s in accepted), (
        "expected three complete fall-through fetch blocks"
    )
    assert len({owner for s in accepted for owner in s.owners}) == 3, "prefix/Hwe FTQ owner reused"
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

    target = [s for s in chain if s.sequence == record.sequence]
    assert [s.cycle for s in target] == list(range(record.stage1_cycle + 1, record.delivery_cycle + 1)), (
        "missing consecutive samples for the target S2 transaction"
    )
    assert len(target) >= 2, "target Hwe never stalled at IBuffer"
    first, last = target[0], target[-1]
    assert all(s.requests == record.requests and s.valid for s in target), "target owner/valid changed"
    expected_payload = (record.delivery.valid_mask, record.delivery.enqueue_mask,
                        int(record.delivery.exception), record.delivery.exception_mask,
                        lane.slot, lane.pc, *lane.ftq, lane.end_offset)
    assert all(s.payload == expected_payload for s in target), "held Hwe payload changed"
    assert all(not s.ready and not s.fire for s in target[:-1]) and last.ready and last.fire, (
        "expected a held target offer followed by acceptance"
    )
    assert all(s.queue == 32 and s.output == OUTPUT_LANES and s.deq == 0 for s in target), (
        "expected the prefix to occupy 32 queue entries and all eight output lanes"
    )
    launch = next(s for s in chain if s.cycle == record.stage1_cycle)
    assert launch.next_count == 32 and not first.ready, "expected full speculative count to block Hwe"
    assert all(s.next_count == 1 for s in target[:-1]), "expected actual Hwe count on every held edge"
    return {
        "s1_wait_cycles": record.stage1_cycle - record.data_cycle,
        "ibuffer_wait_cycles": len(target) - 1,
        "prefix_accept_cycles": [s.cycle for s in accepted[:-1]],
        "first_hold_cycle": first.cycle,
        "delivery_cycle": last.cycle,
        "ftq": request.ftq,
    }
