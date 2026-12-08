"""Independent pressure witness gate and a separately grant-gated DUT candidate."""
from dataclasses import asdict, replace
import json
import os
from pathlib import Path
from types import SimpleNamespace

import pytest

from env.core.transactions import ProgramImage
from env.runtime.fixtures import dut, env, frontend_init_config
from env.runtime.frontend_init import FrontendInitConfig
from env.sequences import LoadProgramSequence
from tests.py.icache.directed_dut.support import SetIcachePrefetch

from .ifu_hwe_pressure import (
    BASE, CNOP, IBUFFER_PROBES, IMAGE, NOP, PRESSURE_SEEDS, TARGET, HweOffer, PressureSample,
    QueueEntry, QueueState, attach, attach_physical_enqueue, check_pressure, ibuffer_aliases,
    make_pressure_case, select_source, select_window,
)
from .ifu_priority import ExceptionType, FetchBlock, FetchWindow, predict
from .ifu_priority_batch import Outcome, finish_status
from .ifu_priority_native import NativeCollector, Request


def _witness():
    requests = tuple(Request((0, i), pc, 32, False) for i, pc in enumerate((BASE, BASE + 64, TARGET)))
    window = FetchWindow(3, 0, (FetchBlock(requests[2].ftq, TARGET, IMAGE[128:192],
                                         exception=ExceptionType.HARDWARE),))
    delivery, writeback = predict(window)
    record = SimpleNamespace(
        sequence=3, source_cycle=13, data_cycle=14, stage1_cycle=14, delivery_cycle=16,
        writeback_cycle=16, requests=(requests[2],), window=window,
        delivery=delivery, writeback=writeback,
    )
    payload = (1, 1, 5, 1, 0, TARGET, 0, 2, 0)
    # Hwe reaches S1 and advances immediately at cycle 14. The held S2 offer
    # supplies its truncated lane count in cycle 15, so IBuffer accepts at 16.
    samples = [
        PressureSample(11, 0, 0, 0, 0, 0, 16, 1, 1, 1, 24, 1, (requests[0],)),
        PressureSample(12, 0, 0, 24, 0, 8, 16, 1, 0, 0, 0, None),
        PressureSample(13, 0, 0, 16, 8, 0, 16, 1, 0, 0, 0, None),
        PressureSample(14, 0, 0, 16, 8, 0, 32, 1, 1, 1, 16, 2, (requests[1],)),
        PressureSample(15, 0, 0, 32, 8, 0, 1, 0, 1, 0, 1, 3, (requests[2],), payload),
        PressureSample(16, 0, 0, 32, 8, 0, 1, 1, 1, 1, 1, 3, (requests[2],), payload),
    ]
    return samples, record


def test_fixed_image_admits_full_cold_fetches_and_speculative_hold():
    assert IMAGE[:64] == CNOP * 16 + NOP * 8
    assert IMAGE[64:128] == NOP * 16
    assert IMAGE[128:192] == b"\x00\x00" + CNOP * 31
    requests = (Request((0, 2), TARGET, 32, False),)
    assert select_source(requests)
    assert select_window(requests, (IMAGE[128:192],), (ExceptionType.HARDWARE,))
    assert not select_window(requests, (IMAGE[128:192],), (ExceptionType.NONE,))
    samples, record = _witness()
    proof = check_pressure(samples, record)
    assert proof["s1_wait_cycles"] == 0
    assert proof["ibuffer_wait_cycles"] == 1
    assert proof["prefix_accept_cycles"] == [11, 14]


@pytest.mark.parametrize(("at", "changes", "reason"), [
    (3, {"incoming": 15}, "prefix fill"),
    (2, {"backend_ready": 1}, "decode released"),
    (3, {"flush": 1}, "queue flushed"),
    (4, {"cycle": 14}, "missing or repeated IBuffer occupancy sample"),
    (4, {"queue": 31}, "occupancy recurrence"),
    (4, {"output": 7}, "output occupancy recurrence"),
    (4, {"ready": 1, "fire": 1}, "missing or extra accepted prefix or Hwe window"),
    (4, {"ready": 1}, "handshake mismatch"),
    (4, {"sequence": 4}, "missing consecutive samples"),
    (4, {"requests": (Request((1, 2), TARGET, 32, False),)}, "owner/valid changed"),
    (4, {"payload": (1, 1, 5, 1, 0, TARGET, 1, 2, 0)}, "held Hwe payload changed"),
    (4, {"next_count": 32}, "ready recurrence"),
])
def test_schedule_or_wrong_transaction_cannot_establish_pressure(at, changes, reason):
    samples, record = _witness()
    samples[at] = replace(samples[at], **changes)
    with pytest.raises(AssertionError, match=reason):
        check_pressure(samples, record)


def test_missing_pressure_probe_fails_closed():
    env = SimpleNamespace(dut=object(), register_pre_drive_cycle_observer=lambda observe: observe(1, env))
    collector = SimpleNamespace(s2=None, read=lambda _stem: 0)
    with pytest.raises(AssertionError, match="missing IBuffer pressure probe allowEnq"):
        attach(env, collector)


@pytest.mark.parametrize(("overrides", "error"), [
    ({}, None),
    ({"allowEnq": (2, 1)}, "invalid IBuffer pressure probe allowEnq"),
    ({"allowEnq": (0, 2)}, "invalid IBuffer pressure probe allowEnq"),
    ({"numValid": (0, 0)}, "invalid IBuffer pressure probe numValid"),
])
def test_pressure_probe_accepts_xspcomm_scalar_width(overrides, error):
    class Pin:
        def __init__(self, width, value):
            self.width = width
            self.value = value

        def W(self):
            return self.width

    pins = {
        ibuffer_aliases(stem)[0]: Pin(*overrides.get(stem, (0 if width == 1 else width, int(stem == "allowEnq"))))
        for stem, width in IBUFFER_PROBES.items()
    }
    env = SimpleNamespace(dut=SimpleNamespace(GetInternalSignal=pins.get),
                          register_pre_drive_cycle_observer=lambda observe: observe(1, env))
    collector = SimpleNamespace(s2=None, read=lambda stem: int(stem == "io_toIBuffer_ready"),
                                on_cycle=lambda _cycle, _env: None)
    if error:
        with pytest.raises(AssertionError, match=error):
            attach(env, collector)
    else:
        sample, = attach(env, collector)
        assert (sample.ready, sample.backend_ready, sample.queue, sample.output) == (1, 0, 0, 0)


def test_unstalled_and_missing_writeback_fail():
    samples, record = _witness()
    samples[-1] = replace(samples[-1], cycle=15)
    samples.pop(-2)
    samples[-2] = replace(samples[-2], next_count=1)
    record.delivery_cycle = 15
    with pytest.raises(AssertionError, match="target IBuffer wait differs from expected"):
        check_pressure(samples, record)
    record.writeback = None
    with pytest.raises(AssertionError, match="missing Hwe writeback"):
        check_pressure(samples, record)


@pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1" or os.getenv("TB_IFU_HWE_PRESSURE") != "1",
    reason="requires separate Coord grant for held Hwe",
)
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
def test_native_single_hwe_with_occupied_ibuffer(env):
    _run_pressure(env, image=IMAGE, target=TARGET, source=select_source, window=select_window,
                  check=check_pressure, artifact_name="single-hwe-held.json")


_SEEDED_CASES = tuple(make_pressure_case(seed) for seed in PRESSURE_SEEDS)


def _seeded_witness(case):
    counts = case.prefix_counts
    specs = case.manifest_row()
    target = Request((0, len(counts)), case.target, 32, False)
    start = case.target - BASE
    block = FetchBlock(target.ftq, target.pc, case.image[start:start + 64],
                       exception=ExceptionType.HARDWARE)
    slot = specs["hwe_lane"]
    window = FetchWindow(len(counts) + 1, slot, (block,))
    delivery, writeback = predict(window)
    record = SimpleNamespace(sequence=window.sequence, source_cycle=13, data_cycle=14,
                             stage1_cycle=14, delivery_cycle=15 + case.expected_wait,
                             writeback_cycle=16, requests=(target,), window=window,
                             delivery=delivery, writeback=writeback)
    samples, _ = _witness()
    if len(counts) == 1:
        count, = counts
        samples[:4] = [
            replace(samples[0], incoming=count, next_count=count),
            replace(samples[1], queue=count, next_count=count, ready=int(count < 48 - count)),
            replace(samples[2], queue=count - 8, next_count=count),
            replace(samples[3], queue=count - 8, valid=0, fire=0, incoming=0,
                    sequence=None, requests=()),
        ]
    mask = 1 << slot
    offer = replace(samples[4], queue=specs["queue_at_first_offer"], sequence=record.sequence,
                    requests=(target,), payload=(mask, mask, 5, mask, slot, target.pc, *target.ftq, 0))
    samples[4:] = [offer] if case.expected_wait else []
    samples.append(replace(offer, cycle=record.delivery_cycle, ready=1, fire=1))
    old_entry = QueueEntry(0, 0, (0, 0), 0)
    entry = QueueEntry(0x00010000, 1, target.ftq, 0)
    index = sum(counts)
    before = QueueState(index - 8, (0, index), (0, 8), 0, (0, 0), 0, old_entry)
    after = QueueState(index - 7, (0, index + 1), (0, 8), 1, (0, index), 5, entry)
    edge = record.delivery_cycle + 1
    physical = HweOffer(1, offer.payload, entry, 0, 1, before)
    offers, updates = {edge: physical}, {edge: after}
    if case.expected_wait:
        offers[edge - 1] = replace(physical, ready=0)
        updates[edge - 1] = before
    return samples, record, offers, updates


@pytest.mark.parametrize("case", _SEEDED_CASES, ids=lambda case: case.name)
def test_seeded_pressure_boundary_and_lane(case):
    assert make_pressure_case(case.seed) == case
    for block, count in enumerate(case.prefix_counts):
        data = case.image[block * 64:(block + 1) * 64]
        clean, _ = predict(FetchWindow(block, 0, (FetchBlock((0, block), BASE + block * 64, data),)))
        assert len(data) == 64 and len(clean.lanes) == count
    samples, record, offers, updates = _seeded_witness(case)
    assert case.select_source(record.requests)
    assert case.select_window(record.requests, (record.window.blocks[0].data,), (ExceptionType.HARDWARE,))
    assert not case.select_window(record.requests, (record.window.blocks[0].data,), (ExceptionType.NONE,))
    proof = case.check_completed(samples, record, offers, updates)
    assert proof["ibuffer_wait_cycles"] == case.expected_wait
    assert (proof["first_hold_cycle"] is None) == (case.expected_wait == 0)
    assert proof["physical_enqueue_cycle"] == record.delivery_cycle + 1
    assert len(proof["physical_hold_cycles"]) == case.expected_wait
    assert proof["held_to_accept_payload"] == bool(case.expected_wait)
    assert not proof["two_consecutive_hold_edges"] and not proof["s1_stalled_on_hold_cycles"]
    assert {key: proof[key] for key in (
        "queue_at_first_offer", "free_at_first_offer", "output_at_first_offer", "hwe_lane",
    )} == {key: case.manifest_row()[key] for key in (
        "queue_at_first_offer", "free_at_first_offer", "output_at_first_offer", "hwe_lane",
    )}


def test_equal_capacity_layouts_are_distinct():
    first, second = (make_pressure_case(seed) for seed in (104, 105))
    assert first.image[:64] != second.image[:64]
    assert first.image[64:] == second.image[64:]


def test_seeded_control_cannot_pass_as_waiting_case():
    control = make_pressure_case(101)
    samples, record, offers, updates = _seeded_witness(control)
    with pytest.raises(AssertionError, match="target IBuffer wait differs from expected"):
        replace(control, expected_wait=1).check_completed(samples, record, offers, updates)


@pytest.mark.parametrize("defect", ["s1-data", "early-ready", "alignment", "exception-mask", "writeback-owner"])
def test_seeded_hwe_rejects_wrong_transaction_evidence(defect):
    case = make_pressure_case(107)
    samples, record, offers, updates = _seeded_witness(case)
    if defect == "s1-data":
        with pytest.raises(AssertionError, match="Hwe fetch data mismatch"):
            case.select_window(record.requests, (CNOP * 32,), (ExceptionType.HARDWARE,))
        return
    if defect == "early-ready":
        samples[-2] = replace(samples[-2], ready=1)
        message = "handshake mismatch"
    elif defect == "alignment":
        lane, = record.delivery.lanes
        record.delivery = replace(record.delivery, lanes=(replace(lane, slot=0),))
        message = "accepted prefix alignment"
    elif defect == "exception-mask":
        record.delivery = replace(record.delivery, exception_mask=0)
        message = "accepted lane must carry Hwe"
    else:
        identity = replace(record.writeback.identity, owners=((1, 0),))
        record.writeback = replace(record.writeback, identity=identity)
        message = "writeback identity mismatch"
    with pytest.raises(AssertionError, match=message):
        case.check_completed(samples, record, offers, updates)


@pytest.mark.parametrize(("defect", "message"), [
    ("eof", "missing physical Hwe enqueue"),
    ("pointer", "enqueue pointer did not advance"),
    ("count", "queue count or dequeue pointer mismatch"),
    ("owner", "queue entry owner/data not written"),
    ("instr", "physical Hwe payload changed"),
    ("exception-index", "exception register points to the wrong entry"),
])
def test_eligible_offer_requires_physical_enqueue(defect, message):
    case = make_pressure_case(110)
    samples, record, offers, updates = _seeded_witness(case)
    edge = record.delivery_cycle + 1
    after = updates[edge]
    if defect == "eof":
        updates.pop(edge)
    elif defect == "pointer":
        updates[edge] = replace(after, tail=offers[edge].state.tail)
    elif defect == "count":
        updates[edge] = replace(after, count=offers[edge].state.count)
    elif defect == "owner":
        updates[edge] = replace(after, entry=replace(after.entry, ftq=(0, 1)))
    elif defect == "instr":
        held = offers[edge - 1]
        offers[edge - 1] = replace(held, entry=replace(held.entry, instr=0x13))
    else:
        updates[edge] = replace(after, first_exception_index=(0, 0))
    with pytest.raises(AssertionError, match=message):
        case.check_completed(samples, record, offers, updates)


def test_upstream_s1_stall_requires_valid_during_the_hold_edge():
    case = make_pressure_case(107)
    samples, record, offers, updates = _seeded_witness(case)
    held = record.delivery_cycle
    offers[held] = replace(offers[held], s1_valid=1, s1_ready=0)
    assert case.check_completed(samples, record, offers, updates)["s1_stalled_on_hold_cycles"] == [held]


@pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1" or os.getenv("TB_IFU_HWE_PRESSURE_MATRIX") != "1",
    reason="requires Coord grant for the single-Hwe pressure matrix",
)
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
@pytest.mark.parametrize("case", _SEEDED_CASES, ids=lambda case: case.name)
def test_native_single_hwe_pressure_seed(env, case):
    _run_pressure(env, image=case.image, target=case.target, source=case.select_source,
                  window=case.select_window, check=case.check_completed,
                  artifact_name=f"{case.name}.json", seed=case.seed, physical_case=case)


def _run_pressure(env, *, image, target, source, window, check, artifact_name, seed=1, physical_case=None):
    collector = NativeCollector(env.dut, select_source=source, select_window=window)
    samples = []
    status = Outcome.RUNTIME_ERROR
    error = None
    proof = None
    offers, updates = {}, {}
    try:
        samples = attach(env, collector)
        if physical_case is not None:
            attach_physical_enqueue(env, collector, physical_case, offers, updates)
        LoadProgramSequence(image=ProgramImage(payload=image, base_addr=BASE), step_cycles=0).run(env)
        env.icache_agent.configure(hit_latency=1, miss_latency=20, miss_rate=0.0,
                                   seed=seed, back_to_back_rate=0.0)
        SetIcachePrefetch(False).run(env)

        def hold_and_inject():
            env.backend_model.set_can_accept(0)
            env.icache_agent.inject_response_fault_at(target, corrupt=1)

        # Power-on reset precedes all fetches. No fence or redirect is
        # injected between the prefix and the faulting refill.
        env.initialize(reset_vector=BASE, bare_mode=True, before_release=hold_and_inject)
        for _ in range(2048):
            env.step(1)
            if collector.completed and (
                physical_case is None or env.current_cycle >= collector.completed[0].delivery_cycle + 1
            ):
                break
        assert not env.monitor.get_errors(), f"frontend monitor errors: {env.monitor.get_errors()!r}"
        status = finish_status(collector)
        if status is Outcome.PASS and physical_case is not None and env.current_cycle <= collector.completed[0].delivery_cycle:
            status = Outcome.INCOMPLETE_EVIDENCE
        if status is Outcome.PASS:
            record, = collector.completed
            assert env.icache_agent.get_stats()["corrupt_resp_count"] == 1, "expected one corrupt refill"
            corrupt_beats = [r for r in env.icache_agent.response_records if r["corrupt"]]
            assert [r["address"] for r in corrupt_beats] == [target, target], "corrupt refill address mismatch"
            proof = check(samples, record, offers, updates) if physical_case is not None else check(samples, record)
    except (AssertionError, ValueError) as exc:
        status, error = Outcome.CHECKER_ERROR, str(exc)
        raise
    except Exception as exc:
        status, error = Outcome.RUNTIME_ERROR, repr(exc)
        raise
    finally:
        env.backend_model.set_can_accept(1)
        artifact = Path(os.environ["TB_ARTIFACT_DIR"]) / artifact_name
        evidence = {
            "status": status.value,
            "error": error,
            "proof": proof,
            "source_candidates": collector.source_candidates,
            "target_windows": collector.window_candidates,
            "discarded": collector.discarded,
            "samples": [asdict(s) for s in samples],
            "completed": [asdict(record) for record in collector.completed],
            "probe_paths": collector.read.paths,
            "refills": env.icache_agent.response_records,
        }
        if physical_case is not None:
            evidence["case"] = physical_case.manifest_row()
            evidence["pre_edge_offers"] = {cycle: asdict(offer) for cycle, offer in offers.items()}
            evidence["post_edge_state"] = {cycle: asdict(state) for cycle, state in updates.items()}
        with artifact.open("x") as stream:
            json.dump(evidence, stream, indent=2, default=lambda value: value.hex())
    if status is not Outcome.PASS:
        pytest.fail(status.value)
