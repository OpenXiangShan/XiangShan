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
    BASE, CNOP, IBUFFER_PROBES, IMAGE, NOP, TARGET, PressureSample, attach,
    check_pressure, ibuffer_aliases, select_source, select_window,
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
    with pytest.raises(AssertionError, match="never stalled"):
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
    collector = NativeCollector(env.dut, select_source=select_source, select_window=select_window)
    samples = []
    status = Outcome.RUNTIME_ERROR
    error = None
    proof = None
    try:
        samples = attach(env, collector)
        LoadProgramSequence(image=ProgramImage(payload=IMAGE, base_addr=BASE), step_cycles=0).run(env)
        env.icache_agent.configure(hit_latency=1, miss_latency=20, miss_rate=0.0,
                                   seed=1, back_to_back_rate=0.0)
        SetIcachePrefetch(False).run(env)

        def hold_and_inject():
            env.backend_model.set_can_accept(0)
            env.icache_agent.inject_response_fault_at(TARGET, corrupt=1)

        # Power-on reset precedes all three fetches. No fence or redirect is
        # injected between the prefix and the faulting refill.
        env.initialize(reset_vector=BASE, bare_mode=True, before_release=hold_and_inject)
        for _ in range(2048):
            env.step(1)
            if collector.completed:
                break
        assert not env.monitor.get_errors(), f"frontend monitor errors: {env.monitor.get_errors()!r}"
        status = finish_status(collector)
        if status is Outcome.PASS:
            record, = collector.completed
            assert env.icache_agent.get_stats()["corrupt_resp_count"] == 1, "expected one corrupt refill"
            corrupt_beats = [r for r in env.icache_agent.response_records if r["corrupt"]]
            assert [r["address"] for r in corrupt_beats] == [TARGET, TARGET], "corrupt refill address mismatch"
            proof = check_pressure(samples, record)
    except (AssertionError, ValueError) as exc:
        status, error = Outcome.CHECKER_ERROR, str(exc)
        raise
    except Exception as exc:
        status, error = Outcome.RUNTIME_ERROR, repr(exc)
        raise
    finally:
        env.backend_model.set_can_accept(1)
        artifact = Path(os.environ["TB_ARTIFACT_DIR"]) / "single-hwe-held.json"
        with artifact.open("x") as stream:
            json.dump({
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
            }, stream, indent=2, default=lambda value: value.hex())
    if status is not Outcome.PASS:
        pytest.fail(status.value)
