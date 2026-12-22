"""Directed real-DUT producer for BIN-815 (ifu_cacheable_flush.bpu_miss_allows)."""

from __future__ import annotations

from collections import deque
import os

import pytest

from env.funcov.py.icache.flush_from_bpu import (
    BpuS3Flush,
    ftq_ptr_is_strictly_after_current,
)
from tests.py.support.bpu_target_program import build_bpu_target_change_program
from tests.py.support.dut_support import cycle_limit, read_dut_signal


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_BASE = 0x8000_0000
_TARGET = ("ifu_cacheable_flush", "bpu_miss_allows")

_SIGNALS = {
    "req_valid": (
        "Frontend_top.Frontend.inner_icache.mainPipe.io_toIfu_req_valid",
        "inner_icache.io_toIfu_req_valid",
    ),
    "req_ready": (
        "Frontend_top.Frontend.inner_icache.mainPipe.io_toIfu_req_ready",
        "inner_icache.io_toIfu_req_ready",
    ),
    "icache_req_valid": ("inner_icache.io_toIfu_req_valid",),
    "icache_req_ready": ("inner_icache.io_toIfu_req_ready",),
    "s0_fire": (
        "Frontend_top.Frontend.inner_ifu.s0_fire",
        "inner_ifu.s0_fire",
    ),
    "s0_flush": (
        "Frontend_top.Frontend.inner_ifu.s0_flush",
        "inner_ifu.s0_flush",
    ),
    "s0_flush_bpu": (
        "Frontend_top.Frontend.inner_ifu.s0_flushFromBpu",
        "inner_ifu.s0_flushFromBpu",
    ),
    "bpu_s3_valid": (
        "inner_icache.io_fromFtq_flushFromBpu_s3_valid",
        "Frontend_top.Frontend.inner_icache.mainPipe.io_flushFromBpu_s3_valid",
    ),
    "bpu_s3_flag": (
        "Frontend_top.Frontend.inner_bpu.s3_ftqPtr_flag",
        "inner_icache.io_fromFtq_flushFromBpu_s3_bits_flag",
    ),
    "bpu_s3_value": (
        "Frontend_top.Frontend.inner_bpu.s3_ftqPtr_value",
        "inner_icache.io_fromFtq_flushFromBpu_s3_bits_value",
    ),
    "req0_flag": (
        "inner_icache.io_toIfu_req_bits_info_0_ftqIdx_flag",
        "mainPipe.io_toIfu_req_bits_info_0_ftqIdx_flag",
    ),
    "req0_value": (
        "inner_icache.io_toIfu_req_bits_info_0_ftqIdx_value",
        "mainPipe.io_toIfu_req_bits_info_0_ftqIdx_value",
    ),
    "ifu_req0_flag": ("inner_ifu.s0_fetchBlock_0_ftqIdx_flag",),
    "ifu_req0_value": ("inner_ifu.s0_fetchBlock_0_ftqIdx_value",),
    "fence": ("Frontend_top.io_fencei",),
    "backend_redirect": ("Frontend_top.io_backend_toFtq_redirect_valid",),
}


def _snapshot(env) -> dict:
    return {
        "cycle": int(env.current_cycle),
        **{
            name: read_dut_signal(env, aliases, required=True)
            for name, aliases in _SIGNALS.items()
        },
    }


def _qualified(sample: dict) -> bool:
    return (
        sample["req_valid"] == 1
        and sample["req_ready"] == 1
        and sample["s0_fire"] == 1
        and sample["s0_flush"] == 0
        and sample["bpu_s3_valid"] == 1
        and sample["s0_flush_bpu"] == 0
    )


@pytest.fixture(autouse=True)
def _enable_flush_sampler(monkeypatch):
    # The native hit count is part of this test's assertions.
    if "TB_ENABLE_FUNCTIONAL_COVERAGE" not in os.environ:
        monkeypatch.setenv("TB_ENABLE_FUNCTIONAL_COVERAGE", "1")


@pytest.mark.skipif(not _RUN_DUT, reason="requires a serialized DUT slot")
@pytest.mark.funcov_bins("BIN-815")
def test_ifu_accepts_request_on_nonmatching_bpu_flush(env) -> None:
    payload, trace, program = build_bpu_target_change_program(_BASE)
    env.load_program(payload, _BASE)
    env.initialize(reset_vector=_BASE, bare_mode=True, reset_cycles=20)
    assert not env.monitor.get_errors()
    env.monitor.clear()
    env.monitor.set_expected_pc(_BASE)
    env.set_bp_ctrl_enable(ittage_enable=0)
    env.backend_model.set_golden_trace(trace)

    recorder = env.functional_coverage
    assert recorder is not None and recorder.env is env
    tail: deque[dict] = deque(maxlen=32)
    matched: dict | None = None
    matching_bpu_flush_cycles = 0
    s0_flush_cycles = 0
    fence_active = False

    for _ in range(cycle_limit("TB_BIN815_MAX_CYCLES", 4000)):
        env.step(1)
        sample = _snapshot(env)
        tail.append(sample)
        fence_active = fence_active or sample["fence"] != 0
        if sample["s0_flush"] != 0:
            s0_flush_cycles += 1
        if sample["bpu_s3_valid"] == 1 and sample["s0_flush_bpu"] == 1:
            matching_bpu_flush_cycles += 1
        if _qualified(sample):
            matched = sample
            break

    assert matched is not None, {
        "reason": "no exact BIN-815 accept coincidence was produced by the architectural JALR program",
        "tail": list(tail),
        "backend": env.backend_model.get_stats(),
        "monitor_errors": env.monitor.get_errors(),
    }
    assert matched["fence"] == 0, {
        "reason": "exact BIN-815 witness was confounded by fence.i",
        "matched": matched,
    }

    assert matched["icache_req_valid"] == matched["req_valid"] == 1
    assert matched["icache_req_ready"] == matched["req_ready"] == 1
    assert (matched["ifu_req0_flag"], matched["ifu_req0_value"]) == (
        matched["req0_flag"], matched["req0_value"]
    )
    assert ftq_ptr_is_strictly_after_current(
        BpuS3Flush(
            valid=matched["bpu_s3_valid"],
            flag=matched["bpu_s3_flag"],
            value=matched["bpu_s3_value"],
        ),
        (matched["req0_flag"], matched["req0_value"]),
    ) is True
    assert matched["backend_redirect"] == 0

    # One more rising edge commits the matched state and gives the postgate a
    # following edge to confirm the acceptance did not remain held.
    env.step(1)
    native_hint_count = recorder.hit_count_by_bin_id("BIN-815")
    assert recorder.key_hit(*_TARGET), {
        "reason": "native BIN-815 sampler did not credit the exact producer cycle",
        "matched": matched,
        "matching_bpu_flush_cycles": matching_bpu_flush_cycles,
        "s0_flush_cycles": s0_flush_cycles,
        "native_hint_count": native_hint_count,
        "backend": env.backend_model.get_stats(),
    }
    assert native_hint_count == 1, {
        "reason": "directed producer must emit exactly one native BIN-815 hint",
        "matched": matched,
        "native_hint_count": native_hint_count,
    }
    assert recorder.hit_detail_by_bin_id("BIN-815") is not None
    env._emit_event("bin815.bpu_miss_allows_exact_producer", {
        "program": program,
        "matched_cycle": matched["cycle"],
        "matched": matched,
        "fst_commit_cycle": int(env.current_cycle),
        "fst_commit_extra_edges": 1,
        "native_hint_count": native_hint_count,
        "matching_bpu_flush_cycles": matching_bpu_flush_cycles,
        "s0_flush_cycles": s0_flush_cycles,
        "matched_fence": matched["fence"],
        "fence_seen_during_wait": fence_active,
        "synthetic_resolve": False,
        "canonical_promotion": False,
    })
    assert not env.monitor.get_errors()
    assert not env.get_errors()
