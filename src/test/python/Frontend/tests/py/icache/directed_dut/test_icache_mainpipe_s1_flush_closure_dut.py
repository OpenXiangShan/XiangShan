"""Directed DUT closure for ICache MainPipe s1 flush functional coverage."""

from __future__ import annotations

from env.runtime.frontend_init import (
    FrontendInitConfig,
    initialize_frontend,
)

import os
from collections.abc import (
    Callable,
)

import pytest

from env.funcov.py.icache.flush_from_bpu import (
    BpuS3Flush,
    ftq_ptr_matches_or_before,
    ftq_ptr_is_strictly_after_current,
)
from tests.py.icache.directed_dut.support import (
    cycle_limit as _cycle_limit,
    read_dut_signal as _try_read,
    MAINPIPE_FLUSH_SIGNALS,
    train_bpu_s3_override,
    wait_until,
    make_bpu_s3_init_config,
    make_cacheable_init_config,
    register_mainpipe_observer,
)


pytestmark = pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1",
    reason="requires compiled DUT",
)
_BASE = 0x8004_0000
_REDIRECT_BASE = 0x8005_0000
_MAIN = "Frontend_top.Frontend.inner_icache.mainPipe."


def _aliases(name: str) -> tuple[str, str]:
    return (name, f"TOP.{name}")


_SIGNALS = {
    **MAINPIPE_FLUSH_SIGNALS,
    "s1_valid": ("inner_icache.mainPipe.s1_valid", *_aliases(_MAIN + "s1_valid")),
    "s1_ready": ("inner_icache.mainPipe.s1_ready", *_aliases(_MAIN + "s1_ready")),
    "s1_fire": ("inner_icache.mainPipe.s1_fire", *_aliases(_MAIN + "s1_fire")),
    "s1_flush": (_MAIN + "s1_flush", "inner_icache.mainPipe.s1_flush"),
    "to_ifu_valid": (_MAIN + "io_toIfu_req_valid", "inner_icache.mainPipe.io_toIfu_req_valid"),
    "s1_ftq0_flag": ("inner_icache.mainPipe.s1_req_0_ftqIdx_flag", *_aliases(_MAIN + "s1_req_0_ftqIdx_flag")),
    "s1_ftq0_value": ("inner_icache.mainPipe.s1_req_0_ftqIdx_value", *_aliases(_MAIN + "s1_req_0_ftqIdx_value")),
    "miss_resp_valid": (_MAIN + "io_missResp_valid", "inner_icache.mainPipe.io_missResp_valid"),
}

for _index in range(4):
    _SIGNALS[f"should_fetch_{_index}"] = (
        f"inner_icache.mainPipe.s1_shouldFetch_{_index}",
        *_aliases(f"{_MAIN}s1_shouldFetch_{_index}"),
    )
    _SIGNALS[f"mshr_valid_{_index}"] = (
        f"inner_icache.mainPipe.s1_mshrValid_{_index // 2}_{_index % 2}",
        *_aliases(f"{_MAIN}s1_mshrValid_{_index // 2}_{_index % 2}"),
    )


def _read(env, key: str) -> int:
    return int(_try_read(env, _SIGNALS[key], required=True))


def _snapshot(env) -> dict:
    return {
        "cycle": int(env.current_cycle),
        **{key: _read(env, key) for key in _SIGNALS},
    }


def _register_s1_observer(env) -> list[dict]:
    samples: list[dict] = []

    def observe(cycle, active_env) -> None:
        samples.append({"cycle": int(cycle), **{key: _read(active_env, key) for key in _SIGNALS}})

    env.register_cycle_observer(observe)
    return samples


def _run_until(env, predicate: Callable[[], bool], *, max_cycles: int, label: str) -> None:
    wait_until(
        env,
        predicate,
        max_cycles=max_cycles,
        label=label,
        snapshot=lambda: _snapshot(env),
        diagnostics=lambda: {
            "icache": env.icache_agent.get_stats(),
            "backend": env.backend_model.get_stats(),
            "monitor_errors": env.monitor.get_errors(),
        },
    )


def _bpu_is_after_s1(sample: dict) -> bool:
    return ftq_ptr_is_strictly_after_current(
        BpuS3Flush(
            valid=sample["bpu_valid"],
            flag=sample["bpu_flag"],
            value=sample["bpu_value"],
        ),
        (sample["s1_ftq0_flag"], sample["s1_ftq0_value"]),
    ) is True


def _bpu_matches_s1(sample: dict) -> bool:
    return ftq_ptr_matches_or_before(
        BpuS3Flush(
            valid=sample["bpu_valid"],
            flag=sample["bpu_flag"],
            value=sample["bpu_value"],
        ),
        (sample["s1_ftq0_flag"], sample["s1_ftq0_value"]),
    ) is True


def _pending_response(env, *, min_cycles: int = 0):
    candidates = [
        item
        for item in getattr(env.icache_agent, "pending", ())
        if int(getattr(item, "ready_cycle", -1))
        >= int(env.current_cycle) + int(min_cycles)
    ]
    return min(candidates, key=lambda item: int(getattr(item, "ready_cycle"))) if candidates else None


def _redirect_and_check_flush(env, samples):
    start = len(samples)
    env.backend_model.inject_redirect(_REDIRECT_BASE, "ctrl_redirect", delay_cycles=0)
    for _ in range(32):
        env.step(1)
        sample = samples[-1]
        if sample["io_flush"]:
            assert sample["s1_flush"] and not sample["to_ifu_valid"] and not sample["s1_fire"], sample
            assert not env.monitor.get_errors()
            return
    raise AssertionError({"reason": "redirect did not reach ICache", "samples": samples[start:]})


def _pending_miss(sample: dict) -> bool:
    return (
        int(sample["s1_valid"]) == 1
        and int(sample["to_ifu_valid"]) == 0
        and any(int(sample[f"should_fetch_{index}"]) for index in range(4))
    )


def _raw_refill_match(sample: dict) -> bool:
    return int(sample["miss_resp_valid"]) == 1 and any(
        int(sample[f"mshr_valid_{index}"]) for index in range(4)
    )


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-616", "BIN-736", "BIN-742", "BIN-743", "BIN-745")
def test_tc_icache_mainpipe_s1_global_flush_hit(env) -> None:
    samples = _register_s1_observer(env)
    initialize_frontend(env, make_cacheable_init_config(env.config, _BASE, latency=1))

    _run_until(
        env,
        lambda: _read(env, "s1_valid") == 1
        and _read(env, "to_ifu_valid") == 1
        and _read(env, "s1_flush") == 0,
        max_cycles=_cycle_limit("TB_ICACHE_S1_HIT_WINDOW_WAIT", 6000),
        label="completed s1 hit/fetch response",
    )
    _redirect_and_check_flush(env, samples)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-769")
def test_tc_icache_mainpipe_s1_global_flush_pending_miss(env) -> None:
    samples = _register_s1_observer(env)
    initialize_frontend(env, make_cacheable_init_config(env.config, _BASE, latency=48))

    _run_until(
        env,
        lambda: _pending_miss(_snapshot(env)),
        max_cycles=_cycle_limit("TB_ICACHE_S1_PENDING_MISS_WAIT", 6000),
        label="s1 pending miss",
    )
    _redirect_and_check_flush(env, samples)


@pytest.mark.funcov_bins("BIN-618")
def test_tc_icache_mainpipe_s1_bpu_miss(env) -> None:
    samples = _register_s1_observer(env)
    initialize_frontend(env, make_bpu_s3_init_config(env.config, seed=26135))
    train_bpu_s3_override(env, max_cycles=_cycle_limit("TB_ICACHE_S1_BPU_MISS_MAX_CYCLES", 512))
    for sample in samples:
        if sample["s1_valid"] and not sample["io_flush"] and _bpu_is_after_s1(sample):
            assert not sample["s1_flush"], sample
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-620")
def test_tc_icache_mainpipe_late_refill_after_flush(env) -> None:
    register_mainpipe_observer(env)
    initialize_frontend(env, make_cacheable_init_config(env.config, _BASE, latency=64))

    _run_until(
        env,
        lambda: _pending_miss(_snapshot(env)),
        max_cycles=_cycle_limit("TB_ICACHE_S1_LATE_REFILL_PENDING_WAIT", 6000),
        label="s1 pending miss before refill",
    )
    delayed = _pending_response(env, min_cycles=4)
    assert delayed is not None, {
        "reason": "no delayed ICache response is associated with the pending miss",
        "pending": list(getattr(env.icache_agent, "pending", ())),
    }
    delayed_key = (
        int(getattr(delayed, "source")),
        int(getattr(delayed, "addr")),
    )
    env.backend_model.inject_redirect(_REDIRECT_BASE, "ctrl_redirect", delay_cycles=0)
    env.step(1)
    _run_until(
        env,
        lambda: any(
            (int(record["source"]), int(record["address"])) == delayed_key
            and int(record["beat_idx"]) == 1
            for record in env.icache_agent.get_stats().get("response_records", [])
        ),
        max_cycles=_cycle_limit("TB_ICACHE_S1_LATE_RESPONSE_WAIT", 256),
        label="late response after the old s1 context was flushed",
    )
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-621", "BIN-706")
def test_tc_icache_mainpipe_flush_refill_race(env) -> None:
    samples = _register_s1_observer(env)
    initialize_frontend(env, make_cacheable_init_config(env.config, _BASE, latency=1))

    _run_until(
        env,
        lambda: _read(env, "s1_valid") == 1
        and _read(env, "to_ifu_valid") == 1
        and _read(env, "s1_flush") == 0,
        max_cycles=_cycle_limit("TB_ICACHE_S1_REFILL_RACE_FIRE_WAIT", 6000),
        label="completed s1 response while one-cycle refills continue",
    )
    _redirect_and_check_flush(env, samples)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-675")
def test_tc_icache_mainpipe_flush_registered_refill(env) -> None:
    samples = _register_s1_observer(env)
    initialize_frontend(env, make_cacheable_init_config(env.config, _BASE, latency=32))

    _run_until(
        env,
        lambda: _raw_refill_match(_snapshot(env)) and _read(env, "s1_flush") == 0,
        max_cycles=2048,
        label="raw refill before registered-refill flush window",
    )
    _redirect_and_check_flush(env, samples)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-645")
def test_tc_icache_mainpipe_global_flush_clears_s2(env) -> None:
    samples = _register_s1_observer(env)
    initialize_frontend(env, make_cacheable_init_config(env.config, _BASE, latency=1))

    _run_until(
        env,
        lambda: any(
            sample["s1_fire"] == 1
            and sample["io_flush"] == 0
            and sample["bpu_valid"] == 0
            for sample in samples[-1:]
        ),
        max_cycles=_cycle_limit("TB_ICACHE_S2_CONTEXT_WAIT", 6000),
        label="s1 transfer before global flush",
    )
    _redirect_and_check_flush(env, samples)


@pytest.mark.funcov_bins("BIN-776")
def test_tc_icache_mainpipe_bpu_s3_keeps_s2(env) -> None:
    initialize_frontend(env, make_bpu_s3_init_config(env.config, seed=26135))
    train_bpu_s3_override(env, max_cycles=_cycle_limit("TB_ICACHE_S2_BPU_MAX_CYCLES", 4096))
    assert not env.monitor.get_errors()
    assert not env.get_errors()
