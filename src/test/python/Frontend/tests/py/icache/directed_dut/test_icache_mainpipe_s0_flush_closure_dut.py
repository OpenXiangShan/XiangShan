"""Directed DUT closure for ICache MainPipe s0 flush functional coverage."""

from __future__ import annotations

from env.runtime.frontend_init import (
    FrontendInitConfig,
    initialize_frontend,
)

import os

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
    s0_sampling_window,
    make_bpu_s3_init_config,
    make_cacheable_init_config,
    register_mainpipe_observer,
)


pytestmark = pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1",
    reason="requires compiled DUT",
)
_BASE = 0x8004_0000
_MAIN = "Frontend_top.Frontend.inner_icache.mainPipe."
_ICACHE = "Frontend_top.Frontend.inner_icache."

_SIGNALS = {
    "from_valid": (
        _MAIN + "io_fromWayLookup_valid",
        _MAIN + "__Vtogcov__io_fromWayLookup_valid",
    ),
    "data_ready": (
        _ICACHE + "dataArray.io_read_req_ready",
        _ICACHE + "dataArray.__Vtogcov__io_read_req_ready",
    ),
    **MAINPIPE_FLUSH_SIGNALS,
    "s0_flush": (_MAIN + "s0_flush", "inner_icache.mainPipe.s0_flush"),
    "bpu_s2_valid": (_MAIN + "io_flushFromBpu_s2_valid", "inner_icache.mainPipe.io_flushFromBpu_s2_valid"),
    "s0_ftq_flag": (
        "Frontend_top.Frontend.inner_ftq.fetchPtr_ptrs_0_flag",
        "inner_icache.io_fromFtq_toMainPipe_bits_req_0_ftqIdx_flag",
    ),
    "s0_ftq_value": (
        "Frontend_top.Frontend.inner_ftq.fetchPtr_ptrs_0_value",
        "inner_icache.io_fromFtq_toMainPipe_bits_req_0_ftqIdx_value",
    ),
    "s1_ready": (
        _MAIN + "s1_ready",
        _MAIN + "__Vtogcov__s1_ready",
    ),
    "s1_valid": (
        _MAIN + "s1_valid",
        _MAIN + "__Vtogcov__s1_valid",
    ),
    "s0_fire": (
        _MAIN + "s0_fire",
        _MAIN + "__Vtogcov__s0_fire",
    ),
    "ftq_valid": (
        _MAIN + "io_fromFtq_valid",
        "inner_icache.io_fromFtq_toMainPipe_valid",
    ),
    "ftq_ready": (
        _MAIN + "io_fromFtq_ready",
        "Frontend_top.Frontend._inner_icache_io_fromFtq_toMainPipe_ready",
        _ICACHE + "__Vtogcov__io_fromFtq_toMainPipe_ready",
    ),
}


def _read(env, key: str) -> int:
    return int(_try_read(env, _SIGNALS[key], required=True))


def _snapshot(env) -> dict:
    return {
        "cycle": int(env.current_cycle),
        **{key: _read(env, key) for key in _SIGNALS},
    }


def _bpu_is_after_s0(sample: dict) -> bool:
    return ftq_ptr_is_strictly_after_current(
        BpuS3Flush(
            valid=sample["bpu_valid"],
            flag=sample["bpu_flag"],
            value=sample["bpu_value"],
        ),
        (sample["s0_ftq_flag"], sample["s0_ftq_value"]),
    ) is True


def _bpu_matches_s0(sample: dict) -> bool:
    return ftq_ptr_matches_or_before(
        BpuS3Flush(
            valid=sample["bpu_valid"],
            flag=sample["bpu_flag"],
            value=sample["bpu_value"],
        ),
        (sample["s0_ftq_flag"], sample["s0_ftq_value"]),
    ) is True


def _wait_for_s0_sampling_window(env, *, max_cycles: int) -> dict:
    last = None
    for _ in range(int(max_cycles)):
        last = _snapshot(env)
        if last["ftq_valid"] and s0_sampling_window(env):
            return last
        env.step(1)
    raise AssertionError(
        {
            "reason": "MainPipe s0 coverage sampling window did not appear",
            "max_cycles": int(max_cycles),
            "last": last,
            "icache": env.icache_agent.get_stats(),
            "backend": env.backend_model.get_stats(),
        }
    )


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-605")
def test_tc_icache_mainpipe_s0_global_flush(env) -> None:
    samples: list[dict] = []
    env.register_cycle_observer(
        lambda _cycle, active_env: samples.append(_snapshot(active_env))
    )
    register_mainpipe_observer(env)
    initialize_frontend(env, make_cacheable_init_config(env.config, _BASE, latency=8))

    window = _wait_for_s0_sampling_window(
        env, max_cycles=_cycle_limit("TB_ICACHE_S0_WINDOW_WAIT", 6000),
    )
    # The live window precedes redirect drive. The observer sees post-drive signals.
    env.backend_model.inject_redirect(_BASE + 0x100, "ctrl_redirect", delay_cycles=0)
    for _ in range(32):
        env.step(1)
        if samples[-1]["io_flush"]:
            assert samples[-1]["s0_flush"] == 1 and samples[-1]["s0_fire"] == 0, samples[-1]
            break
    else:
        raise AssertionError({"reason": "redirect did not reach ICache", "window": window, "tail": samples[-32:]})
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-607", "BIN-749")
def test_tc_icache_mainpipe_s0_bpu_miss(env) -> None:
    samples: list[dict] = []
    env.register_cycle_observer(lambda _cycle, active_env: samples.append(_snapshot(active_env)))
    initialize_frontend(env, make_bpu_s3_init_config(env.config))
    train_bpu_s3_override(env, max_cycles=_cycle_limit("TB_ICACHE_S0_BPU_MISS_MAX_CYCLES", 4096))
    for sample in samples:
        if sample["io_flush"] or sample["bpu_s2_valid"] or not _bpu_is_after_s0(sample):
            continue
        if sample["ftq_valid"] and sample["from_valid"]:
            assert not sample["s0_flush"], sample
            if sample["data_ready"] and sample["s1_ready"]:
                assert sample["s0_fire"], sample
    assert not env.monitor.get_errors()
