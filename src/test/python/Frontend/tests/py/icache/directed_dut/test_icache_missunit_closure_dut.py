"""Directed DUT closure scenarios for the cacheable ICache MissUnit bins.

The tests in this module use only the existing cacheable instruction stream,
soft-prefetch ports, backend redirect injection and fence.i input.  Internal
signals are sampled for transaction evidence; they are never driven or forced.
"""

from __future__ import annotations

from env.runtime.frontend_init import (
    ConfigureAgent,
    FrontendInitConfig,
    initialize_frontend,
    run_initialization_steps,
)


import os
from collections.abc import (
    Callable,
)

import pytest

from tests.py.icache.directed_dut.support import (
    clear_soft_prefetch as _clear_soft_prefetch,
    read_dut_signal,
    set_soft_prefetch as _set_soft_prefetch_common,
    set_predictors as _set_predictors,
    wait_until,
    make_missunit_init_config,
)


pytestmark = pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1",
    reason="requires compiled DUT",
)
_BASE = 0x8010_0000
_NOP = 0x0000_0013
_MAIN = "Frontend_top.Frontend.inner_icache.mainPipe."
_MISS = "Frontend_top.Frontend.inner_icache.missUnit."
_ICACHE = "Frontend_top.Frontend.inner_icache."
_TOP = "Frontend_top."


def _read(env, name: str, *aliases: str) -> int | None:
    return read_dut_signal(env, (name, *aliases))


def _snapshot(env) -> dict[str, int | None]:
    sample: dict[str, int | None] = {
        "cycle": int(env.current_cycle),
        "miss_valid": _read(env, _ICACHE + "mainPipe.toMissArbiter.io_out_valid", "inner_icache.missUnit.io_fetchReq_valid"),
        "miss_ready": _read(env, _ICACHE + "mainPipe.toMissArbiter.io_in_0_ready", "inner_icache.missUnit.io_fetchReq_ready"),
        "miss_paddr": _read(env, _ICACHE + "_mainPipe_io_missReq_bits_blkPAddr", "inner_icache.missUnit.io_fetchReq_bits_blkPAddr"),
        "miss_vset": _read(env, _ICACHE + "_mainPipe_io_missReq_bits_vSetIdx", "inner_icache.missUnit.io_fetchReq_bits_vSetIdx"),
        "prefetch_valid": _read(
            env, _MISS + "io_prefetchReq_valid"
        ),
        "prefetch_ready": _read(
            env, _MISS + "io_prefetchReq_ready"
        ),
        "prefetch_paddr": _read(
            env, _MISS + "__Vtogcov__io_prefetchReq_bits_blkPAddr"
        ),
        "prefetch_vset": _read(
            env, _MISS + "__Vtogcov__io_prefetchReq_bits_vSetIdx"
        ),
        "fetch_hit": _read(env, _MISS + "fetchHit", _MISS + "__Vtogcov__fetchHit"),
        "prefetch_hit": _read(
            env, _MISS + "prefetchHit", _MISS + "__Vtogcov__prefetchHit"
        ),
        "flush": _read(
            env,
            "Frontend_top.Frontend.inner_ftq.redirect_1_valid",
            _ICACHE + "__Vtogcov__io_fromFtq_redirectFlush",
        ),
        "fencei": _read(env, _TOP + "io_fencei"),
        "soft0_valid": _read(env, _TOP + "io_softPrefetch_0_valid"),
        "soft_pending": _read(
            env,
            _ICACHE + "softPrefetchValid",
            _ICACHE + "__Vtogcov__softPrefetchValid",
        ),
        "prefetch_from_valid": _read(
            env, _ICACHE + "prefetcher.io_fromFtq_valid"
        ),
        "prefetch_from_soft": _read(
            env, _ICACHE + "prefetcher.io_fromFtq_bits_req_0_isSoftPrefetch"
        ),
        "a_valid": _read(env, _TOP + "auto_inner_icache_client_out_a_valid"),
        "a_ready": _read(env, _TOP + "auto_inner_icache_client_out_a_ready"),
        "a_source": _read(env, _TOP + "auto_inner_icache_client_out_a_bits_source"),
        "d_valid": _read(env, _TOP + "auto_inner_icache_client_out_d_valid"),
        "d_source": _read(env, _TOP + "auto_inner_icache_client_out_d_bits_source"),
        "last_fire_next": _read(env, _MISS + "lastFireNext"),
        "id_next": _read(env, _MISS + "idNext"),
        "acquire_valid": _read(
            env, _TOP + "auto_inner_icache_client_out_a_valid"
        ),
        "acquire_ready": _read(
            env, _TOP + "auto_inner_icache_client_out_a_ready"
        ),
        "acquire_source": _read(
            env, _TOP + "auto_inner_icache_client_out_a_bits_source"
        ),
    }
    for index in range(4):
        sample[f"fetch_arb_{index}"] = _read(
            env, f"{_MISS}acquireArb.io_in_{index}_valid"
        )
    sample["prefetch_arb_valid"] = _read(
        env,
        f"{_MISS}_prefetchArb_io_out_valid",
        f"{_MISS}prefetchArb.__Vtogcov__io_out_valid",
        f"{_MISS}prefetchArb.io_out_valid",
    )
    for index in range(14):
        prefix = f"{_MISS}allMshr_{index}."
        for field in ("valid", "issue", "flush", "fencei", "blkPAddr", "vSetIdx"):
            sample[f"mshr_{index}_{field}"] = _read(env, prefix + field)
    return sample


def _set_soft_prefetch(env, addresses: list[int]) -> None:
    _set_soft_prefetch_common(env, addresses)


def _drive_soft_prefetch(env, addresses: list[int]) -> None:
    _set_soft_prefetch(env, addresses)
    env.step(1)
    _clear_soft_prefetch(env)


def _drive_aligned_soft_prefetch(env, target: int) -> None:
    """Prime PrefetchPipe's registered vSet before presenting the target key."""
    _set_soft_prefetch(env, [int(target) + 0x4000])
    env.step(1)
    _set_soft_prefetch(env, [int(target)])
    env.step(1)
    _clear_soft_prefetch(env)


def _drive_concurrent_requests(env, *, fetch: int, prefetch: int) -> None:
    _set_soft_prefetch(env, [int(prefetch)])
    env.backend_model.inject_redirect(int(fetch), "ctrl_redirect", delay_cycles=0)
    env.step(1)
    _clear_soft_prefetch(env)


def _drive_request_pair(
    env,
    *,
    fetch: int,
    prefetch: int,
    skew: int,
) -> None:
    if int(skew) < 0:
        _drive_soft_prefetch(env, [int(prefetch)])
        env.step(max(0, -int(skew) - 1))
        env.backend_model.inject_redirect(int(fetch), "ctrl_redirect", delay_cycles=0)
        env.step(1)
    elif int(skew) > 0:
        env.backend_model.inject_redirect(int(fetch), "ctrl_redirect", delay_cycles=0)
        env.step(1)
        env.step(max(0, int(skew) - 1))
        _drive_soft_prefetch(env, [int(prefetch)])
    else:
        _drive_concurrent_requests(env, fetch=int(fetch), prefetch=int(prefetch))


def _pulse_fencei(env) -> None:
    with env.component_fence_i(reason="missunit_component_fencei"):
        env.step(1)
    env.step(1)


def _pulse_fencei_redirect(env, target: int) -> None:
    transaction = env.issue_fence_i(
        target_pc=int(target),
        delay_cycles=0,
        timeout_cycles=64,
    )
    env.wait_fence_i(transaction, max_cycles=72)


def _mshr_present(
    sample: dict[str, int | None],
    indexes: range,
    *,
    issue: int | None = None,
) -> bool:
    return any(
        sample[f"mshr_{index}_valid"] == 1
        and (issue is None or sample[f"mshr_{index}_issue"] == int(issue))
        for index in indexes
    )


def _mshr_count(
    sample: dict[str, int | None],
    indexes: range,
    *,
    issue: int | None = None,
) -> int:
    return sum(
        sample[f"mshr_{index}_valid"] == 1
        and (issue is None or sample[f"mshr_{index}_issue"] == int(issue))
        for index in indexes
    )


def _mshr_has_key(
    sample: dict[str, int | None],
    indexes: range,
    address: int,
    *,
    issue: int | None = None,
) -> bool:
    block_paddr = int(address) >> 6
    # MissUnit stores the cache-line set index, not PrefetchPipe's banked
    # read-meta index.  A 64-byte line therefore advances vSetIdx by one.
    vset = (int(address) >> 6) & 0xFF
    return any(
        sample[f"mshr_{index}_valid"] == 1
        and sample[f"mshr_{index}_blkPAddr"] == block_paddr
        and sample[f"mshr_{index}_vSetIdx"] == vset
        and (issue is None or sample[f"mshr_{index}_issue"] == int(issue))
        for index in indexes
    )


def _request_key_absent(
    sample: dict[str, int | None],
    *,
    paddr_key: str,
    vset_key: str,
) -> bool:
    paddr = sample[paddr_key]
    vset = sample[vset_key]
    return paddr is not None and vset is not None and all(
        sample[f"mshr_{index}_valid"] != 1
        or sample[f"mshr_{index}_blkPAddr"] != paddr
        or sample[f"mshr_{index}_vSetIdx"] != vset
        for index in range(14)
    )


def _wait_mshr_state(
    env,
    predicate: Callable[[dict[str, int | None]], bool],
    *,
    max_cycles: int,
    label: str,
) -> dict[str, int | None]:
    sample: dict[str, int | None] = {}

    def state_ready() -> bool:
        nonlocal sample
        sample = _snapshot(env)
        return bool(predicate(sample))

    wait_until(
        env,
        state_ready,
        max_cycles=max_cycles,
        label=label,
        snapshot=lambda: sample or _snapshot(env),
        diagnostics=lambda: {
            "stats": env.get_stats(),
        },
    )
    return sample


def _pulse_fencei_when(
    env,
    predicate: Callable[[dict[str, int | None]], bool],
    *,
    target: int | None = None,
    prefetch: int | None = None,
    max_cycles: int = 6000,
) -> dict[str, int | None]:
    for _ in range(int(max_cycles)):
        sample = _snapshot(env)
        if predicate(sample):
            if prefetch is not None:
                _set_soft_prefetch(env, [int(prefetch)])
            if target is not None:
                transaction = env.issue_fence_i(
                    target_pc=int(target),
                    delay_cycles=0,
                    timeout_cycles=64,
                )
                env.wait_fence_i(transaction, max_cycles=72)
            else:
                with env.component_fence_i(reason="missunit_component_when"):
                    env.step(1)
            _clear_soft_prefetch(env)
            env.step(1)
            return sample
        env.step(1)
    raise AssertionError(
        {
            "reason": "MSHR state required for fence.i alignment did not appear",
            "max_cycles": int(max_cycles),
            "last": _snapshot(env),
            "stats": env.get_stats(),
        }
    )


def _build_mshr_pressure_until(
    env,
    predicate: Callable[[dict[str, int | None]], bool],
    *,
    max_attempts: int = 512,
    issued: bool = False,
) -> dict[str, int | None]:
    # Hold Acquire so demand and prefetch requests become observable MSHRs
    # instead of flushing the frontend once per attempt.  The old redirect
    # loop never issued an ICache request because every new path was cancelled
    # before it reached MainPipe.
    env.icache_agent.set_a_ready(0)
    _wait_mshr_state(
        env,
        lambda sample: _mshr_present(sample, range(4), issue=0),
        max_cycles=2048,
        label="initial unissued fetch MSHR",
    )

    env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1
    for attempt in range(int(max_attempts)):
        sample = _snapshot(env)
        if predicate(sample):
            return sample
        prefetch = _BASE + 0x8000 + (attempt % 48) * 0x80
        _set_soft_prefetch(
            env,
            [prefetch, prefetch + 0x40, prefetch + 0x80],
        )
        # PrefetchPipe is registered. Keep the input asserted while scanning
        # for the corresponding MissUnit request so the fence can be applied
        # to a genuinely new request, not merely to the top-level pulse.
        for _ in range(8):
            env.step(1)
            sample = _snapshot(env)
            if predicate(sample):
                return sample
        _clear_soft_prefetch(env)
        env.step(2)

        if issued and _mshr_present(_snapshot(env), range(4, 14), issue=0):
            env.icache_agent.set_a_ready(1)
            for _ in range(32):
                sample = _snapshot(env)
                if predicate(sample):
                    return sample
                env.step(1)
            env.icache_agent.set_a_ready(0)
    raise AssertionError(
        {
            "reason": "requested MSHR pressure state did not appear",
            "max_attempts": int(max_attempts),
            "last": _snapshot(env),
            "stats": env.get_stats(),
        }
    )


def _run_until(env, predicate: Callable[[], bool], *, max_cycles: int, label: str) -> None:
    wait_until(
        env,
        predicate,
        max_cycles=max_cycles,
        label=label,
        snapshot=lambda: _snapshot(env),
        diagnostics=lambda: {
            "stats": env.get_stats(),
            "monitor_errors": env.monitor.get_errors(),
        },
    )

def _register_observer(env) -> list[dict[str, int | None]]:
    samples: list[dict[str, int | None]] = []
    env.register_cycle_observer(
        lambda _cycle, active_env: samples.append(_snapshot(active_env))
    )
    return samples


def _wait_initial_refill(env) -> None:
    """Let the reset-vector line complete before injecting secondary traffic."""
    _run_until(
        env,
        lambda: int(env.icache_agent.get_stats()["req_count"]) >= 1,
        max_cycles=2000,
        label="initial fetch miss",
    )
    _run_until(
        env,
        lambda: int(env.icache_agent.get_stats()["resp_line_count"]) >= 1,
        max_cycles=max(4000, int(env.icache_agent.miss_latency) + 2000),
        label="initial fetch refill",
    )


def _cleanup_missunit(env) -> None:
    _clear_soft_prefetch(env)
    env.icache_agent.set_a_ready(None)
    env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1
    env.backend_model.set_can_accept(1)
    fencei = getattr(env.clock_reset, "io_fencei", None)
    if fencei is not None:
        fencei.value = 0
    _set_predictors(env, True)


def _assert_clean(env) -> None:
    _cleanup_missunit(env)
    assert not env.monitor.get_errors()


@pytest.fixture(autouse=True)
def missunit_cleanup(env):
    """Restore MissUnit controls even when a scenario fails mid-sequence."""
    try:
        yield
    finally:
        _cleanup_missunit(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-690")
def test_icache_missunit_request_and_concurrent_dut(env) -> None:
    samples = _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config,
            latency=48,
            words=32768,
            prefetch_enabled=False,
            backend_can_accept=False,
        ),
    )
    _wait_initial_refill(env)
    env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1
    for attempt in range(64):
        same_key = _BASE + 0x2000 + attempt * 0x80
        _drive_request_pair(
            env,
            fetch=same_key,
            prefetch=same_key,
            skew=0,
        )
        env.step(8)
    assert samples
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-691")
def test_icache_missunit_distinct_parallel_allocate_dut(env) -> None:
    """Align a demand miss with a different-tag prefetch at the same vSet."""
    _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config,
            latency=48,
            words=32768,
            prefetch_enabled=False,
            backend_can_accept=False,
        ),
    )
    _wait_initial_refill(env)
    env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1

    # The 16-KiB address delta changes pTag while preserving MissUnit's 8-bit
    # vSet.  Use the same minimal same-cycle launch that closes the same-key
    # sibling bin, but isolate it in a fresh DUT episode so earlier requests do
    # not turn either side into a duplicate.
    for attempt in range(64):
        fetch = _BASE + 0x2000 + attempt * 0x80
        prefetch = fetch + 0x4000
        env.monitor.set_expected_pc(fetch)
        _drive_request_pair(
            env,
            fetch=fetch,
            prefetch=prefetch,
            skew=0,
        )
        env.step(8)

    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-688")
def test_icache_missunit_fetch_capacity_dut(env) -> None:
    """Fill all demand MSHRs and hold one distinct request under backpressure."""
    _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config,
            latency=48,
            words=32768,
            prefetch_enabled=False,
            backend_can_accept=False,
        ),
    )
    _wait_initial_refill(env)
    run_initialization_steps(
        env,
        (
            ConfigureAgent(
                "icache",
                {
                    "hit_latency": 1,
                    "miss_latency": 4096,
                    "miss_rate": 1.0,
                    "seed": 0x688,
                },
            ),
        ),
    )

    redirect_index = 0
    for _ in range(16):
        if _mshr_count(_snapshot(env), range(4)) == 4:
            break
        target = _BASE + 0x6000 + redirect_index * 0x1000 + 0x38
        redirect_index += 1
        env.monitor.set_expected_pc(target)
        env.backend_model.inject_redirect(target, "ctrl_redirect", delay_cycles=0)
        env.step(8)

    held_target = _BASE + 0x6000 + redirect_index * 0x1000
    env.monitor.set_expected_pc(held_target)
    env.backend_model.inject_redirect(held_target, "ctrl_redirect", delay_cycles=0)
    assert _mshr_count(_snapshot(env), range(4)) == 4
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-689")
def test_icache_missunit_prefetch_capacity_dut(env) -> None:
    samples = _register_observer(env)
    initialize_frontend(env, make_missunit_init_config(env.config, latency=16384))
    for base_offset in range(0x100, 0x380, 0xC0):
        _drive_soft_prefetch(
            env,
            [_BASE + base_offset, _BASE + base_offset + 0x40, _BASE + base_offset + 0x80],
        )
    _run_until(
        env,
        lambda: int(env.icache_agent.get_stats()["pending"]) >= 10,
        max_cycles=6000,
        label="prefetch MSHRs full",
    )
    _drive_soft_prefetch(env, [_BASE + 0x800, _BASE + 0x840, _BASE + 0x880])
    env.step(8)
    assert any(
        item["miss_valid"] == 1 and item["miss_ready"] == 0 for item in samples
    )
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-625", "BIN-693", "BIN-694", "BIN-698")
def test_icache_missunit_acquire_priority_dut(env) -> None:
    _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config,
            latency=128,
            words=32768,
            prefetch_enabled=False,
            backend_can_accept=False,
        ),
    )
    _wait_initial_refill(env)
    env.icache_agent.set_a_ready(0)
    fetch = _BASE + 0x2038
    env.monitor.set_expected_pc(fetch)
    env.backend_model.inject_redirect(fetch, "ctrl_redirect", delay_cycles=0)
    _wait_mshr_state(
        env,
        lambda sample: _mshr_count(sample, range(4), issue=0) >= 2,
        max_cycles=1024,
        label="two unissued fetch MSHRs",
    )
    env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1
    _drive_soft_prefetch(env, [_BASE + 0x8000])
    _wait_mshr_state(
        env,
        lambda sample: _mshr_present(sample, range(4, 14), issue=0),
        max_cycles=1024,
        label="unissued prefetch MSHR beside fetch candidates",
    )
    env.icache_agent.set_a_ready(1)
    env.step(4)
    env.icache_agent.set_a_ready(None)
    env.step(64)
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-699", "BIN-700")
def test_icache_missunit_dedup_dut(env) -> None:
    _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config, latency=128, prefetch_enabled=False, backend_can_accept=True
        ),
    )
    # Stop new hardware-prefetch production immediately after reset release.
    # Waiting until after the first refill leaves stale hardware requests in
    # PrefetchPipe, where they can consume the prefetch MSHR intended below.
    _set_predictors(env, False)
    _wait_initial_refill(env)
    env.icache_agent.set_a_ready(0)
    env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1

    demand_target = _BASE + 0x40
    _wait_mshr_state(
        env,
        lambda sample: _mshr_has_key(sample, range(4), demand_target, issue=0),
        max_cycles=1024,
        label="existing fetch MSHR before prefetch duplicate",
    )
    for _ in range(16):
        _drive_soft_prefetch(env, [demand_target])

    prefetch_target = _BASE + 0xC0
    for _ in range(16):
        _drive_aligned_soft_prefetch(env, prefetch_target)
    env.icache_agent.set_a_ready(None)
    _run_until(
        env,
        lambda: any(int(item.pc) == prefetch_target for item in env.monitor.observations),
        max_cycles=4096,
        label="sequential fetch after duplicate soft prefetches",
    )
    records = env.icache_agent.get_stats()["request_records"]
    for target in (demand_target, prefetch_target):
        requests = [r for r in records if int(r["address"]) == target]
        assert len(requests) == 1, requests
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-702", "BIN-703", "BIN-705")
def test_icache_missunit_redirect_unissued_prefetch_dut(env) -> None:
    _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config, latency=128, prefetch_enabled=False, backend_can_accept=False
        ),
    )
    _wait_initial_refill(env)
    env.icache_agent.set_a_ready(0)
    env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1

    _wait_mshr_state(
        env,
        lambda sample: _mshr_present(sample, range(4), issue=0),
        max_cycles=1024,
        label="unissued fetch MSHR before redirect",
    )
    # Apply more requests than there are prefetch slots while A is stalled.
    for attempt in range(16):
        _drive_aligned_soft_prefetch(env, _BASE + 0x100 + attempt * 0x80)
        env.step(4)
    _set_soft_prefetch(env, [_BASE + 0x3000])
    first_redirect = _BASE + 0x700
    env.monitor.set_expected_pc(first_redirect)
    env.backend_model.inject_redirect(first_redirect, "ctrl_redirect", delay_cycles=0)
    for _ in range(8):
        env.step(1)
        if _snapshot(env)["flush"] == 1:
            env.step(1)
            break
    else:
        raise AssertionError({"reason": "redirect flush was not observed"})
    _clear_soft_prefetch(env)
    assert not _mshr_present(_snapshot(env), range(4, 14), issue=0)
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-704", "BIN-1005", "BIN-706")
def test_icache_missunit_redirect_flush_dut(env) -> None:
    samples = _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config,
            latency=512,
            words=32768,
            prefetch_enabled=False,
            backend_can_accept=False,
        ),
    )
    _set_predictors(env, False)
    _wait_mshr_state(
        env,
        lambda sample: _mshr_present(sample, range(4), issue=1),
        max_cycles=1024,
        label="issued fetch MSHR",
    )
    env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1
    _drive_aligned_soft_prefetch(env, _BASE + 0x1_8000)
    _wait_mshr_state(
        env,
        lambda sample: _mshr_present(sample, range(4), issue=1)
        and _mshr_present(sample, range(4, 14), issue=1),
        max_cycles=512,
        label="issued fetch and prefetch MSHRs",
    )
    issued_redirect = _BASE + 0x780
    env.monitor.set_expected_pc(issued_redirect)
    env.backend_model.inject_redirect(issued_redirect, "ctrl_redirect", delay_cycles=0)
    env.step(2)

    # Fetch MSHRs survive redirect.  The agent already knows when its leading
    # response will start, so account for the three-cycle redirect-to-MissUnit
    # propagation and align flush with that response's second beat.
    pending = next(
        item for item in env.icache_agent.pending if 0 <= int(item.source) < 4
    )
    sample = _snapshot(env)
    source = int(pending.source)
    assert 0 <= source < 4 and sample[f"mshr_{source}_valid"] == 1, {
        "pending_source": source,
        "snapshot": sample,
    }
    response_redirect = _BASE + 0x800
    env.monitor.set_expected_pc(response_redirect)
    redirect_delay = max(
        2,
        int(pending.ready_cycle) - int(env.current_cycle) + 1,
    )
    env.backend_model.inject_redirect(
        response_redirect,
        "ctrl_redirect",
        delay_cycles=redirect_delay,
    )
    env.step(redirect_delay + 8)
    env.icache_agent.set_a_ready(None)
    env.step(128)
    assert any(item["flush"] == 1 for item in samples)
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-686")
def test_icache_missunit_fetch_allocate_dut(env) -> None:
    """Observe an uncontended demand allocation with prefetch disabled."""
    _register_observer(env)
    initialize_frontend(
        env, make_missunit_init_config(env.config, latency=128, prefetch_enabled=False)
    )
    _wait_initial_refill(env)
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-709", "BIN-710", "BIN-1005")
def test_icache_missunit_fencei_dut(env) -> None:
    samples = _register_observer(env)
    initialize_frontend(env, make_missunit_init_config(env.config, latency=128))
    _wait_initial_refill(env)
    _drive_soft_prefetch(env, [_BASE + 0x100, _BASE + 0x180, _BASE + 0x200])
    _pulse_fencei_redirect(env, _BASE + 0x900)
    _drive_soft_prefetch(env, [_BASE + 0x280, _BASE + 0x2C0, _BASE + 0x300])
    _pulse_fencei_redirect(env, _BASE + 0x980)
    _drive_soft_prefetch(env, [_BASE + 0x340, _BASE + 0x380, _BASE + 0x3C0])
    _pulse_fencei_redirect(env, _BASE + 0xA00)
    env.step(128)
    assert any(item["fencei"] == 1 for item in samples)
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-629", "BIN-707", "BIN-708", "BIN-711")
def test_icache_missunit_fencei_unissued_dut(env) -> None:
    samples = _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config,
            latency=16384,
            words=32768,
            prefetch_enabled=False,
            backend_can_accept=False,
        ),
    )
    state = _build_mshr_pressure_until(
        env,
        lambda sample: (
            _mshr_present(sample, range(4), issue=0)
            and _mshr_present(sample, range(4, 14), issue=0)
            and sample["prefetch_valid"] == 1
            and sample["prefetch_hit"] == 0
            and _request_key_absent(
                sample,
                paddr_key="prefetch_paddr",
                vset_key="prefetch_vset",
            )
        ),
    )
    _pulse_fencei_when(
        env,
        lambda sample: (
            _mshr_present(sample, range(4), issue=0)
            and _mshr_present(sample, range(4, 14), issue=0)
        ),
        max_cycles=1,
    )
    # The cancellation/FIFO checks need pre-existing MSHRs, while blocking a
    # new request is best observed by keeping fence.i high as a fresh soft
    # prefetch traverses PrefetchPipe.
    with env.component_fence_i(reason="missunit_hold_blocks_soft_prefetch"):
        _set_soft_prefetch(env, [_BASE + 0xE000])
        env.step(24)
    _clear_soft_prefetch(env)
    env.step(1)
    env.step(1)
    assert state["miss_valid"] == 1 or state["prefetch_valid"] == 1
    assert any(sample["fencei"] == 1 for sample in samples)
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-712", "BIN-1007")
def test_icache_missunit_fencei_redirect_unissued_dut(env) -> None:
    samples = _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config,
            latency=16384,
            words=32768,
            prefetch_enabled=False,
            backend_can_accept=False,
        ),
    )
    _build_mshr_pressure_until(
        env,
        lambda sample: (
            _mshr_present(sample, range(4), issue=0)
            and _mshr_present(sample, range(4, 14), issue=0)
        ),
    )
    _pulse_fencei_when(
        env,
        lambda sample: (
            _mshr_present(sample, range(4), issue=0)
            and _mshr_present(sample, range(4, 14), issue=0)
        ),
        target=_BASE + 0xF000,
        max_cycles=1,
    )
    env.step(1)
    assert any(sample["fencei"] == 1 and sample["flush"] == 1 for sample in samples)
    _assert_clean(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-1006", "BIN-1008")
def test_icache_missunit_fencei_redirect_issued_dut(env) -> None:
    samples = _register_observer(env)
    initialize_frontend(
        env,
        make_missunit_init_config(
            env.config,
            latency=16384,
            words=32768,
            prefetch_enabled=False,
            backend_can_accept=False,
        ),
    )
    _build_mshr_pressure_until(
        env,
        lambda sample: (
            _mshr_present(sample, range(4), issue=1)
            and _mshr_present(sample, range(4, 14), issue=1)
            and sample["last_fire_next"] == 0
        ),
        issued=True,
    )
    _pulse_fencei_when(
        env,
        lambda sample: (
            _mshr_present(sample, range(4), issue=1)
            and _mshr_present(sample, range(4, 14), issue=1)
            and sample["last_fire_next"] == 0
        ),
        target=_BASE + 0x10000,
        max_cycles=1,
    )
    env.step(1)
    assert any(sample["fencei"] == 1 and sample["flush"] == 1 for sample in samples)
    _assert_clean(env)
