"""Replayable randomized H/M scenarios for PrefetchPipe P01."""

from __future__ import annotations

import os

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig
from env.support.random_regression import read_seed
from tests.py.icache.directed_dut.programs import build_idle_loop_program
from tests.py.icache.directed_dut.support import (
    SetIcachePrefetch,
    make_program_init_config,
    sample_prefetchpipe_cycle,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_CACHEABLE_BASE = 0x80040000
_CACHELINE_BYTES = 64
_RANDOM_TARGET_LINE_COUNT = 47
_MAX_REQUEST_CYCLES = 1024
_PIPELINE_DRAIN_CYCLES = 8
_DEFAULT_RANDOM_COUNT = 1


def _random_case_ordinals() -> tuple[int, ...]:
    raw_count = os.getenv("TB_ICACHE_RANDOM_COUNT", str(_DEFAULT_RANDOM_COUNT)).strip()
    try:
        count = int(raw_count, 0)
    except ValueError as exc:
        raise ValueError(f"TB_ICACHE_RANDOM_COUNT must be an integer, got {raw_count!r}") from exc
    if count < 1:
        raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")
    return tuple(range(count))


_RANDOM_CASE_ORDINALS = _random_case_ordinals()

pytestmark = [
    pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _random_p01_parameters(case: RandomDutCase, *, expected_hit: bool) -> dict[str, int | bool]:
    # Keep the 1 KiB loop image within the same 4 KiB page for every target.
    line_index = case.rng.randrange(_RANDOM_TARGET_LINE_COUNT)
    line_offset = case.rng.randrange(0, _CACHELINE_BYTES - 2, 2)
    target_addr = _CACHEABLE_BASE + line_index * _CACHELINE_BYTES + line_offset
    miss_latency = case.rng.choice((64, 80, 96, 128))

    return {
        "expected_hit": bool(expected_hit),
        "target_addr": int(target_addr),
        "line_index": int(line_index),
        "line_offset": int(line_offset),
        "start_bank": int((target_addr >> 3) & 0x7),
        "vset": int((target_addr >> 6) & 0xFF),
        "set_parity": int((target_addr >> 6) & 0x1),
        "hit_latency": int(case.rng.choice((4, 8, 16))),
        "miss_latency": int(miss_latency),
    }


def _is_single_line_fdip_request(sample: dict[str, int], *, target_addr: int) -> bool:
    return (
        sample["ftq_valid"] == 1
        and sample["ftq_ready"] == 1
        and sample["pf_enable"] == 1
        and sample["req0_source"] == 0
        and sample["req0_addr"] == int(target_addr)
        and sample["req0_cross_line"] == 0
        and sample["two_prefetch"] == 0
    )


def _initialize_random_p01_case(
    env,
    case: RandomDutCase,
    parameters: dict[str, int | bool],
) -> None:
    target_addr = int(parameters["target_addr"])
    case.record(dict(parameters))
    init_config = make_program_init_config(
        env.config,
        reset_vector=target_addr,
        images=(ProgramImage(build_idle_loop_program(), target_addr),),
        icache_parameters={
            "hit_latency": int(parameters["hit_latency"]),
            "miss_latency": int(parameters["miss_latency"]),
            "miss_rate": 1.0,
            "seed": int(case.seed),
        },
        before_release=(SetIcachePrefetch(True),),
    )
    case.initialize(init_config)


def _run_random_hit_case(env, *, ordinal: int) -> None:
    base_seed = read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0001)
    case = RandomDutCase(
        env,
        scenario_label="prefetchpipe-p01-h-single-block-single-line",
        ordinal=ordinal,
        base_seed=base_seed,
    )
    parameters = _random_p01_parameters(case, expected_hit=True)
    _initialize_random_p01_case(env, case, parameters)

    target_addr = int(parameters["target_addr"])
    env.icache_ecc_agent.wait_resident(target_addr, max_cycles=4096)
    env.step(_PIPELINE_DRAIN_CYCLES)
    misses_before = int(env.icache_agent.get_stats()["req_count"])

    with case.capture(sample_prefetchpipe_cycle) as samples:
        case.wait_until(
            samples,
            lambda current: any(
                _is_single_line_fdip_request(sample, target_addr=target_addr)
                for sample in current
            ),
            max_cycles=_MAX_REQUEST_CYCLES,
            label="randomized P01 H FDIP request",
        )
        request = next(
            sample
            for sample in samples
            if _is_single_line_fdip_request(sample, target_addr=target_addr)
        )

        case.wait_until(
            samples,
            lambda current: any(
                sample["cycle"] > request["cycle"]
                and sample["way_valid"] == 1
                and sample["way_ready"] == 1
                and sample["block0_valid"] == 1
                and sample["block1_valid"] == 0
                and sample["s1_sram_hit0"] == 1
                for sample in current
            ),
            max_cycles=64,
            label="randomized P01 H single-block WayLookup write",
        )

        env.step(_PIPELINE_DRAIN_CYCLES)
        assert not any(
            sample["cycle"] > request["cycle"]
            and sample["miss_valid"] == 1
            and sample["miss_ready"] == 1
            for sample in samples
        ), {"parameters": parameters, "last_samples": samples[-16:]}
        assert int(env.icache_agent.get_stats()["req_count"]) == misses_before, {
            "parameters": parameters,
            "misses_before": misses_before,
            "misses_after": int(env.icache_agent.get_stats()["req_count"]),
            "last_samples": samples[-16:],
        }
        assert any(
            sample["cycle"] > request["cycle"]
            and sample["s2_valid"] == 1
            and sample["s2_miss0"] == 0
            for sample in samples
        ), {"parameters": parameters, "last_samples": samples[-16:]}

    case.assert_clean()


def _run_random_miss_case(env, *, ordinal: int) -> None:
    base_seed = read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0001)
    case = RandomDutCase(
        env,
        scenario_label="prefetchpipe-p01-m-single-block-single-line",
        ordinal=ordinal,
        base_seed=base_seed,
    )
    parameters = _random_p01_parameters(case, expected_hit=False)
    _initialize_random_p01_case(env, case, parameters)

    target_addr = int(parameters["target_addr"])
    resident_ways = env.icache_ecc_agent.resident_ways(target_addr)
    pending_refills = int(env.icache_agent.get_stats()["pending"])
    assert not resident_ways and pending_refills == 0, {
        "reason": "randomized P01 M must start with a cold line and no pending refill",
        "parameters": parameters,
        "resident_ways": resident_ways,
        "pending_refills": pending_refills,
    }

    with case.capture(sample_prefetchpipe_cycle) as samples:
        case.wait_until(
            samples,
            lambda current: any(
                _is_single_line_fdip_request(sample, target_addr=target_addr)
                for sample in current
            ),
            max_cycles=_MAX_REQUEST_CYCLES,
            label="randomized P01 M FDIP request",
        )
        request = next(
            sample
            for sample in samples
            if _is_single_line_fdip_request(sample, target_addr=target_addr)
        )

        case.wait_until(
            samples,
            lambda current: any(
                sample["cycle"] > request["cycle"]
                and sample["way_valid"] == 1
                and sample["way_ready"] == 1
                and sample["block0_valid"] == 1
                and sample["block1_valid"] == 0
                and sample["s1_sram_hit0"] == 0
                for sample in current
            ),
            max_cycles=64,
            label="randomized P01 M single-block WayLookup write",
        )
        case.wait_until(
            samples,
            lambda current: any(
                sample["cycle"] > request["cycle"]
                and sample["s2_valid"] == 1
                and sample["s2_miss0"] == 1
                for sample in current
            ),
            max_cycles=64,
            label="randomized P01 M S2 miss decision",
        )
        case.wait_until(
            samples,
            lambda current: any(
                sample["cycle"] > request["cycle"]
                and sample["miss_valid"] == 1
                and sample["miss_ready"] == 1
                for sample in current
            ),
            max_cycles=64,
            label="randomized P01 M PrefetchPipe miss handshake",
        )

        env.step(_PIPELINE_DRAIN_CYCLES)
        miss_handshakes = sum(
            sample["miss_valid"] == 1 and sample["miss_ready"] == 1
            for sample in samples
            if sample["cycle"] > request["cycle"]
        )
        assert miss_handshakes == 1, {
            "parameters": parameters,
            "miss_handshakes": miss_handshakes,
            "last_samples": samples[-16:],
        }

    case.assert_clean()


@pytest.mark.parametrize("case_ordinal", _RANDOM_CASE_ORDINALS, ids=lambda value: f"n{value}")
def test_prefetchpipe_p01_h_single_block_single_line_cache_hit_random(env, case_ordinal: int) -> None:
    _run_random_hit_case(env, ordinal=int(case_ordinal))


@pytest.mark.parametrize("case_ordinal", _RANDOM_CASE_ORDINALS, ids=lambda value: f"n{value}")
def test_prefetchpipe_p01_m_single_block_single_line_cache_miss_random(env, case_ordinal: int) -> None:
    _run_random_miss_case(env, ordinal=int(case_ordinal))
