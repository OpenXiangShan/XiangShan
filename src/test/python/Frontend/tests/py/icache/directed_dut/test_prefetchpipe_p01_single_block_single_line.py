"""Directed P01 hit and miss scenarios for one FDIP block in one cache line."""

from __future__ import annotations

import os

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.programs import CACHEABLE_BASE, build_idle_loop_program
from tests.py.icache.directed_dut.support import (
    SetIcachePrefetch,
    make_program_init_config,
    sample_prefetchpipe_cycle,
)


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_LINE_BYTES = 64
_MAX_REQUEST_CYCLES = 1024
_PIPELINE_DRAIN_CYCLES = 8

pytestmark = [
    pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _is_single_line_fdip_request(sample: dict[str, int]) -> bool:
    return (
        sample["ftq_valid"] == 1
        and sample["ftq_ready"] == 1
        and sample["pf_enable"] == 1
        and sample["req0_source"] == 0
        and sample["req0_addr"] == CACHEABLE_BASE
        and sample["req0_cross_line"] == 0
        and sample["two_prefetch"] == 0
    )


def _initialize_p01_case(env, *, seed: int, miss_latency: int = 8) -> DirectedDutCase:
    case = DirectedDutCase(env)
    init_config = make_program_init_config(
        env.config,
        reset_vector=CACHEABLE_BASE,
        images=(ProgramImage(build_idle_loop_program(), CACHEABLE_BASE),),
        icache_parameters={
            "hit_latency": 8,
            "miss_latency": int(miss_latency),
            "miss_rate": 1.0,
            "seed": int(seed),
        },
        before_release=(SetIcachePrefetch(True),),
    )
    case.initialize(init_config)
    return case


def test_prefetchpipe_p01_h_single_block_single_line_cache_hit(env) -> None:
    """Cover PP.P01.H.F01 with one line-start FDIP request and a Meta hit."""
    assert CACHEABLE_BASE % _LINE_BYTES == 0
    case = _initialize_p01_case(env, seed=0x501)

    # Warm the line through the real demand-fetch path before checking FDIP.
    env.icache_ecc_agent.wait_resident(CACHEABLE_BASE, max_cycles=4096)
    env.step(_PIPELINE_DRAIN_CYCLES)
    misses_before = int(env.icache_agent.get_stats()["req_count"])

    with case.capture(sample_prefetchpipe_cycle) as samples:
        case.wait_until(
            samples,
            lambda current: any(_is_single_line_fdip_request(sample) for sample in current),
            max_cycles=_MAX_REQUEST_CYCLES,
            label="accepted single-block FDIP request for the warmed line",
        )

        request = next(sample for sample in samples if _is_single_line_fdip_request(sample))
        assert request["req0_addr"] // _LINE_BYTES == CACHEABLE_BASE // _LINE_BYTES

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
            label="single-block WayLookup write with a Meta hit",
        )

        env.step(_PIPELINE_DRAIN_CYCLES)
        assert not any(
            sample["cycle"] >= request["cycle"]
            and sample["miss_valid"] == 1
            and sample["miss_ready"] == 1
            for sample in samples
        ), samples[-16:]
        assert int(env.icache_agent.get_stats()["req_count"]) == misses_before, {
            "reason": "a warmed single-line hit issued an ICache miss request",
            "before": misses_before,
            "after": int(env.icache_agent.get_stats()["req_count"]),
            "last_samples": samples[-16:],
        }
        assert any(
            sample["cycle"] >= request["cycle"]
            and sample["s2_valid"] == 1
            and sample["s2_miss0"] == 0
            for sample in samples
        ), samples[-16:]

    case.assert_clean()


def test_prefetchpipe_p01_m_single_block_single_line_cache_miss(env) -> None:
    """Cover PP.P01.M.F01 with one cold line and one PrefetchPipe miss."""
    assert CACHEABLE_BASE % _LINE_BYTES == 0
    case = _initialize_p01_case(env, seed=0x502, miss_latency=64)

    with case.capture(sample_prefetchpipe_cycle) as samples:
        case.wait_until(
            samples,
            lambda current: any(_is_single_line_fdip_request(sample) for sample in current),
            max_cycles=_MAX_REQUEST_CYCLES,
            label="accepted single-block FDIP request for the cold line",
        )

        request = next(sample for sample in samples if _is_single_line_fdip_request(sample))
        assert request["req0_addr"] // _LINE_BYTES == CACHEABLE_BASE // _LINE_BYTES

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
            label="single-block WayLookup write with a Meta miss",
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
            label="single-block S2 miss decision",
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
            label="single PrefetchPipe miss request handshake",
        )

        env.step(_PIPELINE_DRAIN_CYCLES)
        miss_handshakes = sum(
            sample["miss_valid"] == 1 and sample["miss_ready"] == 1
            for sample in samples
            if sample["cycle"] > request["cycle"]
        )
        assert miss_handshakes == 1, {
            "reason": "a cold single-line request must submit exactly one prefetch miss",
            "miss_handshakes": miss_handshakes,
            "last_samples": samples[-16:],
        }

    case.assert_clean()
