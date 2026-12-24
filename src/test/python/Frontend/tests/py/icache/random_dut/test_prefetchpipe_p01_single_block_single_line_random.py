"""Replayable randomized H/M scenarios for PrefetchPipe P01."""

from __future__ import annotations

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.env_config import EnvConfig
from env.support.random_regression import read_seed
from tests.py.icache.directed_dut.support import (
    SetIcachePrefetch,
    build_idle_loop_program,
    check_single_block,
    completed_single_block,
    make_program_init_config,
    resident_masks,
    sample_prefetchpipe_cycle,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_CACHEABLE_BASE = 0x80040000
_CACHELINE_BYTES = 64
_RANDOM_TARGET_LINE_COUNT = 47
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

P01_TP_IDS = {True: "CCH-IC-FLOW-001", False: "CCH-IC-FLOW-002"}


def _single_line_init_config(
    env_config: EnvConfig,
    *,
    pc: int,
    seed: int,
    miss_latency: int,
    hit_latency: int = 8,
) -> FrontendInitConfig:
    return make_program_init_config(
        env_config,
        reset_vector=pc,
        images=(ProgramImage(build_idle_loop_program(), pc),),
        icache_parameters={
            "hit_latency": hit_latency,
            "miss_latency": miss_latency,
            "miss_rate": 1.0,
            "seed": seed,
            "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    )


pytestmark = [
    pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _random_p01_parameters(case: RandomDutCase, *, expected_hit: bool) -> dict[str, int | bool]:
    # Keep the 1 KiB loop image within the same 4 KiB page for every target.
    line_index = case.rng.randrange(_RANDOM_TARGET_LINE_COUNT)
    line_offset = case.rng.randrange(0, _CACHELINE_BYTES - 2, 2)
    if not expected_hit:
        # The cold, untrained fall-through fetch spans two lines from the
        # upper half. Pick a lower-half entry to exercise P01 before refill.
        line_offset %= _CACHELINE_BYTES // 2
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


def _run_random_p01(env, *, ordinal: int, hit: bool, record_property) -> None:
    base_seed = read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0001)
    case = RandomDutCase(
        env,
        scenario_label=f"prefetchpipe-p01-{'h' if hit else 'm'}-single-block-single-line",
        ordinal=ordinal,
        base_seed=base_seed,
    )
    parameters = _random_p01_parameters(case, expected_hit=hit)
    pc = int(parameters["target_addr"])
    tp_id = P01_TP_IDS[hit]
    run = case.record({**parameters, "tp_id": tp_id})
    case.initialize(_single_line_init_config(
        env.config, pc=pc, seed=case.seed,
        hit_latency=int(parameters["hit_latency"]), miss_latency=int(parameters["miss_latency"]),
    ))
    if hit:
        env.icache_ecc_agent.wait_resident(pc, max_cycles=4096)
        env.step(8)
    masks = resident_masks(env, pc, 1)
    assert bool(masks[0]) == hit, {"scenario": run, "waymasks": masks}
    with case.capture(sample_prefetchpipe_cycle) as samples:
        case.wait_until(
            samples,
            lambda current: completed_single_block(current, pc=pc, cross_line=False) is not None,
            max_cycles=1024,
            label=f"{tp_id} seed {case.seed:#x} completed single-line FDIP transaction",
        )
        evidence = check_single_block(
            samples, pc=pc, masks=masks, tp_id=tp_id,
            response_records=env.icache_agent.get_stats()["response_records"],
        )
    record_property("icache_prefetchpipe", {**evidence, "seed": case.seed})
    case.assert_clean()


@pytest.mark.parametrize("case_ordinal", _RANDOM_CASE_ORDINALS, ids=lambda value: f"n{value}")
@pytest.mark.funcov_tps(P01_TP_IDS[True])
def test_prefetchpipe_p01_h_single_block_single_line_cache_hit_random(env, case_ordinal: int, record_property) -> None:
    _run_random_p01(env, ordinal=case_ordinal, hit=True, record_property=record_property)


@pytest.mark.parametrize("case_ordinal", _RANDOM_CASE_ORDINALS, ids=lambda value: f"n{value}")
@pytest.mark.funcov_tps(P01_TP_IDS[False])
def test_prefetchpipe_p01_m_single_block_single_line_cache_miss_random(env, case_ordinal: int, record_property) -> None:
    _run_random_p01(env, ordinal=case_ordinal, hit=False, record_property=record_property)
