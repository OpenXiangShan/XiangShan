"""Replayable randomized P02 scenarios with a fixed H/M state per TP ID."""

from __future__ import annotations

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.env_config import EnvConfig
from env.support.random_regression import read_seed
from tests.py.icache.directed_dut.support import (
    CNOP,
    LINE_BYTES,
    NOP,
    PARK_PC,
    SetIcachePrefetch,
    build_idle_loop_program,
    check_single_block,
    completed_single_block,
    drive_soft_prefetch,
    make_program_init_config,
    resident_masks,
    sample_prefetchpipe_cycle,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_TARGET_PAGE = 0x80040000
_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")

P02_TP_IDS = dict(zip(("HH", "HM", "MH", "MM"), (
    "CCH-IC-FLOW-003", "CCH-IC-FLOW-004", "CCH-IC-FLOW-005", "CCH-IC-FLOW-006",
)))


def _build_cross_line_probe_program() -> bytes:
    payload = bytearray(CNOP.to_bytes(2, "little") * 128)
    # A 32-bit NOP at byte 62 makes the fetch at +0x20 span two cachelines.
    payload[62:66] = NOP.to_bytes(4, "little")
    return bytes(payload)


def _cross_line_init_config(
    env_config: EnvConfig,
    *,
    pc: int,
    seed: int,
    miss_latency: int,
) -> FrontendInitConfig:
    images = (
        ProgramImage(build_idle_loop_program(), PARK_PC),
        ProgramImage(_build_cross_line_probe_program(), pc & -LINE_BYTES),
    )
    return make_program_init_config(
        env_config,
        reset_vector=PARK_PC,
        images=images,
        icache_parameters={
            "hit_latency": 8,
            "miss_latency": miss_latency,
            "miss_rate": 1.0,
            "seed": seed,
            "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    )


def _prepare_cross_line_residency(env, pc: int, pattern: str) -> tuple[int, int]:
    """Populate H rows through the software prefetch port while executing the park loop."""
    # Wait for reset, the cache valid sweep and redirect processing to settle.
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=4096)
    env.step(8)
    first_line = pc & -LINE_BYTES
    masks = []
    # Bound demand traffic from the park loop while software requests compete
    # for the FTQ prefetch queue. Restore normal uptake before the redirect.
    env.backend_model.set_can_accept(0)
    try:
        env.step(32)
        for index, state in enumerate(pattern):
            line = first_line + index * LINE_BYTES
            if state == "H":
                drive_soft_prefetch(env, (line,))
                way = env.icache_ecc_agent.wait_resident(line, max_cycles=1024)
                masks.append(1 << way)
            else:
                masks.append(0)
        env.step(8)
        assert tuple(masks) == resident_masks(env, pc, len(pattern))
    finally:
        env.backend_model.set_can_accept(1)
    assert not any(
        pending.addr in (first_line, first_line + LINE_BYTES)
        for pending in env.icache_agent.pending
    ), {"pattern": pattern, "pc": hex(pc), "agent_stats": env.icache_agent.get_stats()}
    return tuple(masks)


pytestmark = [
    pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _random_p02_parameters(case: RandomDutCase, pattern: str) -> dict[str, int | str]:
    # Keep the 256-byte image and the two target lines in the same 4 KiB page.
    line = _TARGET_PAGE + case.rng.randrange(61) * 64
    # The template has a 32-bit instruction starting at byte 62, so its
    # second half is not an eligible entry PC.
    pc = line + case.rng.randrange(32, 64, 2)
    return {
        "tp_id": P02_TP_IDS[pattern],
        "pattern": pattern,
        "target_pc": pc,
        "start_bank": (pc >> 3) & 7,
        "set_parity": (line >> 6) & 1,
        "miss_latency": case.rng.choice((96, 112, 128, 144)),
    }


@pytest.mark.parametrize(
    "pattern",
    [pytest.param(pattern, id=pattern, marks=pytest.mark.funcov_tps(tp_id))
     for pattern, tp_id in P02_TP_IDS.items()],
)
@pytest.mark.parametrize("case_ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_prefetchpipe_p02_single_block_cross_line_random(env, pattern: str, case_ordinal: int, record_property) -> None:
    case = RandomDutCase(
        env,
        scenario_label=f"prefetchpipe-p02-{pattern.lower()}-single-block-cross-line",
        ordinal=case_ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0001),
    )
    params = _random_p02_parameters(case, pattern)
    case.record(params)
    pc = int(params["target_pc"])
    tp_id = P02_TP_IDS[pattern]
    case.initialize(_cross_line_init_config(
        env.config, pc=pc, seed=case.seed, miss_latency=int(params["miss_latency"]),
    ))
    masks = _prepare_cross_line_residency(env, pc, pattern)

    with case.capture(sample_prefetchpipe_cycle) as samples:
        env.backend_model.inject_redirect(pc, "prefetchpipe-p02-random", delay_cycles=0)
        case.wait_until(
            samples,
            lambda current: completed_single_block(current, pc=pc, cross_line=True) is not None,
            max_cycles=1024,
            label=f"{tp_id} {pattern} seed {case.seed:#x} completed cross-line FDIP transaction",
        )
        evidence = check_single_block(
            samples, pc=pc, masks=masks, tp_id=tp_id,
            response_records=env.icache_agent.get_stats()["response_records"],
        )
    record_property("icache_prefetchpipe", {**evidence, "seed": case.seed})
    case.assert_clean()
