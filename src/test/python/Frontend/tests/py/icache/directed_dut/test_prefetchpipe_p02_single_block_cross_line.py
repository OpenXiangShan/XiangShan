"""Directed P02 scenarios for an FDIP block spanning two adjacent lines."""

from __future__ import annotations

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.env_config import EnvConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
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


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_TARGET_PC = 0x80040420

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


@pytest.mark.parametrize(
    "pattern",
    [pytest.param(pattern, id=pattern, marks=pytest.mark.funcov_tps(tp_id))
     for pattern, tp_id in P02_TP_IDS.items()],
)
def test_prefetchpipe_p02_single_block_cross_line(env, pattern: str, record_property) -> None:
    case = DirectedDutCase(env)
    pc = _TARGET_PC
    tp_id = P02_TP_IDS[pattern]
    case.initialize(_cross_line_init_config(env.config, pc=pc, seed=0x520, miss_latency=128))
    masks = _prepare_cross_line_residency(env, pc, pattern)

    with case.capture(sample_prefetchpipe_cycle) as samples:
        env.backend_model.inject_redirect(pc, "prefetchpipe-p02", delay_cycles=0)
        case.wait_until(
            samples,
            lambda current: completed_single_block(current, pc=pc, cross_line=True) is not None,
            max_cycles=1024,
            label=f"{tp_id} {pattern} completed cross-line FDIP transaction",
        )
        evidence = check_single_block(
            samples, pc=pc, masks=masks, tp_id=tp_id,
            response_records=env.icache_agent.get_stats()["response_records"],
        )
    record_property("icache_prefetchpipe", evidence)
    case.assert_clean()
