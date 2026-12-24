"""ICache prefetch-enable fetch scenarios (directed_dut)."""

from __future__ import annotations

import os
from functools import partial

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    drive_soft_prefetch,
    make_pfen_init_config,
    pfen_check_fetch,
    pfen_check_refill,
    pfen_target_records,
    pfen_wait,
    pfen_wait_acquire,
    redirect_from_live_cfi,
    resident_masks,
    sample_pfen_cycle,
    stall_backend,
)


pytestmark = [
    pytest.mark.skipif(
        os.getenv("TB_ENABLE_DUT_TESTS") != "1",
        reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration",
    ),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize(
    "mode",
    [
        pytest.param('reuse_fetch', id="CCH-IC-PFEN-002-reuse-fetch", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-002")),
        pytest.param('reuse_prefetch', id="CCH-IC-PFEN-002-reuse-prefetch", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-002")),
        pytest.param('allocate_fetch', id="CCH-IC-PFEN-003-allocate-fetch", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-003")),
    ],
)
def test_prefetch_enable_02_ftq_miss(env, mode, record_property):
    case = DirectedDutCase(env)
    pc = CACHEABLE_BASE + (6 if mode == "reuse_prefetch" else 2) * LINE_BYTES
    seed = 0x5C0201
    latency = 56
    reuse_prefetch = mode == "reuse_prefetch"
    lead_lines = 6 if reuse_prefetch else 1
    case.initialize(make_pfen_init_config(
        env, pc, seed=seed, latency=8, enabled=mode != "reuse_fetch", lead_lines=lead_lines,
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    data = env.memory.read_block(pc & -LINE_BYTES, LINE_BYTES)
    if reuse_prefetch:
        # Walk several resident lines after the redirect. Software can issue
        # the target miss before FDIP reaches the cold target line.
        gate = pc - lead_lines * LINE_BYTES
        with stall_backend(env, cycles=32):
            for lead_pc in range(gate, pc, LINE_BYTES):
                drive_soft_prefetch(env, (lead_pc,))
                env.icache_ecc_agent.wait_resident(lead_pc, max_cycles=512)
    env.icache_agent.configure(hit_latency=latency, miss_latency=latency, miss_rate=1.0,
                               seed=seed, back_to_back_rate=0.0)
    with case.capture(partial(sample_pfen_cycle, line=pc & -LINE_BYTES, miss_unit=True)) as samples:
        if reuse_prefetch:
            redirect_from_live_cfi(env, gate, "pfen-soft-ahead-of-ftq", source_pc=PARK_PC)
            case.wait_until(samples, lambda rows: bool(rows and rows[-1] and rows[-1]["pf"]["flush"]),
                            max_cycles=128, label="redirect to warm lead-in")
            drive_soft_prefetch(env, (pc,))
            SetIcachePrefetch(False).run(env)
            generation = env.current_cycle
            case.wait_until(samples, lambda rows: bool(
                rows and rows[-1] and rows[-1]["cycle"] > generation
                and not (rows[-1]["pf"]["pf_enable"] or rows[-1]["pf"]["s2_valid"])
            ), max_cycles=512, label="prefetch disabled and old S2 drained")
            start = samples[-1]["cycle"]
        else:
            SetIcachePrefetch(False).run(env)
            generation = env.current_cycle
            case.wait_until(samples, lambda rows: bool(
                rows and rows[-1] and rows[-1]["cycle"] > generation
                and not (rows[-1]["pf"]["pf_enable"] or rows[-1]["pf"]["s2_valid"])
            ), max_cycles=512, label="prefetch disabled and old S2 drained")
            start = samples[-1]["cycle"]
            if mode == "reuse_fetch":
                # Keep a real parking CFI live for the replay redirect.
                env.backend_model.commit_min_delay = env.backend_model.commit_max_delay = latency * 2
            redirect_from_live_cfi(env, pc, "pfen-cold-target", source_pc=PARK_PC)
            if mode == "reuse_fetch":
                acquire = pfen_wait_acquire(case, samples, pc, start=start)
                redirect_from_live_cfi(env, pc, "pfen-replay-target", source_pc=PARK_PC)
                start = pfen_wait(
                    case, samples, lambda s: s["cycle"] > acquire["cycle"] and s["pf"]["flush"],
                    "replay flush",
                )["cycle"] + 1
        assert resident_masks(env, pc, 1) == (0,)
        evidence, misses = pfen_check_fetch(case, samples, pc, data, 0, start=start)
        acquire, = pfen_target_records(case, pc, "request_records")
        miss, = misses
        reuse = mode != "allocate_fetch"
        assert bool(miss["miss"]["dedup"]) == reuse, miss
        if reuse:
            assert acquire["cycle"] < miss["cycle"] and acquire["source"] in miss["owners"], miss
            assert (acquire["source"] < 4) == (mode == "reuse_fetch"), acquire
        else:
            assert not miss["owners"] and miss["cycle"] < acquire["cycle"] and acquire["source"] < 4, miss
        refill = pfen_check_refill(case, samples, pc, data, acquire, start=acquire["cycle"])
        assert miss["cycle"] < refill["beats"][0][0] <= refill["response"] < evidence["delivery"], refill
    case.assert_clean()
    evidence = {"pc": pc, "mode": mode, **evidence, **refill}
    record_property("icache_pfen", evidence)
