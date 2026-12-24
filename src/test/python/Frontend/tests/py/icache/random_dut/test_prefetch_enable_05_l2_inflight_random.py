"""ICache prefetch-enable inflight scenarios (random_dut)."""

from __future__ import annotations

import os
from functools import partial

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from env.support.random_regression import read_seed
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    drive_soft_prefetch,
    make_pfen_init_config,
    pfen_check_query,
    pfen_check_refill,
    pfen_no_prefetch_miss,
    pfen_queries,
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

_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")


def _software_readbacks(samples, pc, start):
    for row in samples:
        if row is None or row["cycle"] <= start:
            continue
        pf = row["pf"]
        if not (pf["ftq_valid"] and pf["ftq_ready"]):
            continue
        if pf["req0_source"] == 1 and pf["req0_addr"] << 1 == pc:
            yield row, 0
        if pf["two_prefetch"] and pf["req1_source"] == 1 and pf["req1_addr"] << 1 == pc:
            yield row, 1


def _check_mixed_readback(case, samples, pc, mask, request):
    pf = request["pf"]
    # The subsequent sequential FDIP line and software target share a page
    # but use different Meta banks when the arbiter pairs them.
    assert pf["two_prefetch"] == 8 and pf["req0_source"] == 0, pf  # Interleave
    assert not (pf["pf_enable"] or pf["req1_cross_line"] or pf["flush"]), pf
    assert pf["itlb_req"] and pf["itlb_addr"] >> 12 == pc >> 12, pf
    assert pf["meta_valid"] and pf["meta_ready"] and pf["meta_double"], pf
    assert pf["meta_set1"] == (pc >> 6) & 0xFF, pf
    done = pfen_wait(
        case, samples,
        lambda s: s["cycle"] > request["cycle"] and s["pf"]["s1_done"]
        and s["pf"]["s1_req1_source"] == 1 and s["pf"]["s1_req1_pc"] << 1 == pc,
        f"mixed software readback completion for {pc:#x}",
    )["pf"]
    assert (done["s1_ptag"], done["s1_req1_mask"]) == (pc >> 12, mask), done
    assert not (done["pf_enable"] or done["s1_to_s2"] or done["s1_flush"]
                or done["s1_exception"] or done["itlb_pbmt"] or done["s1_mmio"]), done


@pytest.mark.parametrize(
    "timing, origin",
    [
        pytest.param('before_return', 'fetch', id="CCH-IC-PFEN-006-before-return-fetch", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-006")),
        pytest.param('before_return', 'fdip', id="CCH-IC-PFEN-006-before-return-fdip", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-006")),
        pytest.param('before_return', 'software', id="CCH-IC-PFEN-006-before-return-software", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-006")),
        pytest.param('last_beat', 'fetch', id="CCH-IC-PFEN-007-last-beat-fetch", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-007")),
        pytest.param('last_beat', 'fdip', id="CCH-IC-PFEN-007-last-beat-fdip", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-007")),
        pytest.param('last_beat', 'software', id="CCH-IC-PFEN-007-last-beat-software", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-007")),
        pytest.param('sram_write', 'fetch', id="CCH-IC-PFEN-008-sram-write-fetch", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-008")),
        pytest.param('sram_write', 'fdip', id="CCH-IC-PFEN-008-sram-write-fdip", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-008")),
        pytest.param('sram_write', 'software', id="CCH-IC-PFEN-008-sram-write-software", marks=pytest.mark.funcov_tps("CCH-IC-PFEN-008")),
    ],
)
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_prefetch_enable_05_l2_inflight_random(env, timing, origin, ordinal, record_property):
    case = RandomDutCase(
        env, scenario_label=f"pfen-inflight-{timing}-{origin}", ordinal=ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0201),
    )
    pc = CACHEABLE_BASE + case.rng.randrange(1, 16) * LINE_BYTES
    latency = case.rng.choice((48, 56, 64))
    case.record(dict(pc=pc, latency=latency, timing=timing, origin=origin))
    seed = case.seed
    software = origin == "software"
    with case.capture(partial(sample_pfen_cycle, line=pc & -LINE_BYTES, miss_unit=True)) as samples:
        case.initialize(make_pfen_init_config(env, pc, seed=seed, latency=8, enabled=origin != "fetch"))
        env.icache_ecc_agent.wait_resident(PARK_PC)
        data = env.memory.read_block(pc & -LINE_BYTES, LINE_BYTES)
        if software:
            # Backpressure drains the speculative FTQ stream and gives the
            # queued software request an opportunity to issue independently.
            with stall_backend(env, cycles=32):
                env.icache_agent.configure(hit_latency=latency, miss_latency=latency, miss_rate=1.0,
                                           seed=seed, back_to_back_rate=0.0)
                start = env.current_cycle
                assert resident_masks(env, pc, 1) == (0,)
                assert not any(p.addr == pc & -LINE_BYTES for p in env.icache_agent.pending)
                drive_soft_prefetch(env, (pc,))
                acquire = pfen_wait_acquire(case, samples, pc, start=start)
        else:
            env.icache_agent.configure(hit_latency=latency, miss_latency=latency, miss_rate=1.0,
                                       seed=seed, back_to_back_rate=0.0)
            start = env.current_cycle
            redirect_from_live_cfi(env, pc, "pfen-inflight-target", source_pc=PARK_PC)
            acquire = pfen_wait_acquire(case, samples, pc, start=start)
        source = acquire["source"]
        assert (source < 4) == (origin == "fetch"), acquire
        if origin == "fetch":
            # A disabled boot makes the original allocator unambiguously Fetch.
            # Open the CSR while that transaction is in flight before toggling off.
            SetIcachePrefetch(True).run(env)
        else:
            request = next(s for s in pfen_queries(samples, pc, int(software)) if s["cycle"] >= start)
            assert request["pf"]["pf_enable"], request
            assert any(s["pf"]["miss_valid"] and s["pf"]["miss_ready"] and s["pf"]["miss_block"] == pc >> 6
                       for s in samples if s is not None and request["cycle"] < s["cycle"] <= acquire["cycle"])
        first = acquire["cycle"] + latency + 1
        fall = {"before_return": first - 4, "last_beat": first + 1, "sram_write": first + 2}[timing]
        # Frontend delays the CSR through two control stages and one
        # ICache input register. Confirm the resulting edge in the trace.
        drive_at = fall - 3
        assert env.current_cycle <= drive_at
        case.wait_until(samples, lambda rows: rows[-1]["cycle"] == drive_at,
                        max_cycles=latency, label="cycle to drive prefetch CSR")
        pre = samples[-1]
        assert pre["pf"]["pf_enable"] and pre["owners"][source][:2] == (1, (pc >> 6) & 0xFF), pre
        SetIcachePrefetch(False).run(env)
        case.wait_until(samples, lambda rows: not rows[-1]["pf"]["pf_enable"],
                        max_cycles=8, label="CSR falls")
        fall = samples[-1]["cycle"]
        evidence = pfen_check_refill(case, samples, pc, data, acquire, start=start)
        first_done, last_done = (cycle for cycle, _ in evidence["beats"])
        if timing == "before_return":
            assert acquire["cycle"] < fall < first_done, (fall, evidence)
        elif timing == "last_beat":
            assert first_done < fall == last_done, (fall, evidence)
        else:
            assert last_done == fall - 1 and evidence["write"] == fall, (fall, evidence)
        assert all(not s["pf"]["pf_enable"] for s in samples if s is not None and s["cycle"] >= fall)
        if timing == "sram_write":
            # Queue a legal readback. Restore backend intake before waiting:
            # FDIP can fill WayLookup and hold the queued request at S0.
            with stall_backend(env, cycles=32):
                query_start = env.current_cycle
                drive_soft_prefetch(env, (pc,))
            case.wait_until(
                samples,
                lambda rows: next(_software_readbacks(rows, pc, query_start), None) is not None,
                max_cycles=512,
                label="software readback after refill",
            )
            query, slot = next(_software_readbacks(samples, pc, query_start))
            expected_mask = 1 << evidence["way"]
            if slot == 0:
                pfen_check_query(case, samples, pc, 1, expected_mask, start=query_start, request=query)
            else:
                _check_mixed_readback(case, samples, pc, expected_mask, query)
            assert list(_software_readbacks(samples, pc, query_start)) == [(query, slot)]
            pfen_no_prefetch_miss(samples, pc, query_start, env.current_cycle)
            evidence.update(readback_query=query["cycle"], readback_slot=slot)
    case.assert_clean()
    evidence.update(origin=origin, timing=timing, disable=fall)
    record_property("icache_pfen", {**evidence, "seed": case.seed})
