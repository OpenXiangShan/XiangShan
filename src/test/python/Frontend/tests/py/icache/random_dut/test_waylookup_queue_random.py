"""Replayable empty WayLookup queue recovery with single-block requests."""

import os

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig
from env.support.random_regression import read_seed
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    _icache_probe,
    build_idle_loop_program,
    drive_soft_prefetch,
    ftq_id,
    make_program_init_config,
    pfen_queries,
    pfen_wait,
    redirect_from_live_cfi,
    sample_pfen_cycle,
    stall_backend,
)


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]
_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")

_DEPTH = 32
_WAY = "wayLookup."
_TP = "CCH-IC-WAY-081"


def _identity(env, stem):
    return tuple(_icache_probe(env, _WAY + stem + field) for field in ("flag", "value"))


def _payload(env, stem, line_count):
    def read(field):
        return _icache_probe(env, _WAY + stem + field)

    return (
        read("pTag"), read("isMmio"), read("itlbPbmt"),
        tuple(tuple(read(f"{field}_{line}") for field in ("vSetIdx", "waymask", "maybeRvcMap", "metaCodes"))
              for line in range(line_count)),
    )


def _sample(cycle, env, pc, line_count):
    row = sample_pfen_cycle(cycle, env, line=pc & -LINE_BYTES, miss_unit=False)
    if row is None:
        return None

    def read(signal):
        return _icache_probe(env, _WAY + signal)

    read_flag, read_value = _identity(env, "readPtr_")
    write_flag, write_value = _identity(env, "writePtr_")
    if "_waylookup_depth_confirmed" not in vars(env):
        path = "Frontend_top.Frontend.inner_icache.wayLookup.readPtr_value"
        assert env.dut.GetInternalSignal(path).W() == (_DEPTH - 1).bit_length()
        env._waylookup_depth_confirmed = True
    assert 0 <= read_value < _DEPTH and 0 <= write_value < _DEPTH
    row.update(
        head=read_flag * _DEPTH + read_value,
        tail=write_flag * _DEPTH + write_value,
        latest=_identity(env, "tailFtqIdx_"),
        exception_state=read("exceptionEntry_valid"),
        update=read("io_update_valid"),
        flush=read("io_flush"),
        bpu_flush=read("io_flushFromBpu_s3_valid"),
        read_valid=read("io_toMainPipe_valid"),
        read_ready=read("io_toMainPipe_ready"),
        write_fire=read("io_write_valid") and read("io_write_ready"),
        two_read=read("io_fromMainPipe_realTwoFetchValid"),
    )
    if row["write_fire"]:
        row["write_id"] = _identity(env, "io_write_bits_blocks_0_bits_ftqIdx_")
        row["write_second"] = read("io_write_bits_blocks_1_valid")
        if row["write_second"]:
            row["write_last_id"] = _identity(env, "io_write_bits_blocks_1_bits_ftqIdx_")
        else:
            row["write_last_id"] = row["write_id"]
        row["write_exception"] = read("io_write_bits_exceptionEntry_itlbException_value")
        row["write_payload"] = _payload(env, "io_write_bits_blocks_0_bits_entry_", line_count)
    if row["read_valid"] and row["read_ready"]:
        row["read_second"] = read("io_toMainPipe_bits_wayLookupInfo_1_valid")
        row["read_exception"] = read("io_toMainPipe_bits_wayLookupInfo_0_bits_exceptionEntry_itlbException_value")
        row["read_payload"] = _payload(env, "io_toMainPipe_bits_wayLookupInfo_0_bits_entry_", line_count)
        row["slot_payload"] = _payload(env, f"entries_{read_value}_", line_count)
    return row


def _check_transfer(samples, *, pc, cross, expected_masks, start, agent):
    def target_accept(row):
        m = row["main"]
        return m["ftq_valid"] and m["ftq_ready"] and m["req0_pc"] << 1 == pc

    rows = {r["cycle"]: r for r in samples if r is not None and r["cycle"] >= start}
    accept, = [r for r in rows.values() if target_accept(r)]
    main = accept["main"]
    identity = main["req0_flag"], main["req0_value"]
    query, = [r for r in pfen_queries(samples, pc, 0)
              if start <= r["cycle"] < accept["cycle"] and ftq_id(r["pf"], "req0") == identity]
    enq, = [r for r in rows.values() if query["cycle"] < r["cycle"] < accept["cycle"]
            and r.get("write_id") == identity]
    wait = [r for r in rows.values() if query["cycle"] <= r["cycle"] <= enq["cycle"]]
    active = [r for r in rows.values() if enq["cycle"] <= r["cycle"] <= accept["cycle"]]
    assert query["pf"]["req0_cross_line"] == int(cross) and not query["pf"]["two_prefetch"], query
    assert all(r["head"] == r["tail"] == enq["head"] and not r["read_valid"] for r in wait), wait
    assert any(r["main"]["ftq_valid"] and not r["main"]["ftq_ready"]
               and r["main"]["req0_pc"] << 1 == pc
               and (r["main"]["req0_flag"], r["main"]["req0_value"]) == identity
               for r in wait), ("no matching FTQ demand while queue empty", wait)
    assert [r["cycle"] for r in active if r["write_fire"] and r["cycle"] < accept["cycle"]] == [enq["cycle"]], active
    assert [r["cycle"] for r in active if r["read_valid"] and r["read_ready"]] == [accept["cycle"]], active
    assert all(not (r["exception_state"] or r["update"] or r["flush"] or r["bpu_flush"]) for r in wait + active)
    assert not (enq["write_second"] or enq["write_exception"]
                or accept["two_read"] or accept["read_second"] or accept["read_exception"]), (enq, accept)
    assert main["way_valid"] and main["way_ready"] and not main["real_two"], main

    next_tail = (enq["tail"] + 1) % (2 * _DEPTH)
    written = rows[enq["cycle"] + 1]
    consumed = rows[accept["cycle"] + 1]
    assert (written["head"], written["tail"], written["latest"]) == (enq["head"], next_tail, identity)
    assert (accept["head"], accept["tail"], accept["latest"]) == (enq["head"], next_tail, identity)
    # A younger enqueue may coincide with the dequeue of the first record.
    # Account for both accepted interfaces and retain the younger record.
    additional = 1 + accept["write_second"] if accept["write_fire"] else 0
    expected_tail = (next_tail + additional) % (2 * _DEPTH)
    expected_latest = accept["write_last_id"] if additional else identity
    assert (consumed["head"], consumed["tail"], consumed["latest"]) == (next_tail, expected_tail, expected_latest)
    assert enq["write_payload"] == accept["read_payload"] == accept["slot_payload"], (enq, accept)
    tag, mmio, pbmt, ports = enq["write_payload"]
    assert (tag, mmio, pbmt) == (pc >> 12, 0, 0), enq
    sets = tuple(((pc >> 6) + line) & 0xFF for line in range(len(expected_masks)))
    assert tuple(port[:2] for port in ports) == tuple(zip(sets, expected_masks)), enq
    end_pc = (pc & -32) + 2 * main["req0_end"]
    assert pc <= end_pc and bool((end_pc >> 6) != (pc >> 6)) == cross
    for line, (vset, mask, rvc, code) in enumerate(ports):
        assert (main[f"way0_set{line}"], main[f"way0_mask{line}"], main["way0_ptag"]) == (vset, mask, tag)

    missing = {(pc & -64) + index * 64 for index, mask in enumerate(expected_masks) if not mask}
    assert not [item for item in agent.response_records if item["address"] in missing and
                enq["cycle"] <= item["cycle"] <= accept["cycle"]], "refill resolved a measured miss early"
    return {"pc": pc, "ftq": identity, "query": query["cycle"], "enqueue": enq["cycle"],
            "dequeue": accept["cycle"], "old_position": enq["head"], "new_position": next_tail,
            "payload": enq["write_payload"], "end_pc": end_pc}


@pytest.mark.parametrize(
    ("cross", "preload"),
    [pytest.param(cross, preload, id=f"{_TP}-{name}", marks=pytest.mark.funcov_tps(_TP))
     for cross, preload, name in (
         (False, (True,), "single-hit"), (False, (False,), "single-miss"),
         (True, (True, True), "cross-hit-hit"), (True, (True, False), "cross-hit-miss"),
         (True, (False, True), "cross-miss-hit"), (True, (False, False), "cross-miss-miss"),
     )],
)
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_waylookup_single_block_random(env, cross, preload, ordinal, record_property):
    case = RandomDutCase(
        env, scenario_label=f"waylookup-empty-{cross}-{preload}", ordinal=ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x810081),
    )
    base = CACHEABLE_BASE + case.rng.randrange(1, 16) * LINE_BYTES
    pc = base + (32 if cross else case.rng.choice((0, 2, 4, 6, 8)))
    latency = case.rng.randrange(8, 18)
    miss_latency = case.rng.randrange(64, 129)
    case.record({"tp_id": _TP, "pc": pc, "preload": preload, "latency": latency,
                 "miss_latency": miss_latency})
    payload = bytearray(b"\x01\x00" * 64)
    if cross:
        payload[62:66] = b"\x13\x00\x00\x00"
    agent = env.icache_agent
    warm_latency = {"hit_latency": latency, "miss_latency": latency, "miss_rate": 1.0,
                    "seed": case.seed, "back_to_back_rate": 0.0}
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(bytes(payload), base), ProgramImage(build_idle_loop_program(), PARK_PC)),
        before_release=(SetIcachePrefetch(True),), icache_parameters=warm_latency,
    ))
    ecc = env.icache_ecc_agent
    ecc.wait_resident(PARK_PC)
    with stall_backend(env, cycles=32):
        for index, resident in enumerate(preload):
            line = base + index * LINE_BYTES
            if resident:
                drive_soft_prefetch(env, (line,))
                ecc.wait_resident(line, max_cycles=512)
    with case.capture(lambda cycle, active: _sample(cycle, active, pc, len(preload))) as samples:
        SetIcachePrefetch(False).run(env)
        pfen_wait(case, samples, lambda row: not (row["pf"]["pf_enable"] or row["pf"]["s2_valid"]),
                  "prefetch disabled and drained")
        lines = tuple(base + i * LINE_BYTES for i in range(len(preload)))
        assert not any(pending.addr in lines for pending in agent.pending)
        masks = tuple(sum(1 << way for way in ecc.resident_ways(line)) for line in lines)
        assert tuple(map(bool, masks)) == preload and all(mask.bit_count() <= 1 for mask in masks)
        agent.configure(**{**warm_latency, "miss_latency": miss_latency})
        start = env.current_cycle
        redirect_from_live_cfi(env, pc, "waylookup-queue-transfer", source_pc=PARK_PC)
        pfen_wait(case, samples, lambda row: row["cycle"] >= start and row["main"]["ftq_valid"]
                  and row["main"]["ftq_ready"] and row["main"]["req0_pc"] << 1 == pc, "WayLookup read")
        env.step(1)
    evidence = _check_transfer(samples, pc=pc, cross=cross, expected_masks=masks, start=start, agent=agent)
    case.assert_clean()
    record_property("icache_waylookup_transfer", {"seed": case.seed, "ordinal": ordinal, **evidence})



@pytest.mark.parametrize("count", [
    pytest.param(1, id="CCH-IC-WAY-044-single", marks=pytest.mark.funcov_tps("CCH-IC-WAY-044")),
    pytest.param(2, id="CCH-IC-WAY-044-dual", marks=pytest.mark.funcov_tps("CCH-IC-WAY-044")),
])
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_software_prefetch_no_waylookup_write_random(env, count, ordinal, record_property):
    case = RandomDutCase(env, scenario_label=f"waylookup-software-{count}", ordinal=ordinal,
                         base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x440044))
    pc = CACHEABLE_BASE + case.rng.randrange(1, 15) * LINE_BYTES
    latency = case.rng.randrange(8, 18)
    seed = case.seed
    case.record({"tp_id": "CCH-IC-WAY-044", "pc": pc, "count": count, "latency": latency})
    addresses = tuple(pc + index * LINE_BYTES for index in range(count))
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(b"\x01\x00" * 128, pc), ProgramImage(build_idle_loop_program(), PARK_PC)),
        before_release=(SetIcachePrefetch(True),),
        icache_parameters=dict(hit_latency=latency, miss_latency=latency, miss_rate=1.0,
                              seed=seed, back_to_back_rate=0.0),
    ))
    agent = env.icache_ecc_agent
    agent.wait_resident(PARK_PC)
    with stall_backend(env, cycles=32):
        for address in addresses:
            drive_soft_prefetch(env, (address,))
            agent.wait_resident(address, max_cycles=512)
        with case.capture(lambda cycle, active: _sample(cycle, active, pc, 1)) as samples:
            SetIcachePrefetch(False).run(env)
            pfen_wait(case, samples, lambda row: not (row["pf"]["pf_enable"] or row["pf"]["s2_valid"]),
                      "prefetch disabled and drained")
            assert not any(item.addr in addresses for item in env.icache_agent.pending)
            start = env.current_cycle
            drive_soft_prefetch(env, addresses)
            query = pfen_wait(case, samples, lambda row: row["cycle"] >= start and row["pf"]["ftq_valid"]
                              and row["pf"]["ftq_ready"] and row["pf"]["req0_addr"] << 1 == pc
                              and row["pf"]["req0_source"] == 1, "software prefetch accepted")
            pf = query["pf"]
            assert bool(pf["two_prefetch"]) == (count == 2), pf
            if count == 2:
                assert pf["req1_addr"] << 1 == addresses[1] and pf["req1_source"] == 1, pf
            done = pfen_wait(case, samples, lambda row: row["cycle"] > query["cycle"]
                             and row["pf"]["s1_done"] and row["pf"]["s1_pc"] << 1 == pc
                             and row["pf"]["s1_source"] == 1, "software prefetch query done")
            if count == 2:
                assert done["pf"]["s1_req1_pc"] << 1 == addresses[1] and done["pf"]["s1_req1_source"] == 1
            env.step(2)

    window = [row for row in samples if row is not None and query["cycle"] <= row["cycle"] <= done["cycle"] + 1]
    assert all(not (row["flush"] or row["bpu_flush"] or row["update"] or row["exception_state"]) for row in window)
    assert all(not (row["write_fire"] or (row["read_valid"] and row["read_ready"])) for row in window)
    expected = query["head"], query["tail"], query["latest"]
    assert all((row["head"], row["tail"], row["latest"]) == expected for row in window)
    assert (query["tail"] - query["head"]) % (2 * _DEPTH) <= _DEPTH - 2
    case.assert_clean()
    record_property("icache_software_prefetch_no_waylookup",
                    {"addresses": addresses, "accept": query["cycle"], "complete": done["cycle"],
                     "head": expected[0], "tail": expected[1], "latest": expected[2], "seed": seed})
