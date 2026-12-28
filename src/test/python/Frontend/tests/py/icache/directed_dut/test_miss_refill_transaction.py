"""MissUnit allocations, issue-time victims, grants and physical bank writes."""

import os

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    _icache_probe,
    build_idle_loop_program,
    drive_soft_prefetch,
    make_pfen_init_config,
    make_program_init_config,
    redirect_from_live_cfi,
    sample_prefetchpipe_flow,
    stall_backend,
)
from tests.py.support.dut_support import read_dut_signal

pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

# Kunminghu v3 DefaultConfig, as used by the Frontend DUT artifact.
FETCH_MSHRS = 4
PREFETCH_MSHRS = 10
SETS = 256
WAYS = 4
META_BANKS = 2
DATA_BANKS = 8
SET_STRIDE = LINE_BYTES * SETS
GEOMETRY = dict(fetch_mshrs=FETCH_MSHRS, prefetch_mshrs=PREFETCH_MSHRS,
                sets=SETS, ways=WAYS, meta_banks=META_BANKS, data_banks=DATA_BANKS, replacer="setplru")
# Same virtual set as the resident parking loop, different physical tag.
LINE = PARK_PC + SET_STRIDE
VSET = (LINE // LINE_BYTES) % SETS
# A self-loop followed by mixed compressed and ordinary instructions. Each
# half-line and every data bank has a distinct pattern.
PAYLOAD = build_idle_loop_program()[:4] + b"".join(
    (0x4281 | (i << 2)).to_bytes(2, "little") + b"\x13\x00\x00\x00" for i in range(10)
)


def _sample(cycle, env, *, target_addresses=(LINE, LINE + SET_STRIDE)):
    def read(name):
        return _icache_probe(env, "missUnit." + name)

    row = {"cycle": cycle}
    for port in ("fetch", "prefetch"):
        req = f"io_{port}Req_"
        if read(req + "valid"):
            row[port] = (read(req + "bits_blkPAddr"), read(req + "bits_vSetIdx"), read(req + "ready"))
    row["occupied"] = tuple(i for i in range(FETCH_MSHRS + PREFETCH_MSHRS) if read(f"allMshr_{i}.valid"))
    row["ready"] = tuple(i for i in range(FETCH_MSHRS + PREFETCH_MSHRS) if read(f"allMshr_{i}.io_req_ready"))
    row["allocated"] = tuple(i for i in row["ready"] if read(f"allMshr_{i}.io_req_valid"))
    row["owners"] = {}
    row["keys"] = {}
    target_blocks = {pc // LINE_BYTES for pc in target_addresses}
    for index in row["occupied"]:
        prefix = f"allMshr_{index}."
        row["keys"][index] = (read(prefix + "blkPAddr"), read(prefix + "vSetIdx"))
        if row["keys"][index][0] in target_blocks:
            row["owners"][index] = tuple(read(prefix + key) for key in ("vSetIdx", "issue", "way", "io_finish"))
    for signal, key in (("enq_valid", "enq"), ("deq_ready", "deq")):
        if read("priorityFIFO.io_" + signal):
            row[key] = FETCH_MSHRS + read(f"priorityFIFO.io_{key}_bits")
    if read("io_memAcquire_valid"):
        row["a"] = (read("io_memAcquire_bits_address"), read("io_memAcquire_bits_source"),
                    read("io_memAcquire_ready"))
    if read("io_victim_req_valid"):
        row["victim"] = (read("io_victim_req_bits_vSetIdx"), read("io_victim_resp_way"))
    if read("io_memGrant_valid"):
        row["d"] = (read("io_memGrant_bits_source"),
                    _icache_probe(env, "missUnit.io_memGrant_bits_data", wide=True))
        assert not (read("io_memGrant_bits_denied") or read("io_memGrant_bits_corrupt"))
    row["cnt"] = read("readBeatCnt")
    row["beats"] = tuple(_icache_probe(env, f"missUnit.respDataReg_{i}", wide=True) for i in range(2))
    if read("io_resp_valid"):
        row["resp"] = tuple(read("io_resp_bits_" + key) for key in (
            "blkPAddr", "vSetIdx", "waymask", "maybeRvcMap", "corrupt", "denied",
        ))
        row["data"] = _icache_probe(env, "missUnit.io_resp_bits_data", wide=True)
    row["writes"] = (read("io_metaWrite_req_valid"), read("io_dataWrite_req_valid"))
    if any(row["writes"]):
        row["write_positions"] = tuple((read(f"io_{port}Write_req_bits_vSetIdx"),
                                        read(f"io_{port}Write_req_bits_waymask"))
                                       for port in ("meta", "data"))
    row["touches"] = []
    for port in ("0_0", "0_1", "1_0", "1_1"):
        prefix = f"replacer.io_touch_req_{port}_"
        if _icache_probe(env, prefix + "valid"):
            row["touches"].append(tuple(_icache_probe(env, prefix + "bits_" + field)
                                        for field in ("vSetIdx", "way")))
    if any(row["writes"]):
        row["banks"] = _bank_writes(env)
    return row


def _bank_writes(env):
    writes = {}
    for array, banks in (("metaArray", META_BANKS), ("dataArray", DATA_BANKS)):
        for bank in range(banks):
            prefix = f"{array}.banks_{bank}.io_write_req_"
            if _icache_probe(env, prefix + "valid"):
                fields = ("setIdx", "waymask") + (
                    ("entry_meta_phyTag", "entry_meta_maybeRvcMap") if array == "metaArray" else ("entry_data",)
                )
                writes[array, bank] = tuple(_icache_probe(env, prefix + "bits_" + field, wide=True)
                                            for field in fields)
    return writes


def _check_transaction(env, samples, port, gap, park_way):
    requests = [s for s in samples if port in s and s[port][0] == LINE >> 6]
    assert len(requests) == 1, requests
    accept = requests[0]
    assert accept[port] == (LINE >> 6, VSET, 1)
    assert ("fetch" if port == "prefetch" else "prefetch") not in accept
    assert not accept["occupied"]
    source, = accept["allocated"]
    assert (source < FETCH_MSHRS) == (port == "fetch")
    assert [s["enq"] for s in samples if "enq" in s] == ([source] if source >= FETCH_MSHRS else [])
    if source >= FETCH_MSHRS:
        assert accept["enq"] == source

    response_cycle, = [s["cycle"] for s in samples if s.get("resp", (None,))[0] == LINE >> 6]
    pending = [s for s in samples if s.get("a", (None,))[0] == LINE]
    sent_rows = [s for s in samples if s.get("a", (None, None, 0))[2] and s["cycle"] <= response_cycle]
    assert len(sent_rows) == 1, [(s["cycle"], s["a"]) for s in sent_rows]
    sent = sent_rows[0]
    assert sent["a"] == (LINE, source, 1), sent
    assert len(pending) >= 3
    assert [(s["cycle"], s["a"]) for s in pending if s["cycle"] < sent["cycle"]] == [
        (cycle, (LINE, source, 0))
        for cycle in range(pending[0]["cycle"], sent["cycle"])
    ], [(s["cycle"], s.get("a")) for s in samples if "a" in s]
    assert [s["cycle"] for s in samples if "victim" in s and s["cycle"] <= response_cycle] == [sent["cycle"]]
    assert [s["cycle"] for s in samples if "deq" in s] == ([sent["cycle"]] if source >= FETCH_MSHRS else [])
    if source >= FETCH_MSHRS:
        assert sent["deq"] == source
    query_set, way = sent["victim"]
    assert query_set == VSET and 0 <= way < WAYS
    for s in pending:
        if s["cycle"] <= sent["cycle"]:
            assert s["owners"][source][:2] == (VSET, 0), s
    grants = [s for s in samples if "d" in s]
    assert len(grants) == 2, grants
    first, last = grants
    assert first["cycle"] > sent["cycle"]
    assert last["cycle"] - first["cycle"] == 1 + gap
    assert [s["d"][0] for s in grants] == [source, source]
    line = first["d"][1] | (last["d"][1] << 256)
    assert line == int.from_bytes(PAYLOAD, "little") and first["d"][1] != last["d"][1]
    hints = sum(int((line >> (16 * i)) & 3 != 3) << i for i in range(32))
    done = last["cycle"] + 1
    for s, following in zip(samples, samples[1:]):
        c = s["cycle"]
        if sent["cycle"] < c <= done:
            assert s["owners"] == {source: (VSET, 1, way, int(c == done))}, s
        if c > done:
            assert not any(s["keys"][idx][0] == LINE >> 6 for idx in s["occupied"])
        beats = list(s["beats"])
        if "d" in s:
            beats[s["cnt"]] = s["d"][1]
        assert following["cnt"] == (s["cnt"] ^ int("d" in s))
        assert following["beats"] == tuple(beats)
    assert [s["cycle"] for s in samples if "resp" in s] == [done]
    assert all(s["writes"] == (int(s["cycle"] == done),) * 2 for s in samples)
    response = next(s for s in samples if s["cycle"] == done)
    assert response["resp"] == (LINE >> 6, VSET, 1 << way, hints, 0, 0)
    assert response["data"] == line
    _check_banks(response, LINE, way, line, hints)
    touches = [s["cycle"] for s in samples if sent["cycle"] < s["cycle"] < first["cycle"]
               and (VSET, park_way) in s["touches"]]
    if port == "prefetch":
        assert touches, "same-set demand hit did not occur before the grant"
    assert env.icache_ecc_agent.resident_ways(LINE) == (way,)
    assert env.icache_ecc_agent.read_resident_line(LINE) == PAYLOAD
    return dict(config=GEOMETRY, port=port, source=source, accept=accept["cycle"], send=sent["cycle"], set=VSET, way=way,
                touches=touches[:2], grants=[s["cycle"] for s in grants], response=done, gap=gap)


def _check_banks(response, address, way, line, hints):
    vset = (address >> 6) % SETS
    assert response["write_positions"] == ((vset, 1 << way),) * 2
    expected = {("metaArray", vset % META_BANKS): (vset // META_BANKS, 1 << way, address >> 12, hints)}
    for i in range(DATA_BANKS):
        expected["dataArray", i] = (vset, 1 << way, (line >> (64 * i)) & ((1 << 64) - 1))
    assert response["banks"] == expected


@pytest.mark.parametrize("port,gap", [
    pytest.param("fetch", 0, id="fetch", marks=pytest.mark.funcov_tps(
        "CCH-IC-MSHR-001", "CCH-IC-MSHR-019", "CCH-IC-MSHR-021", "CCH-IC-MSHR-022")),
    pytest.param("prefetch", 2, id="prefetch-gap", marks=pytest.mark.funcov_tps(
        "CCH-IC-MSHR-004", "CCH-IC-MSHR-020", "CCH-IC-MSHR-021", "CCH-IC-MSHR-023")),
])
def test_miss_refill_transaction(env, port, gap, monkeypatch, record_property):
    case = DirectedDutCase(env)
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(build_idle_loop_program(), PARK_PC), ProgramImage(PAYLOAD + bytes(960), LINE)),
        before_release=(SetIcachePrefetch(port == "prefetch"),),
        icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0, seed=0x6219),
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    env.step(24)
    park_way, = env.icache_ecc_agent.resident_ways(PARK_PC)
    agent = env.icache_agent
    can_accept = env.backend_model.get_stats()["can_accept"]
    agent.configure(hit_latency=48, miss_latency=48, miss_rate=1.0, seed=0x6219, back_to_back_rate=0.0)
    # Pause the L2 model between beats. The agent normally always streams both
    # beats. Keep the pending transaction intact until the next drive.
    if gap:
        drive = agent._drive_response
        remaining = gap

        def insert_idle(cycle):
            nonlocal remaining
            if remaining and agent.pending and agent.pending[0].beat_idx == 1:
                agent.interface.d_valid.value = 0
                remaining -= 1
            else:
                drive(cycle)

        monkeypatch.setattr(agent, "_drive_response", insert_idle)
    try:
        if port == "prefetch":
            env.backend_model.set_can_accept(0)
            env.step(64)
        agent.set_a_ready(0)
        with case.capture(_sample) as samples:
            if port == "fetch":
                redirect_from_live_cfi(env, LINE, "mshr-cold-fetch", source_pc=PARK_PC)
            else:
                drive_soft_prefetch(env, (LINE,))
            case.wait_until(samples, lambda rows: bool(rows and "a" in rows[-1]),
                            max_cycles=128, label="target miss waiting on A")
            env.step(3)
            agent.set_a_ready(1)
            if port == "prefetch":
                env.backend_model.set_can_accept(can_accept)
            case.wait_until(samples, lambda rows: bool(rows and "resp" in rows[-1]),
                            max_cycles=128, label="complete line after grant")
            env.step(3)
        record_property("icache_mshr", _check_transaction(env, samples, port, gap, park_way))
        case.assert_clean()
    finally:
        env.backend_model.set_can_accept(can_accept)
        agent.set_a_ready(None)


@pytest.mark.parametrize("idle", [0, 1, 2])
@pytest.mark.parametrize("wait", [0, 3])
@pytest.mark.funcov_tps("CCH-IC-MSHR-028", "CCH-IC-MSHR-029")
def test_miss_refill_reuse(env, idle, wait, record_property):
    """Measure the first ready cycle after generation A and retime software B."""
    case = DirectedDutCase(env)
    second = LINE + SET_STRIDE
    companion = second + LINE_BYTES
    other = PAYLOAD[32:] + PAYLOAD[:32]
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(build_idle_loop_program(), PARK_PC), ProgramImage(PAYLOAD, LINE),
                ProgramImage(other + PAYLOAD, second)),
        before_release=(SetIcachePrefetch(True),),
        icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0, seed=0x6228),
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    env.step(96)
    agent = env.icache_agent
    agent.configure(hit_latency=48, miss_latency=48, miss_rate=1.0, seed=0x6228, back_to_back_rate=0.0)
    try:
        with stall_backend(env, cycles=96), case.capture(_sample) as samples:
            start = env.current_cycle
            drive_soft_prefetch(env, (LINE,))
            case.wait_until(samples, lambda rows: bool(agent.pending and agent.pending[0].addr == LINE),
                            max_cycles=128, label="first generation in flight")
            initial, = [s for s in samples if s["allocated"]]
            source, = initial["allocated"]
            assert source >= FETCH_MSHRS
            # The first D beat is accepted one cycle after the drive. The
            # second beat, response and release each take one more cycle.
            lead = initial["cycle"] - start
            # At the two-idle-cycle offset, a single software request hits
            # the MetaArray write slot. For this branch, send a same-page,
            # different-bank pair one cycle earlier. The first line reuses
            # a delayed companion and the second allocates the target.
            old_companion = None
            if idle == 2:
                drive_soft_prefetch(env, (companion,))
                case.wait_until(samples, lambda rows: any(p.addr == companion for p in agent.pending),
                                max_cycles=24, label="companion transaction in flight")
                old_companion = next(p for p in agent.pending if p.addr == companion)
                old_companion.ready_cycle += 1024
            drive_at = agent.pending[0].ready_cycle + 4 + idle - min(lead, 8) - int(idle == 2)
            assert drive_at > env.current_cycle
            env.step(drive_at - env.current_cycle)
            if wait:
                agent.set_a_ready(0)
            drive_soft_prefetch(env, (companion, second) if old_companion else (second,))
            case.wait_until(samples, lambda rows: bool(rows and rows[-1].get("a", (None,))[0] == second),
                            max_cycles=64, label="second generation acquire")
            if wait:
                env.step(wait - 1)
                agent.set_a_ready(1)
            if old_companion:
                case.wait_until(samples, lambda rows: any(p.addr == second for p in agent.pending),
                                max_cycles=16, label="B acquire accepted behind the companion")
                assert old_companion.beat_idx == 0 and agent.pending[0] is old_companion
                agent.pending.remove(old_companion)
                agent.pending.append(old_companion)
            case.wait_until(samples, lambda rows: bool(rows and rows[-1].get("resp", (None,))[0] == second >> 6),
                            max_cycles=128, label="second generation refill")
            env.step(3)
        if old_companion:
            old_companion.ready_cycle = env.current_cycle
            env.icache_ecc_agent.wait_resident(companion)
            allocations = [s for s in samples if s.get("prefetch", (None,))[0] == companion >> 6]
            original, duplicate = allocations
            assert original["allocated"] == (old_companion.source,)
            assert duplicate["prefetch"][2] and not duplicate["allocated"] and "enq" not in duplicate
            assert [s["a"] for s in samples if s.get("a", (None,))[0] == companion] == [
                (companion, old_companion.source, 1)
            ]
        accepted = [s for s in samples if source in s["allocated"]]
        assert len(accepted) == 2 and all(s["allocated"] == (source,) for s in accepted), {
            "allocated": [(s["cycle"], s["allocated"], s.get("prefetch")) for s in accepted],
            "completed": [(s["cycle"], s["resp"]) for s in samples if "resp" in s],
        }
        completed = [s for s in samples if "resp" in s]
        assert len(completed) == 2
        release = completed[0]["cycle"] + 1
        assert accepted[1]["cycle"] == release + idle
        assert all(source in s["ready"] and source not in s["occupied"]
                   for s in samples if release <= s["cycle"] <= release + idle)
        assert [s["cycle"] for s in samples if "victim" in s] == [
            s["cycle"] for s in samples if "a" in s and s["a"][2]
        ]
        assert [s["cycle"] for s in samples if any(s["writes"])] == [s["cycle"] for s in completed]
        evidence = []
        for address, payload, alloc, reply, delay in zip(
            (LINE, second), (PAYLOAD, other), accepted, completed, (0, wait)
        ):
            vset = (address >> 6) % SETS
            assert alloc["prefetch"] == (address >> 6, vset, 1) and alloc["enq"] == source
            pending = [s for s in samples if "a" in s and s["a"][0] == address]
            assert [s["a"] for s in pending] == [(address, source, 0)] * delay + [(address, source, 1)]
            sent = pending[-1]
            assert sent["deq"] == source
            assert sent["cycle"] == alloc["cycle"] + 1 + delay
            query_set, way = sent["victim"]
            assert query_set == vset
            for s in samples:
                if alloc["cycle"] < s["cycle"] <= reply["cycle"]:
                    assert s["keys"][source] == (address >> 6, vset)
                    saved_set, issued, saved_way, finish = s["owners"][source]
                    assert (saved_set, issued, finish) == (vset, int(s["cycle"] > sent["cycle"]),
                                                           int(s["cycle"] == reply["cycle"]))
                    if issued:
                        assert saved_way == way
            grants = [s for s in samples if "d" in s and sent["cycle"] < s["cycle"] < reply["cycle"]]
            assert [s["d"][0] for s in grants] == [source, source]
            assert grants[-1]["cycle"] + 1 == reply["cycle"]
            line = grants[0]["d"][1] | (grants[1]["d"][1] << 256)
            assert line == int.from_bytes(payload, "little")
            hints = sum(int((line >> (16 * i)) & 3 != 3) << i for i in range(32))
            assert reply["resp"] == (address >> 6, vset, 1 << way, hints, 0, 0)
            assert reply["writes"] == (1, 1) and reply["data"] == line
            _check_banks(reply, address, way, line, hints)
            assert env.icache_ecc_agent.read_resident_line(address) == payload
            evidence.append(dict(address=address, set=vset, way=way, source=source,
                                 allocated=alloc["cycle"], sent=sent["cycle"], finish=reply["cycle"]))
        assert evidence[0]["way"] != evidence[1]["way"], evidence
        case.assert_clean()
        record_property("icache_mshr_reuse", dict(config=GEOMETRY, pool="prefetch", release=release, idle=idle,
                                                   wait=wait, generations=evidence))
    finally:
        agent.set_a_ready(None)


@pytest.mark.parametrize("issued", [False, True], ids=["queued", "issued"])
@pytest.mark.funcov_tps("CCH-IC-MSHR-004", "CCH-IC-MSHR-005", "CCH-IC-MSHR-006")
def test_miss_refill_prefetch_capacity(env, issued, record_property):
    """Deduplicate a full-pool hit, then hold the next distinct key until release."""
    case = DirectedDutCase(env)
    addresses = tuple(LINE + LINE_BYTES * i for i in range(PREFETCH_MSHRS + 1))
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(build_idle_loop_program(), PARK_PC), ProgramImage(PAYLOAD * len(addresses), LINE)),
        before_release=(SetIcachePrefetch(True),),
        icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0, seed=0x6205),
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    env.step(96)
    agent = env.icache_agent
    agent.configure(hit_latency=160, miss_latency=160, miss_rate=1.0, seed=0x6205, back_to_back_rate=0.0)

    def request(address):
        start = env.current_cycle
        drive_soft_prefetch(env, (address,))
        case.wait_until(samples, lambda rows: bool(rows and rows[-1]["cycle"] > start
                                                 and rows[-1].get("prefetch", (None,))[0] == address >> 6),
                        max_cycles=32, label=f"software miss {address:#x}")
        return samples[-1]

    try:
        with stall_backend(env, cycles=96), case.capture(_sample) as samples:
            agent.set_a_ready(int(issued))
            allocations = []
            for address in addresses[:-1]:
                row = request(address)
                assert row["prefetch"] == (address >> 6, (address >> 6) % SETS, 1)
                assert set(row["occupied"]) == set(allocations)
                source, = row["allocated"]
                assert source >= FETCH_MSHRS and source not in allocations and row["enq"] == source
                allocations.append(source)
            duplicate = request(LINE)
            assert len(duplicate["occupied"]) == PREFETCH_MSHRS and "fetch" not in duplicate
            assert duplicate["owners"][allocations[0]][:2] == (VSET, int(issued))
            assert duplicate["prefetch"] == (LINE >> 6, VSET, 1)
            assert not duplicate["allocated"] and "enq" not in duplicate
            assert not any("resp" in s for s in samples)
            blocked = request(addresses[-1])
            assert blocked["prefetch"][2] == 0 and len(blocked["occupied"]) == PREFETCH_MSHRS
            env.step(4)
            agent.set_a_ready(1)
            case.wait_until(samples, lambda rows: bool(rows and rows[-1].get("resp", (None,))[0] == addresses[-1] >> 6),
                            max_cycles=420, label="overflow request accepted, issued and completed")
            env.step(3)
        release = next(s["cycle"] + 1 for s in samples if "resp" in s)
        key = (addresses[-1] >> 6, (addresses[-1] >> 6) % SETS)
        for s in samples:
            if blocked["cycle"] <= s["cycle"] < release:
                assert s["prefetch"] == (*key, 0) and len(s["occupied"]) == PREFETCH_MSHRS
                assert not s["allocated"] and "enq" not in s
        recovered = next(s for s in samples if s["cycle"] == release)
        assert recovered["prefetch"] == (*key, 1)
        assert recovered["allocated"] == (allocations[0],) and recovered["enq"] == allocations[0]
        sources = allocations + [allocations[0]]
        assert [s["enq"] for s in samples if "enq" in s] == sources
        assert [s["deq"] for s in samples if "deq" in s] == sources
        sends = [s for s in samples if s.get("a", (None, None, 0))[2]]
        assert [s["a"] for s in sends] == list(zip(addresses, sources, [1] * len(addresses)))
        assert all(s["deq"] == s["a"][1] for s in sends)
        responses = [s for s in samples if "resp" in s]
        assert [s["resp"][0] for s in responses] == [a >> 6 for a in addresses]
        for address, source, sent, reply in zip(addresses, sources, sends, responses):
            assert sent["cycle"] < reply["cycle"]
            assert reply["keys"][source] == (address >> 6, (address >> 6) % SETS)
            assert reply["resp"][4:] == (0, 0)
        assert not samples[-1]["occupied"]
        case.assert_clean()
        record_property("icache_mshr_capacity", dict(config=GEOMETRY, issued=issued, duplicate=duplicate["cycle"],
                                                       blocked=blocked["cycle"], release=release,
                                                       sources=sources, completed=responses[-1]["cycle"]))
    finally:
        agent.set_a_ready(None)


@pytest.mark.parametrize("queued", [False, True], ids=["issued-prefetch", "queued-prefetch"])
@pytest.mark.funcov_tps("CCH-IC-MSHR-003")
def test_miss_refill_fetch_reuses_prefetch(env, queued, record_property):
    case = DirectedDutCase(env)
    pc = CACHEABLE_BASE + 6 * LINE_BYTES
    gate = pc - 6 * LINE_BYTES
    case.initialize(make_pfen_init_config(env, pc, seed=0x6203, latency=8, enabled=True, lead_lines=6))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    agent = env.icache_agent
    with stall_backend(env, cycles=32):
        for lead in range(gate, pc, LINE_BYTES):
            drive_soft_prefetch(env, (lead,))
            env.icache_ecc_agent.wait_resident(lead, max_cycles=512)
    agent.configure(hit_latency=112, miss_latency=112, miss_rate=1.0, seed=0x6203, back_to_back_rate=0.0)

    def sample(cycle, active_env):
        row = _sample(cycle, active_env)
        row["pf_flush"] = sample_prefetchpipe_flow(cycle, active_env)["flush"]
        return row

    try:
        if queued:
            agent.set_a_ready(0)
        with case.capture(sample) as samples:
            redirect_from_live_cfi(env, gate, "mshr-prefetch-before-demand", source_pc=PARK_PC)
            case.wait_until(samples, lambda rows: bool(rows and rows[-1]["pf_flush"]),
                            max_cycles=96, label="redirect to resident lead-in")
            start = len(samples)
            drive_soft_prefetch(env, (pc,))
            SetIcachePrefetch(False).run(env)
            case.wait_until(samples, lambda rows: bool(rows and rows[-1].get("fetch", (None,))[0] == pc >> 6),
                            max_cycles=128, label="demand miss on prefetch key")
            duplicate = samples[-1]
            assert duplicate["fetch"] == (pc >> 6, (pc >> 6) % SETS, 1)
            assert "prefetch" not in duplicate
            assert not duplicate["allocated"] and "enq" not in duplicate
            source, = [i for i, key in duplicate["keys"].items()
                       if key == (pc >> 6, (pc >> 6) % SETS)]
            assert source >= FETCH_MSHRS
            owners = duplicate["occupied"]
            assert sum(i < FETCH_MSHRS for i in owners) < FETCH_MSHRS
            assert sum(i >= FETCH_MSHRS for i in owners) < PREFETCH_MSHRS
            accepted, = [row for row in samples[start:] if row.get("prefetch", (None,))[0] == pc >> 6
                         and row["prefetch"][2]]
            assert accepted["allocated"] == (source,) and accepted["enq"] == source
            assert accepted["cycle"] < duplicate["cycle"]
            assert sum(row.get("a") == (pc, source, 1) for row in samples[: -1]) == int(not queued)
            if queued:
                assert duplicate["a"] == (pc, source, 0)
                agent.set_a_ready(1)
            case.wait_until(samples, lambda rows: bool(rows and rows[-1].get("resp", (None,))[0] == pc >> 6),
                            max_cycles=128, label="original prefetch completes")
            finish = samples[-1]["cycle"]
            env.step(4)
        sent, = [row["cycle"] for row in samples if row.get("a") == (pc, source, 1)]
        assert [row["cycle"] for row in samples if row.get("deq") == source] == [sent]
        assert [row["cycle"] for row in samples if row.get("resp", (None,))[0] == pc >> 6] == [finish]
        assert all(row.get("keys", {}).get(source) == (pc >> 6, (pc >> 6) % SETS)
                   for row in samples if accepted["cycle"] < row["cycle"] <= finish)
        assert all(row["keys"].get(source) != (pc >> 6, (pc >> 6) % SETS)
                   for row in samples if row["cycle"] > finish)
        assert env.icache_ecc_agent.read_resident_line(pc) == env.memory.read_block(pc, LINE_BYTES)
        case.assert_clean()
        record_property("icache_mshr_dedup", dict(config=GEOMETRY, source=source, queued=queued, accepted=accepted["cycle"],
                                                   demand=duplicate["cycle"], sent=sent, finish=finish))
    finally:
        agent.set_a_ready(None)


@pytest.mark.parametrize("queued", [False, True], ids=["issued-fetch", "queued-fetch"])
@pytest.mark.funcov_tps("CCH-IC-MSHR-006")
def test_miss_refill_prefetch_reuses_fetch(env, queued, record_property):
    case = DirectedDutCase(env)
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(build_idle_loop_program(), PARK_PC),
                ProgramImage(build_idle_loop_program(), LINE)),
        before_release=(SetIcachePrefetch(False),),
        icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0, seed=0x6206),
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    env.step(24)
    agent = env.icache_agent
    agent.configure(hit_latency=112, miss_latency=112, miss_rate=1.0, seed=0x6206, back_to_back_rate=0.0)
    try:
        if queued:
            agent.set_a_ready(0)
        with case.capture(_sample) as samples:
            redirect_from_live_cfi(env, LINE, "mshr-demand-before-prefetch", source_pc=PARK_PC)
            case.wait_until(samples, lambda rows: bool(rows and rows[-1].get("a", (None,))[0] == LINE),
                            max_cycles=128, label="target demand acquire")
            a = samples[-1]["a"]
            source = a[1]
            assert source < FETCH_MSHRS and a == (LINE, source, int(not queued))
            original, = [s for s in samples if s["allocated"]]
            assert original["allocated"] == (source,) and original["fetch"] == (LINE >> 6, VSET, 1)
            SetIcachePrefetch(True).run(env)
            env.step(4)
            drive_soft_prefetch(env, (LINE,))
            case.wait_until(samples, lambda rows: bool(rows and rows[-1].get("prefetch", (None,))[0] == LINE >> 6),
                            max_cycles=96, label="prefetch on pending demand key")
            duplicate = samples[-1]
            assert duplicate["prefetch"] == (LINE >> 6, VSET, 1)
            assert "fetch" not in duplicate
            assert duplicate["owners"] == {source: (VSET, int(not queued),
                                                     duplicate["owners"][source][2], 0)}
            assert not duplicate["allocated"] and "enq" not in duplicate
            assert source in duplicate["keys"] and duplicate["keys"][source] == (LINE >> 6, VSET)
            SetIcachePrefetch(False).run(env)
            if queued:
                agent.set_a_ready(1)
            case.wait_until(samples, lambda rows: bool(rows and rows[-1].get("resp", (None,))[0] == LINE >> 6),
                            max_cycles=160, label="original fetch completes")
            finish = samples[-1]["cycle"]
            env.step(2)
        sent, = [row["cycle"] for row in samples if row.get("a") == (LINE, source, 1)]
        assert (sent > duplicate["cycle"]) == queued
        assert all(row.get("keys", {}).get(source) == (LINE >> 6, VSET)
                   for row in samples if original["cycle"] < row["cycle"] <= finish)
        assert all(row["keys"].get(source) != (LINE >> 6, VSET) for row in samples if row["cycle"] > finish)
        assert [row["cycle"] for row in samples if row.get("resp", (None,))[0] == LINE >> 6] == [finish]
        case.assert_clean()
        record_property("icache_mshr_dedup_fetch", dict(config=GEOMETRY, source=source, queued=queued,
                                                         accepted=original["cycle"], prefetch=duplicate["cycle"],
                                                         sent=sent, finish=finish))
    finally:
        agent.set_a_ready(None)


@pytest.mark.parametrize("wait", [0, 3], ids=["earliest-a", "held-a"])
@pytest.mark.funcov_tps("CCH-IC-MSHR-028", "CCH-IC-MSHR-029")
def test_miss_refill_fetch_slot_reuse(env, wait, record_property):
    """Cross a page boundary so adjacent cold lines cannot issue as one pair."""
    case = DirectedDutCase(env)
    first = LINE + 4096 - LINE_BYTES
    second = first + LINE_BYTES
    park = first - SET_STRIDE
    background = (second - 2 * SET_STRIDE, second - 3 * SET_STRIDE)
    a_data = b"\x13\x00\x00\x00" + PAYLOAD[4:]
    b_data = PAYLOAD[:4] + PAYLOAD[34:] + PAYLOAD[4:34]
    case.initialize(make_program_init_config(
        env.config, reset_vector=park,
        images=(ProgramImage(build_idle_loop_program(), park), ProgramImage(a_data + b_data, first),
                *(ProgramImage(PAYLOAD, pc) for pc in background)),
        before_release=(SetIcachePrefetch(True),),
        icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0, seed=0x6230),
    ))
    env.icache_ecc_agent.wait_resident(park)
    with stall_backend(env, cycles=96):
        for pc in background:
            drive_soft_prefetch(env, (pc,))
            env.icache_ecc_agent.wait_resident(pc, max_cycles=128)
        SetIcachePrefetch(False).run(env)
        env.step(8)
    agent = env.icache_agent
    agent.configure(hit_latency=48, miss_latency=48, miss_rate=1.0, seed=0x6230, back_to_back_rate=0.0)

    def sample(cycle, active_env):
        return _sample(cycle, active_env, target_addresses=(first, second))

    try:
        with case.capture(sample) as samples:
            redirect_from_live_cfi(env, first, "mshr-sequential-fetch-reuse", source_pc=park)
            case.wait_until(samples, lambda rows: rows and rows[-1].get("resp", (None,))[0] == first >> 6,
                            max_cycles=144, label="first cold line finishes")
            if wait:
                agent.set_a_ready(0)
                case.wait_until(samples, lambda rows: rows and rows[-1].get("a", (None,))[0] == second,
                                max_cycles=24, label="next line waits on A")
                env.step(wait - 1)
                agent.set_a_ready(1)
            case.wait_until(samples, lambda rows: rows and rows[-1].get("resp", (None,))[0] == second >> 6,
                            max_cycles=144, label="next line finishes")
            env.step(1)
        replies = [s for s in samples if "resp" in s]
        assert [s["resp"][0] for s in replies] == [first >> 6, second >> 6]
        evidence = []
        for address, payload, reply, delay in zip((first, second), (a_data, b_data), replies, (0, wait)):
            allocation, = [s for s in samples if s["allocated"] and s.get("fetch", (None,))[0] == address >> 6]
            source, = allocation["allocated"]
            assert source < FETCH_MSHRS
            vset = (address // LINE_BYTES) % SETS
            assert allocation["fetch"] == (address >> 6, vset, 1) and "enq" not in allocation
            acquisitions = [s for s in samples if s.get("a", (None,))[0] == address]
            assert [s["a"] for s in acquisitions] == [(address, source, 0)] * delay + [(address, source, 1)]
            sent = acquisitions[-1]
            assert sent["cycle"] == allocation["cycle"] + 1 + delay
            query_set, way = sent["victim"]
            assert query_set == vset
            for s in samples:
                if allocation["cycle"] < s["cycle"] <= reply["cycle"]:
                    assert s["keys"][source] == (address >> 6, vset)
                    owner_set, issued, saved_way, finish = s["owners"][source]
                    assert (owner_set, issued, finish) == (vset, int(s["cycle"] > sent["cycle"]),
                                                           int(s["cycle"] == reply["cycle"]))
                    if issued:
                        assert saved_way == way
            grants = [s for s in samples if "d" in s and sent["cycle"] < s["cycle"] < reply["cycle"]]
            assert [s["d"][0] for s in grants] == [source, source]
            assert grants[-1]["cycle"] + 1 == reply["cycle"]
            line = grants[0]["d"][1] | (grants[1]["d"][1] << 256)
            assert line == int.from_bytes(payload, "little")
            hints = sum(int((line >> (16 * i)) & 3 != 3) << i for i in range(32))
            assert reply["resp"] == (address >> 6, vset, 1 << way, hints, 0, 0)
            assert reply["data"] == line
            _check_banks(reply, address, way, line, hints)
            evidence.append(dict(address=address, source=source, set=vset, way=way,
                                 alloc=allocation["cycle"], sent=sent["cycle"], finish=reply["cycle"]))
        one, two = evidence
        assert one["source"] == two["source"] and one["way"] != two["way"], evidence
        release = one["finish"] + 1
        assert two["alloc"] - release == 1, evidence
        assert all(one["source"] in s["ready"] for s in samples if release <= s["cycle"] <= two["alloc"])
        assert [s["cycle"] for s in samples if "victim" in s] == [one["sent"], two["sent"]]
        assert [s["cycle"] for s in samples if any(s["writes"])] == [one["finish"], two["finish"]]
        case.assert_clean()
        record_property("icache_mshr_fetch_reuse", dict(config=GEOMETRY, release=release, idle=1, wait=wait,
                                                         generations=evidence))
    finally:
        agent.set_a_ready(None)


@pytest.mark.parametrize("relation", [
    pytest.param("same-key", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-007")),
    pytest.param("same-set", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-010")),
    pytest.param("different-sets", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-010")),
    pytest.param("same-key-reuse", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-009")),
    pytest.param("fetch-reuse", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-014")),
    pytest.param("prefetch-reuse", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-016")),
    pytest.param("two-reuses", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-018")),
])
def test_miss_refill_same_cycle_new(env, relation, record_property):
    """Time a software prefetch against the demand after a one-line gate."""
    case = DirectedDutCase(env)
    gate = LINE + 4096 - LINE_BYTES
    warm_lines = 3
    fetch_pc = gate + (1 + warm_lines) * LINE_BYTES
    same_key = relation in ("same-key", "same-key-reuse")
    prefetch_pc = fetch_pc if same_key else fetch_pc + SET_STRIDE
    if relation == "different-sets":
        prefetch_pc += LINE_BYTES
    response_blocks = {fetch_pc >> 6, prefetch_pc >> 6}
    reused_addresses = {
        "same-key-reuse": (fetch_pc,),
        "fetch-reuse": (fetch_pc,),
        "prefetch-reuse": (prefetch_pc,),
        "two-reuses": (fetch_pc, prefetch_pc),
    }.get(relation, ())
    gate_payload = b"\x13\x00\x00\x00" * 16
    images = [
        ProgramImage(build_idle_loop_program(), PARK_PC),
        ProgramImage(gate_payload * (1 + warm_lines) + PAYLOAD, gate),
    ]
    if not same_key:
        images.append(ProgramImage(PAYLOAD[32:] + PAYLOAD[:32], prefetch_pc))
    quiet_fdip = relation in ("fetch-reuse", "two-reuses")
    guard_start = fetch_pc + LINE_BYTES
    guard_count = 28 if quiet_fdip else 0
    if guard_count:
        images.append(ProgramImage(gate_payload * guard_count, guard_start))
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC, images=tuple(images),
        before_release=(SetIcachePrefetch(True),),
        icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0, seed=0x6207),
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    with stall_backend(env, cycles=96):
        for address in range(gate + LINE_BYTES, fetch_pc, LINE_BYTES):
            drive_soft_prefetch(env, (address,))
            env.icache_ecc_agent.wait_resident(address, max_cycles=128)
        for line in range(guard_count):
            address = guard_start + line * LINE_BYTES
            drive_soft_prefetch(env, (address,))
            env.icache_ecc_agent.wait_resident(address, max_cycles=128)
        SetIcachePrefetch(False).run(env)
        env.step(8)
    agent = env.icache_agent
    agent.configure(hit_latency=160, miss_latency=160, miss_rate=1.0, seed=0x6207, back_to_back_rate=0.0)

    def sample(cycle, active_env):
        row = _sample(cycle, active_env, target_addresses=(gate, fetch_pc, prefetch_pc))
        row["pf_enable"] = _icache_probe(active_env, "prefetcher.io_csrPfEnable")
        row["sw"] = 0
        if _icache_probe(active_env, "prefetcher.s1_valid"):
            if _icache_probe(active_env, "prefetcher.s1_req_0_source_value"):
                row["sw"] = _icache_probe(active_env, "prefetcher.s1_req_0_startVAddr_addr")
        return row

    with case.capture(sample) as samples:
        redirect_from_live_cfi(env, gate, "mshr-gate-before-same-cycle-misses", source_pc=PARK_PC)
        case.wait_until(samples, lambda rows: any(p.addr == gate for p in agent.pending),
                        max_cycles=96, label="demand gate sent")
        gate_pending = next(p for p in agent.pending if p.addr == gate)
        for address in reused_addresses:
            SetIcachePrefetch(True).run(env)
            env.step(4)
            drive_soft_prefetch(env, (address,))
            case.wait_until(samples, lambda rows: any(p.addr == address for p in agent.pending),
                            max_cycles=64, label=f"first L2 issue for {address:#x}")
            original = next(p for p in agent.pending if p.addr == address)
            original.ready_cycle += 224
            SetIcachePrefetch(False).run(env)
            env.step(8)
        drive_at = gate_pending.ready_cycle - 4
        env.step(drive_at - env.current_cycle - 4)
        SetIcachePrefetch(True).run(env)
        env.step(4)
        drive_soft_prefetch(env, (prefetch_pc,))
        env.step(10)
        SetIcachePrefetch(False).run(env)
        case.wait_until(samples, lambda rows: any(s.get("fetch", (None,))[0] == fetch_pc >> 6 for s in rows),
                        max_cycles=64, label="demand after the gate")
        if quiet_fdip:
            assert any(s.get("fetch", (None,))[0] == fetch_pc >> 6
                       and s.get("prefetch", (None,))[0] == prefetch_pc >> 6 for s in samples), [
                (s["cycle"] - drive_at, s["sw"], s.get("fetch"), s.get("prefetch"), s["allocated"])
                for s in samples if drive_at - 8 <= s["cycle"] <= drive_at + 30
            ]
        env.step(28)
        if relation == "fetch-reuse":
            # Complete the new software prefetch before the demand reaches
            # its self-loop and can trigger a backend redirect.
            case.wait_until(samples, lambda _: any(p.addr == prefetch_pc for p in agent.pending),
                            max_cycles=40, label="new prefetch A issued after fetch reuse")
            new_prefetch = next(p for p in agent.pending if p.addr == prefetch_pc)
            assert all(p.beat_idx == 0 for p in agent.pending)
            agent.pending.remove(new_prefetch)
            agent.pending.appendleft(new_prefetch)
            new_prefetch.ready_cycle = env.current_cycle
        for pending in agent.pending:
            if pending.addr in reused_addresses:
                pending.ready_cycle = env.current_cycle
        agent.configure(hit_latency=8, miss_latency=8, miss_rate=1.0,
                        seed=0x6207, back_to_back_rate=0.0)
        case.wait_until(samples, lambda rows: response_blocks <= {
            s["resp"][0] for s in rows if "resp" in s
        }, max_cycles=260, label="both target transactions complete")
        env.step(2)

    matched = [s for s in samples if s.get("fetch", (None,))[0] == fetch_pc >> 6
               and s.get("prefetch", (None,))[0] == prefetch_pc >> 6]
    assert len(matched) == 1, "\n".join(
        [f"software drive {drive_at} gate first D {gate_pending.ready_cycle}"]
        + [f"+{s['cycle'] - drive_at} enable={s['pf_enable']} sw={s['sw']:#x} "
           f"fetch={s.get('fetch')} prefetch={s.get('prefetch')} alloc={s['allocated']} "
           f"refill={s.get('resp', (None,))[0]}"
           for s in samples if drive_at - 12 <= s["cycle"] <= drive_at + 32
           and (s["sw"] or "fetch" in s or "prefetch" in s or "resp" in s)]
    )
    row = matched[0]
    fetch_key = (fetch_pc >> 6, (fetch_pc // LINE_BYTES) % SETS)
    prefetch_key = (prefetch_pc >> 6, (prefetch_pc // LINE_BYTES) % SETS)
    assert row["fetch"] == (*fetch_key, 1) and row["prefetch"] == (*prefetch_key, 1)
    assert bool(fetch_key in row["keys"].values()) == (fetch_pc in reused_addresses)
    assert bool(prefetch_key in row["keys"].values()) == (prefetch_pc in reused_addresses)
    assert sum(index < FETCH_MSHRS for index in row["ready"]) > 0
    assert sum(index >= FETCH_MSHRS for index in row["ready"]) > 0
    next_cycle = next(s for s in samples if s["cycle"] == row["cycle"] + 1)
    expected = {}
    for address, key in dict(((fetch_pc, fetch_key), (prefetch_pc, prefetch_key))).items():
        source, = [i for i, active_key in next_cycle["keys"].items() if active_key == key]
        if address in reused_addresses:
            assert row["keys"][source] == key and source not in row["allocated"]
            assert row["owners"][source][1] == 1
            assert next_cycle["owners"][source] == row["owners"][source]
        else:
            assert source in row["allocated"]
            assert (source < FETCH_MSHRS) == (address == fetch_pc)
        expected[address] = source
    assert set(row["allocated"]) == {i for pc, i in expected.items() if pc not in reused_addresses}
    assert row.get("enq") == (expected[prefetch_pc] if not same_key and prefetch_pc not in reused_addresses else None)
    sends = [s for s in samples if "a" in s and s["a"][2] and s["a"][0] in (fetch_pc, prefetch_pc)]
    assert len(sends) == len(expected)
    assert {s["a"][0]: s["a"][1] for s in sends} == expected
    evidence = []
    for sent in sends:
        address, source, _ = sent["a"]
        vset = (address // LINE_BYTES) % SETS
        complete, = [s for s in samples if s.get("resp", (None,))[0] == address >> 6]
        assert (sent["cycle"] < row["cycle"]) == (address in reused_addresses)
        assert row["cycle"] < complete["cycle"]
        assert sent["victim"][0] == vset
        way = sent["victim"][1]
        assert complete["resp"][:3] == (address >> 6, vset, 1 << way)
        assert not any(complete["resp"][4:])
        assert complete["owners"][source] == (vset, 1, way, 1)
        after = next(s for s in samples if s["cycle"] == complete["cycle"] + 1)
        assert source in after["ready"] and source not in after["keys"]
        d_rows = [s for s in samples if "d" in s and s["d"][0] == source
                  and sent["cycle"] < s["cycle"] < complete["cycle"]]
        assert len(d_rows) == 2 and d_rows[-1]["cycle"] + 1 == complete["cycle"]
        returned = d_rows[0]["d"][1] | (d_rows[1]["d"][1] << 256)
        assert complete["data"] == returned == int.from_bytes(env.memory.read_block(address, LINE_BYTES), "little")
        if source >= FETCH_MSHRS:
            assert [s["cycle"] for s in samples if s.get("deq") == source
                    and sent["cycle"] <= s["cycle"] <= complete["cycle"]] == [sent["cycle"]]
        evidence.append(dict(address=address, source=source, send=sent["cycle"],
                             beats=[s["cycle"] for s in d_rows], response=complete["cycle"], release=after["cycle"]))
    case.assert_clean()
    record_property("icache_mshr_same_cycle", dict(relation=relation, cycle=row["cycle"], transactions=evidence))


@pytest.mark.funcov_closure_pending
@pytest.mark.parametrize("reuse_fetch", [False, True], ids=["fetch-new", "fetch-reuse"])
@pytest.mark.parametrize("same_set", [True, False], ids=["same-set", "different-sets"])
def test_miss_refill_dual_prefetch_full(env, reuse_fetch, same_set, record_property):
    """Hold all prefetch MSHRs while the two ingress ports present different keys."""
    case = DirectedDutCase(env)
    gate = LINE + 4096 - LINE_BYTES
    chase = tuple(gate + i * LINE_BYTES for i in range(1, 4))
    fetch_pc = chase[-1] + LINE_BYTES
    prefetch_pc = fetch_pc + SET_STRIDE + (0 if same_set else LINE_BYTES)
    fetch_key = (fetch_pc >> 6, (fetch_pc >> 6) % SETS)
    prefetch_key = (prefetch_pc >> 6, (prefetch_pc >> 6) % SETS)
    followers = tuple(fetch_pc + i * LINE_BYTES for i in range(1, 29))
    # Adjacent cold lines on the fetch page permit paired software prefetches.
    fill_start = followers[-1] + LINE_BYTES
    fill_count = PREFETCH_MSHRS - int(reuse_fetch)
    fill_pc = tuple(fill_start + i * LINE_BYTES for i in range(fill_count))
    if reuse_fetch:
        fill_pc += (fetch_pc,)
    fill_keys = {(pc >> 6, (pc >> 6) % SETS) for pc in fill_pc}
    prefetch_sources = tuple(range(FETCH_MSHRS, FETCH_MSHRS + PREFETCH_MSHRS))
    nop_line = b"\x13\x00\x00\x00" * (LINE_BYTES // 4)
    images = (
        ProgramImage(build_idle_loop_program(), PARK_PC),
        ProgramImage(nop_line * (1 + len(chase)) + PAYLOAD + nop_line * len(followers), gate),
        ProgramImage(PAYLOAD[32:] + PAYLOAD[:32], prefetch_pc),
        *(ProgramImage(PAYLOAD, pc) for pc in fill_pc if pc != fetch_pc),
    )
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC, images=images,
        before_release=(SetIcachePrefetch(True),),
        icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0,
                              seed=0x6211, back_to_back_rate=0.0),
    ))
    agent = env.icache_agent
    env.icache_ecc_agent.wait_resident(PARK_PC)

    # DefaultConfig has an eight-entry circular PrefetchQueue with one reserved slot.
    queue_depth = 8

    def pq_read(name):
        path = "Frontend_top.Frontend.inner_ftq.prefetchQueue." + name
        return read_dut_signal(env, (path, f"TOP.{path}"), required=True)

    def queue_pointer(name):
        return queue_depth * pq_read(name + "Ptr_flag") + pq_read(name + "Ptr_value")

    def queue_available():
        occupied = (queue_pointer("enq") - queue_pointer("deq")) % (2 * queue_depth)
        return queue_depth - 1 - occupied

    def sample(cycle, active_env):
        row = _sample(cycle, active_env, target_addresses=(gate, fetch_pc, prefetch_pc))

        row["pq_ptrs"] = tuple(pq_read(name) for name in (
            "enqPtr_flag", "enqPtr_value", "deqPtr_flag", "deqPtr_value",
        ))
        row["pq_deq"] = tuple(pq_read(name) for name in (
            "io_deq_valid", "io_deq_ready", "io_deq_bits_req_0_source_value",
            "io_deq_bits_req_0_startVAddr_addr", "io_deq_bits_req_1_source_value",
            "io_deq_bits_req_1_startVAddr_addr",
        ))
        row["pf_state"] = tuple(_icache_probe(active_env, "prefetcher." + name) for name in (
            "s1_state", "s1_valid", "s1_req_0_source_value", "s1_req_0_startVAddr_addr",
            "s2_valid", "s2_ready", "s1_ready", "s2_miss_0", "s2_miss_1",
        ))
        row["way"] = tuple(_icache_probe(active_env, "wayLookup." + name) for name in (
            "numValidEntries", "io_write_ready",
        ))
        row["live_prefetch"] = tuple(i for i in prefetch_sources
                                     if _icache_probe(active_env, f"missUnit.allMshr_{i}.io_info_valid"))
        return row

    def enqueue_software(addresses):
        for start in range(0, len(addresses), 2):
            batch = addresses[start:start + 2]
            case.wait_until(samples, lambda _: queue_available() >= len(batch),
                            max_cycles=96, label="software prefetch queue space")
            before = queue_pointer("enq")
            drive_soft_prefetch(env, batch)
            # The next cycle exposes the enqueue pointer update after the valid pulse.
            env.step(1)
            accepted = (queue_pointer("enq") - before) % (2 * queue_depth)
            assert accepted == len(batch), {"batch": batch, "accepted": accepted, "last_samples": samples[-4:]}

    with case.capture(sample) as samples:
        with stall_backend(env, cycles=96):
            for address in (*chase, *followers):
                drive_soft_prefetch(env, (address,))
                env.icache_ecc_agent.wait_resident(address, max_cycles=128)
            SetIcachePrefetch(False).run(env)
            env.step(8)
        agent.configure(hit_latency=500, miss_latency=500, miss_rate=1.0,
                        seed=0x6211, back_to_back_rate=0.0)
        redirect_from_live_cfi(env, gate, "dual-ingress-while-prefetch-pool-full", source_pc=PARK_PC)
        case.wait_until(samples, lambda _: any(p.addr == gate for p in agent.pending),
                        max_cycles=96, label="demand gate sent before prefetch pool fill")
        gate_pending = next(p for p in agent.pending if p.addr == gate)
        # A backend redirect invalidates old prefetch MSHRs even when their A
        # requests remain outstanding. Populate the pool on the new path.
        SetIcachePrefetch(True).run(env)
        env.step(4)
        # Pipeline the fill requests before the gated demand stalls WayLookup.
        # Queue the target last so the tenth fill enters before the overflow request.
        enqueue_software(fill_pc + (prefetch_pc,))
        case.wait_until(samples, lambda _: set(fill_pc) <= {p.addr for p in agent.pending},
                        max_cycles=96, label="all prefetch fill requests issued")
        release_pending = next(p for p in agent.pending if p.addr == fill_pc[0])
        assert all(p.beat_idx == 0 for p in agent.pending)
        case.wait_until(samples, lambda rows: rows[-1].get("prefetch") == (*prefetch_key, 0),
                        max_cycles=64, label="target prefetch blocked by the full pool")
        blocked = samples[-1]
        assert blocked["live_prefetch"] == prefetch_sources
        assert {blocked["keys"][i] for i in prefetch_sources} == fill_keys
        # Keep the new prefetch waiting while the gate response enables the demand path.
        agent.pending.remove(gate_pending)
        agent.pending.appendleft(gate_pending)
        gate_pending.ready_cycle = env.current_cycle
        case.wait_until(samples, lambda rows: rows[-1].get("fetch", ())[:2] == fetch_key
                        and rows[-1].get("prefetch", ())[:2] == prefetch_key,
                        max_cycles=24, label="both target ingress requests with a full prefetch pool")
        arrival = samples[-1]
        env.step(4)
        agent.pending.remove(release_pending)
        agent.pending.appendleft(release_pending)
        release_pending.ready_cycle = env.current_cycle
        case.wait_until(samples, lambda rows: rows[-1].get("prefetch") == (*prefetch_key, 1),
                        max_cycles=12, label="prefetch target accepted on pool recovery")
        recovered = samples[-1]
        SetIcachePrefetch(False).run(env)
        case.wait_until(samples, lambda _: any(p.addr == prefetch_pc for p in agent.pending),
                        max_cycles=40, label="new prefetch A issued after pool recovery")
        prefetch_pending = next(p for p in agent.pending if p.addr == prefetch_pc)
        fetch_pending = next(p for p in agent.pending if p.addr == fetch_pc)
        assert all(p.beat_idx == 0 for p in agent.pending)
        agent.pending.remove(fetch_pending)
        agent.pending.remove(prefetch_pending)
        agent.pending.appendleft(fetch_pending)
        agent.pending.appendleft(prefetch_pending)
        for p in agent.pending:
            p.ready_cycle = min(p.ready_cycle, env.current_cycle)
        agent.configure(hit_latency=8, miss_latency=8, miss_rate=1.0,
                        seed=0x6211, back_to_back_rate=0.0)
        target_blocks = {fetch_key[0], prefetch_key[0]}
        case.wait_until(samples, lambda rows: target_blocks <= {s["resp"][0] for s in rows if "resp" in s},
                        max_cycles=96, label="both target lines complete")
        env.step(1)

    cycle = arrival["cycle"]
    assert arrival["fetch"] == (*fetch_key, 1) and arrival["prefetch"] == (*prefetch_key, 0)
    assert arrival["live_prefetch"] == prefetch_sources
    assert {arrival["keys"][i] for i in prefetch_sources} == fill_keys
    assert arrival["ready"] and all(i < FETCH_MSHRS for i in arrival["ready"])
    assert "resp" not in arrival and "enq" not in arrival and prefetch_key not in arrival["keys"].values()
    original = [i for i, key in arrival["keys"].items() if key == fetch_key]
    if reuse_fetch:
        source_fetch, = original
        assert source_fetch >= FETCH_MSHRS and arrival["owners"][source_fetch][1] == 1
        assert not arrival["allocated"]
    else:
        assert not original
        source_fetch, = arrival["allocated"]
        assert source_fetch < FETCH_MSHRS
    for row in samples:
        if cycle <= row["cycle"] < recovered["cycle"]:
            assert row["prefetch"] == (*prefetch_key, 0) and "enq" not in row
            assert all(i < FETCH_MSHRS for i in row["ready"])
        if cycle < row["cycle"] <= recovered["cycle"]:
            assert row["keys"][source_fetch] == fetch_key
    source_prefetch, = recovered["allocated"]
    assert source_prefetch == release_pending.source == recovered["enq"] and source_prefetch >= FETCH_MSHRS
    release, = [r["cycle"] for r in samples if r.get("resp", (None,))[0] == fill_pc[0] >> 6]
    assert release + 1 == recovered["cycle"]
    transactions = []
    for address, key, source in ((fetch_pc, fetch_key, source_fetch), (prefetch_pc, prefetch_key, source_prefetch)):
        sent, = [r for r in samples if r.get("a") == (address, source, 1)]
        returned, = [r for r in samples if r.get("resp", (None,))[0] == key[0]]
        assert [r["a"][1] for r in samples if r.get("a", (None, None, 0))[2] and r["a"][0] == address] == [source]
        assert returned["keys"][source] == key and not any(returned["resp"][4:])
        assert returned["owners"][source][3] == 1
        after = next(r for r in samples if r["cycle"] == returned["cycle"] + 1)
        assert source in after["ready"] and source not in after["keys"]
        grants = [r for r in samples if r.get("d", (None,))[0] == source
                  and sent["cycle"] < r["cycle"] < returned["cycle"]]
        assert len(grants) == 2 and grants[-1]["cycle"] + 1 == returned["cycle"]
        assert returned["data"] == grants[0]["d"][1] | (grants[1]["d"][1] << 256)
        assert returned["data"] == int.from_bytes(env.memory.read_block(address, LINE_BYTES), "little")
        if source >= FETCH_MSHRS:
            assert [r["cycle"] for r in samples if r.get("deq") == source
                    and sent["cycle"] <= r["cycle"] <= returned["cycle"]] == [sent["cycle"]]
        transactions.append(dict(key=key, source=source, send=sent["cycle"],
                                 grants=[r["cycle"] for r in grants], complete=returned["cycle"]))
    assert (transactions[0]["send"] < cycle) == reuse_fetch
    case.assert_clean()
    record_property("icache_mshr_dual_prefetch_full",
                    dict(config=GEOMETRY, cycle=cycle, ready=arrival["ready"], blocked=blocked["cycle"],
                         live_prefetch=arrival["live_prefetch"], fill_keys=sorted(fill_keys), release=release,
                         recovered=recovered["cycle"], prefetch_full=True, fetch_reused=reuse_fetch,
                         transactions=transactions))
