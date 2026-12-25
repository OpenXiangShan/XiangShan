"""Issue-time victim ownership and a clean, replayable two-beat refill."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from tests.py.icache.directed_dut.support import (
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    _icache_probe,
    build_idle_loop_program,
    drive_soft_prefetch,
    make_program_init_config,
    redirect_from_live_cfi,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

_ORDINALS = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _ORDINALS < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")

# Kunminghu-v3 DefaultConfig.
_SETS = 256
_WAYS = 4
_FETCH_MSHRS = 4
_PREFETCH_MSHRS = 10
_META_BANKS = 2
_DATA_BANKS = 8


def _sample(cycle, env, target, port):
    def read(signal, *, wide=False):
        return _icache_probe(env, "missUnit." + signal, wide=wide)

    row = {"cycle": cycle, "owners": {}}
    block = target // LINE_BYTES
    for source in range(_FETCH_MSHRS + _PREFETCH_MSHRS):
        prefix = f"allMshr_{source}."
        if read(prefix + "valid") and read(prefix + "blkPAddr") == block:
            row["owners"][source] = tuple(
                read(prefix + field) for field in ("issue", "vSetIdx", "way", "io_finish")
            )
        if read(prefix + "io_req_ready") and read(prefix + "io_req_valid"):
            row.setdefault("allocations", []).append(source)

    req = f"io_{port}Req_"
    if read(req + "valid") and read(req + "ready"):
        row["request"] = (read(req + "bits_blkPAddr"), read(req + "bits_vSetIdx"))
    if read("io_memAcquire_valid"):
        row["a"] = tuple(read("io_memAcquire_" + field) for field in ("bits_address", "bits_source", "ready"))
    if read("io_victim_req_valid"):
        row["victim"] = (read("io_victim_req_bits_vSetIdx"), read("io_victim_resp_way"))
    if read("io_memGrant_valid"):
        row["d"] = (
            read("io_memGrant_bits_source"),
            read("io_memGrant_bits_denied"),
            read("io_memGrant_bits_corrupt"),
            read("io_memGrant_bits_data", wide=True),
        )
    if read("io_resp_valid"):
        row["response"] = tuple(read("io_resp_bits_" + key) for key in (
            "blkPAddr", "vSetIdx", "waymask", "maybeRvcMap", "denied", "corrupt",
        ))
        row["line"] = read("io_resp_bits_data", wide=True).to_bytes(LINE_BYTES, "little")
    row["writes"] = (read("io_metaWrite_req_valid"), read("io_dataWrite_req_valid"))
    if any(row["writes"]):
        row["meta"] = tuple(read("io_metaWrite_req_bits_" + name) for name in (
            "vSetIdx", "waymask", "entry_meta_phyTag", "entry_meta_maybeRvcMap",
        ))
        row["data"] = tuple(read("io_dataWrite_req_bits_" + name) for name in ("vSetIdx", "waymask"))
        row["banks"] = _bank_writes(env)
    if port == "prefetch":
        row["touches"] = []
        for lane in ("0_0", "0_1", "1_0", "1_1"):
            prefix = f"replacer.io_touch_req_{lane}_"
            if _icache_probe(env, prefix + "valid"):
                row["touches"].append(tuple(
                    _icache_probe(env, prefix + field) for field in ("bits_vSetIdx", "bits_way")
                ))
    return row


def _bank_writes(env):
    writes = {}
    for array, count, fields in (
        ("metaArray", _META_BANKS, ("entry_meta_phyTag", "entry_meta_maybeRvcMap")),
        ("dataArray", _DATA_BANKS, ("entry_data",)),
    ):
        for bank in range(count):
            prefix = f"{array}.banks_{bank}.io_write_req_"
            if _icache_probe(env, prefix + "valid"):
                writes[array, bank] = tuple(
                    _icache_probe(env, prefix + "bits_" + field, wide=True)
                    for field in ("setIdx", "waymask", *fields)
                )
    return writes


def _check_refill(rows, target, payload, port, park_way, gap):
    block = target // LINE_BYTES
    vset = block % _SETS
    allocate, = [row for row in rows if row.get("request") == (block, vset)]
    source, = allocate["allocations"]
    assert not allocate["owners"], allocate
    assert (source < _FETCH_MSHRS) == (port == "fetch"), allocate

    # A following fetch may be sent after the target's completion. The
    # isolated issue and grant constraints concern the target window.
    done, = [row for row in rows if row.get("response", (None,))[0] == block]
    active = [row for row in rows if row["cycle"] <= done["cycle"]]
    issued, = [row for row in active if row.get("a", (None, None, 0))[2]]
    assert issued["a"] == (target, source, 1), issued
    stalled = [row for row in rows if "a" in row and row["cycle"] < issued["cycle"]]
    assert len(stalled) >= 2 and all(row["a"] == (target, source, 0) for row in stalled), stalled
    assert [row["cycle"] for row in stalled] == list(range(stalled[0]["cycle"], issued["cycle"]))
    assert [row for row in active if "victim" in row] == [issued]
    set_at_issue, way = issued["victim"]
    assert set_at_issue == vset and 0 <= way < _WAYS, issued
    assert all(row["owners"][source][:2] == (0, vset) for row in (*stalled, issued)), issued

    first, last = [row for row in active if "d" in row]
    assert first["cycle"] > issued["cycle"] and last["cycle"] - first["cycle"] == gap + 1
    assert first["d"][3] != last["d"][3]
    for index, row in enumerate((first, last)):
        beat = payload[32 * index:32 * (index + 1)]
        assert row["d"] == (source, 0, 0, int.from_bytes(beat, "little")), row
    assert [row for row in active if "response" in row] == [done]
    assert done["cycle"] == last["cycle"] + 1, (done, last)
    for row in rows:
        if issued["cycle"] < row["cycle"] <= done["cycle"]:
            assert row["owners"] == {source: (1, vset, way, int(row is done))}, row
        if row["cycle"] > done["cycle"]:
            assert not row["owners"], row
        assert row["writes"] == (int(row is done),) * 2, row

    if port == "prefetch":
        assert any(
            issued["cycle"] < row["cycle"] < first["cycle"] and (vset, park_way) in row["touches"]
            for row in rows
        ), "same-set fetch hit did not occur while the prefetch was outstanding"
    tag = target >> 12
    mask = 1 << way
    hints = sum(1 << (offset // 2) for offset in range(0, LINE_BYTES, 2) if payload[offset] & 3 != 3)
    assert done["response"] == (block, vset, mask, hints, 0, 0) and done["line"] == payload, done
    assert done["meta"] == (vset, mask, tag, hints) and done["data"] == (vset, mask), done
    banks = {("metaArray", vset % _META_BANKS): (vset // _META_BANKS, mask, tag, hints)}
    for bank in range(_DATA_BANKS):
        bank_data = int.from_bytes(payload[8 * bank:8 * (bank + 1)], "little")
        banks["dataArray", bank] = (vset, mask, bank_data)
    assert done["banks"] == banks, done
    return {"source": source, "set": vset, "way": way, "send_cycle": issued["cycle"],
            "grant_cycles": [first["cycle"], last["cycle"]], "refill_cycle": done["cycle"]}


@pytest.mark.parametrize("port", [
    pytest.param("fetch", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-019", "CCH-IC-MSHR-022")),
    pytest.param("prefetch", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-020", "CCH-IC-MSHR-023")),
])
@pytest.mark.parametrize("has_gap", [False, True], ids=["adjacent-beats", "gapped-beats"])
@pytest.mark.parametrize("ordinal", range(_ORDINALS), ids=lambda value: f"n{value}")
@pytest.mark.funcov_tps("CCH-IC-MSHR-021")
def test_miss_refill_transaction_random(env, port, has_gap, ordinal, monkeypatch, record_property):
    case = RandomDutCase(env, scenario_label="mshr-issue-and-refill", ordinal=ordinal)
    target = PARK_PC + LINE_BYTES * _SETS * case.rng.randrange(1, 8)
    if port == "fetch":
        target += LINE_BYTES * case.rng.randrange(1, 32)
    latency = case.rng.randrange(40, 61)
    a_stall = case.rng.randrange(3, 10)
    gap = case.rng.randrange(1, 6) if has_gap else 0
    park = build_idle_loop_program()
    payload = park[:4] + b"".join(
        (0x4281 | (case.rng.randrange(32) << 2)).to_bytes(2, "little") for _ in range(30)
    )
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(park, PARK_PC), ProgramImage(payload + park[LINE_BYTES:], target)),
        before_release=(SetIcachePrefetch(port == "prefetch"),),
        icache_parameters={"hit_latency": 8, "miss_latency": 8, "miss_rate": 1.0, "seed": case.seed},
    ))
    case.record({"port": port, "target": target, "latency": latency, "a_stall": a_stall,
                 "gap": gap, "line_hex": payload.hex()})
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=2048)
    env.step(24)
    park_way, = env.icache_ecc_agent.resident_ways(PARK_PC)
    assert not env.icache_ecc_agent.resident_ways(target)

    agent = env.icache_agent
    agent.configure(hit_latency=latency, miss_latency=latency, miss_rate=1.0,
                    seed=case.seed, back_to_back_rate=0.0)
    if gap:
        # Delay only the target's second D beat at the L2 model boundary.
        drive = agent._drive_response
        remaining = gap

        def drive_with_gap(cycle):
            nonlocal remaining
            if (remaining and agent.pending and agent.pending[0].addr == target
                    and agent.pending[0].beat_idx == 1):
                agent.interface.d_valid.value = 0
                remaining -= 1
                return
            drive(cycle)

        monkeypatch.setattr(agent, "_drive_response", drive_with_gap)

    accepts = env.backend_model.get_stats()["can_accept"]
    try:
        if port == "prefetch":
            env.backend_model.set_can_accept(0)
            env.step(64)
        agent.set_a_ready(0)
        with case.capture(lambda cycle, active: _sample(cycle, active, target, port)) as rows:
            if port == "fetch":
                redirect_from_live_cfi(env, target, "mshr-random-cold-fetch", source_pc=PARK_PC)
            else:
                drive_soft_prefetch(env, (target,))
            case.wait_until(rows, lambda samples: bool(samples and samples[-1].get("a", (0,))[0] == target),
                            max_cycles=128, label="target A request stalled")
            env.step(a_stall)
            agent.set_a_ready(1)
            if port == "prefetch":
                env.backend_model.set_can_accept(accepts)
            case.wait_until(rows, lambda samples: bool(samples and samples[-1].get("response", (0,))[0]
                                                       == target // LINE_BYTES),
                            max_cycles=128, label="target MissUnit completion")
            env.step(3)
        evidence = _check_refill(rows, target, payload, port, park_way, gap)
        assert env.icache_ecc_agent.resident_ways(target) == (evidence["way"],)
        assert env.icache_ecc_agent.read_resident_line(target) == payload
        record_property("icache_mshr", evidence)
        case.assert_clean()
    finally:
        agent.set_a_ready(None)
        env.backend_model.set_can_accept(accepts)
