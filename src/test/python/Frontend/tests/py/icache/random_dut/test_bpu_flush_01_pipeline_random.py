"""Exercise real BPU S2 corrections with replayable branch-ring workloads."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE, NOP, SetIcachePrefetch, _icache_probe, make_program_init_config,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.support.instructions import encode_jal_x0


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]
_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")


def _branch_ring(base, count, stride):
    image = bytearray(NOP.to_bytes(4, "little") * ((count * stride + 256) // 4))
    for index in range(count):
        offset = index * stride
        delta = stride if index + 1 < count else -offset
        image[offset:offset + 4] = encode_jal_x0(delta).to_bytes(4, "little")
    return ProgramImage(bytes(image), base)


def _observer():
    previous_s2 = False

    def sample(cycle, env):
        nonlocal previous_s2

        def read(signal):
            return _icache_probe(env, signal)

        def ptr(signal, width=6):
            return (read(signal + "_flag") << width) | read(signal + "_value")

        row = {"cycle": cycle}
        bpu = "io_fromFtq_flushFromBpu_s"
        row["s2"] = read(bpu + "2_valid")
        row["s3"] = read(bpu + "3_valid")
        row["redirect"] = read("io_fromFtq_redirectFlush")
        row["fence"] = read("io_fencei")
        row["read"] = ptr("wayLookup.readPtr", 5)
        row["write"] = ptr("wayLookup.writePtr", 5)
        if row["s2"] or previous_s2:
            row["boundary"] = ptr(bpu + "2_bits")
            for name, pipe, address in (
                ("main", "mainPipe.", "vAddr_0_addr"),
                ("pf", "prefetcher.", "startVAddr_addr"),
            ):
                request = pipe + "io_fromFtq_bits_req_0_"
                held = pipe + "s1_req_0_"
                row[name] = dict(valid=read(pipe + "io_fromFtq_valid"), ready=read(pipe + "io_fromFtq_ready"),
                                 owner=(ptr(request + "ftqIdx"), read(request + address)),
                                 pending=read(pipe + "s1_valid"), held=(ptr(held + "ftqIdx"), read(held + address)),
                                 flush=read(pipe + "s1_flush"), can_accept=read(pipe + "s1_ready"))
            row["main"].update(data_ready=read("mainPipe.io_dataRead_req_ready"),
                               data_valid=read("mainPipe.io_dataRead_req_valid"),
                               lookup_valid=read("mainPipe.io_fromWayLookup_valid"),
                               lookup_ready=read("mainPipe.io_fromWayLookup_ready"),
                               pair=read("mainPipe.io_toWayLookup_realTwoFetchValid"))
            row["pf"].update(software=read("prefetcher.io_fromFtq_bits_req_0_source_value"),
                             meta_ready=read("prefetcher.io_metaRead_req_ready"),
                             write=read("prefetcher.io_wayLookupWrite_valid"),
                             writable=read("wayLookup.io_write_ready"),
                             pair=read("prefetcher.io_wayLookupWrite_bits_blocks_1_valid"))
            row["refill"] = read("mainPipe.io_missResp_valid")
            row["exception"] = read("wayLookup.exceptionEntry_valid")
            fields = ("vSetIdx_0", "vSetIdx_1", "waymask_0", "waymask_1", "maybeRvcMap_0", "maybeRvcMap_1",
                      "metaCodes_0", "metaCodes_1", "pTag", "isMmio", "itlbPbmt")
            row["entries"] = {}
            for offset in range((row["write"] - row["read"]) % 64):
                position = (row["read"] + offset) % 64
                row["entries"][position] = tuple(read(f"wayLookup.entries_{position % 32}_{field}") for field in fields)
        previous_s2 = bool(row["s2"])
        return row

    return sample


def _check_s2(rows):
    evidence = {"main": {}, "pf": {}}
    for row, after in zip(rows, rows[1:]):
        if not row["s2"] or row["s3"] or row["redirect"] or row["fence"] or row["refill"] or row["exception"]:
            continue
        main, pf = row["main"], row["pf"]
        dequeue = main["lookup_valid"] and main["lookup_ready"]
        enqueue = pf["write"] and pf["writable"]
        assert after["read"] == (row["read"] + (1 + main["pair"] if dequeue else 0)) % 64, (row, after)
        assert after["write"] == (row["write"] + (1 + pf["pair"] if enqueue else 0)) % 64, (row, after)
        for pos in row["entries"].keys() & after["entries"].keys():
            assert row["entries"][pos] == after["entries"][pos], (row, after, pos)

        for pipe in ("main", "pf"):
            req, nxt = row[pipe], after[pipe]
            if not req["valid"] or not req["can_accept"] or req["flush"]:
                continue
            if pipe == "main" and not (req["data_ready"] and req["lookup_valid"]):
                continue
            if pipe == "pf" and (req["software"] or not req["meta_ready"]):
                continue
            boundary, owner = row["boundary"], req["owner"][0]
            # FTQ order uses its wrap bit. An equal pointer is cancelled.
            same_generation = boundary >> 6 == owner >> 6
            cancelled = boundary <= owner if same_generation else (boundary & 63) > (owner & 63)
            assert bool(req["ready"]) == (not cancelled), row
            if pipe == "main":
                assert bool(req["lookup_ready"]) == bool(req["data_valid"]) == (not cancelled), row
            assert bool(nxt["pending"]) == (not cancelled), (row, after)
            if not cancelled:
                assert nxt["held"] == req["owner"], (row, after)
            relation = "equal" if boundary == owner else "inside" if cancelled else "outside"
            if not same_generation:
                relation = "wrap-" + relation
            evidence[pipe].setdefault(relation, {"cycle": row["cycle"], "boundary": boundary, "owner": owner})
    return evidence


@pytest.mark.funcov_tps("CCH-IC-BPUFL-001", "CCH-IC-BPUFL-002")
@pytest.mark.parametrize("ordinal", range(_COUNT), ids=lambda ordinal: f"n{ordinal}")
def test_bpu_flush_s2_random(env, ordinal, record_property):
    case = RandomDutCase(env, scenario_label="bpu-s2-branch-ring", ordinal=ordinal)
    base = CACHEABLE_BASE + 4096 * case.rng.randrange(1, 9)
    count = case.rng.randrange(92, 101)
    stride = 64
    # Keep the miss timing fixed to the branch-training regime which exposes
    # a ready MainPipe request. Randomize the ring length and its placement.
    latency = 8
    case.record({"base": base, "count": count, "stride": stride, "latency": latency})
    case.initialize(make_program_init_config(
        env.config, reset_vector=base, images=(_branch_ring(base, count, stride),),
        icache_parameters={"hit_latency": 8, "miss_latency": latency, "miss_rate": 1.0,
                           "seed": case.seed, "back_to_back_rate": 0.0},
        before_release=(SetIcachePrefetch(True),),
    ))
    with case.capture(_observer()) as rows:
        env.step(2400)
    evidence = _check_s2(rows)
    assert "outside" in evidence["main"] or "wrap-outside" in evidence["main"], evidence
    assert "equal" in evidence["pf"], evidence
    record_property("bpu_flush_hits", evidence)
    case.assert_clean()
