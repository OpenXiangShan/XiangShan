"""Hold a sole Fetch or Prefetch MSHR at the external L2 A interface."""

import os
from contextlib import nullcontext

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    LINE_BYTES,
    NOP,
    PARK_PC,
    SetIcachePrefetch,
    _icache_probe,
    build_idle_loop_program,
    drive_soft_prefetch,
    make_program_init_config,
    redirect_from_live_cfi,
    sample_mainpipe_cycle,
    stall_backend,
)


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

_LINE = PARK_PC + 0x4000
_DATA = build_idle_loop_program()[:4] + NOP.to_bytes(4, "little") * 15
# DefaultConfig assigns the first four sources to Fetch MSHRs.
_FETCH_MSHRS = 4
_MSHRS = 14


def _sample(cycle, env):
    def read(name, *, wide=False):
        return _icache_probe(env, "missUnit." + name, wide=wide)

    owner = tuple(
        (source, read(f"allMshr_{source}.issue"))
        for source in range(_MSHRS) if read(f"allMshr_{source}.valid")
    )
    acquire = None
    if read("io_memAcquire_valid"):
        acquire = (
            read("io_memAcquire_bits_address", wide=True),
            read("io_memAcquire_bits_source"),
            read("io_memAcquire_bits_user_alias"),
        )
    response = None
    if read("io_resp_valid"):
        response = (
            read("io_resp_bits_blkPAddr", wide=True),
            read("idNext"),
            read("io_resp_bits_denied"),
            read("io_resp_bits_corrupt"),
        )
    return {
        "cycle": cycle,
        "owner": owner,
        "acquire": acquire,
        "ready": read("io_memAcquire_ready"),
        "request": (read("io_fetchReq_valid"), read("io_prefetchReq_valid")),
        "victim": read("io_victim_req_valid"),
        "enqueue": read("priorityFIFO.io_enq_valid"),
        "dequeue": read("priorityFIFO.io_deq_ready"),
        "fifo_head": read("priorityFIFO.io_deq_bits"),
        "fifo_read": tuple(read(f"priorityFIFO.deqPtr_{field}") for field in ("flag", "value")),
        "fifo_write": tuple(read(f"priorityFIFO.enqPtr_{field}") for field in ("flag", "value")),
        "response": response,
    }


def _check(samples, *, first, port, records, grants):
    pending = samples[first:]
    start = pending[0]
    assert start["acquire"] is not None, start
    address, source, alias = start["acquire"]
    assert address == _LINE and alias == (_LINE >> 12) & 3
    prefetch = port == "prefetch"
    assert (source >= _FETCH_MSHRS) == prefetch
    release = next(row for row in pending if row["acquire"] is not None and row["ready"])
    stalled = [row for row in pending if row["cycle"] < release["cycle"]]
    assert len(stalled) >= 3, stalled
    assert [row["cycle"] for row in stalled] == list(range(start["cycle"], release["cycle"]))
    for row in [*stalled, release]:
        assert row["acquire"] == start["acquire"] and row["owner"] == ((source, 0),), row
        assert not any(row["request"]) and not row["enqueue"], row
        assert row["fifo_read"] == start["fifo_read"] and row["fifo_write"] == start["fifo_write"], row
        if prefetch:
            assert row["fifo_read"] != row["fifo_write"] and row["fifo_head"] + _FETCH_MSHRS == source, row
        else:
            assert row["fifo_read"] == row["fifo_write"], row
    assert all(not (row["ready"] or row["dequeue"] or row["victim"]) for row in stalled)
    assert bool(release["dequeue"]) == prefetch and release["victim"], release
    next_cycle = next(row for row in pending if row["cycle"] == release["cycle"] + 1)
    assert next_cycle["owner"] == ((source, 1),), next_cycle
    assert next_cycle["fifo_read"] == start["fifo_write"], next_cycle

    responses = [row for row in pending if row["response"] is not None and row["response"][0] == _LINE >> 6]
    done, = responses
    assert done["response"] == (_LINE >> 6, source, 0, 0), done
    assert source not in dict(next(row for row in pending if row["cycle"] == done["cycle"] + 1)["owner"])
    assert [row["cycle"] for row in pending if row["acquire"] is not None and row["ready"]
            and (row["cycle"] <= done["cycle"] or row["acquire"][0] == _LINE)] == [release["cycle"]]
    assert [row["cycle"] for row in pending if row["dequeue"] and row["cycle"] <= done["cycle"]
            ] == ([release["cycle"]] if prefetch else [])
    records = [row for row in records if row["address"] == _LINE]
    grants = [row for row in grants if row["address"] == _LINE]
    assert len(records) == 1 and records[0]["address"] == _LINE and records[0]["source"] == source, records
    assert records[0]["cycle"] >= release["cycle"], records
    assert [(row["address"], row["source"], row["beat_idx"]) for row in grants] == [
        (_LINE, source, 0), (_LINE, source, 1),
    ], grants
    assert all(not (row["denied"] or row["corrupt"]) for row in grants), grants
    return {"source": source, "stall_cycles": len(stalled), "send": release["cycle"], "response": done["cycle"]}


@pytest.mark.parametrize("port", [
    pytest.param("fetch", marks=pytest.mark.funcov_tps("CCH-IC-STALL-007")),
    pytest.param("prefetch", marks=pytest.mark.funcov_tps("CCH-IC-STALL-008")),
])
def test_l2_acquire_backpressure(env, port, record_property):
    case = DirectedDutCase(env)
    case.initialize(make_program_init_config(
        env.config,
        reset_vector=PARK_PC,
        images=(ProgramImage(build_idle_loop_program(), PARK_PC), ProgramImage(_DATA, _LINE)),
        before_release=(SetIcachePrefetch(port == "prefetch"),),
        icache_parameters={"hit_latency": 8, "miss_latency": 16, "miss_rate": 1.0, "seed": 0x6219},
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    env.step(24)
    agent = env.icache_agent
    try:
        with stall_backend(env, cycles=64) if port == "prefetch" else nullcontext():
            before = agent.get_stats()
            agent.set_a_ready(0)
            with case.capture(_sample) as samples:
                if port == "fetch":
                    redirect_from_live_cfi(env, _LINE, "stall-l2-fetch", source_pc=PARK_PC)
                else:
                    drive_soft_prefetch(env, (_LINE,))
                case.wait_until(
                    samples, lambda rows: any(row["acquire"] is not None for row in rows),
                    max_cycles=160, label=f"{port} L2 A valid with ready low",
                )
                first = next(index for index, row in enumerate(samples) if row["acquire"] is not None)
                env.step(3)
                assert agent.get_stats()["req_count"] == before["req_count"]
                agent.set_a_ready(1)
                case.wait_until(
                    samples, lambda rows: rows[-1]["response"] is not None,
                    max_cycles=128, label=f"{port} clean completion after L2 A release",
                )
                env.step(4)
        after = agent.get_stats()
        evidence = _check(
            samples, first=first, port=port,
            records=after["request_records"][len(before["request_records"]):],
            grants=after["response_records"][len(before["response_records"]):],
        )
        assert env.icache_ecc_agent.read_resident_line(_LINE) == _DATA
        assert len(_DATA) == LINE_BYTES
        record_property("l2_acquire_backpressure", evidence)
        case.assert_clean()
    finally:
        agent.set_a_ready(None)


def _single_line_stall(samples, target, source):
    if not samples:
        return None
    row = samples[-1]
    pc = row["toifu_req0_pc"] << 1
    if not (target <= pc < target + 1024 and row["toifu_valid"] and not row["toifu_ready"]):
        return None
    if row["toifu_req1_valid"] or row["out0_cross_line"] or row["s1_flush"]:
        return None
    accepted = next((
        sample for sample in reversed(samples[:-1])
        if sample["ftq_valid"] and sample["ftq_ready"] and not sample["real_two"]
        and (sample["req0_pc"], sample["req0_flag"], sample["req0_value"]) ==
        (row["toifu_req0_pc"], row["toifu_req0_flag"], row["toifu_req0_value"])
    ), None)
    if accepted is None or bool(accepted["way0_mask0"]) != (source == "S"):
        return None
    return accepted


def _check_single_line_stall(env, samples, first_stall, accepted, source, hold_cycles, release):
    held = samples[first_stall:release + 1]
    assert len(held) - 1 >= hold_cycles, held
    first, delivered = held[0], held[-1]
    pc = first["toifu_req0_pc"] << 1
    line = pc & -LINE_BYTES
    size = ((pc & -32) + 2 * accepted["req0_end"] - pc) // 2 + 1
    identity = (first["toifu_req0_flag"], first["toifu_req0_value"])
    expected = env.memory.read_block(pc, size * 2)
    hint = sum((expected[2*i] & 3 != 3) << i for i in range(size))
    assert accepted["way_valid"] and accepted["way_ready"]
    assert accepted["data_read_valid"] and accepted["data_read_ready"]
    assert accepted["way0_set0"] == ((line >> 6) & 0xFF)
    assert (pc % LINE_BYTES) + len(expected) <= LINE_BYTES
    for row in held:
        assert row["s1_valid"] and row["toifu_valid"] and not row["s1_flush"], row
        assert (row["toifu_req0_flag"], row["toifu_req0_value"]) == identity
        assert row["toifu_req0_pc"] << 1 == pc and not row["toifu_req1_valid"]
        assert row["out0_paddr"] << 1 == pc and row["out0_size"] == size
        assert row["first_range"] == row["total_range"] == (1 << size) - 1
        assert row["rvc_map"] == hint
        assert not (row["out0_exception"] or row["out0_cross_line"] or row["out0_mmio"])
        data = row["out0_data"].to_bytes(LINE_BYTES * 2, "little")
        assert data[pc % LINE_BYTES:pc % LINE_BYTES + len(expected)] == expected
    assert all(not row["toifu_ready"] and not row["s1_fire"] for row in held[:-1])
    assert delivered["toifu_ready"] and delivered["s1_fire"]
    refills = [
        row for row in samples if accepted["cycle"] < row["cycle"] <= delivered["cycle"]
        and row["refill_valid"] and row["refill_block"] == line >> 6
    ]
    if source == "R":
        refill, = refills
        assert refill["cycle"] < first["cycle"]
        assert not (refill["refill_corrupt"] or refill["refill_denied"])
    else:
        assert not refills
    return pc, size, identity


@pytest.mark.parametrize("source", [
    pytest.param("S", id="sram", marks=pytest.mark.funcov_tps("CCH-IC-STALL-004")),
    pytest.param("R", id="refill", marks=pytest.mark.funcov_tps("CCH-IC-STALL-004")),
])
def test_single_line_ifu_backpressure(env, source, record_property):
    case = DirectedDutCase(env)
    target = PARK_PC + 0x8000
    hold_cycles = 4
    image = NOP.to_bytes(4, "little") * 1024
    case.initialize(make_program_init_config(
        env.config,
        reset_vector=PARK_PC,
        images=(ProgramImage(build_idle_loop_program(), PARK_PC), ProgramImage(image, target)),
        before_release=(SetIcachePrefetch(True),),
        icache_parameters={"hit_latency": 8, "miss_latency": 16, "miss_rate": 1.0, "seed": 0x6301},
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    with stall_backend(env, cycles=32):
        if source == "S":
            addresses = [target + index * LINE_BYTES for index in range(16)]
            for start in range(0, len(addresses), 3):
                drive_soft_prefetch(env, addresses[start:start + 3])
                for address in addresses[start:start + 3]:
                    env.icache_ecc_agent.wait_resident(address, max_cycles=256)
        SetIcachePrefetch(False).run(env)
        env.step(8)
    env.icache_agent.configure(hit_latency=8, miss_latency=16, miss_rate=1.0, seed=0x6301)
    with case.capture(sample_mainpipe_cycle) as samples:
        env.backend_model.inject_redirect(target, "stall-ifu-single-line", delay_cycles=0)
        try:
            env.backend_model.set_can_accept(0)
            case.wait_until(
                samples, lambda rows: _single_line_stall(rows, target, source) is not None,
                max_cycles=1024, label=f"{source} single-line complete response backpressured by IFU",
            )
            first_stall = len(samples) - 1
            accepted = _single_line_stall(samples, target, source)
            env.step(hold_cycles)
        finally:
            env.backend_model.set_can_accept(1)
        case.wait_until(
            samples, lambda rows: rows[-1]["toifu_valid"] and rows[-1]["toifu_ready"],
            max_cycles=128, label="held MainPipe response delivery after backend admission resumes",
        )
        release = len(samples) - 1
        pc, size, identity = _check_single_line_stall(
            env, samples, first_stall, accepted, source, hold_cycles, release,
        )
        wanted_pcs = list(range(pc, pc + 2 * size, 4))
        case.wait_until(
            samples, lambda rows: any(obs.pc == wanted_pcs[-1] for obs in env.monitor.observations),
            max_cycles=128, label="held response instructions delivered from IBuffer",
        )
        observed = [obs for obs in env.monitor.observations if pc <= obs.pc < pc + 2*size]
        assert [obs.pc for obs in observed] == wanted_pcs
        assert all(obs.instr == NOP and not obs.is_rvc for obs in observed)
        assert sum(
            row["toifu_valid"] and row["toifu_ready"]
            and (row["toifu_req0_flag"], row["toifu_req0_value"]) == identity
            and row["toifu_req0_pc"] << 1 == pc for row in samples
        ) == 1
    record_property("ifu_stall", {"pc": pc, "source": source, "identity": identity, "cycles": release-first_stall})
    case.assert_clean()
