"""Replayable cacheable FENCE.I refetch across sets, contents, and latencies."""

import os
from copy import deepcopy

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.directed_dut.support import (
    LINE_BYTES,
    SetIcachePrefetch,
    _icache_probe,
    make_program_init_config,
    sample_mainpipe_cycle,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.support.instructions import encode_jal_x0


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")


FENCE_I = 0x0000100F
TARGET_BASE = 0x8005_0000
TARGET_OFFSET = 4


def _observe(cycle, env, target_set):
    if env.clock_reset.reset.value:
        return None
    ftq = env.backend_to_ftq_if
    redirect = None
    if ftq.redirect_valid.value:
        redirect = (
            int(ftq.redirect_bits_pc.value),
            int(ftq.redirect_bits_target.value),
            int(ftq.redirect_bits_ftq_idx_flag.value),
            int(ftq.redirect_bits_ftq_idx_value.value),
            int(ftq.redirect_bits_ftq_offset.value),
        )
    return {
        "cycle": cycle,
        "main": sample_mainpipe_cycle(cycle, env),
        "redirect": redirect,
        "fence": _icache_probe(env, "io_fencei"),
        "flush": _icache_probe(env, "io_fromFtq_redirectFlush"),
        "target_ways": _icache_probe(env, f"metaArray.banks_{target_set & 1}.validArray_{target_set >> 1}"),
    }


def _target_deliveries(samples, pc, *, after=0):
    return [
        row for row in samples if row is not None and row["cycle"] > after
        and row["main"]["toifu_valid"] and row["main"]["toifu_ready"]
        and row["main"]["toifu_req0_pc"] << 1 == pc
    ]


def _check_delivery(rows, delivery, pc, memory_line, *, after=0):
    output = delivery["main"]
    identity = (output["toifu_req0_flag"], output["toifu_req0_value"])
    accepted, = [
        row for row in rows if after < row["cycle"] < delivery["cycle"]
        and row["main"]["ftq_valid"] and row["main"]["ftq_ready"]
        and row["main"]["req0_pc"] << 1 == pc
        and (row["main"]["req0_flag"], row["main"]["req0_value"]) == identity
    ]
    request = accepted["main"]
    assert (output["s1_req0_flag"], output["s1_req0_value"]) == identity
    assert output["s1_req0_pc"] << 1 == pc and output["s1_fire"]
    assert not (output["s1_flush"] or output["out0_exception"] or output["out0_mmio"] or output["out0_pbmt"])
    assert output["out0_paddr"] << 1 == pc and not output["out0_cross_line"]
    end = (pc & -32) + 2 * request["req0_end"]
    halfwords = (end - pc) // 2 + 1
    offset = pc % LINE_BYTES
    assert 0 < halfwords and offset + 2 * halfwords <= LINE_BYTES, request
    assert output["out0_size"] == halfwords and output["first_range"] == (1 << halfwords) - 1
    span = slice(offset, offset + 2 * halfwords)
    assert (
        output["out0_data"].to_bytes(2 * LINE_BYTES, "little")[span] == memory_line[span]
    ), {"pc": hex(pc), "identity": identity, "span": (span.start, span.stop), "output": output}
    return accepted, identity, span


def run_fence_i_refetch(case, monkeypatch, *, line, old_imm, new_imm, latency, seed):
    """Warm via demand fetch, replace an ADDI, and let retirement execute FENCE.I."""
    assert line % LINE_BYTES == 0
    assert 0 < old_imm < 2048 and 0 < new_imm < 2048 and old_imm != new_imm
    env = case.env
    target = line + TARGET_OFFSET
    fence_pc = target - 4
    target_set = (line >> 6) & 0xFF
    # Start at the target and jump back to the immediately preceding FENCE.I.
    # Its architectural next PC is the same target that was just warmed.
    words = [0x00000013] * 256
    words[(fence_pc - line) // 4] = FENCE_I
    words[TARGET_OFFSET // 4] = (old_imm << 20) | 0x293  # addi x5, x0, imm
    words[TARGET_OFFSET // 4 + 1] = encode_jal_x0(-8)
    config = make_program_init_config(
        env.config,
        reset_vector=target,
        images=(ProgramImage(b"".join(word.to_bytes(4, "little") for word in words), line),),
        icache_parameters={
            "hit_latency": latency, "miss_latency": latency, "miss_rate": 1.0,
            "seed": seed, "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(False),),
    )
    fence_sources = {}

    def remember_fence_source(cycle, active):
        observation = active.monitor.cycle_snapshot
        if observation is None:
            return
        snapshot = observation.cfvec
        if snapshot.cycle != cycle:
            return
        for slot in snapshot.slots:
            if slot.valid and slot.instr == FENCE_I:
                fence_sources[(int(slot.ftq_flag), int(slot.ftq_value), int(slot.ftq_offset))] = cycle

    env.backend_model.set_backend_mode("auto_python")
    env.register_cycle_observer(remember_fence_source)
    with case.capture(lambda cycle, active: _observe(cycle, active, target_set)) as samples:
        case.initialize(config)
        case.wait_until(samples, lambda rows: bool(_target_deliveries(rows, target)),
                        max_cycles=4096, label="warm target delivery")
        warm, = _target_deliveries(samples, target)
        assert not any(row["fence"] for row in samples if row is not None)
        old_line = env.memory.read_block(line, LINE_BYTES)
        assert env.icache_ecc_agent.read_resident_line(line) == old_line
        way, = env.icache_ecc_agent.resident_ways(line)
        assert warm["target_ways"] == 1 << way
        # Keep the decode oracle on the old instruction image until the
        # FENCE.I redirect; backing L2 already sees the completed store.
        monkeypatch.setattr(env.flow_checker, "memory", deepcopy(env.memory))
        env.memory.write_u32(target, (new_imm << 20) | 0x293)
        new_line = env.memory.read_block(line, LINE_BYTES)
        assert env.icache_ecc_agent.read_resident_line(line) == old_line

        def fence_redirects():
            return [
                row for row in samples if row is not None and row["redirect"] is not None
                and row["redirect"][:2] == (fence_pc, target)
            ]

        case.wait_until(samples, lambda _: bool(fence_redirects()),
                        max_cycles=512, label="retired FENCE.I redirect")
        redirect, = fence_redirects()
        case.wait_until(
            samples,
            lambda rows: any(row is not None and row["cycle"] >= redirect["cycle"] and row["flush"] for row in rows),
            max_cycles=16,
            label="FENCE.I redirect reaches ICache",
        )
        flush = next(row for row in samples if row is not None and row["cycle"] >= redirect["cycle"] and row["flush"])
        monkeypatch.setattr(env.flow_checker, "memory", env.memory)
        case.wait_until(samples, lambda rows: bool(_target_deliveries(rows, target, after=flush["cycle"])),
                        max_cycles=512, label="post-FENCE.I target delivery")
        env.step(3)

    rows = [row for row in samples if row is not None]
    refetched, = _target_deliveries(rows, target, after=flush["cycle"])
    pre_fence = [row for row in rows if warm["cycle"] < row["cycle"] <= redirect["cycle"] and row["fence"]]
    fence, = pre_fence
    assert warm["cycle"] < fence_sources[redirect["redirect"][2:]] < redirect["cycle"]
    assert fence["cycle"] <= flush["cycle"]
    assert [row for row in rows if fence["cycle"] <= row["cycle"] <= refetched["cycle"] and row["flush"]] == [flush]
    invalidated = next(row for row in rows if row["cycle"] == fence["cycle"] + 1)
    assert invalidated["target_ways"] == 0
    _, warm_id, warm_range = _check_delivery(rows, warm, target, old_line)
    request, new_id, new_range = _check_delivery(rows, refetched, target, new_line, after=flush["cycle"])
    assert warm_id != new_id
    assert old_line[warm_range] != new_line[warm_range] and old_line[new_range] != new_line[new_range]
    assert not next(row for row in rows if row["cycle"] == refetched["cycle"] + 1)["main"]["corrupt0_0"]
    assert env.icache_ecc_agent.read_resident_line(line) == new_line
    case.assert_clean()
    return {
        "warm_cycle": warm["cycle"], "warm_ftq": warm_id, "fence_cycle": fence["cycle"],
        "flush_cycle": flush["cycle"], "request_cycle": request["cycle"], "new_ftq": new_id,
        "delivery_cycle": refetched["cycle"], "delivered_line_slice": (new_range.start, new_range.stop),
    }


@pytest.mark.funcov_tps("CCH-IC-FENCEI-001")
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_changed_instruction_bytes_are_visible_after_fence_i_random(env, ordinal, monkeypatch, record_property):
    case = RandomDutCase(env, scenario_label="fence-i-refetch", ordinal=ordinal)
    old_imm, new_imm = case.rng.sample(range(1, 2048), 2)
    parameters = {
        "line": TARGET_BASE + case.rng.randrange(32) * LINE_BYTES,
        "old_imm": old_imm,
        "new_imm": new_imm,
        "latency": case.rng.randrange(8, 25),
    }
    case.record(parameters)
    record_property("fence_i_refetch", run_fence_i_refetch(case, monkeypatch, seed=case.seed, **parameters))
