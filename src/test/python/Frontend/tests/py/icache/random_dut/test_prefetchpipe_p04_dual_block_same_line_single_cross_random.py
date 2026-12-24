"""Replayable P04 variants with residency held fixed for each TP ID."""

import os
from collections import Counter
from dataclasses import dataclass

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.random_regression import read_seed
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    CNOP,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    build_idle_loop_program,
    completed_dual_block,
    drive_soft_prefetch,
    ftq_id,
    make_program_init_config,
    resident_masks,
    sample_dual_fdip,
    stall_backend,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.support.instructions import encode_c_j


_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")

P04_TP_IDS = dict(zip(("HH", "HM", "MH", "MM"), (
    "CCH-IC-FLOW-009", "CCH-IC-FLOW-010", "CCH-IC-FLOW-011", "CCH-IC-FLOW-012",
)))

# Leave a padding line after the bridge so it has the same set parity as
# the next tile's first line. The two single-line blocks cannot Interleave.
_TILE_BYTES = 4 * LINE_BYTES


@dataclass(frozen=True)
class _Block:
    pc: int
    end: int

    @property
    def lines(self) -> tuple[int, ...]:
        return tuple(range(self.pc & -LINE_BYTES, (self.end & -LINE_BYTES) + LINE_BYTES, LINE_BYTES))

    @property
    def banks(self) -> tuple[tuple[int, int], ...]:
        return tuple(
            ((max(self.pc, line) - line) // 8, (min(self.end, line + 62) - line) // 8)
            for line in self.lines
        )


@dataclass(frozen=True)
class _DualFdipLoop:
    base: int = CACHEABLE_BASE
    single: tuple[int, int] = (8, 20)
    crossing: tuple[int, int] = (52, 68)
    tiles: int = 8

    def __post_init__(self):
        assert self.base % LINE_BYTES == 0
        assert self.base % 4096 + self.tiles * _TILE_BYTES <= 4096
        assert all(offset % 2 == 0 for offset in (*self.single, *self.crossing))
        assert 0 <= self.single[0] <= self.single[1] < self.crossing[0]
        assert 32 <= self.crossing[0] < LINE_BYTES <= self.crossing[1] < 96

    def blocks(self):
        blocks = []
        for tile in range(self.tiles):
            origin = self.base + tile * _TILE_BYTES
            blocks.extend((
                _Block(origin + self.single[0], origin + self.single[1]),
                _Block(origin + self.crossing[0], origin + self.crossing[1]),
                _Block(origin + 2 * LINE_BYTES, origin + 2 * LINE_BYTES + 12),
            ))
        return tuple(blocks)

    def pairs(self):
        blocks = self.blocks()
        return {(a.pc, b.pc): (a, b) for a, b in zip(blocks[0::3], blocks[1::3])}

    def image(self):
        payload = bytearray(CNOP.to_bytes(2, "little") * (self.tiles * _TILE_BYTES // 2))
        blocks = self.blocks()
        for block, successor in zip(blocks, (*blocks[1:], blocks[0])):
            offset = block.end - self.base
            payload[offset:offset + 2] = encode_c_j(successor.pc - block.end).to_bytes(2, "little")
        return ProgramImage(bytes(payload), self.base)


def _trained(env, loop, samples):
    blocks = loop.blocks()
    expected = {block.pc: block.end for block in blocks}
    observed = {}
    for sample in samples[-128:]:
        if not (sample["ftq_valid"] and sample["ftq_ready"]):
            continue
        for slot, key in enumerate(("end_position", "req1_end_position")):
            if key in sample:
                pc = sample[f"req{slot}_addr"] << 1
                observed[pc] = (pc & -32) + 2 * sample[key]
    if not expected.items() <= observed.items() or env.icache_agent.pending:
        return False
    executed_lines = sorted({line for block in blocks for line in block.lines})
    return all(resident_masks(env, line, 1)[0] for line in executed_lines)


def _accepted_pair(samples, pairs, *, layout, start):
    for index in range(start, len(samples)):
        sample = samples[index]
        pcs = sample["req0_addr"] << 1, sample["req1_addr"] << 1
        if not (
            sample["ftq_valid"] and sample["ftq_ready"] and sample["pf_enable"]
            and sample["two_prefetch"] == layout
            and sample["req0_source"] == sample["req1_source"] == 0
            and pcs in pairs
        ):
            continue
        transaction = completed_dual_block(samples, index)
        if transaction is not None:
            return pairs[pcs], transaction
    return None


def _check_dual_fdip(pair, transaction, masks, *, tp_id, start_cycle, requests, responses):
    req, s1, s2 = transaction
    pcs = tuple(block.pc for block in pair)
    rows = tuple(sorted({line for block in pair for line in block.lines}))
    vset = lambda line: (line >> 6) & 0xFF
    ids = ftq_id(req, "req0"), ftq_id(req, "req1")
    context = {"tp_id": tp_id, "pcs": pcs, "ftq": ids, "lines": rows, "waymasks": masks}
    assert ids[0] != ids[1], context
    assert req["meta_valid"] and req["meta_ready"] and req["meta_double"], context
    # Interleave reads in request order. The other layouts read adjacent
    # lines in address order regardless of the owning block.
    meta_rows = tuple(block.lines[0] for block in pair) if req["two_prefetch"] == 8 else rows
    assert (req["meta_set0"], req["meta_set1"]) == tuple(map(vset, meta_rows)), context
    for slot, (block, position_key) in enumerate(zip(pair, ("end_position", "req1_end_position"))):
        assert (block.pc & -32) + 2 * req[position_key] == block.end, {**context, "slot": slot}
        assert bool(req[f"req{slot}_cross_line"]) == (len(block.lines) == 2), context

    writes = [sample for sample in s1 if sample["way_valid"] and sample["way_ready"]
              and ftq_id(sample, "way") == ids[0]]
    assert len(writes) == 1, {**context, "writes": writes}
    way = writes[0]
    assert way["block1_valid"] and ftq_id(way, "way1") == ids[1], {**context, "way": way}
    assert not way["way_exception"], {**context, "way": way}
    for prefix, block in zip(("way", "way1"), pair):
        assert not (way[f"{prefix}_pbmt"] or way[f"{prefix}_mmio"]), {**context, "way": way}
        assert way[f"{prefix}_ptag"] == block.pc >> 12, {**context, "way": way}
        for slot, line in enumerate(block.lines):
            assert way[f"{prefix}_set{slot}"] == vset(line), {**context, "way": way}
            assert way[f"{prefix}_mask{slot}"] == masks[line], {**context, "way": way}

    miss_fires = [
        (sample["cycle"], sample["miss_block"] << 6, sample["miss_set"])
        for sample in s2 if sample["miss_valid"] and sample["miss_ready"]
    ]
    expected = Counter((line, vset(line)) for line in rows if not masks[line])
    assert Counter((line, index) for _, line, index in miss_fires) == expected, {
        **context, "miss_fires": miss_fires, "expected": expected,
    }
    older = [event for event in requests if event["address"] in rows
             and start_cycle <= event["cycle"] < req["cycle"]]
    assert not older, {**context, "older_requests": older}
    early = [event for event in responses if event["address"] in rows
             and start_cycle <= event["cycle"] <= s2[-1]["cycle"]]
    assert not early, {**context, "early_responses": early}
    return {
        **context, "ends": tuple(block.end for block in pair), "banks": tuple(block.banks for block in pair),
        "set_parity": tuple(vset(line) & 1 for line in rows),
        "accept_cycle": req["cycle"], "complete_cycle": s2[-1]["cycle"], "miss_fires": miss_fires,
    }


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize(
    "pattern",
    [pytest.param(pattern, id=tp_id, marks=pytest.mark.funcov_tps(tp_id))
     for pattern, tp_id in P04_TP_IDS.items()],
)
@pytest.mark.parametrize("case_ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_prefetchpipe_p04_dual_block_same_line_single_cross_random(env, pattern, case_ordinal, record_property):
    case = RandomDutCase(
        env, scenario_label=f"prefetchpipe-p04-{pattern.lower()}-dual-block-same-line-single-cross",
        ordinal=case_ordinal, base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0001),
    )
    base = CACHEABLE_BASE + 64 * case.rng.randrange(16)
    single = (case.rng.choice((4, 8, 12, 16)), case.rng.choice((20, 22, 24)))
    crossing = (case.rng.choice((44, 48, 52, 56)), case.rng.choice((66, 68, 70)))
    latency = case.rng.choice((96, 112, 128, 144))
    loop = _DualFdipLoop(base=base, single=single, crossing=crossing)
    case.record({"tp_id": P04_TP_IDS[pattern], "pattern": pattern, "base": base,
                 "single": single, "crossing": crossing, "miss_latency": latency})
    seed = case.seed
    tp_id = P04_TP_IDS[pattern]
    agent_parameters = {
        "hit_latency": 8,
        "miss_latency": 8,
        "miss_rate": 1.0,
        "seed": seed,
        "back_to_back_rate": 0.0,
    }
    case.initialize(make_program_init_config(
        env.config,
        reset_vector=loop.blocks()[0].pc,
        images=(loop.image(), ProgramImage(build_idle_loop_program(), PARK_PC)),
        icache_parameters=agent_parameters,
        before_release=(SetIcachePrefetch(True),),
    ))
    with case.capture(sample_dual_fdip) as samples:
        case.wait_until(
            samples, lambda current: _trained(env, loop, current),
            max_cycles=3072, label=f"{tp_id} trained P04 predictor",
        )

    # Clear the trained loop and repopulate only the H lines.
    env.backend_model.inject_redirect(PARK_PC, "dual-fdip-park", delay_cycles=0)
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)
    with env.component_fence_i(reason="dual-fdip-prepare-residency"):
        env.step(1)
    env.step(4)
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)
    pairs = loop.pairs()
    masks = {}
    with stall_backend(env, cycles=32):
        for pair in pairs.values():
            rows = sorted({line for block in pair for line in block.lines})
            for line, state in zip(rows, pattern):
                if state == "H":
                    drive_soft_prefetch(env, (line,))
                    env.icache_ecc_agent.wait_resident(line, max_cycles=1024)
                masks[line], = resident_masks(env, line, 1)
                assert bool(masks[line]) == (state == "H"), {"line": hex(line), "pattern": pattern}
        env.step(8)
    assert not any(entry.addr in masks for entry in env.icache_agent.pending)
    env.icache_agent.configure(**{**agent_parameters, "miss_latency": latency})

    # Enter through a deliberately cold bridge to give the trained BPU
    # lookahead before reaching the measured portion of the loop.
    gate = loop.blocks()[-1].pc
    with case.capture(sample_dual_fdip) as samples:
        start_cycle = env.current_cycle
        env.backend_model.inject_redirect(gate, "dual-fdip-gate", delay_cycles=0)
        try:
            case.wait_until(
                samples, lambda current: _accepted_pair(current, pairs, layout=1, start=0) is not None,
                max_cycles=768, label=f"{tp_id} accepted P04 pair (seed={seed:#x})",
            )
        except AssertionError as error:
            accepts = Counter(
                (s["two_prefetch"], hex(s["req0_addr"] << 1), hex(s["req1_addr"] << 1),
                 s["req0_cross_line"], s["req1_cross_line"])
                for s in samples if s["ftq_valid"] and s["ftq_ready"]
            )
            error.add_note(f"PrefetchPipe accepts: {accepts}")
            raise
        pair, transaction = _accepted_pair(samples, pairs, layout=1, start=0)
        stats = env.icache_agent.get_stats()
        evidence = _check_dual_fdip(
            pair, transaction, {line: masks[line] for block in pair for line in block.lines},
            tp_id=tp_id, start_cycle=start_cycle,
            requests=stats["request_records"], responses=stats["response_records"],
        )
    case.assert_clean()
    record_property("icache_prefetchpipe", {**evidence, "seed": case.seed})
