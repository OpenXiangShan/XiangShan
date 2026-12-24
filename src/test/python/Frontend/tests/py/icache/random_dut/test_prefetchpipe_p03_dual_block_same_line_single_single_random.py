"""Replayable randomized P03 checks with the H/M state fixed per TP ID."""

import os
from collections.abc import Sequence
from dataclasses import dataclass

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.env_config import EnvConfig
from env.support.random_regression import read_seed
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    CNOP,
    LINE_BYTES,
    PARK_PC,
    Sample,
    SetIcachePrefetch,
    Transaction,
    build_idle_loop_program,
    completed_dual_block,
    drive_soft_prefetch,
    ftq_id,
    make_program_init_config,
    resident_masks,
    sample_dual_prefetchpipe_cycle,
    stall_backend,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.support.instructions import encode_c_j


_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")

P03_TP_IDS = {"HH": "CCH-IC-FLOW-007", "MM": "CCH-IC-FLOW-008"}

_SAME_LINE = 1
_FDIP = 0
SameLinePairs = dict[tuple[int, int], tuple[int, int]]


@dataclass(frozen=True)
class _SameLineLoop:
    """A loop with three short taken blocks per line to exercise both pair phases."""

    base: int
    offsets: tuple[int, int] = (8, 32)
    ends: tuple[int, int] = (20, 44)
    lines: int = 12

    def __post_init__(self) -> None:
        start0, start1 = self.offsets
        end0, end1 = self.ends
        assert self.base % LINE_BYTES == 0 and 2 <= self.lines <= 16
        assert self.base % 4096 + self.lines * LINE_BYTES <= 4096
        assert all(offset % 2 == 0 for offset in (*self.offsets, *self.ends))
        assert 0 <= start0 <= end0 < start1 - 2 and start1 <= end1 <= 58

    def blocks(self) -> tuple[tuple[int, int], ...]:
        return tuple(
            (line + start, line + end)
            for line in range(self.base, self.base + self.lines * LINE_BYTES, LINE_BYTES)
            for start, end in zip((*self.offsets, 62), (*self.ends, 62))
        )

    def pairs(self, *, exclude_last_line: bool = False) -> SameLinePairs:
        blocks = self.blocks()
        if exclude_last_line:
            blocks = blocks[:-3]
        return {
            (pc0, pc1): (end0, end1)
            for (pc0, end0), (pc1, end1) in zip(blocks, blocks[1:])
            if pc0 // LINE_BYTES == pc1 // LINE_BYTES
        }

    @property
    def last_line(self) -> int:
        return self.base + (self.lines - 1) * LINE_BYTES

    def image(self) -> ProgramImage:
        payload = bytearray(CNOP.to_bytes(2, "little") * (self.lines * LINE_BYTES // 2))
        blocks = self.blocks()
        for index, (_, end) in enumerate(blocks):
            target = blocks[(index + 1) % len(blocks)][0]
            offset = end - self.base
            payload[offset : offset + 2] = encode_c_j(target - end).to_bytes(2, "little")
        return ProgramImage(bytes(payload), self.base)


def _same_line_init_config(env_config: EnvConfig, loop: _SameLineLoop, seed: int) -> FrontendInitConfig:
    return make_program_init_config(
        env_config,
        reset_vector=loop.base + loop.offsets[0],
        images=(loop.image(), ProgramImage(build_idle_loop_program(), PARK_PC)),
        icache_parameters={
            "hit_latency": 8,
            "miss_latency": 8,
            "miss_rate": 1.0,
            "seed": seed,
            "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    )


def _trained_same_line_loop(env, loop: _SameLineLoop, samples: Sequence[Sample]) -> bool:
    # A warm, unstalled PrefetchPipe may keep pace with the BPU one block at
    # a time. Check the predictions before building a backlog for the pair.
    expected_ends = dict(loop.blocks())
    observed_ends = {
        sample["req0_addr"] << 1: ((sample["req0_addr"] << 1) & -32) + 2 * sample["end_position"]
        for sample in samples[-64:]
        if sample["ftq_valid"] and sample["ftq_ready"] and sample["pf_enable"]
        and sample["req0_source"] == 0 and not sample["req0_cross_line"] and "end_position" in sample
    }
    return (
        expected_ends.items() <= observed_ends.items()
        and not env.icache_agent.pending
        and all(resident_masks(env, loop.base, loop.lines))
    )


def _prepare_same_line_pattern(
    env, loop: _SameLineLoop, *, pattern: str, seed: int, miss_latency: int,
) -> tuple[int, ...]:
    if pattern == "HH":
        # A delayed fetch of the last line lets the BPU accumulate predictions
        # for the resident target blocks while the cache waits for that line.
        env.backend_model.inject_redirect(PARK_PC, "prefetchpipe-p03-park", delay_cycles=0)
        env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)
        with env.component_fence_i(reason="prefetchpipe-p03-prepare-warm-lines"):
            env.step(1)
        env.step(4)
        env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)
        with stall_backend(env, cycles=32):
            for line in range(loop.base, loop.last_line, LINE_BYTES):
                drive_soft_prefetch(env, (line,))
                env.icache_ecc_agent.wait_resident(line, max_cycles=1024)
            env.step(8)
        masks = resident_masks(env, loop.base, loop.lines)
        assert all(masks[:-1]) and not masks[-1], {"pattern": pattern, "waymasks": masks}
        env.icache_agent.configure(
            hit_latency=8, miss_latency=miss_latency, miss_rate=1.0, seed=seed, back_to_back_rate=0.0,
        )
        env.backend_model.inject_redirect(loop.last_line + loop.offsets[0], "prefetchpipe-p03-gate", delay_cycles=0)
        return masks

    with stall_backend(env, cycles=96):
        assert not env.icache_agent.pending
        env.icache_agent.configure(
            hit_latency=8, miss_latency=miss_latency, miss_rate=1.0, seed=seed, back_to_back_rate=0.0,
        )
        # Preserve trained predictions and fence before the target acceptance.
        with env.component_fence_i(reason="prefetchpipe-p03-cold"):
            env.step(1)
        env.step(2)
        masks = resident_masks(env, loop.base, loop.lines)
        assert not any(masks), {"pattern": pattern, "waymasks": masks}
    return masks


def _same_line_pair_start(samples: Sequence[Sample], pairs: SameLinePairs, *, start: int = 0) -> int | None:
    """Find the first accepted pair from the supplied program, regardless of its H/M result."""
    for index in range(start, len(samples)):
        sample = samples[index]
        if (
            sample["ftq_valid"] and sample["ftq_ready"] and sample["pf_enable"]
            and sample["two_prefetch"] == _SAME_LINE
            and sample["req0_source"] == sample["req1_source"] == _FDIP
            and not (sample["req0_cross_line"] or sample["req1_cross_line"])
            and (sample["req0_addr"] << 1, sample["req1_addr"] << 1) in pairs
        ):
            return index
    return None


def _same_line_transaction(
    samples: Sequence[Sample], pairs: SameLinePairs, *, first_sample: int,
) -> Transaction | None:
    index = _same_line_pair_start(samples, pairs, start=first_sample)
    if index is None:
        return None
    return completed_dual_block(samples, index)


def _check_same_line_pair(transaction: Transaction, *, ends: tuple[int, int], mask: int, tp_id: str) -> dict:
    req, s1, s2 = transaction
    pcs = req["req0_addr"] << 1, req["req1_addr"] << 1
    identities = ftq_id(req, "req0"), ftq_id(req, "req1")
    line = pcs[0] & -LINE_BYTES
    vset = (line >> 6) & 0xFF
    context = {"tp_id": tp_id, "pcs": pcs, "ftq": identities, "line": line, "waymask": mask}
    assert all((pc & -LINE_BYTES) == line for pc in (*pcs, *ends)), context
    assert identities[0] != identities[1], context
    assert req["meta_valid"] and req["meta_ready"] and not req["meta_double"], context
    assert req["meta_set0"] == vset, context

    writes = [sample for sample in s1 if sample["way_valid"] and sample["way_ready"]]
    assert len(writes) == 1, {**context, "writes": writes}
    way = writes[0]
    assert way["block1_valid"], {**context, "way": way}
    assert (ftq_id(way, "way"), ftq_id(way, "way1")) == identities, {**context, "way": way}
    assert (way["way_set0"], way["way1_set0"]) == (vset, vset), {**context, "way": way}
    assert (way["way_mask0"], way["way1_mask0"]) == (mask, mask), {**context, "way": way}
    assert (way["way_ptag"], way["way1_ptag"]) == (line >> 12,) * 2, {**context, "way": way}
    assert not any(way[key] for key in ("way_exception", "way_pbmt", "way_mmio", "way1_pbmt", "way1_mmio")), {
        **context, "way": way,
    }

    miss_fires = [
        (sample["cycle"], sample["miss_block"] << 6, sample["miss_set"])
        for sample in s2 if sample["miss_valid"] and sample["miss_ready"]
    ]
    expected_misses = [] if mask else [(line, vset)]
    assert [(addr, index) for _, addr, index in miss_fires] == expected_misses, {
        **context, "miss_fires": miss_fires, "expected_misses": expected_misses,
    }
    assert "end_position" in req and "req1_end_position" in req, {**context, "request": req}
    positions = req["end_position"], req["req1_end_position"]
    actual_ends = tuple((pc & -32) + 2 * position for pc, position in zip(pcs, positions))
    assert actual_ends == ends, {**context, "end_pcs": actual_ends, "expected_ends": ends}
    banks = tuple(((pc - line) // 8, (end - line) // 8) for pc, end in zip(pcs, actual_ends))
    (first_start, first_end), (second_start, second_end) = banks
    return {
        **context,
        "end_pcs": actual_ends,
        "banks": banks,
        "bank_ranges_overlap": max(first_start, second_start) <= min(first_end, second_end),
        "vset": vset,
        "set_parity": vset & 1,
        "accept_cycle": req["cycle"],
        "waylookup_cycle": way["cycle"],
        "complete_cycle": s2[-1]["cycle"],
        "miss_fires": miss_fires,
    }


def _check_same_line_run(
    env, samples: Sequence[Sample], *, first_sample: int, loop: _SameLineLoop,
    pairs: SameLinePairs, masks: tuple[int, ...], pattern: str,
) -> dict:
    transaction = _same_line_transaction(samples, pairs, first_sample=first_sample)
    assert transaction is not None
    request, _, _ = transaction
    pcs = request["req0_addr"] << 1, request["req1_addr"] << 1
    line = pcs[0] & -LINE_BYTES
    evidence = _check_same_line_pair(
        transaction, ends=pairs[pcs], mask=masks[(line - loop.base) // LINE_BYTES], tp_id=P03_TP_IDS[pattern],
    )
    if pattern == "MM":
        stats = env.icache_agent.get_stats()
        assert not any(
            loop.base <= beat["address"] < loop.base + loop.lines * LINE_BYTES
            and samples[0]["cycle"] <= beat["cycle"] <= evidence["complete_cycle"]
            for beat in stats["response_records"]
        ), {"reason": "refill before completion of the cold pair", **evidence}
        assert not any(
            request["address"] == line and samples[0]["cycle"] <= request["cycle"] < evidence["accept_cycle"]
            for request in stats["request_records"]
        ), {"reason": "older target refill request at SameLine acceptance", **evidence}
    return evidence


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize(
    "pattern",
    [pytest.param(pattern, id=tp_id, marks=pytest.mark.funcov_tps(tp_id))
     for pattern, tp_id in P03_TP_IDS.items()],
)
@pytest.mark.parametrize("case_ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_prefetchpipe_p03_dual_block_same_line_single_single_random(env, pattern, case_ordinal, record_property):
    case = RandomDutCase(
        env,
        scenario_label=f"prefetchpipe-p03-{pattern.lower()}-dual-block-same-line-single-single",
        ordinal=case_ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0001),
    )
    base = CACHEABLE_BASE + LINE_BYTES * case.rng.randrange(53)
    offset0 = case.rng.randrange(0, 16, 2)
    offset1 = case.rng.randrange(32, 48, 2)
    end0 = case.rng.randrange(offset0 + 4, 28, 2)
    end1 = case.rng.randrange(offset1 + 4, 60, 2)
    loop = _SameLineLoop(base, (offset0, offset1), (end0, end1))
    latency = case.rng.choice((96, 112, 128, 144))
    case.record({
        "tp_id": P03_TP_IDS[pattern], "pattern": pattern, "base": base,
        "offsets": loop.offsets, "ends": loop.ends, "miss_latency": latency,
    })
    seed = case.seed
    pairs = loop.pairs(exclude_last_line=pattern == "HH")
    tp_id = P03_TP_IDS[pattern]
    case.initialize(_same_line_init_config(env.config, loop, seed))
    with case.capture(sample_dual_prefetchpipe_cycle) as training:
        case.wait_until(
            training, lambda samples: _trained_same_line_loop(env, loop, samples),
            max_cycles=2048, label=f"{tp_id} seed {seed:#x} trained and resident SameLine loop",
        )
    with case.capture(sample_dual_prefetchpipe_cycle) as samples:
        masks = _prepare_same_line_pattern(env, loop, pattern=pattern, seed=seed, miss_latency=latency)
        first_sample = len(samples)
        case.wait_until(
            samples, lambda current: _same_line_transaction(current, pairs, first_sample=first_sample) is not None,
            max_cycles=1024, label=f"{tp_id} seed {seed:#x} completed SameLine pair",
        )
        evidence = _check_same_line_run(
            env, samples, first_sample=first_sample, loop=loop, pairs=pairs, masks=masks, pattern=pattern,
        )
    case.assert_clean()
    record_property("icache_prefetchpipe", {**evidence, "seed": case.seed})
