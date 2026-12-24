"""Replayable randomized DUT coverage for PrefetchPipe scenarios P05 through P19."""

from __future__ import annotations

import os
from collections import Counter
from dataclasses import dataclass

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.random_regression import read_seed
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    CNOP,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    build_idle_loop_program,
    drive_soft_prefetch,
    ftq_id,
    make_program_init_config,
    redirect_from_live_cfi,
    resident_masks,
    sample_dual_fdip,
    sample_mixed_prefetchpipe_flow,
    sample_prefetchpipe_flow,
    stall_backend,
)
from tests.py.support.instructions import encode_c_j, encode_jal_x0


_TILE_BYTES = 8 * LINE_BYTES
_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")
_DOUBLE = ("HH", "HM", "MH", "MM")
_HARDWARE_SHAPES = {
    "P05": (((52, 68), (12, 20)), 1),
    "P06": (((52, 68), (52, 68)), 1),
    "P07": (((52, 68), (80, 88)), 2),
    "P08": (((80, 88), (52, 68)), 4),
    "P09": (((4, 12), (84, 92)), 8),
    "P10": (((4, 12), (212, 220)), 8),
}
_MIXED_SHAPES = {
    "P15": ((12, 20), 36, 1),
    "P16": ((52, 68), 22, 1),
    "P17": ((52, 68), 90, 2),
    "P18": ((12, 20), 90, 8),
    "P19": ((12, 20), 218, 8),
}
_TP_IDS = {
    **{f"P{group:02d}": tuple(f"CCH-IC-FLOW-{index:03d}" for index in range(first, first + 4))
       for group, first in zip(range(5, 11), (13, 17, 21, 25, 29, 33))},
    "P11": ("CCH-IC-FLOW-037", "CCH-IC-FLOW-038"),
    "P12": ("CCH-IC-FLOW-039", "CCH-IC-FLOW-040"),
    **{f"P{group:02d}": tuple(f"CCH-IC-FLOW-{index:03d}" for index in range(first, first + count))
       for group, first, count in ((13, 41, 4), (14, 45, 4), (15, 49, 2),
                                  (16, 51, 4), (17, 55, 4), (18, 59, 4), (19, 63, 4))},
}


@dataclass(frozen=True)
class _Case:
    group: str
    tp_id: str
    pattern: str

    @property
    def node_id(self):
        return f"{self.tp_id}-{self.pattern}"


_CASES = tuple(
    _Case(group, tp_id, pattern)
    for group, ids in _TP_IDS.items()
    for tp_id, pattern in zip(ids, (("H", "M") if len(ids) == 2 else _DOUBLE))
)


@dataclass(frozen=True)
class _Block:
    pc: int
    end: int

    @property
    def lines(self):
        return tuple(range(self.pc & -LINE_BYTES, (self.end & -LINE_BYTES) + LINE_BYTES, LINE_BYTES))

    @property
    def banks(self):
        return tuple(
            ((max(self.pc, line) - line) // 8, (min(self.end, line + 62) - line) // 8)
            for line in self.lines
        )


@dataclass(frozen=True)
class _Loop:
    image: ProgramImage
    groups: tuple[tuple[_Block, ...], ...]
    gate: int


def _layout(case: _Case, *, base: int, shift: int = 0) -> _Loop:
    if case.group not in _HARDWARE_SHAPES:
        raise ValueError(f"{case.group} is not an FDIP-only shape")
    offsets, _ = _HARDWARE_SHAPES[case.group]
    if case.group == "P06":
        start, end = offsets[0]
        block = _Block(base + start + shift, base + end + shift)
        # Two successive iterations of the same cross-line block can share
        # both cachelines while carrying independent FTQ identities.
        # Cold cross-line entry blocks occupy the prefetch pipeline while
        # the predictor queues two iterations of the measured block.
        entry_blocks = tuple(
            _Block(base + line * LINE_BYTES + 56, base + (line + 1) * LINE_BYTES + 4)
            for line in range(2, 10, 2)
        )
        payload_size = entry_blocks[-1].lines[-1] + LINE_BYTES - base
        assert base % 4096 + payload_size <= 4096
        payload = bytearray(CNOP.to_bytes(2, "little") * (payload_size // 2))
        path = (*entry_blocks, block)
        for entry, successor in zip(path, (*path[1:], block)):
            offset = entry.end - base
            payload[offset:offset + 2] = encode_c_j(successor.pc - entry.end).to_bytes(2, "little")
        return _Loop(ProgramImage(bytes(payload), base), ((block, block),), entry_blocks[0].pc)
    groups = tuple(
        tuple(_Block(base + tile * _TILE_BYTES + start + shift, base + tile * _TILE_BYTES + end + shift)
              for start, end in offsets)
        for tile in range(6)
    )
    first_line_parity = (offsets[0][0] // LINE_BYTES) & 1
    bridge_line = 6 if first_line_parity == 0 else 5
    bridges = tuple(
        _Block(base + tile * _TILE_BYTES + bridge_line * LINE_BYTES,
               base + tile * _TILE_BYTES + bridge_line * LINE_BYTES + 12)
        for tile in range(6)
    )
    path = tuple(block for pair, bridge in zip(groups, bridges) for block in (*pair, bridge))
    image_base = base
    payload = bytearray(CNOP.to_bytes(2, "little") * (6 * _TILE_BYTES // 2))
    for index, block in enumerate(path):
        successor = path[(index + 1) % len(path)]
        offset = block.end - image_base
        delta = successor.pc - block.end
        if index == len(path) - 1:
            # Only the bridge wraps around the full training image.
            payload[offset:offset + 4] = encode_jal_x0(delta).to_bytes(4, "little")
        else:
            payload[offset:offset + 2] = encode_c_j(delta).to_bytes(2, "little")
    assert base % 4096 + len(payload) <= 4096
    return _Loop(ProgramImage(bytes(payload), image_base), groups, bridges[-1].pc)


def _lines(blocks):
    return tuple(sorted({line for block in blocks for line in block.lines}))


def _vset(line):
    return (line >> 6) & 0xFF


def _init(env, *, seed, loop=None, miss_latency=8, reset_vector=None):
    images = (loop.image, ProgramImage(build_idle_loop_program(), PARK_PC)) if loop else (
        ProgramImage(build_idle_loop_program(), PARK_PC),
    )
    if reset_vector is None:
        reset_vector = loop.groups[0][0].pc if loop else PARK_PC
    return make_program_init_config(
        env.config,
        reset_vector=reset_vector,
        images=images,
        icache_parameters={
            "hit_latency": 8,
            "miss_latency": miss_latency,
            "miss_rate": 1.0,
            "seed": seed,
            "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    )


def _train(case: DirectedDutCase, loop: _Loop, *, label: str, seed: int, bind_redirects: bool = False):
    env = case.env
    # Hardware-pair loops re-enter through a cold bridge. The mixed loop
    # enters directly at its measured FDIP PC.
    reset_vector = loop.gate if len(loop.groups[0]) == 2 else loop.groups[0][0].pc
    case.initialize(_init(env, seed=seed, loop=loop, reset_vector=reset_vector))
    with case.capture(sample_dual_fdip) as samples:
        case.wait_until(
            samples,
            lambda current: _all_blocks_seen(current, loop) and not env.icache_agent.pending,
            max_cycles=4096,
            label=f"{label} trained FDIP sequence",
        )
    if bind_redirects:
        redirect_from_live_cfi(env, PARK_PC, f"{label}-park")
    else:
        env.backend_model.inject_redirect(PARK_PC, f"{label}-park", delay_cycles=0)
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)
    with env.component_fence_i(reason=f"{label}-clear-target-lines"):
        env.step(1)
    env.step(8)
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)


def _all_blocks_seen(samples, loop):
    expected = {(block.pc, block.end) for pair in loop.groups for block in pair}
    observed = set()
    for sample in samples[-256:]:
        if not (sample["ftq_valid"] and sample["ftq_ready"]):
            continue
        for slot, key in enumerate(("end_position", "req1_end_position")):
            if key in sample:
                pc = sample[f"req{slot}_addr"] << 1
                observed.add((pc, (pc & -32) + 2 * sample[key]))
    return expected <= observed


def _prepare_residency(env, groups, pattern, *, software_only=False):
    if software_only and "H" not in pattern:
        masks = {line: resident_masks(env, line, 1)[0] for line in _lines(
            tuple(block for blocks in groups for block in blocks)
        )}
        assert not any(masks.values()), {"pattern": pattern, "waymasks": masks}
        assert not any(entry.addr in masks for entry in env.icache_agent.pending)
        return masks
    rows = {}
    with stall_backend(env, cycles=32):
        for blocks in groups:
            target_rows = _lines(blocks)
            assert len(target_rows) == len(pattern), {"pattern": pattern, "rows": target_rows}
            for line, state in zip(target_rows, pattern):
                assert line not in rows or rows[line] == state
                if line not in rows and state == "H":
                    drive_soft_prefetch(env, (line,))
                    env.icache_ecc_agent.wait_resident(line, max_cycles=1024)
                rows[line] = state
        env.step(8)
    masks = {line: resident_masks(env, line, 1)[0] for line in rows}
    assert {line: "H" if mask else "M" for line, mask in masks.items()} == rows
    assert not any(entry.addr in masks for entry in env.icache_agent.pending)
    return masks


def _find_transaction(samples, groups, layout, sources):
    by_pc = {tuple(block.pc for block in blocks): blocks for blocks in groups}
    for index, request in enumerate(samples):
        if not (request["ftq_valid"] and request["ftq_ready"] and request["pf_enable"]):
            continue
        if request["two_prefetch"] != layout:
            continue
        pcs = tuple(request[f"req{slot}_addr"] << 1 for slot in range(len(sources)))
        if pcs not in by_pc or tuple(
            request[f"req{slot}_source"] for slot in range(len(sources))
        ) != sources:
            continue
        if any(source == 0 and _request_end(request, slot, pc) != by_pc[pcs][slot].end
               for slot, (pc, source) in enumerate(zip(pcs, sources))):
            continue
        if any(bool(request[f"req{slot}_cross_line"]) != (len(block.lines) == 2)
               for slot, block in enumerate(by_pc[pcs])):
            continue
        transaction = _completed_request(samples, index, dual=sources == (0, 0))
        if transaction is not None:
            return by_pc[pcs], transaction
    return None


def _completed_request(samples, request_index, *, dual):
    request = samples[request_index]
    first_identity = ftq_id(request, "req0")
    s1_samples = []
    for index in range(request_index + 1, len(samples)):
        sample = samples[index]
        if sample["flush"] or sample["s1_flush"]:
            return None
        s1_samples.append(sample)
        if sample["s1_to_s2"]:
            if ftq_id(sample, "s1") != first_identity:
                return None
            if dual and ftq_id(sample, "s1_req1") != ftq_id(request, "req1"):
                return None
            s2_samples = []
            for later in samples[index + 1:]:
                if later["flush"] or not later["s2_valid"]:
                    break
                s2_samples.append(later)
                if later["s2_fire"]:
                    return request, s1_samples, s2_samples
            return None
    return None


def _request_end(request, slot, pc):
    key = ("end_position", "req1_end_position")[slot]
    if key not in request:
        return None
    return (pc & -32) + 2 * request[key]


def _check_transaction(point, case, transaction, masks, sources, layout, start_cycle):
    blocks, (request, s1_samples, s2_samples) = transaction
    rows = _lines(blocks)
    context = {
        "tp_id": point.tp_id,
        "pattern": point.pattern,
        "pcs": tuple(block.pc for block in blocks),
        "lines": rows,
        "waymasks": {line: masks[line] for line in rows},
    }
    meta_rows = tuple(block.lines[0] for block in blocks) if layout == 8 else rows
    assert request["meta_valid"] and request["meta_ready"], context
    assert request["meta_double"] == (len(meta_rows) == 2), context
    assert (request["meta_set0"], request["meta_set1"])[:len(meta_rows)] == tuple(map(_vset, meta_rows)), context
    stage1 = s1_samples[-1]
    assert not stage1["itlb_pbmt"], {**context, "s1": stage1}
    assert tuple(stage1[f"meta_mask{port}"] for port in range(len(meta_rows))) == tuple(
        masks[line] for line in meta_rows
    ), {**context, "meta_rows": meta_rows, "s1": stage1}
    assert not any(sample["s2_exception"] or sample["s2_mmio"] for sample in s2_samples), context
    assert not stage1["way_exception"] and not stage1["way_mmio"] and not stage1["way_pbmt"], {
        **context, "waylookup": stage1,
    }
    hardware_count = sources.count(0)
    way_writes = [sample for sample in s1_samples if sample["way_valid"] and sample["way_ready"]]
    assert len(way_writes) == int(hardware_count > 0), {**context, "way_writes": way_writes}
    if way_writes:
        assert bool(way_writes[0]["block1_valid"]) == (hardware_count == 2), {
            **context, "way": way_writes[0],
        }
    for slot, block in enumerate(blocks[:hardware_count]):
        way = way_writes[0]
        prefix = ("way", "way1")[slot]
        assert ftq_id(way, prefix) == ftq_id(request, f"req{slot}"), {**context, "way": way}
        assert way[f"{prefix}_ptag"] == block.pc >> 12, {**context, "way": way}
        assert not way[f"{prefix}_pbmt"] and not way[f"{prefix}_mmio"], {**context, "way": way}
        for port, line in enumerate(block.lines):
            assert (way[f"{prefix}_set{port}"], way[f"{prefix}_mask{port}"]) == (
                _vset(line), masks[line]
            ), {**context, "way": way}

    miss_fires = [(sample["miss_block"] << 6, sample["miss_set"])
                  for sample in s2_samples if sample["miss_valid"] and sample["miss_ready"]]
    expected_misses = [(line, _vset(line)) for line in rows if not masks[line]]
    assert Counter(miss_fires) == Counter(expected_misses), {
        **context, "miss_fires": miss_fires, "expected_misses": expected_misses,
    }
    stats = case.env.icache_agent.get_stats()
    older = [event for event in stats["request_records"]
             if event["address"] in rows and start_cycle <= event["cycle"] < request["cycle"]]
    early = [event for event in stats["response_records"]
             if event["address"] in rows and start_cycle <= event["cycle"] <= s2_samples[-1]["cycle"]]
    assert not older and not early, {**context, "older_requests": older, "early_responses": early}
    return {
        **context,
        "ends": tuple(block.end for block in blocks),
        "bank_ranges": tuple(block.banks for block in blocks),
        "meta_rows": meta_rows,
        "sources": sources,
        "set_parity": tuple(_vset(line) & 1 for line in rows),
        "accept_cycle": request["cycle"],
        "complete_cycle": s2_samples[-1]["cycle"],
        "miss_fires": miss_fires,
    }


def _hardware_case(point, case, env, *, base, shift, seed, latency):
    _, layout = _HARDWARE_SHAPES[point.group]
    loop = _layout(point, base=base, shift=shift)
    _train(case, loop, label=point.tp_id, seed=seed, bind_redirects=point.group == "P06")
    masks = _prepare_residency(env, loop.groups, point.pattern)
    env.icache_agent.configure(hit_latency=8, miss_latency=latency, miss_rate=1.0,
                               seed=seed, back_to_back_rate=0.0)
    with case.capture(sample_prefetchpipe_flow) as samples:
        start_cycle = env.current_cycle
        if point.group == "P06":
            redirect_from_live_cfi(env, loop.gate, f"{point.tp_id}-gate", source_pc=PARK_PC)
        else:
            env.backend_model.inject_redirect(loop.gate, f"{point.tp_id}-gate", delay_cycles=0)
        case.wait_until(
            samples,
            lambda current: _find_transaction(current, loop.groups, layout, (0, 0)) is not None,
            max_cycles=1024,
            label=f"{point.tp_id} accepted dual FDIP request",
        )
        evidence = _check_transaction(
            point, case, _find_transaction(samples, loop.groups, layout, (0, 0)),
            masks, (0, 0), layout, start_cycle
        )
    case.assert_clean()
    return evidence


def _software_case(point, case, env, *, base, shift, seed, latency):
    number = int(point.group[1:])
    if number in (11, 12, 13, 14):
        offsets = {
            11: (10,), 12: (10, 30), 13: (10, 84), 14: (10, 212),
        }[number]
        blocks = tuple(_Block(base + offset + shift, base + offset + shift) for offset in offsets)
        sources = (1,) * len(blocks)
        layout = {11: 0, 12: 1, 13: 8, 14: 8}[number]
        groups = (blocks,)
        loop = None
    else:
        hardware_shape, software_offset, layout = _MIXED_SHAPES[point.group]
        hardware = _Block(base + hardware_shape[0] + shift, base + hardware_shape[1] + shift)
        software = _Block(base + software_offset + shift, base + software_offset + shift)
        blocks = (hardware, software)
        sources = (0, 1)
        groups = (blocks,)
        loop = _single_hardware_loop(hardware)
    if loop is None:
        case.initialize(_init(env, seed=seed, reset_vector=PARK_PC))
        env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)
    else:
        _train(case, loop, label=point.tp_id, seed=seed)
    masks = _prepare_residency(env, groups, point.pattern, software_only=loop is None)
    env.icache_agent.configure(hit_latency=8, miss_latency=latency, miss_rate=1.0,
                               seed=seed, back_to_back_rate=0.0)
    sampler = sample_prefetchpipe_flow if loop is None else sample_mixed_prefetchpipe_flow
    with case.capture(sampler) as samples:
        start_cycle = env.current_cycle
        if loop is None:
            drive_soft_prefetch(env, (block.pc for block in blocks))
        else:
            env.backend_model.inject_redirect(blocks[0].pc, f"{point.tp_id}-mixed", delay_cycles=0)
            # Enqueue the soft request alongside the FTQ entry so both
            # sources are available to PrefetchQueue when that entry becomes visible.
            case.wait_until(
                samples,
                lambda current: bool(current) and current[-1]["ftq_enqueue"]
                and current[-1]["enqueue_pc"] << 1 == blocks[0].pc,
                max_cycles=64,
                label=f"{point.tp_id} FTQ entry for the mixed prefetch",
            )
            drive_soft_prefetch(env, (blocks[1].pc,))
        case.wait_until(
            samples,
            lambda current: _find_transaction(current, groups, layout, sources) is not None,
            max_cycles=1024,
            label=f"{point.tp_id} accepted software prefetch request",
        )
        evidence = _check_transaction(
            point, case, _find_transaction(samples, groups, layout, sources),
            masks, sources, layout, start_cycle
        )
    case.assert_clean()
    return evidence


def _single_hardware_loop(block):
    image_base = block.pc & -LINE_BYTES
    bridge = _Block(image_base + 5 * LINE_BYTES, image_base + 5 * LINE_BYTES + 12)
    payload = bytearray(CNOP.to_bytes(2, "little") * (6 * LINE_BYTES // 2))
    payload[block.end - image_base:block.end - image_base + 2] = encode_c_j(
        block.pc - block.end
    ).to_bytes(2, "little")
    payload[bridge.end - image_base:bridge.end - image_base + 2] = encode_c_j(
        block.pc - bridge.end
    ).to_bytes(2, "little")
    return _Loop(ProgramImage(bytes(payload), image_base), ((block,),), bridge.pc)


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1",
                       reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _run_case(point, case, env, *, base=CACHEABLE_BASE, shift=0, seed=0x5C01, latency=112):
    evidence = _hardware_case(point, case, env, base=base, shift=shift, seed=seed, latency=latency) \
        if point.group in _HARDWARE_SHAPES else _software_case(
            point, case, env, base=base, shift=shift, seed=seed, latency=latency
        )
    return evidence


@pytest.mark.parametrize(
    "point",
    [pytest.param(point, id=point.node_id, marks=pytest.mark.funcov_tps(point.tp_id))
     for point in _CASES],
)
@pytest.mark.parametrize("case_ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_prefetchpipe_p05_p19_flow_random(env, point: _Case, case_ordinal: int, record_property):
    case = RandomDutCase(
        env,
        scenario_label=f"prefetchpipe-{point.group.lower()}-{point.pattern.lower()}-flow",
        ordinal=case_ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0001),
    )
    base = CACHEABLE_BASE + case.rng.randrange(16) * LINE_BYTES
    shift = case.rng.choice((0, 2))
    latency = case.rng.choice((96, 112, 128, 144))
    case.record({
        "tp_id": point.tp_id,
        "pattern": point.pattern,
        "base": base,
        "offset_delta": shift,
        "refill_latency": latency,
    })
    evidence = _run_case(
        point, case, env, base=base, shift=shift, seed=case.seed, latency=latency
    )
    record_property("icache_prefetchpipe", {
        "tp_id": point.tp_id,
        "pattern": point.pattern,
        "seed": case.seed,
        **evidence,
    })
