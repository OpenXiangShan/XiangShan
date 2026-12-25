"""Replayable randomized DUT coverage for MainPipe scenarios M01 through M16."""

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
    make_program_init_config,
    redirect_from_live_cfi,
    resident_masks,
    sample_dual_fdip,
    sample_mainpipe_cycle,
)
from tests.py.support.instructions import encode_c_j, encode_jal_x0


_TILE_BYTES = 8 * LINE_BYTES
_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")
_PATTERNS = {
    "M01": ("H", "M"),
    "M02": ("HH", "HM", "MH", "MM"),
    "M03": ("H", "M"),
    **{f"M{number:02d}": ("HH", "HM", "MH", "MM") for number in range(4, 12)},
    "M12": ("HHH", "HHM", "HMH", "MHH", "MHM"),
    "M13": ("HHH", "HHM", "HMH", "MHH", "MHM"),
    "M14": ("HHH", "HHM", "HMH", "HMM", "MHH", "MHM", "MMH", "MMM"),
    "M15": ("HHH", "HHM", "HMH", "HMM", "MHH", "MHM", "MMH", "MMM"),
    "M16": ("HHHH", "HHHM", "HHMH", "HHMM", "HMHH", "HMMH", "MHHH", "MHHM", "MMHH"),
}
_FIRST_IDS = {
    "M01": 67, "M02": 69, "M03": 73, "M04": 75, "M05": 79, "M06": 83,
    "M07": 87, "M08": 91, "M09": 95, "M10": 99, "M11": 103, "M12": 107,
    "M13": 112, "M14": 117, "M15": 125, "M16": 133,
}
_WINDOWS = {
    "M01": ((12, 20),),
    "M02": ((52, 68),),
    "M03": ((4, 12), (20, 28)),
    "M04": ((12, 20), (52, 68)),
    "M05": ((52, 68), (12, 20)),
    "M06": ((52, 68), (52, 68)),
    "M07": ((52, 68), (80, 88)),
    "M08": ((80, 88), (52, 68)),
    "M09": ((4, 12), (84, 92)),
    "M10": ((4, 12), (212, 220)),
    "M11": ((4, 12), (148, 156)),
    "M12": ((52, 64), (100, 132)),
    "M13": ((52, 68), (-12, 4)),
    "M14": ((20, 28), (172, 196)),
    "M15": ((52, 68), (148, 156)),
    "M16": ((56, 64), (184, 192)),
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
    _Case(group, f"CCH-IC-FLOW-{index:03d}", pattern)
    for group, patterns in _PATTERNS.items()
    for index, pattern in zip(range(_FIRST_IDS[group], _FIRST_IDS[group] + len(patterns)), patterns)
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
        return tuple(sum(1 << bank for bank in range(
            (max(self.pc, line) - line) // 8, (min(self.end, line + 62) - line) // 8 + 1
        )) for line in self.lines)


@dataclass(frozen=True)
class _Loop:
    image: ProgramImage
    groups: tuple[tuple[_Block, ...], ...]
    gate: int


def _build_loop(point, *, base=CACHEABLE_BASE, shift=0):
    windows = _WINDOWS[point.group]
    if point.group == "M13":
        base += LINE_BYTES
    if point.group == "M06":
        start, end = windows[0]
        block = _Block(base + start + shift, base + end + shift)
        # The CSV permits both requests to be successive iterations of the
        # same cross-line loop. This gives both FTQ entries a legal end PC.
        gate = base + 6 * LINE_BYTES
        payload = bytearray(CNOP.to_bytes(2, "little") * (7 * LINE_BYTES // 2))
        for source, target in ((block.end, block.pc), (gate, block.pc)):
            offset = source - base
            payload[offset:offset + 2] = encode_c_j(target - source).to_bytes(2, "little")
        return _Loop(ProgramImage(bytes(payload), base), ((block, block),), gate)
    groups = tuple(
        tuple(_Block(base + tile * _TILE_BYTES + start + shift,
                     base + tile * _TILE_BYTES + end + shift) for start, end in windows)
        for tile in range(6)
    )
    first_line = windows[0][0] // LINE_BYTES
    bridge_line = 6 if first_line % 2 == 0 else 5
    bridges = tuple(
        _Block(base + tile * _TILE_BYTES + bridge_line * LINE_BYTES,
               base + tile * _TILE_BYTES + bridge_line * LINE_BYTES + 12)
        for tile in range(6)
    )
    path = tuple(block for group, bridge in zip(groups, bridges) for block in (*group, bridge))
    image_base = base - LINE_BYTES if point.group == "M13" else base
    payload = bytearray(CNOP.to_bytes(2, "little") * (6 * _TILE_BYTES // 2 + (LINE_BYTES // 2 if image_base < base else 0)))
    for index, block in enumerate(path):
        target = path[(index + 1) % len(path)]
        for pc in range(block.pc, block.end, 2):
            # Distinguishable C.LI x5 payload per halfword while training the
            # same control-flow layout. C.J remains the measured block tail.
            imm = (pc // 2) % 61 - 30
            c_li = 0x4281 | ((imm & 0x20) << 7) | ((imm & 0x1F) << 2)
            pos = pc - image_base
            payload[pos:pos + 2] = c_li.to_bytes(2, "little")
        offset = block.end - image_base
        delta = target.pc - block.end
        if index == len(path) - 1:
            # The final bridge is outside the measured request pair.
            payload[offset:offset + 4] = encode_jal_x0(delta).to_bytes(4, "little")
        else:
            payload[offset:offset + 2] = encode_c_j(delta).to_bytes(2, "little")
    assert image_base % 4096 + len(payload) <= 4096
    return _Loop(ProgramImage(bytes(payload), image_base), groups, bridges[-1].pc)


def _rows(blocks):
    return tuple(sorted({line for block in blocks for line in block.lines}))


def _state_map(point, blocks):
    rows = _rows(blocks)
    if point.group == "M03":
        assert len(rows) == 1
        return {rows[0]: point.pattern}
    assert len(rows) == len(point.pattern), {"tp_id": point.tp_id, "rows": rows, "pattern": point.pattern}
    return dict(zip(rows, point.pattern))


def _observe_training(case, loop, *, seed):
    env = case.env
    case.initialize(make_program_init_config(
        env.config,
        reset_vector=loop.gate,
        images=(loop.image, ProgramImage(build_idle_loop_program(), PARK_PC)),
        icache_parameters={
            "hit_latency": 8, "miss_latency": 8, "miss_rate": 1.0,
            "seed": seed, "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    ))
    with case.capture(sample_dual_fdip) as samples:
        case.wait_until(
            samples,
            lambda current: _all_blocks_seen(current, loop) and not env.icache_agent.pending
            and sum(obs.pc == loop.gate for obs in env.monitor.observations) >= 1,
            max_cycles=4096,
            label=f"{loop.gate:#x} trained MainPipe instruction stream",
        )
    redirect_from_live_cfi(env, PARK_PC, "mainpipe-flow-park")
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)
    with env.component_fence_i(reason="mainpipe-flow-clear-residency"):
        env.step(1)
    env.step(8)
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)


def _all_blocks_seen(samples, loop):
    expected = {(block.pc, block.end) for group in loop.groups for block in group}
    observed = set()
    for sample in samples[-256:]:
        if not (sample["ftq_valid"] and sample["ftq_ready"]):
            continue
        for slot, key in enumerate(("end_position", "req1_end_position")):
            if key in sample:
                pc = sample[f"req{slot}_addr"] << 1
                observed.add((pc, (pc & -32) + 2 * sample[key]))
    return expected <= observed


def _read_conflicts(blocks, masks):
    if len(blocks) == 1:
        return ()
    return tuple(
        (left, right)
        for left, left_banks in zip(blocks[0].lines, blocks[0].banks)
        for right, right_banks in zip(blocks[1].lines, blocks[1].banks)
        if left != right and left_banks & right_banks and masks[left] == masks[right]
    )


def _prepare_residency(env, point, blocks):
    states = _state_map(point, blocks)
    # For the shared-line layouts, put the shared line in a different way
    # from its two neighbors. Other layouts separate the second block's ways.
    if point.group == "M12":
        other_way = set(blocks[0].lines) & set(blocks[1].lines)
    elif point.group == "M13":
        other_way = set(blocks[0].lines) ^ set(blocks[1].lines)
    elif len(blocks) == 2:
        other_way = set(blocks[1].lines) - set(blocks[0].lines)
    else:
        other_way = set()
    hits = tuple(line for line, state in states.items() if state == "H")
    aliases = tuple(line + 256 * LINE_BYTES for line in hits if line in other_way)
    # Populate the alternate ways first, then warm independent sets in
    # batches to limit FTQ buildup on the parking loop.
    for addresses in (aliases, hits):
        for start in range(0, len(addresses), 3):
            drive_soft_prefetch(env, addresses[start:start + 3])
        for address in addresses:
            env.icache_ecc_agent.wait_resident(address, max_cycles=1024)
    env.step(8)
    masks = {line: resident_masks(env, line, 1)[0] for line in states}
    assert {line: "H" if mask else "M" for line, mask in masks.items()} == states, {
        "tp_id": point.tp_id, "expected": states, "waymasks": masks,
    }
    assert not _read_conflicts(blocks, masks), {
        "tp_id": point.tp_id, "waymasks": masks, "conflicts": _read_conflicts(blocks, masks),
    }
    assert not any(entry.addr in states for entry in env.icache_agent.pending)
    return masks


def _vset(line):
    return (line >> 6) & 0xFF


def _find_accept(samples, blocks):
    for index, sample in enumerate(samples):
        if not (sample["ftq_valid"] and sample["ftq_ready"] and sample["way_valid"] and sample["way_ready"]):
            continue
        if bool(sample["real_two"]) != (len(blocks) == 2):
            continue
        if len(blocks) == 2 and not sample["req1_valid"]:
            continue
        if all(
            sample[f"req{slot}_pc"] << 1 == block.pc
            and (block.pc & -32) + 2 * sample[f"req{slot}_end"] == block.end
            for slot, block in enumerate(blocks)
        ):
            return index
    return None


def _find_delivery(samples, accepted_index):
    for index in range(accepted_index + 1, len(samples)):
        sample = samples[index]
        if sample["s1_flush"] or sample["toifu_valid"] and sample["toifu_ready"]:
            return index
    return None


def _check_s0(point, accepted, blocks, masks):
    context = {"tp_id": point.tp_id, "pcs": tuple(block.pc for block in blocks), "sample": accepted}
    assert accepted["data_read_valid"] and accepted["data_read_ready"], context
    assert accepted["way_real_two"] == accepted["real_two"] == (len(blocks) == 2), context
    assert bool(accepted["data1_valid"]) == (len(blocks) == 2), context
    assert not accepted["way0_pbmt"] and accepted["way0_ptag"] == blocks[0].pc >> 12, context
    assert not _read_conflicts(blocks, masks), context
    for slot, block in enumerate(blocks):
        way = f"way{slot}"
        data = f"data{slot}"
        if slot == 1:
            assert accepted["way1_info_valid"], context
        assert not accepted[f"{way}_exception"] and not accepted[f"{way}_mmio"], context
        for port, line in enumerate(block.lines):
            expected = (_vset(line), masks[line])
            assert (accepted[f"{way}_set{port}"], accepted[f"{way}_mask{port}"]) == expected, context
            assert (accepted[f"{data}_set{port}"], accepted[f"{data}_mask{port}"]) == expected, context
            assert accepted[f"{data}_bank{port}"] == block.banks[port], context
        if len(block.lines) == 1:
            assert accepted[f"{data}_bank1"] == 0, context


def _check_delivery(point, accepted, delivery, blocks, image, corrupt):
    context = {"tp_id": point.tp_id, "accepted": accepted["cycle"], "delivery": delivery["cycle"]}
    assert delivery["s1_valid"] and delivery["s1_fire"] and not delivery["s1_flush"], context
    assert bool(delivery["toifu_req1_valid"]) == (len(blocks) == 2), context
    sizes = []
    rvc_map = 0
    bit = 0
    for slot, block in enumerate(blocks):
        identity = tuple(accepted[f"req{slot}_{field}"] for field in ("flag", "value"))
        for prefix in (f"s1_req{slot}", f"toifu_req{slot}"):
            assert tuple(delivery[f"{prefix}_{field}"] for field in ("flag", "value")) == identity, context
            assert delivery[f"{prefix}_pc"] << 1 == block.pc, context
        out = f"out{slot}"
        size = (block.end - block.pc) // 2 + 1
        sizes.append(size)
        assert delivery[f"{out}_size"] == size, context
        assert delivery[f"{out}_cfi_valid"] and delivery[f"{out}_cfi_offset"] == size - 1, context
        assert bool(delivery[f"{out}_cross_line"]) == (len(block.lines) == 2), context
        assert not delivery[f"{out}_exception"], context
        if slot == 0:
            assert delivery["out0_paddr"] << 1 == block.pc, context
            assert not delivery["out0_pbmt"] and not delivery["out0_mmio"], context
        for port in range(len(block.lines)):
            assert not corrupt[f"corrupt{slot}_{port}"], context
        for pc in range(block.pc, block.end + 2, 2):
            offset = pc - image.base_addr
            halfword = int.from_bytes(image.payload[offset:offset + 2], "little")
            shift = (pc % LINE_BYTES) * 8
            assert (delivery[f"{out}_data"] >> shift) & 0xFFFF == halfword, {**context, "pc": hex(pc)}
            rvc_map |= int(halfword & 3 != 3) << bit
            bit += 1
    assert delivery["first_range"] == (1 << sizes[0]) - 1, context
    assert delivery["total_range"] == (1 << sum(sizes)) - 1, context
    assert delivery["rvc_map"] == rvc_map, context


def _check_transaction(point, blocks, masks, samples, accepted_index, delivery_index, image):
    accepted = samples[accepted_index]
    delivery = samples[delivery_index]
    _check_s0(point, accepted, blocks, masks)
    _check_delivery(point, accepted, delivery, blocks, image, samples[delivery_index + 1])
    expected = {
        2 * slot + port: (line, _vset(line))
        for slot, block in enumerate(blocks)
        for port, line in enumerate(block.lines)
        if not masks[line]
    }
    misses = []
    refills = []
    seen_refills = set()
    wanted_rows = set(expected.values())
    for sample in samples[accepted_index + 1:delivery_index + 1]:
        if sample["toifu_valid"]:
            assert seen_refills == wanted_rows, {
                "tp_id": point.tp_id, "missing_refills": wanted_rows - seen_refills, "cycle": sample["cycle"],
            }
        if sample["miss_valid"] and sample["miss_ready"]:
            slots = [
                slot for slot in range(4)
                if sample[f"miss_slot{slot}_valid"] and sample[f"miss_slot{slot}_ready"]
            ]
            assert len(slots) == 1, {"tp_id": point.tp_id, "slots": slots, "cycle": sample["cycle"]}
            misses.append((slots[0], (sample["miss_block"] << 6, sample["miss_set"])))
        if sample["refill_valid"]:
            refill = (sample["refill_block"] << 6, sample["refill_set"])
            if refill in wanted_rows:
                assert Counter(misses) == Counter(expected.items()), {
                    "tp_id": point.tp_id, "early_refill": refill, "misses": misses,
                }
                assert refill not in seen_refills and not (sample["refill_corrupt"] or sample["refill_denied"])
                seen_refills.add(refill)
                refills.append((refill, sample["cycle"]))
    assert Counter(misses) == Counter(expected.items()), {
        "tp_id": point.tp_id, "miss_fires": misses, "expected": expected,
    }
    return {
        "tp_id": point.tp_id,
        "pattern": point.pattern,
        "pcs": tuple(block.pc for block in blocks),
        "ends": tuple(block.end for block in blocks),
        "waymasks": masks,
        "banks": tuple(block.banks for block in blocks),
        "set_parity": tuple(_vset(line) & 1 for line in _rows(blocks)),
        "miss_fires": misses,
        "refills": refills,
        "accept_cycle": accepted["cycle"],
        "delivery_cycle": delivery["cycle"],
    }


def _run_case(point, case, env, *, base, shift, seed, latency):
    loop = _build_loop(point, base=base, shift=shift)
    _observe_training(case, loop, seed=seed)
    blocks = loop.groups[0]
    masks = _prepare_residency(env, point, blocks)
    env.icache_agent.configure(hit_latency=8, miss_latency=latency, miss_rate=1.0,
                               seed=seed, back_to_back_rate=0.0)
    SetIcachePrefetch(False).run(env)
    env.step(8)
    with case.capture(sample_mainpipe_cycle) as samples:
        start_cycle = env.current_cycle
        entry = blocks[0].pc if len(blocks) == 1 else loop.gate
        redirect_from_live_cfi(env, entry, f"{point.tp_id}-measure", source_pc=PARK_PC)
        try:
            case.wait_until(
                samples, lambda current: _find_accept(current, blocks) is not None,
                max_cycles=1024, label=f"{point.tp_id} matching FTQ and WayLookup acceptance",
            )
        except AssertionError as error:
            candidates = Counter(
                (hex(sample["req0_pc"] << 1), sample["req0_end"], bool(sample["req1_valid"]),
                 hex(sample["req1_pc"] << 1), sample["req1_end"], bool(sample["real_two"]))
                for sample in samples
                if sample["ftq_valid"] and sample["ftq_ready"]
                and sample["req0_pc"] << 1 == blocks[0].pc
            )
            error.add_note(f"MainPipe accepts at target PC: {candidates}")
            raise
        accepted_index = _find_accept(samples, blocks)
        accepted_cycle = samples[accepted_index]["cycle"]
        request_records = env.icache_agent.get_stats()["request_records"]
        older = [event for event in request_records
                 if event["address"] in masks and start_cycle <= event["cycle"] < accepted_cycle]
        assert not older, {"tp_id": point.tp_id, "older_requests": older}
        case.wait_until(
            samples, lambda current: _find_delivery(current, accepted_index) is not None,
            max_cycles=1024, label=f"{point.tp_id} MainPipe delivery",
        )
        delivery_index = _find_delivery(samples, accepted_index)
        env.step(1)
        evidence = _check_transaction(point, blocks, masks, samples, accepted_index, delivery_index, loop.image)
    case.assert_clean()
    return evidence


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1",
                       reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize(
    "point",
    [pytest.param(point, id=point.node_id, marks=pytest.mark.funcov_tps(point.tp_id))
     for point in _CASES],
)
@pytest.mark.parametrize("case_ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_mainpipe_m01_m16_flow_random(env, point: _Case, case_ordinal: int, record_property):
    case = RandomDutCase(
        env,
        scenario_label=f"mainpipe-{point.group.lower()}-{point.pattern.lower()}-flow",
        ordinal=case_ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0101),
    )
    base = CACHEABLE_BASE + case.rng.randrange(8) * LINE_BYTES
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
    record_property("icache_mainpipe", {"seed": case.seed, **evidence})
