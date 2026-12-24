"""CCH-IC-DEGR-001–012: Data bank conflicts between two legal FTQ requests."""

from __future__ import annotations

from collections import Counter
from dataclasses import dataclass
import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE, CNOP, LINE_BYTES, PARK_PC, SetIcachePrefetch, drive_soft_prefetch,
    make_program_init_config, resident_masks, sample_mainpipe_cycle,
)
from tests.py.icache.directed_dut.test_mainpipe_m01_m16_flow import (
    _Block, _Loop, _check_delivery, _observe_training,
)
from tests.py.support.dut_support import read_dut_signal, run_until
from tests.py.support.instructions import encode_c_j, encode_jal_x0


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@dataclass(frozen=True)
class BankCase:
    number: int
    windows: tuple[tuple[int, int], tuple[int, int]]
    ways: tuple[int, ...]  # Ascending line address; -1 means cold.
    conflicts: tuple[str, ...]
    variant: str

    @property
    def tp_id(self):
        return f"CCH-IC-DEGR-{self.number:03d}"

    @property
    def node_id(self):
        return f"{self.tp_id}-{'_'.join(self.conflicts)}-{self.variant}"


def _cases():
    simple = (
        (1, ((4, 10), (56, 76)), "01", "shared-first"),
        (2, ((56, 76), (4, 10)), "10", "shared-first"),
        (3, ((56, 76), (120, 126)), "00", "first-tail-is-second-head"),
        (4, ((120, 126), (56, 76)), "00", "first-head-is-second-tail"),
        (5, ((0, 6), (64, 70)), "00", "bank0"),
        (5, ((24, 34), (96, 100)), "00", "different-start-bank"),
        (5, ((56, 62), (120, 126)), "00", "bank7"),
        (6, ((16, 24), (208, 216)), "00", "different-meta-bank"),
        (7, ((16, 24), (144, 152)), "00", "same-meta-bank"),
    )
    for number, windows, conflict, label in simple:
        for suffix, ways in (("HH", (0, 0)), ("MM", (-1, -1))):
            yield BankCase(number, windows, ways, (conflict,), f"{label}-{suffix}")

    multi = (
        (8, ((56, 70), (120, 134)), ((0, 1, "00"), (1, 2, "11"))),
        (9, ((120, 134), (56, 70)), ((0, 1, "00"), (1, 2, "11"))),
        (10, ((22, 40), (168, 210)), ((0, 1, "00"), (0, 2, "01"))),
        (11, ((168, 210), (22, 40)), ((0, 1, "00"), (0, 2, "10"))),
        (12, ((56, 70), (184, 198)), ((0, 2, "00"), (1, 3, "11"))),
    )
    for number, windows, pairs in multi:
        size = 4 if number == 12 else 3
        for left, right, conflict in pairs:
            for label, target_way in (("HH", 0), ("MM", -1)):
                ways = tuple(target_way if index in (left, right) else index % 2 + 1
                             for index in range(size))
                if size == 4:
                    # The two nonconflicting lines must have different ways.
                    ways = list(ways)
                    others = [index for index in range(size) if index not in (left, right)]
                    ways[others[0]], ways[others[1]] = 1, 2
                yield BankCase(number, windows, tuple(ways), (conflict,), label)
        both = tuple(item[2] for item in pairs)
        yield BankCase(number, windows, (0,) * size, both, "all-hit-same-way")
        yield BankCase(number, windows, (-1,) * size, both, "all-miss")
        if size == 4:
            yield BankCase(number, windows, (0, 1, 0, 1), both, "all-hit-different-ways")
            yield BankCase(number, windows, (0, -1, 0, -1), both, "head-hit")
            yield BankCase(number, windows, (-1, 0, -1, 0), both, "tail-hit")


BANK_CASES = tuple(_cases())


def bank_parameters():
    return [pytest.param(point, id=point.node_id, marks=pytest.mark.funcov_tps(point.tp_id))
            for point in BANK_CASES]


def build_pair_loop(windows, base, *, full_first_bridge=False):
    """Connect six pairs through short, legal C.J blocks for BPU training."""
    tile_size = 8 * LINE_BYTES
    groups = tuple(
        tuple(_Block(base + offset + start, base + offset + end) for start, end in windows)
        for offset in range(0, 6 * tile_size, tile_size)
    )
    image = bytearray(CNOP.to_bytes(2, "little") * (6 * tile_size // 2))
    bridges = tuple(_Block(base + i * tile_size + 6 * LINE_BYTES,
                           base + i * tile_size + 6 * LINE_BYTES + (62 if full_first_bridge and i == 0 else 12))
                    for i in range(6))
    path = tuple(block for group, bridge in zip(groups, bridges) for block in (*group, bridge))
    for index, block in enumerate(path):
        assert block.end < (block.pc & -32) + 64
        for pc in range(block.pc, block.end, 2):
            immediate = (pc // 2) % 32
            image[pc - base:pc - base + 2] = (0x4281 | (immediate << 2)).to_bytes(2, "little")
        delta = path[(index + 1) % len(path)].pc - block.end
        word = encode_c_j(delta) if index + 1 < len(path) else encode_jal_x0(delta)
        size = 2 if index + 1 < len(path) else 4
        image[block.end - base:block.end - base + size] = word.to_bytes(size, "little")
    assert base % 4096 + len(image) <= 4096
    return _Loop(ProgramImage(bytes(image), base), groups, bridges[-1].pc)


_PARK_LINES = 12


def degrade_init_config(env, loop, *, extra_images=()):
    # Distinct branch PCs keep the source identity unambiguous while we
    # prefetch several aliases into a trained set.
    park = bytearray(CNOP.to_bytes(2, "little") * (_PARK_LINES * LINE_BYTES // 2))
    for index in range(_PARK_LINES):
        offset = index * LINE_BYTES
        delta = LINE_BYTES if index < _PARK_LINES - 1 else -offset
        park[offset:offset + 4] = encode_jal_x0(delta).to_bytes(4, "little")
    return make_program_init_config(
        env.config, reset_vector=loop.gate,
        images=(loop.image, ProgramImage(bytes(park), PARK_PC), *extra_images),
        icache_parameters={"hit_latency": 8, "miss_latency": 8, "miss_rate": 1.0,
                           "seed": 0xD301, "back_to_back_rate": 0.0},
        before_release=(SetIcachePrefetch(True),),
    )


def redirect_from_park(env, target, label):
    model = env.backend_model

    def source():
        parked = [entry for entry in model._cfvec_queue
                  if PARK_PC <= entry.pc < PARK_PC + _PARK_LINES * LINE_BYTES and entry.path_state != "wrong"]
        key = lambda entry: (entry.pc, entry.ftq_flag, entry.ftq_value, entry.ftq_offset)
        counts = Counter(map(key, parked))
        return next((
            entry for entry in reversed(parked) if counts[key(entry)] == 1
            and entry.is_cfi and not entry.exception_marked and entry.path_state == "correct"
            and not model._ftq_ptr_is_stale_relative_to_commit(entry.ftq_flag, entry.ftq_value)
        ), None)

    assert run_until(env, lambda: source() is not None, max_cycles=128), "unique live parking CFI"
    entry = source()
    model.inject_redirect_from_cfvec(
        source_pc=entry.pc, source_ftq_flag=entry.ftq_flag, source_ftq_value=entry.ftq_value,
        source_ftq_offset=entry.ftq_offset, target_pc=target, reason=label, delay_cycles=0,
    )


def _probe(env, path):
    prefix = "Frontend_top.Frontend."
    return read_dut_signal(env, (prefix + path, "TOP." + prefix + path), required=True)


def sample_degrade(cycle, env):
    row = sample_mainpipe_cycle(cycle, env)
    way = "inner_icache.wayLookup."
    main = "inner_icache.mainPipe."
    row.update({
        "way_count": _probe(env, way + "numValidEntries"),
        "way_ptr": (_probe(env, way + "readPtr_flag") << 5) | _probe(env, way + "readPtr_value"),
        "way_enq": bool(_probe(env, "inner_icache.prefetcher.io_wayLookupWrite_valid") and _probe(env, way + "io_write_ready")),
        "s0_flush": _probe(env, main + "s0_flush"),
    })
    row["touches"] = tuple(
        (slot, port, _probe(env, main + f"io_replacerTouch_req_{slot}_{port}_bits_vSetIdx"),
         _probe(env, main + f"io_replacerTouch_req_{slot}_{port}_bits_way"))
        for slot in range(2) for port in range(2)
        if _probe(env, main + f"io_replacerTouch_req_{slot}_{port}_valid")
    )
    return row


def identity(row, prefix):
    return row[f"{prefix}_flag"], row[f"{prefix}_value"]


def _next_ftq(identity_bits, count):
    flag, index = identity_bits
    value = ((flag << 6) + index + count) % 128
    return value >> 6, value & 63


def check_consumption(row, after, count):
    assert row["real_two"] == row["way_real_two"] == row["data1_valid"] == (count == 2), row
    assert row["ftq_valid"] and row["ftq_ready"] and row["way_valid"] and row["way_ready"], row
    assert row["data_read_valid"] and row["data_read_ready"] and not row["s0_flush"], row
    assert identity(after, "req0") == _next_ftq(identity(row, "req0"), count), (row, after)
    assert after["way_ptr"] == (row["way_ptr"] + count) % 64, (row, after)


def block_matches(row, slot, block):
    pc = row[f"req{slot}_pc"] << 1
    return pc == block.pc and (pc & -32) + 2 * row[f"req{slot}_end"] == block.end


def _conflicts(blocks, masks):
    return tuple(
        f"{i}{j}"
        for i, (a, banks_a) in enumerate(zip(blocks[0].lines, blocks[0].banks))
        for j, (b, banks_b) in enumerate(zip(blocks[1].lines, blocks[1].banks))
        if ((a >> 6) & 0xFF) != ((b >> 6) & 0xFF) and banks_a & banks_b and masks[a] == masks[b]
    )


def _warm(env, expected):
    # The trained loop leaves replacement state behind after fence.i.
    # Four fresh tags reveal the per-set PLRU cycle using normal refills.
    for line, way in expected.items():
        if way < 0:
            continue
        observed_order = []
        for index in range(1, 5):
            address = line + index * 256 * LINE_BYTES
            drive_soft_prefetch(env, (address,))
            observed_order.append(env.icache_ecc_agent.wait_resident(address, max_cycles=512))
        assert sorted(observed_order) == [0, 1, 2, 3], observed_order
        for index in range(observed_order.index(way)):
            address = line + (index + 5) * 256 * LINE_BYTES
            drive_soft_prefetch(env, (address,))
            env.icache_ecc_agent.wait_resident(address, max_cycles=512)
        drive_soft_prefetch(env, (line,))
        assert env.icache_ecc_agent.wait_resident(line, max_cycles=512) == way
    env.step(8)
    masks = {line: resident_masks(env, line, 1)[0] for line in expected}
    assert masks == {line: 0 if way < 0 else 1 << way for line, way in expected.items()}, masks
    return masks


def _delivery(row, owner):
    return row["toifu_valid"] and row["toifu_ready"] and any(
        (slot == 0 or row["toifu_req1_valid"])
        and (identity(row, f"toifu_req{slot}"), row[f"toifu_req{slot}_pc"] << 1) == owner
        for slot in range(2)
    )


def check_first_block(point, rows, a_index, d_index, blocks, masks, image):
    accepted, delivered = rows[a_index], rows[d_index]
    check_consumption(accepted, rows[a_index + 1], 1)
    first = blocks[0]
    _check_delivery(point, accepted, delivered, (first,), image, rows[d_index + 1])
    expected_misses = {
        port: (line, (line >> 6) & 0xFF)
        for port, line in enumerate(first.lines) if not masks[line]
    }
    expected_touches = {
        (0, port, (line >> 6) & 0xFF, masks[line].bit_length() - 1)
        for port, line in enumerate(first.lines) if masks[line]
    }
    seen = set()
    misses, touches = [], []
    window = rows[a_index + 1:d_index + 1]
    for row in window:
        assert row["s1_valid"] and not row["s1_req1_valid"] and not row["s1_flush"], row
        assert not any(row[f"miss_slot{slot}_valid"] for slot in (2, 3)), row
        if row["refill_valid"]:
            key = row["refill_block"] << 6, row["refill_set"]
            if key in expected_misses.values():
                assert not (row["refill_corrupt"] or row["refill_denied"]) and key not in seen, row
                seen.add(key)
        if row["toifu_valid"]:
            assert seen == set(expected_misses.values()), (seen, expected_misses)
        if row["miss_valid"] and row["miss_ready"]:
            slot, = [i for i in range(4) if row[f"miss_slot{i}_valid"] and row[f"miss_slot{i}_ready"]]
            misses.append((slot, (row["miss_block"] << 6, row["miss_set"])))
        touches.extend(row["touches"])
    assert Counter(misses) == Counter(expected_misses.items()), misses
    assert Counter(touches) == Counter(expected_touches), touches
    return misses


def run_bank_case(case, point, *, base, seed, latency):
    env = case.env
    loop = build_pair_loop(point.windows, base)
    case.initialize(degrade_init_config(env, loop))
    _observe_training(case, loop, initialized=True)
    blocks = loop.groups[0]
    lines = sorted({line for block in blocks for line in block.lines})
    assert len(lines) == len(point.ways)
    masks = _warm(env, dict(zip(lines, point.ways)))
    assert _conflicts(blocks, masks) == point.conflicts
    SetIcachePrefetch(False).run(env)
    env.step(8)
    env.icache_agent.configure(hit_latency=8, miss_latency=latency, miss_rate=1.0,
                               seed=seed, back_to_back_rate=0.0)
    with case.capture(sample_degrade) as rows:
        start = env.current_cycle
        redirect_from_park(env, loop.gate, f"{point.tp_id}-measure")
        def accepts_pair(row):
            return (row["ftq_valid"] and row["ftq_ready"] and row["req1_valid"]
                    and all(block_matches(row, slot, block) for slot, block in enumerate(blocks)))
        case.wait_until(rows, lambda trace: any(map(accepts_pair, trace)),
                        max_cycles=640, label=f"{point.node_id} raw FTQ pair accepted")
        a_index = next(i for i, row in enumerate(rows) if accepts_pair(row))
        accepted = rows[a_index]
        assert accepted["way1_info_valid"] and not any(
            accepted[f"way{slot}_{attr}"] for slot in range(2) for attr in ("exception", "mmio")
        ), accepted
        actual_masks = {}
        for slot, block in enumerate(blocks):
            for port, line in enumerate(block.lines):
                assert accepted[f"data{slot}_bank{port}"] == block.banks[port], accepted
                assert accepted[f"way{slot}_set{port}"] == (line >> 6) & 0xFF, accepted
                actual_masks[line] = accepted[f"way{slot}_mask{port}"]
                assert actual_masks[line] == masks[line], accepted
        assert _conflicts(blocks, actual_masks) == point.conflicts
        assert not any(r["address"] in masks and start <= r["cycle"] < accepted["cycle"]
                       for r in env.icache_agent.request_records)
        owners = tuple((identity(accepted, f"req{slot}"), block.pc) for slot, block in enumerate(blocks))
        for owner in owners:
            case.wait_until(rows, lambda trace: any(_delivery(row, owner) for row in trace[a_index + 1:]),
                            max_cycles=640, label=f"{point.node_id} IFU delivery for {owner}")
        env.step(2)
        d0, d1 = (
            [i for i in range(a_index + 1, len(rows)) if _delivery(rows[i], owner)] for owner in owners
        )
        assert len(d0) == len(d1) == 1 and d0[0] < d1[0], (d0, d1, owners)
        misses = check_first_block(point, rows, a_index, d0[0], blocks, masks, loop.image)
        accepted_r1, = [
            row for row in rows[a_index + 1:d1[0]]
            if row["ftq_valid"] and row["ftq_ready"] and block_matches(row, 0, blocks[1])
            and identity(row, "req0") == owners[1][0]
        ]
        assert accepted_r1["cycle"] < rows[d1[0]]["cycle"]
    case.assert_clean()
    return dict(tp_id=point.tp_id, conflicts=point.conflicts, masks=masks, misses=misses,
                accept=accepted["cycle"], delivery=rows[d0[0]]["cycle"],
                second_delivery=rows[d1[0]]["cycle"])


@pytest.mark.parametrize("point", bank_parameters())
def test_dual_fetch_degrade_data_bank(env, point, record_property):
    case = DirectedDutCase(env)
    record_property("icache_degrade", run_bank_case(case, point, base=CACHEABLE_BASE, seed=0xD301, latency=88))
