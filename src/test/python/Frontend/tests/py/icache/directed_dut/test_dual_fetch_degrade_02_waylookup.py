"""CCH-IC-DEGR-013–015: selection with a missing or updating WayLookup entry."""

from __future__ import annotations

from dataclasses import dataclass
import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from env.support import PmpPmaConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE, LINE_BYTES, PARK_PC, SetIcachePrefetch, drive_soft_prefetch, stall_backend,
)
from tests.py.icache.directed_dut.test_dual_fetch_degrade_01_data_bank import (
    _delivery, _probe, _warm, block_matches, build_pair_loop, check_consumption, degrade_init_config, identity,
    redirect_from_park, sample_degrade,
)
from tests.py.icache.directed_dut.test_mainpipe_m01_m16_flow import _check_delivery, _observe_training


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@dataclass(frozen=True)
class WayCase:
    number: int
    phase: str
    second: tuple[int, int]
    port: int = 0

    @property
    def tp_id(self):
        return f"CCH-IC-DEGR-{self.number:03d}"

    @property
    def node_id(self):
        return f"{self.tp_id}-{self.phase}"


WAY_CASES = (
    WayCase(13, "not-enqueued", (144, 152)),
    WayCase(13, "same-cycle-enqueue", (144, 152)),
    *(WayCase(change, shape, window, port)
      for change in (14, 15)
      for shape, window, port in (
          ("single-head", (144, 152), 0),
          ("cross-head", (184, 204), 0),
          ("cross-tail", (184, 204), 1),
      )),
)


def way_parameters():
    return [pytest.param(point, id=point.node_id, marks=pytest.mark.funcov_tps(point.tp_id))
            for point in WAY_CASES]


def _sample_way(cycle, env):
    row = sample_degrade(cycle, env)
    prefetch = "inner_icache.prefetcher.io_wayLookupWrite_bits_blocks_0_bits_ftqIdx_"
    row["enq_owner"] = ((_probe(env, prefetch + "flag"), _probe(env, prefetch + "value"))
                        if row["way_enq"] else None)
    # In this VCS build, CIRCT lowered entryUpdate to a 32-bit vector.
    # Resolve it at the read pointer, including wrap from the last entry.
    updates = _probe(env, "inner_icache.wayLookup._GEN_0")
    row["s1_ready"] = _probe(env, "inner_icache.mainPipe.s1_ready")
    row["updates"] = tuple((updates >> ((row["way_ptr"] + slot) % 32)) & 1 for slot in range(2))
    for port in range(2):
        root = "inner_icache.mainPipe.io_fromWayLookup_bits_wayLookupInfo_1_bits_entry_"
        row[f"way1_rvc{port}"] = _probe(env, root + f"maybeRvcMap_{port}")
        row[f"way1_code{port}"] = _probe(env, root + f"metaCodes_{port}")
    if row["refill_valid"]:
        row["refill_rvc"] = _probe(env, "inner_icache.missUnit.io_resp_bits_maybeRvcMap")
        row["refill_way"] = _probe(env, "inner_icache._missUnit_io_resp_bits_waymask")
    return row


def _bank_conflict(row):
    return any(
        row[f"data0_bank{i}"] & row[f"data1_bank{j}"]
        and row[f"way0_set{i}"] != row[f"way1_set{j}"]
        and row[f"way0_mask{i}"] == row[f"way1_mask{j}"]
        for i in range(2) for j in range(2)
    )


def _target_pair(row, blocks):
    return row["ftq_valid"] and row["req1_valid"] and all(
        block_matches(row, slot, block) for slot, block in enumerate(blocks)
    )


def _accepts(row, owner):
    return (row["ftq_valid"] and row["ftq_ready"] and identity(row, "req0") == owner[0]
            and row["req0_pc"] << 1 == owner[1])


def _drain_pair(case, point, rows, at, blocks, image):
    pair = rows[at]
    owners = [(identity(pair, f"req{slot}"), block.pc) for slot, block in enumerate(blocks)]
    case.wait_until(rows, lambda trace: all(
        any(_delivery(row, owner) for row in trace[at + 1:]) for owner in owners
    ), max_cycles=640, label="both FTQ owners delivered after WayLookup selection")
    case.env.step(2)
    seen = set()
    for index in range(at, len(rows) - 1):
        row = rows[index]
        if not any(owner not in seen and _accepts(row, owner) for owner in owners):
            continue
        slot = owners.index((identity(row, "req0"), row["req0_pc"] << 1))
        count = 2 if row["real_two"] else 1
        check_consumption(row, rows[index + 1], count)
        deliveries = [k for k in range(index + 1, len(rows) - 1) if _delivery(rows[k], owners[slot])]
        assert len(deliveries) == 1, deliveries
        delivery = rows[deliveries[0]]
        if slot == 0:
            served = blocks if count == 2 else blocks[:1]
            _check_delivery(point, row, delivery,
                            served, image, rows[deliveries[0] + 1])
        seen.add(owners[slot])
        if slot == 0 and count == 2:
            assert _delivery(delivery, owners[1])
            seen.add(owners[1])
    assert seen == set(owners), (seen, owners)
    assert [sum(bool(_delivery(row, owner)) for row in rows[at + 1:]) for owner in owners] == [1, 1]


def run_way_case(case, point, *, base, seed, latency):
    env = case.env
    first = (0, 8)
    loop = build_pair_loop((first, point.second), base, full_first_bridge=point.number != 13)
    # Use a trained program so raw dual eligibility is created by FTQ.
    case.initialize(degrade_init_config(env, loop))
    _observe_training(case, loop, initialized=True)
    blocks = loop.groups[0 if point.number == 13 else 1]
    line = blocks[1].lines[point.port]
    if point.number == 13:
        _warm(env, {blocks[0].lines[0]: 0, line: 1})
        SetIcachePrefetch(point.phase == "not-enqueued").run(env)
        # Keep the initial metadata lookup in flight until FTQ has prepared
        # the two trained requests. Same-Meta-bank lines query in sequence.
        for pc in (base, PARK_PC):
            vpn = pc >> 12
            env.page_table.map_page(vpn, vpn)
        env.ptw_agent.configure(mode="sv39", latency=latency, response_source="model",
                                compare_drive_source="model")
        for index, pc in enumerate((base & -4096, PARK_PC)):
            config = PmpPmaConfig(match="napot", read=True, execute=True)
            env.write_pmp_entry(index, config, pc, size=4096)
            env.write_pma_entry(index, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True),
                                pc, size=4096)
        env.update_translation_context(satp_mode=8, priv_imode=1, priv_virt=0)
    else:
        warm = {addr: 1 - slot for slot, block in enumerate(blocks) for addr in block.lines
                if point.number == 15 or addr != line}
        warm.update({addr: slot for slot, block in enumerate(loop.groups[0]) for addr in block.lines})
        warm[base + 6 * LINE_BYTES] = 0
        with stall_backend(env, cycles=32):
            _warm(env, warm)
            if point.number == 15:
                # Make the target way least-recently used by filling
                # three other same-set tags before the measured replacement.
                for index in range(9, 12):
                    alias = line + index * 256 * LINE_BYTES
                    drive_soft_prefetch(env, (alias,))
                    env.icache_ecc_agent.wait_resident(alias, max_cycles=512)
    env.step(8)
    env.icache_agent.configure(hit_latency=8, miss_latency=latency, miss_rate=1.0,
                               seed=seed, back_to_back_rate=0.0)
    with case.capture(_sample_way) as rows:
        entry = blocks[0].pc if point.number == 13 else loop.gate
        redirect_from_park(env, entry, f"{point.node_id}-measure")
        if point.number == 13:
            if point.phase == "not-enqueued":
                # Put an out-of-stream miss through S2 ahead of the warm R0
                # query. R0 may enqueue while the previous S2 item prevents
                # S1 from accepting the next FTQ query in the same cycle.
                drive_soft_prefetch(env, ((base & -4096) + 0xE00,))
            def corner(row):
                return (_target_pair(row, blocks) and row["ftq_ready"] and row["way_count"] == 1
                        and row["way_valid"] and not row["way1_info_valid"] and not any(row["updates"])
                        and not row["refill_valid"] and row["way_enq"] == (point.phase == "same-cycle-enqueue"))
        else:
            fill = line if point.number == 14 else line + 12 * 256 * LINE_BYTES
            if point.number == 15:
                case.wait_until(rows, lambda trace: bool(trace and trace[-1]["s0_flush"]),
                                max_cycles=96, label="source-bound redirect reaches MainPipe")
                drive_soft_prefetch(env, (fill,))
            pending_responses = env.icache_agent.pending
            gate_line = loop.gate & -LINE_BYTES
            case.wait_until(
                rows,
                lambda _: {fill, gate_line} <= {p.addr for p in pending_responses},
                max_cycles=latency, label="gate and target L2 requests accepted",
            )
            # Schedule full D responses by source, keeping both beats
            # consecutive. The warm first pair and full-line bridge run
            # between the gate refill and the measured pair.
            assert all(p.beat_idx == 0 for p in pending_responses)
            gate_response, = [p for p in pending_responses if p.addr == gate_line]
            target_response, = [p for p in pending_responses if p.addr == fill]
            for response in (target_response, gate_response):
                pending_responses.remove(response)
                pending_responses.appendleft(response)
            gate_response.ready_cycle = env.current_cycle + 14
            target_response.ready_cycle = gate_response.ready_cycle + 3
            def corner(row):
                return (_target_pair(row, blocks) and row["refill_valid"]
                        and row["refill_block"] << 6 == fill and row["way_count"] >= 2
                        and row["way_valid"] and row["updates"] == (0, 1) and not row["way1_info_valid"])

        case.wait_until(rows, lambda trace: any(map(corner, trace)), max_cycles=640,
                        label=f"{point.node_id} WayLookup corner")
        index = next(i for i, row in enumerate(rows) if corner(row))
        selected = rows[index]
        assert not any(selected[f"way{slot}_{attr}"] for slot in range(1 if point.number == 13 else 2)
                       for attr in ("mmio", "exception")), selected
        assert not selected["s0_flush"] and not _bank_conflict(selected), selected
        assert selected["s1_ready"] and selected["toifu_ready"], selected
        env.step(1)
        after = rows[index + 1]
        if point.number == 13:
            check_consumption(selected, after, 1)
            if selected["way_enq"]:
                assert selected["enq_owner"] == identity(selected, "req1"), selected
        else:
            assert not (selected["ftq_ready"] or selected["way_ready"] or selected["data_read_ready"]
                        or selected["real_two"] or selected["way_real_two"]), selected
            assert selected["way_ptr"] == after["way_ptr"]
            assert identity(selected, "req0") == identity(after, "req0")
            expected = ((0, selected["refill_way"]) if point.number == 14 else (selected["refill_way"], 0))
            assert not (selected["refill_denied"] or selected["refill_corrupt"])
            assert expected[0] != expected[1]
            assert (selected[f"way1_mask{point.port}"], after[f"way1_mask{point.port}"]) == expected
            if point.number == 14:
                assert after[f"way1_rvc{point.port}"] == selected["refill_rvc"]
                # DefaultConfig uses even parity on {physical tag, RVC map}.
                parity = ((line >> 12).bit_count() + selected["refill_rvc"].bit_count()) & 1
                assert after[f"way1_code{point.port}"] == parity
            else:
                assert after[f"way1_rvc{point.port}"] == selected[f"way1_rvc{point.port}"]
                assert after[f"way1_code{point.port}"] == selected[f"way1_code{point.port}"]
            for port in range(len(blocks[1].lines)):
                if port != point.port:
                    for field in ("mask", "rvc", "code"):
                        assert selected[f"way1_{field}{port}"] == after[f"way1_{field}{port}"]
            assert not after["updates"][1] and after["way1_info_valid"], after
        _drain_pair(case, point, rows, index, blocks, loop.image)
    case.assert_clean()
    return dict(tp_id=point.tp_id, phase=point.phase, cycle=selected["cycle"],
                way_count=selected["way_count"], updates=selected["updates"], enqueue=selected["way_enq"],
                s1_ready=selected["s1_ready"])


@pytest.mark.parametrize("point", way_parameters())
def test_dual_fetch_degrade_waylookup(env, point, record_property):
    case = DirectedDutCase(env)
    record_property("icache_degrade", run_way_case(case, point, base=CACHEABLE_BASE, seed=0xD302, latency=40))
