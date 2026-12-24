"""CCH-IC-DEGR-016–018: MainPipe translation and memory attribute gates."""

from __future__ import annotations

from dataclasses import dataclass, replace
import os
from types import SimpleNamespace

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support import PmpPmaConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import CACHEABLE_BASE, CNOP, LINE_BYTES, PARK_PC, SetIcachePrefetch
from tests.py.icache.directed_dut.test_dual_fetch_degrade_01_data_bank import (
    _delivery, _probe, _warm, block_matches, build_pair_loop, check_consumption,
    degrade_init_config, identity,
    redirect_from_park, sample_degrade,
)
from tests.py.icache.directed_dut.test_mainpipe_m01_m16_flow import _build_loop, _observe_training
from tests.py.support.dut_support import read_dut_signal
from tests.py.support.gstage_provenance import scenario as gstage_scenario
from tests.py.support.instructions import encode_jal_x0


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

_WINDOWS = {
    "single-single": ((0, 8), (144, 152)),
    "single-cross-shared": ((16, 22), (56, 68)),
    "single-cross-separate": ((16, 22), (120, 132)),
    "cross-single-shared": ((56, 68), (16, 22)),
    "cross-single-separate": ((120, 132), (16, 22)),
    "cross-cross-shared": None,  # Two consecutive instances of the trained same-line loop.
    "cross-cross-separate": ((56, 70), (184, 198)),
}
_ATTRIBUTES = {
    "pma": (0, False), "nc": (1, False), "io": (2, False), "pmp-mmio": (0, True),
    "nc-pmp-mmio": (1, True), "io-pmp-mmio": (2, True),
}
_ITLB = {"af": 3, "pf": 1, "target-gpf": 2, "vs-pte-gpf": 2}
_NO_META = 0
_HAS_MMIO = 2


@dataclass(frozen=True)
class AttributeCase:
    number: int
    shape: str
    attribute: str
    fault: str = "none"
    pmp_af: bool = False

    @property
    def tp_id(self):
        return f"CCH-IC-DEGR-{self.number:03d}"

    @property
    def node_id(self):
        suffix = "-pmp-af" if self.pmp_af else ""
        return f"{self.tp_id}-{self.shape}-{self.attribute}-{self.fault}{suffix}"


def attribute_parameters():
    cases = (
        *(AttributeCase(16, shape, "pma", fault) for fault in _ITLB for shape in _WINDOWS),
        *(AttributeCase(17, shape, attr) for attr in _ATTRIBUTES if attr != "pma" for shape in _WINDOWS),
        *(AttributeCase(18, shape, attr, fault, pmp_af)
          for attr in _ATTRIBUTES if attr != "pma" for shape in _WINDOWS
          for fault in ("none", *_ITLB) for pmp_af in (False, True) if fault != "none" or pmp_af),
    )
    return [pytest.param(point, id=point.node_id, marks=pytest.mark.funcov_tps(point.tp_id))
            for point in cases]


def _sample_attributes(cycle, env):
    row = sample_degrade(cycle, env)
    main = "inner_icache.mainPipe."
    prefetch = "inner_icache.prefetcher."
    way = "inner_icache.wayLookup."
    reason_path = "Frontend_top.Frontend." + main + "io_toFtq_perf_twoFetchFailReason"
    # Builds with performance counters disabled may elaborate away this output.
    row["two_fetch_reason"] = read_dut_signal(env, (reason_path, "TOP." + reason_path))
    row["way_exception_valid"] = _probe(env, way + "exceptionEntry_valid")
    row["way_write_ready"] = _probe(env, way + "io_write_ready")
    row["way_write_ptr"] = (
        (_probe(env, way + "writePtr_flag") << 5) | _probe(env, way + "writePtr_value")
    )
    if row["way_enq"]:
        row["enq0_flag"] = _probe(env, prefetch + "io_wayLookupWrite_bits_blocks_0_bits_ftqIdx_flag")
        row["enq0_value"] = _probe(env, prefetch + "io_wayLookupWrite_bits_blocks_0_bits_ftqIdx_value")
        row["enq0_pc"] = _probe(env, prefetch + "s1_req_0_startVAddr_addr") << 1
        row["enq1_valid"] = _probe(env, prefetch + "io_wayLookupWrite_bits_blocks_1_valid")
        row["enq_exception"] = _probe(env, prefetch + "io_wayLookupWrite_bits_exceptionEntry_itlbException_value")
    row["pmp_af"] = _probe(env, main + "s1_pmpException_value")
    row["gpaddr"] = _probe(env, main + "io_toIfu_req_bits_info_0_icacheMeta_gpAddr_addr") << 1
    row["implicit_vs"] = _probe(env, main + "io_toIfu_req_bits_info_0_icacheMeta_isForVSnonLeafPTE")
    row["backend_fault"] = _probe(env, main + "s1_req_0_hasBackendException")
    return row


def _setup_attributes(env, point, base, ptw_latency, gate):
    pbmt, pmp_mmio = _ATTRIBUTES[point.attribute]
    va_page = base & -4096
    virtualized = point.fault.endswith("gpf")
    table_gpa = 0x8003_F000
    for addr in (va_page, PARK_PC, gate & -4096):
        vpn = addr >> 12
        env.page_table.map_page(vpn, vpn, pbmt=pbmt if addr == va_page else 0)
        if virtualized:
            env.page_table.map_stage2_page(vpn, vpn, u=1)
    overrides = ()
    if point.fault == "target-gpf":
        env.page_table.set_stage2_response_fault(va_page >> 12, guest_page_fault=1)
    elif point.fault == "vs-pte-gpf":
        fault = gstage_scenario(
            point.node_id, va=va_page, pa=va_page, gpa=va_page, table_gpa=table_gpa,
            vsatp_ppn=0, fake_pte=False, gpf=1, gaf=0,
        )
        overrides = tuple(item.as_agent_config() for item in fault.ptw_response_overrides)
    elif point.fault in {"af", "pf"}:
        env.page_table.set_stage1_response_fault(va_page >> 12, page_fault=int(point.fault == "pf"),
                                                 access_fault=int(point.fault == "af"))
    env.ptw_agent.configure(mode="sv39", latency=ptw_latency, response_source="model",
                            compare_drive_source="model", response_overrides=overrides)
    env.uncache_agent.configure(latency=4, mmio_latency=4)
    for index, addr in enumerate((va_page, PARK_PC, gate & -4096)):
        env.write_pmp_entry(index, PmpPmaConfig(match="napot", read=True, write=True,
                                                execute=index != 0 or not point.pmp_af), addr, size=4096)
        env.write_pma_entry(index, PmpPmaConfig(match="napot", read=True, write=True, execute=True,
                                                cacheable=index != 0 or not pmp_mmio), addr, size=4096)
    if virtualized:
        env.update_translation_context(satp_mode=0, vsatp_mode=8, hgatp_mode=8, priv_imode=1, priv_virt=1)
    else:
        env.update_translation_context(satp_mode=8, priv_imode=1, priv_virt=0)
    env.step(8)
    return table_gpa


def _raw_bank_conflict(row):
    return any(
        row[f"data0_bank{i}"] & row[f"data1_bank{j}"]
        and row[f"way0_set{i}"] != row[f"way1_set{j}"]
        and row[f"way0_mask{i}"] == row[f"way1_mask{j}"]
        for i in range(2) for j in range(2)
    )


def _add_landing_page(loop):
    # The landing page stays executable while the measured page's PMP
    # attributes change. Its cold demand lets the target metadata queue up.
    entry = (loop.image.base_addr & -4096) + 4096
    gate_offset = loop.gate - loop.image.base_addr
    payload = bytearray(loop.image.payload)
    payload[gate_offset:gate_offset + 4] = encode_jal_x0(entry - loop.gate).to_bytes(4, "little")
    target = loop.groups[0][0].pc
    landing = encode_jal_x0(target - entry).to_bytes(4, "little")
    landing += CNOP.to_bytes(2, "little") * ((LINE_BYTES - len(landing)) // 2)
    return (
        replace(loop, image=ProgramImage(bytes(payload), loop.image.base_addr), gate=entry),
        ProgramImage(landing, entry),
    )


def run_attribute_case(case, point, *, base, ptw_latency):
    env = case.env
    windows = _WINDOWS[point.shape]
    loop = (build_pair_loop(windows, base) if windows is not None
            else _build_loop(SimpleNamespace(group="M06"), base=base))
    loop, landing = _add_landing_page(loop)
    case.initialize(degrade_init_config(env, loop, extra_images=(landing,)))
    _observe_training(case, loop, initialized=True)
    blocks = loop.groups[0]
    if point.shape == "cross-cross-separate" and point.fault == "none":
        _warm(env, {line: slot for slot, block in enumerate(blocks) for line in block.lines})
    SetIcachePrefetch(False).run(env)
    table_gpa = _setup_attributes(env, point, base, ptw_latency, loop.gate)
    pbmt, mmio = _ATTRIBUTES[point.attribute]
    env.icache_agent.configure(hit_latency=8, miss_latency=ptw_latency + 48, miss_rate=1.0,
                               seed=0xD303, back_to_back_rate=0.0)
    expected_itlb = _ITLB.get(point.fault, 0)
    with case.capture(_sample_attributes) as rows:
        entry = blocks[0].pc if expected_itlb else loop.gate
        redirect_from_park(env, entry, f"{point.node_id}-translated")
        def target(row):
            return (row["ftq_valid"] and row["ftq_ready"] and block_matches(row, 0, blocks[0])
                    and (row["way0_exception"] == expected_itlb if expected_itlb else
                         row["way0_mmio"] and row["req1_valid"] and row["way1_info_valid"]
                         and block_matches(row, 1, blocks[1])))
        case.wait_until(rows, lambda trace: any(map(target, trace)), max_cycles=512,
                        label=f"{point.node_id} target MainPipe acceptance")
        at = next(index for index, row in enumerate(rows) if target(row))
        accepted = rows[at]
        owner = identity(accepted, "req0"), blocks[0].pc
        case.wait_until(rows, lambda trace: any(_delivery(row, owner) for row in trace[at + 1:]),
                        max_cycles=256, label="attribute-qualified IFU delivery")
        delivered = next(row for row in rows[at + 1:] if _delivery(row, owner))
        check_consumption(accepted, rows[at + 1], 1)
        assert not delivered["toifu_req1_valid"] and not delivered["backend_fault"], delivered
        size = (blocks[0].end - blocks[0].pc) // 2 + 1
        assert delivered["first_range"] == delivered["total_range"] == (1 << size) - 1, delivered
        assert delivered["out0_cross_line"] == (len(blocks[0].lines) == 2), delivered
        assert delivered["out0_exception"] == (expected_itlb or (3 if point.pmp_af else 0)), delivered
        assert not any(row["miss_valid"] for row in rows[at + 1:] if row["cycle"] <= delivered["cycle"]), delivered
        if expected_itlb or point.pmp_af:
            assert not any(event.get("addr", event.get("address")) == blocks[0].pc
                           for event in env.uncache_agent.request_records), delivered
        if point.fault == "target-gpf":
            assert not delivered["implicit_vs"] and delivered["gpaddr"] == blocks[0].pc, delivered
        elif point.fault == "vs-pte-gpf":
            pte_address = table_gpa + ((blocks[0].pc >> 12) & 0x1FF) * 8
            assert delivered["implicit_vs"] and delivered["gpaddr"] == pte_address, delivered

        assert accepted["req1_valid"] and block_matches(accepted, 1, blocks[1]), accepted
        if expected_itlb:
            enqueues = [index for index, row in enumerate(rows[:at])
                        if row["way_enq"] and (identity(row, "enq0"), row["enq0_pc"]) == owner]
            assert len(enqueues) == 1, (owner, enqueues)
            enq_at = enqueues[0]
            enqueue = rows[enq_at]
            assert enqueue["enq_exception"] == expected_itlb and not enqueue["enq1_valid"], enqueue
            assert rows[enq_at + 1]["way_write_ptr"] == (enqueue["way_write_ptr"] + 1) % 64, enqueue
            assert accepted["way_exception_valid"] and not accepted["way_write_ready"], accepted
            assert accepted["way_count"] == 1 and not accepted["way1_info_valid"], accepted
            assert bool(accepted["way0_mmio"]) == (pbmt != 0 or mmio), accepted
            expected_reason = _NO_META
        else:
            assert accepted["way1_info_valid"] and not _raw_bank_conflict(accepted), accepted
            assert accepted["way0_mmio"], accepted
            expected_reason = _HAS_MMIO
        if accepted["two_fetch_reason"] is not None:
            assert accepted["two_fetch_reason"] == expected_reason, accepted
        assert delivered["out0_pbmt"] == pbmt and delivered["out0_mmio"] == mmio, delivered
        assert delivered["pmp_af"] == (3 if point.pmp_af else 0), delivered
        second_delivery = None
        if not expected_itlb:
            assert delivered["out0_paddr"] << 1 == blocks[0].pc, delivered
        if not (expected_itlb or point.pmp_af):
            second_owner = identity(accepted, "req1"), blocks[1].pc
            case.wait_until(rows, lambda trace: any(_delivery(row, second_owner) for row in trace[at + 1:]),
                            max_cycles=256, label="deferred second request reaches IFU")
            second = next(row for row in rows[at + 1:] if _delivery(row, second_owner))
            assert second["cycle"] > delivered["cycle"] and not second["toifu_req1_valid"], second
            assert (second["out0_pbmt"], second["out0_mmio"], second["out0_exception"]) == (pbmt, mmio, 0)
            second_delivery = second["cycle"]
    case.assert_clean()
    return dict(tp_id=point.tp_id, attr=point.attribute, fault=point.fault,
                accept=accepted["cycle"], delivery=delivered["cycle"], way_count=accepted["way_count"],
                two_fetch_reason=accepted["two_fetch_reason"], second_delivery=second_delivery)


@pytest.mark.parametrize("point", attribute_parameters())
def test_dual_fetch_degrade_attributes(env, point, record_property):
    case = DirectedDutCase(env)
    record_property("icache_degrade", run_attribute_case(case, point, base=CACHEABLE_BASE, ptw_latency=24))
