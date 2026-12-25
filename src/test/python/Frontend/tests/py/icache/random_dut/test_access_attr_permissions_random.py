"""Replayable single-line ICache permission exceptions (PERM-001..006)."""

from dataclasses import dataclass
import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support import PmpPmaConfig
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE, CNOP, LINE_BYTES, PARK_PC, SetIcachePrefetch, build_idle_loop_program, drive_soft_prefetch,
    make_program_init_config, resident_masks, sample_mainpipe_cycle, stall_backend,
)
from tests.py.support.dut_support import read_dut_signal, run_until
from tests.py.support.gstage_provenance import scenario as gstage_scenario


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

_FAULTS = {"none": 0, "pf": 1, "target-gpf": 2, "vs-pte-gpf": 2, "af": 3}
_ATTRS = {"nc": (1, False), "io": (2, False), "pmp-mmio": (0, True),
          "nc-mmio": (1, True), "io-mmio": (2, True)}
_TABLE = 0x8003_F000
_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")


@dataclass(frozen=True)
class Permission:
    number: int
    hit: bool
    fault: str = "none"
    deny: bool = False
    attr: str = "pma"
    backend: str = "none"

    @property
    def tp(self):
        return f"CCH-IC-PERM-{self.number:03d}"

    def param(self):
        suffix = f"{'hit' if self.hit else 'miss'}-{self.attr}-{self.fault}"
        if self.deny:
            suffix += "-pmp-af"
        if self.backend != "none":
            suffix += "-backend-" + self.backend
        return pytest.param(self, id=f"{self.tp}-{suffix}", marks=pytest.mark.funcov_tps(self.tp))


def _points():
    for hit in (True, False):
        delta = 0 if hit else 3
        for fault in _FAULTS:
            if fault != "none":
                yield Permission(1 + delta, hit, fault)
                yield Permission(3 + delta, hit, fault, True)
            else:
                yield Permission(2 + delta, hit, deny=True)


def _prepare_translation(env, point, page, *, ptw_latency):
    pbmt, mmio = _ATTRS.get(point.attr, (0, False))
    if pbmt:
        env.set_translation_pbmte(machine=1, hypervisor=1)
    virtual = point.fault.endswith("gpf")
    generation = 0
    for index, addr in enumerate((page, PARK_PC, page - 4096)):
        vpn = addr >> 12
        env.page_table.map_page(vpn, vpn, pbmt=pbmt if not index else 0, asid=generation, vmid=generation)
        if virtual:
            env.page_table.map_stage2_page(vpn, vpn, u=1, vmid=generation)
        env.write_pmp_entry(index, PmpPmaConfig(match="napot", read=True, write=True,
                                                execute=bool(index) or not point.deny), addr, size=4096)
        env.write_pma_entry(index, PmpPmaConfig(match="napot", read=True, write=True, execute=True,
                                                cacheable=bool(index) or not mmio), addr, size=4096)
    overrides = ()
    if point.fault == "target-gpf":
        env.page_table.set_stage2_response_fault(page >> 12, guest_page_fault=1)
    elif point.fault == "vs-pte-gpf":
        fault = gstage_scenario(point.tp, va=page, pa=page, gpa=page, table_gpa=_TABLE,
                                vsatp_ppn=0, fake_pte=False, gpf=1, gaf=0)
        overrides = tuple(item.as_agent_config() for item in fault.ptw_response_overrides)
    elif point.fault in ("af", "pf"):
        env.page_table.set_stage1_response_fault(page >> 12, page_fault=int(point.fault == "pf"),
                                                 access_fault=int(point.fault == "af"))
    env.ptw_agent.configure(mode="sv39", latency=ptw_latency, response_source="model",
                            compare_drive_source="model", response_overrides=overrides)
    if virtual:
        return dict(satp_mode=0, vsatp_mode=8, vsatp_asid=generation,
                    hgatp_mode=8, hgatp_vmid=generation, priv_imode=1, priv_virt=1)
    return dict(satp_mode=8, satp_asid=generation, vsatp_mode=0, hgatp_mode=0, priv_imode=1, priv_virt=0)


def _initialize(case, point, target, payload, *, latency, ptw_latency, seed):
    env = case.env
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(build_idle_loop_program(), PARK_PC), ProgramImage(payload, target)),
        icache_parameters={"hit_latency": latency, "miss_latency": latency, "miss_rate": 1.0, "seed": seed},
        before_release=(SetIcachePrefetch(point.hit),),
    ))
    # The BPU must finish its predictor SRAM reset before the parking
    # fetch can reach ICache. Match the residency agent's boot budget.
    assert run_until(env, lambda: bool(resident_masks(env, PARK_PC, 1)[0]), max_cycles=4096), {
        "reason": "parking line did not become resident",
        "l2_requests": env.icache_agent.request_records[-16:],
        "uncache_requests": env.uncache_agent.request_records[-16:],
        "observed_pcs": [record.pc for record in env.monitor.observations[-16:]],
        "errors": env.get_errors(),
    }
    env.step(24)
    if point.hit:
        with stall_backend(env, cycles=32):
            drive_soft_prefetch(env, (target,))
            env.icache_ecc_agent.wait_resident(target & -LINE_BYTES, max_cycles=512)
        env.step(8)
        SetIcachePrefetch(False).run(env)
    assert bool(resident_masks(env, target, 1)[0]) == point.hit
    context = _prepare_translation(env, point, target & -4096, ptw_latency=ptw_latency)
    env.update_translation_context(**context)
    env.step(8)


def _redirect_from_park(env, target, label):
    model = env.backend_model

    def source():
        parked = [entry for entry in model._cfvec_queue if entry.pc == PARK_PC
                  and entry.path_state != "wrong"]
        keys = [(entry.pc, entry.ftq_flag, entry.ftq_value, entry.ftq_offset) for entry in parked]
        return next((entry for entry, key in reversed(list(zip(parked, keys)))
                     if keys.count(key) == 1 and entry.is_cfi and not entry.exception_marked
                     and entry.path_state == "correct"
                     and not model._ftq_ptr_is_stale_relative_to_commit(entry.ftq_flag, entry.ftq_value)), None)

    assert run_until(env, lambda: source() is not None, max_cycles=384), {
        "reason": "parking loop did not produce a unique live CFI",
        "testpoint": label,
        "cfvec": [(entry.pc, entry.ftq_flag, entry.ftq_value, entry.path_state)
                  for entry in list(model._cfvec_queue)[-16:]],
        "observed_pcs": [record.pc for record in env.monitor.observations[-16:]],
        "errors": env.get_errors(),
    }
    entry = source()
    model.inject_redirect_from_cfvec(
        source_pc=entry.pc, source_ftq_flag=entry.ftq_flag, source_ftq_value=entry.ftq_value,
        source_ftq_offset=entry.ftq_offset, target_pc=target, reason=label, delay_cycles=0,
    )


def _read(env, path):
    full = "Frontend_top.Frontend." + path
    return read_dut_signal(env, (full, "TOP." + full), required=True)


def _sample(cycle, env):
    row = sample_mainpipe_cycle(cycle, env)
    pf = "inner_icache.prefetcher."
    main = "inner_icache.mainPipe."
    meta = main + "io_toIfu_req_bits_info_0_icacheMeta_"
    row["write"] = _read(env, pf + "io_wayLookupWrite_valid") and _read(env, pf + "io_wayLookupWrite_ready")
    if row["write"]:
        idx = pf + "io_wayLookupWrite_bits_blocks_0_bits_ftqIdx_"
        row["write_owner"] = (_read(env, idx + "flag"), _read(env, idx + "value"))
        row["write_pc"] = _read(env, pf + "s1_req_0_startVAddr_addr") << 1
        row["raw"] = _read(env, pf + "s1_itlbExceptionRaw_value")
        row["backend"] = _read(env, pf + "s1_backendException_value")
        row["merged"] = _read(env, pf + "io_wayLookupWrite_bits_exceptionEntry_itlbException_value")
        row["pf_deny"] = _read(env, pf + "io_pmp_resp_instr")
    row["pf_miss"] = _read(env, pf + "io_missReq_valid")
    row["pf_block"] = _read(env, pf + "io_missReq_bits_blkPAddr")
    row["has_backend"] = _read(env, main + "io_fromFtq_bits_req_0_hasBackendException")
    row["satp"] = _read(env, main + "io_fromFtq_bits_req_0_hasSatpFlush")
    row["pmp"] = _read(env, main + "s1_pmpException_value")
    row["gpa"] = _read(env, meta + "gpAddr_addr") << 1
    row["implicit"] = _read(env, meta + "isForVSnonLeafPTE")
    row["out_backend"] = _read(env, meta + "isBackendException")
    row["out_satp"] = _read(env, meta + "hasSatpFlush")
    row["global_flush"] = _read(env, main + "io_flush")
    row["fence_i"] = _read(env, "inner_icache.io_fencei")
    row["ecc_error"] = _read(env, main + "io_error_valid")
    return row


def _check_transaction(rows, point, pc):
    accepted = next(row for row in rows if row["ftq_valid"] and row["ftq_ready"] and row["req0_pc"] << 1 == pc)
    delivered = next(row for row in rows if row["toifu_valid"] and row["toifu_ready"]
                     and row["toifu_req0_pc"] << 1 == pc)
    owner = (accepted["req0_flag"], accepted["req0_value"])
    writes = [row for row in rows if row["write"] and row["write_owner"] == owner and row["write_pc"] == pc
              and row["cycle"] <= accepted["cycle"]]
    assert len(writes) == 1, (owner, pc, len(writes))
    write = writes[0]
    backend = _FAULTS[point.backend]
    itlb = _FAULTS[point.fault]
    pbmt, mmio = _ATTRS.get(point.attr, (0, False))
    assert (write["raw"], write["backend"], write["merged"]) == (itlb, backend, backend or itlb), write
    assert write["pf_deny"] == point.deny, write
    assert accepted["way_valid"] and accepted["way_ready"] and not accepted["satp"], accepted
    assert not accepted["real_two"] and not delivered["toifu_req1_valid"], (accepted, delivered)
    assert not delivered["out0_cross_line"], delivered
    assert accepted["has_backend"] == bool(backend) and accepted["way0_exception"] == (backend or itlb), accepted
    assert bool(accepted["way0_mask0"]) == point.hit, accepted
    assert (accepted["way0_pbmt"], accepted["way0_mmio"]) == (pbmt, bool(pbmt or mmio)), accepted
    assert (delivered["toifu_req0_flag"], delivered["toifu_req0_value"]) == owner, delivered
    assert delivered["out_backend"] == bool(backend) and not delivered["out_satp"], delivered
    assert not (delivered["corrupt0_0"] or delivered["corrupt0_1"]), delivered
    assert delivered["pmp"] == (3 if point.deny else 0), delivered
    # Equal AF codes establish both inputs and delivery, without inferring priority.
    assert delivered["out0_exception"] == (backend or itlb or (3 if point.deny else 0)), delivered
    assert (delivered["out0_pbmt"], delivered["out0_mmio"]) == (pbmt, mmio), delivered
    if not itlb:
        assert delivered["out0_paddr"] << 1 == pc, delivered
    if itlb == 2 and not backend:
        implicit = point.fault == "vs-pte-gpf"
        expected = _TABLE + ((pc >> 12) & 511) * 8 if implicit else pc
        assert (delivered["implicit"], delivered["gpa"]) == (implicit, expected), delivered
    for row in rows:
        if not write["cycle"] <= row["cycle"] <= delivered["cycle"]:
            continue
        assert not (row["global_flush"] or row["fence_i"] or row["ecc_error"]), row
        assert not (row["miss_valid"] and row["miss_block"] == pc >> 6), row
        assert not (row["refill_valid"] and row["refill_block"] == pc >> 6), row
        assert not (row["pf_miss"] and row["pf_block"] == pc >> 6), row
        if (row["s1_valid"] and row["s1_req0_pc"] << 1 == pc
                and (row["s1_req0_flag"], row["s1_req0_value"]) == owner):
            assert not (row["miss_slot0_valid"] or row["s1_flush"]), row
    return dict(tp=point.tp, pc=pc, ftq=owner, mask=accepted["way0_mask0"], raw=write["raw"],
                backend=backend, pmp=delivered["pmp"], pbmt=pbmt, mmio=mmio, gpa=delivered["gpa"],
                implicit=delivered["implicit"], exception=delivered["out0_exception"],
                write=write["cycle"], accepted=accepted["cycle"], delivered=delivered["cycle"])


def _wait_delivery(case, rows, pc):
    case.wait_until(rows, lambda trace: any(row["toifu_valid"] and row["toifu_ready"]
                                           and row["toifu_req0_pc"] << 1 == pc for row in trace),
                    max_cycles=384, label=f"IFU handshake at {pc:#x}")


def _check_agent_requests(env, evidence, *, start=None, end=None):
    target_line = evidence["pc"] & -LINE_BYTES
    start = evidence["write"] if start is None else start
    end = evidence["delivered"] if end is None else end
    assert not any(
        request["address"] == target_line and start <= request["cycle"] <= end
        for request in env.icache_agent.request_records
    ), evidence
    if evidence["exception"]:
        assert not any(
            request["address"] & -LINE_BYTES == target_line and request["cycle"] >= start
            for request in env.uncache_agent.request_records
        ), evidence


@pytest.mark.parametrize("point", [point.param() for point in _points()])
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_access_attr_permissions_random(env, point, ordinal, record_property):
    case = RandomDutCase(env, scenario_label="permission-single-line", ordinal=ordinal)
    # Keep the target within its mapped page and disjoint from the parking line.
    # Aligned cache lines preserve the required single-line layout.
    target = CACHEABLE_BASE + case.rng.randrange(4, 32) * LINE_BYTES
    latency = case.rng.randrange(8, 25)
    ptw_latency = case.rng.randrange(8, 25)
    case.record({
        "tp": point.tp, "hit": point.hit, "fault": point.fault, "deny": point.deny,
        "target": target, "latency": latency, "ptw_latency": ptw_latency,
    })
    payload = CNOP.to_bytes(2, "little") * 1024
    _initialize(case, point, target, payload, latency=latency, ptw_latency=ptw_latency, seed=case.seed)
    with case.capture(_sample) as rows:
        _redirect_from_park(env, target, point.tp)
        _wait_delivery(case, rows, target)
        evidence = _check_transaction(rows, point, target)
        env.step(12)
        _check_agent_requests(env, evidence)
        deliveries = [
            row for row in rows if row["toifu_valid"] and row["toifu_ready"]
            and row["toifu_req0_pc"] << 1 == target
            and (row["toifu_req0_flag"], row["toifu_req0_value"]) == evidence["ftq"]
            and row["cycle"] >= evidence["accepted"]
        ]
        assert [row["cycle"] for row in deliveries] == [evidence["delivered"]], deliveries
    case.assert_clean()
    record_property("icache_permission", evidence)
