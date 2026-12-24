"""CCH-IC-PERM: follow one translated fetch from PrefetchPipe to IFU."""

from dataclasses import dataclass, replace
import os

import pytest

from env.core.transactions import BackendRedirectClass
from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support import PmpPmaConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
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
_TARGET = CACHEABLE_BASE + 0x180
# Kunminghu v3 Frontend DUT configuration.
_SETS = 256
_MSHR_COUNT = 14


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
        for index, attr in enumerate(_ATTRS):
            number = (16, 17, 18, 22, 23) if hit else (19, 20, 21, 24, 25)
            yield Permission(number[index], hit, attr=attr)
            for fault in _FAULTS:
                if fault != "none":
                    yield Permission(26 + delta, hit, fault, False, attr)
                    yield Permission(28 + delta, hit, fault, True, attr)
                else:
                    yield Permission(27 + delta, hit, fault, True, attr)


def _prepare_translation(env, point, page, *, set_permissions=True):
    pbmt, mmio = _ATTRS.get(point.attr, (0, False))
    if pbmt:
        env.set_translation_pbmte(machine=1, hypervisor=1)
    virtual = point.fault.endswith("gpf")
    # Backend replay gets a fresh translation identity so an old faulting
    # translation cannot satisfy the new PTW lookup before the fence retires.
    generation = 0 if set_permissions else 1
    for index, addr in enumerate((page, PARK_PC, page - 4096)):
        vpn = addr >> 12
        env.page_table.map_page(vpn, vpn, pbmt=pbmt if not index else 0, asid=generation, vmid=generation)
        if virtual:
            env.page_table.map_stage2_page(vpn, vpn, u=1, vmid=generation)
        if set_permissions:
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
    env.ptw_agent.configure(mode="sv39", latency=12, response_source="model",
                            compare_drive_source="model", response_overrides=overrides)
    if virtual:
        return dict(satp_mode=0, vsatp_mode=8, vsatp_asid=generation,
                    hgatp_mode=8, hgatp_vmid=generation, priv_imode=1, priv_virt=1)
    return dict(satp_mode=8, satp_asid=generation, vsatp_mode=0, hgatp_mode=0, priv_imode=1, priv_virt=0)


def _initialize(case, point, entry, target, payload):
    env = case.env
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(build_idle_loop_program(), PARK_PC), ProgramImage(payload, entry)),
        icache_parameters={"hit_latency": 8, "miss_latency": 8, "miss_rate": 1.0, "seed": 0x6219},
        before_release=(SetIcachePrefetch(point.hit),),
    ))
    # The BPU must finish its predictor SRAM reset before the parking
    # fetch can reach ICache. Match the residency agent's boot budget.
    assert run_until(env, lambda: bool(resident_masks(env, PARK_PC, 1)[0]), max_cycles=2048), {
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
    context = _prepare_translation(env, point, target & -4096)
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
def test_access_attr_permissions(env, point, record_property):
    case = DirectedDutCase(env)
    _initialize(case, point, _TARGET, _TARGET, CNOP.to_bytes(2, "little") * 1024)
    with case.capture(_sample) as rows:
        _redirect_from_park(env, _TARGET, point.tp)
        _wait_delivery(case, rows, _TARGET)
        evidence = _check_transaction(rows, point, _TARGET)
        if evidence["exception"]:
            env.step(12)
        _check_agent_requests(env, evidence)
    case.assert_clean()
    record_property("icache_permission", evidence)


def _edge_points():
    for fault in _FAULTS:
        deny = fault == "none"
        yield Permission(11, False, fault, deny)
        yield Permission(12, False, fault, deny)
        yield Permission(14 if deny else 13, False, fault, deny)
        if not deny:
            yield Permission(15, False, fault, True)


def _edge_sample(cycle, env):
    row = _sample(cycle, env)
    ifu = "inner_ifu."
    out = ifu + "io_toIBuffer_bits_"
    row["lanes"] = []
    if _read(env, ifu + "io_toIBuffer_valid") and _read(env, ifu + "io_toIBuffer_ready"):
        active = _read(env, out + "valid") & _read(env, out + "enqEnable")
        faults = _read(env, out + "exceptionMask")
        while active:
            lane = (active & -active).bit_length() - 1
            active &= active - 1
            pc = _read(env, ifu + f"s2_alignedInstrPcVec_{lane}_addr") << 1
            if pc not in (CACHEABLE_BASE - 4, CACHEABLE_BASE - 2, CACHEABLE_BASE):
                continue
            fault = bool(faults & (1 << lane))
            lane_record = dict(
                cycle=cycle, pc=pc, rvc=_read(env, out + f"isRvc_{lane}"),
                data=_read(env, out + f"instrs_{lane}"),
                owner=(_read(env, out + f"ftqPtr_{lane}_flag"), _read(env, out + f"ftqPtr_{lane}_value")),
                exception=_read(env, out + "exceptionType_value") if fault else 0,
                cross=_read(env, out + "exceptionCrossPage"),
            )
            if lane_record["exception"] == _FAULTS["target-gpf"]:
                spill = ifu + "io_toBackend_gpAddrMem_"
                lane_record["gpa_record"] = tuple(
                    _read(env, spill + field)
                    for field in ("wen", "waddr", "wdata_gpaddr", "wdata_isForVSnonLeafPTE")
                )
            row["lanes"].append(lane_record)
    return row


@pytest.mark.parametrize("point", [point.param() for point in _edge_points()])
def test_access_attr_page_edge(env, point, record_property):
    """PERM-011..015: give the last halfword and next page different FTQ identities."""
    case = DirectedDutCase(env)
    page = CACHEABLE_BASE
    crosses = point.number >= 13
    entry = page - (4 if point.number == 12 else 2)
    # ADDI x1,x0,1 is complete at P-4 and split at P-2. C.NOP is legal at P-2.
    first = CNOP.to_bytes(2, "little") if point.number == 11 else (0x00100093).to_bytes(4, "little")
    _initialize(case, point, entry, page, first + CNOP.to_bytes(2, "little") * 512)
    with case.capture(_edge_sample) as rows:
        _redirect_from_park(env, entry, point.tp)
        _wait_delivery(case, rows, page)
        evidence = _check_transaction(rows, point, page)
        first_fetch = next(row for row in rows if row["toifu_valid"] and row["toifu_ready"]
                           and row["toifu_req0_pc"] << 1 == entry)
        assert not first_fetch["out0_exception"] and not first_fetch["pmp"], first_fetch
        assert not first_fetch["out_backend"] and not first_fetch["out_satp"], first_fetch
        assert not first_fetch["out0_pbmt"] and not first_fetch["out0_mmio"], first_fetch
        assert first_fetch["out0_paddr"] << 1 == entry, first_fetch
        assert not (first_fetch["corrupt0_0"] or first_fetch["corrupt0_1"]), first_fetch
        before = (first_fetch["toifu_req0_flag"], first_fetch["toifu_req0_value"])
        assert before != evidence["ftq"]
        first_writes = [row for row in rows if row["write"] and row["write_pc"] == entry
                        and row["write_owner"] == before and row["cycle"] <= first_fetch["cycle"]]
        assert len(first_writes) == 1, (before, entry, first_writes)
        first_write = first_writes[0]
        assert not (first_write["raw"] or first_write["backend"] or first_write["pf_deny"]), first_write
        case.wait_until(rows, lambda trace: any(lane["exception"] for row in trace for lane in row["lanes"]),
                        max_cycles=128, label="effective IBuffer page fault")
        lanes = [lane for row in rows for lane in row["lanes"] if lane["cycle"] >= first_fetch["cycle"]]
        tail = [lane for lane in lanes if lane["pc"] == entry]
        assert len(tail) == 1, lanes
        errors = [lane for lane in lanes if lane["exception"]]
        assert len(errors) == 1, lanes
        error = errors[0]
        assert error["exception"] == evidence["exception"] and error["cross"] == crosses, lanes
        assert error["pc"] == (entry if crosses else page), lanes
        assert error["owner"] == evidence["ftq"], lanes
        assert error["cycle"] > evidence["delivered"], lanes
        if error["exception"] == _FAULTS["target-gpf"]:
            assert error["gpa_record"] == (1, evidence["ftq"][1], evidence["gpa"], evidence["implicit"]), lanes
        if crosses:
            assert not error["rvc"] and error["data"] & 0xFFFF == int.from_bytes(first[:2], "little"), lanes
        else:
            assert tail[0]["owner"] == before and not tail[0]["exception"] and not tail[0]["cross"], lanes
            assert tail[0]["cycle"] < error["cycle"], lanes
            assert tail[0]["rvc"] == (point.number == 11), lanes
            assert tail[0]["data"] == (0x13 if point.number == 11 else 0x00100093), lanes
        for row in rows:
            if first_write["cycle"] <= row["cycle"] <= error["cycle"]:
                assert not (row["global_flush"] or row["fence_i"] or row["ecc_error"]), row
                assert not (row["refill_valid"] and row["refill_block"] == page // LINE_BYTES), row
        _check_agent_requests(env, evidence, start=first_write["cycle"], end=error["cycle"])
    case.assert_clean()
    record_property("icache_page_edge", dict(**evidence, first_owner=before, lanes=lanes))


def _backend_points():
    for hit in (True, False):
        for backend in ("af", "pf", "target-gpf"):
            for fault in ("none", "af", "pf", "target-gpf"):
                number = (7 if hit else 8) if fault == "none" else (9 if hit else 10)
                yield Permission(number, hit, fault, backend=backend)


def _backend_sample(cycle, env):
    row = _sample(cycle, env)
    row["target_mshrs"] = _target_mshrs(env, _TARGET)
    unit = "inner_icache.missUnit."
    row["target_allocations"] = tuple(
        port for port in ("fetch", "prefetch")
        if _read(env, unit + f"io_{port}Req_valid") and _read(env, unit + f"io_{port}Req_ready")
        and _read(env, unit + f"io_{port}Req_bits_blkPAddr") == _TARGET // LINE_BYTES
        and _read(env, unit + f"io_{port}Req_bits_vSetIdx") == (_TARGET // LINE_BYTES) % _SETS
    )
    redirect = env.backend_to_ftq_if
    if redirect.redirect_valid.value:
        row["redirect"] = (int(redirect.redirect_bits_target.value), int(redirect.redirect_bits_level.value),
                           int(redirect.redirect_bits_backend_ipf.value),
                           int(redirect.redirect_bits_backend_igpf.value),
                           int(redirect.redirect_bits_backend_iaf.value))
    return row


def _target_mshrs(env, pc):
    # Identity translation makes the virtual set and physical block address
    # independent expectations. Valid entries include queued and issued misses.
    block = pc // LINE_BYTES
    vset = block % _SETS
    matching = []
    for index in range(_MSHR_COUNT):
        prefix = f"inner_icache.missUnit.allMshr_{index}."
        if (_read(env, prefix + "valid") and _read(env, prefix + "blkPAddr") == block
                and _read(env, prefix + "vSetIdx") == vset):
            matching.append(index)
    return tuple(matching)


@pytest.mark.parametrize("point", [point.param() for point in _backend_points()])
def test_access_attr_backend(env, point, record_property):
    """PERM-007..010: replay a real frontend fault with an independently selected new translation."""
    case = DirectedDutCase(env)
    source = replace(point, fault=point.backend, backend="none")
    _initialize(case, source, _TARGET, _TARGET, CNOP.to_bytes(2, "little") * 1024)
    _redirect_from_park(env, _TARGET, point.tp)
    model = env.backend_model
    bit = {"af": 1, "pf": 12, "target-gpf": 20}[point.backend]

    def faulting_entry():
        return next((entry for entry in model._cfvec_queue
                     if entry.pc == _TARGET and entry.exception_bits == 1 << bit), None)

    case.wait_until([], lambda _: faulting_entry() is not None, max_cycles=384,
                    label="matching architectural exception for level-1 redirect")
    entry = faulting_entry()
    assert entry.ftq_offset == 0 or (entry.ftq_offset == 1 and not entry.is_rvc)
    env.page_table.set_stage1_response_fault(_TARGET >> 12)
    env.page_table.set_stage2_response_fault(_TARGET >> 12)
    context = _prepare_translation(env, point, _TARGET & -4096, set_permissions=False)
    env.update_translation_context(**context)
    env.pulse_sfence()
    # The faulting cfVec stays live in a directed test while the replacement
    # translation reaches the ITLB and PTW filters.
    env.step(8)
    assert not _target_mshrs(env, _TARGET)
    assert not any(request.addr == _TARGET & -LINE_BYTES for request in env.icache_agent.pending)
    # A backend-fault redirect must flush a live source with the matching exception bit.
    model.inject_redirect_from_cfvec(
        source_pc=entry.pc, source_ftq_flag=entry.ftq_flag, source_ftq_value=entry.ftq_value,
        source_ftq_offset=entry.ftq_offset, target_pc=_TARGET, reason=point.tp, level=1,
        redirect_class=BackendRedirectClass.OTHER, backend_igpf=int(bit == 20),
        backend_ipf=int(bit == 12), backend_iaf=int(bit == 1),
    )
    env.monitor.set_expected_pc(_TARGET)
    with case.capture(_backend_sample) as rows:
        _wait_delivery(case, rows, _TARGET)
        redirects = [row["redirect"] for row in rows if "redirect" in row]
        assert redirects == [(_TARGET, 1, int(bit == 12), int(bit == 20), int(bit == 1))], redirects
        evidence = _check_transaction(rows, point, _TARGET)
        # Check every cycle from the prepared redirect through IFU acceptance.
        # An MSHR can allocate and release without ever reaching L2.
        assert not any(row["target_mshrs"] or row["target_allocations"] for row in rows), evidence
        evidence["target_mshr_window"] = (rows[0]["cycle"], rows[-1]["cycle"])
        _check_agent_requests(env, evidence, start=rows[0]["cycle"])
    case.assert_clean()
    record_property("icache_backend_fault", dict(**evidence, redirect=redirects[0]))
