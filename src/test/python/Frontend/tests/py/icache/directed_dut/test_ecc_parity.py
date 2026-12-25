"""Stimulus and request-owned checks for ICache parity faults."""

import os
from dataclasses import dataclass

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.icache_data_ecc import parity, request_bank_masks
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    build_idle_loop_program,
    drive_soft_prefetch,
    make_program_init_config,
    pfen_queries,
    pfen_wait,
    redirect_from_live_cfi,
    sample_pfen_cycle,
    stall_backend,
)
from tests.py.support.dut_support import read_dut_signal


@dataclass(frozen=True)
class ParityFault:
    tp_id: str
    target: str
    cross_line: bool

    @property
    def name(self):
        return f"{self.target}-{'cross-line' if self.cross_line else 'single-line'}"


PARITY_FAULTS = [
    pytest.param(fault, id=f"{fault.tp_id}-{fault.name}", marks=pytest.mark.funcov_tps(fault.tp_id))
    for fault in (
        ParityFault("CCH-IC-ECC-001", "meta", False),
        ParityFault("CCH-IC-ECC-001", "meta", True),
        ParityFault("CCH-IC-ECC-009", "data", False),
        ParityFault("CCH-IC-ECC-009", "data", True),
    )
]


def _probe(env, signal, *, wide=False, required=True):
    path = f"Frontend_top.Frontend.{signal}"
    return read_dut_signal(env, (path, f"TOP.{path}"), required=required, wide=wide)


def _collect(env, prefix, signals):
    return tuple(_probe(env, f"inner_icache.{prefix}.{name}") for name in signals)


def _meta_fields(env, prefix, stem, line):
    return _collect(env, prefix, (
        f"{stem}waymask_{line}",
        f"{stem}maybeRvcMap_{line}",
        f"{stem}metaCodes_{line}",
    ))


def _observe(cycle, env, pc, ways):
    sample = sample_pfen_cycle(cycle, env, line=pc & -LINE_BYTES, miss_unit=False)
    if sample is None:
        return None
    pf, main = sample["pf"], sample["main"]
    main_prefix = "mainPipe"
    pf_prefix = "prefetcher"
    line_count = len(ways)
    sample["local_error"] = _collect(env, main_prefix, ("io_error_valid",))[0]
    sample["legacy_report"] = _probe(env, "io_error_valid", required=False) is None
    output_valid = "io_error_ecc_error_valid" if sample["legacy_report"] else "io_error_valid"
    sample["frontend_error"] = _probe(env, output_valid)

    if sample["local_error"]:
        fields = ("paddr", "report_to_beu") if sample["legacy_report"] else ("errorPaddr", "errorSource", "severity")
        sample["local_report"] = _collect(env, main_prefix, (f"io_error_bits_{field}" for field in fields))
    if sample["frontend_error"]:
        sample["frontend_report"] = (_probe(env, "io_error_ecc_error_bits"),) if sample["legacy_report"] else tuple(
            _probe(env, f"io_error_bits_{field}") for field in ("errorPaddr", "errorSource", "severity")
        )

    if pf["s1_pc"] << 1 == pc and pf["s1_source"] == 0:
        sample["meta_array"] = tuple(
            _collect(env, pf_prefix, tuple(f"io_metaRead_resp_entries_{line}_{way}_{field}" for field in (
                "valid", "bits_meta_phyTag", "bits_meta_maybeRvcMap", "bits_code",
            )))
            for line, way in enumerate(ways)
        )
        if pf["way_valid"] and pf["way_ready"]:
            sample["meta_enqueued"] = tuple(
                _meta_fields(env, pf_prefix, "io_wayLookupWrite_bits_blocks_0_bits_entry_", line)
                for line in range(line_count)
            )

    if main["ftq_valid"] and main["ftq_ready"] and main["req0_pc"] << 1 == pc:
        sample["meta_dequeued"] = tuple(
            _meta_fields(env, main_prefix, "io_fromWayLookup_bits_wayLookupInfo_0_bits_entry_", line)
            for line in range(line_count)
        )
        sample["physical_reads"] = tuple(
            _collect(env, f"dataArray.banks_{bank}", (
                "io_read_req_valid", "io_read_req_ready", "io_read_req_bits_waymask",
                *(f"io_read_req_bits_setIdx_{way}" for way in range(4)),
            ))
            for bank in range(8)
        )

    if main["s1_valid"] and main["s1_req0_pc"] << 1 == pc:
        sample["s1_state"] = _collect(env, main_prefix, (
            "s1_sramRespValid", "s1_mshrValidReg_0_0", "s1_mshrValidReg_0_1",
        ))
        sample["s1_meta"] = tuple(
            _meta_fields(env, main_prefix, "s1_wayLookupEntry_0_", line)
            for line in range(line_count)
        )
        sample["s1_words"] = tuple(
            (_probe(env, f"inner_icache.mainPipe.io_dataRead_resp_0_datas_{bank}", wide=True),
             *_collect(env, main_prefix, (
                 f"io_dataRead_resp_0_codes_{bank}",
                 f"s1_bankSramValid_0_{bank}" if bank < 7 else "s1_sramRespValid",
             )))
            for bank in range(8)
        )

    fire = "io_error_valid_REG" if sample["legacy_report"] else "s2_fire"
    sample["s2_fire"], s2_pc = _collect(env, main_prefix, (fire, "s2_vAddr_0_0_addr"))
    if sample["s2_fire"] and s2_pc == pc >> 1:
        sample["ifu_identity"] = tuple(_probe(env, f"inner_ifu.s1_fetchBlock_0_{field}") for field in (
            "ftqIdx_flag", "ftqIdx_value", "startVAddr_addr",
        ))
        sample["s2_state"] = _collect(env, main_prefix, (
            "s2_pTag", "s2_isCrossLine_0", "io_eccEnable",
        ))
        if not sample["legacy_report"]:
            sample["s2_req1_valid"] = _collect(env, main_prefix, ("s2_reqValid_1",))[0]
        sample["s2_meta"] = tuple(
            _collect(env, main_prefix, (
                f"s2_wayMask_0_{line}", f"s2_wayLookupEntry_0_maybeRvcMap_{line}",
                f"s2_wayLookupEntry_0_metaCodes_{line}", f"s2_sramHits_0_{line}",
            ))
            for line in range(line_count)
        )
        if not sample["legacy_report"]:
            sample["s2_meta_corrupt"] = _collect(env, main_prefix, (
                f"s2_corruptInfo_metaCorrupt_{line}" for line in range(line_count)
            ))
        sample["s2_words"] = tuple(
            (_probe(env, f"inner_icache.mainPipe.s2_sramDatas_0_{bank}", wide=True),
             *_collect(env, main_prefix, (
                f"s2_sramCodes_0_{bank}", f"s2_bankSramValid_0_{bank}",
                f"s2_corruptInfo_dataCorrupt_bankCorrupt_{bank}",
             )))
            for bank in range(8)
        )
    return sample


def _meta_parity_mismatch(raw):
    return ((raw >> 1).bit_count() & 1) != (raw & 1)


def _data_parity_mismatch(raw):
    return parity(raw >> 2) != ((raw >> 1) & 1)


def _prepare(env, case, *, pc, cross_line, latency, seed):
    first_line = pc & -LINE_BYTES
    lines = tuple(first_line + i * LINE_BYTES for i in range(1 + cross_line))
    # Indexed C.LI instructions distinguish bytes on real SRAM reads. Put a
    # legal 32-bit NOP across the boundary to exercise a same-page cross-line.
    payload = bytearray(b"".join((0x4281 | ((i % 32) << 2)).to_bytes(2, "little") for i in range(128)))
    if cross_line:
        payload[62:66] = (0x13).to_bytes(4, "little")
    boot = make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(bytes(payload), first_line), ProgramImage(build_idle_loop_program(), PARK_PC)),
        icache_parameters={
            "hit_latency": latency, "miss_latency": latency, "miss_rate": 1.0,
            "seed": seed, "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    )
    case.initialize(boot)
    agent = env.icache_ecc_agent
    agent.wait_resident(PARK_PC, max_cycles=4096)
    with stall_backend(env, cycles=32):
        ways = []
        for line in lines:
            drive_soft_prefetch(env, (line,))
            ways.append(agent.wait_resident(line, max_cycles=512))
    return lines, tuple(ways)


def _snapshot(agent, lines, ways):
    metadata = []
    words = []
    for line, way in zip(lines, ways):
        assert agent.resident_ways(line) == (way,), (line, way)
        metadata.append(agent.read_resident_meta(line))
        words.append(tuple(agent.read_resident_bank(line, bank=bank) for bank in range(8)))
    return tuple(metadata), tuple(words)


def _identity(sample, prefix):
    return sample[f"{prefix}_flag"], sample[f"{prefix}_value"]


def _is_accept(row, pc):
    main = row["main"]
    return main["ftq_valid"] and main["ftq_ready"] and main["req0_pc"] << 1 == pc


def _is_delivery(row, pc, identity):
    main = row["main"]
    return (main["toifu_valid"] and main["toifu_ready"] and main["toifu_req0_pc"] << 1 == pc
            and _identity(main, "toifu_req0") == identity)


def _check_transaction(samples, *, start, pc, lines, ways, meta, words, bank, fault):
    rows = {row["cycle"]: row for row in samples if row is not None and row["cycle"] >= start}
    accept, = [row for row in rows.values() if _is_accept(row, pc)]
    acceptance = accept["cycle"]
    main = accept["main"]
    identity = _identity(main, "req0")
    query, = [row for row in pfen_queries(samples, pc, 0) if start <= row["cycle"] < acceptance
              and (row["pf"]["req0_ftq_flag"], row["pf"]["req0_ftq_value"]) == identity]
    queried = query["cycle"]
    metadata_response = rows[queried + 1]
    enqueued, = [row for row in rows.values() if queried < row["cycle"] <= acceptance
                 and "meta_enqueued" in row and _identity(row["pf"], "way_ftq") == identity]
    pf = query["pf"]
    sets = tuple((line >> 6) & 0xFF for line in lines)
    assert pf["meta_valid"] and pf["meta_ready"] and pf["meta_set0"] == sets[0], pf
    assert pf["meta_double"] == pf["req0_cross_line"] == int(fault.cross_line), pf
    if fault.cross_line:
        assert pf["meta_set1"] == sets[1], pf
    assert not pf["two_prefetch"], pf
    assert not enqueued["pf"]["block1_valid"], enqueued["pf"]

    delivery, = [row for row in rows.values() if _is_delivery(row, pc, identity)]
    delivered = delivery["cycle"]
    out = delivery["main"]
    s1 = rows[acceptance + 1]
    s2 = rows[delivered + 1]
    assert s1 is delivery and _identity(out, "s1_req0") == identity, out
    assert out["s1_fire"] and not out["s1_flush"] and not out["s1_req1_valid"], out
    assert not (out["out0_exception"] or out["out0_mmio"] or out["out0_pbmt"] or out["toifu_req1_valid"]), out
    assert out["out0_paddr"] << 1 == pc and out["out0_cross_line"] == int(fault.cross_line), out
    assert main["way_valid"] and main["way_ready"] and main["data_read_valid"] and main["data_read_ready"], main
    assert not (main["real_two"] or main["way_real_two"] or main["data1_valid"]), main

    ptag = pc >> 12
    assert main["way0_ptag"] == enqueued["pf"]["way_ptag"] == ptag
    expected_meta = tuple((1 << way, (raw >> 1) & 0xFFFFFFFF, raw & 1) for way, raw in zip(ways, meta))
    assert metadata_response["meta_array"] == tuple((1, ptag, rvc, code) for _, rvc, code in expected_meta)
    assert enqueued["meta_enqueued"] == accept["meta_dequeued"] == s1["s1_meta"] == expected_meta

    assert s1["s1_state"] == (1, 0, 0), s1
    assert s2["s2_state"] == (ptag, int(fault.cross_line), 1), s2
    if not s2["legacy_report"]:
        assert not s2["s2_req1_valid"], s2
    assert s2["ifu_identity"] == (*identity, pc >> 1), s2
    expected_meta_bad = tuple(_meta_parity_mismatch(raw) for raw in meta)
    assert s2["s2_meta"] == tuple((*fields, 1) for fields in expected_meta), s2
    if not s2["legacy_report"]:
        assert s2["s2_meta_corrupt"] == tuple(map(int, expected_meta_bad)), s2

    masks = request_bank_masks(pc, main["req0_end"])
    assert masks == (main["data0_bank0"], main["data0_bank1"]), main
    assert bool(masks[1]) == fault.cross_line
    fault_line = int(fault.cross_line)
    if fault.target == "data":
        assert masks[fault_line] & (1 << bank), (fault, bank, masks)
    expected_data_bad = [False] * len(lines)
    for index, (valid, ready, waymask, *bank_sets) in enumerate(accept["physical_reads"]):
        if not (masks[0] | masks[1]) & (1 << index):
            assert not valid, (index, valid)
            continue
        line = int(bool(masks[1] & (1 << index)))
        way = ways[line]
        assert ready == valid == 1 and waymask == 1 << way and bank_sets[way] == sets[line], (index, way, bank_sets)
        assert main[f"data0_set{line}"] == sets[line] and main[f"data0_mask{line}"] == 1 << way
        assert main[f"way0_set{line}"] == sets[line]
        raw = words[line][index]
        word = (raw >> 2, (raw >> 1) & 1, 1)
        bad = _data_parity_mismatch(raw)
        assert s1["s1_words"][index] == word, (index, s1["s1_words"][index], word)
        assert s2["s2_words"][index] == (*word, int(bad)), (index, s2["s2_words"][index], word, bad)
        expected_data_bad[line] |= bad

    for line, (meta_bad, data_bad) in enumerate(zip(expected_meta_bad, expected_data_bad)):
        assert s2["main"][f"corrupt0_{line}"] == int(meta_bad or data_bad), s2
    assert expected_meta_bad == tuple(fault.target == "meta" and i == fault_line for i in range(len(lines)))
    assert expected_data_bad == [fault.target == "data" and i == fault_line for i in range(len(lines))]

    # Current RTL exposes the RERI encoding (addressError=0, dataError=1,
    # severity UEC=3). The cross-line vaddr preserves offset into the next line.
    paddr = pc + fault_line * LINE_BYTES
    report = (paddr, int(fault.target == "data"), 3)
    local_expected = (paddr, 1) if s2["legacy_report"] else report
    frontend_expected = (paddr,) if s2["legacy_report"] else report
    local_events = [row for row in rows.values() if row.get("local_report", (None,))[0] == paddr]
    frontend_events = [row for row in rows.values() if row.get("frontend_report", (None,))[0] == paddr]
    assert all(row["s2_fire"] for row in rows.values() if row["local_error"])
    assert [(row["cycle"], row["local_report"]) for row in local_events] == [(delivered + 1, local_expected)]
    assert [(row["cycle"], row["frontend_report"]) for row in frontend_events] == [(delivered + 4, frontend_expected)]
    return {"query": queried, "enqueue": enqueued["cycle"], "accept": acceptance, "deliver": delivered,
            "ftq": identity, "sets": sets, "ways": ways, "masks": masks,
            "local_report": local_expected, "frontend_report": frontend_expected,
            "meta_bad": expected_meta_bad, "data_bad": expected_data_bad}


def run_parity_fault(case, fault, *, pc, bank, latency, seed):
    env = case.env
    lines, ways = _prepare(env, case, pc=pc, cross_line=fault.cross_line, latency=latency, seed=seed)
    agent = env.icache_ecc_agent
    with case.capture(lambda cycle, active: _observe(cycle, active, pc, ways)) as samples:
        SetIcachePrefetch(False).run(env)
        prefetch_disabled = pfen_wait(case, samples, lambda row: not (
            row["pf"]["pf_enable"] or row["pf"]["s2_valid"]
        ), "prefetch disabled and old S2 drained")
        start = prefetch_disabled["cycle"] + 1
        assert not any(response.addr in lines for response in env.icache_agent.pending)
        before_meta, before_words = _snapshot(agent, lines, ways)
        assert not any(_meta_parity_mismatch(raw) for raw in before_meta)
        assert not any(_data_parity_mismatch(raw) for words in before_words for raw in words)
        line_index = int(fault.cross_line)
        try:
            if fault.target == "meta":
                injection = agent.inject_meta_ecc(lines[line_index])
            else:
                injection = agent.inject_data_ecc(lines[line_index], bank=bank)
            after_meta, after_words = _snapshot(agent, lines, ways)
            assert after_meta == tuple(raw ^ int(fault.target == "meta" and i == line_index)
                                       for i, raw in enumerate(before_meta))
            assert after_words == tuple(tuple(raw ^ (2 if fault.target == "data" and i == line_index and j == bank else 0)
                                               for j, raw in enumerate(words))
                                        for i, words in enumerate(before_words))
            agent.verify_persisted(injection)
            redirect_from_live_cfi(env, pc, f"{fault.tp_id}-{fault.name}", source_pc=PARK_PC)
            accept = pfen_wait(case, samples, lambda row: _is_accept(row, pc), f"{fault.name} hit/accept")
            identity = _identity(accept["main"], "req0")
            pfen_wait(case, samples, lambda row: _is_delivery(row, pc, identity), f"{fault.name} IFU delivery")
            env.step(6)
            evidence = _check_transaction(samples, start=start, pc=pc, lines=lines, ways=ways,
                                          meta=after_meta, words=after_words, bank=bank, fault=fault)
            agent.verify_persisted(injection)
        finally:
            agent.restore_all()
    assert not any(record["cycle"] >= start and record["address"] in lines
                   for record in env.icache_agent.request_records), env.icache_agent.request_records
    case.assert_clean()
    return {"tp_id": fault.tp_id, "pc": pc, "bank": bank if fault.target == "data" else None,
            "mutation": vars(injection).copy(), **evidence}


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize("fault", PARITY_FAULTS)
def test_ecc_parity_hit(env, fault, record_property):
    case = DirectedDutCase(env)
    line = CACHEABLE_BASE + (3 if fault.cross_line else 2) * 64
    pc = line + (32 if fault.cross_line else 8)
    evidence = run_parity_fault(case, fault, pc=pc, bank=0 if fault.cross_line else 2, latency=8, seed=0xEC01)
    record_property("icache_ecc", evidence)
