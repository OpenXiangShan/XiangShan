"""Bank routing and response checks for resident single-block SRAM reads."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.icache_data_ecc import parity, request_bank_masks
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    _icache_probe,
    build_idle_loop_program,
    drive_soft_prefetch,
    ftq_id,
    make_program_init_config,
    pfen_wait,
    redirect_from_live_cfi,
    sample_mainpipe_cycle,
    sample_prefetchpipe_cycle,
    stall_backend,
)


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

# Kunminghu v3 Frontend DefaultConfig geometry.
_META_BANKS = 2
_DATA_BANKS = 8
_WAYS = 4
_SETS = 256
_BANK_BYTES = LINE_BYTES // _DATA_BANKS
SRAM_READ_POINTS = {
    False: ("CCH-IC-SRAM-001", "CCH-IC-SRAM-007"),
    True: ("CCH-IC-SRAM-002", "CCH-IC-SRAM-008"),
}
SRAM_READ_LAYOUTS = [
    pytest.param(cross_line, id=layout, marks=pytest.mark.funcov_tps(*SRAM_READ_POINTS[cross_line]))
    for cross_line, layout in ((False, "single-line"), (True, "cross-line"))
]


def _read_fields(env, module, *fields):
    return tuple(_icache_probe(env, f"{module}.{field}") for field in fields)


def _main_id(main, prefix):
    return main[f"{prefix}_flag"], main[f"{prefix}_value"]


def _accepts(main, pc):
    return main["ftq_valid"] and main["ftq_ready"] and main["req0_pc"] << 1 == pc


def _delivers(main, pc, identity):
    return (main["toifu_valid"] and main["toifu_ready"] and main["toifu_req0_pc"] << 1 == pc
            and _main_id(main, "toifu_req0") == identity)


def _observe(cycle, env, pc, line_count):
    pf = sample_prefetchpipe_cycle(cycle, env)
    main = sample_mainpipe_cycle(cycle, env)
    row = {
        "cycle": cycle, "pf": pf, "main": main,
        "writes": _read_fields(env, "missUnit", "io_metaWrite_req_valid", "io_dataWrite_req_valid"),
        "meta_resend": _icache_probe(env, "prefetcher.s1_needMeta"),
    }
    if pf["ftq_valid"] and pf["ftq_ready"] and pf["req0_addr"] << 1 == pc and pf["req0_source"] == 0:
        row["meta_banks"] = tuple(
            _read_fields(env, f"metaArray.banks_{bank}", "io_read_req_valid", "io_read_req_ready",
                         "io_read_req_bits_setIdx")
            for bank in range(_META_BANKS)
        )
    if "meta_banks" in row or _icache_probe(env, "prefetcher.s1_req_0_startVAddr_addr") << 1 == pc:
        row["meta_response"] = tuple(
            tuple(
                _read_fields(env, "prefetcher", *(f"io_metaRead_resp_entries_{line}_{way}_{field}"
                             for field in ("valid", "bits_meta_phyTag", "bits_meta_maybeRvcMap")))
                for way in range(_WAYS)
            )
            for line in range(line_count)
        )
    if _accepts(main, pc):
        row["data_banks"] = tuple(
            _read_fields(env, f"dataArray.banks_{bank}", "io_read_req_valid", "io_read_req_ready",
                         "io_read_req_bits_waymask", *(f"io_read_req_bits_setIdx_{way}" for way in range(_WAYS)))
            for bank in range(_DATA_BANKS)
        )
    if main["s1_valid"] and main["s1_req0_pc"] << 1 == pc:
        row["data_response"] = tuple(
            (_icache_probe(env, f"mainPipe.io_dataRead_resp_0_datas_{bank}", wide=True),
             _icache_probe(env, f"mainPipe.io_dataRead_resp_0_codes_{bank}"))
            for bank in range(_DATA_BANKS)
        )
        row["sram_valid"] = _icache_probe(env, "mainPipe.s1_sramRespValid")
    return row


def _payload(pattern, cross_line):
    # Indexed C.LI x5 instructions make the bank and line contents distinct.
    # For the cross-line case a 32-bit NOP makes the first block use line 1.
    data = bytearray(b"".join(
        (0x4281 | (((index + pattern + index // 32) % 32) << 2)).to_bytes(2, "little")
        for index in range(128)
    ))
    if cross_line:
        data[62:66] = (0x13).to_bytes(4, "little")
    return bytes(data)


def _rvc_bits(data):
    return sum(int(data[i] & 3 != 3) << (i // 2) for i in range(0, len(data), 2))


def _check_meta(rows, query, accepted, identity, lines, sets, ways, payload):
    pf = query["pf"]
    assert pf["meta_valid"] and pf["meta_ready"] and not pf["two_prefetch"], pf
    cross_line = len(lines) == 2
    assert pf["meta_double"] == pf["req0_cross_line"] == cross_line, pf
    assert tuple(pf[f"meta_set{i}"] for i in range(len(sets))) == sets, pf
    reads = query["meta_banks"]
    expected_banks = {vset % _META_BANKS: vset // _META_BANKS for vset in sets}
    for bank, (valid, ready, physical_set) in enumerate(reads):
        assert bool(valid) == (bank in expected_banks), reads
        if valid:
            assert ready and physical_set == expected_banks[bank], reads
    response = rows[query["cycle"] + 1]
    assert ftq_id(response["pf"], "s1") == identity, response["pf"]
    for index, (line, way, entries) in enumerate(zip(lines, ways, response["meta_response"], strict=True)):
        ptag = line >> 12
        expected_rvc = _rvc_bits(payload[index * LINE_BYTES:(index + 1) * LINE_BYTES])
        assert entries[way] == (1, ptag, expected_rvc), (line, entries, way)
        assert [index for index, (valid, tag, _) in enumerate(entries) if valid and tag == ptag] == [way], entries
    enqueued, = [
        row for row in rows.values() if query["cycle"] < row["cycle"] <= accepted["cycle"]
        and row["pf"]["way_valid"] and row["pf"]["way_ready"] and ftq_id(row["pf"], "way") == identity
    ]
    assert not any(rows[cycle]["meta_resend"] for cycle in range(query["cycle"], enqueued["cycle"] + 1))
    assert not enqueued["pf"]["block1_valid"], enqueued["pf"]
    assert enqueued["pf"]["way_ptag"] == lines[0] >> 12, enqueued["pf"]
    assert not (enqueued["pf"]["way_exception"] or enqueued["pf"]["way_pbmt"] or enqueued["pf"]["way_mmio"])
    assert tuple(enqueued["pf"][f"way_set{i}"] for i in range(len(sets))) == sets, enqueued["pf"]
    assert tuple(enqueued["pf"][f"way_mask{i}"] for i in range(len(ways))) == tuple(1 << way for way in ways)
    return enqueued["cycle"]


def _check_data(rows, accepted, delivery, pc, identity, sets, ways, payload):
    main = accepted["main"]
    assert main["way_valid"] and main["way_ready"] and main["data_read_valid"] and main["data_read_ready"], main
    assert not (main["real_two"] or main["way_real_two"] or main["data1_valid"]), main
    assert main["way0_ptag"] == pc >> 12, main
    for line, (vset, way) in enumerate(zip(sets, ways, strict=True)):
        assert (main[f"data0_set{line}"], main[f"data0_mask{line}"]) == (vset, 1 << way), main
        assert (main[f"way0_set{line}"], main[f"way0_mask{line}"]) == (vset, 1 << way), main
    masks = request_bank_masks(pc, main["req0_end"])
    assert (main["data0_bank0"], main["data0_bank1"]) == masks, main
    assert bool(masks[1]) == (len(sets) == 2), masks
    response = rows[accepted["cycle"] + 1]
    assert response["sram_valid"] and _main_id(response["main"], "s1_req0") == identity, response
    for bank, (valid, ready, waymask, *bank_sets) in enumerate(accepted["data_banks"]):
        if not (masks[0] | masks[1]) & (1 << bank):
            assert not valid and not waymask, (bank, valid, waymask)
            continue
        line = int(bool(masks[1] & (1 << bank)))
        assert valid and ready and waymask == 1 << ways[line] and bank_sets[ways[line]] == sets[line], (bank, main)
        offset = line * LINE_BYTES + bank * _BANK_BYTES
        data = int.from_bytes(payload[offset:offset + _BANK_BYTES], "little")
        assert response["data_response"][bank] == (data, parity(data)), (bank, line, response)

    out = delivery["main"]
    end_pc = (pc & -32) + 2 * main["req0_end"]
    size = (end_pc - pc) // 2 + 1
    assert out["s1_fire"] and not out["s1_flush"] and _main_id(out, "s1_req0") == identity, out
    assert out["out0_size"] == size and out["first_range"] == out["total_range"] == (1 << size) - 1, out
    assert out["out0_paddr"] << 1 == pc and bool(out["out0_cross_line"]) == (len(sets) == 2), out
    assert not (out["toifu_req1_valid"] or out["out0_exception"] or out["out0_pbmt"] or out["out0_mmio"]), out
    offset = pc % LINE_BYTES
    # A cross-line response stores low banks of the second line at the low
    # end of the data bus. Apply the same circular addressing as the IFU.
    bank_data = out["out0_data"].to_bytes(2 * LINE_BYTES, "little")[:LINE_BYTES]
    observed = (bank_data + bank_data)[offset:offset + 2 * size]
    expected = payload[offset:offset + 2 * size]
    assert observed == expected, (observed.hex(), expected.hex(), out)
    assert out["rvc_map"] == _rvc_bits(expected), out
    corrupt = rows[delivery["cycle"] + 1]["main"]
    assert not corrupt["corrupt0_0"] and not corrupt["corrupt0_1"], corrupt
    return masks


def run_sram_read(case, *, pc, cross_line, pattern, latency, seed):
    env = case.env
    first_line = pc & -LINE_BYTES
    lines = tuple(first_line + index * LINE_BYTES for index in range(1 + cross_line))
    sets = tuple((line // LINE_BYTES) % _SETS for line in lines)
    payload = _payload(pattern, cross_line)
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(build_idle_loop_program(), PARK_PC), ProgramImage(payload, first_line)),
        before_release=(SetIcachePrefetch(True),),
        icache_parameters=dict(hit_latency=latency, miss_latency=latency, miss_rate=1.0,
                               seed=seed, back_to_back_rate=0.0),
    ))
    agent = env.icache_ecc_agent
    agent.wait_resident(PARK_PC, max_cycles=4096)
    with stall_backend(env, cycles=32):
        ways = []
        for line in lines:
            drive_soft_prefetch(env, (line,))
            ways.append(agent.wait_resident(line, max_cycles=512))
    for index, (line, way) in enumerate(zip(lines, ways, strict=True)):
        assert agent.resident_ways(line) == (way,)
        assert agent.read_resident_line(line) == payload[index * LINE_BYTES:(index + 1) * LINE_BYTES]

    with case.capture(lambda cycle, active: _observe(cycle, active, pc, len(lines))) as samples:
        SetIcachePrefetch(False).run(env)
        pfen_wait(case, samples, lambda row: not (row["pf"]["pf_enable"] or row["pf"]["s2_valid"]),
                  "old prefetch work drains")
        redirect_from_live_cfi(env, pc, "icache-sram-read", source_pc=PARK_PC)
        accepted = pfen_wait(case, samples, lambda row: _accepts(row["main"], pc), "target MainPipe acceptance")
        identity = _main_id(accepted["main"], "req0")
        delivery = pfen_wait(case, samples, lambda row: _delivers(row["main"], pc, identity), "target IFU delivery")
        env.step(4)

    query, = [row for row in samples if "meta_banks" in row and ftq_id(row["pf"], "req0") == identity]
    assert query["cycle"] < accepted["cycle"] < delivery["cycle"]
    assert sum(_accepts(row["main"], pc) and _main_id(row["main"], "req0") == identity for row in samples) == 1
    assert sum(_delivers(row["main"], pc, identity) for row in samples) == 1
    assert not any(record["cycle"] >= query["cycle"] and record["address"] in lines
                   for record in env.icache_agent.request_records), env.icache_agent.request_records
    rows = {row["cycle"]: row for row in samples if row["cycle"] >= query["cycle"]}
    assert all(row["writes"] == (0, 0) for cycle, row in rows.items() if cycle <= delivery["cycle"])
    enqueue = _check_meta(rows, query, accepted, identity, lines, sets, ways, payload)
    masks = _check_data(rows, accepted, delivery, pc, identity, sets, ways, payload)
    case.assert_clean()
    return {"pc": pc, "ftq": identity, "sets": sets, "ways": ways, "bank_masks": masks,
            "meta_query": query["cycle"], "enqueue": enqueue, "accept": accepted["cycle"],
            "delivery": delivery["cycle"]}


@pytest.mark.parametrize("cross_line", SRAM_READ_LAYOUTS)
def test_sram_resident_read(env, cross_line, record_property):
    line = CACHEABLE_BASE + (3 if cross_line else 2) * LINE_BYTES
    pc = line + (32 if cross_line else 8)
    record_property("icache_sram", run_sram_read(
        DirectedDutCase(env), pc=pc, cross_line=cross_line, pattern=3, latency=8, seed=0x5A4D,
    ))
