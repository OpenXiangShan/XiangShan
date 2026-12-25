"""Replayable parity faults on resident ICache lines."""

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.icache_data_ecc import parity, request_bank_masks
from env.support.random_regression import read_seed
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
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.support.dut_support import read_dut_signal


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")


def _read(env, signal, *, wide=False, required=True):
    path = f"Frontend_top.Frontend.{signal}"
    return read_dut_signal(env, (path, f"TOP.{path}"), required=required, wide=wide)


def _sample(cycle, env, pc, bank, line):
    sample = sample_pfen_cycle(cycle, env, line=pc & -LINE_BYTES, miss_unit=False)
    if sample is None:
        return None
    main = "inner_icache.mainPipe."
    sample["local_error"] = _read(env, main + "io_error_valid")
    sample["legacy_report"] = _read(env, "io_error_valid", required=False) is None
    output_valid = "io_error_ecc_error_valid" if sample["legacy_report"] else "io_error_valid"
    sample["output_error"] = _read(env, output_valid)
    if sample["local_error"]:
        fields = ("paddr", "report_to_beu") if sample["legacy_report"] else ("errorPaddr", "errorSource", "severity")
        sample["local_report"] = tuple(_read(env, main + "io_error_bits_" + field) for field in fields)
    if sample["output_error"]:
        sample["output_report"] = (_read(env, "io_error_ecc_error_bits"),) if sample["legacy_report"] else tuple(
            _read(env, "io_error_bits_" + field) for field in ("errorPaddr", "errorSource", "severity")
        )
    fire = "io_error_valid_REG" if sample["legacy_report"] else "s2_fire"
    if _read(env, main + fire) and _read(env, main + "s2_vAddr_0_0_addr") << 1 == pc:
        sample["input"] = {
            "meta": tuple(_read(env, main + field) for field in (
                "s2_pTag", f"s2_wayLookupEntry_0_maybeRvcMap_{line}", f"s2_wayLookupEntry_0_metaCodes_{line}",
            )),
            "data": _read(env, main + f"s2_sramDatas_0_{bank}", wide=True),
            "code": _read(env, main + f"s2_sramCodes_0_{bank}"),
            "bank_valid": _read(env, main + f"s2_bankSramValid_0_{bank}"),
            "hit": _read(env, main + f"s2_sramHits_0_{line}"),
            "ecc_enabled": _read(env, main + "io_eccEnable"),
            "ftq": tuple(_read(env, f"inner_ifu.s1_fetchBlock_0_ftqIdx_{field}") for field in ("flag", "value")),
        }
    return sample


def _meta_bad(raw):
    return ((raw >> 1).bit_count() & 1) != (raw & 1)


def _data_bad(raw):
    return parity(raw >> 2) != ((raw >> 1) & 1)


def _warm(env, case, lines, latency):
    payload = bytearray(b"".join((0x4281 | ((i % 32) << 2)).to_bytes(2, "little") for i in range(128)))
    if len(lines) == 2:
        payload[62:66] = (0x13).to_bytes(4, "little")
    config = make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(bytes(payload), lines[0]), ProgramImage(build_idle_loop_program(), PARK_PC)),
        icache_parameters={
            "hit_latency": latency, "miss_latency": latency, "miss_rate": 1.0,
            "seed": case.seed, "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    )
    case.initialize(config)
    agent = env.icache_ecc_agent
    agent.wait_resident(PARK_PC, max_cycles=4096)
    with stall_backend(env, cycles=32):
        ways = []
        for line in lines:
            drive_soft_prefetch(env, (line,))
            ways.append(agent.wait_resident(line, max_cycles=512))
    return tuple(ways)


def _snapshot(agent, lines):
    meta = tuple(agent.read_resident_meta(line) for line in lines)
    data = tuple(tuple(agent.read_resident_bank(line, bank=bank) for bank in range(8)) for line in lines)
    return meta, data


def _run(case, target, cross_line, pc, bank, latency):
    env = case.env
    agent = env.icache_ecc_agent
    lines = tuple((pc & -LINE_BYTES) + index * LINE_BYTES for index in range(1 + cross_line))
    fault_line = int(cross_line)
    fault_addr = lines[fault_line]
    ways = _warm(env, case, lines, latency)
    with case.capture(lambda cycle, active: _sample(cycle, active, pc, bank, fault_line)) as samples:
        SetIcachePrefetch(False).run(env)
        drained = pfen_wait(case, samples, lambda row: not (row["pf"]["pf_enable"] or row["pf"]["s2_valid"]),
                            "prefetch disabled and old S2 drained")
        start = drained["cycle"] + 1
        assert not any(pending.addr in lines for pending in env.icache_agent.pending)
        assert tuple(agent.resident_ways(line) for line in lines) == tuple((way,) for way in ways)
        clean_meta, clean_data = _snapshot(agent, lines)
        assert not any(_meta_bad(raw) for raw in clean_meta)
        assert not any(_data_bad(raw) for words in clean_data for raw in words)
        try:
            mutation = (agent.inject_meta_ecc(fault_addr) if target == "meta"
                        else agent.inject_data_ecc(fault_addr, bank=bank))
            meta, data = _snapshot(agent, lines)
            assert tuple(before ^ after for before, after in zip(clean_meta, meta)) == tuple(
                int(target == "meta" and index == fault_line) for index in range(len(lines))
            )
            assert tuple(tuple(before ^ after for before, after in zip(clean_words, words))
                         for clean_words, words in zip(clean_data, data)) == tuple(
                tuple(2 if target == "data" and index == fault_line and col == bank else 0 for col in range(8))
                for index in range(len(lines))
            )
            agent.verify_persisted(mutation)
            redirect_from_live_cfi(env, pc, f"ecc-{target}", source_pc=PARK_PC)
            accept = pfen_wait(case, samples, lambda row: row["cycle"] >= start
                               and row["main"]["ftq_valid"] and row["main"]["ftq_ready"]
                               and row["main"]["req0_pc"] << 1 == pc, "target MainPipe acceptance")
            req = accept["main"]
            identity = req["req0_flag"], req["req0_value"]
            delivery = pfen_wait(case, samples, lambda row: row["cycle"] > accept["cycle"]
                                 and row["main"]["toifu_valid"] and row["main"]["toifu_ready"]
                                 and row["main"]["toifu_req0_pc"] << 1 == pc
                                 and (row["main"]["toifu_req0_flag"], row["main"]["toifu_req0_value"]) == identity,
                                 "target IFU delivery")
            env.step(6)
            agent.verify_persisted(mutation)
        finally:
            agent.restore_all()

    requests = [row for row in pfen_queries(samples, pc, 0) if start <= row["cycle"] < accept["cycle"]
                and (row["pf"]["req0_ftq_flag"], row["pf"]["req0_ftq_value"]) == identity]
    query, = requests
    assert not query["pf"]["two_prefetch"] and query["pf"]["req0_cross_line"] == int(cross_line), query
    assert query["pf"]["meta_valid"] and query["pf"]["meta_ready"], query
    assert req["way_valid"] and req["way_ready"] and req["data_read_valid"] and req["data_read_ready"], req
    assert not (req["real_two"] or req["data1_valid"]), req
    masks = request_bank_masks(pc, req["req0_end"])
    assert masks == (req["data0_bank0"], req["data0_bank1"]) and bool(masks[1]) == cross_line
    assert masks[fault_line] & (1 << bank), (bank, masks)
    for index, (line, way) in enumerate(zip(lines, ways)):
        assert req[f"way0_mask{index}"] == req[f"data0_mask{index}"] == 1 << way
        assert req[f"way0_set{index}"] == req[f"data0_set{index}"] == (line >> 6) & 0xFF

    t = delivery["cycle"]
    out = delivery["main"]
    assert t == accept["cycle"] + 1 and out["s1_fire"] and not out["s1_flush"], out
    assert out["out0_paddr"] << 1 == pc and out["out0_cross_line"] == int(cross_line), out
    assert not (out["toifu_req1_valid"] or out["out0_exception"] or out["out0_pbmt"] or out["out0_mmio"]), out
    rows = {row["cycle"]: row for row in samples if row is not None and row["cycle"] >= start}
    s2 = rows[t + 1]["input"]
    assert s2["ftq"] == identity and s2["ecc_enabled"] == s2["hit"] == s2["bank_valid"] == 1, s2
    assert s2["meta"] == (pc >> 12, (meta[fault_line] >> 1) & 0xFFFFFFFF, meta[fault_line] & 1), s2
    assert (s2["data"], s2["code"]) == (data[fault_line][bank] >> 2, (data[fault_line][bank] >> 1) & 1), s2
    for index, raw in enumerate(meta):
        selected_bad = any(_data_bad(word) for col, word in enumerate(data[index]) if masks[index] & (1 << col))
        assert (_meta_bad(raw), selected_bad) == (
            target == "meta" and index == fault_line, target == "data" and index == fault_line,
        )
        assert rows[t + 1]["main"][f"corrupt0_{index}"] == int(_meta_bad(raw) or selected_bad)
    paddr = pc + fault_line * LINE_BYTES
    report = (paddr, int(target == "data"), 3)
    local_report = (paddr, 1) if rows[t + 1]["legacy_report"] else report
    output_report = (paddr,) if rows[t + 1]["legacy_report"] else report
    for field, delay, expected in (("local_report", 1, local_report), ("output_report", 4, output_report)):
        assert rows[t + delay].get(field) == expected, (field, rows[t + delay])
        assert [cycle for cycle, row in rows.items() if row.get(field, (None,))[0] == paddr] == [t + delay]
    assert not any(record["cycle"] >= start and record["address"] in lines
                   for record in env.icache_agent.request_records)
    case.assert_clean()
    return {"ftq": identity, "sets": [(line >> 6) & 0xFF for line in lines], "ways": ways,
            "bank_masks": masks, "delivery": t, "local_report": local_report, "frontend_report": output_report,
            "mutation": vars(mutation).copy()}


@pytest.mark.parametrize(
    ("tp_id", "target", "cross_line"),
    [pytest.param(tp_id, target, cross, id=f"{tp_id}-{target}-{'cross-line' if cross else 'single-line'}",
                  marks=pytest.mark.funcov_tps(tp_id))
     for tp_id, target in (("CCH-IC-ECC-001", "meta"), ("CCH-IC-ECC-009", "data"))
     for cross in (False, True)],
)
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_ecc_parity_hit_random(env, tp_id, target, cross_line, ordinal, record_property):
    shape = "cross-line" if cross_line else "single-line"
    case = RandomDutCase(
        env, scenario_label=f"ecc-{target}-{shape}", ordinal=ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0xEC010009),
    )
    line = CACHEABLE_BASE + case.rng.randrange(1, 16) * LINE_BYTES
    offset = 32 if cross_line else case.rng.choice((0, 2, 4, 6, 8))
    bank = 0 if cross_line else case.rng.randrange(offset // 8, 4)
    parameters = {"pc": line + offset, "bank": bank, "latency": case.rng.randrange(6, 18)}
    case.record({"tp_id": tp_id, **parameters})
    evidence = _run(case, target, cross_line, **parameters)
    record_property("icache_ecc", {"tp_id": tp_id, "seed": case.seed, "ordinal": case.ordinal,
                                  **parameters, **evidence})
