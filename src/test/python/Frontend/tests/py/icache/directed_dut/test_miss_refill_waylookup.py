"""A refill updates only the matching, unconsumed WayLookup records."""

import os

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE,
    LINE_BYTES,
    PARK_PC,
    SetIcachePrefetch,
    _icache_probe,
    build_idle_loop_program,
    build_nop_program,
    drive_soft_prefetch,
    make_program_init_config,
    redirect_from_live_cfi,
    stall_backend,
)

pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]
DEPTH = 32
START = CACHEABLE_BASE
FIRST_COLD = START + 4 * 64
PROGRAM = build_nop_program(2048)


def _read(env, path):
    return _icache_probe(env, "wayLookup." + path, wide=True)


def _sample(cycle, env):
    read = lambda signal: _read(env, signal)
    head = read("readPtr_flag") * DEPTH + read("readPtr_value")
    tail = read("writePtr_flag") * DEPTH + read("writePtr_value")
    row = dict(cycle=cycle, head=head, tail=tail,
               read_valid=read("io_toMainPipe_valid"),
               second_valid=read("io_toMainPipe_bits_wayLookupInfo_1_valid"),
               read_ready=read("io_toMainPipe_ready"), writes=[], entries={})
    if read("io_write_valid") and read("io_write_ready"):
        for block in range(1 + read("io_write_bits_blocks_1_valid")):
            prefix = f"io_write_bits_blocks_{block}_bits_ftqIdx_"
            row["writes"].append((read(prefix + "flag"), read(prefix + "value")))
    for index in [(head + offset) % (DEPTH * 2) for offset in range((tail - head) % (DEPTH * 2))]:
        prefix = f"entries_{index % DEPTH}_"
        tag = read(prefix + "pTag")
        row["entries"][index] = tuple((tag, *(read(prefix + f"{field}_{port}") for field in (
            "vSetIdx", "waymask", "maybeRvcMap", "metaCodes"
        ))) for port in (0, 1))
    if read("io_update_valid"):
        row["update"] = tuple(read("io_update_bits_" + field) for field in (
            "blkPAddr", "vSetIdx", "waymask", "maybeRvcMap", "corrupt"
        ))
    return row


def _matches(row, address):
    tag, vset = address >> 12, (address >> 6) & 255
    return [(entry, port) for entry, fields in row["entries"].items()
            for port, (p_tag, idx, *_rest) in enumerate(fields)
            if (p_tag, idx) == (tag, vset)]


def _select(row, pending, position):
    for transaction in pending:
        if transaction.addr < FIRST_COLD:
            continue
        matches = _matches(row, transaction.addr)
        ranks = [(entry - row["head"]) % (DEPTH * 2) for entry, _ in matches]
        tail = (row["tail"] - 1) % (DEPTH * 2)
        at_position = (bool(ranks) and min(ranks) > 1 and any(i == tail for i, _ in matches)
                       if position == "tail" else bool(ranks) and min(ranks) == position)
        if at_position and all(row["entries"][i][p][2] == 0 for i, p in matches):
            return transaction
    return None


@pytest.mark.parametrize("position", [
    pytest.param(0, id="head", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-025")),
    pytest.param(1, id="second", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-025")),
    pytest.param(2, id="later", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-025")),
    pytest.param("tail", id="tail", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-025")),
])
def test_miss_refill_waylookup_update(env, position, record_property):
    case = DirectedDutCase(env)
    agent = env.icache_agent
    tail_case = position == "tail"
    images = (ProgramImage(PROGRAM, START),)
    if tail_case:
        images += (ProgramImage(build_idle_loop_program(), PARK_PC),)
    with case.capture(_sample) as samples:
        case.initialize(make_program_init_config(
            env.config, reset_vector=PARK_PC if tail_case else START, images=images,
            before_release=(SetIcachePrefetch(True),),
            icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0,
                                  seed=0x6225, back_to_back_rate=0.0),
        ))
        # Capture the first enqueues even when the first SRAM line is still
        # cold, then hold subsequent refills to build the queue.
        env.icache_ecc_agent.wait_resident(PARK_PC if tail_case else START)
        if tail_case:
            SetIcachePrefetch(False).run(env)
            env.step(8)
        agent.configure(hit_latency=300, miss_latency=300, miss_rate=1.0,
                        seed=0x6225, back_to_back_rate=0.0)
        if tail_case:
            tail_address = START + (DEPTH - 1) * LINE_BYTES
            redirect_from_live_cfi(env, START, "waylookup-tail-miss-gate", source_pc=PARK_PC)
            case.wait_until(samples, lambda _: any(p.addr == START for p in agent.pending),
                            max_cycles=96, label="head demand miss holds WayLookup")
            SetIcachePrefetch(True).run(env)
            env.step(4)
            drive_soft_prefetch(env, (tail_address,))
            case.wait_until(samples, lambda _: any(p.addr == tail_address for p in agent.pending),
                            max_cycles=64, label="software refill for eventual tail has been issued")
            SetIcachePrefetch(False).run(env)
            env.step(8)

        def reached(rows):
            # Wait for an older miss to hold MainPipe before choosing a
            # position. Otherwise warm demand fetches can advance the queue
            # while the two target beats are on their way back.
            recent = rows[-5:]
            return (len(recent) == 5
                    and len({r["head"] for r in recent}) == 1
                    and (position != "tail" or len({r["tail"] for r in recent}) == 1)
                    and not any(r["read_ready"] for r in recent)
                    and _select(rows[-1], agent.pending, position) is not None)

        case.wait_until(samples, reached, max_cycles=180,
                        label=f"pending refill for a held WayLookup record at position {position}")
        target = _select(samples[-1], agent.pending, position)
        address, source = target.addr, target.source
        assert target.beat_idx == 0 and all(p.beat_idx == 0 for p in agent.pending)
        # Return the target first. TileLink permits distinct source IDs to
        # finish out of issue order. Both beats still belong to one real A.
        agent.pending.remove(target)
        agent.pending.appendleft(target)
        target.ready_cycle = env.current_cycle
        case.wait_until(samples, lambda rows: bool(rows and rows[-1].get("update", (None,))[0] == address >> 6),
                        max_cycles=12, label="target refill updates WayLookup")
        updating = samples[-1]
        env.step(1)
        after = samples[-1]
        for p in agent.pending:
            p.ready_cycle = min(p.ready_cycle, env.current_cycle)
        if tail_case:
            # The held demand leaves a long span of intervening cold lines.
            # Restore the normal delay for new requests once the update lands.
            agent.configure(hit_latency=8, miss_latency=8, miss_rate=1.0,
                            seed=0x6225, back_to_back_rate=0.0)
        case.wait_until(samples, lambda rows: all(entry not in rows[-1]["entries"]
                                                 for entry, _ in _matches(updating, address)),
                        max_cycles=540 if tail_case else 240, label="updated WayLookup entries consumed")

    update_block, vset, mask, update_hints, corrupt = updating["update"]
    assert (update_block, vset, corrupt) == (address >> 6, (address >> 6) & 255, 0)
    assert mask.bit_count() == 1
    req, = [a for a in agent.request_records if a["address"] == address]
    grants = [d for d in agent.response_records if d["address"] == address]
    assert [d["beat_idx"] for d in grants] == [0, 1]
    assert all(d["source"] == source == req["source"] and not (d["corrupt"] or d["denied"]) for d in grants)
    assert req["cycle"] < grants[0]["cycle"] < grants[1]["cycle"] < updating["cycle"]
    result = env.memory.read_block(address, 64)
    hints = sum(int(result[i] & 3 != 3) << (i // 2) for i in range(0, 64, 2))
    assert hints == update_hints
    parity = ((address >> 12).bit_count() + hints.bit_count()) % 2
    matches = _matches(updating, address)
    assert matches, {"address": hex(address), "updating": updating}
    actual_position = min((entry - updating["head"]) % (DEPTH * 2) for entry, _ in matches)
    if position == "tail":
        assert actual_position > 1
        assert (updating["tail"] - 1) % (DEPTH * 2) in {entry for entry, _ in matches}
    else:
        assert actual_position == position
    assert bool(updating["read_valid"]) == (position != 0)
    assert bool(updating["second_valid"]) == (actual_position > 1)

    identities = {}
    for row in samples:
        if row["cycle"] > updating["cycle"]:
            break
        for i, ftq in enumerate(row["writes"]):
            identities[(row["tail"] + i) % (DEPTH * 2)] = (ftq, row["cycle"])
    for entry, fields in updating["entries"].items():
        if entry not in after["entries"]:
            assert all(entry != match[0] for match in matches)
            continue
        for port, fields_before in enumerate(fields):
            fields_after = after["entries"][entry][port]
            if (entry, port) in matches:
                assert fields_before[2] == 0
                assert fields_after == (address >> 12, vset, mask, hints, parity)
            else:
                assert fields_before == fields_after
    consumed = []
    for entry in dict.fromkeys(slot for slot, _ in matches):
        ftq, accepted = identities[entry]
        removed = next(s for i, s in enumerate(samples) if s["cycle"] > updating["cycle"]
                       and entry in samples[i - 1]["entries"] and entry not in s["entries"])
        previous = next(s for s in samples if s["cycle"] == removed["cycle"] - 1)
        assert previous["read_valid"] and previous["read_ready"]
        assert (entry - previous["head"]) % (DEPTH * 2) in (0, 1)
        assert all(previous["entries"][entry][port][2:] == (mask, hints, parity)
                   for slot, port in matches if slot == entry)
        consumed.append(dict(slot=entry, ftq=ftq, accepted=accepted, consumed=previous["cycle"]))
    case.assert_clean()
    record_property("icache_mshr_waylookup", dict(source=source, position=position, mask=mask,
                                                   actual_position=actual_position,
                                                   grants=[d["cycle"] for d in grants],
                                                   update=updating["cycle"], identities=consumed))


@pytest.mark.parametrize("offset,position", [
    pytest.param(1, 0, id="head", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-027")),
    pytest.param(2, 1, id="second", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-027")),
    pytest.param(4, 3, id="later", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-027")),
    pytest.param(31, "tail", id="tail", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-027")),
])
def test_miss_refill_waylookup_replaced(env, offset, position, record_property):
    """Return a clean refill that replaces a pending WayLookup hit."""
    case = DirectedDutCase(env)
    victim_line = START + offset * LINE_BYTES
    alias_stride = 256 * LINE_BYTES
    aliases = [victim_line + way * alias_stride for way in range(1, 5)]
    replacement = aliases[-1]
    fills = [victim_line, *aliases[:-1]]
    replacement_payload = b"\x81\x42" * (LINE_BYTES // 2)
    agent = env.icache_agent
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(PROGRAM, START), ProgramImage(build_idle_loop_program(), PARK_PC),
                *(ProgramImage(replacement_payload, pc) for pc in aliases)),
        before_release=(SetIcachePrefetch(True),),
        icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0,
                              seed=0x6227, back_to_back_rate=0.0),
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    with stall_backend(env, cycles=96):
        for pc in fills:
            drive_soft_prefetch(env, (pc,))
            env.icache_ecc_agent.wait_resident(pc, max_cycles=128)
        SetIcachePrefetch(False).run(env)
        env.step(8)
    victim_way, = env.icache_ecc_agent.resident_ways(victim_line)
    initial_mask = 1 << victim_way
    agent.configure(hit_latency=220, miss_latency=220, miss_rate=1.0,
                    seed=0x6227, back_to_back_rate=0.0)

    def sample(cycle, active_env):
        row = _sample(cycle, active_env)
        if (_icache_probe(active_env, "missUnit.io_victim_req_valid")
                and _icache_probe(active_env, "missUnit.io_memAcquire_bits_address") == replacement):
            row["victim"] = (_icache_probe(active_env, "missUnit.io_victim_req_bits_vSetIdx"),
                             _icache_probe(active_env, "missUnit.io_victim_resp_way"))
        return row

    with case.capture(sample) as samples:
        redirect_from_live_cfi(env, START, "waylookup-hold-hit-behind-gate", source_pc=PARK_PC)
        case.wait_until(samples, lambda rows: rows and (position == "tail" or _matches(rows[-1], victim_line))
                        and any(p.addr == START for p in agent.pending), max_cycles=96,
                        label="cold demand gates WayLookup")
        SetIcachePrefetch(True).run(env)
        env.step(4)
        drive_soft_prefetch(env, (replacement,))
        case.wait_until(samples, lambda rows: any(p.addr == replacement for p in agent.pending),
                        max_cycles=72, label="conflicting software refill sent")
        SetIcachePrefetch(False).run(env)
        target = next(p for p in agent.pending if p.addr == replacement)
        if position == "tail":
            case.wait_until(samples, lambda rows: len(rows) >= 5
                            and len({r["tail"] for r in rows[-5:]}) == 1
                            and (rows[-1]["tail"] - 1) % (DEPTH * 2)
                            in {i for i, _ in _matches(rows[-1], victim_line)},
                            max_cycles=96, label="victim hit held at WayLookup tail")
        assert all(p.beat_idx == 0 for p in agent.pending)
        assert any(p.addr == START for p in agent.pending)
        agent.pending.remove(target)
        agent.pending.appendleft(target)
        target.ready_cycle = env.current_cycle
        case.wait_until(samples, lambda rows: rows and rows[-1].get("update", (None,))[0] == replacement >> 6,
                        max_cycles=12, label="conflicting refill reaches WayLookup")
        updating = samples[-1]
        env.step(1)
        after = samples[-1]
        for p in agent.pending:
            p.ready_cycle = min(p.ready_cycle, env.current_cycle)
        agent.configure(hit_latency=8, miss_latency=8, miss_rate=1.0,
                        seed=0x6227, back_to_back_rate=0.0)
        matches = [(entry, port) for entry, port in _matches(updating, victim_line)
                   if updating["entries"][entry][port][2] == initial_mask]
        assert matches, {
            "address": hex(victim_line), "victim_way": victim_way,
            "eviction": updating["update"], "entry_keys": _matches(updating, victim_line),
        }
        case.wait_until(samples, lambda rows: all(entry not in rows[-1]["entries"] for entry, _ in matches),
                        max_cycles=540 if position == "tail" else 320, label="updated former hits consumed")
        env.icache_ecc_agent.wait_resident(victim_line, max_cycles=480)

    vset = (victim_line >> 6) & 255
    assert [s["victim"] for s in samples if "victim" in s] == [(vset, victim_way)]
    assert updating["update"][:3] == (replacement >> 6, vset, initial_mask)
    assert not updating["update"][4]
    sent, = [r for r in agent.request_records if r["address"] == replacement]
    grants = [r for r in agent.response_records if r["address"] == replacement]
    assert [(r["source"], r["beat_idx"]) for r in grants] == [(sent["source"], 0), (sent["source"], 1)]
    assert all(not (r["denied"] or r["corrupt"]) for r in grants)
    assert sent["cycle"] < grants[0]["cycle"] < grants[1]["cycle"]
    # L2 records the D drive, and the capture sees transfer acceptance one cycle later.
    assert grants[-1]["cycle"] + 2 == updating["cycle"]
    positions = [(entry - updating["head"]) % (DEPTH * 2) for entry, _ in matches]
    if position == "tail":
        assert (updating["tail"] - 1) % (DEPTH * 2) in {entry for entry, _ in matches}
        assert min(positions) > 1
    else:
        assert min(positions) == position, {"expected": position, "actual": positions}
    assert updating["read_valid"] == (0 not in positions)
    assert updating["second_valid"] == (0 not in positions and 1 not in positions)
    identities = {}
    for row in samples:
        if row["cycle"] > updating["cycle"]:
            break
        for i, ftq in enumerate(row["writes"]):
            identities[(row["tail"] + i) % (DEPTH * 2)] = (ftq, row["cycle"])

    consumed = []
    for entry, port in matches:
        original = updating["entries"][entry][port]
        assert original[:3] == (victim_line >> 12, vset, initial_mask)
        expected = (original[0], original[1], 0, original[3], original[4])
        assert after["entries"][entry][port] == expected
        for i in range(1, len(samples)):
            row = samples[i]
            if row["cycle"] <= updating["cycle"] or entry in row["entries"]:
                continue
            previous = samples[i - 1]
            assert previous["read_valid"] and previous["read_ready"]
            assert previous["entries"][entry][port] == expected
            assert (entry - previous["head"]) % (DEPTH * 2) in (0, 1)
            consumed.append((entry, port, identities[entry], previous["cycle"]))
            break
        else:
            pytest.fail(f"WayLookup entry {entry} never consumed")
    for entry, fields in updating["entries"].items():
        if entry in after["entries"]:
            for port, original in enumerate(fields):
                if (entry, port) not in matches:
                    overwritten = original[1] == vset and original[2] == initial_mask
                    assert after["entries"][entry][port] == (
                        (original[0], original[1], 0, original[3], original[4]) if overwritten else original
                    )

    original, replay = [r for r in agent.request_records if r["address"] == victim_line]
    assert original["cycle"] < updating["cycle"] < replay["cycle"]
    assert replay["source"] < 4
    assert env.icache_ecc_agent.read_resident_line(victim_line) == env.memory.read_block(victim_line, LINE_BYTES)
    case.assert_clean()
    record_property("icache_mshr_waylookup_replaced",
                    dict(address=victim_line, new_address=replacement, mask=initial_mask,
                         source=sent["source"], grants=[g["cycle"] for g in grants],
                         update=updating["cycle"], positions=positions, consumed=consumed))


def _sample_prefetch_update(cycle, env):
    def read(signal):
        return _icache_probe(env, "prefetcher." + signal, wide=True)

    s1 = "s1_req_0_"
    output = "io_wayLookupWrite_bits_blocks_0_bits_"
    p_tag = read(output + "entry_pTag")
    row = dict(
        cycle=cycle,
        s0=(read("s0_fire"), read("io_fromFtq_bits_req_0_startVAddr_addr") << 1),
        s1=(read("s1_valid"), read(s1 + "startVAddr_addr") << 1, read(s1 + "source_value")),
        ftq=(read(s1 + "ftqIdx_flag"), read(s1 + "ftqIdx_value")),
        enq=(read("io_wayLookupWrite_valid"), read("io_wayLookupWrite_ready")),
        out_ftq=(read(output + "ftqIdx_flag"), read(output + "ftqIdx_value")),
        state=read("s1_state"),
        tlb_done=read("tlbValidLatch"),
        flush=read("s1_flush"),
        attr=(read("s1_itlbException_value"), read(output + "entry_isMmio")),
        meta=(p_tag, *(read(output + "entry_" + name + "_0") for name in (
            "vSetIdx", "waymask", "maybeRvcMap", "metaCodes"
        ))),
        raw_mask=read("_newInfo_T_waymask"),
        queue=(_read(env, "readPtr_value"), _read(env, "writePtr_value")),
    )
    if read("io_missResp_valid"):
        row["refill"] = tuple(read("io_missResp_bits_" + name) for name in (
            "blkPAddr", "vSetIdx", "waymask", "maybeRvcMap", "corrupt"
        ))
    if _icache_probe(env, "missUnit.io_victim_req_valid"):
        row["send"] = tuple(_icache_probe(env, "missUnit." + name) for name in (
            "io_memAcquire_bits_address", "io_memAcquire_bits_source",
            "io_victim_req_bits_vSetIdx", "io_victim_resp_way",
        ))
    return row


@pytest.mark.parametrize("replacement", [
    pytest.param(False, id="matched-miss", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-024")),
    pytest.param(True, id="replacement", marks=pytest.mark.funcov_tps("CCH-IC-MSHR-026")),
])
def test_miss_refill_prefetchpipe_update(env, replacement, record_property):
    """Schedule a real D response to overlap a translated PrefetchPipe record."""
    case = DirectedDutCase(env)
    gate = START
    target = START + 32 * LINE_BYTES
    aliases = [target + i * 256 * LINE_BYTES for i in range(1, 5)] if replacement else []
    returning = aliases[-1] if replacement else target
    target_data = build_idle_loop_program()
    chase = build_nop_program((target - gate) // 4)
    alias_data = b"\x81\x42" * (LINE_BYTES // 2)
    agent = env.icache_agent
    case.initialize(make_program_init_config(
        env.config, reset_vector=PARK_PC,
        images=(ProgramImage(chase + target_data, gate), ProgramImage(build_idle_loop_program(), PARK_PC),
                *(ProgramImage(alias_data, pc) for pc in aliases)),
        before_release=(SetIcachePrefetch(True),),
        icache_parameters=dict(hit_latency=8, miss_latency=8, miss_rate=1.0,
                              seed=0x6224, back_to_back_rate=0.0),
    ))
    env.icache_ecc_agent.wait_resident(PARK_PC)
    with stall_backend(env, cycles=96):
        warming = tuple(range(gate + LINE_BYTES, target, LINE_BYTES))
        if replacement:
            warming += (target, *aliases[:-1])
        for address in warming:
            drive_soft_prefetch(env, (address,))
            env.icache_ecc_agent.wait_resident(address, max_cycles=128)
        SetIcachePrefetch(False).run(env)
        env.step(8)
    if replacement:
        hit_way, = env.icache_ecc_agent.resident_ways(target)
        old_mask = 1 << hit_way
    else:
        assert not env.icache_ecc_agent.resident_ways(target)
        old_mask = 0
    agent.configure(hit_latency=240, miss_latency=240, miss_rate=1.0,
                    seed=0x6224, back_to_back_rate=0.0)
    with case.capture(_sample_prefetch_update) as samples:
        redirect_from_live_cfi(env, gate, "prefetchpipe-refill-update", source_pc=PARK_PC)
        case.wait_until(samples, lambda _: any(p.addr == gate for p in agent.pending),
                        max_cycles=96, label="demand gate holds WayLookup")
        SetIcachePrefetch(True).run(env)
        env.step(4)
        drive_soft_prefetch(env, (returning,))
        case.wait_until(samples, lambda _: any(p.addr == returning for p in agent.pending),
                        max_cycles=64, label="intended refill request sent")
        pending = next(p for p in agent.pending if p.addr == returning)
        assert all(p.beat_idx == 0 for p in agent.pending)
        agent.pending.remove(pending)
        gate_pending = next(p for p in agent.pending if p.addr == gate)
        assert agent.pending[0] is gate_pending
        agent.pending.insert(1, pending)
        SetIcachePrefetch(False).run(env)
        case.wait_until(samples, lambda rows: rows[-1]["s1"][0] and rows[-1]["state"] == 3
                        and not rows[-1]["enq"][1], max_cycles=120, label="PrefetchPipe S1 blocked by a full queue")
        release = env.current_cycle
        gate_pending.ready_cycle = release + 1
        pending.ready_cycle = release + 3
        env.step(12)
        update, = [row for row in samples if row.get("refill", (None,))[0] == returning >> 6]
        assert update["s1"] == (1, target, 0), {
            "target": hex(target), "updated_at": update["cycle"] - release,
            "target_query": [(row["cycle"] - release, row["s0"], row["s1"], row["state"], row["enq"], row["queue"])
                             for row in samples if release - 6 <= row["cycle"] <= release + 10],
        }
        assert not update["flush"] and update["tlb_done"] and update["attr"] == (0, 0)
        assert update["state"] in (0, 3) and update["enq"] == (0, 1)
        assert update["raw_mask"] == old_mask
        next_row = next(row for row in samples if row["cycle"] == update["cycle"] + 1)
        assert "refill" not in next_row and not next_row["flush"]
        assert next_row["s1"] == update["s1"]
        assert next_row["out_ftq"] == next_row["ftq"] == update["ftq"]
        assert next_row["enq"] == (1, 1)
        assert [row["cycle"] for row in samples if row["enq"] == (1, 1)
                and row["s1"] == update["s1"] and row["ftq"] == update["ftq"]] == [next_row["cycle"]]
        if replacement:
            for transaction in agent.pending:
                transaction.ready_cycle = min(transaction.ready_cycle, env.current_cycle)
            agent.configure(hit_latency=8, miss_latency=8, miss_rate=1.0,
                            seed=0x6224, back_to_back_rate=0.0)
            env.icache_ecc_agent.wait_resident(target, max_cycles=100)

    address, source, vset, way = next(row["send"] for row in samples
                                      if row.get("send", (None,))[0] == returning)
    assert address == returning and vset == (target >> 6) & 255
    grants = [g for g in agent.response_records if g["address"] == returning]
    assert [(g["source"], g["beat_idx"]) for g in grants] == [(source, 0), (source, 1)]
    assert all(not (g["denied"] or g["corrupt"]) for g in grants)
    assert grants[0]["cycle"] + 1 == grants[1]["cycle"] == update["cycle"] - 2
    payload = alias_data if replacement else target_data[:LINE_BYTES]
    hints = sum(int(payload[i] & 3 != 3) << (i // 2) for i in range(0, LINE_BYTES, 2))
    assert update["refill"] == (returning >> 6, vset, 1 << way, hints, 0)
    if replacement:
        assert 1 << way == old_mask and returning >> 12 != target >> 12
        assert next_row["meta"][:3] == (target >> 12, vset, 0)
        replay, = [a for a in agent.request_records if a["address"] == target and a["cycle"] > update["cycle"]]
        assert replay["source"] < 4
        assert env.icache_ecc_agent.read_resident_line(target) == target_data[:LINE_BYTES]
    else:
        parity = ((target >> 12).bit_count() + hints.bit_count()) % 2
        assert next_row["meta"] == (target >> 12, vset, 1 << way, hints, parity)
    case.assert_clean()
    record_property("icache_mshr_prefetchpipe_update",
                    dict(address=target, ftq=update["ftq"], refill=returning, source=source,
                         grants=[g["cycle"] for g in grants], update=update["cycle"],
                         enqueue=next_row["cycle"], old_mask=old_mask, metadata=next_row["meta"]))
