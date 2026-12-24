"""CCH-IC-BPUFL: observe real predictor corrections without forcing pipeline state."""

from __future__ import annotations

from collections import Counter
import os

import pytest

from env.model.golden_trace import GoldenTrace, TraceEntry
from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support import PmpPmaConfig
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    CACHEABLE_BASE, NOP, SetIcachePrefetch, make_program_init_config, stall_backend,
)
from tests.py.support.dut_support import read_dut_signal
from tests.py.support.instructions import encode_jal_x0

pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires Frontend DUT"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _program(count, stride):
    # More distinct jump PCs than the fast predictor can retain. Each target is
    # in normal cacheable memory. The last JAL closes the training ring.
    image = bytearray(NOP.to_bytes(4, "little") * ((count * stride + 256) // 4))
    for index in range(count):
        offset = index * stride
        delta = stride if index + 1 < count else -offset
        image[offset:offset + 4] = encode_jal_x0(delta).to_bytes(4, "little")
    return ProgramImage(bytes(image), CACHEABLE_BASE)


def _call_return_program(depth=12, *, stride=128, ret=None):
    # Reuse one static RET with multiple targets. Nested returns invalidate
    # the fast RAS prediction while the full RAS can still resolve the target.
    if ret is None:
        ret = stride * depth
    program = bytearray(NOP.to_bytes(4, "little") * ((ret + 4096) // 4))
    path = []

    def emit(offset, word, kind="normal", target=None):
        program[offset:offset + 4] = word.to_bytes(4, "little")
        path.append((CACHEABLE_BASE + offset, word, kind,
                     None if target is None else CACHEABLE_BASE + target))

    call = encode_jal_x0(stride) | (1 << 7)
    emit(0, call, "call", stride)
    for frame in range(1, depth):
        offset = stride * frame
        saved_reg = frame + 9
        emit(offset, 0x00008013 | (saved_reg << 7))
        emit(offset + 4, encode_jal_x0(stride - 4) | (1 << 7), "call", offset + stride)
    emit(ret, 0x00008067, "ret", stride * (depth - 1) + 8)
    for frame in range(depth - 1, 0, -1):
        offset = stride * frame
        saved_reg = frame + 9
        emit(offset + 8, 0x00000093 | (saved_reg << 15))
        emit(offset + 12, encode_jal_x0(ret - offset - 12), "jump", ret)
        emit(ret, 0x00008067, "ret", stride * (frame - 1) + (8 if frame > 1 else 4))
    emit(4, encode_jal_x0(-4), "jump", 0)

    trace = GoldenTrace([
        TraceEntry(index, pc, word, 4, kind, target is not None, target)
        for index, (pc, word, kind, target) in enumerate(path * 512)
    ])
    return ProgramImage(bytes(program), CACHEABLE_BASE), trace


def _read(env, path):
    name = "Frontend_top.Frontend.inner_icache." + path
    return read_dut_signal(env, (name, "TOP." + name), required=True)


def _pointer(env, name, width=6):
    return (_read(env, name + "_flag") << width) | _read(env, name + "_value")


def _in_range(boundary, owner):
    # FTQ is a 64-entry circular queue. Equality is cancelled too.
    if (boundary >> 6) == (owner >> 6):
        return boundary <= owner
    return (boundary & 63) > (owner & 63)


def _relation(boundary, owner):
    if boundary == owner:
        return "equal"
    later = _in_range(boundary, owner)
    same_generation = (boundary >> 6) == (owner >> 6)
    return ("later" if later else "earlier") if same_generation else (
        "wrap-later" if later else "wrap-earlier"
    )


def _pipe(env, pipe, addr):
    request = pipe + "io_fromFtq_bits_req_0_"
    held = pipe + "s1_req_0_"
    return dict(
        valid=_read(env, pipe + "io_fromFtq_valid"),
        ready=_read(env, pipe + "io_fromFtq_ready"),
        owner=(_pointer(env, request + "ftqIdx"), _read(env, request + addr)),
        pending=_read(env, pipe + "s1_valid"),
        held=(_pointer(env, held + "ftqIdx"), _read(env, held + addr)),
        flush=_read(env, pipe + "s1_flush"),
        advance=_read(env, pipe + "s1_fire"),
        can_accept=_read(env, pipe + "s1_ready"),
    )


_FIELDS = (
    "vSetIdx_0", "vSetIdx_1", "waymask_0", "waymask_1", "maybeRvcMap_0", "maybeRvcMap_1",
    "metaCodes_0", "metaCodes_1", "pTag", "isMmio", "itlbPbmt",
)
_FAULT_FIELDS = ("itlbException_value", "gpAddr_addr", "isForVSnonLeafPTE")
_SINGLE_ENTRY_HOLD_CYCLES = (42, 44, 46, 48, 50, 52, 54, 56)


def _context(env, prefix):
    return tuple(_read(env, "wayLookup." + prefix + field) for field in _FAULT_FIELDS)


def _entries(env, read, write):
    positions = ((read + i) % 64 for i in range((write - read) % 64))
    return {
        pos: tuple(_read(env, f"wayLookup.entries_{pos % 32}_{field}") for field in _FIELDS)
        for pos in positions
    }


def _cycle(cycle, env):
    bpu = "io_fromFtq_flushFromBpu_s"
    s2 = _read(env, bpu + "2_valid")
    s3 = _read(env, bpu + "3_valid")
    isolated = (s2 != s3 and not _read(env, "io_fromFtq_redirectFlush") and not _read(env, "io_fencei"))
    stage = 2 if s2 else 3
    m = "mainPipe."
    p = "prefetcher."
    w = "wayLookup."
    main = _pipe(env, m, "vAddr_0_addr")
    pf = _pipe(env, p, "startVAddr_addr")
    main.update(
        data_ready=_read(env, m + "io_dataRead_req_ready"),
        data_valid=_read(env, m + "io_dataRead_req_valid"),
        lookup_valid=_read(env, m + "io_fromWayLookup_valid"),
        lookup_ready=_read(env, m + "io_fromWayLookup_ready"),
        pair=_read(env, m + "io_toWayLookup_realTwoFetchValid"),
        delivery=_read(env, m + "io_toIfu_req_valid"),
        miss=_read(env, m + "io_missReq_valid"),
    )
    pf.update(
        software=_read(env, p + "io_fromFtq_bits_req_0_source_value"),
        held_software=_read(env, p + "s1_req_0_source_value"),
        meta_ready=_read(env, p + "io_metaRead_req_ready"),
        write=_read(env, p + "io_wayLookupWrite_valid"),
        writable=_read(env, w + "io_write_ready"),
        pair=_read(env, p + "io_wayLookupWrite_bits_blocks_1_valid"),
        enter_s2=_read(env, p + "s1_realFire"),
        state=_read(env, p + "s1_state"),
        itlb_wait=_read(env, p + "s1_waitItlb"),
        translated=_read(env, p + "tlbValidLatch"),
    )
    if isolated and stage == 3:
        unsent = any(
            _read(env, m + f"s1_shouldFetch_{i}")
            and not _read(env, m + "s1_hasSend_valid" + (f"_{i}" if i else ""))
            for i in range(4)
        )
        main["phase"] = ("before_miss" if unsent else "waiting_refill"
                         if _read(env, m + "_perf_s1PendingMiss_T") else "ready_response")
        state, translated = pf["state"], pf["translated"]
        if pf["itlb_wait"] and not translated:
            pf["phase"] = "itlb_wait"
        elif translated and (_read(env, p + "s1_needMeta") or state == 2
                             or (state == 0 and _read(env, p + "s1_sramValid_0"))):
            pf["phase"] = "meta_query"
        elif state == 3 or pf["write"]:
            pf["phase"] = "queue_wait"
    row = dict(
        cycle=cycle, stage=stage if isolated else None,
        boundary=_pointer(env, bpu + str(stage) + "_bits") if isolated else None,
        s3=_pointer(env, bpu + "3_bits") if s3 else None,
        redirect=_read(env, "io_fromFtq_redirectFlush"), main=main, pf=pf,
        read=_pointer(env, w + "readPtr", 5), write=_pointer(env, w + "writePtr", 5),
        tail=_pointer(env, w + "tailFtqIdx"), exception=_read(env, w + "exceptionEntry_valid"),
        refill=_read(env, m + "io_missResp_valid"),
    )

    if row["exception"]:
        row["exception_ptr"] = _pointer(env, w + "exceptionPtr", 5)
        row["context"] = _context(env, "exceptionEntry_bits_")
    if main["lookup_valid"] and main["lookup_ready"]:
        row["consumed"] = tuple(
            (_pointer(env, m + f"io_fromFtq_bits_req_{i}_ftqIdx"),
             _read(env, m + f"io_fromFtq_bits_req_{i}_vAddr_0_addr"))
            for i in range(1 + main["pair"])
        )
    if pf["write"] and pf["writable"]:
        row["written"] = tuple(
            (_pointer(env, w + f"io_write_bits_blocks_{i}_bits_ftqIdx"),
             _read(env, p + f"s1_req_{i}_startVAddr_addr"), cycle)
            for i in range(1 + pf["pair"])
        )
        row["fault"] = _context(env, "io_write_bits_exceptionEntry_")
    return row


def _observer():
    # Snapshot the occupied slots on either side of the active edge only.
    previous_correction = False

    def sample(cycle, env):
        nonlocal previous_correction
        row = _cycle(cycle, env)
        if previous_correction or row["stage"]:
            row["entries"] = _entries(env, row["read"], row["write"])
        previous_correction = bool(row["stage"])
        return row

    return sample


def _check_entry(row, after, pipe):
    req, nxt = row[pipe], after[pipe]
    if not req["valid"] or not req["can_accept"]:
        return
    if pipe == "main":
        if not (req["data_ready"] and req["lookup_valid"]) or req["flush"]:
            return
    elif req["software"] or not req["meta_ready"] or req["flush"]:
        return
    cancel = _in_range(row["boundary"], req["owner"][0])
    assert req["ready"] == (not cancel), row
    if pipe == "main":
        assert req["lookup_ready"] == req["data_valid"] == (not cancel), row
    assert nxt["pending"] == (not cancel), (row, after)
    if not cancel:
        assert nxt["held"] == req["owner"], (row, after)
    return "cancel" if cancel else "accept"


def _owners_by_position(rows):
    # Slot metadata has no FTQ pointer. Recover the identity using the
    # interfaces that actually handshake, including each half of a pair.
    positions = {}
    for row in rows[:-1]:
        row["owners"] = positions.copy()
        if row["redirect"]:
            positions.clear()
            continue
        for offset, owner in enumerate(row.get("consumed", ())):
            pos = (row["read"] + offset) % 64
            registered = positions.pop(pos, None)
            if registered is not None and row["stage"]:
                assert registered[:2] == owner, (registered, owner, row)
        tail_pos = (row["write"] - 1) % 64
        if row["s3"] is not None and row["read"] != row["write"] and _in_range(row["s3"], row["tail"]):
            positions.pop(tail_pos, None)
        else:
            for offset, record in enumerate(row.get("written", ())):
                positions[(row["write"] + offset) % 64] = record
    if rows:
        rows[-1]["owners"] = positions.copy()


def _check_s1(rows, index, pipe):
    row = rows[index]
    req = row[pipe]
    if not req["pending"] or not req.get("phase") or (pipe == "pf" and req["held_software"]):
        return
    cancel = _in_range(row["boundary"], req["held"][0])
    assert req["flush"] == cancel, row
    if cancel:
        if pipe == "main":
            assert not req["miss"] and not req["delivery"], row
        else:
            assert not req["write"] and not req["enter_s2"], row
        after = rows[index + 1][pipe]
        assert not after["pending"], (row, after)
        if pipe == "pf":
            assert after["state"] == 0 and not after["itlb_wait"], (row, after)
        for current in rows[index + 1:]:
            slot = current[pipe]
            if current["redirect"]:
                break
            assert not (slot["pending"] and slot["held"] == req["held"]), (row, current)
            if slot["valid"] and slot["ready"] and slot["owner"] == req["held"]:
                # An FTQ replay can legitimately allocate the same pointer
                # and PC. It becomes a new request at this handshake.
                break
        return req["phase"], "cancel"
    for current in rows[index:]:
        slot = current[pipe]
        if current["redirect"] or slot["flush"]:
            return
        assert slot["pending"] and slot["held"] == req["held"], (row, current)
        if slot["advance"]:
            if pipe == "main":
                assert slot["delivery"], current
            else:
                assert slot["enter_s2"], current
            return req["phase"], "advance"


def _check_queue(row, after):
    main, pf = row["main"], row["pf"]
    dequeue = main["lookup_valid"] and main["lookup_ready"]
    enqueue = pf["write"] and pf["writable"]
    count = (row["write"] - row["read"]) % 64
    drop = row["stage"] == 3 and count and _in_range(row["boundary"], row["tail"])
    assert after["read"] == (row["read"] + (1 + main["pair"] if dequeue else 0)) % 64, (row, after)
    delta = -1 if drop else 1 + pf["pair"] if enqueue else 0
    assert after["write"] == (row["write"] + delta) % 64, (row, after)
    if not row["refill"]:
        for pos in row["entries"].keys() & after["entries"].keys():
            assert after["entries"][pos] == row["entries"][pos], (row, after, pos)
            assert row["owners"][pos] == after["owners"][pos], (row, after, pos)
    if not (enqueue or dequeue or row["refill"] or row["exception"]):
        assert not after["exception"], (row, after)
        if not count:
            assert not after["main"]["lookup_valid"], (row, after)
        return ("empty" if not count else "one" if count == 1 else "many", "drop" if drop else "keep")


def _queue_recovers(rows, index):
    correction = rows[index]
    read, write = rows[index + 1]["read"], rows[index + 1]["write"]
    earlier_records = {((read + offset) % 64) for offset in range((write - read) % 64)}
    new_records = set()
    for offset, row in enumerate(rows[index + 1:-1], start=index + 1):
        if row["redirect"]:
            return False
        if (row["s3"] is not None and row["read"] != row["write"]
                and _in_range(row["s3"], row["tail"])):
            dropped = (row["write"] - 1) % 64
            if dropped in earlier_records:
                return False
            new_records.discard(dropped)
        for slot, owner in enumerate(row.get("consumed", ())):
            position = (row["read"] + slot) % 64
            if position in earlier_records or position in new_records:
                assert row["owners"][position][:2] == owner, (correction, row, position)
            earlier_records.discard(position)
            if position in new_records and not earlier_records:
                return True
        if row.get("written"):
            for slot, record in enumerate(row["written"]):
                position = (row["write"] + slot) % 64
                if rows[offset + 1]["owners"].get(position) == record:
                    new_records.add(position)
    return False


def _map_instruction_pages(env, size, *, latency):
    # Round up the NAPOT aperture to cover all mapped code pages.
    aperture = 1 << (size - 1).bit_length()
    for offset in range(0, size, 4096):
        page = (CACHEABLE_BASE + offset) >> 12
        env.page_table.map_page(page, page)
    perm = PmpPmaConfig(match="napot", read=True, write=True, execute=True)
    env.write_pmp_entry(0, perm, CACHEABLE_BASE, size=aperture)
    env.write_pma_entry(0, PmpPmaConfig(match="napot", read=True, write=True,
                                         execute=True, cacheable=True), CACHEABLE_BASE, size=aperture)
    env.ptw_agent.configure(mode="sv39", latency=latency, response_source="model", compare_drive_source="model")


def _capture_training(case, *, s3=False, translated=False, latency=8, slow_predictor=False,
                      queue_hold_cycles=(), exercise_refill=False):
    env = case.env
    if s3:
        image, trace = _call_return_program(stride=4096 if translated else 128)
    else:
        image, trace = _program(96, 64), None
    case.initialize(make_program_init_config(
        env.config, reset_vector=CACHEABLE_BASE, bare_mode=not translated, images=(image,),
        icache_parameters={"hit_latency": 8, "miss_latency": 8 if slow_predictor or exercise_refill else latency,
                           "miss_rate": 1.0,
                           "seed": 0xB2F3, "back_to_back_rate": 0.0},
        before_release=(SetIcachePrefetch(True),),
    ))
    if translated:
        _map_instruction_pages(env, 16 * 4096, latency=24)
    if slow_predictor:
        env.step(1800)
        env.icache_agent.configure(hit_latency=8, miss_latency=latency, miss_rate=1.0,
                                   seed=0xB2F3, back_to_back_rate=0.0)
        env.set_bp_ctrl_enable(ubtb_enable=0, abtb_enable=0, mbtb_enable=1)
    if trace is not None:
        env.backend_model.set_golden_trace(trace)
    with case.capture(_observer()) as rows:
        stage = 3 if s3 else 2
        deadline = 2000 if queue_hold_cycles else 2400
        case.wait_until(
            rows, lambda samples: len(samples) >= 2 and samples[-2]["stage"] == stage,
            max_cycles=deadline, label=f"BPU S{stage} correction and following cycle",
        )
        env.step(deadline - len(rows))
        for hold_cycles in queue_hold_cycles:
            with stall_backend(env, cycles=hold_cycles):
                pass
            env.step(128)
        if exercise_refill:
            # Keep the trained branch history while making instruction
            # fetching cold again. The measured S3 events follow the fence.
            case.wait_until(rows, lambda _: not env.icache_agent.pending, max_cycles=256,
                            label="outstanding L2 responses drained before cache cold start")
            env.icache_agent.configure(hit_latency=8, miss_latency=latency, miss_rate=1.0,
                                       seed=0xB2F3, back_to_back_rate=0.0)
            with env.component_fence_i(reason="bpu-s3-with-cold-instructions"):
                env.step(1)
            env.step(1200)
    return rows


def _pipeline_evidence(rows):
    _owners_by_position(rows)
    hits = Counter()
    first_hit = {}

    def note(key, row, owner):
        hits[key] += 1
        if key not in first_hit:
            first_hit[key] = (row["cycle"], row["boundary"], owner)

    for index, row in enumerate(rows[:-1]):
        if not row["stage"]:
            continue
        stage = row["stage"]
        note(f"S{stage}", row, None)
        after = rows[index + 1]
        queue = _check_queue(row, after)
        if queue and (stage == 2 or _queue_recovers(rows, index)):
            relation = _relation(row["boundary"], row["tail"])
            if queue[0] == "empty":
                relation = "match" if _in_range(row["boundary"], row["tail"]) else "other"
            note(f"S{stage}-way-{queue[0]}-{queue[1]}-{relation}", row, row["tail"])
        for pipe in ("main", "pf"):
            entry = _check_entry(row, after, pipe)
            if entry:
                owner = row[pipe]["owner"]
                relation = _relation(row["boundary"], owner[0])
                note(f"S{stage}-{pipe}-s0-{entry}-{relation}", row, owner)
            if stage == 3:
                phase = _check_s1(rows, index, pipe)
                if phase:
                    owner = row[pipe]["held"]
                    relation = _relation(row["boundary"], owner[0])
                    note(f"S3-{pipe}-s1-{phase[0]}-{phase[1]}-{relation}", row, owner)
    return hits, first_hit


def _report_hits(record_property, hits, first_hit):
    record_property("bpu_flush_hits", dict(hits))
    record_property("bpu_flush_first_cycle_boundary_owner", first_hit)


@pytest.mark.funcov_tps("CCH-IC-BPUFL-001", "CCH-IC-BPUFL-002")
def test_bpu_flush_training(env, record_property):
    case = DirectedDutCase(env)
    hits, first_hit = _pipeline_evidence(_capture_training(case))
    _report_hits(record_property, hits, first_hit)
    assert hits["S2-main-s0-accept-earlier"] and hits["S2-pf-s0-cancel-equal"], hits
    case.assert_clean()


@pytest.mark.funcov_tps("CCH-IC-BPUFL-002")
def test_bpu_flush_preserves_prefetch_entry(env, record_property):
    case = DirectedDutCase(env)
    hits, first_hit = _pipeline_evidence(_capture_training(case, s3=True, latency=64))
    _report_hits(record_property, hits, first_hit)
    assert hits["S2-pf-s0-accept-earlier"], hits
    case.assert_clean()


@pytest.mark.funcov_tps("CCH-IC-BPUFL-004", "CCH-IC-BPUFL-005", "CCH-IC-BPUFL-006",
                        "CCH-IC-BPUFL-007", "CCH-IC-BPUFL-008", "CCH-IC-BPUFL-010")
def test_bpu_flush_nested_returns(env, record_property):
    case = DirectedDutCase(env)
    hits, first_hit = _pipeline_evidence(_capture_training(case, s3=True, queue_hold_cycles=(48, 72, 96)))
    _report_hits(record_property, hits, first_hit)
    required = (
        "S3-main-s0-accept-earlier", "S3-main-s0-accept-wrap-earlier",
        "S3-main-s1-ready_response-advance-earlier", "S3-main-s1-ready_response-advance-wrap-earlier",
        "S3-pf-s0-cancel-equal", "S3-pf-s1-meta_query-cancel-equal", "S3-way-empty-keep-other",
        "S3-way-many-keep-earlier",
    )
    assert all(hits[key] for key in required), hits
    case.assert_clean()


@pytest.mark.funcov_tps("CCH-IC-BPUFL-005", "CCH-IC-BPUFL-007")
def test_bpu_flush_preserves_waiting_queries(env, record_property):
    case = DirectedDutCase(env)
    hits, first_hit = _pipeline_evidence(_capture_training(case, s3=True, latency=64, exercise_refill=True))
    _report_hits(record_property, hits, first_hit)
    required = (
        "S3-main-s1-waiting_refill-advance-earlier", "S3-main-s1-waiting_refill-advance-wrap-earlier",
        "S3-pf-s1-meta_query-advance-earlier", "S3-pf-s1-meta_query-advance-wrap-earlier",
    )
    assert all(hits[key] for key in required), hits
    case.assert_clean()


@pytest.mark.funcov_tps("CCH-IC-BPUFL-010")
def test_bpu_flush_preserves_single_waylookup_entry(env, record_property):
    case = DirectedDutCase(env)
    hits, first_hit = _pipeline_evidence(_capture_training(
        case, s3=True, queue_hold_cycles=_SINGLE_ENTRY_HOLD_CYCLES,
    ))
    _report_hits(record_property, hits, first_hit)
    assert hits["S3-way-one-keep-earlier"], hits
    case.assert_clean()


def _pending(number, prefix, expected):
    tp = f"CCH-IC-BPUFL-{number:03d}"
    return pytest.param(prefix, expected, id=tp,
                        marks=(pytest.mark.funcov_tps(tp), pytest.mark.funcov_closure_pending))


@pytest.mark.parametrize(("prefix", "expected"), [
    _pending(1, "S2-main-s0", ("cancel-equal", "cancel-wrap-later", "accept-wrap-earlier")),
    _pending(2, "S2-pf-s0", ("cancel-wrap-later", "accept-wrap-earlier")),
])
def test_bpu_flush_s2_reachability(env, prefix, expected, record_property):
    case = DirectedDutCase(env)
    hits, first_hit = _pipeline_evidence(_capture_training(case, latency=64, slow_predictor=True))
    _report_hits(record_property, hits, first_hit)
    case.assert_clean()
    missing = [f"{prefix}-{suffix}" for suffix in expected if not hits[f"{prefix}-{suffix}"]]
    assert not missing, {"unreached": missing, "hits": dict(hits)}


@pytest.mark.parametrize(("prefix", "expected"), [
    _pending(4, "S3-main-s0", ("cancel-equal", "cancel-wrap-later")),
    _pending(5, "S3-main-s1", tuple(
        f"{phase}-{action}-{relation}"
        for phase in ("before_miss", "waiting_refill", "ready_response")
        for action, relation in (("cancel", "equal"), ("advance", "earlier"),
                                 ("cancel", "wrap-later"), ("advance", "wrap-earlier"))
        if phase == "before_miss" or action != "advance"
    )),
    _pending(6, "S3-pf-s0", ("accept-earlier", "cancel-wrap-later", "accept-wrap-earlier")),
    _pending(7, "S3-pf-s1", tuple(
        f"{phase}-{action}-{relation}"
        for phase in ("itlb_wait", "meta_query", "queue_wait")
        for action, relation in (("cancel", "equal"), ("advance", "earlier"),
                                 ("cancel", "wrap-later"), ("advance", "wrap-earlier"))
        if phase != "meta_query" or (action, relation) == ("cancel", "wrap-later")
    )),
    _pending(8, "S3-way-empty", ("keep-match",)),
    _pending(10, "S3-way", tuple(
        f"{size}-{action}-{relation}" for size in ("one", "many")
        for action, relation in (("drop", "equal"), ("keep", "earlier"),
                                 ("drop", "wrap-later"), ("keep", "wrap-earlier"))
        if (action, relation) != ("keep", "earlier")
    )),
])
def test_bpu_flush_s3_reachability(env, prefix, expected, record_property):
    case = DirectedDutCase(env)
    hits, first_hit = _pipeline_evidence(_capture_training(
        case, s3=True, translated=prefix == "S3-pf-s1",
        latency=64 if prefix in {"S3-main-s1", "S3-pf-s1"} else 8,
        queue_hold_cycles=_SINGLE_ENTRY_HOLD_CYCLES if prefix == "S3-way" else (),
        exercise_refill=prefix == "S3-main-s1",
    ))
    _report_hits(record_property, hits, first_hit)
    case.assert_clean()
    missing = [f"{prefix}-{suffix}" for suffix in expected if not hits[f"{prefix}-{suffix}"]]
    assert not missing, {"unreached": missing, "hits": dict(hits)}


def _check_exception(rows, stage, fault_page):
    # exceptionEntry survives dequeue. Keep the originating transaction until
    # an actual cancellation, including the consumed-but-still-valid case.
    origin = None
    hits = Counter()
    first_hit = {}
    for row, nxt in zip(rows, rows[1:]):
        if row.get("fault", (0,))[0]:
            origin = (row["write"], row["fault"], row["written"][0])
        if row["stage"] != stage or not row["exception"] or row["refill"]:
            continue
        if row["pf"]["write"] and row["pf"]["writable"] or row["main"]["advance"]:
            continue
        if row["main"]["lookup_valid"] and row["main"]["lookup_ready"]:
            continue
        assert origin is not None, row
        ptr, context, owner = origin
        # PrunedAddr stores the instruction address without its low zero bit.
        pc = owner[1] << 1
        assert context[0] == 1 and pc & -4096 == fault_page, (origin, row)
        assert ptr == row["exception_ptr"] and context == row["context"], (origin, row)
        assert not row["pf"]["writable"], row
        match = _in_range(row["boundary"], row["tail"])
        clear = stage == 3 and match and ptr == (row["write"] - 1) % 64
        assert nxt["exception"] == (not clear), (row, nxt)
        if not clear:
            assert nxt["context"] == context and nxt["exception_ptr"] == ptr, (row, nxt)
            assert not nxt["pf"]["writable"], nxt
        _check_queue(row, nxt)
        position = "pending" if ptr in row["entries"] else "consumed"
        action = "clear" if clear else "keep"
        relation = _relation(row["boundary"], row["tail"])
        key = position, action, relation
        hits[key] += 1
        first_hit.setdefault(str(key), (row["cycle"], row["boundary"], row["tail"],
                                        (ptr, context, (owner[0], pc, owner[2]))))
    return hits, first_hit


def _assert_exception_cleanup(env, rows, measured_cycle, record_property):
    for row, after in zip(rows, rows[1:]):
        if row["cycle"] < measured_cycle or not row["exception"] or after["exception"]:
            continue
        if row["redirect"]:
            record_property("bpu_flush_exception_cleanup", ("redirect", row["cycle"]))
        else:
            assert row["s3"] is not None and _in_range(row["s3"], row["tail"]), (row, after)
            assert row["exception_ptr"] == (row["write"] - 1) % 64, (row, after)
            record_property("bpu_flush_exception_cleanup", ("bpu_s3", row["cycle"]))
        return
    # Recovery via hardware reset is outside the isolated S2 window.
    assert _read(env, "wayLookup.exceptionEntry_valid")
    env.reset()
    assert not _read(env, "wayLookup.exceptionEntry_valid")
    assert _pointer(env, "wayLookup.readPtr", 5) == _pointer(env, "wayLookup.writePtr", 5) == 0
    record_property("bpu_flush_exception_cleanup", "reset")


@pytest.mark.parametrize(("stage", "position", "closure"), [
    pytest.param(2, "consumed", False, id="CCH-IC-BPUFL-003",
                 marks=pytest.mark.funcov_tps("CCH-IC-BPUFL-003")),
    pytest.param(3, "consumed", False, id="CCH-IC-BPUFL-009-consumed",
                 marks=pytest.mark.funcov_tps("CCH-IC-BPUFL-009")),
    pytest.param(3, "pending", False, id="CCH-IC-BPUFL-009-pending-wrap",
                 marks=pytest.mark.funcov_tps("CCH-IC-BPUFL-009")),
    pytest.param(3, "consumed", True, id="CCH-IC-BPUFL-009-consumed-remaining", marks=(
        pytest.mark.funcov_tps("CCH-IC-BPUFL-009"), pytest.mark.funcov_closure_pending,
    )),
    pytest.param(3, "pending", True, id="CCH-IC-BPUFL-009-pending-remaining", marks=(
        pytest.mark.funcov_tps("CCH-IC-BPUFL-009"), pytest.mark.funcov_closure_pending,
    )),
])
def test_bpu_flush_exception(env, stage, position, closure, record_property):
    # Train while both pages are executable. Change the PTW response for a
    # previously trained page and invalidate its saved translation via SFENCE.
    # The predictor continues to use its existing branch history.
    case = DirectedDutCase(env)
    program, trace = (_program(96, 64), None) if stage == 2 else _call_return_program(ret=4096)
    fault_page = CACHEABLE_BASE + 4096
    case.initialize(make_program_init_config(
        env.config, reset_vector=CACHEABLE_BASE, bare_mode=False,
        images=(program,),
        icache_parameters={"hit_latency": 8, "miss_latency": 8, "miss_rate": 1.0, "seed": 0xB203},
        before_release=(SetIcachePrefetch(True),),
    ))
    _map_instruction_pages(env, 8192, latency=4)
    if trace is not None:
        env.backend_model.set_golden_trace(trace)
    with case.capture(_observer()) as rows:
        env.step(2400)
        if stage == 2:
            env.set_bp_ctrl_enable(ubtb_enable=0, abtb_enable=0, mbtb_enable=1)
        with stall_backend(env, cycles=0):
            if position == "pending":
                # Wait for an older MainPipe response to backpressure
                # WayLookup while the queue can still accept a new lookup.
                case.wait_until(
                    rows, lambda samples: samples[-1]["main"]["delivery"]
                    and not samples[-1]["main"]["advance"] and samples[-1]["pf"]["writable"],
                    max_cycles=160, label="MainPipe delivery held with WayLookup space",
                )
            if stage == 2:
                env.page_table.set_stage1_response_fault(fault_page >> 12, page_fault=1)
            else:
                # Scope the fault to new PTW responses. The flow checker
                # should still translate instructions buffered before SFENCE.
                env.ptw_agent.set_response_overrides([
                    {"vpn": fault_page >> 12, "s2xlate": 0, "patch": {"s1_pf": 1}},
                ])
            env.pulse_sfence(addr=fault_page, rs1=1)
            env.step(240)
    _owners_by_position(rows)
    hits, first_hit = _check_exception(rows, stage, fault_page)
    evidence = {str(key): value for key, value in hits.items()}
    record_property("bpu_flush_exception", evidence)
    record_property("bpu_flush_exception_first_cycle_boundary_tail_origin", first_hit)
    if stage == 3:
        override_hits = env.ptw_agent.get_stats()["response_override_hit_count"]
        record_property("bpu_flush_fault_ptw_override_hits", override_hits)
        assert override_hits, env.ptw_agent.get_stats()
    case.assert_clean()
    status = {
        "stage": stage, "exception_writes": sum(bool(row.get("fault", (0,))[0]) for row in rows),
        "corrections": sum(row["stage"] == stage for row in rows),
        "qualifying_transitions": evidence,
    }
    required = (position, "keep", "wrap-earlier" if position == "pending" else "earlier")
    if not closure:
        assert hits[required], status
        if stage == 2:
            _assert_exception_cleanup(env, rows, first_hit[str(required)][0], record_property)
            case.assert_clean()
    else:
        expected = {
            (position, action, relation)
            for action, relations in (("keep", ("earlier", "wrap-earlier")), ("clear", ("equal", "wrap-later")))
            for relation in relations
        } - {required}
        if position == "pending":
            expected.update(("pending", "keep", relation) for relation in ("equal", "wrap-later"))
        assert expected <= hits.keys(), {**status, "unreached": sorted(expected - hits.keys())}
