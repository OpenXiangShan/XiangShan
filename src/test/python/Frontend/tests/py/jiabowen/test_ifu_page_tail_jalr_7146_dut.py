"""Directed DUT stimulus for page-tail NC JALR low-half handling (#7146).

The test drives the exact low half 0x8067 at a PBMT.NC page tail.  The next
page begins with 0x0001 or 0x0000, forming either JALR x0,0(x3) or
JALR x0,0(x1).  The first and second physical pages are deliberately
non-adjacent.  A warmed RAS and direct FTQ/BPU/RAS observation distinguish a
premature return decode from a correct needResend continuation.
"""

from __future__ import annotations

import json
import os

import pytest

from env.core.transactions import ProgramImage
from env.funcov.py.ifu.compact_funcov import _read_ifu_internal_with_path
from env.model.golden_trace import GoldenTrace, TraceEntry
from env.runtime.artifact_provenance import file_sha256, frontend_build_manifest_path
from env.runtime.fixtures import run_artifact_path
from env.runtime.pylib import frontend_build_root_path, frontend_offset_path
from env.sequences import LoadProgramSequence
from env.support import PmpPmaConfig
from env.support.signal_utils import read_first_signal
from tests.py.support import uncache_scenarios as uncache
from tests.py.support.dut_support import DutSignals


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_PAGE = 0x1000
_VA0 = 0x80000000
_VA1 = _VA0 + _PAGE
_VA2 = _VA0 + 2 * _PAGE
_VA3 = _VA0 + 3 * _PAGE
_PA0 = 0x80001000
_PA1 = 0x80004000
_PA2 = 0x80007000
_PA3 = 0x8000A000
_P = _VA0 + _PAGE - 2
_LOW_HALF = 0x8067
_SELF_LOOP = 0x0000006F
_MAX_CYCLES = 12000
_BUG_7146 = "BUG-7146-PRECOMPLETION-WB-RAS-TARGET"
_FTQ_PREFIX = "Frontend_top.Frontend.inner_ftq."
_BPU_PREFIX = "Frontend_top.Frontend.inner_bpu."
_RAS_PREFIX = _BPU_PREFIX + "ras."
_PRED_PREFIX = "Frontend_top.Frontend.inner_ifu.predChecker."


# The generated _GEN_7 name is local to this Verilator build. Other builds
# keep the original logical port lookup and missing-probe checks.
_MANIFEST_78BB = "6645ffc869faffd3de2f4a68552669561d61d44b8946e53d3f4f00f1de642922"
_OFFSETS_78BB = "7caefb706d795dff99853a6a3ec0463f3a7a1d16528eaa13a3b64cf0a3fea933"


def _redirect_sources_7146() -> dict[str, tuple[str, int]]:
    """Map logical ports to same-cycle native nets and right shifts."""
    if (
        os.getenv("TB_FRONTEND_SIM", "verilator").strip().lower() != "verilator"
        or file_sha256(frontend_build_manifest_path(frontend_build_root_path())) != _MANIFEST_78BB
        or file_sha256(frontend_offset_path()) != _OFFSETS_78BB
    ):
        return {}

    # Ftq.sv drives the arbitrated bus, including the offset in _GEN_7[50:1].
    # Frontend.sv wires it directly into Bpu. The target is already [49:0].
    valid = (_FTQ_PREFIX + "redirect_1_valid", 0)
    cfi_pc = (_FTQ_PREFIX + "_GEN_7", 1)
    target = ("Frontend_top.Frontend._inner_ftq_io_toBpu_redirect_bits_target_addr", 0)
    # Bpu.sv passes these inputs straight into Ras. RasStack.io_redirect_valid
    # is a later, gated operation. Only the top address comes from RasStack.
    sources = {
        _RAS_PREFIX + "io_redirect_valid": valid,
        _RAS_PREFIX + "io_redirect_bits_cfiPc_addr": cfi_pc,
        _RAS_PREFIX + "io_redirect_bits_attribute_rasAction": (
            _FTQ_PREFIX + "redirect_1_bits_attribute_rasAction",
            0,
        ),
        _RAS_PREFIX + "io_topRetAddr_addr": (_RAS_PREFIX + "RasStack.timingTop_retAddr_addr", 0),
    }
    for prefix in (_FTQ_PREFIX + "io_toBpu_redirect_", _BPU_PREFIX + "io_fromFtq_redirect_"):
        sources[prefix + "valid"] = valid
        sources[prefix + "bits_cfiPc_addr"] = cfi_pc
        sources[prefix + "bits_target_addr"] = target
    return sources


def _make_named_reader_7146(dut, missing_probes, sources):
    pin_cache: dict[tuple[str, ...], object] = {}

    def read_named(path: str) -> int:
        source, shift = sources.get(path, (path, 0))
        aliases = (source,)
        if path not in sources and path.startswith("Frontend_top.Frontend."):
            aliases = (path, "TOP." + path, path.removeprefix("Frontend_top.Frontend."))
        value = read_first_signal(dut, aliases, wide=True, cache=pin_cache)
        if value is None:
            missing_probes.add(path)
            return 0  # missing_probes always prevents PASS and XFAIL
        return int(value) >> shift

    return read_named


def _jal(rd: int, offset: int) -> int:
    assert 0 <= int(rd) < 32
    assert int(offset) % 2 == 0
    assert -(1 << 20) <= int(offset) < (1 << 20)
    imm = int(offset) & 0x1FFFFF
    return (
        (((imm >> 20) & 0x1) << 31)
        | (((imm >> 1) & 0x3FF) << 21)
        | (((imm >> 11) & 0x1) << 20)
        | (((imm >> 12) & 0xFF) << 12)
        | (int(rd) << 7)
        | 0x6F
    )


def _auipc(rd: int, imm20: int) -> int:
    return ((int(imm20) & 0xFFFFF) << 12) | (int(rd) << 7) | 0x17


def _page() -> bytearray:
    return bytearray(int(uncache._CNOP).to_bytes(2, "little") * (_PAGE // 2))


def _put(page: bytearray, offset: int, value: int, size: int) -> None:
    page[offset : offset + size] = int(value).to_bytes(size, "little")


def _plan(case: str) -> dict:
    if case == "x3":
        target = _VA2
        full_instr = 0x00018067
        expected_ras = 0
        ras_top = _VA0 + 8
        mappings = ((_VA0, _PA0), (_VA1, _PA1), (_VA2, _PA2))
        page0, page1, page2 = _page(), _page(), _page()
        _put(page0, 0, _auipc(3, 0x2), 4)
        _put(page0, 4, _jal(1, 0x10), 4)
        _put(page0, 0x14, _jal(0, _P - (_VA0 + 0x14)), 4)
        _put(page1, 0, 0x0001, 2)
        _put(page2, 0, _SELF_LOOP, 4)
        pages = {_PA0: page0, _PA1: page1, _PA2: page2}
        entries = [
            TraceEntry(0, _VA0, _auipc(3, 0x2), 4),
            TraceEntry(1, _VA0 + 4, _jal(1, 0x10), 4, "call", True, _VA0 + 0x14),
            TraceEntry(2, _VA0 + 0x14, _jal(0, _P - (_VA0 + 0x14)), 4, "jump", True, _P),
            TraceEntry(3, _P, full_instr, 4, "jump_indirect", True, target),
        ]
    elif case == "x1":
        target = _VA3
        full_instr = 0x00008067
        expected_ras = 1
        ras_top = _VA3
        mappings = ((_VA0, _PA0), (_VA1, _PA1), (_VA2, _PA2), (_VA3, _PA3))
        page0, page1, page2, page3 = _page(), _page(), _page(), _page()
        _put(page0, 0, _jal(0, (_VA2 + 0xFFC) - _VA0), 4)
        _put(page2, 0xFFC, _jal(1, _P - (_VA2 + 0xFFC)), 4)
        _put(page1, 0, 0x0000, 2)
        _put(page3, 0, _SELF_LOOP, 4)
        pages = {_PA0: page0, _PA1: page1, _PA2: page2, _PA3: page3}
        entries = [
            TraceEntry(0, _VA0, _jal(0, (_VA2 + 0xFFC) - _VA0), 4, "jump", True, _VA2 + 0xFFC),
            TraceEntry(1, _VA2 + 0xFFC, _jal(1, _P - (_VA2 + 0xFFC)), 4, "call", True, _P),
            TraceEntry(2, _P, full_instr, 4, "ret", True, target),
        ]
    else:
        raise AssertionError(case)

    page0[0xFFE:0x1000] = _LOW_HALF.to_bytes(2, "little")
    pages[_PA0] = bytes(page0)
    pages[_PA2] = bytes(page2)
    next_index = len(entries)
    for _ in range(96):
        entries.append(TraceEntry(next_index, target, _SELF_LOOP, 4, "jump", True, target))
        next_index += 1
    return {
        "case": case,
        "pages": {pa: bytes(page) for pa, page in pages.items()},
        "mappings": mappings,
        "trace": GoldenTrace(entries),
        "full_instr": full_instr,
        "target": target,
        "expected_ras": expected_ras,
        "ras_top": ras_top,
        "first_beat": _PA0 + _PAGE - 8,
        "second_page_pa": _PA1,
    }


def _ftq(flag: int, value: int) -> int:
    return ((int(flag) & 1) << 6) | (int(value) & 0x3F)


def _physical(plan: dict, pc: int) -> int:
    base = pc & -_PAGE
    assert base in dict(plan["mappings"]), f"unmapped program PC {pc:#x}"
    return dict(plan["mappings"])[base] + (pc - base)


def _word(plan: dict, pc: int) -> int:
    # Translate each half separately. P+2 is on a non-adjacent physical page.
    halves = []
    for va in (pc, pc + 2):
        pa = _physical(plan, va)
        offset = pa % _PAGE
        halves.append(plan["pages"][pa - offset][offset : offset + 2])
    return int.from_bytes(b"".join(halves), "little")


def _decode_program(plan: dict) -> dict:
    """Execute the directed RV64 prefix from the image, using trace only for comparison."""
    mask = (1 << 64) - 1
    regs = {0: 0}
    pc = _VA0
    trace = plan["trace"].entries
    x3 = plan["case"] == "x3"
    jalr_index = 3 if x3 else 2
    assert len(trace) > jalr_index + 1, "truncated trace"
    for index in range(jalr_index + 1):
        word = _word(plan, pc)
        opcode, rd = word & 0x7F, (word >> 7) & 31
        if x3 and index == 0:
            assert opcode == 0x17 and rd == 3, "expected AUIPC x3"
            imm = (word & 0xFFFFF000) - ((word >> 31) << 32)
            regs[rd] = (pc + imm) & mask
            kind, target = "normal", None
        elif index < jalr_index:
            assert opcode == 0x6F and rd in (0, 1), "expected JAL"
            imm = (((word >> 20) & 0x7FE) | ((word >> 9) & 0x800) | (word & 0xFF000)) - ((word >> 31) << 20)
            if rd:
                regs[rd] = pc + 4
            kind, target = ("call" if rd else "jump"), (pc + imm) & mask
        else:
            assert pc == _P and word & 0x7FFF == 0x0067, "expected page-tail JALR x0"
            rs1 = (word >> 15) & 31
            assert rs1 == (3 if x3 else 1) and rs1 in regs, "wrong JALR source"
            imm = (word >> 20) - ((word >> 31) << 12)
            target = (regs[rs1] + imm) & (mask - 1)
            kind = "jump_indirect" if x3 else "ret"
            assert word == plan["full_instr"], "JALR bytes disagree with plan"
            assert regs.get(1) == plan["ras_top"], "link address disagrees with RAS plan"
            assert target == plan["target"] == (_VA2 if x3 else _VA3), "architectural target mismatch"
            assert trace[index + 1].pc == target and _word(plan, target) == _SELF_LOOP, "wrong successor"
        entry = trace[index]
        assert (entry.pc, entry.instr, entry.size, entry.kind, entry.taken, entry.target_pc) == (
            pc,
            word,
            4,
            kind,
            target is not None,
            target,
        ), f"program/trace mismatch at {pc:#x}"
        pc = target if target is not None else pc + 4
    return {"target": pc, "jalr": word, "rs1": rs1, "base": regs[rs1], "index": jalr_index}


def _matches(row: dict, **fields) -> bool:
    return all(row.get(key) == value for key, value in fields.items())


def _clean_s2(plan, row, pc, ftq):
    return (
        ftq is not None
        and 0 <= ftq < 128
        and _matches(
            row,
            pc=pc,
            pa=_physical(plan, pc),
            ftq=ftq,
            s2_valid=1,
            block_valid=1,
            flush=0,
            exception=0,
            uncached=1,
            pbmt=uncache._PBMT_NC,
            mmio=0,
        )
    )


def _response_pair(plan, incoming, unit, pc, ftq, *, first):
    """Check both sides of IfuUncacheUnit, including the physical address."""
    return (
        _clean_s2(plan, incoming, pc, ftq)
        and _clean_s2(plan, unit, pc, ftq)
        and _matches(incoming, resp_valid=1, resp_need=int(first), denied=0, corrupt=0, uncache_pc=_P)
        and _matches(
            unit,
            cycle=incoming["cycle"] + 1,
            unit_valid=1,
            unit_exception=0,
            need_resend=int(first),
            uncache_need=int(first),
            uncache_pc=_P,
            data=incoming.get("data"),
            prev_valid=int(not first),
        )
        and (not first or unit.get("assembled") == unit.get("data"))
        and unit.get("data") is not None
        and (unit["data"] & 0xFFFF) == (_LOW_HALF if first else _word(plan, pc) & 0xFFFF)
    )


def _redirect_errors(events, wb_cycle, pc, ftq, target, branch, action, top):
    """Enforce exactly one WB+1 propagation, with independent FTQ and BPU values."""
    errors = []
    attrs = dict(branch_type=branch, ras_action=action, taken=0)
    for name, rows, fields in (
        (
            "ftq_source",
            events["ftq_ifu_redirects"],
            dict(pc=pc, ftq=ftq, offset=0, is_rvc=0, target=target, **attrs),
        ),
        ("ftq_to_bpu", events["ftq_to_bpu_redirects"], dict(cfi_pc=pc, target=target, **attrs)),
        ("bpu_input", events["bpu_redirects"], dict(cfi_pc=pc, target=target, **attrs)),
        ("ras", events["ras_redirects"], dict(cfi_pc=pc, action=action, top=top)),
    ):
        if len(rows) != 1:
            errors.append(name + "_count")
        elif rows[0]["cycle"] != wb_cycle + 1:
            errors.append(name + "_phase")
        elif not _matches(rows[0], **fields):
            errors.append(name + "_identity_or_target")
    return errors


def _recovery_errors(plan, raw, events, tail, output, f1, arch):
    """Only the witnessed wrong-page fallout can accompany the #7146 signature.

    The first redirected fetch uses the RAS page for the upper half. A later
    recovery assertion must be corroborated by the next actual delivery, with
    the exact PC, cursor and cycle. No exception is evidence for the defect.
    """
    errors = []
    top = plan["ras_top"]
    cycle = output["cycle"]
    next_pc = top + 2
    next_owner = (f1 + 1) & 0x7F
    step = raw.get("step_error")
    later = [item for item in tail["outputs"] if item["cycle"] > cycle]
    if any(
        row.get("ras_top") != 0 for row in events["inputs"] if row["cycle"] > events["inputs"][0]["cycle"]
    ):
        errors.append("unexpected_post_pop_top")
    if len(events["outputs"]) != 1 + len(later) or output.get("slot") != 0:
        errors.append("unexpected_wrong_path_output")
    if events["resolves"]:
        errors.append("unexpected_wrong_path_resolve")
    requests = raw["request_addrs"]
    first = plan["first_beat"]
    if first not in requests or requests[requests.index(first) + 1 :] != [_physical(plan, top)] * (
        1 + int(step is not None)
    ):
        errors.append("wrong_page_requests")
    if len(events["inputs"]) != 2 + int(step is not None) or len(events["responses"]) != 2 + int(
        step is not None
    ):
        errors.append("unexpected_response_count")
    if step is not None:
        if len(later) != 1 or not _matches(later[0], pc=next_pc, ftq=next_owner, offset=0, is_rvc=1):
            return ["unexpected_recovery_delivery"]
        if not _one_hot_delivery(tail["outputs"], later[0]):
            errors.append("recovery_not_one_hot")
        last = later[0]["cycle"]
        # The next wrong-page halfword is C.NOP on x3 and illegal C.UNIMP
        # on x1. Bind the exception to those bytes and that response only.
        next_data = _word(plan, next_pc)
        incoming, unit = events["inputs"][-1], events["responses"][-1]
        if not (
            _clean_s2(plan, incoming, next_pc, next_owner)
            and _clean_s2(plan, unit, next_pc, next_owner)
            and _matches(
                incoming,
                cycle=last - 1,
                resp_valid=1,
                resp_need=0,
                data=next_data,
                uncache_pc=next_pc,
                denied=0,
                corrupt=0,
            )
            and _matches(
                unit,
                cycle=last,
                unit_valid=1,
                need_resend=0,
                uncache_need=0,
                prev_valid=0,
                data=next_data,
                assembled=next_data,
                unit_exception=0,
                uncache_pc=next_pc,
            )
        ):
            errors.append("unexpected_recovery_response")
        message = (
            "redirect recovery first cfvec is not target: "
            f"slot=0 actual_pc={next_pc:#x} target_pc={_P:#x} cycle={last + 1} cursor={arch['index']}"
        )
        if step != {"cycle": last + 1, "exception": repr(AssertionError(message))}:
            errors.append("unrelated_step_error")
        if not _matches(
            later[0],
            slot=1,
            instr=0x13 if next_data & 0xFFFF == 1 else next_data,
            exception=0 if next_data & 0xFFFF == 1 else 4,
        ):
            errors.append("unexpected_recovery_instruction")
        # The exception aborts the callback before WB+1 of this last fetch.
        if len(tail["wbs"]) != 2 or not _matches(
            tail["wbs"][-1],
            cycle=last,
            pc=next_pc,
            ftq=next_owner,
            offset=0,
            target=next_pc + 2,
            branch_type=0,
            ras_action=0,
            is_rvc=1,
            taken=0,
        ):
            errors.append("unexpected_recovery_wb")
    elif later or len(tail["wbs"]) != 1:
        errors.append("unexpected_tail_event")

    expected = []
    if output.get("instr") != arch["jalr"]:
        expected = [
            dict(
                kind="INSTR_MISMATCH",
                cycle=cycle + 1,
                pc=_P,
                slot=0,
                actual=output.get("instr"),
                expected=arch["jalr"],
            )
        ]
    for name in ("monitor_errors", "env_errors"):
        if raw.get(name, []) != expected:
            errors.append("unexpected_" + name)

    checker_cycles = [item["cycle"] for item in events["checker_redirects"]]
    if len(checker_cycles) != len(set(checker_cycles)):
        errors.append("duplicate_checker_redirect")
    # The two wrong-page fetches can be separated by idle cycles. Within
    # either fetch, dropping valid and reasserting it is a new redirect.
    held = {"stitched": [], "recovery": []}
    for item in events["checker_redirects"]:
        if _matches(item, target=_P + 4, end_offset=0, branch_type=3, ras_action=1):
            if item["cycle"] <= events["saved_halves"][0]["cycle"] or item["cycle"] > cycle + 1:
                errors.append("checker_phase")
            held["stitched"].append(item["cycle"])
        elif (
            step
            and plan["case"] == "x3"
            and cycle + 1 < item["cycle"] <= last
            and _matches(item, target=top + 16, end_offset=7, branch_type=0, ras_action=0)
        ):
            held["recovery"].append(item["cycle"])
        else:
            errors.append("unrelated_checker_redirect")
    # Scope the historical exception to the observed registered checker
    # lifetime. A single interior pulse is insufficient evidence of a hold.
    first = held["stitched"]
    if not first or first[0] != events["saved_halves"][0]["cycle"] + 1 or first[-1] != cycle + 1:
        errors.append("checker_hold_bounds")
    if step is not None and plan["case"] == "x3":
        recovery = held["recovery"]
        if not recovery or recovery[-1] != last:
            errors.append("checker_recovery_bounds")
    for cycles in held.values():
        if any(b > a + 1 for a, b in zip(cycles, cycles[1:])):
            errors.append("checker_hold_gap")
    return errors


def _one_hot_delivery(outputs, row):
    # Check both the actual handshake mask and the complete lane list. A
    # second PC on the same beat is invisible when filtering only for P.
    slot = row.get("slot")
    return (
        isinstance(slot, int)
        # NC uses the two-bit align shift. IBuffer counts enqEnable itself,
        # so its intersection with valid cannot prove a unique enqueue.
        and 0 <= slot < 4
        and row.get("valid_mask") == row.get("enq_mask") == 1 << slot
        and row.get("mask") == 1 << slot
        and sum(item["cycle"] == row["cycle"] for item in outputs) == 1
    )


def _analyze_7146(plan: dict, raw: dict) -> dict:
    arch = _decode_program(plan)
    top = plan["ras_top"]
    requests = raw.get("request_addrs", [])
    direct, invalid, incomplete = [], [], []
    needs = [r for r in raw["inputs"] if r["pc"] == _P]
    lows = [r for r in raw["responses"] if r["pc"] == _P]
    need = needs[0] if needs else {}
    low = lows[0] if lows else {}
    f0 = need.get("ftq")
    f1 = None if f0 is None else (f0 + 1) & 0x7F
    # Keep direct violations visible even if a response or saved half is missing.
    anchors = [r["cycle"] for r in needs + lows]
    anchors += [r["cycle"] for r in raw["wbs"] + raw["ftq_ifu_redirects"] if r["pc"] == _P]
    anchors += [
        r["cycle"]
        for r in raw["ftq_to_bpu_redirects"] + raw["bpu_redirects"] + raw["ras_redirects"]
        if r["cfi_pc"] == _P
    ]
    start = max(0, min(anchors) - 2) if anchors else 0
    events = {
        key: sorted((r for r in raw[key] if r["cycle"] >= start), key=lambda r: r["cycle"])
        for key in _new_evidence()
    }
    # Split only at an independently sampled unit response. Never discard a
    # duplicate at P, even if it comes after the redirected fetch.
    followers = [r for r in events["responses"] if r["pc"] != _P]
    second = followers[0] if followers else {}
    boundary = second.get("cycle", _MAX_CYCLES + start + 1)
    early = {k: [r for r in rows if r["cycle"] < boundary] for k, rows in events.items()}
    tail = {k: [r for r in rows if r["cycle"] >= boundary] for k, rows in events.items()}
    saved = [r for r in events["saved_halves"] if r["cycle"] <= boundary]
    outputs = [r for r in raw["outputs"] if r["pc"] == _P]
    # The F1 unit response and IBuffer acceptance can be separated by stalls.
    # Keep the WB split at the response, but protect through acceptance inclusive.
    delivery = outputs[0]["cycle"] if len(outputs) == 1 else None
    protected_end = max(boundary, delivery) if delivery is not None else _MAX_CYCLES + start + 1
    # No lane may overtake the stalled P. Also reject a standalone half from
    # this transaction before the registered F1 response, regardless of slot.
    pending_outputs = [
        row
        for row in events["outputs"]
        if need.get("cycle", start) <= row["cycle"]
        and (delivery is None or row["cycle"] < delivery)
        and (row["cycle"] >= boundary or row["pc"] == _P + 2 or row.get("ftq") in (f0, f1))
    ]
    resolves = [r for r in raw["resolves"] if r["pc"] == _P]
    wb_rows = early["wbs"]
    wb = wb_rows[0] if wb_rows else {}
    wb_cycle = wb.get("cycle", -1)
    redirects = early["ftq_ifu_redirects"]
    bug_wb = _matches(wb, branch_type=3, ras_action=1)
    if any(r.get("target") != _P + 2 for r in wb_rows):
        direct.append("need_wb_target_not_p_plus_2")
    if any(r.get("target") != _P + 2 for r in redirects):
        direct.append("early_ftq_wrong_target")
    if any(r.get("target") != _P + 2 for r in early["ftq_to_bpu_redirects"] + early["bpu_redirects"]):
        direct.append("early_bpu_wrong_target")
    if any(not _matches(r, branch_type=0, ras_action=0) for r in wb_rows):
        direct.append("premature_branch_or_ras_wb")
    if any(r.get("action") != 0 for r in early["ras_redirects"]):
        direct.append("premature_ras_pop")
    if any(r["cycle"] < boundary for r in outputs):
        direct.append("early_output")
    if pending_outputs:
        direct.append("output_before_complete_delivery")
    if any(not _one_hot_delivery(raw["outputs"], row) for row in outputs):
        direct.append("delivery_not_one_hot")
    if any(r["cycle"] <= protected_end for r in resolves):
        direct.append("premature_resolve_at_p")
    for key in ("backend_redirects", "from_ftq_redirects", "flushes"):
        if any(r["cycle"] <= protected_end for r in events[key]):
            direct.append("early_" + key)
    # A handshake with no effective lanes is invisible to the per-lane loop.
    if any(
        need.get("cycle", start) <= row["cycle"] <= protected_end or (bug_wb and row["cycle"] >= start)
        for row in raw.get("empty_handshakes", ())
    ):
        direct.append("empty_delivery_mask")
    if not bug_wb:
        if any(r["cycle"] <= protected_end for r in events["checker_redirects"]):
            direct.append("early_checker_redirect")
        # The unique F0 neutral redirect is validated separately before F1.
        for key in ("ftq_ifu_redirects", "ftq_to_bpu_redirects", "bpu_redirects", "ras_redirects"):
            if any(r["cycle"] <= protected_end for r in tail[key]):
                direct.append("pre_delivery_" + key)

    if raw.get("case") != plan["case"]:
        invalid.append("wrong_case")
    if raw.get("missing_probes"):
        invalid.append("missing_probes")
    if requests.count(plan["first_beat"]) != 1:
        invalid.append("first_beat_count")
    if len(needs) != 1 or not _matches(need, resp_valid=1, resp_need=1):
        invalid.append("valid_need_count")
    if len(lows) != 1 or not _response_pair(plan, need, low, _P, f0, first=True):
        invalid.append("independent_f0_low_half")
    if need.get("ras_top") != top or top in (0, _P + 2):
        invalid.append("ras_not_warm")
    if len(wb_rows) != 1:
        invalid.append("f0_wb_count")
    elif not _matches(wb, pc=_P, target=_P + 2, ftq=f0, offset=0, is_rvc=0, taken=0):
        invalid.append("f0_wb_identity_or_target")
    if not need or wb_cycle != need["cycle"] + 1 or wb_cycle != low.get("cycle"):
        invalid.append("need_low_wb_phase")
    if not bug_wb and not _matches(wb, branch_type=0, ras_action=0):
        invalid.append("unexpected_wb_attributes")
    invalid.extend(
        _redirect_errors(
            early,
            wb_cycle,
            _P,
            f0,
            top if bug_wb else _P + 2,
            3 if bug_wb else 0,
            1 if bug_wb else 0,
            top,
        )
    )
    if any(r["pc"] == _P for r in tail["wbs"] + tail["ftq_ifu_redirects"]) or any(
        r["cfi_pc"] == _P
        for r in tail["ftq_to_bpu_redirects"] + tail["bpu_redirects"] + tail["ras_redirects"]
    ):
        invalid.append("duplicate_f0_event")

    # F0 is the low half's source. Saved data is sampled in the *observed*
    # consumer F1. Never replace a sampled owner with an inferred one.
    consumer_pc = top if bug_wb else _P + 2
    if (
        len(saved) < 2
        or len(saved) != len(events["saved_halves"])
        or any(b["cycle"] != a["cycle"] + 1 for a, b in zip(saved, saved[1:]))
        or not all(
            _matches(r, saved_pc=_P, data=_LOW_HALF)
            and _clean_s2(plan, r, consumer_pc, f1)
            and r["cycle"] > wb_cycle + 1
            for r in saved
        )
        or saved[-1]["cycle"] != boundary
    ):
        invalid.append("saved_half_f1_binding")
    high_inputs = [r for r in events["inputs"] if r["pc"] != _P and r["cycle"] <= boundary]
    high_valid = (
        len(high_inputs) == 1
        and _response_pair(plan, high_inputs[0], second, consumer_pc, f1, first=False)
        and boundary > wb_cycle + 2
    )
    if not high_valid:
        invalid.append("f1_response_identity_or_data")
    for key in ("inputs", "responses"):
        if sum(r.get("ftq") == f1 or r["pc"] == _P + 2 for r in events[key]) > 1:
            invalid.append("duplicate_f1_response")
            break
    assembled = ((_word(plan, consumer_pc) & 0xFFFF) << 16) | _LOW_HALF
    if second.get("assembled") != assembled:
        invalid.append("assembled_data_mismatch")
    if len(outputs) != 1:
        invalid.append("unique_output_count")
    elif not _matches(outputs[0], ftq=f1, instr=assembled, is_rvc=0, offset=0, exception=0):
        invalid.append("delivery_identity_or_data")
    # Non-resend NC WB is gated by toIBuffer.ready, just like acceptance.
    # Only the matching F1 WB may occur from the response through delivery.
    if any(
        r["cycle"] <= protected_end and not _matches(r, cycle=delivery, pc=consumer_pc, ftq=f1)
        for r in tail["wbs"]
    ):
        invalid.append("unexpected_pre_delivery_wb")
    stitched = [r for r in tail["wbs"] if r["pc"] == consumer_pc or r.get("ftq") == f1]
    if len(stitched) != 1 or not _matches(
        stitched[0],
        cycle=delivery,
        pc=consumer_pc,
        target=consumer_pc + 2,
        ftq=f1,
        offset=0,
        is_rvc=0,
        taken=0,
        branch_type=3,
        ras_action=0 if bug_wb else plan["expected_ras"],
    ):
        invalid.append("post_stitch_wb_identity_or_offset")

    continuation = second if high_valid and second["pc"] == _P + 2 else None
    if plan["second_page_pa"] not in requests:
        incomplete.append("second_page_requested")
    elif plan["first_beat"] in requests and requests.index(plan["second_page_pa"]) < requests.index(
        plan["first_beat"]
    ):
        invalid.append("second_page_before_first")
    if continuation is None:
        incomplete.append("continuation_at_p_plus_2")
    if len(resolves) != 1:
        incomplete.append("unique_backend_resolve")
    elif not _matches(
        resolves[0],
        ftq=f1,
        offset=0,
        target=arch["target"],
        taken=1,
        branch_type=3,
        ras_action=plan["expected_ras"],
    ):
        invalid.append("wrong_resolve_identity_or_target")

    # Golden drives the Frontend-only backend model. Resolve checks sequencing
    # and consistency with the decoded image, not hardware execution of JALR.
    if not bug_wb:
        if raw.get("step_error") is not None or raw.get("monitor_errors") or raw.get("env_errors"):
            invalid.append("execution_or_checker_error")
    else:
        if plan["second_page_pa"] in requests or continuation or resolves:
            invalid.append("unexpected_continuation_or_resolve")
        if tail["backend_redirects"] or tail["from_ftq_redirects"] or tail["flushes"]:
            invalid.append("unexpected_redirect_or_flush")
        if early["checker_redirects"] and (
            not saved or any(r["cycle"] <= saved[0]["cycle"] for r in early["checker_redirects"])
        ):
            invalid.append("early_checker_redirect")
        if len(outputs) == 1 and saved and f1 is not None and outputs[0]["cycle"] == boundary:
            invalid.extend(_redirect_errors(tail, boundary, top, f1, top + 2, 3, 0, 0))
            invalid.extend(_recovery_errors(plan, raw, events, tail, outputs[0], f1, arch))
        else:
            invalid.append("wrong_page_delivery_phase")

    known = _is_known_7146_signature(bug_wb, direct, invalid, incomplete)
    failures = direct + invalid + incomplete
    verdict = {
        "status": "XFAIL_7146" if known else "FAIL" if failures else "PASS",
        "failures": failures,
        "known_7146_signature": known,
    }
    summary = {
        "case": plan["case"],
        "architecture": arch,
        "resolve_source": "golden-driven frontend model",
        "needs": needs,
        "f0": f0,
        "f1": f1,
        "low_responses": lows,
        "first_beat": plan["first_beat"],
        "second_page_pa": plan["second_page_pa"],
        "first_consumer": second or None,
        "ras_top_observed": need.get("ras_top"),
        "early_window": {"start": start, "end": boundary if second else None},
        "delivery_cycle": delivery,
        "outputs_before_delivery": pending_outputs,
        "protected_through": protected_end if delivery is not None and second else None,
        "early_ifu_wbs": wb_rows,
        "early_ftq_redirects": redirects,
        "early_ftq_to_bpu_redirects": early["ftq_to_bpu_redirects"],
        "early_bpu_redirects": early["bpu_redirects"],
        "early_ras_redirects": early["ras_redirects"],
        "early_checker_redirects": early["checker_redirects"],
        "early_backend_redirects": early["backend_redirects"],
        "early_from_ftq_redirects": early["from_ftq_redirects"],
        "continuation": continuation,
        "outputs_at_p": outputs,
        "resolves_at_p": resolves,
        "post_stitch_wbs": stitched if continuation else [],
        "verdict": verdict,
    }
    return {"summary": summary, "verdict": verdict}


def _is_known_7146_signature(bug_wb, direct, invalid, incomplete):
    """Only these four direct violations and their three missing consequences are expected."""
    return (
        bug_wb
        and not invalid
        and direct
        == [
            "early_ftq_wrong_target",
            "early_bpu_wrong_target",
            "premature_branch_or_ras_wb",
            "premature_ras_pop",
        ]
        and incomplete == ["second_page_requested", "continuation_at_p_plus_2", "unique_backend_resolve"]
    )


def _classify_7146(plan: dict, raw: dict) -> dict:
    return _analyze_7146(plan, raw)["verdict"]


def _new_evidence() -> dict:
    return {
        name: []
        for name in (
            "inputs",
            "responses",
            "saved_halves",
            "wbs",
            "ftq_ifu_redirects",
            "ftq_to_bpu_redirects",
            "bpu_redirects",
            "ras_redirects",
            "backend_redirects",
            "from_ftq_redirects",
            "checker_redirects",
            "flushes",
            "bpu_s3_events",
            "outputs",
            "resolves",
        )
    }


def _observe_7146(cycle: int, read, named, raw: dict) -> None:
    """Record all valid events, including conflicting owners and unexpected targets."""

    def emit(key, **fields):
        raw[key].append({"cycle": cycle, **fields})

    def owner(get, prefix):
        return _ftq(get(prefix + "ftqIdx_flag"), get(prefix + "ftqIdx_value"))

    def attributes(get, prefix):
        return {
            "branch_type": get(prefix + "attribute_branchType"),
            "ras_action": get(prefix + "attribute_rasAction"),
            "taken": get(prefix + "taken"),
        }

    def s2():
        return {
            "pc": read("s2_fetchBlock_0_startVAddr_addr") << 1,
            "pa": read("s2_icacheMeta_0_pAddr_addr") << 1,
            "ftq": owner(read, "s2_fetchBlock_0_"),
            "s2_valid": read("s2_valid_valid"),
            "block_valid": read("s2_fetchBlock_0_valid"),
            "flush": read("s2_flush"),
            "exception": read("s2_icacheMeta_0_exception_value"),
            "uncached": read("s2_useUncacheFetch"),
            "pbmt": read("s2_icacheMeta_0_itlbPbmt"),
            "mmio": read("s2_icacheMeta_0_pmpMmio"),
        }

    if read("s2_flush"):
        emit("flushes")
    if read("io_fromFtq_redirect_valid"):
        emit("from_ftq_redirects")
    if named(_FTQ_PREFIX + "backendRedirect_valid"):
        emit("backend_redirects")
    if read("io_fromUncache_resp_valid"):
        emit(
            "inputs",
            **s2(),
            resp_valid=1,
            resp_need=read("io_fromUncache_resp_bits_needResend"),
            data=read("io_fromUncache_resp_bits_data"),
            denied=read("io_fromUncache_resp_bits_denied"),
            corrupt=read("io_fromUncache_resp_bits_corrupt"),
            uncache_pc=read("uncachePc_addr") << 1,
            ras_top=named(_RAS_PREFIX + "io_topRetAddr_addr") << 1,
        )

    # The registered unit response is an independent sample, one edge after fromUncache.
    unit = "uncacheUnit.io_resp_"
    if read(unit + "valid"):
        emit(
            "responses",
            **s2(),
            unit_valid=1,
            need_resend=read(unit + "bits_needResend"),
            uncache_need=read("uncacheNeedResend"),
            data=read(unit + "bits_uncacheData"),
            unit_exception=read(unit + "bits_exception_value"),
            uncache_pc=read("uncachePc_addr") << 1,
            assembled=read("s2_uncacheData"),
            prev_valid=read("s2_prevEndIsHalfRviInfo_valid"),
        )
    if read("s2_prevEndIsHalfRviInfo_valid") and read("s2_valid_valid"):
        emit(
            "saved_halves",
            **s2(),
            saved_pc=read("s2_prevEndIsHalfRviInfo_bits_pc_addr") << 1,
            data=read("s2_prevEndIsHalfRviInfo_bits_data"),
        )

    # IFU WB and FTQ's pre-arbitration source use byte addresses. The BPU bus
    # carries guarded halfword addresses and has no owner or offset fields.
    for key, get, prefix in (
        ("wbs", read, "io_toFtq_wbRedirect_"),
        ("ftq_ifu_redirects", named, _FTQ_PREFIX + "ifuRedirect_"),
    ):
        if get(prefix + "valid"):
            bits = prefix + "bits_"
            emit(
                key,
                pc=get(bits + "pc"),
                target=get(bits + "target"),
                ftq=owner(get, bits),
                offset=get(bits + "ftqOffset"),
                is_rvc=get(bits + "isRVC"),
                **attributes(get, bits),
            )
    for key, prefix in (
        ("ftq_to_bpu_redirects", _FTQ_PREFIX + "io_toBpu_redirect_"),
        ("bpu_redirects", _BPU_PREFIX + "io_fromFtq_redirect_"),
    ):
        if named(prefix + "valid"):
            bits = prefix + "bits_"
            emit(
                key,
                cfi_pc=named(bits + "cfiPc_addr") << 1,
                target=named(bits + "target_addr") << 1,
                **attributes(named, bits),
            )
    if named(_RAS_PREFIX + "io_redirect_valid"):
        emit(
            "ras_redirects",
            action=named(_RAS_PREFIX + "io_redirect_bits_attribute_rasAction"),
            cfi_pc=named(_RAS_PREFIX + "io_redirect_bits_cfiPc_addr") << 1,
            top=named(_RAS_PREFIX + "io_topRetAddr_addr") << 1,
        )
    checker = _PRED_PREFIX + "io_resp_stage2Out_checkerRedirect_"
    if named(checker + "valid"):
        bits = checker + "bits_"
        emit(
            "checker_redirects",
            target=named(bits + "target_addr") << 1,
            end_offset=named(bits + "endOffset"),
            branch_type=named(bits + "attribute_branchType"),
            ras_action=named(bits + "attribute_rasAction"),
        )

    if read("io_toIBuffer_valid") and read("io_toIBuffer_ready"):
        valid_mask = read("io_toIBuffer_bits_valid")
        enq_mask = read("io_toIBuffer_bits_enqEnable")
        mask = valid_mask & enq_mask
        if not mask:
            raw.setdefault("empty_handshakes", []).append(
                dict(cycle=cycle, valid_mask=valid_mask, enq_mask=enq_mask)
            )
        for slot in range(36):
            if (mask >> slot) & 1:
                bits = "io_toIBuffer_bits_"
                emit(
                    "outputs",
                    slot=slot,
                    mask=mask,
                    valid_mask=valid_mask,
                    enq_mask=enq_mask,
                    pc=read(f"s2_alignedInstrPcVec_{slot}_addr") << 1,
                    instr=read(f"{bits}instrs_{slot}"),
                    is_rvc=read(f"{bits}isRvc_{slot}"),
                    ftq=_ftq(read(f"{bits}ftqPtr_{slot}_flag"), read(f"{bits}ftqPtr_{slot}_value")),
                    offset=read(f"{bits}instrEndOffset_{slot}_offset"),
                    exception=read(bits + "exceptionType_value"),
                )
    for port in range(3):
        prefix = f"io_backend_toFtq_resolve_{port}_"
        if named(prefix + "valid"):
            bits = prefix + "bits_"
            emit(
                "resolves",
                port=port,
                pc=named(bits + "pc_addr") << 1,
                target=named(bits + "target_addr") << 1,
                ftq=owner(named, bits),
                offset=named(bits + "ftqOffset"),
                **attributes(named, bits),
            )
    if (
        raw["inputs"]
        and any(r["pc"] == _P for r in raw["inputs"])
        and len(raw["bpu_s3_events"]) < 128
        and named(_BPU_PREFIX + "s3_valid")
    ):
        emit(
            "bpu_s3_events",
            start_pc=named(_BPU_PREFIX + "s3_startPc_dup_2_addr") << 1,
            target=named(_BPU_PREFIX + "s3_firstBlock_target_addr") << 1,
        )


@pytest.mark.skipif(not _RUN_DUT, reason="requires real Frontend DUT")
@pytest.mark.funcov_tps("MMIO-IFU-CROSS-013", "MMIO-IFU-CROSS-014")
@pytest.mark.parametrize("case", [pytest.param("x3", id="x3"), pytest.param("x1", id="x1")])
def test_ifu_page_tail_jalr_7146(env, case):
    plan = _plan(case)
    _decode_program(plan)
    for va, pa in plan["mappings"]:
        env.page_table.map_page(
            va >> 12,
            pa >> 12,
            v=1,
            r=1,
            x=1,
            pbmt=uncache._PBMT_NC,
        )
    env.ptw_agent.configure(mode="sv39", response_source="model", compare_drive_source="model")
    env.uncache_agent.configure(latency=4, mmio_latency=4)
    for pa, payload in plan["pages"].items():
        LoadProgramSequence(image=ProgramImage(payload=payload, base_addr=pa), step_cycles=0).run(env)

    uncache._initialize_sv39_fetch(env, reset_vector=_VA0)
    pmp_cfg = PmpPmaConfig(match="napot", read=True, write=True, execute=True)
    pma_cfg = PmpPmaConfig(
        match="napot",
        read=True,
        write=True,
        execute=True,
        cacheable=True,
        atomic=True,
    )
    for index, (_, pa) in enumerate(plan["mappings"]):
        env.write_pmp_entry(index, pmp_cfg, pa, size=_PAGE, settle_cycles=2)
        env.write_pma_entry(index, pma_cfg, pa, size=_PAGE, settle_cycles=2)

    env.backend_model.set_golden_trace(plan["trace"])
    env.monitor.clear()
    env.monitor.set_expected_pc(_VA0)

    recorder = DutSignals(env)
    paths: dict[str, str] = {}
    missing_probes: set[str] = set()
    sources = _redirect_sources_7146()
    read_named = _make_named_reader_7146(env.dut, missing_probes, sources)

    def read(stem: str) -> int:
        path = paths.get(stem)
        if path is not None:
            value = recorder._try_read_dut_signal(env.dut, path)
            if value is not None:
                return int(value)
        value, path = _read_ifu_internal_with_path(recorder, env.dut, stem)
        if value is None or path is None:
            return read_named("Frontend_top.Frontend.inner_ifu." + stem)
        paths[stem] = path
        return int(value)

    raw = _new_evidence()
    env.register_cycle_observer(lambda cycle, _: _observe_7146(int(cycle), read, read_named, raw))
    p_output_cycle = None
    step_error = None
    for _ in range(_MAX_CYCLES):
        try:
            env.step(1)
        except Exception as exc:
            step_error = {"cycle": int(env.current_cycle), "exception": repr(exc)}
            break
        if p_output_cycle is None and any(r["pc"] == _P for r in raw["outputs"]):
            p_output_cycle = int(env.current_cycle)
        if p_output_cycle is not None and int(env.current_cycle) - p_output_cycle >= 256:
            break

    stats = env.uncache_agent.get_stats()
    raw.update(
        case=case,
        request_addrs=[int(addr) for addr in stats.get("request_addrs", [])],
        step_error=step_error,
        monitor_errors=list(env.monitor.get_errors()),
        env_errors=list(env.get_errors()),
        missing_probes=sorted(missing_probes),
        ifu_signal_paths=paths,
        redirect_probe_sources=sources,
        uncache_stats={key: stats.get(key) for key in ("req_count", "resp_count", "pending")},
    )
    analysis = _analyze_7146(plan, raw)
    summary = analysis["summary"]
    evidence = {**raw, **summary}
    artifact_root = run_artifact_path(frontend_build_root_path() / "artifacts")
    artifact_root.mkdir(parents=True, exist_ok=True)
    evidence_path = artifact_root / f"jalr7146_{case}_events.json"
    evidence["artifact_path"] = str(evidence_path)
    evidence_path.write_text(json.dumps(evidence, indent=2, sort_keys=True) + "\n", encoding="utf-8")

    verdict = analysis["verdict"]
    if verdict["status"] == "XFAIL_7146":
        wb = summary["early_ifu_wbs"][0]
        ftq = summary["early_ftq_redirects"][0]
        ras = summary["early_ras_redirects"][0]
        pytest.xfail(
            f"{_BUG_7146} F0={summary['f0']} WB@{wb['cycle']} PC={wb['pc']:#x} "
            f"branch={wb['branch_type']} ras={wb['ras_action']} "
            f"FTQ/BPU/RAS@{ftq['cycle']} owner={ftq['ftq']} target={ftq['target']:#x} "
            f"top={ras['top']:#x} evidence={evidence_path}"
        )
    # One ordered verdict for runtime and offline controls. Report direct
    # violations before missing continuation/delivery evidence.
    if verdict["failures"]:
        pytest.fail(f"{verdict['failures'][0]} | {verdict['failures']} | evidence={evidence_path}")
