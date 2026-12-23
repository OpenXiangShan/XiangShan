"""PrefetchPipe sampling and transaction checks for ICache DUT tests."""

from __future__ import annotations

from collections import Counter
from collections.abc import Sequence

from tests.py.support.dut_support import read_dut_signal


LINE_BYTES = 64
P01_TP_IDS = {True: "CCH-IC-FLOW-001", False: "CCH-IC-FLOW-002"}
P02_TP_IDS = dict(zip(("HH", "HM", "MH", "MM"), (
    "CCH-IC-FLOW-003", "CCH-IC-FLOW-004", "CCH-IC-FLOW-005", "CCH-IC-FLOW-006",
)))
P03_TP_IDS = {"HH": "CCH-IC-FLOW-007", "MM": "CCH-IC-FLOW-008"}
_SAME_LINE = 1
_FDIP = 0

Sample = dict[str, int]
Transaction = tuple[Sample, list[Sample], list[Sample]]
SameLinePairs = dict[tuple[int, int], tuple[int, int]]


# PrefetchPipe cycle observations.


_PREFETCHPIPE_PREFIX = "Frontend_top.Frontend.inner_icache.prefetcher."


def _prefetchpipe_aliases(*names: str) -> tuple[str, ...]:
    aliases = []
    for name in names:
        path = f"{_PREFETCHPIPE_PREFIX}{name}"
        aliases.extend((path, f"TOP.{path}"))
    return tuple(aliases)


_PREFETCHPIPE_SIGNALS = {
    "ftq_valid": _prefetchpipe_aliases("io_fromFtq_valid"),
    "ftq_ready": _prefetchpipe_aliases("io_fromFtq_ready"),
    "pf_enable": _prefetchpipe_aliases("io_csrPfEnable"),
    "req0_addr": _prefetchpipe_aliases(
        "io_fromFtq_bits_req_0_startVAddr_addr",
        "io_fromFtq_bits_req_0_startVAddr_0_addr",
    ),
    "req0_source": _prefetchpipe_aliases("io_fromFtq_bits_req_0_source_value"),
    "req0_cross_line": _prefetchpipe_aliases("io_fromFtq_bits_req_0_isCrossLine"),
    "req0_ftq_flag": _prefetchpipe_aliases("io_fromFtq_bits_req_0_ftqIdx_flag"),
    "req0_ftq_value": _prefetchpipe_aliases("io_fromFtq_bits_req_0_ftqIdx_value"),
    "two_prefetch": _prefetchpipe_aliases("io_fromFtq_bits_twoPrefetchCase_value"),
    "meta_valid": _prefetchpipe_aliases("io_metaRead_req_valid"),
    "meta_ready": _prefetchpipe_aliases("io_metaRead_req_ready"),
    "meta_double": _prefetchpipe_aliases("io_metaRead_req_bits_isDoubleLine"),
    "meta_set0": _prefetchpipe_aliases("io_metaRead_req_bits_vSetIdx_0"),
    "meta_set1": _prefetchpipe_aliases("io_metaRead_req_bits_vSetIdx_1"),
    "way_valid": _prefetchpipe_aliases(
        "io_wayLookupWrite_0_valid", "io_wayLookupWrite_valid"
    ),
    "way_ready": _prefetchpipe_aliases(
        "io_wayLookupWrite_0_ready", "io_wayLookupWrite_ready"
    ),
    "block1_valid": _prefetchpipe_aliases(
        "io_wayLookupWrite_0_bits_blocks_1_valid",
        "io_wayLookupWrite_bits_blocks_1_valid",
    ),
    "way_ftq_flag": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_0_bits_ftqIdx_flag"),
    "way_ftq_value": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_0_bits_ftqIdx_value"),
    "way_set0": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_0_bits_entry_vSetIdx_0"),
    "way_set1": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_0_bits_entry_vSetIdx_1"),
    "way_mask0": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_0_bits_entry_waymask_0"),
    "way_mask1": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_0_bits_entry_waymask_1"),
    "way_ptag": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_0_bits_entry_pTag"),
    "way_exception": _prefetchpipe_aliases("io_wayLookupWrite_bits_exceptionEntry_itlbException_value"),
    "way_pbmt": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_0_bits_entry_itlbPbmt"),
    "way_mmio": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_0_bits_entry_isMmio"),
    "s1_to_s2": _prefetchpipe_aliases("s1_realFire"),
    "s1_ftq_flag": _prefetchpipe_aliases("s1_ftqIdx_flag", "s1_req_0_ftqIdx_flag"),
    "s1_ftq_value": _prefetchpipe_aliases("s1_ftqIdx_value", "s1_req_0_ftqIdx_value"),
    "s2_valid": _prefetchpipe_aliases("s2_valid"),
    "s2_fire": _prefetchpipe_aliases("s2_fire"),
    "flush": _prefetchpipe_aliases("io_flush"),
    "miss_valid": _prefetchpipe_aliases("io_missReq_valid", "io_missReq_0_valid"),
    "miss_ready": _prefetchpipe_aliases("io_missReq_ready", "io_missReq_0_ready"),
    "miss_block": _prefetchpipe_aliases("io_missReq_bits_blkPAddr", "io_missReq_0_bits_blkPAddr"),
    "miss_set": _prefetchpipe_aliases("io_missReq_bits_vSetIdx", "io_missReq_0_bits_vSetIdx"),
}


def _read_signals(env, signals) -> dict[str, int]:
    sample = {}
    for name, aliases in signals.items():
        value = read_dut_signal(env, aliases, required=True)
        assert value is not None
        sample[name] = int(value)
    return sample


def _read_end_position(env, ftq_value: int) -> int | None:
    path = f"Frontend_top.Frontend.inner_ftq.entryQueue_{ftq_value}_endPosition"
    return read_dut_signal(env, (path, f"TOP.{path}"))


def sample_prefetchpipe_cycle(cycle: int, env) -> dict[str, int]:
    sample = {"cycle": int(cycle), **_read_signals(env, _PREFETCHPIPE_SIGNALS)}
    if sample["ftq_valid"] and sample["ftq_ready"] and sample["req0_source"] == 0:
        end_position = _read_end_position(env, sample["req0_ftq_value"])
        if end_position is not None:
            sample["end_position"] = end_position
    return sample


def _ftq_id(sample: dict[str, int], prefix: str) -> tuple[int, int]:
    return sample[f"{prefix}_ftq_flag"], sample[f"{prefix}_ftq_value"]


def completed_single_block(samples: Sequence[dict[str, int]], *, pc: int, cross_line: bool):
    """Identify S0, S1 delivery and the completed S2 interval for the first target."""
    request_index = next((
        index for index, sample in enumerate(samples)
        if sample["ftq_valid"] and sample["ftq_ready"] and sample["pf_enable"]
        and sample["req0_source"] == 0 and sample["req0_addr"] == (pc >> 1)
        and sample["req0_cross_line"] == cross_line and sample["two_prefetch"] == 0
    ), None)
    if request_index is None:
        return None
    return _completed_transaction(samples, request_index)


def _completed_transaction(samples: Sequence[Sample], request_index: int, *, dual: bool = False) -> Transaction | None:
    request = samples[request_index]
    identity = _ftq_id(request, "req0")
    s1_samples = []
    for index in range(request_index + 1, len(samples)):
        sample = samples[index]
        if sample["flush"] or sample.get("s1_flush", 0):
            break
        s1_samples.append(sample)
        if sample["s1_to_s2"] and _ftq_id(sample, "s1") == identity:
            if dual and _ftq_id(sample, "s1_req1") != _ftq_id(request, "req1"):
                break
            s2_samples = []
            for later in samples[index + 1:]:
                if later["flush"] or not later["s2_valid"]:
                    break
                s2_samples.append(later)
                if later["s2_fire"]:
                    return request, s1_samples, s2_samples
            break
    return None


def check_single_block(samples: Sequence[dict[str, int]], *, pc: int, masks: tuple[int, ...],
                       tp_id: str, response_records: Sequence[dict] = ()) -> dict:
    """Check the target request against expected residency and address mapping."""
    cross_line = len(masks) == 2
    txn = completed_single_block(samples, pc=pc, cross_line=cross_line)
    assert txn is not None, {"tp_id": tp_id, "pc": hex(pc), "last_samples": samples[-16:]}
    req, s1, s2 = txn
    identity = _ftq_id(req, "req0")
    context = {"tp_id": tp_id, "pc": hex(pc), "ftq": identity, "waymasks": masks}
    rows = tuple((pc & -LINE_BYTES) + i * LINE_BYTES for i in range(len(masks)))
    sets = tuple((row >> 6) & 0xFF for row in rows)
    assert req["meta_valid"] and req["meta_ready"] and req["meta_double"] == cross_line, context
    assert tuple(req[f"meta_set{i}"] for i in range(len(rows))) == sets, context

    writes = [sample for sample in s1 if sample["way_valid"] and sample["way_ready"]
              and _ftq_id(sample, "way") == identity]
    assert len(writes) == 1, {**context, "writes": writes}
    way = writes[0]
    # The RTL ties block 0 valid high. Its write handshake qualifies the entry.
    assert not way["block1_valid"], {**context, "way": way}
    assert tuple(way[f"way_set{i}"] for i in range(len(rows))) == sets, {**context, "way": way}
    assert tuple(way[f"way_mask{i}"] for i in range(len(rows))) == masks, {**context, "way": way}
    assert way["way_ptag"] == pc >> 12, {**context, "way": way}
    assert not (way["way_exception"] or way["way_pbmt"] or way["way_mmio"]), {**context, "way": way}

    expected_misses = Counter((row, vset) for row, vset, mask in zip(rows, sets, masks) if not mask)
    miss_fires = [(sample["cycle"], sample["miss_block"] << 6, sample["miss_set"])
                  for sample in s2 if sample["miss_valid"] and sample["miss_ready"]]
    assert Counter((addr, vset) for _, addr, vset in miss_fires) == expected_misses, {
        **context, "miss_fires": miss_fires, "expected_misses": expected_misses,
    }
    if miss_fires:
        early_responses = [beat for beat in response_records
                           if beat["address"] in rows
                           and req["cycle"] <= beat["cycle"] <= miss_fires[-1][0]]
        assert not early_responses, {**context, "early_responses": early_responses}
    assert "end_position" in req, {**context, "missing_probe": "FTQ entry endPosition"}
    end_pc = (pc & -32) + 2 * req["end_position"]
    assert pc <= end_pc and (end_pc & -LINE_BYTES) == rows[-1], {
        **context, "end_pc": hex(end_pc),
    }
    return {
        **context,
        "accept_cycle": req["cycle"],
        "waylookup_cycle": way["cycle"],
        "miss_fires": miss_fires,
        "start_bank": (pc >> 3) & 7,
        "end_bank": (end_pc >> 3) & 7,
        "set_parity": sets[0] & 1,
    }


_DUAL_PREFETCHPIPE_SIGNALS = {
    "req1_addr": _prefetchpipe_aliases(
        "io_fromFtq_bits_req_1_startVAddr_addr", "io_fromFtq_bits_req_1_startVAddr_0_addr"
    ),
    "req1_source": _prefetchpipe_aliases("io_fromFtq_bits_req_1_source_value"),
    "req1_cross_line": _prefetchpipe_aliases("io_fromFtq_bits_req_1_isCrossLine"),
    "req1_ftq_flag": _prefetchpipe_aliases("io_fromFtq_bits_req_1_ftqIdx_flag"),
    "req1_ftq_value": _prefetchpipe_aliases("io_fromFtq_bits_req_1_ftqIdx_value"),
    "s1_flush": _prefetchpipe_aliases("s1_flush"),
    "s1_req1_ftq_flag": _prefetchpipe_aliases("s1_req_1_ftqIdx_flag"),
    "s1_req1_ftq_value": _prefetchpipe_aliases("s1_req_1_ftqIdx_value"),
    "way1_ftq_flag": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_1_bits_ftqIdx_flag"),
    "way1_ftq_value": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_1_bits_ftqIdx_value"),
    "way1_set0": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_1_bits_entry_vSetIdx_0"),
    "way1_mask0": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_1_bits_entry_waymask_0"),
    "way1_ptag": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_1_bits_entry_pTag"),
    "way1_pbmt": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_1_bits_entry_itlbPbmt"),
    "way1_mmio": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_1_bits_entry_isMmio"),
}


def sample_dual_prefetchpipe_cycle(cycle: int, env) -> dict[str, int]:
    sample = sample_prefetchpipe_cycle(cycle, env)
    sample.update(_read_signals(env, _DUAL_PREFETCHPIPE_SIGNALS))
    if sample["ftq_valid"] and sample["ftq_ready"] and sample["two_prefetch"] and sample["req1_source"] == 0:
        end_position = _read_end_position(env, sample["req1_ftq_value"])
        if end_position is not None:
            sample["req1_end_position"] = end_position
    return sample


def same_line_pair_start(samples: Sequence[Sample], pairs: SameLinePairs, *, start: int = 0) -> int | None:
    """Find the first accepted pair from the supplied program, regardless of its H/M result."""
    for index in range(start, len(samples)):
        sample = samples[index]
        if (
            sample["ftq_valid"] and sample["ftq_ready"] and sample["pf_enable"]
            and sample["two_prefetch"] == _SAME_LINE
            and sample["req0_source"] == sample["req1_source"] == _FDIP
            and not (sample["req0_cross_line"] or sample["req1_cross_line"])
            and (sample["req0_addr"] << 1, sample["req1_addr"] << 1) in pairs
        ):
            return index
    return None


def completed_same_line_pair(samples: Sequence[Sample], request_index: int) -> Transaction | None:
    return _completed_transaction(samples, request_index, dual=True)


def check_same_line_pair(transaction: Transaction, *, ends: tuple[int, int], mask: int, tp_id: str) -> dict:
    req, s1, s2 = transaction
    pcs = req["req0_addr"] << 1, req["req1_addr"] << 1
    identities = _ftq_id(req, "req0"), _ftq_id(req, "req1")
    line = pcs[0] & -LINE_BYTES
    vset = (line >> 6) & 0xFF
    context = {"tp_id": tp_id, "pcs": pcs, "ftq": identities, "line": line, "waymask": mask}
    assert all((pc & -LINE_BYTES) == line for pc in (*pcs, *ends)), context
    assert identities[0] != identities[1], context
    assert req["meta_valid"] and req["meta_ready"] and not req["meta_double"], context
    assert req["meta_set0"] == vset, context

    writes = [sample for sample in s1 if sample["way_valid"] and sample["way_ready"]]
    assert len(writes) == 1, {**context, "writes": writes}
    way = writes[0]
    assert way["block1_valid"], {**context, "way": way}
    assert (_ftq_id(way, "way"), _ftq_id(way, "way1")) == identities, {**context, "way": way}
    assert (way["way_set0"], way["way1_set0"]) == (vset, vset), {**context, "way": way}
    assert (way["way_mask0"], way["way1_mask0"]) == (mask, mask), {**context, "way": way}
    assert (way["way_ptag"], way["way1_ptag"]) == (line >> 12,) * 2, {**context, "way": way}
    assert not any(way[key] for key in ("way_exception", "way_pbmt", "way_mmio", "way1_pbmt", "way1_mmio")), {
        **context, "way": way,
    }

    miss_fires = [
        (sample["cycle"], sample["miss_block"] << 6, sample["miss_set"])
        for sample in s2 if sample["miss_valid"] and sample["miss_ready"]
    ]
    expected_misses = [] if mask else [(line, vset)]
    assert [(addr, index) for _, addr, index in miss_fires] == expected_misses, {
        **context, "miss_fires": miss_fires, "expected_misses": expected_misses,
    }
    assert "end_position" in req and "req1_end_position" in req, {**context, "request": req}
    positions = req["end_position"], req["req1_end_position"]
    actual_ends = tuple((pc & -32) + 2 * position for pc, position in zip(pcs, positions))
    assert actual_ends == ends, {**context, "end_pcs": actual_ends, "expected_ends": ends}
    banks = tuple(((pc - line) // 8, (end - line) // 8) for pc, end in zip(pcs, actual_ends))
    (first_start, first_end), (second_start, second_end) = banks
    return {
        **context,
        "end_pcs": actual_ends,
        "banks": banks,
        "bank_ranges_overlap": max(first_start, second_start) <= min(first_end, second_end),
        "vset": vset,
        "set_parity": vset & 1,
        "accept_cycle": req["cycle"],
        "waylookup_cycle": way["cycle"],
        "complete_cycle": s2[-1]["cycle"],
        "miss_fires": miss_fires,
    }
