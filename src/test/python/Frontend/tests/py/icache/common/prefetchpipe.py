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


def sample_prefetchpipe_cycle(cycle: int, env) -> dict[str, int]:
    sample = {"cycle": int(cycle)}
    for name, aliases in _PREFETCHPIPE_SIGNALS.items():
        value = read_dut_signal(env, aliases, required=True)
        assert value is not None
        sample[name] = int(value)
    if sample["ftq_valid"] and sample["ftq_ready"] and sample["req0_source"] == 0:
        path = f"Frontend_top.Frontend.inner_ftq.entryQueue_{sample['req0_ftq_value']}_endPosition"
        end_position = read_dut_signal(env, (path, f"TOP.{path}"))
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
    request = samples[request_index]
    identity = _ftq_id(request, "req0")
    s1_samples = []
    for index in range(request_index + 1, len(samples)):
        sample = samples[index]
        if sample["flush"]:
            break
        s1_samples.append(sample)
        if sample["s1_to_s2"] and _ftq_id(sample, "s1") == identity:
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
