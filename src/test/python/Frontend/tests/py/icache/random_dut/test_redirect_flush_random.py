"""Replayable ICache redirect cases with separate entry and queue checks."""

from dataclasses import asdict, dataclass
import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from env.support.random_regression import read_seed
from tests.py.icache.directed_dut.support import (
    SetIcachePrefetch,
    build_nop_program,
    make_program_init_config,
)
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.support.dut_support import read_dut_signal


_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")

pytestmark = [
    pytest.mark.skipif(
        os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"
    ),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

_TP_IDS = {
    "prefetch-entry": "CCH-IC-REDIR-001",
    "main-entry": "CCH-IC-REDIR-002",
    "waylookup-multiple": "CCH-IC-REDIR-003",
}


@dataclass(frozen=True)
class RedirectParameters:
    old_pc: int
    new_pc: int
    miss_latency: int
    hold_cycles: int


def _probe(env, signal):
    path = "Frontend_top.Frontend." + signal
    return read_dut_signal(
        env, (path, f"TOP.{path}", signal), required=True, wide=signal.endswith("_addr")
    )


_MAIN = {
    "ftq_valid": "io_fromFtq_valid",
    "ftq_ready": "io_fromFtq_ready",
    "req0_pc": "io_fromFtq_bits_req_0_vAddr_0_addr",
    "req0_flag": "io_fromFtq_bits_req_0_ftqIdx_flag",
    "req0_value": "io_fromFtq_bits_req_0_ftqIdx_value",
    "refill_valid": "io_missResp_valid",
    "refill_block": "io_missResp_bits_blkPAddr",
    "way_valid": "io_fromWayLookup_valid",
    "way_ready": "io_fromWayLookup_ready",
    "data_read_valid": "io_dataRead_req_valid",
    "data_read_ready": "io_dataRead_req_ready",
    "s1_valid": "s1_valid",
    "s1_ready": "s1_ready",
    "s1_pc": "s1_req_0_vAddr_0_addr",
    "toifu_valid": "io_toIfu_req_valid",
    "toifu_ready": "io_toIfu_req_ready",
    "toifu_req0_pc": "io_toIfu_req_bits_info_0_startVAddr_addr",
    "toifu_req0_flag": "io_toIfu_req_bits_info_0_ftqIdx_flag",
    "toifu_req0_value": "io_toIfu_req_bits_info_0_ftqIdx_value",
}
_PREFETCH = {
    "ftq_valid": "io_fromFtq_valid",
    "ftq_ready": "io_fromFtq_ready",
    "req0_addr": "io_fromFtq_bits_req_0_startVAddr_addr",
    "req0_source": "io_fromFtq_bits_req_0_source_value",
    "meta_ready": "io_metaRead_req_ready",
}


def _sample(cycle, env, *, prefetch):
    if env.clock_reset.reset.value:
        return None
    main = {key: _probe(env, "inner_icache.mainPipe." + path) for key, path in _MAIN.items()}
    stage = (
        {key: _probe(env, "inner_icache.prefetcher." + path) for key, path in _PREFETCH.items()}
        if prefetch else main
    )
    return {
        "cycle": cycle,
        "stage": stage,
        "main": main,
        "redirect": _probe(env, "inner_icache.io_fromFtq_redirectFlush"),
        "backend_redirect": _probe(env, "inner_ftq.io_toIfu_redirect_valid"),
        "way_count": _probe(env, "inner_icache.wayLookup.numValidEntries"),
        "way_exception": _probe(env, "inner_icache.wayLookup.exceptionEntry_valid"),
        "interference": any(_probe(env, "inner_icache." + suffix) for suffix in (
            "io_fencei", "io_fromFtq_flushFromBpu_s2_valid", "io_fromFtq_flushFromBpu_s3_valid",
        )),
        "prefetch_s1_valid": _probe(env, "inner_icache.prefetcher.s1_valid") if prefetch else False,
        "prefetch_s1_ready": _probe(env, "inner_icache.prefetcher.s1_ready") if prefetch else False,
    }


def _pending(sample, scenario, old_pc, *, allow_refill=False):
    if sample is None or sample["redirect"] or sample["interference"]:
        return False
    if sample["main"]["refill_valid"] and not allow_refill:
        return False
    stage = sample["stage"]
    if not stage["ftq_valid"] or stage["ftq_ready"]:
        return False
    if scenario == "prefetch-entry":
        pc = stage["req0_addr"] << 1
        return old_pc <= pc < old_pc + 4096 and not stage["req0_source"]
    pc = stage["req0_pc"] << 1
    return (
        old_pc <= pc < old_pc + 4096 and stage["way_valid"] and not sample["way_exception"]
        and (scenario != "waylookup-multiple" or sample["way_count"] >= 2)
    )


def _delivered(sample, pc):
    if sample is None:
        return False
    main = sample["main"]
    return main["toifu_valid"] and main["toifu_ready"] and main["toifu_req0_pc"] == pc >> 1


def _check_trace(trace, scenario, params):
    redirects = [i for i, item in enumerate(trace) if item is not None and item["redirect"]]
    # The event is the one sampled at the ICache boundary, rather than the
    # environment cycle that queued the backend redirect.
    assert len(redirects) == 1 and redirects[0] > 0, redirects
    index = redirects[0]
    before, flush, after = trace[index - 1:index + 2]
    assert flush["backend_redirect"] and _pending(
        before, scenario, params.old_pc, allow_refill=scenario == "main-entry",
    ), (before, flush)
    assert after["cycle"] == flush["cycle"] + 1
    assert all(not item["interference"] for item in (before, flush, after))
    assert not flush["main"]["refill_valid"] and not after["main"]["refill_valid"]
    assert not flush["stage"]["ftq_valid"] and not flush["stage"]["ftq_ready"], flush
    if scenario == "prefetch-entry":
        assert flush["prefetch_s1_ready"] and flush["stage"]["meta_ready"], flush
        assert not after["prefetch_s1_valid"], after
        address = "req0_addr"
    else:
        main = flush["main"]
        assert not main["way_valid"] and not main["way_ready"] and not main["data_read_valid"], main
        assert not after["main"]["s1_valid"], after
        if scenario == "main-entry":
            previous = before["main"]
            assert previous["refill_valid"] and previous["s1_valid"], previous
            assert previous["refill_block"] == previous["s1_pc"] >> 5, previous
            assert main["s1_ready"] and main["data_read_ready"], main
        if scenario == "waylookup-multiple":
            assert after["way_count"] == 0 and not after["way_exception"], after
        address = "req0_pc"

    recovery = trace[index + 1:]
    assert not any(
        entry["stage"]["ftq_valid"] and entry["stage"]["ftq_ready"]
        and params.old_pc <= entry["stage"][address] << 1 < params.old_pc + 4096
        for entry in recovery
    ), before
    new_fetch = next((entry["main"] for entry in recovery if (
        entry["main"]["ftq_valid"] and entry["main"]["ftq_ready"]
        and entry["main"]["req0_pc"] == params.new_pc >> 1
    )), None)
    assert new_fetch is not None and new_fetch["way_valid"] and new_fetch["way_ready"], new_fetch
    assert (recovery[-1]["main"]["toifu_req0_flag"], recovery[-1]["main"]["toifu_req0_value"]) == (
        new_fetch["req0_flag"], new_fetch["req0_value"],
    ), new_fetch
    return flush["cycle"], before["way_count"]


@pytest.mark.parametrize("scenario", [
    pytest.param(scenario, id=tp_id, marks=pytest.mark.funcov_tps(tp_id))
    for scenario, tp_id in _TP_IDS.items()
])
@pytest.mark.parametrize("ordinal", range(_COUNT), ids=lambda index: f"n{index}")
def test_icache_redirect_flush_random(env, scenario, ordinal, record_property):
    case = RandomDutCase(
        env, scenario_label=f"icache-redirect-{scenario}", ordinal=ordinal,
        base_seed=read_seed("TB_ICACHE_RANDOM_SEED", 0x5A1C0026),
    )
    params = RedirectParameters(
        old_pc=0x80060000 + case.rng.randrange(8) * 4096,
        new_pc=0x80080000 + case.rng.randrange(8) * 4096,
        miss_latency=case.rng.choice((160, 192, 224)),
        # A waiting FDIP candidate can become ready on the next cycle.
        # Issue that redirect immediately at the observed admission stall.
        hold_cycles=case.rng.randrange(4) if scenario == "waylookup-multiple" else 0,
    )
    case.record({"tp_id": _TP_IDS[scenario], **asdict(params)})
    init = make_program_init_config(
        env.config,
        reset_vector=params.old_pc,
        images=tuple(ProgramImage(build_nop_program(1024), pc) for pc in (params.old_pc, params.new_pc)),
        icache_parameters={
            "hit_latency": params.miss_latency,
            "miss_latency": params.miss_latency,
            "miss_rate": 1.0,
            "seed": case.seed,
            "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    )
    with case.capture(lambda cycle, active: _sample(cycle, active, prefetch=scenario == "prefetch-entry")) as trace:
        case.initialize(init)
        case.wait_until(
            trace, lambda items: bool(items) and _pending(items[-1], scenario, params.old_pc),
            max_cycles=2048, label=f"{scenario} old entry request, seed {case.seed:#x}",
        )
        if params.hold_cycles:
            env.step(params.hold_cycles)
        if scenario == "main-entry":
            case.wait_until(
                trace,
                lambda items: any(
                    record["cycle"] == env.current_cycle and record["beat_idx"] == 1
                    and record["address"] == params.old_pc
                    and not record["corrupt"] and not record["denied"]
                    for record in env.icache_agent.response_records[-2:]
                ),
                max_cycles=512, label=f"older MainPipe S1 final clean L2 beat, seed {case.seed:#x}",
            )
        env.backend_model.inject_redirect(params.new_pc, f"icache-{scenario}-random", delay_cycles=0)
        case.wait_until(
            trace, lambda items: _delivered(items[-1], params.new_pc),
            max_cycles=2048, label=f"{scenario} first new path delivery, seed {case.seed:#x}",
        )
        cycle, pending = _check_trace(trace, scenario, params)
        record_property("redirect_cycle", cycle)
        record_property("pending_way_entries", pending)
    case.assert_clean()
