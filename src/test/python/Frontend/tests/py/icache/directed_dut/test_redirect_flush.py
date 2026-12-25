"""Directed ICache entry and WayLookup redirect tests."""

from dataclasses import dataclass
import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, ProgramImage
from tests.py.icache.directed_dut.case_framework import DirectedDutCase
from tests.py.icache.directed_dut.support import (
    SetIcachePrefetch,
    build_nop_program,
    make_program_init_config,
)
from tests.py.support.dut_support import read_dut_signal


REDIR_TP_IDS = {
    "prefetch-entry": "CCH-IC-REDIR-001",
    "main-entry": "CCH-IC-REDIR-002",
    "waylookup-multiple": "CCH-IC-REDIR-003",
}

_ICACHE = "inner_icache."
_PREFETCH = _ICACHE + "prefetcher."
_MAIN = _ICACHE + "mainPipe."
_WAY = _ICACHE + "wayLookup."


@dataclass(frozen=True)
class RedirectParameters:
    old_pc: int = 0x80060000
    new_pc: int = 0x80080000
    miss_latency: int = 192
    hold_cycles: int = 0


def _owner_signals(prefix, address):
    return (prefix + address, prefix + "ftqIdx_flag", prefix + "ftqIdx_value")


_SIGNALS = {
    "redirect": _ICACHE + "io_fromFtq_redirectFlush",
    "backend_redirect": "inner_ftq.io_toIfu_redirect_valid",
    "fencei": _ICACHE + "io_fencei",
    "bpu_s2": _ICACHE + "io_fromFtq_flushFromBpu_s2_valid",
    "bpu_s3": _ICACHE + "io_fromFtq_flushFromBpu_s3_valid",
    "refill": _MAIN + "io_missResp_valid",
    "refill_block": _MAIN + "io_missResp_bits_blkPAddr",
    "pf_valid": _PREFETCH + "io_fromFtq_valid",
    "pf_ready": _PREFETCH + "io_fromFtq_ready",
    "pf_source": _PREFETCH + "io_fromFtq_bits_req_0_source_value",
    "pf_s1_valid": _PREFETCH + "s1_valid",
    "pf_s1_ready": _PREFETCH + "s1_ready",
    "pf_meta_ready": _PREFETCH + "io_metaRead_req_ready",
    "main_valid": _MAIN + "io_fromFtq_valid",
    "main_ready": _MAIN + "io_fromFtq_ready",
    "main_s1_valid": _MAIN + "s1_valid",
    "main_s1_ready": _MAIN + "s1_ready",
    "data_read_valid": _MAIN + "io_dataRead_req_valid",
    "data_read_ready": _MAIN + "io_dataRead_req_ready",
    "ifu_valid": _MAIN + "io_toIfu_req_valid",
    "ifu_ready": _MAIN + "io_toIfu_req_ready",
    "way_valid": _MAIN + "io_fromWayLookup_valid",
    "way_ready": _MAIN + "io_fromWayLookup_ready",
    "way_write_valid": _WAY + "io_write_valid",
    "way_write_ready": _WAY + "io_write_ready",
    "way_write_second": _WAY + "io_write_bits_blocks_1_valid",
    "way_head_set": _WAY + "io_toMainPipe_bits_wayLookupInfo_0_bits_entry_vSetIdx_0",
    "way_count": _WAY + "numValidEntries",
    "way_exception": _WAY + "exceptionEntry_valid",
    "way_read_flag": _WAY + "readPtr_flag",
    "way_read_value": _WAY + "readPtr_value",
    "way_write_flag": _WAY + "writePtr_flag",
    "way_write_value": _WAY + "writePtr_value",
}
_OWNERS = {
    "pf": _owner_signals(_PREFETCH + "io_fromFtq_bits_req_0_", "startVAddr_addr"),
    "pf_s1": _owner_signals(_PREFETCH + "s1_req_0_", "startVAddr_addr"),
    "main": _owner_signals(_MAIN + "io_fromFtq_bits_req_0_", "vAddr_0_addr"),
    "main_s1": _owner_signals(_MAIN + "s1_req_0_", "vAddr_0_addr"),
    "ifu": _owner_signals(_MAIN + "io_toIfu_req_bits_info_0_", "startVAddr_addr"),
}
_WAY_WRITE_SLOTS = tuple(
    tuple(
        _WAY + f"io_write_bits_blocks_{slot}_bits_{field}"
        for field in ("ftqIdx_flag", "ftqIdx_value", "entry_vSetIdx_0")
    )
    for slot in range(2)
)


def _read(env, signal):
    path = "Frontend_top.Frontend." + signal
    return read_dut_signal(
        env, (path, "TOP." + path, signal), required=True, wide=signal.endswith("_addr")
    )


def _sample(cycle, env):
    if env.clock_reset.reset.value:
        return {"cycle": cycle, "reset": True}
    values = {name: _read(env, signal) for name, signal in _SIGNALS.items()}
    values.update({
        name: tuple(_read(env, signal) for signal in signals)
        for name, signals in _OWNERS.items()
    })
    values["way_write_slots"] = tuple(
        tuple(_read(env, signal) for signal in signals) for signals in _WAY_WRITE_SLOTS
    )
    return {"cycle": cycle, "reset": False, **values}


def _fire(sample, interface):
    return sample[f"{interface}_valid"] and sample[f"{interface}_ready"]


def _address_in(owner, pc):
    return pc <= (owner[0] << 1) < pc + 4096


def _old_candidate(sample, scenario, params, *, allow_refill=False):
    if sample["reset"] or any(sample[key] for key in (
        "redirect", "fencei", "bpu_s2", "bpu_s3",
    )) or (sample["refill"] and not allow_refill):
        return False
    if scenario == "prefetch-entry":
        return (
            sample["pf_valid"] and not sample["pf_ready"] and not sample["pf_source"]
            and _address_in(sample["pf"], params.old_pc)
        )
    return (
        sample["main_valid"] and not sample["main_ready"] and sample["way_valid"]
        and not sample["way_exception"] and _address_in(sample["main"], params.old_pc)
        and (scenario != "waylookup-multiple" or sample["way_count"] >= 2)
    )


def _paired_write(samples, request, vset):
    """Identify the entry by its recorded write FTQ index and displayed set."""
    index = request[1:]
    return any(
        (flag, value) == index and written_set == vset
        for sample in samples
        if not sample["reset"] and _fire(sample, "way_write")
        for flag, value, written_set in sample["way_write_slots"][
            :1 + sample["way_write_second"]
        ]
    )


def _check_redirect(samples, *, t_index, scenario, params):
    before, on_flush, after = samples[t_index - 1:t_index + 2]
    assert _old_candidate(before, scenario, params, allow_refill=scenario == "main-entry"), [
        {key: sample[key] for key in (
            "cycle", "redirect", "main_valid", "main_ready", "main_s1_ready",
            "way_valid", "refill", "refill_block", "main", "main_s1",
        )}
        for sample in samples[t_index - 3:t_index + 2]
    ]
    assert on_flush["redirect"] and on_flush["backend_redirect"], on_flush
    assert after["cycle"] == on_flush["cycle"] + 1, (on_flush, after)
    assert not any(
        sample[key]
        for sample in (before, on_flush, after)
        for key in ("reset", "fencei", "bpu_s2", "bpu_s3")
    ), (before, on_flush, after)
    assert not on_flush["refill"] and not after["refill"], (on_flush, after)

    if scenario == "prefetch-entry":
        interface = "pf"
        assert on_flush["pf_s1_ready"] and on_flush["pf_meta_ready"], on_flush
        # Redirect masks the FDIP candidate in FTQ and independently gates
        # the upstream-facing ready of PrefetchPipe.
        assert not on_flush["pf_valid"] and not on_flush["pf_ready"], on_flush
    else:
        interface = "main"
        assert _paired_write(samples[:t_index], before["main"], before["way_head_set"]), before
        assert on_flush["data_read_ready"], on_flush
        assert not on_flush["main_valid"] and not on_flush["main_ready"], on_flush
        assert not on_flush["way_valid"] and not on_flush["way_ready"], on_flush
        assert not _fire(on_flush, "way") and not on_flush["data_read_valid"], on_flush
        if scenario == "main-entry":
            # The older S1 owner receives its clean refill on T-1, so the
            # pending S0 request would be admissible except for redirect.
            assert before["refill"] and before["main_s1_valid"], before
            assert before["refill_block"] == (before["main_s1"][0] >> 5), before
            assert on_flush["main_s1_ready"], on_flush
        if scenario == "waylookup-multiple":
            assert before["way_count"] >= 2 and not before["way_exception"], before
            assert not any(after[key] for key in (
                "way_count", "way_exception", "way_read_flag", "way_read_value",
                "way_write_flag", "way_write_value",
            )), after

    assert not _fire(on_flush, interface) and not after[interface + "_s1_valid"], (on_flush, after)
    old_owner = before[interface]
    recovery = samples[t_index + 1:]
    assert not any(sample["redirect"] for sample in recovery), recovery[-8:]
    assert not any(
        _fire(sample, interface) and _address_in(sample[interface], params.old_pc)
        for sample in recovery
    ), old_owner

    new_index = next(
        index for index, sample in enumerate(recovery)
        if _fire(sample, "main") and sample["main"][0] == params.new_pc >> 1
    )
    new = recovery[new_index]
    assert _fire(new, "way") and _fire(new, "data_read"), new
    assert _paired_write(recovery[:new_index], new["main"], new["way_head_set"]), new
    assert any(
        _fire(sample, "ifu") and sample["ifu"] == new["main"]
        for sample in recovery[new_index:]
    ), new
    return {
        "redirect_cycle": on_flush["cycle"],
        "old_owner": old_owner,
        "new_owner": new["main"],
        "pending_way_entries": before["way_count"],
        "main_s1_ready_on_redirect": on_flush["main_s1_ready"],
    }


def exercise_redirect(case, scenario, params, *, seed):
    """Pause the old stream with a delayed clean L2 response and redirect it."""
    env = case.env
    init = make_program_init_config(
        env.config,
        reset_vector=params.old_pc,
        images=(
            ProgramImage(build_nop_program(1024), params.old_pc),
            ProgramImage(build_nop_program(1024), params.new_pc),
        ),
        icache_parameters={
            "hit_latency": params.miss_latency,
            "miss_latency": params.miss_latency,
            "miss_rate": 1.0,
            "seed": seed,
            "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    )
    with case.capture(_sample) as samples:
        case.initialize(init)
        case.wait_until(
            samples, lambda trace: bool(trace) and _old_candidate(trace[-1], scenario, params),
            max_cycles=2048, label=f"{scenario} old request waiting at the entry",
        )
        if params.hold_cycles:
            env.step(params.hold_cycles)
        if scenario == "main-entry":
            case.wait_until(
                samples,
                lambda trace: any(
                    record["cycle"] == env.current_cycle and record["beat_idx"] == 1
                    and record["address"] == params.old_pc
                    and not record["corrupt"] and not record["denied"]
                    for record in env.icache_agent.response_records[-2:]
                ),
                max_cycles=512, label="last clean L2 beat for the older MainPipe S1 owner",
            )
        env.backend_model.inject_redirect(params.new_pc, f"icache-{scenario}", delay_cycles=0)
        case.wait_until(
            samples,
            lambda trace: (
                not trace[-1]["reset"] and _fire(trace[-1], "ifu")
                and trace[-1]["ifu"][0] == params.new_pc >> 1
            ),
            max_cycles=2048, label=f"{scenario} first new path delivery",
        )
        redirects = [
            index for index, sample in enumerate(samples)
            if not sample["reset"] and sample["redirect"] and sample["backend_redirect"]
        ]
        assert len(redirects) == 1, redirects
        evidence = _check_redirect(samples, t_index=redirects[0], scenario=scenario, params=params)
    case.assert_clean()
    return evidence


pytestmark = [
    pytest.mark.skipif(
        os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration"
    ),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


@pytest.mark.parametrize("scenario", [
    pytest.param(scenario, id=tp_id, marks=pytest.mark.funcov_tps(tp_id))
    for scenario, tp_id in REDIR_TP_IDS.items()
])
def test_icache_redirect_flush(env, scenario, record_property):
    evidence = exercise_redirect(DirectedDutCase(env), scenario, RedirectParameters(), seed=0x6219)
    record_property("redirect_evidence", repr(evidence))
