"""Replayable CCH-IC-L2ERR single-line faults across addresses and latencies."""

import os
from dataclasses import dataclass

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from tests.py.icache.random_dut.case_framework import RandomDutCase
from tests.py.icache.directed_dut.support import (
    PARK_PC,
    SetIcachePrefetch,
    make_pfen_init_config,
    redirect_from_live_cfi,
)
from tests.py.support.dut_support import read_dut_signal


pytestmark = [
    pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="set TB_ENABLE_DUT_TESTS=1"),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

_RANDOM_COUNT = int(os.getenv("TB_ICACHE_RANDOM_COUNT", "1"), 0)
if _RANDOM_COUNT < 1:
    raise ValueError("TB_ICACHE_RANDOM_COUNT must be positive")


L2_ERROR_BASE = 0x8004_0000
_ICACHE = "Frontend_top.Frontend.inner_icache."
_MISS_FIELDS = {
    "beat": "readBeatCnt",
    "last": "lastFireNext",
    "source": "idNext",
    "grant": "io_memGrant_valid",
    "grant_source": "io_memGrant_bits_source",
    "grant_corrupt": "io_memGrant_bits_corrupt",
    "grant_denied": "io_memGrant_bits_denied",
    "valid": "io_resp_valid",
    "block": "mshrInfo_blkPAddr",
    "set": "mshrInfo_vSetIdx",
    "denied": "deniedReg",
    "corrupt": "corruptReg",
    "meta_write": "io_metaWrite_req_valid",
    "data_write": "io_dataWrite_req_valid",
}
_MAIN_FIELDS = {
    "ftq_valid": "io_fromFtq_valid",
    "ftq_ready": "io_fromFtq_ready",
    "req0_pc": "io_fromFtq_bits_req_0_vAddr_0_addr",
    "req0_flag": "io_fromFtq_bits_req_0_ftqIdx_flag",
    "req0_value": "io_fromFtq_bits_req_0_ftqIdx_value",
    "toifu_valid": "io_toIfu_req_valid",
    "toifu_ready": "io_toIfu_req_ready",
    "toifu_req0_pc": "io_toIfu_req_bits_info_0_startVAddr_addr",
    "toifu_req0_flag": "io_toIfu_req_bits_info_0_ftqIdx_flag",
    "toifu_req0_value": "io_toIfu_req_bits_info_0_ftqIdx_value",
    "out0_exception": "io_toIfu_req_bits_info_0_icacheMeta_exception_value",
}


@dataclass(frozen=True)
class L2Error:
    number: int
    name: str
    beat: int | None
    denied: int = 0

    @property
    def parameter(self):
        tp_id = f"CCH-IC-L2ERR-{self.number:03d}"
        return pytest.param(self, id=f"{tp_id}-{self.name}", marks=pytest.mark.funcov_tps(tp_id))


SINGLE_LINE_ERRORS = tuple(error.parameter for error in (
    L2Error(1, "first-beat", 0),
    L2Error(2, "last-beat", 1),
    L2Error(3, "both-beats", None),
    L2Error(4, "denied", None, denied=1),
))


def _read(env, *paths):
    aliases = tuple(alias for path in paths for alias in (path, f"TOP.{path}"))
    return int(read_dut_signal(env, aliases, required=True, wide=True))


def _miss_signal(env, signal):
    return _read(env, _ICACHE + "missUnit." + signal, _ICACHE + "_missUnit_" + signal)


def _main_signal(env, signal):
    paths = [_ICACHE + "mainPipe." + signal]
    if signal.startswith("io_toIfu_"):
        paths += [_ICACHE + signal, "Frontend_top.Frontend._inner_icache_" + signal]
    return _read(env, *paths)


def _observe(env, cycle, target):
    if env.clock_reset.reset.value:
        return None
    miss = {key: _miss_signal(env, signal) for key, signal in _MISS_FIELDS.items()}
    # Track only the owner of the target line. The captured D source is stale
    # between beats and therefore needs a validity and block check.
    source_prefix = f"allMshr_{miss['source']}."
    owner_slot = next((index for index in range(4) if
                       _miss_signal(env, f"allMshr_{index}.valid")
                       and _miss_signal(env, f"allMshr_{index}.blkPAddr") == target >> 6), None)
    finish = _miss_signal(env, source_prefix + "io_finish") if owner_slot == miss["source"] else 0
    main = {key: _main_signal(env, signal) for key, signal in _MAIN_FIELDS.items()}
    return {"cycle": cycle, "miss": miss, "owner": owner_slot, "finish": finish, "main": main}


def _run_single_line_error(case, error, *, target, latency, seed):
    env = case.env
    case.initialize(make_pfen_init_config(env, target, seed=seed, latency=8, enabled=True))
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=2048)
    env.icache_agent.configure(hit_latency=latency, miss_latency=latency, miss_rate=1.0,
                               seed=seed, back_to_back_rate=0.0)
    SetIcachePrefetch(False).run(env)
    # Let the registered CSR propagate and the parking-loop prefetch drain.
    case.wait_until(
        [], lambda _: not _read(env, _ICACHE + "prefetcher.io_csrPfEnable")
        and not _read(env, _ICACHE + "prefetcher.s2_valid"),
        max_cycles=128, label="prefetch disable and drain",
    )
    env.icache_agent.inject_response_fault_at(target, corrupt=1, denied=error.denied, beat=error.beat)
    with case.capture(lambda cycle, active: _observe(active, cycle, target)) as samples:
        redirect_from_live_cfi(env, target, "l2-error-cold-fetch", source_pc=PARK_PC)

        def deliveries():
            return [row for row in samples if row is not None and row["main"]["toifu_valid"]
                    and row["main"]["toifu_ready"] and row["main"]["toifu_req0_pc"] << 1 == target]

        case.wait_until(samples, lambda _: bool(deliveries()), max_cycles=512, label="faulting fetch delivery")
        env.step(2)

    rows = [row for row in samples if row is not None]
    event, = deliveries()
    delivered = event["main"]
    identity = (delivered["toifu_req0_flag"], delivered["toifu_req0_value"])
    requests = [row for row in rows if row["main"]["ftq_valid"] and row["main"]["ftq_ready"]
                and row["main"]["req0_pc"] << 1 == target
                and (row["main"]["req0_flag"], row["main"]["req0_value"]) == identity]
    request, = requests
    assert request["cycle"] < event["cycle"], (request, event)

    transaction, = [item for item in env.icache_agent.request_records if item["address"] == target]
    source = transaction["source"]
    assert 0 <= source < 4, transaction
    drives = [item for item in env.icache_agent.response_records if item["address"] == target]
    assert [(item["source"], item["beat_idx"]) for item in drives] == [(source, 0), (source, 1)], drives
    flags = [int(error.beat is None or index == error.beat) for index in range(2)]
    assert [(item["corrupt"], item["denied"]) for item in drives] == [
        (flag, flag * error.denied) for flag in flags
    ], drives

    sample_by_cycle = {row["cycle"]: row for row in rows}
    grants = [row for row in rows if row["owner"] == source and row["miss"]["grant"]
              and row["miss"]["grant_source"] == source and row["cycle"] >= transaction["cycle"]]
    assert len(grants) == 2, grants
    assert [(row["miss"]["grant_corrupt"], row["miss"]["grant_denied"]) for row in grants] == [
        (flag, flag * error.denied) for flag in flags
    ], grants
    first, last = (sample_by_cycle[row["cycle"] + 1] for row in grants)
    assert (first["miss"]["source"], first["miss"]["beat"], first["miss"]["last"]) == (source, 1, 0), first
    assert not (first["finish"] or first["miss"]["valid"]), first
    assert (last["miss"]["source"], last["miss"]["beat"], last["miss"]["last"]) == (source, 0, 1), last
    completions = [row for row in rows if row["miss"]["valid"] and row["miss"]["block"] == target >> 6]
    assert completions == [last] and last["owner"] == source and last["finish"], completions
    assert sample_by_cycle[last["cycle"] + 1]["owner"] is None
    miss = last["miss"]
    assert (miss["set"], miss["corrupt"], miss["denied"]) == ((target >> 6) & 0xFF, 1, error.denied), miss
    for row in (first, last):
        assert not (row["miss"]["meta_write"] or row["miss"]["data_write"]), row

    # Exception values follow FrontendExceptionType: af=3, hwe=5.
    assert delivered["out0_exception"] == (3 if error.denied else 5), delivered
    assert last["cycle"] <= event["cycle"], (last, event)
    case.assert_clean()


@pytest.mark.parametrize("error", SINGLE_LINE_ERRORS)
@pytest.mark.parametrize("ordinal", range(_RANDOM_COUNT), ids=lambda value: f"n{value}")
def test_single_line_l2_error_random(env, error, ordinal):
    case = RandomDutCase(env, scenario_label="l2-single-line", ordinal=ordinal)
    target = L2_ERROR_BASE + case.rng.randrange(1, 32) * 64
    latency = case.rng.randrange(8, 33)
    case.record({"target": target, "latency": latency, "beat": error.beat, "denied": error.denied})
    _run_single_line_error(case, error, target=target, latency=latency, seed=case.seed)
