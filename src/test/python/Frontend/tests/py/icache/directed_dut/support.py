"""ICache startup, runtime controls, and shared pipeline observations."""

from __future__ import annotations

from collections import Counter
from collections.abc import Iterable, Mapping, Sequence
from contextlib import contextmanager
from dataclasses import dataclass

from env.model.backend_state import PATH_STATE_CORRECT
from env.runtime.frontend_init import (
    ClearMonitor,
    ConfigureAgent,
    FrontendInitConfig,
    InitStep,
    LoadProgram,
    ProgramImage,
    SetExpectedPc,
)
from env.support.env_config import EnvConfig
from tests.py.support.dut_support import read_dut_signal, run_until
from tests.py.support.instructions import encode_jal_x0


LINE_BYTES = 64
CACHEABLE_BASE = 0x80040000
PARK_PC = 0x80042000
NOP = 0x00000013
CNOP = 0x0001

Sample = dict[str, int]
Transaction = tuple[Sample, list[Sample], list[Sample]]


# Runtime controls.


def clear_soft_prefetch(env) -> None:
    for slot in range(3):
        valid = getattr(env.dut, f"io_softPrefetch_{slot}_valid", None)
        address = getattr(env.dut, f"io_softPrefetch_{slot}_bits_vaddr", None)
        if valid is not None:
            valid.value = 0
        if address is not None:
            address.value = 0


def set_soft_prefetch(env, addresses: Iterable[int | None]) -> None:
    """Present up to three soft-prefetch inputs, leaving None ports idle."""
    clear_soft_prefetch(env)
    for slot, address in enumerate(tuple(addresses)[:3]):
        if address is None:
            continue
        valid = getattr(env.dut, f"io_softPrefetch_{slot}_valid", None)
        value = getattr(env.dut, f"io_softPrefetch_{slot}_bits_vaddr", None)
        assert valid is not None and value is not None, {
            "missing_signal": f"io_softPrefetch_{slot}"
        }
        valid.value = 1
        value.value = int(address)


def drive_soft_prefetch(env, addresses: Iterable[int | None]) -> None:
    """Present soft-prefetch inputs for one cycle and then clear them."""
    set_soft_prefetch(env, addresses)
    env.step(1)
    clear_soft_prefetch(env)


def resident_masks(env, pc: int, line_count: int) -> tuple[int, ...]:
    first_line = pc & -LINE_BYTES
    masks = []
    for index in range(line_count):
        line = first_line + index * LINE_BYTES
        ways = env.icache_ecc_agent.resident_ways(line)
        assert len(ways) <= 1, {"line": hex(line), "ways": ways}
        masks.append(sum(1 << way for way in ways))
    return tuple(masks)


@contextmanager
def stall_backend(env, *, cycles: int):
    """Pause backend intake, wait for in-flight traffic to settle, and restore intake."""
    original_can_accept = env.backend_model.get_stats()["can_accept"]
    env.backend_model.set_can_accept(0)
    try:
        env.step(cycles)
        yield
    finally:
        env.backend_model.set_can_accept(original_can_accept)


def redirect_from_live_cfi(env, target: int, reason: str, *, source_pc: int | None = None) -> None:
    """Anchor a test redirect to an unretired instruction delivered by the DUT."""
    model = env.backend_model
    source = None

    def find_source() -> bool:
        nonlocal source
        source = next(
            (
                entry
                for entry in model._cfvec_queue
                if entry.is_cfi
                and not entry.exception_marked
                and entry.path_state == PATH_STATE_CORRECT
                and (source_pc is None or entry.pc == source_pc)
                and not model._ftq_ptr_is_stale_relative_to_commit(entry.ftq_flag, entry.ftq_value)
            ),
            None,
        )
        return source is not None

    assert run_until(env, find_source, max_cycles=128), {
        "reason": "no live CFI for redirect",
        "label": reason,
        "source_pc": source_pc,
        "target": target,
    }
    model.inject_redirect_from_cfvec(
        source_pc=source.pc,
        source_ftq_flag=source.ftq_flag,
        source_ftq_value=source.ftq_value,
        source_ftq_offset=source.ftq_offset,
        target_pc=target,
        reason=reason,
        delay_cycles=0,
    )


# Program images and declarative initialization plans.


def build_nop_program(words: int = 256) -> bytes:
    return NOP.to_bytes(4, "little") * int(words)


def build_idle_loop_program() -> bytes:
    return encode_jal_x0(0).to_bytes(4, "little") + build_nop_program(255)


@dataclass(frozen=True)
class SetIcachePrefetch:
    enabled: bool

    def run(self, env) -> None:
        env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = int(self.enabled)


def make_program_init_config(
    env_config: EnvConfig,
    *,
    reset_vector: int,
    images: tuple[ProgramImage, ...] = (),
    icache_parameters: Mapping[str, object] | None = None,
    before_reset: tuple[InitStep, ...] = (),
    before_release: tuple[InitStep, ...] = (),
    after_reset: tuple[InitStep, ...] | None = None,
    bare_mode: bool = True,
    reset_cycles: int = 20,
) -> FrontendInitConfig:
    """Load images, configure the agent, then execute the specified boot.

    The default post-reset steps explicitly clear the monitor and restore its
    expected PC. Supply after_reset=() to retain evidence, or an explicit tuple
    when a scenario requires a different ordering. Extra before_reset steps run
    after image loading and agent configuration; LoadProgram(step_cycles=...) can
    instead be supplied there for loaders with a historical clock edge.
    """
    prepare = tuple(LoadProgram(image) for image in images)
    if icache_parameters is not None:
        prepare += (ConfigureAgent("icache", dict(icache_parameters)),)
    if after_reset is None:
        after_reset = (ClearMonitor(), SetExpectedPc(int(reset_vector)))
    return FrontendInitConfig(
        env_config=env_config,
        reset_vector=int(reset_vector),
        bare_mode=bare_mode,
        reset_cycles=reset_cycles,
        before_reset=prepare + tuple(before_reset),
        before_release=tuple(before_release),
        after_reset=tuple(after_reset),
    )


def make_nop_init_config(
    env_config: EnvConfig,
    base: int,
    *,
    latency: int,
    seed: int,
    words: int = 256,
    hit_latency: int = 1,
    miss_rate: float = 1.0,
    reset_vector: int | None = None,
    before_reset: tuple[InitStep, ...] = (),
    after_reset: tuple[InitStep, ...] | None = None,
) -> FrontendInitConfig:
    return make_program_init_config(
        env_config,
        reset_vector=int(base) if reset_vector is None else int(reset_vector),
        images=(ProgramImage(build_nop_program(words), int(base)),),
        icache_parameters={
            "hit_latency": int(hit_latency),
            "miss_latency": int(latency),
            "miss_rate": miss_rate,
            "seed": int(seed),
        },
        before_reset=before_reset,
        after_reset=after_reset,
    )


def make_cacheable_init_config(
    env_config: EnvConfig, base: int, *, latency: int
) -> FrontendInitConfig:
    return make_nop_init_config(
        env_config, base, latency=latency, hit_latency=latency, seed=0x6219
    )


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


def ftq_id(sample: dict[str, int], prefix: str) -> tuple[int, int]:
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
    identity = ftq_id(request, "req0")
    s1_samples = []
    for index in range(request_index + 1, len(samples)):
        sample = samples[index]
        if sample["flush"] or sample.get("s1_flush", 0):
            break
        s1_samples.append(sample)
        if sample["s1_to_s2"] and ftq_id(sample, "s1") == identity:
            if dual and ftq_id(sample, "s1_req1") != ftq_id(request, "req1"):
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
    identity = ftq_id(req, "req0")
    context = {"tp_id": tp_id, "pc": hex(pc), "ftq": identity, "waymasks": masks}
    rows = tuple((pc & -LINE_BYTES) + i * LINE_BYTES for i in range(len(masks)))
    sets = tuple((row >> 6) & 0xFF for row in rows)
    assert req["meta_valid"] and req["meta_ready"] and req["meta_double"] == cross_line, context
    assert tuple(req[f"meta_set{i}"] for i in range(len(rows))) == sets, context

    writes = [sample for sample in s1 if sample["way_valid"] and sample["way_ready"]
              and ftq_id(sample, "way") == identity]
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


def completed_dual_block(samples: Sequence[Sample], request_index: int) -> Transaction | None:
    return _completed_transaction(samples, request_index, dual=True)


_SECOND_TAIL = {
    "way1_set1": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_1_bits_entry_vSetIdx_1"),
    "way1_mask1": _prefetchpipe_aliases("io_wayLookupWrite_bits_blocks_1_bits_entry_waymask_1"),
}


def sample_dual_fdip(cycle, env):
    sample = sample_dual_prefetchpipe_cycle(cycle, env)
    sample.update(_read_signals(env, _SECOND_TAIL))
    return sample


_PREFETCHPIPE_FLOW_SIGNALS = {
    "meta_mask0": _prefetchpipe_aliases("s1_metaInfo_0_waymask"),
    "meta_mask1": _prefetchpipe_aliases("s1_metaInfo_1_waymask"),
    "itlb_pbmt": _prefetchpipe_aliases("s1_itlbPbmt"),
    "s2_exception": _prefetchpipe_aliases("s2_exception_value"),
    "s2_mmio": _prefetchpipe_aliases("s2_isMmio"),
}


def sample_prefetchpipe_flow(cycle, env):
    sample = sample_dual_fdip(cycle, env)
    sample.update(_read_signals(env, _PREFETCHPIPE_FLOW_SIGNALS))
    return sample


def sample_mixed_prefetchpipe_flow(cycle, env):
    sample = sample_prefetchpipe_flow(cycle, env)
    prefix = "Frontend_top.Frontend.inner_ftq."
    for key, signal in (
        ("ftq_enqueue", "entryEnqueue"),
        ("enqueue_pc", "io_fromBpu_prediction_bits_blocks_0_bits_startPc_addr"),
    ):
        path = prefix + signal
        sample[key] = read_dut_signal(env, (path, f"TOP.{path}"), required=True)
    return sample


# MainPipe cycle observations.


_MAIN_PREFIX = "Frontend_top.Frontend.inner_icache.mainPipe."


def _mainpipe_aliases(name):
    path = _MAIN_PREFIX + name
    return path, f"TOP.{path}", f"inner_icache.mainPipe.{name}"


_MAINPIPE_SIGNALS = {
    "ftq_valid": _mainpipe_aliases("io_fromFtq_valid"),
    "ftq_ready": _mainpipe_aliases("io_fromFtq_ready"),
    "way_valid": _mainpipe_aliases("io_fromWayLookup_valid"),
    "way_ready": _mainpipe_aliases("io_fromWayLookup_ready"),
    "req1_valid": _mainpipe_aliases("io_fromFtq_bits_req_1_valid"),
    "req0_pc": _mainpipe_aliases("io_fromFtq_bits_req_0_vAddr_0_addr"),
    "req1_pc": _mainpipe_aliases("io_fromFtq_bits_req_1_vAddr_0_addr"),
    "req0_end": _mainpipe_aliases("io_fromFtq_bits_req_0_endPosition"),
    "req1_end": _mainpipe_aliases("io_fromFtq_bits_req_1_endPosition"),
    "req0_flag": _mainpipe_aliases("io_fromFtq_bits_req_0_ftqIdx_flag"),
    "req0_value": _mainpipe_aliases("io_fromFtq_bits_req_0_ftqIdx_value"),
    "req1_flag": _mainpipe_aliases("io_fromFtq_bits_req_1_ftqIdx_flag"),
    "req1_value": _mainpipe_aliases("io_fromFtq_bits_req_1_ftqIdx_value"),
    "way1_info_valid": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_1_valid"),
    "way0_exception": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_0_bits_exceptionEntry_itlbException_value"),
    "way0_pbmt": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_0_bits_entry_itlbPbmt"),
    "way0_mmio": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_0_bits_entry_isMmio"),
    "way1_exception": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_1_bits_exceptionEntry_itlbException_value"),
    "way1_mmio": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_1_bits_entry_isMmio"),
    "way0_ptag": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_0_bits_entry_pTag"),
    "way0_set0": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_0_bits_entry_vSetIdx_0"),
    "way0_set1": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_0_bits_entry_vSetIdx_1"),
    "way0_mask0": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_0_bits_entry_waymask_0"),
    "way0_mask1": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_0_bits_entry_waymask_1"),
    "way1_set0": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_1_bits_entry_vSetIdx_0"),
    "way1_set1": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_1_bits_entry_vSetIdx_1"),
    "way1_mask0": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_1_bits_entry_waymask_0"),
    "way1_mask1": _mainpipe_aliases("io_fromWayLookup_bits_wayLookupInfo_1_bits_entry_waymask_1"),
    "real_two": _mainpipe_aliases("io_toFtq_realTwoFetchValid"),
    "way_real_two": _mainpipe_aliases("io_toWayLookup_realTwoFetchValid"),
    "data_read_ready": _mainpipe_aliases("io_dataRead_req_ready"),
    "data1_valid": _mainpipe_aliases("io_dataRead_req_bits_1_valid"),
    "data_read_valid": _mainpipe_aliases("io_dataRead_req_valid"),
    "data0_set0": _mainpipe_aliases("io_dataRead_req_bits_0_bits_vSetIdx_0"),
    "data0_set1": _mainpipe_aliases("io_dataRead_req_bits_0_bits_vSetIdx_1"),
    "data0_mask0": _mainpipe_aliases("io_dataRead_req_bits_0_bits_waymask_0"),
    "data0_mask1": _mainpipe_aliases("io_dataRead_req_bits_0_bits_waymask_1"),
    "data0_bank0": _mainpipe_aliases("io_dataRead_req_bits_0_bits_bankSel_0"),
    "data0_bank1": _mainpipe_aliases("io_dataRead_req_bits_0_bits_bankSel_1"),
    "data1_set0": _mainpipe_aliases("io_dataRead_req_bits_1_bits_vSetIdx_0"),
    "data1_set1": _mainpipe_aliases("io_dataRead_req_bits_1_bits_vSetIdx_1"),
    "data1_mask0": _mainpipe_aliases("io_dataRead_req_bits_1_bits_waymask_0"),
    "data1_mask1": _mainpipe_aliases("io_dataRead_req_bits_1_bits_waymask_1"),
    "data1_bank0": _mainpipe_aliases("io_dataRead_req_bits_1_bits_bankSel_0"),
    "data1_bank1": _mainpipe_aliases("io_dataRead_req_bits_1_bits_bankSel_1"),
    "s1_valid": _mainpipe_aliases("s1_valid"),
    "s1_req1_valid": _mainpipe_aliases("s1_req_1_valid"),
    "s1_req0_pc": _mainpipe_aliases("s1_req_0_vAddr_0_addr"),
    "s1_req1_pc": _mainpipe_aliases("s1_req_1_vAddr_0_addr"),
    "s1_req0_flag": _mainpipe_aliases("s1_req_0_ftqIdx_flag"),
    "s1_req0_value": _mainpipe_aliases("s1_req_0_ftqIdx_value"),
    "s1_req1_flag": _mainpipe_aliases("s1_req_1_ftqIdx_flag"),
    "s1_req1_value": _mainpipe_aliases("s1_req_1_ftqIdx_value"),
    "s1_fire": _mainpipe_aliases("s1_fire"),
    "s1_flush": _mainpipe_aliases("s1_flush"),
    "toifu_valid": _mainpipe_aliases("io_toIfu_req_valid"),
    "toifu_ready": _mainpipe_aliases("io_toIfu_req_ready"),
    "toifu_req0_pc": _mainpipe_aliases("io_toIfu_req_bits_info_0_startVAddr_addr"),
    "toifu_req0_flag": _mainpipe_aliases("io_toIfu_req_bits_info_0_ftqIdx_flag"),
    "toifu_req0_value": _mainpipe_aliases("io_toIfu_req_bits_info_0_ftqIdx_value"),
    "toifu_req1_valid": _mainpipe_aliases("io_toIfu_req_bits_info_1_valid"),
    "toifu_req1_pc": _mainpipe_aliases("io_toIfu_req_bits_info_1_startVAddr_addr"),
    "toifu_req1_flag": _mainpipe_aliases("io_toIfu_req_bits_info_1_ftqIdx_flag"),
    "toifu_req1_value": _mainpipe_aliases("io_toIfu_req_bits_info_1_ftqIdx_value"),
    "miss_valid": _mainpipe_aliases("io_missReq_valid"),
    "miss_ready": _mainpipe_aliases("io_missReq_ready"),
    "miss_block": _mainpipe_aliases("io_missReq_bits_blkPAddr"),
    "miss_set": _mainpipe_aliases("io_missReq_bits_vSetIdx"),
    "refill_valid": _mainpipe_aliases("io_missResp_valid"),
    "refill_block": _mainpipe_aliases("io_missResp_bits_blkPAddr"),
    "refill_set": _mainpipe_aliases("io_missResp_bits_vSetIdx"),
    "refill_corrupt": _mainpipe_aliases("io_missResp_bits_corrupt"),
    "refill_denied": _mainpipe_aliases("io_missResp_bits_denied"),
    "first_range": _mainpipe_aliases("io_toIfu_req_bits_firstRange"),
    "total_range": _mainpipe_aliases("io_toIfu_req_bits_totalRange"),
    "rvc_map": _mainpipe_aliases("io_toIfu_req_bits_maybeRvcMap"),
    # The flattened IFU interface retains the cacheable attributes for slot 0.
    "out0_cross_line": _mainpipe_aliases("io_toIfu_req_bits_info_0_perf_isCrossLine"),
    "out1_cross_line": _mainpipe_aliases("s1_isCrossLine_1"),
    "out0_paddr": _mainpipe_aliases("io_toIfu_req_bits_info_0_icacheMeta_pAddr_addr"),
    "out0_pbmt": _mainpipe_aliases("io_toIfu_req_bits_info_0_icacheMeta_itlbPbmt"),
    "out0_mmio": _mainpipe_aliases("io_toIfu_req_bits_info_0_icacheMeta_pmpMmio"),
    **{
        f"out{slot}_{key}": _mainpipe_aliases(f"io_toIfu_req_bits_info_{slot}_{signal}")
        for slot in range(2)
        for key, signal in (
            ("data", "data"), ("size", "size"), ("cfi_valid", "takenCfiOffset_valid"),
            ("cfi_offset", "takenCfiOffset_bits"), ("exception", "icacheMeta_exception_value"),
        )
    },
    **{
        f"corrupt{slot}_{port}": _mainpipe_aliases(f"io_toIfu_corrupt_{slot}_{port}")
        for slot in range(2) for port in range(2)
    },
    **{
        f"miss_slot{slot}_{key}": _mainpipe_aliases(f"toMissArbiter.io_in_{slot}_{key}")
        for slot in range(4) for key in ("valid", "ready")
    },
}


def sample_mainpipe_cycle(cycle, env):
    values = {
        name: read_dut_signal(env, aliases, required=True, wide=name in ("out0_data", "out1_data"))
        for name, aliases in _MAINPIPE_SIGNALS.items()
    }
    return {"cycle": int(cycle), **{name: int(value) for name, value in values.items()}}


# Prefetch enable and MissUnit observations. Capture at the pre-drive boundary.
_PFEN_PROBES = {
    **{key: _prefetchpipe_aliases(signal) for key, signal in (
        ("s1_done", "s1_fire"), ("s1_pc", "s1_req_0_startVAddr_addr"),
        ("s1_source", "s1_req_0_source_value"), ("s1_ptag", "s1_pTag"),
        ("s1_exception", "io_wayLookupWrite_bits_exceptionEntry_itlbException_value"),
        ("s1_mmio", "s1_isMmio"), ("itlb_req", "io_itlb_req_valid"),
        ("itlb_addr", "io_itlb_req_bits_vaddr"),
        ("s1_req1_pc", "s1_req_1_startVAddr_addr"),
        ("s1_req1_source", "s1_req_1_source_value"),
        ("s1_req1_mask", "s1_reqMetaInfo_1_0_waymask"),
    )},
}
_ICACHE_ROOT = "Frontend_top.Frontend.inner_icache."


def _icache_probe(env, signal, *, wide=False):
    path = _ICACHE_ROOT + signal
    return read_dut_signal(env, (path, f"TOP.{path}"), required=True, wide=wide)


_PFEN_MISS_FIELDS = {
    "dedup": "fetchHit",
    "beat_counter": "readBeatCnt",
    "last_beat": "lastFireNext",
    "d_source": "idNext",
    "response": "io_resp_valid",
    "response_block": "io_resp_bits_blkPAddr",
    "response_set": "io_resp_bits_vSetIdx",
    "response_way": "io_resp_bits_waymask",
    "response_corrupt": "io_resp_bits_corrupt",
    "response_denied": "io_resp_bits_denied",
    "meta_write": "io_metaWrite_req_valid",
    "meta_tag": "io_metaWrite_req_bits_entry_meta_phyTag",
    "meta_set": "io_metaWrite_req_bits_vSetIdx",
    "meta_way": "io_metaWrite_req_bits_waymask",
    "data_write": "io_dataWrite_req_valid",
    "data_set": "io_dataWrite_req_bits_vSetIdx",
    "data_way": "io_dataWrite_req_bits_waymask",
}


def sample_pfen_cycle(cycle, env, *, line, miss_unit):
    if env.clock_reset.reset.value:
        return None
    pf = sample_prefetchpipe_flow(cycle, env)
    pf.update(_read_signals(env, _PFEN_PROBES))
    sample = {"cycle": int(cycle), "pf": pf, "main": sample_mainpipe_cycle(cycle, env)}
    if miss_unit:
        miss = {key: _icache_probe(env, "missUnit." + name) for key, name in _PFEN_MISS_FIELDS.items()}
        # Read only the data beats of the selected response.
        if miss["response"] and miss["response_block"] == line >> 6:
            miss["data"] = tuple(
                _icache_probe(env, f"missUnit.io_dataWrite_req_bits_entries_{bank}_data", wide=True)
                for bank in range(8)
            )
        owners = {}
        # DefaultConfig has four Fetch and ten Prefetch MSHRs.
        for index in range(14):
            prefix = f"missUnit.allMshr_{index}."
            if _icache_probe(env, prefix + "valid") and _icache_probe(env, prefix + "blkPAddr") == line >> 6:
                owners[index] = tuple(
                    _icache_probe(env, prefix + name) for name in ("issue", "vSetIdx", "way", "io_finish")
                )
        sample["miss"] = miss
        sample["owners"] = owners
    return sample


def make_pfen_init_config(env, pc, *, seed, latency, enabled, lead_lines=1):
    line = pc & -LINE_BYTES
    # Use legal C.LI instructions with distinguishable halfwords for data checking.
    data = b"".join((0x4281 | ((i % 32) << 2)).to_bytes(2, "little") for i in range(32))
    image = ProgramImage(data * (64 + lead_lines), line - lead_lines * LINE_BYTES)
    return make_program_init_config(
        env.config,
        reset_vector=PARK_PC,
        images=(image, ProgramImage(build_idle_loop_program(), PARK_PC)),
        icache_parameters={
            "hit_latency": latency, "miss_latency": latency, "miss_rate": 1.0,
            "seed": seed, "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(enabled),),
    )


def pfen_matching(samples, stage, predicate):
    return [s for s in samples if s is not None and predicate(s[stage])]


def pfen_wait(case, samples, predicate, label, *, max_cycles=512):
    def matching():
        return next((sample for sample in samples if sample is not None and predicate(sample)), None)

    case.wait_until(samples, lambda _: matching() is not None, max_cycles=max_cycles, label=label)
    return matching()


def pfen_queries(samples, pc, source):
    return pfen_matching(samples, "pf", lambda p: (
        p["ftq_valid"] and p["ftq_ready"] and p["req0_addr"] << 1 == pc and p["req0_source"] == source
    ))


def pfen_check_query(case, samples, pc, source, mask, *, start, request=None):
    candidates = [s for s in pfen_queries(samples, pc, source) if s["cycle"] >= start]
    if request is None:
        assert candidates, {"pc": hex(pc), "source": source, "start": start}
        request = candidates[0]
    cycle = request["cycle"]
    p = request["pf"]
    vset = (pc >> 6) & 0xFF
    assert p["two_prefetch"] == p["req0_cross_line"] == 0, p
    assert p["meta_valid"] and p["meta_ready"] and p["meta_set0"] == vset and not p["meta_double"], p
    assert p["itlb_req"] and p["itlb_addr"] == pc, p
    identity = ftq_id(p, "req0")
    done = pfen_wait(
        case, samples, lambda s: s["cycle"] > cycle and s["pf"]["s1_done"]
        and s["pf"]["s1_pc"] << 1 == pc and s["pf"]["s1_source"] == source
        and (source == 1 or ftq_id(s["pf"], "s1") == identity),
        f"query completion for {pc:#x}",
    )
    end = done["cycle"]
    pf = done["pf"]
    assert pf["s1_ptag"] == pc >> 12 and pf["meta_mask0"] == mask, pf
    assert not (pf["s1_exception"] or pf["itlb_pbmt"] or pf["s1_mmio"]), pf
    assert not (p["pf_enable"] or pf["s1_to_s2"]), pf
    window = [s["pf"] for s in samples if s is not None and cycle < s["cycle"] <= end]
    assert not any(s["s1_flush"] or s["flush"] or s["s2_valid"] for s in window)
    writes = [s for s in window if s["way_valid"] and s["way_ready"]]
    if source == 0:
        assert len(writes) == 1, writes
        way = writes[0]
        assert ftq_id(way, "way") == identity and not way["block1_valid"], way
        assert (way["way_set0"], way["way_mask0"], way["way_ptag"]) == (vset, mask, pc >> 12), way
        assert not (way["way_exception"] or way["way_pbmt"] or way["way_mmio"]), way
    else:
        assert not any(s["s1_pc"] << 1 == pc and s["s1_source"] == source for s in writes)
    return cycle, end, identity


def pfen_target_records(case, pc, kind):
    line = pc & -LINE_BYTES
    return [r for r in getattr(case.env.icache_agent, kind) if r["address"] == line]


def pfen_no_prefetch_miss(samples, pc, start, end):
    line = pc >> 6
    assert not any(
        start <= s["cycle"] <= end and s["pf"]["miss_valid"] and s["pf"]["miss_ready"]
        and s["pf"]["miss_block"] == line
        for s in samples if s is not None
    )


def pfen_check_fetch(case, samples, pc, data, mask, *, start):
    req = pfen_wait(case, samples, lambda s: s["cycle"] >= start
                     and s["main"]["ftq_valid"] and s["main"]["ftq_ready"]
                     and s["main"]["req0_pc"] << 1 == pc, f"MainPipe acceptance for {pc:#x}")
    m = req["main"]
    req_cycle = req["cycle"]
    identity = (m["req0_flag"], m["req0_value"])
    matching = [s for s in pfen_queries(samples, pc, 0)
                if start <= s["cycle"] < req_cycle and ftq_id(s["pf"], "req0") == identity]
    assert len(matching) == 1, (identity, matching)
    pfen_check_query(case, samples, pc, 0, mask, start=start, request=matching[0])
    assert m["way_valid"] and m["way_ready"] and m["data_read_valid"] and m["data_read_ready"], m
    assert not (m["real_two"] or m["way_real_two"] or m["data1_valid"]), m
    vset = (pc >> 6) & 0xFF
    assert (m["way0_set0"], m["way0_mask0"], m["way0_ptag"]) == (vset, mask, pc >> 12), m
    assert (m["data0_set0"], m["data0_mask0"], m["data0_bank1"]) == (vset, mask, 0), m
    delivery = pfen_wait(case, samples, lambda s: s["cycle"] > req_cycle
                          and s["main"]["toifu_valid"] and s["main"]["toifu_ready"]
                          and s["main"]["toifu_req0_pc"] << 1 == pc
                          and (s["main"]["toifu_req0_flag"], s["main"]["toifu_req0_value"]) == identity, f"IFU delivery for {pc:#x}")
    out = delivery["main"]
    end_pc = (pc & -32) + 2 * m["req0_end"]
    size = (end_pc - pc) // 2 + 1
    assert 0 < size <= 32 and (end_pc & -LINE_BYTES) == (pc & -LINE_BYTES), m
    assert out["s1_fire"] and not out["s1_flush"] and (out["s1_req0_flag"], out["s1_req0_value"]) == identity, out
    assert out["out0_size"] == size and out["first_range"] == out["total_range"] == (1 << size) - 1, out
    assert not (out["toifu_req1_valid"] or out["out0_cross_line"] or out["out0_exception"]
                or out["out0_mmio"] or out["out0_pbmt"]), out
    assert out["out0_paddr"] << 1 == pc, out
    offset = pc % LINE_BYTES
    observed = out["out0_data"].to_bytes(2 * LINE_BYTES, "little")[offset:offset + 2 * size]
    assert observed == data[offset:offset + 2 * size], (pc, observed.hex())
    case.env.step(3)
    following = [s for s in samples if s is not None and s["cycle"] >= req_cycle]
    corrupt = next(s for s in following if s["cycle"] == delivery["cycle"] + 1)["main"]
    assert not corrupt["corrupt0_0"], corrupt
    deliveries = [s for s in following if s["main"]["toifu_valid"] and s["main"]["toifu_ready"]
                  and (s["main"]["toifu_req0_flag"], s["main"]["toifu_req0_value"]) == identity and s["main"]["toifu_req0_pc"] << 1 == pc]
    assert len(deliveries) == 1, deliveries
    assert all(not s["pf"]["pf_enable"] for s in following)
    pfen_no_prefetch_miss(samples, pc, start, following[-1]["cycle"])
    misses = [s for s in following if s["main"]["miss_valid"] and s["main"]["miss_ready"]
              and (s["main"]["miss_block"], s["main"]["miss_set"]) == (pc >> 6, vset)]
    assert len(misses) == int(not mask), misses
    return {"ftq": identity, "query": matching[0]["cycle"], "accept": req_cycle,
            "delivery": delivery["cycle"], "misses": [s["cycle"] for s in misses]}, misses


def _pfen_grants(samples, pc, source, start):
    rows = []
    previous = 0
    for sample in samples:
        if sample is None:
            continue
        miss = sample["miss"]
        counter = miss["beat_counter"]
        if counter != previous and sample["cycle"] > start and miss["d_source"] == source:
            # Beat counter transitions and lastFireNext prove the rising edge
            # consumed the previous drive. Source alone can be stale.
            assert counter in (0, 1) and miss["last_beat"] == previous, miss
            assert source in sample["owners"] and sample["owners"][source][:2] == (1, (pc >> 6) & 0xFF)
            rows.append((sample["cycle"], previous))
        previous = counter
    return rows


def pfen_check_refill(case, samples, pc, data, acquire, *, start):
    env = case.env
    source = acquire["source"]
    vset = (pc >> 6) & 0xFF
    response = pfen_wait(
        case, samples,
        lambda s: s["cycle"] > acquire["cycle"] and s["miss"]["response"]
        and s["miss"]["response_block"] == pc >> 6 and s["miss"]["d_source"] == source,
        "target MissUnit response and SRAM write",
    )
    miss = response["miss"]
    cycle = response["cycle"]
    assert miss["last_beat"] and miss["response_set"] == vset, miss
    assert not (miss["response_denied"] or miss["response_corrupt"]), miss
    issue, owner_set, way, finish = response["owners"][source]
    assert (issue, owner_set, finish) == (1, vset, 1)
    assert miss["meta_write"] and miss["data_write"], miss
    assert (miss["meta_tag"], miss["meta_set"], miss["meta_way"]) == (pc >> 12, vset, 1 << way), miss
    assert (miss["data_set"], miss["data_way"], miss["response_way"]) == (vset, 1 << way, 1 << way), miss
    assert b"".join(word.to_bytes(8, "little") for word in miss["data"]) == data, miss
    case.env.step(3)
    grants = _pfen_grants(samples, pc, source, acquire["cycle"])
    assert [beat for _, beat in grants] == [0, 1] and grants[-1][0] == cycle, grants
    beats = pfen_target_records(case, pc, "response_records")
    beats = [beat for beat in beats if beat["cycle"] >= acquire["cycle"]]
    assert [(r["beat_idx"], r["source"]) for r in beats] == [(index, source) for _, index in grants]
    assert all(r["cycle"] < at for r, (at, _) in zip(beats, grants)), (beats, grants)
    assert all(not (r["corrupt"] or r["denied"]) for r in beats)
    assert source not in next(s for s in samples if s is not None and s["cycle"] == cycle + 1)["owners"]
    assert [s["cycle"] for s in pfen_matching(samples, "miss", lambda m: (
        m["response"] and m["response_block"] == pc >> 6
    )) if s["cycle"] >= start] == [cycle]
    assert [r for r in pfen_target_records(case, pc, "request_records") if r["cycle"] >= start] == [acquire]
    assert env.icache_ecc_agent.resident_ways(pc) == (way,)
    assert env.icache_ecc_agent.read_resident_line(pc) == data
    generation = len([r for r in pfen_target_records(case, pc, "request_records")
                      if r["cycle"] <= acquire["cycle"]])
    return {"source": source, "mshr": source, "generation": generation, "block": pc >> 6,
            "set": vset, "a": acquire["cycle"], "beats": grants, "response": cycle, "write": cycle + 1, "way": way}


def pfen_wait_acquire(case, samples, pc, *, start):
    def records():
        return [r for r in pfen_target_records(case, pc, "request_records") if r["cycle"] >= start]

    case.wait_until(samples, lambda _: bool(records()), max_cycles=512, label=f"TileLink A for {pc:#x}")
    acquire, = records()
    return acquire
