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
