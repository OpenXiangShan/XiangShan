"""ICache startup plans, observations, and runtime test helpers."""

from __future__ import annotations

from collections.abc import Iterable, Mapping, Sequence
from contextlib import contextmanager
from dataclasses import dataclass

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
from tests.py.icache.common.prefetchpipe import (
    LINE_BYTES,
    P03_TP_IDS,
    SameLinePairs,
    Sample,
    Transaction,
    check_same_line_pair,
    completed_same_line_pair,
    same_line_pair_start,
)
from tests.py.support.dut_support import read_dut_signal as _read_generic_dut_signal
from tests.py.support.instructions import encode_c_j, encode_jal_x0


# Signal lookup.


def read_dut_signal(
    env,
    names: Sequence[str] | str,
    *,
    default: int | None = None,
    required: bool = False,
) -> int | None:
    """Read the first available live pin in alias order."""
    return _read_generic_dut_signal(
        env,
        names,
        default=default,
        required=required,
    )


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


def prepare_cross_line_residency(env, pc: int, pattern: str) -> tuple[int, int]:
    """Populate H rows through the software prefetch port while executing the park loop."""
    # Wait for reset, the cache valid sweep and redirect processing to settle.
    env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=4096)
    env.step(8)
    first_line = pc & -LINE_BYTES
    masks = []
    # Bound demand traffic from the park loop while software requests compete
    # for the FTQ prefetch queue. Restore normal uptake before the redirect.
    env.backend_model.set_can_accept(0)
    try:
        env.step(32)
        for index, state in enumerate(pattern):
            line = first_line + index * LINE_BYTES
            if state == "H":
                drive_soft_prefetch(env, (line,))
                way = env.icache_ecc_agent.wait_resident(line, max_cycles=1024)
                masks.append(1 << way)
            else:
                masks.append(0)
        env.step(8)
        assert tuple(masks) == resident_masks(env, pc, len(pattern))
    finally:
        env.backend_model.set_can_accept(1)
    assert not any(
        pending.addr in (first_line, first_line + LINE_BYTES)
        for pending in env.icache_agent.pending
    ), {"pattern": pattern, "pc": hex(pc), "agent_stats": env.icache_agent.get_stats()}
    return tuple(masks)


# Program layouts.

CACHEABLE_BASE = 0x80040000
PARK_PC = 0x80042000
NOP = 0x00000013
CNOP = 0x0001


def build_nop_program(words: int = 256) -> bytes:
    return NOP.to_bytes(4, "little") * int(words)


def build_idle_loop_program() -> bytes:
    return encode_jal_x0(0).to_bytes(4, "little") + build_nop_program(255)


def build_cross_line_probe_program() -> bytes:
    payload = bytearray(CNOP.to_bytes(2, "little") * 128)
    # A 32-bit NOP at byte 62 makes the fetch at +0x20 span two cachelines.
    payload[62:66] = NOP.to_bytes(4, "little")
    return bytes(payload)


@dataclass(frozen=True)
class SameLineLoop:
    """A loop with three short taken blocks per line to exercise both pair phases."""

    base: int
    offsets: tuple[int, int] = (8, 32)
    ends: tuple[int, int] = (20, 44)
    lines: int = 12

    def __post_init__(self) -> None:
        start0, start1 = self.offsets
        end0, end1 = self.ends
        assert self.base % LINE_BYTES == 0 and 2 <= self.lines <= 16
        assert self.base % 4096 + self.lines * LINE_BYTES <= 4096
        assert all(offset % 2 == 0 for offset in (*self.offsets, *self.ends))
        assert 0 <= start0 <= end0 < start1 - 2 and start1 <= end1 <= 58

    def blocks(self) -> tuple[tuple[int, int], ...]:
        return tuple(
            (line + start, line + end)
            for line in range(self.base, self.base + self.lines * LINE_BYTES, LINE_BYTES)
            for start, end in zip((*self.offsets, 62), (*self.ends, 62))
        )

    def pairs(self, *, exclude_last_line: bool = False) -> SameLinePairs:
        blocks = self.blocks()
        if exclude_last_line:
            blocks = blocks[:-3]
        return {
            (pc0, pc1): (end0, end1)
            for (pc0, end0), (pc1, end1) in zip(blocks, blocks[1:])
            if pc0 // LINE_BYTES == pc1 // LINE_BYTES
        }

    @property
    def last_line(self) -> int:
        return self.base + (self.lines - 1) * LINE_BYTES

    def image(self) -> ProgramImage:
        payload = bytearray(CNOP.to_bytes(2, "little") * (self.lines * LINE_BYTES // 2))
        blocks = self.blocks()
        for index, (_, end) in enumerate(blocks):
            target = blocks[(index + 1) % len(blocks)][0]
            offset = end - self.base
            payload[offset : offset + 2] = encode_c_j(target - end).to_bytes(2, "little")
        return ProgramImage(bytes(payload), self.base)


def same_line_init_config(env_config: EnvConfig, loop: SameLineLoop, seed: int) -> FrontendInitConfig:
    return make_program_init_config(
        env_config,
        reset_vector=loop.base + loop.offsets[0],
        images=(loop.image(), ProgramImage(build_idle_loop_program(), PARK_PC)),
        icache_parameters={
            "hit_latency": 8,
            "miss_latency": 8,
            "miss_rate": 1.0,
            "seed": seed,
            "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
    )


def trained_same_line_loop(env, loop: SameLineLoop, samples: Sequence[Sample]) -> bool:
    # A warm, unstalled PrefetchPipe may keep pace with the BPU one block at
    # a time. Check the predictions before building a backlog for the pair.
    expected_ends = dict(loop.blocks())
    observed_ends = {
        sample["req0_addr"] << 1: ((sample["req0_addr"] << 1) & -32) + 2 * sample["end_position"]
        for sample in samples[-64:]
        if sample["ftq_valid"] and sample["ftq_ready"] and sample["pf_enable"]
        and sample["req0_source"] == 0 and not sample["req0_cross_line"] and "end_position" in sample
    }
    return (
        expected_ends.items() <= observed_ends.items()
        and not env.icache_agent.pending
        and all(resident_masks(env, loop.base, loop.lines))
    )


@contextmanager
def queue_same_line_predictions(env, *, cycles: int = 96):
    """Build FDIP lookahead through ordinary backend backpressure."""
    original_can_accept = env.backend_model.get_stats()["can_accept"]
    env.backend_model.set_can_accept(0)
    try:
        env.step(cycles)
        yield
    finally:
        env.backend_model.set_can_accept(original_can_accept)


def prepare_same_line_pattern(
    env, loop: SameLineLoop, *, pattern: str, seed: int, miss_latency: int,
) -> tuple[int, ...]:
    if pattern == "HH":
        # A delayed fetch of the last line lets the BPU accumulate predictions
        # for the resident target blocks while the cache waits for that line.
        env.backend_model.inject_redirect(PARK_PC, "prefetchpipe-p03-park", delay_cycles=0)
        env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)
        with env.component_fence_i(reason="prefetchpipe-p03-prepare-warm-lines"):
            env.step(1)
        env.step(4)
        env.icache_ecc_agent.wait_resident(PARK_PC, max_cycles=1024)
        with queue_same_line_predictions(env, cycles=32):
            for line in range(loop.base, loop.last_line, LINE_BYTES):
                drive_soft_prefetch(env, (line,))
                env.icache_ecc_agent.wait_resident(line, max_cycles=1024)
            env.step(8)
        masks = resident_masks(env, loop.base, loop.lines)
        assert all(masks[:-1]) and not masks[-1], {"pattern": pattern, "waymasks": masks}
        env.icache_agent.configure(
            hit_latency=8, miss_latency=miss_latency, miss_rate=1.0, seed=seed, back_to_back_rate=0.0,
        )
        env.backend_model.inject_redirect(loop.last_line + loop.offsets[0], "prefetchpipe-p03-gate", delay_cycles=0)
        return masks

    with queue_same_line_predictions(env):
        assert not env.icache_agent.pending
        env.icache_agent.configure(
            hit_latency=8, miss_latency=miss_latency, miss_rate=1.0, seed=seed, back_to_back_rate=0.0,
        )
        # Preserve trained predictions and fence before the target acceptance.
        with env.component_fence_i(reason="prefetchpipe-p03-cold"):
            env.step(1)
        env.step(2)
        masks = resident_masks(env, loop.base, loop.lines)
        assert not any(masks), {"pattern": pattern, "waymasks": masks}
    return masks


def same_line_transaction(
    samples: Sequence[Sample], pairs: SameLinePairs, *, first_sample: int,
) -> Transaction | None:
    index = same_line_pair_start(samples, pairs, start=first_sample)
    if index is None:
        return None
    return completed_same_line_pair(samples, index)


def check_same_line_run(
    env, samples: Sequence[Sample], *, first_sample: int, loop: SameLineLoop,
    pairs: SameLinePairs, masks: tuple[int, ...], pattern: str,
) -> dict:
    transaction = same_line_transaction(samples, pairs, first_sample=first_sample)
    assert transaction is not None
    request, _, _ = transaction
    pcs = request["req0_addr"] << 1, request["req1_addr"] << 1
    line = pcs[0] & -LINE_BYTES
    evidence = check_same_line_pair(
        transaction, ends=pairs[pcs], mask=masks[(line - loop.base) // LINE_BYTES], tp_id=P03_TP_IDS[pattern],
    )
    if pattern == "MM":
        stats = env.icache_agent.get_stats()
        assert not any(
            loop.base <= beat["address"] < loop.base + loop.lines * LINE_BYTES
            and samples[0]["cycle"] <= beat["cycle"] <= evidence["complete_cycle"]
            for beat in stats["response_records"]
        ), {"reason": "refill before completion of the cold pair", **evidence}
        assert not any(
            request["address"] == line and samples[0]["cycle"] <= request["cycle"] < evidence["accept_cycle"]
            for request in stats["request_records"]
        ), {"reason": "older target refill request at SameLine acceptance", **evidence}
    return evidence


# Startup steps and declarative initialization plans.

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


def single_block_init_config(
    env_config: EnvConfig,
    *,
    pc: int,
    seed: int,
    miss_latency: int,
    hit_latency: int = 8,
    cross_line: bool = False,
) -> FrontendInitConfig:
    line = pc & -LINE_BYTES
    if cross_line:
        images = (
            ProgramImage(build_idle_loop_program(), PARK_PC),
            ProgramImage(build_cross_line_probe_program(), line),
        )
    else:
        images = (ProgramImage(build_idle_loop_program(), pc),)
    return make_program_init_config(
        env_config,
        reset_vector=PARK_PC if cross_line else pc,
        images=images,
        icache_parameters={
            "hit_latency": hit_latency,
            "miss_latency": miss_latency,
            "miss_rate": 1.0,
            "seed": seed,
            "back_to_back_rate": 0.0,
        },
        before_release=(SetIcachePrefetch(True),),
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
