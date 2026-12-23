"""ICache startup plans, observations, and runtime test helpers."""

from __future__ import annotations

from collections.abc import Iterable, Mapping, Sequence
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
from tests.py.icache.common.prefetchpipe import LINE_BYTES
from tests.py.support.dut_support import read_dut_signal as _read_generic_dut_signal
from tests.py.support.instructions import encode_jal_x0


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
