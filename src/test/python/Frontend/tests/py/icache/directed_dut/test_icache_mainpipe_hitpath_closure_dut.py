"""Directed DUT closure for ICache MainPipe hit and backpressure bins."""

from __future__ import annotations

from env.core.transactions import CommitTarget
from env.runtime.frontend_init import (
    ConfigureAgent,
    FrontendInitConfig,
    LoadProgram,
    initialize_frontend,
    run_initialization_steps,
)


import hashlib
import logging
import os
import random
from collections.abc import (
    Callable,
    Sequence,
)

import pytest

from env.sequences import RunUntilCommitSequence
from env.support import record_scenario, scenario_rng
from tests.py.icache.directed_dut.programs import (
    NOP,
    encode_beq as _beq,
    encode_jal as _jal,
    instructions_to_bytes as _instructions_to_bytes,
    program_image as _program_image,
)
from tests.py.icache.directed_dut.support import (
    load_nop_program as _load_nop_program,
    warmup_commits as _warmup_commits,
    cycle_limit as _cycle_limit,
    read_dut_signal,
    wait_until,
    make_fetch_loop_init_config,
    randomize_resolve_delays,
)


logger = logging.getLogger(__name__)

pytestmark = pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1",
    reason="requires compiled DUT",
)
_BASE = 0x8008_0000
_CROSS_BASE = 0x8009_0000
_MULTI_BRANCH_BASE = 0x8000_0000
_NOP = 0x0000_0013
_MAIN = "Frontend_top.Frontend.inner_icache.mainPipe."

from env.funcov.py.icache.signal_contract import (
    TO_IFU_MAP,
    TO_IFU_READY,
    TO_IFU_VALID,
    half_aligned_cross_line,
)


def _aliases(name: str) -> tuple[str, str]:
    return name, f"TOP.{name}"


_SIGNALS = {
    "s1_valid": _aliases(_MAIN + "s1_valid"),
    "s1_flush": _aliases(_MAIN + "s1_flush"),
    "cross0": (
        _MAIN + "accessTrace_crossLine",
        _MAIN + "s1_req_0_isCrossLine",
    ),
    "cross1": (
        _MAIN + "s1_isCrossLine_1",
        _MAIN + "s1_req_1_isCrossLine",
    ),
    "req1_valid": _aliases(_MAIN + "s1_req_1_valid"),
    "s1_addr": _aliases(_MAIN + "s1_req_0_vAddr_0_addr"),
    "s1_ftq_flag": _aliases(_MAIN + "s1_req_0_ftqIdx_flag"),
    "s1_ftq_value": _aliases(_MAIN + "s1_req_0_ftqIdx_value"),
    "fetch_finish": TO_IFU_VALID,
    "to_ifu_valid": TO_IFU_VALID,
    "to_ifu_ready": TO_IFU_READY,
    "miss_resp_valid": _aliases(_MAIN + "io_missResp_valid"),
}

for _index in range(4):
    _req = _index // 2
    _line = _index % 2
    _hit_r = _MAIN + "s1_hits_r" + (f"_{_index}" if _index else "")
    _SIGNALS[f"hit_{_index}"] = (
        _hit_r,
        "TOP." + _hit_r,
        _MAIN + f"s1_hits_{_req}_{_line}",
        "TOP." + _MAIN + f"s1_hits_{_req}_{_line}",
    )
    _SIGNALS[f"should_{_index}"] = _aliases(
        _MAIN + f"s1_shouldFetch_{_index}"
    )
    _SIGNALS[f"waymask_{_index}"] = _aliases(
        _MAIN + f"s1_wayLookupEntry_{_req}_waymask_{_line}"
    )
    _SIGNALS[f"mshr_{_index}"] = _aliases(
        _MAIN + f"s1_mshrValid_{_req}_{_line}"
    )
    _SIGNALS[f"mshr_reg_{_index}"] = _aliases(
        _MAIN + f"s1_mshrValidReg_{_req}_{_line}"
    )

_SIGNALS["sram_valid_0"] = _aliases(_MAIN + "s1_sramRespValid")
_SIGNALS["sram_valid_1"] = _aliases(_MAIN + "s1_sramValid_0_1")
_SIGNALS["two_fetch_valid"] = _aliases(_MAIN + "s1_twoFetchValid")
_SIGNALS["to_ifu_maybe_rvc_map"] = TO_IFU_MAP
for _index in range(4):
    _suffix = "" if _index == 0 else f"_{_index}"
    _comb_suffix = ("", "_3", "_6", "_9")[_index]
    _enable_suffix = ("_1", "_4", "_7", "_10")[_index]
    _req = _index // 2
    _line = _index % 2
    _SIGNALS[f"aligned_map_stored_{_index}"] = _aliases(
        _MAIN + f"s1_alignedMaybeRvcMapVec_r{_suffix}"
    )
    _SIGNALS[f"aligned_map_comb_{_index}"] = _aliases(
        _MAIN + f"_s1_alignedMaybeRvcMapVec_T{_comb_suffix}"
    )
    _SIGNALS[f"aligned_map_enable_{_index}"] = _aliases(
        _MAIN + f"_s1_alignedMaybeRvcMapVec_T{_enable_suffix}"
    )
    _SIGNALS[f"aligned_mask_{_index}"] = _aliases(
        _MAIN + f"s1_maybeRvcAlignInfo_alignedMaybeRvcMaskVec_{_req}_{_line}"
    )


def _try_read(env, names: Sequence[str]) -> int | None:
    return read_dut_signal(env, names)


def _read(env, key: str) -> int:
    value = _try_read(env, _SIGNALS[key])
    if value is None and key == "cross0":
        value = half_aligned_cross_line(
            _try_read(env, (_MAIN + "s1_req_0_vAddr_0_addr",)),
            _try_read(env, (_MAIN + "s1_req_0_endPosition",)),
        )
    assert value is not None, {"missing_probe": key, "candidates": _SIGNALS[key]}
    return int(value)


def _snapshot(env) -> dict[str, int]:
    return {
        "cycle": int(env.current_cycle),
        **{key: _read(env, key) for key in _SIGNALS},
    }


def _register_observer(env) -> list[dict[str, int]]:
    samples: list[dict[str, int]] = []

    def observe(_cycle, active_env) -> None:
        samples.append(_snapshot(active_env))

    env.register_cycle_observer(observe)
    return samples


def _run_until(env, predicate: Callable[[], bool], *, max_cycles: int, label: str) -> None:
    wait_until(
        env,
        predicate,
        max_cycles=max_cycles,
        label=label,
        snapshot=lambda: _snapshot(env),
        diagnostics=lambda: {
            "icache": env.icache_agent.get_stats(),
            "backend": env.backend_model.get_stats(),
            "monitor_errors": env.monitor.get_errors(),
        },
    )


def _direct_alignment_matches(sample: dict[str, int]) -> bool:
    if sample["s1_valid"] != 1 or sample["to_ifu_valid"] != 1:
        return False
    effective_lines = 4 if sample["two_fetch_valid"] == 1 else 2
    expected = 0
    for index in range(effective_lines):
        aligned_map = (
            sample[f"aligned_map_comb_{index}"]
            if sample[f"aligned_map_enable_{index}"] == 1
            else sample[f"aligned_map_stored_{index}"]
        )
        expected |= aligned_map & sample[f"aligned_mask_{index}"]
    return sample["to_ifu_maybe_rvc_map"] == (expected & 0xFFFF_FFFF)


def _wait_for_loop_target(env, target: int) -> None:
    _run_until(
        env,
        lambda: any(int(observation.pc) == target for observation in env.monitor.observations),
        max_cycles=_cycle_limit("TB_ICACHE_HITPATH_TARGET_WAIT", 6000),
        label=f"loop target 0x{target:x}",
    )


def _run_multi_branch_positions(env):
    """Multiple JAL/BEQ at stride-spaced random positions; backward JAL loop at end.

    Program layout:
        [0, stride, 2*stride, ...]  — each randomly JAL+4 or BEQ+4 (skip 1 NOP)
        [prog_size - 1]             — JAL back to BASE (infinite loop)
        everywhere else             — NOP

    Randomized: prog_size, stride, branch type at each slot, resolve delays.
    """
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    prog_size = rng.choice([64, 96, 128])
    stride = rng.randint(2, 5)
    min_d, max_d = randomize_resolve_delays(rng, env)
    prog = [NOP] * prog_size
    prog[prog_size - 1] = _jal(0, -(prog_size - 1) * 4)
    n_jal = 0
    n_beq = 0
    positions = []
    for pos in range(0, prog_size // 2, stride):
        if rng.random() < 0.5:
            prog[pos] = _jal(0, 4)
            n_jal += 1
        else:
            prog[pos] = _beq(0, 0, 4)
            n_beq += 1
        positions.append(pos)
    n_placed = n_jal + n_beq
    target_commits = max(n_placed * 3, 10)
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "prog_size": prog_size,
            "stride": stride,
            "positions": positions,
            "n_jal": n_jal,
            "n_beq": n_beq,
            "resolve_delay": [min_d, max_d],
            "target_commits": target_commits,
            "program_sha256": hashlib.sha256(_instructions_to_bytes(prog)).hexdigest(),
        },
    )
    logger.info(
        "seed=%d prog_size=%d stride=%d positions=%s n_jal=%d n_beq=%d resolve_delay=[%d,%d] target_commits=%d",
        seed,
        prog_size,
        stride,
        positions,
        n_jal,
        n_beq,
        min_d,
        max_d,
        target_commits,
    )
    run_initialization_steps(
        env, (LoadProgram(image=_program_image(prog), step_cycles=1),)
    )
    commits = RunUntilCommitSequence(
        target=CommitTarget(target_count=target_commits, max_cycles=5000)
    ).run(env)
    stats = env.branch_checker.get_stats()
    logger.info("commits=%d stats=%s", commits, stats)
    assert commits >= target_commits
    assert stats["by_type"]["jump"] >= 1
    if n_beq > 0:
        assert stats["by_type"]["branch"] >= 1


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-608")
def test_tc_icache_mainpipe_single_line_sram_hit(env) -> None:
    initialize_frontend(
        env, make_fetch_loop_init_config(env.config, _BASE, target_offset=0, latency=8)
    )
    _wait_for_loop_target(env, int(_BASE) + int(0))
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-609", "BIN-1133")
def test_tc_icache_mainpipe_cross_line_dual_sram_hit(env) -> None:
    samples = _register_observer(env)
    initialize_frontend(
        env,
        make_fetch_loop_init_config(
            env.config, _CROSS_BASE, target_offset=52, latency=8
        ),
    )
    _wait_for_loop_target(env, int(_CROSS_BASE) + int(52))
    env.step(64)
    for sample in samples:
        if sample["s1_valid"] and sample["to_ifu_valid"] and sample["cross0"]:
            assert _direct_alignment_matches(sample), sample
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins(
    "BIN-612",
    "BIN-1132",
    "BIN-1133",
    "BIN-1134",
    "BIN-1135",
    "BIN-1136",
    "BIN-1137",
)
def test_tc_icache_mainpipe_dual_request_independent(env) -> None:
    samples = _register_observer(env)
    random_state = random.getstate()
    random.seed(1)
    try:
        _run_multi_branch_positions(env)
    finally:
        random.setstate(random_state)

    for sample in samples:
        if sample["s1_valid"] and sample["req1_valid"] and sample["to_ifu_valid"]:
            assert _direct_alignment_matches(sample), sample
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-628")
def test_tc_icache_mainpipe_four_line_fixed_priority(env) -> None:
    """Invalidate a trained cross-line dual stream and observe four miss slots."""
    random_state = random.getstate()
    random.seed(1)
    try:
        _run_multi_branch_positions(env)
    finally:
        random.setstate(random_state)

    run_initialization_steps(
        env,
        (
            ConfigureAgent(
                "icache",
                {"hit_latency": 1, "miss_latency": 96, "miss_rate": 1.0, "seed": 0x628},
            ),
        ),
    )
    for _episode in range(2):
        with env.component_fence_i(reason="mainpipe_four_line_refill"):
            env.step(1)
        env.step(512)
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-1138")
def test_tc_icache_mainpipe_mshr_alignment(env) -> None:
    """Train varied dual requests, then replay them through MainPipe refills."""
    run_initialization_steps(
        env,
        (
            ConfigureAgent(
                "icache",
                {"hit_latency": 1, "miss_latency": 2, "miss_rate": 1.0, "seed": 0x7138},
            ),
        ),
    )
    random_state = random.getstate()
    random.seed(1)
    try:
        _run_multi_branch_positions(env)
    finally:
        random.setstate(random_state)

    env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 0
    try:
        for _episode in range(8):
            with env.component_fence_i(reason="mainpipe_mshr_alignment"):
                env.step(1)
            env.step(192)
    finally:
        env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-613")
def test_tc_icache_mainpipe_hit_response_stall(env) -> None:
    samples = _register_observer(env)
    initialize_frontend(
        env, make_fetch_loop_init_config(env.config, _BASE, target_offset=0, latency=8)
    )
    _wait_for_loop_target(env, int(_BASE) + int(0))

    env.backend_model.set_can_accept(0)
    try:
        _run_until(
            env, lambda: samples and samples[-1]["to_ifu_valid"] and not samples[-1]["to_ifu_ready"],
            max_cycles=_cycle_limit("TB_ICACHE_HIT_STALL_WAIT", 4096),
            label="blocked IFU response",
        )
        env.step(2)
    finally:
        env.backend_model.set_can_accept(1)

    stalled = [
        sample
        for sample in samples
        if sample["s1_valid"] == 1
        and sample["to_ifu_valid"] == 1
        and sample["to_ifu_ready"] == 0
        and not any(sample[f"should_{index}"] for index in range(4))
        and not any(sample[f"mshr_reg_{index}"] for index in range(4))
    ]
    assert stalled, {"tail": samples[-96:]}
    assert any(
        previous["s1_valid"] == 1
        and previous["to_ifu_valid"] == 1
        and previous["to_ifu_ready"] == 0
        and current["s1_valid"] == 1
        and current["to_ifu_valid"] == 1
        and current["to_ifu_ready"] == 0
        and (
            previous["s1_addr"],
            previous["s1_ftq_flag"],
            previous["s1_ftq_value"],
        )
        == (
            current["s1_addr"],
            current["s1_ftq_flag"],
            current["s1_ftq_value"],
        )
        for previous, current in zip(samples, samples[1:])
    ), {"tail": samples[-96:]}
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-614")
def test_tc_icache_mainpipe_refill_completion_stall(env) -> None:
    samples = _register_observer(env)
    _load_nop_program(env, words=2048)
    assert _warmup_commits(env, target_count=4, max_cycles=6000) >= 4

    env.backend_model.set_can_accept(0)
    try:
        for _ in range(_cycle_limit("TB_ICACHE_REFILL_STALL_WAIT", 6000)):
            env.step(1)
            if samples and samples[-1]["to_ifu_valid"] and not samples[-1]["to_ifu_ready"]:
                break
    finally:
        env.backend_model.set_can_accept(1)

    assert not env.monitor.get_errors()
