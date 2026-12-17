"""Top-level stimulus closure for low-risk ICache PrefetchPipe bins.

Only existing frontend controls, memory/translation models, redirects,
predictor enables and soft-prefetch ports are driven. Internal signals are
sampled only to align public stimulus with the transaction stage under test.
"""

from __future__ import annotations

from env.runtime.frontend_init import (
    ArmTranslationScenario,
    ClearMonitor,
    ConfigureAgent,
    FrontendInitConfig,
    LoadProgram,
    PrepareTranslationScenario,
    SetBpCtrl,
    SetExpectedPc,
    WaitCycles,
    initialize_frontend,
    run_initialization_steps,
)


import os
from collections.abc import (
    Iterable,
)

import pytest

from env.funcov.py.icache.icache_prefetchpipe_funcov import (
    _PREFETCH_SIGNALS,
    _matching_s2_refill_ports,
)
from env.sequences import (
    TranslationScenario,
    TranslationPmpPmaEntry,
    RunUntilCommitSequence,
)
from env.support import (
    PmpPmaConfig,
    record_scenario,
    scenario_rng,
)
from tests.py.icache.directed_dut.support import (
    SetBackendCanAccept,
    SetIcachePrefetch,
    clear_soft_prefetch as _clear_soft_prefetch,
    completed_dual_transactions as _completed_dual_transactions,
    read_dut_signal,
    register_mainpipe_observer as _register_mainpipe_observer,
    restore_predictors as _restore_predictors,
    run_until as _run_until,
    s0_sampling_window as _s0_sampling_window,
    set_soft_prefetch as _set_soft_prefetch_common,
    trigger_bpu_s3_flush as _trigger_bpu_s3_flush,
    wait_until,
    make_bpu_s3_init_config,
    make_dual_refill_init_config,
    make_nop_init_config,
    make_overlap2_init_config,
    make_program_init_config,
    randomize_resolve_delays,
    load_nop_program,
)

import hashlib
import logging
from env.core.transactions import (
    CommitTarget,
)
from tests.py.icache.directed_dut.programs import (
    NOP,
    build_nop_program,
    encode_jal as _jal,
    encode_beq as _beq,
    encode_bne as _bne,
    instructions_to_bytes as _instructions_to_bytes,
    program_image as _program_image,
)


pytestmark = pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1",
    reason="requires compiled DUT",
)
_SOFT_BASE = 0x8004_0000


logger = logging.getLogger(__name__)


def _run_trained_refill(env) -> None:
    samples = _register_mainpipe_observer(env)
    initialize_frontend(env, make_dual_refill_init_config(env.config, seed=9508))
    assert _run_until(
        env,
        lambda: any(
            (
                item["pattern"] == "hit_hit"
                for item in _completed_dual_transactions(samples)
            )
        ),
        max_cycles=2000,
    ), {
        "reason": "trained loop never issued and delivered two resident blocks",
        "patterns": _completed_dual_transactions(samples)[-16:],
        "dual_valid_cycles": sum(
            (
                sample["s1_valid"] == 1 and sample["s1_req1_valid"] == 1
                for sample in samples
            )
        ),
        "dual_fire_cycles": sum(
            (
                sample["s1_fire"] == 1 and sample["s1_req1_valid"] == 1
                for sample in samples
            )
        ),
        "icache": env.icache_agent.get_stats(),
        "monitor_observations": len(env.monitor.observations),
        "branch_checker": env.branch_checker.get_stats(),
    }
    hit_hit = next(
        (
            item
            for item in reversed(_completed_dual_transactions(samples))
            if item["pattern"] == "hit_hit"
        )
    )
    assert hit_hit["req0_addr"] != hit_hit["req1_addr"]
    assert hit_hit["registered_exact"] is True
    split = len(samples)
    with env.component_fence_i(reason="prefetch_hit_to_miss"):
        env.step(1)
    assert _run_until(
        env,
        lambda: any(
            (
                item["pattern"] == "miss_miss" and item["registered_exact"]
                for item in _completed_dual_transactions(samples[split:])
            )
        ),
        max_cycles=2000,
    ), {
        "reason": "fence.i did not create a completed dual miss/refill transaction",
        "patterns": _completed_dual_transactions(samples[split:])[-16:],
        "icache": env.icache_agent.get_stats(),
    }
    miss_miss = next(
        (
            item
            for item in _completed_dual_transactions(samples[split:])
            if item["pattern"] == "miss_miss" and item["registered_exact"]
        )
    )
    assert int(miss_miss["fire_cycle"]) >= max(
        (cycle for cycle in miss_miss["registered_cycles"] if cycle is not None)
    )
    assert not env.monitor.get_errors()


def run_large_loop_multi_segment(env):
    """Large program (>=1000 instrs) split into N_SEG segments chained by JALs.

    Each segment has per-segment BEQ (always-taken) and BNE (always-not-taken)
    branches at randomized density, plus an end-of-segment JAL.  Segments 0..N-2
    end with a forward JAL to the next segment start; segment N-1 ends with a
    backward JAL to BASE, forming one large outer loop.

    Assertions:
      - commits >= target_commits (no deadlock)
      - no monitor errors
      - jump count >= N_SEG (each segment's JAL committed at least once)
      - branch count >= 1 if any BEQ/BNE was placed
    """
    scenario_label = "large-loop-multi-segment"
    base_seed, seed, rng = scenario_rng(scenario_label)
    prog_size = rng.choice([1024, 1280, 1536])
    N_SEG = rng.randint(3, 6)
    seg_len = prog_size // N_SEG
    min_d, max_d = randomize_resolve_delays(rng, env)
    n_beq_placed = 0
    n_bne_placed = 0
    prog = [NOP] * prog_size
    segment_parameters = []
    for i in range(N_SEG):
        seg_start = i * seg_len
        jal_pos = seg_start + seg_len - 1
        skip = rng.randint(1, 3)
        beq_density = rng.uniform(0.05, 0.15)
        bne_density = rng.uniform(0.05, 0.15)
        segment_parameters.append(
            {"skip": skip, "beq_density": beq_density, "bne_density": bne_density}
        )
        for s in range(seg_start, seg_start + seg_len - 1):
            pos_within_seg = s - seg_start
            effective_skip = min(skip, seg_len - 2 - pos_within_seg)
            if effective_skip < 1:
                pass
            elif rng.random() < beq_density:
                prog[s] = _beq(0, 0, effective_skip * 4)
                n_beq_placed += 1
            elif rng.random() < bne_density:
                prog[s] = _bne(0, 0, effective_skip * 4)
                n_bne_placed += 1
        if i < N_SEG - 1:
            prog[jal_pos] = _jal(0, ((i + 1) * seg_len - jal_pos) * 4)
        else:
            prog[jal_pos] = _jal(0, -jal_pos * 4)
    target_commits = prog_size // 3 + N_SEG
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "prog_size": prog_size,
            "segment_count": N_SEG,
            "segment_length": seg_len,
            "segments": segment_parameters,
            "n_beq": n_beq_placed,
            "n_bne": n_bne_placed,
            "resolve_delay": [min_d, max_d],
            "target_commits": target_commits,
            "program_sha256": hashlib.sha256(_instructions_to_bytes(prog)).hexdigest(),
        },
    )
    logger.info(
        "seed=%d prog_size=%d N_SEG=%d seg_len=%d n_beq=%d n_bne=%d resolve_delay=[%d,%d] target_commits=%d",
        seed,
        prog_size,
        N_SEG,
        seg_len,
        n_beq_placed,
        n_bne_placed,
        min_d,
        max_d,
        target_commits,
    )
    run_initialization_steps(
        env, (LoadProgram(image=_program_image(prog), step_cycles=1),)
    )
    commits = RunUntilCommitSequence(
        target=CommitTarget(target_count=target_commits, max_cycles=30000)
    ).run(env)
    stats = env.branch_checker.get_stats()
    logger.info("commits=%d stats=%s", commits, stats)
    assert commits >= target_commits
    assert not env.monitor.get_errors()
    assert stats["by_type"]["jump"] >= N_SEG
    if n_beq_placed > 0 or n_bne_placed > 0:
        assert stats["by_type"]["branch"] >= 1


def _signal(env, key: str) -> int | None:
    return read_dut_signal(env, _PREFETCH_SIGNALS[key])


def _internal_signal(env, *names: str) -> int | None:
    return read_dut_signal(env, names)


def _wait_icache_request(env, address: int, *, max_cycles: int = 4096) -> dict:
    line = int(address) & ~0x3F
    result = {}

    def request_seen() -> bool:
        nonlocal result
        matches = [
            record
            for record in env.icache_agent.get_stats()["request_records"]
            if int(record["address"]) == line
        ]
        if matches:
            result = matches[-1]
            return True
        return False

    wait_until(
        env,
        request_seen,
        max_cycles=max_cycles,
        label=f"ICache request for line 0x{line:x}",
        diagnostics=lambda: {"line": line},
    )
    return result


def _wait_refill_waymask(env, address: int, *, max_cycles: int = 4096) -> int:
    block = (int(address) & ~0x3F) >> 6
    result: int | None = None

    def refill_seen() -> bool:
        nonlocal result
        if _signal(env, "refill_valid") == 1 and _signal(env, "refill_paddr") == block:
            waymask = _signal(env, "refill_waymask")
            assert waymask is not None and int(waymask).bit_count() == 1
            result = int(waymask)
            return True
        return False

    wait_until(
        env,
        refill_seen,
        max_cycles=max_cycles,
        label=f"ICache refill block {block}",
        diagnostics=lambda: {"block": block},
    )
    assert result is not None
    return result


def _wait_checked_cfvec(env, *, min_slots: int = 32, max_cycles: int = 4096, allow_fault: bool = False) -> None:
    """Do not end a coverage test before the affected fetch reaches its checker."""
    for _ in range(max_cycles):
        assert not env.monitor.get_errors(), env.monitor.get_errors()[:4]
        stats = env.monitor.get_stats()
        oracle = env.translation_oracle.get_stats()
        assert not oracle["errors"], oracle["errors"][:4]
        if not allow_fault:
            assert stats["exception_mark_count"] == 0, stats
        if int(stats["slots_valid"]) >= min_slots:
            return
        env.step(1)
    raise AssertionError({"reason": "no checked cfVec completion", "monitor": env.monitor.get_stats()})


def _set_soft_prefetch(env, addresses: Iterable[int]) -> None:
    _set_soft_prefetch_common(env, addresses)


def _present_soft_prefetch(env, addresses: Iterable[int]) -> None:
    _set_soft_prefetch(env, addresses)
    env.step(1)
    _clear_soft_prefetch(env)


def _present_aligned_soft_prefetch(env, target: int) -> None:
    """Let one same-set request dequeue before presenting the directed tag."""
    _present_soft_prefetch(env, (int(target) + 0x4000,))
    env.step(1)
    _present_soft_prefetch(env, (int(target),))


@pytest.fixture
def prefetchpipe_env(env):
    try:
        yield env
    finally:
        _clear_soft_prefetch(env)
        env.csr_ctrl_if.io_csrCtrl_pfCtrl_l1I_pf_enable.value = 1
        env.backend_model.set_can_accept(1)
        _restore_predictors(env)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-656", "BIN-657", "BIN-663", "BIN-677")
def test_tc_icache_prefetchpipe_soft_arbitration(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    initialize_frontend(
        env,
        make_nop_init_config(
            env.config, _SOFT_BASE, latency=48, seed=0x6657, words=8192
        ),
    )
    # Data-bank SRAMs sweep 256 sets after reset.  Do not let a soft refill
    # install metadata before its data bank can accept the corresponding write.
    run_initialization_steps(env, (WaitCycles(300),), phase="sram_init_wait")

    for attempt in range(128):
        for _ in range(32):
            if _signal(env, "soft_pending") == 0 and _signal(
                env, "ftq_prefetch_valid"
            ) == 1:
                break
            env.step(1)
        offset = 0x100 + (attempt % 32) * 0x80
        _present_soft_prefetch(
            env,
            (_SOFT_BASE + offset, _SOFT_BASE + offset + 0x40),
        )
        env.step(2)

    # Include the first prefetched lines in actual instruction comparison.
    _wait_checked_cfvec(env, min_slots=256)
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-654")
def test_tc_icache_prefetchpipe_bpu_flush(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    initialize_frontend(env, make_bpu_s3_init_config(env.config))
    run_initialization_steps(
        env,
        (
            ConfigureAgent(
                "icache",
                {
                    "hit_latency": 1,
                    "miss_latency": 96,
                    "miss_rate": 1.0,
                    "seed": 0x6654,
                },
            ),
        ),
    )
    for _ in range(64):
        if _s0_sampling_window(env):
            break
        env.step(1)
    assert _s0_sampling_window(env), "MainPipe s0 did not reach a BPU trigger window"
    env.set_bp_ctrl_enable(
        ubtb_enable=0,
        abtb_enable=0,
        mbtb_enable=0,
        tage_enable=0,
        sc_enable=0,
        ittage_enable=0,
    )
    with env.component_fence_i(reason="prefetch_bpu_flush_match"):
        env.step(1)
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-653")
def test_tc_icache_prefetch_s0_redirect(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    initialize_frontend(env, make_bpu_s3_init_config(env.config))
    load_nop_program(env, words=8192, base_addr=_SOFT_BASE, step_cycles=0)
    run_initialization_steps(
        env,
        (
            ConfigureAgent(
                "icache",
                {
                    "hit_latency": 1,
                    "miss_latency": 64,
                    "miss_rate": 1.0,
                    "seed": 0x6653,
                },
            ),
        ),
    )

    for attempt in range(128):
        for _ in range(512):
            if (
                _signal(env, "from_valid") == 1
                and _signal(env, "from_soft") == 0
                and _signal(env, "s1_ready") == 1
                and _signal(env, "meta_ready") == 1
                and _signal(env, "global_flush") == 0
            ):
                break
            env.step(1)
        env.backend_model.inject_redirect(
            _SOFT_BASE + 0x1000 + attempt * 0x40,
            "ctrl_redirect",
            delay_cycles=0,
        )
        env.step(2)

    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-655")
def test_tc_icache_prefetch_soft_bpu(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    initialize_frontend(env, make_bpu_s3_init_config(env.config))
    load_nop_program(env, words=8192, base_addr=_SOFT_BASE, step_cycles=0)
    try:
        for attempt in range(64):
            _set_soft_prefetch(
                env,
                (_SOFT_BASE + 0x4000 + (attempt % 64) * 0x40,),
            )
            _trigger_bpu_s3_flush(env)
            env.step(40)
            _restore_predictors(env)
    finally:
        _clear_soft_prefetch(env)
        _restore_predictors(env)

    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-664")
def test_tc_icache_prefetchpipe_disabled(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    initialize_frontend(
        env,
        make_nop_init_config(
            env.config, _SOFT_BASE, latency=32, seed=0x6664, words=8192
        ),
    )
    run_initialization_steps(
        env, (SetIcachePrefetch(False),), phase="initial_controls"
    )
    for attempt in range(64):
        _present_soft_prefetch(
            env,
            (_SOFT_BASE + 0x100 + (attempt % 32) * 0x40,),
        )
        env.step(4)
    assert not env.monitor.get_errors()


def _translation_state(
    env,
    *,
    scenario_id: str,
    va: int,
    pa: int,
    latency: int,
    page_fault: bool = False,
    reset_entry: bool = False,
):
    if reset_entry:
        # Start with a virtual reset PC; a bare-mode PA boot followed by an
        # unbound redirect can retain an unrelated FTQ context at recovery.
        assert not env.monitor.get_errors(), env.monitor.get_errors()[:4]
        initialize_frontend(
            env,
            make_program_init_config(
                env.config, reset_vector=int(va), after_reset=(), bare_mode=False
            ),
        )
    scenario = TranslationScenario(
        scenario_id=scenario_id,
        va=int(va),
        pa=int(pa),
        payload=build_nop_program(1024),
        page_count=2,
        mode="sv39",
        ptw_response_latency=int(latency),
        s1_pf=1 if page_fault else 0,
        expected_path="fault" if page_fault else "cacheable",
        expected_result="page_fault" if page_fault else "miss_refill",
        # Sv39 executes in S mode.  A mapping alone does not grant PMP execute
        # permission; without this entry a supposed cacheable test only faults.
        pmp_entries=(TranslationPmpPmaEntry(
            "pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True),
            int(pa) & ~0x3FFF, size=0x4000,
        ),) if reset_entry else (),
        pma_entries=(TranslationPmpPmaEntry(
            "pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True),
            int(pa) & ~0x3FFF, size=0x4000,
        ),) if reset_entry else (),
    )
    return run_initialization_steps(
        env,
        (PrepareTranslationScenario(scenario, arm=False),),
        phase="translation_prepare",
    )[0].value


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-658", "BIN-678", "BIN-738", "BIN-740")
def test_tc_icache_prefetchpipe_itlb_control(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    pa0 = 0x8040_0F00
    va0 = 0x4020_0F00
    initialize_frontend(
        env, make_nop_init_config(env.config, pa0, latency=32, seed=0x6678, words=8192)
    )
    state = _translation_state(
        env,
        scenario_id="prefetchpipe-itlb-flush-retry-page-fault",
        va=va0,
        pa=pa0,
        latency=64,
        # BIN-738/740 explicitly require an exception entry.  Declare the
        # page fault instead of relying on speculative unmapped boot traffic.
        page_fault=True,
        reset_entry=True,
    )
    run_initialization_steps(
        env,
        (
            ClearMonitor(),
            SetExpectedPc(va0),
            ArmTranslationScenario(state, page_indexes=(0,)),
        ),
        phase="translation_activate",
    )
    for attempt in range(32):
        for _ in range(512):
            if _signal(env, "s1_valid") == 1 and _signal(
                env, "s1_wait_itlb"
            ) == 1:
                break
            env.step(1)
        env.backend_model.inject_redirect(
            va0,
            "ctrl_redirect",
            delay_cycles=0,
        )
        env.step(2)
    _wait_checked_cfvec(env, min_slots=1, allow_fault=True)
    assert env.translation_oracle.get_active()["fault_seen"]
    env.assert_translation_scenario()
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-679")
def test_tc_icache_prefetchpipe_meta_resend_backpressure(prefetchpipe_env) -> None:
    """Hold MetaArray behind fence.i while a translated retry completes."""
    env = prefetchpipe_env
    pa = 0x8046_0F00
    va = 0x4026_0F00
    initialize_frontend(
        env, make_nop_init_config(env.config, pa, latency=32, seed=0x6679, words=8192)
    )
    state = _translation_state(
        env,
        scenario_id="prefetchpipe-meta-resend-backpressure",
        va=va,
        pa=pa,
        latency=32,
        reset_entry=True,
    )
    run_initialization_steps(
        env,
        (
            ClearMonitor(),
            SetExpectedPc(va),
            ArmTranslationScenario(state, page_indexes=(0, 1)),
        ),
        phase="translation_activate",
    )

    for _ in range(4096):
        if _signal(env, "s1_valid") == 1 and _signal(env, "s1_wait_itlb") == 1:
            break
        env.step(1)
    else:
        raise AssertionError("PrefetchPipe did not enter the ITLB retry state")

    with env.component_fence_i(reason="prefetch_itlb_meta_resend_blocked"):
        # fence.i legally owns the single-port MetaArray without flushing the
        # PrefetchPipe.  Keep it asserted until the completed ITLB retry has
        # spent two cycles in MetaResend, then release the same transaction.
        blocked_cycles = 0
        for _ in range(4096):
            if (
                _signal(env, "s1_valid") == 1
                and _signal(env, "s1_state") == 2
                and _signal(env, "meta_req_valid") == 1
                and _signal(env, "meta_ready") == 0
            ):
                blocked_cycles += 1
                if blocked_cycles >= 2:
                    break
            env.step(1)
        else:
            raise AssertionError("MetaRead retry did not remain blocked for two cycles")
    env.step(1)

    _wait_checked_cfvec(env)
    assert env.translation_oracle.get_active()["observed_normal_cfvec_count"] >= 32
    assert any(int(record["address"]) == (pa & ~0x3F)
               for record in env.icache_agent.get_stats()["request_records"])
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-661", "BIN-666", "BIN-700")
def test_tc_icache_prefetchpipe_refill_layout(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    _run_trained_refill(env)
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-683")
def test_tc_icache_prefetch_clean_mshr_before_first_miss_fire(prefetchpipe_env) -> None:
    """A clean response for an existing MSHR cancels an unissued s2 miss."""
    env = prefetchpipe_env
    pending_checks = []


    def check_refill(cycle, active):
        while pending_checks and pending_checks[0][0] <= cycle:
            _, address, start = pending_checks.pop(0)
            records = active.icache_agent.get_stats()["request_records"]
            assert all(int(r["address"]) != address for r in records[start:]), records[start:]
        if not _signal(active, "refill_valid") or not _signal(active, "s2_valid"):
            return
        sample = {key: _signal(active, key) for key in _PREFETCH_SIGNALS}
        if sample["global_flush"] or sample["s2_exception"] or sample["s2_mmio"]:
            return
        for port in _matching_s2_refill_ports(sample, corrupt=False):
            if sample[f"s2_sram{port}"] == 0 and sample[f"s2_has_send{port}"] == 0:
                assert sample[f"s2_miss{port}"] == 0, sample
                assert sample["miss_valid"] == 0, sample
                start = len(active.icache_agent.get_stats()["request_records"])
                pending_checks.append((cycle + 8, sample["refill_paddr"] << 6, start))

    env.register_cycle_observer(check_refill)
    _run_trained_refill(env)
    env.step(8)
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-659")
def test_tc_icache_prefetchpipe_clean_refill_updates_meta(prefetchpipe_env) -> None:
    """Keep an exact prefetch probe live across its clean refill window."""
    env = prefetchpipe_env
    base = _SOFT_BASE + 0x2_0000
    initialize_frontend(
        env,
        make_nop_init_config(env.config, base, latency=96, seed=0x6659, words=32768),
    )
    run_initialization_steps(
        env,
        (
            SetBpCtrl(0, 0, 0, 0, 0, 0),
            SetIcachePrefetch(True),
            SetBackendCanAccept(False),
        ),
        phase="initial_controls",
    )

    for episode in range(8):
        target = base + 0x1000 + episode * 0x4000
        for _ in range(16):
            _present_aligned_soft_prefetch(env, target)
            try:
                request = _wait_icache_request(env, target, max_cycles=32)
                break
            except AssertionError:
                continue
        else:
            raise AssertionError(
                {
                    "reason": "directed soft prefetch did not reach ICache",
                    "target": target,
                    "icache": env.icache_agent.get_stats(),
                }
            )
        request_cycle = int(request["cycle"])

        # The response is scheduled 96 cycles after the accepted request.
        # Re-presenting the exact key keeps a matching s1 transaction live so
        # the sampler can observe the clean refill updating its Meta result.
        while int(env.current_cycle) <= request_cycle + 104:
            _present_soft_prefetch(env, (target,))
        env.step(4)

    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-660")
def test_tc_icache_prefetch_refill_replace(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    base = _SOFT_BASE
    initialize_frontend(
        env,
        make_nop_init_config(env.config, base, latency=64, seed=0x6660, words=32768),
    )

    same_set_stride = 0x4000
    resident_by_way: dict[int, int] = {}
    for index in range(4):
        target = base + index * same_set_stride
        env.backend_model.inject_redirect(target, "ctrl_redirect", delay_cycles=0)
        _wait_icache_request(env, target)
        resident_by_way[_wait_refill_waymask(env, target)] = target

    assert len(resident_by_way) == 4, {
        "reason": "four same-set lines did not occupy distinct ICache ways",
        "resident_by_way": resident_by_way,
    }

    replacement = base + 4 * same_set_stride
    env.backend_model.inject_redirect(replacement, "ctrl_redirect", delay_cycles=0)
    replacement_request = _wait_icache_request(env, replacement)
    source = int(replacement_request["source"])
    # The TL acquire is recorded on the edge that latches the selected victim
    # into the MSHR.  Sample the registered way on the following cycle.
    env.step(1)
    replacement_way = _internal_signal(
        env,
        f"Frontend_top.Frontend.inner_icache.missUnit.allMshr_{source}.way",
        f"Frontend_top.Frontend.inner_icache.missUnit.allMshr_{source}.__Vtogcov__io_info_bits_way",
    )
    assert replacement_way is not None
    victim_waymask = 1 << int(replacement_way)
    assert victim_waymask in resident_by_way, {
        "replacement_waymask": victim_waymask,
        "resident_by_way": resident_by_way,
    }
    victim = resident_by_way[victim_waymask]

    _set_soft_prefetch(env, (victim,))
    env.step(512)
    _clear_soft_prefetch(env)

    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-667")
def test_tc_icache_prefetch_corrupt_refill(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    target = _SOFT_BASE + 0x6000
    initialize_frontend(
        env,
        make_nop_init_config(
            env.config, _SOFT_BASE, latency=32, seed=0x6667, words=8192
        ),
    )
    env.icache_agent.inject_response_fault_at(target, corrupt=1)
    for _ in range(64):
        _present_soft_prefetch(env, (target,))
        env.step(2)
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-758", "BIN-771", "BIN-772", "BIN-778", "BIN-780")
def test_tc_icache_prefetchpipe_large_loop_layout(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    run_large_loop_multi_segment(env)
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-779")
def test_tc_icache_prefetchpipe_overlap2_layout(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    base = _SOFT_BASE + 0x1_0000
    initialize_frontend(env, make_overlap2_init_config(env.config, base))
    for _ in range(1200):
        if int(env.backend_model.get_stats().get("commit_count", 0)) >= 96:
            break
        env.step(1)
    else:
        raise AssertionError(
            {
                "reason": "Overlap2 branch pair did not train",
                "backend": env.backend_model.get_stats(),
            }
        )

    env.backend_model.set_can_accept(0)
    try:
        env.step(256)
    finally:
        env.backend_model.set_can_accept(1)
    committed = env.backend_model.get_stats()["commit_count"]
    for _ in range(1200):
        env.step(1)
        if env.backend_model.get_stats()["commit_count"] > committed:
            break
    else:
        raise AssertionError("No commit after releasing prefetch backpressure")
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-681")
def test_tc_icache_prefetchpipe_s2_pressure(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    _run_trained_refill(env)
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins(
    "BIN-682", "BIN-672", "BIN-702", "BIN-703", "BIN-704", "BIN-747"
)
def test_tc_icache_prefetchpipe_flush_boundaries(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    _run_trained_refill(env)
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.funcov_bins("BIN-668")
def test_tc_icache_prefetchpipe_protection(prefetchpipe_env) -> None:
    env = prefetchpipe_env
    pa = 0x8044_0F00
    va = 0x4024_0F00
    initialize_frontend(
        env, make_nop_init_config(env.config, pa, latency=32, seed=0x6668, words=8192)
    )
    state = _translation_state(
        env,
        scenario_id="prefetchpipe-cacheable-page-fault",
        va=va,
        pa=pa,
        latency=8,
        page_fault=True,
    )
    run_initialization_steps(
        env,
        (
            ClearMonitor(),
            SetExpectedPc(va),
            ArmTranslationScenario(state, page_indexes=(0, 1)),
        ),
        phase="translation_activate",
    )
    env.backend_model.inject_redirect(va, "ctrl_redirect", delay_cycles=0)
    assert not env.monitor.get_errors()
