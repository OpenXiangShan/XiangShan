from __future__ import annotations

import os

import pytest

from env.core.transactions import ProgramImage
from env.funcov.py.ifu import mmio_nc_owner_funcov as owner_funcov
from env.sequences import LoadProgramSequence
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from tests.py.support.dut_support import run_until
from tests.py.support import uncache_scenarios as uncache
from tests.py.support.instructions import encode_jal_x0
from env.support import PmpPmaConfig, random_pc, record_scenario, require_sig, scenario_rng

from tests.py.mmio.support import (
    capture_accepted_mmio_instructions,
    capture_mmio_snapshots,
    complete_mmio_redirect_recovery,
    prepare_mmio_redirect_stream,
)

_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


@pytest.mark.funcov_bins("BIN-1103")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_backend_redirect_wins_over_uncache_response(env):
    """Vary redirect timing around D and verify mixed-instruction recovery."""
    scenario_key = "zhaoxinran/mmio/handoff/pending-response-redirect-stream"
    base_seed, seed, rng = scenario_rng(scenario_key)
    rounds = prepare_mmio_redirect_stream(
        env, rng, modes=("refill_req", "before_d", "with_d", "send_resp", "with_finish"),
    )
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={"rounds": rounds, "expected_path": "pending_responses_discarded_on_redirect"},
    )
    agent = env.uncache_agent
    sampling_source = True
    snapshots = capture_mmio_snapshots(env, enabled=lambda: sampling_source)
    response_samples = []

    def capture_response_flush(cycle, active_env):
        if not sampling_source:
            return
        # Sample settled inputs and internal state before the agent replaces D.
        # IFU s2_flush directly drives uncacheUnit.io_flush.
        finish = require_sig(active_env.dut, "Frontend_top.Frontend.inner_ifu.uncacheUnit.uncacheFinish")
        if int(active_env.uncache_if.d_valid.value) or finish:
            response_samples.append({
                "cycle": int(cycle),
                "entry_state": require_sig(active_env.dut, "Frontend_top.Frontend.inner_instrUncache.entries_0.state"),
                "tl_d_valid": int(active_env.uncache_if.d_valid.value),
                "ifu_flush": require_sig(
                    active_env.dut, "Frontend_top.Frontend.inner_ifu.uncacheUnit.io_flush"
                ),
                "finish": finish,
                "backend_redirect": require_sig(
                    active_env.dut, "Frontend_top.Frontend.inner_ftq.backendRedirect_valid"
                ),
                "to_valid": require_sig(active_env.dut, "inner_ifu.io_toIBuffer_valid"),
            })

    env.register_pre_drive_cycle_observer(capture_response_flush)
    accepted = capture_accepted_mmio_instructions(env)
    expected = []

    for index, parameters in enumerate(rounds):
        sampling_source = True
        context = {"round": index, **parameters}
        source_pc = parameters["source_pc"]
        assert agent.req_count == agent.resp_count and not agent.pending, context
        agent.set_a_ready(0)
        agent.configure(latency=parameters["latency"])
        uncache._initialize_mmio_fetch(env, reset_vector=source_pc)
        request_before = agent.req_count
        observation_cursor = len(env.monitor.observations)
        agent.set_a_ready(None)
        assert run_until(env, lambda: agent.req_count == request_before + 1, max_cycles=8000), context
        assert agent.request_addrs[-1] == parameters["first_beat"], context
        assert snapshots[-1]["uncache_state"] == uncache._IFU_UNCACHE_WAIT_RESP, context
        assert snapshots[-1]["entry_state"] in {1, 2}, {**context, "sample": snapshots[-1]}
        assert agent.pending and agent.pending[0].addr == parameters["first_beat"], context
        response_cycle = int(agent.pending[0].ready_cycle)
        if parameters["mode"] == "send_resp":
            assert run_until(
                env,
                lambda: snapshots[-1]["entry_state"] == 3 and snapshots[-1]["tl_d_valid"] == 0,
                max_cycles=256,
            ), context
            # State 3 is SEND_RESP: D may already have left the agent queue.
            # Preserve the original redirect window without stepping past it.
        elif parameters["mode"] in {"before_d", "with_d", "with_finish"}:
            redirect_cycle = response_cycle - parameters["redirect_lead_cycles"]
            assert int(env.current_cycle) < redirect_cycle, context
            env.step(redirect_cycle - int(env.current_cycle))
            if parameters["mode"] != "with_finish":
                assert snapshots[-1]["entry_state"] == uncache._INSTR_UNCACHE_REFILL_RESP, context
                assert agent.pending and agent.resp_count == request_before, context
        else:
            assert agent.resp_count == request_before, context
        agent.set_a_ready(0)
        redirect_cursor = len(snapshots)
        response_cursor = len(response_samples)
        uncache._force_redirect_to(env, parameters["recovery"][0][0])
        env.step(8)
        overlap = [sample for sample in snapshots[redirect_cursor:] if sample["backend_redirect"] == 1]
        assert overlap, {**context, "snapshots": snapshots[-32:]}
        if parameters["mode"] != "with_finish":
            assert all(sample["instr_resp_valid"] == sample["to_valid"] == 0 for sample in overlap), context
        if parameters["mode"] == "with_d":
            assert any(
                sample["entry_state"] == uncache._INSTR_UNCACHE_REFILL_RESP
                and sample["tl_d_valid"] == 1
                and sample["ifu_flush"] == 1
                for sample in response_samples[response_cursor:]
            ), str({**context, "samples": response_samples[response_cursor:]})
        elif parameters["mode"] == "with_finish":
            assert any(
                sample["finish"] and sample["backend_redirect"] and not sample["to_valid"]
                for sample in response_samples[response_cursor:]
            ), str({**context, "samples": response_samples[response_cursor:]})
        assert agent.req_count == request_before + 1, context
        sampling_source = False
        complete_mmio_redirect_recovery(env, parameters, accepted, expected)
        assert agent.response_addrs[request_before] == parameters["first_beat"], context
        assert not any(int(item.pc) == source_pc for item in env.monitor.observations[observation_cursor:]), context
        assert not env.monitor.get_errors(), context
        assert not env.get_errors(), context

    assert agent.req_count == agent.resp_count >= 65 * len(rounds) >= 2080
    assert len(accepted) == len(expected) >= 64 * len(rounds) >= 2048
    assert not env.monitor.get_errors()
    assert not env.get_errors()
    env.logger.info(
        "MMIO pending response stream: rounds=%d checked_instructions=%d requests=%d responses=%d",
        len(rounds), len(accepted), agent.req_count, agent.resp_count,
    )


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
def test_mmio_request_selection_overlaps_natural_predchecker_writeback_redirect(env):
    """An older JAL redirect cancels a younger MMIO request before TL-A."""
    _, _, rng = scenario_rng("zhaoxinran/mmio/natural-predchecker-redirect/pc")
    region = (uncache._NORMAL_BASE, uncache._NORMAL_BASE + 0x10_0000)
    source_page = random_pc(
        rng, va_range=region, pa_range=region, slot_size=0x4000,
        offsets=(0,), same_address=True,
    ).pc
    mmio_page = source_page + uncache._SV39_PAGE_SIZE
    recovery_page = mmio_page + uncache._SV39_PAGE_SIZE
    cacheable_start = mmio_page - uncache._FETCH_BLOCK_SIZE
    branch_pc = mmio_page - 4
    recovery_cfi_pc = recovery_page + 0x140

    source_payload = bytearray(
        int(uncache._CNOP).to_bytes(2, "little")
        * (uncache._SV39_PAGE_SIZE // 2)
    )
    source_payload[-4:] = int(
        encode_jal_x0(recovery_page - branch_pc)
    ).to_bytes(4, "little")
    mmio_payload = bytes(
        int(uncache._CNOP).to_bytes(2, "little")
        * (uncache._SV39_PAGE_SIZE // 2)
    )
    recovery_payload = bytearray(mmio_payload)
    recovery_payload[0x140:0x144] = int(uncache._JAL_X0_PLUS_4).to_bytes(
        4, "little"
    )

    LoadProgramSequence(
        image=ProgramImage(payload=bytes(source_payload), base_addr=source_page),
        step_cycles=0,
    ).run(env)
    LoadProgramSequence(
        image=ProgramImage(payload=mmio_payload, base_addr=mmio_page),
        step_cycles=0,
    ).run(env)
    LoadProgramSequence(
        image=ProgramImage(payload=bytes(recovery_payload), base_addr=recovery_page),
        step_cycles=0,
    ).run(env)

    env.memory.mmio_ranges.append((mmio_page, mmio_page + uncache._SV39_PAGE_SIZE))
    env.icache_agent.configure(hit_latency=8, miss_latency=8, miss_rate=0.0, seed=17)
    env.uncache_agent.configure(latency=24, mmio_latency=24)
    initialize_frontend(env, FrontendInitConfig(reset_vector=cacheable_start, bare_mode=True, reset_cycles=20))
    env.write_pmp_entry(
        0,
        PmpPmaConfig(match="napot", read=True, write=True, execute=True),
        source_page,
        size=4 * uncache._SV39_PAGE_SIZE,
        settle_cycles=4,
    )
    pma_regions = (
        (mmio_page, False),
        (source_page, True),
        (recovery_page, True),
    )
    for index, (page_addr, cacheable) in enumerate(pma_regions):
        env.write_pma_entry(
            index,
            PmpPmaConfig(
                match="napot",
                read=True,
                write=True,
                execute=True,
                cacheable=cacheable,
                atomic=cacheable,
            ),
            page_addr,
            size=uncache._SV39_PAGE_SIZE,
            settle_cycles=4,
        )

    env.backend_model.commit_min_delay = 4096
    env.backend_model.commit_max_delay = 4096
    icache_line_baseline = int(env.icache_agent.get_stats()["resp_line_count"])
    uncache._force_redirect_to(env, cacheable_start)
    setup_branch_reached_s1 = False
    setup_checker_redirect = False
    for _ in range(4000):
        env.step(1)
        setup = owner_funcov._snapshot(env.functional_coverage, env.dut)
        setup_branch_reached_s1 |= bool(
            setup["s1_valid"] == 1
            and setup["s1_pc"] == (cacheable_start >> 1)
        )
        setup_checker_redirect |= bool(
            setup["checker_redirect"] == 1
            and setup["wb_pc"] == (cacheable_start >> 1)
        )
        if int(env.icache_agent.get_stats()["resp_line_count"]) > icache_line_baseline:
            break
    assert int(env.icache_agent.get_stats()["resp_line_count"]) > icache_line_baseline
    assert not setup_branch_reached_s1
    assert not setup_checker_redirect
    uncache._force_redirect_to(env, recovery_page)

    redirect_source = None
    for _ in range(8000):
        env.step(1)
        setup = owner_funcov._snapshot(env.functional_coverage, env.dut)
        setup_checker_redirect |= bool(
            setup["checker_redirect"] == 1
            and setup["wb_pc"] == (cacheable_start >> 1)
        )
        redirect_source = next(
            (
                entry
                for entry in env.backend_model._cfvec_queue
                if int(entry.pc) == recovery_cfi_pc and bool(entry.is_cfi)
            ),
            None,
        )
        if redirect_source is not None:
            break
    assert not setup_checker_redirect
    assert redirect_source is not None, {
        "reason": "cacheable recovery page did not provide a live redirect source",
        "backend": env.backend_model.get_stats(),
        "icache": env.icache_agent.get_stats(),
    }

    owner_funcov.reset_mmio_nc_owner_coverage_state(env.functional_coverage)
    env.monitor.clear()
    env.monitor.set_expected_pc(cacheable_start)
    snapshots = capture_mmio_snapshots(env)
    request_baseline = int(env.uncache_agent.get_stats()["req_count"])
    env.backend_model.inject_redirect_from_cfvec(
        source_pc=int(redirect_source.pc),
        source_ftq_flag=int(redirect_source.ftq_flag),
        source_ftq_value=int(redirect_source.ftq_value),
        source_ftq_offset=int(redirect_source.ftq_offset),
        target_pc=cacheable_start,
        reason="mmio_checker_redirect_measurement_start",
        taken=1,
        level=0,
        delay_cycles=3,
    )


    overlap = None
    checked_snapshot_count = 0
    for _ in range(4000):
        overlap = next(
            (
                sample
                for sample in snapshots[checked_snapshot_count:]
                if sample["backend_redirect"] == 0
                and sample["checker_redirect"] == 1
                and sample["wb_path_valid"] == 1
                and sample["wb_redirect"] == 1
                and sample["ifu_flush"] == 1
                and sample["s2_valid"] == 1
                and sample["s2_req_uncache"] == 1
                and sample["s2_pmp_mmio"] == 1
                and sample["s2_wb_not_flush"] != 1
                and (sample["s2_ftq_flag"], sample["s2_ftq_value"])
                != (sample["wb_ftq_flag"], sample["wb_ftq_value"])
                and sample["req_valid"] == 1
                and sample["req_ready"] == 1
            ),
            None,
        )
        checked_snapshot_count = len(snapshots)
        if overlap is not None:
            break
        env.step(1)

    assert overlap is not None, {
        "reason": "older JAL redirect did not overlap the younger MMIO request",
        "branch_pc": hex(branch_pc),
        "mmio_page": hex(mmio_page),
        "snapshots": snapshots[-64:],
    }
    assert overlap["uncache_state"] == uncache._IFU_UNCACHE_INVALID
    assert overlap["tl_a_valid"] == 0
    assert int(env.uncache_agent.get_stats()["req_count"]) == request_baseline
    assert uncache._wait_for_observed_pc(env, recovery_cfi_pc, max_cycles=4000)
    assert not env.monitor.get_errors()
