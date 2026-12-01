from __future__ import annotations

import os

import pytest

from env.support import record_scenario, require_sig, scenario_rng
from tests.py.support.dut_support import run_until
from tests.py.support import uncache_scenarios as uncache

from tests.py.zhaoxinran.support.mmio import (
    capture_accepted_mmio_instructions,
    complete_mmio_redirect_recovery,
    prepare_mmio_cnop_stream,
    prepare_mmio_redirect_stream,
)

_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


def _random_flush_parameters(
    env,
    scenario_key: str,
    *,
    latency_min: int = 1,
    latency_max: int = 16,
) -> tuple[int, int, int, int]:
    base_seed, seed, rng = scenario_rng(scenario_key)
    latency = rng.randint(int(latency_min), int(latency_max))
    target_offset = rng.randrange(0x40, 0x100, 8)
    env.uncache_agent.configure(latency=latency, mmio_latency=latency)
    return base_seed, seed, latency, target_offset


def _flush_snapshot(env) -> dict[str, int]:
    ifu = "Frontend_top.Frontend.inner_ifu."
    return {
        "entry_state": require_sig(
            env.dut, "Frontend_top.Frontend.inner_instrUncache.entries_0.state"
        ),
        "entry_resending": require_sig(
            env.dut, "Frontend_top.Frontend.inner_instrUncache.entries_0.resending"
        ),
        "prev_end_half": require_sig(
            env.dut, f"{ifu}s2_prevEndIsHalfRviInfo_valid"
        ),
        "tl_a_valid": require_sig(
            env.dut, "Frontend_top.auto_inner_instrUncache_client_out_a_valid"
        ),
        "tl_d_valid": require_sig(
            env.dut, "Frontend_top.auto_inner_instrUncache_client_out_d_valid"
        ),
        "ifu_flush": require_sig(env.dut, f"{ifu}uncacheUnit.io_flush"),
    }


def _register_flush_snapshot_observer(env):
    snapshots: list[dict[str, int]] = []

    def capture(cycle: int, active_env) -> None:
        snapshots.append(
            {
                "cycle": int(cycle),
                **_flush_snapshot(active_env),
            }
        )

    # Read D and settled internal state before the agent drives the next D.
    env.register_pre_drive_cycle_observer(capture)
    return snapshots


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_flush_cancels_unaccepted_8b_resend(env):
    """Vary resend backpressure and exercise aligned and split-instruction recovery."""
    scenario_key = "zhaoxinran/mmio/flush/unaccepted-resend-stream"
    base_seed, seed, rng = scenario_rng(scenario_key)
    rounds = prepare_mmio_redirect_stream(env, rng, modes=("cross_8b", "page_half"))
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={"rounds": rounds, "expected_path": "flush_cancels_unaccepted_resends"},
    )
    agent = env.uncache_agent
    snapshots = _register_flush_snapshot_observer(env)
    accepted = capture_accepted_mmio_instructions(env)
    expected = []

    for index, parameters in enumerate(rounds):
        context = {"round": index, **parameters}
        source_pc = parameters["source_pc"]
        assert agent.req_count == agent.resp_count and not agent.pending, context
        agent.set_a_ready(0)
        agent.configure(latency=parameters["latency"])
        uncache._initialize_mmio_fetch(env, reset_vector=source_pc)
        request_before = agent.req_count
        observation_cursor = len(env.monitor.observations)
        snapshot_cursor = len(snapshots)
        agent.set_a_ready(None)
        assert run_until(env, lambda: agent.req_count == request_before + 1, max_cycles=8000), context
        assert agent.request_addrs[-1] == parameters["first_beat"], context
        agent.set_a_ready(0)
        assert run_until(env, lambda: agent.resp_count == request_before + 1, max_cycles=512), context
        pending_addr = parameters["pending_addr"]
        assert uncache._wait_for_uncache_a_valid_addr(env, pending_addr, max_cycles=8000), context
        assert agent.req_count == request_before + 1, context
        assert pending_addr not in agent.request_addrs[request_before:], context
        env.step(parameters["hold_cycles"])
        assert agent.req_count == request_before + 1, context
        assert int(env.uncache_if.a_valid.value) == 1, context
        assert int(env.uncache_if.a_bits_address.value) == pending_addr, context
        assert int(env.uncache_if.a_ready.value) == 0, context

        uncache._force_redirect_to(env, parameters["recovery"][0][0])
        env.step(8)
        assert agent.req_count == request_before + 1, context
        samples = snapshots[snapshot_cursor:]
        state = "entry_resending" if parameters["mode"] == "cross_8b" else "prev_end_half"
        assert any(sample[state] == sample["ifu_flush"] == 1 for sample in samples), {
            **context, "snapshots": samples[-32:],
        }
        complete_mmio_redirect_recovery(env, parameters, accepted, expected)
        samples = snapshots[snapshot_cursor:]
        assert any(
            previous[state] == 1 and current[state] == 0
            and (current["tl_a_valid"] == 0 if state == "entry_resending" else current["entry_resending"] == 0)
            for previous, current in zip(samples, samples[1:])
        ), {**context, "snapshots": samples[-32:]}
        assert not any(int(item.pc) == source_pc for item in env.monitor.observations[observation_cursor:]), context
        assert not env.monitor.get_errors(), context
        assert not env.get_errors(), context

    assert agent.req_count == agent.resp_count >= 7 * len(rounds) >= 224
    assert len(accepted) == len(expected) >= 6 * len(rounds)
    assert not env.monitor.get_errors()
    assert not env.get_errors()
    env.logger.info(
        "MMIO resend cancellation stream: rounds=%d checked_instructions=%d requests=%d responses=%d",
        len(rounds), len(accepted), agent.req_count, agent.resp_count,
    )


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_d_response_coincides_with_ifu_flush(env):
    """Deliver TL-D on the cycle a redirect flushes the pending MMIO."""
    scenario_key = "zhaoxinran/mmio/flush/d-response-coincides"
    base_seed, seed, latency, target_offset = _random_flush_parameters(
        env,
        scenario_key,
        latency_min=24,
        latency_max=48,
    )
    pc = prepare_mmio_cnop_stream(env, scenario_rng(f"{scenario_key}/pc")[2])
    target_pc = pc + target_offset
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": pc,
            "latency": latency,
            "redirect_target": target_pc,
            "expected_path": "d_response_coincides_with_ifu_flush",
        },
    )
    snapshots = _register_flush_snapshot_observer(env)
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert uncache._wait_for_request_addr(env, pc, max_cycles=8000)
    assert env.uncache_agent.pending
    response_cycle = int(env.uncache_agent.pending[0].ready_cycle)
    while int(env.current_cycle) < response_cycle - 2:
        env.step(1)

    uncache._force_redirect_to(env, target_pc)
    env.step(8)

    assert any(
        sample["entry_state"] == uncache._INSTR_UNCACHE_REFILL_RESP
        and sample["tl_d_valid"] == 1
        and sample["ifu_flush"] == 1
        for sample in snapshots
    ), {
        "response_cycle": response_cycle,
        "snapshots": snapshots[-64:],
    }
    assert uncache._wait_for_request_addr(env, target_pc, max_cycles=8000)
    assert uncache._wait_for_observed_pc(env, target_pc, max_cycles=8000)
    assert not any(int(item.pc) == pc for item in env.monitor.observations)
    assert not env.monitor.get_errors()
