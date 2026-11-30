from __future__ import annotations

import hashlib
import os

import pytest

from env.support import record_scenario, require_sig, scenario_rng
from tests.py.support.dut_support import _wait_for_req_delta, _wait_for_resp_delta, run_until
from tests.py.support import uncache_scenarios as uncache
from tests.py.zhaoxinran.support.mmio import (
    capture_mmio_snapshots,
    configure_random_mmio_latency,
    load_random_mmio_stream,
    prepare_mmio_cnop_stream,
)
from tests.py.zhaoxinran.support.uncache import prepare_sv39_cfi_stream

_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


_WAIT_LAST_COMMIT = 1
_SEND_REQ = 2


def _flow_snapshot(env) -> dict[str, int]:
    prefix = "Frontend_top.Frontend."
    ibuffer = f"{prefix}inner_ibuffer."
    enq_ptr = (
        require_sig(env.dut, f"{ibuffer}enqPtrDup_0_flag"),
        require_sig(env.dut, f"{ibuffer}enqPtrDup_0_value"),
    )
    deq_ptr = (
        require_sig(env.dut, f"{ibuffer}deqPtrVec_0_flag"),
        require_sig(env.dut, f"{ibuffer}deqPtrVec_0_value"),
    )
    return {
        "uncache_state": require_sig(env.dut, f"{prefix}inner_ifu.uncacheUnit.uncacheState"
        ),
        "empty_after": require_sig(env.dut, f"{prefix}inner_ifu.uncacheUnit.io_emptyAfter"
        ),
        "ifu_stall": 1
        - require_sig(env.dut, f"{ibuffer}allowEnq"),
        "ibuffer_empty": int(
            enq_ptr == deq_ptr
            and require_sig(env.dut, f"{ibuffer}outputEntries_0_valid") == 0
        ),
        "backend_empty": require_sig(env.dut, "io_backend_backendEmpty"),
        "backend_accept": require_sig(env.dut, "io_backend_toIBuf_decodeCanAccept"
        ),
        "tl_a_valid": require_sig(env.dut, "Frontend_top.auto_inner_instrUncache_client_out_a_valid"
        ),
    }


def _register_flow_snapshot_observer(env):
    snapshots: list[dict[str, int]] = []

    def capture(cycle: int, active_env) -> None:
        sample = _flow_snapshot(active_env)
        sample["cycle"] = int(cycle)
        sample["cfvec_valid"] = int(
            any(int(signal.value) for signal in active_env.backend_cfvec_if.cfvec_valid)
        )
        snapshots.append(sample)

    env.register_cycle_observer(capture)
    return snapshots


def _prepare_random_flow_stream(env, scenario_key: str):
    base_seed, seed, rng = scenario_rng(scenario_key)
    rounds = [
        {
            "latency": rng.randint(1, 8) if index % 2 == 0 else rng.randint(9, 24),
            "hold_cycles": rng.randint(1, 16) if index % 4 < 2 else rng.randint(48, 80),
        }
        for index in range(rng.randint(32, 48))
    ]
    payload = bytearray()
    instructions = []
    for index in range(len(rounds) + 1):
        # Keep the single-beat contract while varying instruction size and data.
        is_rvc = len(payload) % uncache._UNCACHE_BEAT_BYTES == 6 or (
            index != 1 and (index == 0 or bool(rng.getrandbits(1)))
        )
        instruction = uncache._CNOP if is_rvc else (rng.randrange(1 << 12) << 20) | 0x13
        instructions.append((len(payload), uncache._ADDI_X0_X0_0 if is_rvc else instruction, is_rvc))
        payload.extend(instruction.to_bytes(2 if is_rvc else 4, "little"))
    payload.extend(uncache._CNOP.to_bytes(2, "little") * 128)
    pc = load_random_mmio_stream(env, rng, bytes(payload))
    expected = [(pc + offset, instruction, is_rvc) for offset, instruction, is_rvc in instructions]
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": pc,
            "rounds": rounds,
            "expected": expected,
            "payload_sha256": hashlib.sha256(payload).hexdigest(),
            "expected_path": "mmio_repeated_hold_release_stream",
        },
    )
    return expected, rounds


def _capture_accepted_flow_instructions(env):
    accepted = []
    can_accept = False

    def before_drive(cycle, active_env):
        nonlocal can_accept
        can_accept = bool(active_env.backend_to_ibuf_if.decode_can_accept.value)

    def after_drive(cycle, active_env):
        # The monitor records valid slots while stalled as well. Use the input
        # sampled before this edge, before the agent drives the next acceptance.
        if can_accept:
            accepted.extend(
                (item.pc, item.instr, bool(item.is_rvc))
                for item in active_env.monitor.observations[-8:]
                if item.cycle == cycle
            )

    env.register_pre_drive_cycle_observer(before_drive)
    env.register_cycle_observer(after_drive)
    return accepted


def _assert_flow_stream_delivery(env, expected, accepted):
    assert run_until(env, lambda: len(accepted) >= len(expected), max_cycles=2000)
    assert accepted == expected
    stats = env.uncache_agent.get_stats()
    assert int(stats["req_count"]) >= len(expected) >= 33
    assert int(stats["resp_count"]) >= len(expected)
    assert stats["request_addrs"][:len(expected)] == [pc & ~7 for pc, _, _ in expected]
    assert stats["response_addrs"][:len(expected)] == stats["request_addrs"][:len(expected)]
    env.logger.info(
        "MMIO flow stream: checked_instructions=%d requests=%d responses=%d",
        len(accepted), stats["req_count"], stats["resp_count"],
    )
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.funcov_bins("BIN-1022", "BIN-1028", "BIN-1029", "BIN-1046", "BIN-1047")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_wait_last_commit_holds_request_while_ibuffer_is_nonempty(env):
    """Exercise reserved response space, commit ordering and accept edges repeatedly."""
    expected, rounds = _prepare_random_flow_stream(env, "zhaoxinran/mmio/flow/ibuffer-pressure-stream")
    env.backend_model.set_can_accept(0)
    env.uncache_agent.configure(latency=rounds[0]["latency"])
    snapshots = _register_flow_snapshot_observer(env)
    response_samples = capture_mmio_snapshots(env)
    accepted = _capture_accepted_flow_instructions(env)
    uncache._initialize_mmio_fetch(env, reset_vector=expected[0][0])
    assert run_until(env, lambda: env.uncache_agent.req_count == 1, max_cycles=2000)

    for index, parameters in enumerate(rounds):
        context = {"round": index, "pc": expected[index][0], **parameters}
        request_count = index + 1
        assert env.uncache_agent.req_count == request_count, context
        response_cursor = len(response_samples)
        assert run_until(env, lambda: env.uncache_agent.resp_count == request_count, max_cycles=512), context
        assert run_until(
            env,
            lambda: any(
                sample["resp_valid"] == sample["to_valid"] == sample["to_ready"] == 1
                and sample["s2_req_uncache"] == sample["s2_pmp_mmio"] == 1
                for sample in response_samples[response_cursor:]
            ),
            max_cycles=64,
        ), {**context, "snapshots": response_samples[-32:]}
        assert run_until(
            env,
            lambda: bool(snapshots)
            and snapshots[-1]["uncache_state"] == _WAIT_LAST_COMMIT
            and snapshots[-1]["ibuffer_empty"] == 0
            and snapshots[-1]["cfvec_valid"] == 1,
            max_cycles=512,
        ), {**context, "snapshots": snapshots[-32:]}
        hold_cursor = len(snapshots)
        env.step(parameters["hold_cycles"])
        assert all(
            sample["uncache_state"] == _WAIT_LAST_COMMIT
            and sample["backend_accept"] == 0
            and sample["ibuffer_empty"] == 0
            and sample["cfvec_valid"] == 1
            and sample["tl_a_valid"] == 0
            for sample in snapshots[hold_cursor:]
        ), {**context, "snapshots": snapshots[-32:]}
        assert env.uncache_agent.req_count == request_count, context

        release_cursor = len(snapshots)
        env.backend_model.set_can_accept(1)
        assert run_until(
            env,
            lambda: any(
                snapshots[position - 1]["backend_accept"] == 0
                and snapshots[position]["backend_accept"] == 1
                and snapshots[position]["cfvec_valid"] == 1
                for position in range(release_cursor, len(snapshots))
            ),
            max_cycles=512,
        ), {**context, "snapshots": snapshots[-32:]}
        assert env.uncache_agent.req_count == request_count, context
        if index + 1 < len(rounds):
            env.uncache_agent.configure(latency=rounds[index + 1]["latency"])
        assert run_until(env, lambda: env.uncache_agent.req_count == request_count + 1, max_cycles=2000), context
        env.backend_model.set_can_accept(0)

    assert run_until(env, lambda: env.uncache_agent.resp_count == len(expected), max_cycles=512)
    env.backend_model.set_can_accept(1)
    _assert_flow_stream_delivery(env, expected, accepted)


@pytest.mark.funcov_bins("BIN-1028", "BIN-1029", "BIN-1031", "BIN-1046", "BIN-1047")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_wait_last_commit_keeps_request_when_backend_nonempty_and_ibuffer_empty(env):
    """Repeatedly hold backendEmpty low, then check the complete release sequence."""
    expected, rounds = _prepare_random_flow_stream(env, "zhaoxinran/mmio/flow/backend-empty-stream")
    backend_empty = False
    env.backend_model.backend_empty_for_dut = lambda: int(backend_empty)
    env.backend_model.set_can_accept(1)
    env.uncache_agent.configure(latency=rounds[0]["latency"])
    snapshots = _register_flow_snapshot_observer(env)
    accepted = _capture_accepted_flow_instructions(env)
    uncache._initialize_mmio_fetch(env, reset_vector=expected[0][0])
    assert run_until(env, lambda: env.uncache_agent.req_count == 1, max_cycles=2000)

    for index, parameters in enumerate(rounds):
        context = {"round": index, "pc": expected[index][0], **parameters}
        request_count = index + 1
        assert env.uncache_agent.req_count == request_count, context
        assert run_until(env, lambda: env.uncache_agent.resp_count == request_count, max_cycles=512), context
        assert run_until(
            env,
            lambda: bool(snapshots)
            and snapshots[-1]["uncache_state"] == _WAIT_LAST_COMMIT
            and snapshots[-1]["backend_empty"] == 0
            and snapshots[-1]["ibuffer_empty"] == 1,
            max_cycles=512,
        ), {**context, "snapshots": snapshots[-32:]}
        hold_cursor = len(snapshots)
        env.step(parameters["hold_cycles"])
        assert all(
            sample["uncache_state"] == _WAIT_LAST_COMMIT
            and sample["backend_empty"] == 0
            and sample["ibuffer_empty"] == 1
            and sample["tl_a_valid"] == 0
            for sample in snapshots[hold_cursor:]
        ), {**context, "snapshots": snapshots[-32:]}
        assert env.uncache_agent.req_count == request_count, context

        backend_empty = True
        assert run_until(
            env,
            lambda: snapshots[-1]["uncache_state"] == _WAIT_LAST_COMMIT
            and snapshots[-1]["empty_after"] == 1,
            max_cycles=512,
        ), {**context, "snapshots": snapshots[-32:]}
        assert run_until(
            env,
            lambda: snapshots[-1]["uncache_state"] == _SEND_REQ
            and snapshots[-1]["empty_after"] == 1
            and snapshots[-1]["ifu_stall"] == 0
            and snapshots[-1]["tl_a_valid"] == 0,
            max_cycles=512,
        ), {**context, "snapshots": snapshots[-32:]}
        assert env.uncache_agent.req_count == request_count, context
        if index + 1 < len(rounds):
            env.uncache_agent.configure(latency=rounds[index + 1]["latency"])
        assert run_until(env, lambda: env.uncache_agent.req_count == request_count + 1, max_cycles=2000), context
        backend_empty = False

    backend_empty = True
    assert run_until(env, lambda: env.uncache_agent.resp_count == len(expected), max_cycles=512)
    _assert_flow_stream_delivery(env, expected, accepted)


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_backend_can_accept_fall_happens_without_cfvec(env):
    """Drop backend acceptance while a pending MMIO has no visible cfVec."""
    scenario_key = "zhaoxinran/mmio/flow/backend-accept-fall-without-cfvec"
    base_seed, seed, rng = scenario_rng(scenario_key)
    latency = configure_random_mmio_latency(env, rng, minimum=24, maximum=48)
    pc = prepare_mmio_cnop_stream(env, rng)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": pc,
            "latency": latency,
            "expected_path": "backend_accept_fall_without_cfvec",
        },
    )
    env.backend_model.set_can_accept(1)
    snapshots = _register_flow_snapshot_observer(env)
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert _wait_for_req_delta(env, env.uncache_agent)
    for _ in range(512):
        if (
            snapshots
            and snapshots[-1]["uncache_state"] != 0
            and snapshots[-1]["cfvec_valid"] == 0
        ):
            break
        env.step(1)
    assert snapshots[-1]["uncache_state"] != 0
    assert snapshots[-1]["cfvec_valid"] == 0, {"snapshots": snapshots[-64:]}
    held_req_count = int(env.uncache_agent.get_stats().get("req_count", 0))
    env.backend_model.set_can_accept(0)
    for _ in range(512):
        if any(
            index > 0
            and snapshots[index - 1]["backend_accept"] == 1
            and sample["backend_accept"] == 0
            and sample["cfvec_valid"] == 0
            for index, sample in enumerate(snapshots)
        ):
            break
        env.step(1)

    assert any(
        index > 0
        and snapshots[index - 1]["backend_accept"] == 1
        and sample["backend_accept"] == 0
        and sample["uncache_state"] != 0
        and sample["tl_a_valid"] == 0
        and sample["cfvec_valid"] == 0
        for index, sample in enumerate(snapshots)
    ), {"snapshots": snapshots[-64:]}
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) == held_req_count
    env.backend_model.set_can_accept(1)
    assert _wait_for_resp_delta(env, env.uncache_agent)
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_send_req_ibuffer_stall_suppresses_tl_a(env):
    """Use a legal PBMT.NC request to hold SEND_REQ under IBuffer stall."""
    scenario_key = "zhaoxinran/mmio/flow/send-req-ibuffer-stall"
    base_seed, seed, rng = scenario_rng(scenario_key)
    latency = configure_random_mmio_latency(env, rng)
    expected, mapping = prepare_sv39_cfi_stream(env, rng, instr_count=4096)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "va": mapping.vaddr,
            "pa": mapping.paddr,
            "latency": latency,
            "expected_path": "send_req_stall_suppresses_tl_a",
        },
    )
    snapshots = _register_flow_snapshot_observer(env)
    uncache._initialize_sv39_fetch(env, reset_vector=mapping.vaddr)
    uncache._configure_exec_attrs_16k(env, base_addr=mapping.paddr & ~0x3FFF)
    env.backend_model.set_can_accept(0)
    uncache._force_redirect_to(env, mapping.vaddr)

    assert run_until(
        env,
        lambda: any(
            sample["uncache_state"] == _SEND_REQ
            and sample["ifu_stall"] == 1
            and sample["tl_a_valid"] == 0
            for sample in snapshots
        ),
        max_cycles=4000,
    ), {"snapshots": snapshots[-64:]}
    env.backend_model.set_can_accept(1)
    assert uncache._wait_for_request_addr(env, mapping.paddr, max_cycles=6000)
    assert _wait_for_resp_delta(env, env.uncache_agent)
    assert uncache._wait_for_observed_pc(env, expected[0][0], max_cycles=12000)
    assert not env.monitor.get_errors()
