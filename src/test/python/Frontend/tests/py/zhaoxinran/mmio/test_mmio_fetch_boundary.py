from __future__ import annotations

import hashlib
import os

import pytest
from env.model.golden_trace import GoldenTrace
from env.runtime.frontend_init import FrontendInitConfig
from env.support import record_scenario, require_sig, scenario_rng
from tests.py.support.dut_support import _wait_for_req_delta, _wait_for_resp_delta, run_until
from tests.py.support import uncache_scenarios as uncache
from tests.py.support.translation_faults import _capture_cfvec_deliveries

from tests.py.zhaoxinran.support.mmio import (
    _run_mmio_redirect_cancels_wait_last_commit_before_request,
    capture_mmio_snapshots,
    capture_accepted_mmio_instructions,
    configure_random_mmio_latency,
    load_mmio_payload as _load_mmio_payload,
    mmio_cross_beat_rvi_stream as _random_cross_beat_rvi_stream,
    mmio_non_crossing_rvi_stream,
    load_random_mmio_stream,
    prepare_mmio_cnop_stream,
    prepare_mmio_page_tail_stream,
    prepare_mmio_mixed_stream,
    mmio_rvc_beat_tail_entry,
)

_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


_INSTRUCTION_ACCESS_FAULT_BIT = 1
_HARDWARE_ERROR_BIT = 19


def _assert_target_exception(records: list[dict], *, pc: int, expected_bit: int) -> None:
    target = [record for record in records if int(record["pc"]) == int(pc)]
    assert target, {"missing_exception_pc": hex(int(pc)), "records": records[-64:]}
    assert all(record["exception_bits"] == (int(expected_bit),) for record in target), target


def _payload_sha256(payload: bytes) -> str:
    return hashlib.sha256(bytes(payload)).hexdigest()


def _mixed_stream_requests(expected):
    requests = []
    for pc, _, is_rvc in expected:
        requests.append((pc, pc & ~7, False))
        if not is_rvc and pc % 8 == 6:
            requests.append((pc, (pc & ~7) + 8, True))
    return requests


def _assert_mixed_stream_complete(env, expected, accepted, requests):
    agent = env.uncache_agent
    assert run_until(env, lambda: agent.resp_count == len(requests), max_cycles=512), agent.get_stats()
    assert run_until(env, lambda: len(accepted) >= len(expected), max_cycles=2000), {
        "accepted": accepted[-16:], "expected": expected[-16:], "errors": env.get_errors(),
    }
    assert accepted == expected
    assert agent.req_count == agent.resp_count == len(requests)
    assert agent.request_addrs == agent.response_addrs == [address for _, address, _ in requests]
    assert not agent.pending
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_rvi_non_tail_8b_offsets_deliver_instruction(env):
    scenario_key = "zhaoxinran/mmio/rvi-non-tail"
    base_seed, seed, rng = scenario_rng(scenario_key)
    _, layout_seed, layout_rng = scenario_rng(f"{scenario_key}/pc", base_seed=base_seed)
    images, trace = mmio_non_crossing_rvi_stream(layout_rng)
    target_pcs = [entry.pc for entry in trace if entry.size == 4 and entry.kind == "normal"]
    jumps = [(entry.pc, entry.target_pc) for entry in trace if entry.kind == "jump"]
    assert len(jumps) == len(images) - 1 >= 1
    for image in images:
        _load_mmio_payload(env, image.payload, base=image.base_addr)
    # Let the backend model resolve the JALs from the delivered instruction stream.
    env.backend_model.set_golden_trace(GoldenTrace(trace))
    latency = configure_random_mmio_latency(env, rng)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": trace[0].pc,
            "target_count": len(target_pcs),
            "page_count": len(images),
            "target_pcs": target_pcs,
            "jumps": jumps,
            "layout_seed": layout_seed,
            "latency": latency,
            "payload_sha256": _payload_sha256(b"".join(image.payload for image in images)),
            "expected_path": "single_beat_normal",
        },
    )
    uncache._initialize_mmio_fetch(env, reset_vector=trace[0].pc)

    beat_bytes = uncache._UNCACHE_BEAT_BYTES
    observations = env.monitor.observations
    requests = env.uncache_agent.request_records
    for index, entry in enumerate(trace[:-1]):  # Exclude the final monitor guard entry.
        pc = entry.pc
        beat = pc & ~(beat_bytes - 1)
        context = {"base_seed": base_seed, "index": index, "pc": hex(pc), "offset": pc - beat}
        if index and trace[index - 1].kind == "jump":
            context["jump_pc"] = hex(trace[index - 1].pc)
        assert run_until(env, lambda: len(observations) > index, max_cycles=8000), {
            **context, "last_pc": hex(observations[-1].pc) if observations else None,
            "monitor_errors": env.monitor.get_errors(),
        }
        observed = observations[index]
        assert observed.pc == pc, {**context, "observed_pc": hex(observed.pc)}
        expected_instr = uncache._ADDI_X0_X0_0 if entry.size == 2 else entry.instr
        assert observed.instr == expected_instr and observed.is_rvc == (entry.size == 2), {
            **context, "expected_instr": hex(expected_instr), "instr": hex(observed.instr), "is_rvc": observed.is_rvc,
        }
        if entry.size == 2:
            continue
        # A preceding C.NOP in this beat can have its own request to the same address.
        previous_cycle = observations[index - 1].cycle if index else -1
        assert any(
            record["address"] == beat and previous_cycle <= record["cycle"] <= observed.cycle
            for record in requests
        ), {**context, "missing_request_beat": hex(beat), "delivery_cycle": observed.cycle}
    assert not (errors := env.monitor.get_errors()), {"base_seed": base_seed, "errors": errors}


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_rvc_at_8b_tail_advances_by_2b_without_second_beat(env):
    scenario_key = "zhaoxinran/mmio/rvc-8b-tail"
    base_seed, seed, rng = scenario_rng(scenario_key)
    placement, payload = mmio_rvc_beat_tail_entry(rng)
    pc = placement.pc
    _load_mmio_payload(env, payload)
    latency = configure_random_mmio_latency(env, rng)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "beat_index": (pc - uncache._MMIO_BASE) // uncache._UNCACHE_BEAT_BYTES,
            "pc": pc,
            "latency": latency,
            "payload_sha256": _payload_sha256(payload),
            "expected_path": "tail_rvc_no_resend",
        },
    )
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    first_beat = pc & ~(uncache._UNCACHE_BEAT_BYTES - 1)
    assert uncache._wait_for_request_addr(env, first_beat)
    assert uncache._wait_for_observed_pc(env, pc, max_cycles=8000)
    stats_at_delivery = env.uncache_agent.get_stats()
    assert stats_at_delivery.get("request_addrs", []).count(first_beat) == 1
    assert first_beat + 8 not in stats_at_delivery.get("request_addrs", [])
    assert uncache._wait_for_observed_pc(env, pc + 2, max_cycles=8000)
    observed = {
        int(item.pc): item
        for item in env.monitor.observations
        if int(item.pc) in {pc, pc + 2}
    }
    assert bool(observed[pc].is_rvc)
    assert bool(observed[pc + 2].is_rvc)
    assert not env.monitor.get_errors()


@pytest.mark.parametrize("first", ["rvc", "rvi"])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_adjacent_rvc_rvi_stream_preserves_pc_progress(env, first: str):
    scenario_key = f"zhaoxinran/mmio/adjacent-rvc-rvi/{first}"
    base_seed, seed, rng = scenario_rng(scenario_key)
    expected, rounds, payload = prepare_mmio_mixed_stream(env, rng, first=first)
    requests = _mixed_stream_requests(expected)
    latencies = [rng.randint(1, 8) if index % 2 == 0 else rng.randint(9, 24) for index in range(len(requests))]
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "first": first,
            "pc": expected[0][0],
            "rounds": rounds,
            "expected": expected,
            "request_latencies": latencies,
            "payload_sha256": _payload_sha256(payload),
            "expected_path": "adjacent_rvc_rvi_pc_progress",
        },
    )
    agent = env.uncache_agent
    accepted = capture_accepted_mmio_instructions(env)
    agent.set_a_ready(0)
    uncache._initialize_mmio_fetch(env, reset_vector=expected[0][0])
    agent.set_a_ready(None)
    for index, (pc, address, resend) in enumerate(requests):
        agent.configure(latency=latencies[index])
        assert run_until(env, lambda: agent.req_count == index + 1, max_cycles=2000), {
            "index": index, "pc": pc, "address": address, "resend": resend, "stats": agent.get_stats(),
        }
        assert agent.request_addrs[-1] == address, {"index": index, "requests": agent.request_addrs[-16:]}
    agent.set_a_ready(0)
    _assert_mixed_stream_complete(env, expected, accepted, requests)
    assert accepted[0][2] is (first == "rvc") and accepted[1][2] is (first != "rvc")
    assert len(accepted) >= 4 * len(rounds) + 2 >= 130
    env.logger.info(
        "MMIO adjacent mixed stream: rounds=%d instructions=%d requests=%d responses=%d",
        len(rounds), len(accepted), agent.req_count, agent.resp_count,
    )


@pytest.mark.parametrize(
    "fault",
    [
        pytest.param({"corrupt": 1}, id="corrupt", marks=pytest.mark.funcov_bins("BIN-1108")),
        pytest.param(
            {"corrupt": 1, "denied": 1}, id="corrupt_and_denied",
            marks=pytest.mark.funcov_bins("BIN-1109"),
        ),
    ],
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_cross_8b_first_beat_fault_reports_without_resend(env, fault: dict[str, int]):
    scenario_key = "zhaoxinran/mmio/cross-8b-first-beat-fault"
    ordinal = int(bool(fault.get("denied")))
    base_seed, seed, rng = scenario_rng(scenario_key, ordinal=ordinal)
    pc, first_beat, second_beat, payload = _random_cross_beat_rvi_stream(env, rng)
    latency = configure_random_mmio_latency(env, rng)
    cfvec_records = _capture_cfvec_deliveries(env)
    env.uncache_agent.inject_response_fault_at(
        first_beat,
        **fault,
    )
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        ordinal=ordinal,
        parameters={
            "pc": pc,
            "first_beat": first_beat,
            "second_beat": second_beat,
            "fault": fault,
            "latency": latency,
            "payload_sha256": _payload_sha256(payload),
            "expected_path": "first_beat_fault_no_resend",
        },
    )
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert uncache._wait_for_request_addr(env, first_beat)
    assert _wait_for_resp_delta(env, env.uncache_agent)
    assert uncache._wait_for_monitor_exception(env)
    stats = env.uncache_agent.get_stats()
    assert int(stats.get("corrupt_resp_count", 0)) == 1
    assert int(stats.get("denied_resp_count", 0)) == int(fault.get("denied", 0))
    assert stats.get("request_addrs", []).count(first_beat) == 1
    assert second_beat not in stats.get("request_addrs", [])
    _assert_target_exception(
        cfvec_records,
        pc=pc,
        expected_bit=(
            _INSTRUCTION_ACCESS_FAULT_BIT if fault.get("denied") else _HARDWARE_ERROR_BIT
        ),
    )
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.parametrize(
    "fault",
    [
        None,
        pytest.param("corrupt", marks=pytest.mark.funcov_bins("BIN-1110", "BIN-1112")),
        pytest.param("corrupt_and_denied", marks=pytest.mark.funcov_bins("BIN-1110", "BIN-1113")),
        pytest.param("denied", marks=pytest.mark.funcov_bins("BIN-1110")),
    ],
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_cross_8b_second_beat_response_modes(env, fault: str | None):
    scenario_key = "zhaoxinran/mmio/cross-8b-second-beat-response"
    ordinal = {None: 0, "corrupt": 1, "corrupt_and_denied": 2, "denied": 3}[fault]
    base_seed, seed, rng = scenario_rng(scenario_key, ordinal=ordinal)
    pc, first_beat, second_beat, payload = _random_cross_beat_rvi_stream(env, rng)
    latency = configure_random_mmio_latency(env, rng)
    cfvec_records = _capture_cfvec_deliveries(env)
    if fault is not None:
        env.uncache_agent.inject_response_fault_at(
            second_beat,
            corrupt=int(fault != "denied"),
            denied=int(fault in {"corrupt_and_denied", "denied"}),
        )
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        ordinal=ordinal,
        parameters={
            "pc": pc,
            "first_beat": first_beat,
            "second_beat": second_beat,
            "fault": fault or "none",
            "latency": latency,
            "payload_sha256": _payload_sha256(payload),
            "expected_path": "second_beat_normal" if fault is None else "second_beat_fault",
        },
    )
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert uncache._wait_for_request_addr(env, first_beat)
    assert uncache._wait_for_request_addr(env, second_beat)
    assert uncache._wait_for_resp_count(env, 2)
    if fault is None:
        assert uncache._wait_for_observed_pc(env, pc, max_cycles=8000)
        observed = next(
            item for item in env.monitor.observations if int(item.pc) == pc
        )
        assert int(observed.instr) == uncache._ADDI_X0_X0_0
        assert not bool(observed.is_rvc)
        assert env.monitor.exception_mark_count == 0
    else:
        assert uncache._wait_for_monitor_exception(env)
        assert env.monitor.exception_mark_count > 0
        _assert_target_exception(
            cfvec_records,
            pc=pc,
            expected_bit=(
                _INSTRUCTION_ACCESS_FAULT_BIT
                if fault in {"corrupt_and_denied", "denied"}
                else _HARDWARE_ERROR_BIT
            ),
        )
    stats = env.uncache_agent.get_stats()
    assert stats.get("request_addrs", []).count(first_beat) == 1
    assert stats.get("request_addrs", []).count(second_beat) == 1
    assert stats["request_addrs"].index(first_beat) < stats["request_addrs"].index(second_beat)
    assert int(stats.get("corrupt_resp_count", 0)) == int(fault in {"corrupt", "corrupt_and_denied"})
    assert int(stats.get("denied_resp_count", 0)) == int(fault in {"denied", "corrupt_and_denied"})
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.parametrize(
    "fault",
    [
        pytest.param({"corrupt": 1}, id="corrupt", marks=pytest.mark.funcov_bins("BIN-1100")),
        pytest.param(
            {"corrupt": 1, "denied": 1}, id="corrupt-and-denied",
            marks=pytest.mark.funcov_bins("BIN-1099", "BIN-1100"),
        ),
        pytest.param({"denied": 1}, id="denied", marks=pytest.mark.funcov_bins("BIN-1099")),
    ],
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_single_beat_d_response_fault_is_reported(env, fault: dict[str, int]):
    scenario_key = "zhaoxinran/mmio/single-beat-response-fault"
    ordinal = 2 if not fault.get("corrupt") else int(bool(fault.get("denied")))
    base_seed, seed, rng = scenario_rng(scenario_key, ordinal=ordinal)
    pc = prepare_mmio_cnop_stream(env, scenario_rng(f"{scenario_key}/pc", ordinal=ordinal)[2])
    latency = configure_random_mmio_latency(env, rng)
    cfvec_records = _capture_cfvec_deliveries(env)
    env.uncache_agent.inject_next_response_fault(**fault)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        ordinal=ordinal,
        parameters={
            "pc": pc,
            "fault": fault,
            "latency": latency,
            "expected_path": "single_beat_response_fault",
        },
    )
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert _wait_for_req_delta(env, env.uncache_agent)
    assert _wait_for_resp_delta(env, env.uncache_agent)
    assert uncache._wait_for_monitor_exception(env)
    stats = env.uncache_agent.get_stats()
    assert int(stats.get("corrupt_resp_count", 0)) == int(fault.get("corrupt", 0))
    assert int(stats.get("denied_resp_count", 0)) == int(fault.get("denied", 0))
    assert env.monitor.exception_mark_count > 0
    _assert_target_exception(
        cfvec_records,
        pc=pc,
        expected_bit=(
            _INSTRUCTION_ACCESS_FAULT_BIT if fault.get("denied") else _HARDWARE_ERROR_BIT
        ),
    )
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_branch_instruction_is_delivered_as_control_flow(env):
    scenario_key = "zhaoxinran/mmio/control-flow/branch"
    base_seed, seed, rng = scenario_rng(scenario_key)
    branch = int(0x00000263).to_bytes(4, "little")
    payload = branch + int(uncache._ADDI_X0_X0_0).to_bytes(4, "little")
    payload += int(uncache._CNOP).to_bytes(2, "little") * 128
    pc = load_random_mmio_stream(env, scenario_rng(f"{scenario_key}/pc")[2], payload)
    latency = configure_random_mmio_latency(env, rng)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": pc,
            "latency": latency,
            "payload_sha256": _payload_sha256(payload),
            "expected_path": "branch_control_flow",
        },
    )
    snapshots = capture_mmio_snapshots(env)
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert uncache._wait_for_request_addr(env, pc)
    assert any(
        sample["req_valid"] == 1
        and sample["is_first"] == 1
        and sample["uncache_state"] == uncache._IFU_UNCACHE_INVALID
        for sample in snapshots
    ), {"snapshots": snapshots[-64:]}
    assert any(
        sample["uncache_state"] == uncache._IFU_UNCACHE_SEND_REQ
        for sample in snapshots
    ), {"snapshots": snapshots[-64:]}
    assert uncache._wait_for_observed_pc(env, pc, max_cycles=8000)
    observed = next(
        item for item in env.monitor.observations if int(item.pc) == pc
    )
    assert int(observed.instr) == 0x00000263
    assert not bool(observed.is_rvc)
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_jal_instruction_is_delivered_as_control_flow(env):
    scenario_key = "zhaoxinran/mmio/control-flow/jal"
    base_seed, seed, rng = scenario_rng(scenario_key)
    payload = int(uncache._JAL_X0_PLUS_4).to_bytes(4, "little")
    payload += int(uncache._ADDI_X0_X0_0).to_bytes(4, "little")
    payload += int(uncache._CNOP).to_bytes(2, "little") * 128
    pc = load_random_mmio_stream(env, scenario_rng(f"{scenario_key}/pc")[2], payload)
    latency = configure_random_mmio_latency(env, rng)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": pc,
            "latency": latency,
            "payload_sha256": _payload_sha256(payload),
            "expected_path": "jal_control_flow",
        },
    )
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert uncache._wait_for_request_addr(env, pc)
    assert uncache._wait_for_observed_pc(env, pc, max_cycles=8000)
    observed = next(
        item for item in env.monitor.observations if int(item.pc) == pc
    )
    assert int(observed.instr) == uncache._JAL_X0_PLUS_4
    assert not bool(observed.is_rvc)
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-1094")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_tl_a_backpressure_holds_request_until_accepted(env):
    """Hold every primary and resend A request in a continuous mixed stream."""
    scenario_key = "zhaoxinran/mmio/tl-a-backpressure"
    base_seed, seed, rng = scenario_rng(scenario_key)
    first = rng.choice(("rvc", "rvi"))
    expected, rounds, payload = prepare_mmio_mixed_stream(env, rng, first=first)
    requests = _mixed_stream_requests(expected)
    timings = [
        {
            "latency": rng.randint(1, 8) if index % 2 == 0 else rng.randint(9, 24),
            "hold_cycles": rng.randint(4, 8) if index % 4 < 2 else rng.randint(12, 24),
        }
        for index in range(len(requests))
    ]
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": expected[0][0],
            "first": first,
            "rounds": rounds,
            "expected": expected,
            "request_timings": timings,
            "payload_sha256": _payload_sha256(payload),
            "expected_path": "first_and_subsequent_tl_a_backpressure_then_accept",
        },
    )
    snapshots = []

    def capture(cycle: int, active_env) -> None:
        interface = active_env.uncache_if
        snapshots.append({
            "cycle": int(cycle),
            "valid": int(interface.a_valid.value),
            "ready": int(interface.a_ready.value),
            "payload": (
                int(interface.a_bits_address.value),
                int(interface.a_bits_user_mem_back_type_mm.value),
                int(interface.a_bits_user_mem_page_type_nc.value),
            ),
            "d_valid": int(interface.d_valid.value),
            "ifu_stall": 1 - require_sig(active_env.dut, "Frontend_top.Frontend.inner_ibuffer.allowEnq"),
        })

    # Inputs and settled internals belong to one phase before agent drive.
    env.register_pre_drive_cycle_observer(capture)
    accepted = capture_accepted_mmio_instructions(env)
    agent = env.uncache_agent
    agent.set_a_ready(0)
    uncache._initialize_mmio_fetch(env, reset_vector=expected[0][0])

    for index, ((pc, address, resend), timing) in enumerate(zip(requests, timings)):
        context = {"index": index, "pc": pc, "address": address, "resend": resend, **timing}
        agent.configure(latency=timing["latency"])
        sample_cursor = len(snapshots)
        assert run_until(
            env, lambda: int(env.uncache_if.a_valid.value) == 1, max_cycles=8000
        ), context
        assert agent.req_count == index, context
        assert int(env.uncache_if.a_bits_address.value) == address, context
        hold_cursor = len(snapshots)
        env.step(timing["hold_cycles"])
        held = snapshots[hold_cursor:]
        assert held and all(sample["valid"] == 1 and sample["ready"] == 0 for sample in held), context
        assert all(sample["payload"] == held[0]["payload"] for sample in held), context
        assert held[0]["payload"][0] == address and agent.req_count == index, context

        release_cursor = len(snapshots)
        agent.set_a_ready(None)
        assert run_until(env, lambda: agent.req_count == index + 1, max_cycles=512), context
        agent.set_a_ready(0)
        fires = [sample for sample in snapshots[release_cursor:] if sample["valid"] == sample["ready"] == 1]
        assert len(fires) == 1 and fires[0]["payload"] == held[0]["payload"], context
        if not resend:
            assert fires[0]["ifu_stall"] == 0, context
        assert run_until(env, lambda: agent.resp_count == index + 1, max_cycles=512), context
        env.step(1)  # Include this response in the pre-drive observation window.
        phase_samples = snapshots[sample_cursor:]
        d_cycles = [sample["cycle"] for sample in phase_samples if sample["d_valid"] == 1]
        assert d_cycles and fires[0]["cycle"] < min(d_cycles), {**context, "samples": phase_samples[-32:]}
        if index == 0:
            assert run_until(env, lambda: len(accepted) >= 1, max_cycles=2000), context
    _assert_mixed_stream_complete(env, expected, accepted, requests)
    assert len(accepted) >= 4 * len(rounds) + 2 >= 130
    env.logger.info(
        "MMIO A backpressure stream: rounds=%d instructions=%d requests=%d responses=%d",
        len(rounds), len(accepted), agent.req_count, agent.resp_count,
    )


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_redirect_drops_a_ready_stalled_request(env):
    scenario_key = "zhaoxinran/mmio/redirect-drops-stalled-request"
    base_seed, seed, rng = scenario_rng(scenario_key)
    pc = prepare_mmio_cnop_stream(env, scenario_rng(f"{scenario_key}/pc")[2])
    latency = configure_random_mmio_latency(env, rng)
    target_pc = pc + rng.choice((0x40, 0x60, 0x80, 0xA0))
    env.uncache_agent.set_a_ready(0)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "source_pc": pc,
            "target_pc": target_pc,
            "latency": latency,
            "expected_path": "redirect_cancels_unaccepted_request",
        },
    )
    snapshots = capture_mmio_snapshots(env)
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert uncache._wait_for_uncache_a_valid_addr(env, pc)
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) == 0
    uncache._force_redirect_to(env, target_pc)
    env.step(8)
    assert pc not in env.uncache_agent.get_stats().get("request_addrs", [])
    assert any(
        sample["uncache_state"] == uncache._IFU_UNCACHE_WAIT_RESP
        and sample["tl_a_valid"] == 1
        and sample["tl_a_ready"] == 0
        and sample["backend_redirect"] == 1
        for sample in snapshots
    ), {"snapshots": snapshots[-64:]}

    env.uncache_agent.set_a_ready(None)
    assert uncache._wait_for_request_addr(env, target_pc, max_cycles=8000)
    assert uncache._wait_for_observed_pc(env, target_pc, max_cycles=8000)
    assert not any(int(item.pc) == pc for item in env.monitor.observations)
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_redirect_cancels_wait_last_commit_before_request(env):
    scenario_key = "zhaoxinran/mmio/redirect-cancels-wait-last-commit"
    base_seed, seed, rng = scenario_rng(scenario_key)
    pc = prepare_mmio_cnop_stream(env, scenario_rng(f"{scenario_key}/pc")[2])
    target_pc = pc + rng.choice((0x40, 0x60, 0x80, 0xA0))
    latency = rng.randint(1, 16)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "source_pc": pc,
            "target_pc": target_pc,
            "latency": latency,
            "expected_path": "redirect_cancels_wait_last_commit",
        },
    )
    return _run_mmio_redirect_cancels_wait_last_commit_before_request(
        env,
        pc=pc,
        target_pc=target_pc,
        latency=latency,
    )


@pytest.mark.parametrize(
    "fault,expect_page_recheck",
    [
        pytest.param({"corrupt": 1}, False, id="corrupt", marks=pytest.mark.funcov_bins("BIN-1118")),
        pytest.param({"denied": 1}, True, id="denied"),
        pytest.param(
            {"corrupt": 1, "denied": 1}, False, id="corrupt-and-denied",
            marks=pytest.mark.funcov_bins("BIN-1118"),
        ),
    ],
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_page_tail_first_beat_fault_preserves_resend_contract(
    env, fault: dict[str, int], expect_page_recheck: bool
):
    scenario_key = "zhaoxinran/mmio/page-tail/first-beat-fault"
    ordinal = 2 if fault.get("corrupt") and fault.get("denied") else int(bool(fault.get("denied")))
    base_seed, seed, rng = scenario_rng(scenario_key, ordinal=ordinal)
    pc = prepare_mmio_page_tail_stream(env, scenario_rng(f"{scenario_key}/pc", ordinal=ordinal)[2])
    latency = configure_random_mmio_latency(env, rng)
    first_beat = pc & ~(uncache._UNCACHE_BEAT_BYTES - 1)
    next_page = pc + 2
    prev_half_samples = uncache._register_prev_half_rvi_observer(env)
    cfvec_records = _capture_cfvec_deliveries(env)
    env.uncache_agent.inject_response_fault_at(first_beat, **fault)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        ordinal=ordinal,
        parameters={
            "pc": pc,
            "first_beat": first_beat,
            "next_page": next_page,
            "fault": fault,
            "latency": latency,
            "expect_page_recheck": expect_page_recheck,
            "expected_path": "first_beat_fault_resend_contract",
        },
    )
    uncache._initialize_mmio_fetch(env, reset_vector=pc)

    assert uncache._wait_for_request_addr(env, first_beat, max_cycles=8000)
    assert _wait_for_resp_delta(env, env.uncache_agent)
    stats = env.uncache_agent.get_stats()
    assert int(stats.get("corrupt_resp_count", 0)) == int(fault.get("corrupt", 0))
    assert int(stats.get("denied_resp_count", 0)) == int(fault.get("denied", 0))
    if expect_page_recheck:
        assert uncache._wait_for_request_addr(env, next_page, max_cycles=8000)
        assert uncache._wait_for_observed_pc(env, pc, max_cycles=8000)
        assert env.monitor.exception_mark_count == 0
    else:
        assert uncache._wait_for_monitor_exception(env)
        assert next_page not in env.uncache_agent.get_stats().get("request_addrs", [])
        env.step(32)
        stats = env.uncache_agent.get_stats()
        fault_response_samples = [
            sample for sample in prev_half_samples
            if sample["last_response_addr"] == first_beat
        ]
        assert stats.get("request_addrs", []).count(first_beat) == 1
        assert env.monitor.exception_mark_count > 0
        assert fault_response_samples
        assert not any(int(sample["need_resend"]) for sample in fault_response_samples)
        assert not any(
            int(sample["s0"]) or int(sample["s1"]) or int(sample["s2"])
            for sample in fault_response_samples
        )
        _assert_target_exception(
            cfvec_records,
            pc=pc,
            expected_bit=(
                _INSTRUCTION_ACCESS_FAULT_BIT if fault.get("denied") else _HARDWARE_ERROR_BIT
            ),
        )
    assert not env.monitor.get_errors()
    assert not env.get_errors()
