from __future__ import annotations

import hashlib
import os

import pytest

from env.core.transactions import BackendRedirectClass
from env.funcov.py.ifu import mmio_nc_owner_funcov as owner_funcov
from env.model.golden_trace import GoldenTrace
from env.runtime.frontend_init import FrontendInitConfig
from env.support import record_scenario, require_sig, scenario_rng
from tests.py.support.dut_support import _wait_for_resp_delta, run_until
from tests.py.support import uncache_scenarios as uncache
from tests.py.support.translation_faults import _capture_cfvec_deliveries
from tests.py.mmio.support import (
    capture_accepted_mmio_instructions,
    configure_random_mmio_latency,
    load_mmio_payload as _load_mmio_payload,
    mmio_non_crossing_rvi_stream,
    prepare_mmio_lifecycle_stream,
    prepare_mmio_page_tail_stream,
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


@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_rvi_non_tail_8b_offsets_deliver_instruction(env):
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    _, layout_seed, layout_rng = scenario_rng(f"{scenario_label}/pc", base_seed=base_seed)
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
        scenario_label,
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
    assert len(target_pcs) >= 2048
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
    assert not env.get_errors()
    env.logger.info("MMIO non-tail stream: checked_instructions=%d checked_rvi=%d pages=%d",
                    len(trace) - 1, len(target_pcs), len(images))


@pytest.mark.parametrize("first", ("rvc", "rvi", "branch", "jal", "jalr"))
@pytest.mark.funcov_bins(
    "BIN-1094", "BIN-1099", "BIN-1100", "BIN-1108", "BIN-1109",
    "BIN-1110", "BIN-1112", "BIN-1113",
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_mmio_fetch_stream(env, first):
    """Vary request, response, delivery and recovery stages without resetting."""
    scenario_label = f"lifecycle/{first}"
    base_seed, seed, rng = scenario_rng(scenario_label)
    plan = prepare_mmio_lifecycle_stream(env, rng, first=first)
    record_scenario(env, scenario_label, base_seed=base_seed, seed=seed, parameters=plan)
    agent = env.uncache_agent
    accepted = capture_accepted_mmio_instructions(env)
    cfvec = _capture_cfvec_deliveries(env)
    samples = []
    owner_samples = []
    owner_enabled = True

    def before_drive(cycle, active_env):
        interface = active_env.uncache_if
        samples.append({
            "cycle": int(cycle), "valid": int(interface.a_valid.value), "ready": int(interface.a_ready.value),
            "payload": (int(interface.a_bits_address.value), int(interface.a_bits_user_mem_back_type_mm.value),
                        int(interface.a_bits_user_mem_page_type_nc.value)),
            "d_valid": int(interface.d_valid.value), "d_corrupt": int(interface.d_bits_corrupt.value),
            "d_denied": int(interface.d_bits_denied.value),
            "ifu_stall": 1 - require_sig(active_env.dut, "Frontend_top.Frontend.inner_ibuffer.allowEnq"),
        })

    def after_drive(cycle, active_env):
        if owner_enabled:
            sample = owner_funcov._snapshot(None, active_env.dut)
            owner_samples.append({"cycle": int(cycle), **sample})

    env.register_pre_drive_cycle_observer(before_drive)
    env.register_cycle_observer(after_drive)
    expected = []
    expected_requests = []
    faults = {}
    instruction_requests = {}
    timing_classes = set()
    delivery_holds = set()
    discarded_requests = 0
    default_empty = env.backend_model.backend_empty_for_dut
    default_commit_delay = (env.backend_model.commit_min_delay, env.backend_model.commit_max_delay)

    def transfer(address, timing, fault=None, *, resend=False, block_commit=False, hold_delivery=False):
        fault = fault or {"corrupt": 0, "denied": 0}
        index = agent.req_count
        assert index == agent.resp_count and not agent.pending, {"address": address, "stats": agent.get_stats()}
        agent.configure(latency=timing["latency"])
        payload = (address, 0, 0)
        if timing["hold_cycles"]:
            assert run_until(env, lambda: int(env.uncache_if.a_valid.value) == 1, max_cycles=8000), {"address": address}
            assert int(env.uncache_if.a_bits_address.value) == address
            held_cursor = len(samples)
            env.step(timing["hold_cycles"])
            assert all(s["valid"] == 1 and s["ready"] == 0 and s["payload"] == payload for s in samples[held_cursor:])
        assert agent.req_count == index
        if fault["corrupt"] or fault["denied"]:
            agent.inject_response_fault_at(address, **fault)
        fire_cursor = len(samples)
        agent.set_a_ready(None)
        assert run_until(
            env, lambda: agent.req_count == index + 1,
            max_cycles=8000 if timing["hold_cycles"] == 0 else 512,
        ), {
            "address": address, "samples": samples[-4:], "owner": owner_samples[-2:],
            "backend": env.backend_model.get_stats(),
            "queue": [(entry.pc, entry.ftq_flag, entry.ftq_value, entry.rob_commit_state)
                      for entry in list(env.backend_model._cfvec_queue)[-8:]],
            "pending": [(entry.ftq_flag, entry.ftq_value, entry.commit_ready_cycle)
                        for entry in list(env.backend_model.ftq_entries)[-8:]],
        }
        agent.set_a_ready(0)
        if hold_delivery:
            env.backend_model.set_can_accept(0)
        if block_commit:
            env.backend_model.commit_min_delay = env.backend_model.commit_max_delay = 1000
            env.backend_model.backend_empty_for_dut = lambda: 0
        fires = [s for s in samples[fire_cursor:] if s["valid"] == s["ready"] == 1]
        assert len(fires) == 1 and fires[0]["payload"] == payload, {"address": address, "fires": fires}
        if not resend:
            assert fires[0]["ifu_stall"] == 0, {"address": address, "fire": fires[0]}
        assert agent.request_addrs[-1] == address
        expected_requests.append(address)
        hold = timing["hold_cycles"]
        timing_classes.add((timing["latency"] <= 8, 0 if hold == 0 else 1 if hold <= 8 else 2))
        assert run_until(env, lambda: agent.resp_count == index + 1, max_cycles=512), {"address": address}
        env.step(1)
        responses = [s for s in samples[fire_cursor:] if s["d_valid"] == 1]
        assert responses and all(s["d_corrupt"] == fault["corrupt"] and s["d_denied"] == fault["denied"] for s in responses)
        assert fires[0]["cycle"] < min(s["cycle"] for s in responses), {"address": address, "responses": responses}
        return index

    def complete(instruction, *, fault=None, fault_beat=0, block_commit=False):
        pc, is_rvc = instruction["pc"], instruction["is_rvc"]
        accepted_before = len(accepted)
        fault = fault or {"corrupt": 0, "denied": 0}
        error = bool(fault["corrupt"] or fault["denied"])
        before_corrupt, before_denied = agent.corrupt_resp_count, agent.denied_resp_count
        delivery_hold = instruction["delivery_hold_cycles"]
        delivery_holds.add(0 if delivery_hold == 0 else 1 if delivery_hold <= 8 else 2)
        for beat, timing in enumerate(instruction["timings"]):
            if beat and fault_beat == 0 and fault["corrupt"]:
                break
            request = transfer((pc & ~7) + beat * 8, timing, fault if beat == fault_beat else None,
                               resend=bool(beat), block_commit=(
                                   block_commit and beat == len(instruction["timings"]) - 1
                                   or error and beat == fault_beat
                               ),
                               hold_delivery=bool(delivery_hold) and beat == 0)
            if beat == 0:
                instruction_requests[pc] = request
        env.step(instruction["delivery_hold_cycles"])
        if delivery_hold:
            assert len(accepted) == accepted_before, {"pc": pc, "accepted_while_stalled": accepted[accepted_before:]}
            env.backend_model.set_can_accept(1)
        if error:
            bit = _INSTRUCTION_ACCESS_FAULT_BIT if fault["denied"] else _HARDWARE_ERROR_BIT
            assert run_until(env, lambda: any(r["pc"] == pc and r["exception_bits"] for r in cfvec), max_cycles=2000), {"pc": pc}
            _assert_target_exception(cfvec, pc=pc, expected_bit=bit)
            faults[pc] = bit
            expected.append((pc, None, None))
        else:
            expected.append((pc, instruction["instruction"], is_rvc))
        assert run_until(env, lambda: len(accepted) >= len(expected), max_cycles=2000), {"pc": pc, "accepted": accepted[-8:]}
        assert len(accepted) == len(expected) and [item[0] for item in accepted] == [item[0] for item in expected], {
            "pc": pc, "expected": expected[-8:], "accepted": accepted[-8:], "errors": env.get_errors(),
        }
        if not error:
            assert accepted[-1] == expected[-1], {"expected": expected[-1], "observed": accepted[-1]}
            assert all(not r["exception_bits"] for r in cfvec if r["pc"] == pc)
        assert agent.corrupt_resp_count - before_corrupt == fault["corrupt"]
        assert agent.denied_resp_count - before_denied == fault["denied"]
        return error

    def await_recovery(target_pc, guard_addr, timing):
        nonlocal discarded_requests
        # An old entry may still hold an unaccepted A payload after IFU flush.
        # Its response must drain without becoming an instruction delivery.
        assert run_until(env, lambda: int(env.uncache_if.a_valid.value) == 1, max_cycles=8000), {
            "target": target_pc, "backend": env.backend_model.get_stats(),
            "queue": [(entry.pc, entry.ftq_flag, entry.ftq_value, entry.rob_commit_state)
                      for entry in list(env.backend_model._cfvec_queue)[-8:]],
            "pending": [(entry.ftq_flag, entry.ftq_value, entry.commit_ready_cycle)
                        for entry in list(env.backend_model.ftq_entries)[-8:]],
        }
        address = int(env.uncache_if.a_bits_address.value)
        if address != target_pc & ~7:
            assert address == guard_addr, {"target": target_pc, "unexpected_old_request": address, "guard": guard_addr}
            transfer(address, timing)
            discarded_requests += 1
        assert agent.req_count == agent.resp_count and not agent.pending

    def handoff(instruction, target_pc):
        source_instruction = instruction if instruction is not None else plan["boot"][-1]
        if instruction is not None:
            complete(instruction, block_commit=True)
        source_pc = source_instruction["pc"]
        source = next(entry for entry in env.backend_model._cfvec_queue if int(entry.pc) == source_pc)
        env.backend_model.inject_redirect_from_cfvec(
            source_pc=source_pc, source_ftq_flag=int(source.ftq_flag), source_ftq_value=int(source.ftq_value),
            source_ftq_offset=int(source.ftq_offset), target_pc=target_pc, reason="mmio_random_jal_handoff",
            redirect_class=BackendRedirectClass.CONTROL_FLOW, delay_cycles=0,
        )
        env.step(8)
        env.backend_model.backend_empty_for_dut = default_empty
        env.backend_model.commit_min_delay, env.backend_model.commit_max_delay = default_commit_delay
        await_recovery(target_pc, (source_pc + 4) & ~7, source_instruction["timings"][0])

    agent.set_a_ready(0)
    entry_cancel = plan["entry_cancel"]
    uncache._initialize_mmio_fetch(env, reset_vector=entry_cancel["pc"])
    assert uncache._wait_for_uncache_a_valid_addr(env, entry_cancel["pc"] & ~7, max_cycles=8000)
    env.step(entry_cancel["timings"][0]["hold_cycles"])
    assert agent.req_count == 0
    uncache._force_redirect_to(env, plan["boot"][0]["pc"])
    env.step(8)
    assert agent.req_count == 0
    assert any(s["uncache_state"] == uncache._IFU_UNCACHE_WAIT_RESP and s["tl_a_valid"] == 1
               and s["tl_a_ready"] == 0 and s["backend_redirect"] == 1 for s in owner_samples)
    await_recovery(plan["boot"][0]["pc"], entry_cancel["pc"] & ~7, entry_cancel["timings"][0])
    assert not accepted
    for instruction in plan["boot"]:
        complete(instruction)
    assert any(s["req_valid"] == s["is_first"] == 1 and s["uncache_state"] == uncache._IFU_UNCACHE_INVALID for s in owner_samples)
    assert any(s["uncache_state"] == uncache._IFU_UNCACHE_SEND_REQ for s in owner_samples)
    if first == "jalr":
        assert env.branch_checker.get_stats()["by_type"]["jump_indirect"] >= 1
    owner_enabled = False
    handoff(plan["boot_handoff"], plan["rounds"][0]["prefix"][0]["pc"])

    for round_index, parameters in enumerate(plan["rounds"]):
        target = parameters["target"]
        pc = target["pc"]
        next_instructions = plan["rounds"][round_index + 1]["prefix"] if round_index + 1 < len(plan["rounds"]) else plan["finish"]
        next_pc = next_instructions[0]["pc"]
        owner_enabled = False
        owner_cursor = len(owner_samples)
        request_before = agent.req_count
        for index, instruction in enumerate(parameters["prefix"]):
            owner_enabled = parameters["action"] != "complete" and index == len(parameters["prefix"]) - 1
            complete(instruction, block_commit=parameters["action"] == "cancel_commit" and index == len(parameters["prefix"]) - 1)
        count = agent.req_count
        if parameters["action"] == "cancel_commit":
            assert run_until(env, lambda: owner_samples[-1]["uncache_state"] == uncache._IFU_UNCACHE_WAIT_LAST_COMMIT, max_cycles=2000)
            env.step(target["timings"][0]["hold_cycles"])
            assert agent.req_count == count
            source_pc = parameters["prefix"][-1]["pc"]
            source = next(entry for entry in env.backend_model._cfvec_queue if int(entry.pc) == source_pc)
            env.backend_model.inject_redirect_from_cfvec(
                source_pc=source_pc, source_ftq_flag=int(source.ftq_flag), source_ftq_value=int(source.ftq_value),
                source_ftq_offset=int(source.ftq_offset), target_pc=next_pc, reason="mmio_random_commit_cancel",
                redirect_class=BackendRedirectClass.MEMORY_VIOLATION, delay_cycles=0,
            )
            env.step(8)
            overlap = owner_samples[owner_cursor:]
            assert any(s["uncache_state"] == uncache._IFU_UNCACHE_WAIT_LAST_COMMIT and s["backend_redirect"] == 1 for s in overlap)
            assert any(s["uncache_state"] == uncache._IFU_UNCACHE_WAIT_LAST_COMMIT and s["ifu_flush"] == 1 for s in overlap)
            assert agent.req_count == count
            env.backend_model.backend_empty_for_dut = default_empty
            env.backend_model.commit_min_delay, env.backend_model.commit_max_delay = default_commit_delay
            await_recovery(next_pc, pc & ~7, target["timings"][0])
        else:
            error = complete(
                target, fault=parameters["fault"], fault_beat=parameters["fault_beat"],
            )
            if error:
                count = agent.req_count
                # Keep ready asserted so an illegal follow-up cannot hide behind TB backpressure.
                agent.set_a_ready(None)
                env.step(parameters["quiet_cycles"])
                agent.set_a_ready(0)
                assert agent.req_count == agent.resp_count == count and not agent.pending, parameters
                source = next(entry for entry in env.backend_model._cfvec_queue if int(entry.pc) == pc)
                env.backend_model.inject_redirect_from_cfvec(
                    source_pc=pc, source_ftq_flag=int(source.ftq_flag), source_ftq_value=int(source.ftq_value),
                    source_ftq_offset=int(source.ftq_offset), target_pc=next_pc, reason="mmio_random_fault_recovery",
                    redirect_class=BackendRedirectClass.TRAP_HANDLER, level=1, delay_cycles=0,
                )
                env.step(8)
                env.backend_model.backend_empty_for_dut = default_empty
                env.backend_model.commit_min_delay, env.backend_model.commit_max_delay = default_commit_delay
                await_recovery(next_pc, (pc + (2 if target["is_rvc"] else 4)) & ~7, target["timings"][0])
            else:
                handoff(parameters["handoff"], next_pc)
        owner_enabled = False
        if (round_index + 1) % 8 == 0:
            env.logger.info("MMIO lifecycle progress: rounds=%d/%d requests=%d", round_index + 1, len(plan["rounds"]), agent.req_count)
        assert agent.req_count > request_before and agent.req_count == agent.resp_count
        assert not env.monitor.get_errors(), parameters
        assert not env.get_errors(), parameters

    for instruction in plan["finish"]:
        complete(instruction)
    assert agent.req_count == agent.resp_count == len(expected_requests)
    assert agent.request_addrs == agent.response_addrs == expected_requests
    assert not agent.pending and not agent.response_faults_by_addr
    assert len(accepted) == len(expected) >= 64 * len(plan["rounds"]) >= 2048
    assert [item[0] for item in accepted] == [item[0] for item in expected]
    assert all(observed == reference for observed, reference in zip(accepted, expected) if reference[0] not in faults)
    assert {r["pc"] for r in cfvec if r["exception_bits"]} == set(faults)
    deliveries = {}
    for item in env.monitor.observations:
        deliveries.setdefault(int(item.pc), int(item.cycle))
    tail_checks = 0
    for pc, _, is_rvc in expected[:-1]:
        if is_rvc and pc % 8 == 6:
            request_index = instruction_requests[pc]
            assert agent.request_records[request_index + 1]["cycle"] > deliveries[pc], {"pc": pc}
            tail_checks += 1
    assert tail_checks >= 4
    assert timing_classes == {(short, hold) for short in (False, True) for hold in (0, 1, 2)}
    assert delivery_holds == {0, 1, 2}
    assert not env.monitor.get_errors()
    assert not env.get_errors()
    env.logger.info(
        "MMIO lifecycle: rounds=%d instructions=%d faults=%d tail_checks=%d requests=%d responses=%d discarded=%d",
        len(plan["rounds"]), len(accepted), len(faults), tail_checks, agent.req_count, agent.resp_count, discarded_requests,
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
    scenario_label = "stimulus"
    ordinal = 2 if fault.get("corrupt") and fault.get("denied") else int(bool(fault.get("denied")))
    base_seed, seed, rng = scenario_rng(scenario_label, ordinal=ordinal)
    pc = prepare_mmio_page_tail_stream(env, scenario_rng(f"{scenario_label}/pc", ordinal=ordinal)[2])
    latency = configure_random_mmio_latency(env, rng)
    handler = (pc & ~7) - 8 * rng.randint(4, 32)
    first_beat = pc & ~(uncache._UNCACHE_BEAT_BYTES - 1)
    next_page = pc + 2
    prev_half_samples = uncache._register_prev_half_rvi_observer(env)
    cfvec_records = _capture_cfvec_deliveries(env, accepted_only=True)
    env.uncache_agent.inject_response_fault_at(first_beat, **fault)
    record_scenario(
        env,
        scenario_label,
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
            "handler": handler,
            "expected_path": "first_beat_fault_resend_contract",
        },
    )
    uncache._initialize_mmio_fetch(env, reset_vector=pc)
    if not expect_page_recheck:
        # Keep the faulting FTQ entry live through the 32-cycle no-resend window.
        env.backend_model.commit_min_delay = env.backend_model.commit_max_delay = 64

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
        assert env.uncache_agent.request_addrs == [first_beat]
        redirect_requests = []

        def observe_redirect(cycle, active):
            sample = owner_funcov._snapshot(None, active.dut)
            if sample["backend_redirect"] == sample["to_uncache_valid"] == sample["to_uncache_ready"] == 1:
                # InstrUncache takes a halfword address; TL A carries the byte-aligned beat.
                redirect_requests.append((sample["to_uncache_addr"] << 1) & ~7)

        env.register_cycle_observer(observe_redirect)
        uncache._check_page_tail_trap_recovery(
            env, cfvec_records, pc=pc, handler=handler,
            exception_bit=_INSTRUCTION_ACCESS_FAULT_BIT if fault.get("denied") else _HARDWARE_ERROR_BIT,
        )
        # A sequential request accepted on redirect must drain without reaching decode.
        stats = env.uncache_agent.get_stats()
        addresses = stats["request_addrs"]
        assert redirect_requests in ([], [next_page]), redirect_requests
        assert addresses == [first_beat, *redirect_requests, handler], stats
        assert stats["response_addrs"] == addresses, stats
        fault_response_samples = [
            sample for sample in prev_half_samples
            if sample["last_response_addr"] == first_beat
        ]
        assert env.monitor.exception_mark_count > 0
        assert fault_response_samples
        assert not any(int(sample["need_resend"]) for sample in fault_response_samples)
        assert not any(
            int(sample["s0"]) or int(sample["s1"]) or int(sample["s2"])
            for sample in fault_response_samples
        )
    assert not env.monitor.get_errors()
    assert not env.get_errors()
