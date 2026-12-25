from __future__ import annotations

import os

import pytest

from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend

from env.support import record_scenario, scenario_rng
from tests.py.support.cfvec import iter_valid_cfvec_slots, read_cfvec_exception_bits
from tests.py.support.dut_support import read_dut_signal, run_until
from tests.py.support.icache_mainpipe import (
    initialize_cacheable_stream,
    register_mainpipe_observer,
)
from tests.py.support.translation_faults import _capture_cfvec_deliveries
from tests.py.ifu.support import exception_entry


_CNOP = 0x0001
_ADDI_X0_X0_0 = 0x0000_0013
_TRIGGER_DEBUG_MODE = 1
_INSTRUCTION_ACCESS_FAULT_BIT = 1
_HARDWARE_ERROR_BIT = 19
_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


def _require_dut_signal(env, name: str):
    signal = getattr(env.dut, name, None)
    assert signal is not None, {"missing_dut_signal": name}
    return signal


def _capture_backend_exception_state(env) -> list[dict]:
    records: list[dict] = []

    def capture(cycle: int, active_env) -> None:
        observe = active_env.backend_cfvec_if
        for slot in iter_valid_cfvec_slots(observe):
            exception_bits = read_cfvec_exception_bits(observe, slot)
            records.append(
                {
                    "cycle": int(cycle),
                    "slot": slot,
                    "pc": active_env.observed_cfvec_pc(slot),
                    "ftq_flag": int(observe.cfvec_ftq_ptr_flag[slot].value),
                    "ftq_value": int(observe.cfvec_ftq_ptr_value[slot].value),
                    "exception_bits": exception_bits,
                }
            )

    env.register_cycle_observer(capture)
    return records


def _capture_backend_cfvec_cycles(
    env, *, include_trigger: bool = False
) -> dict[int, list[dict]]:
    records: dict[int, list[dict]] = {}

    def capture(cycle: int, active_env) -> None:
        observe = active_env.backend_cfvec_if
        slots: list[dict] = []
        for slot in iter_valid_cfvec_slots(observe):
            trigger = 0
            if include_trigger:
                trigger = int(
                    _require_dut_signal(
                        active_env, f"io_backend_cfVec_{slot}_bits_trigger"
                    ).value
                )
            slots.append(
                {
                    "slot": slot,
                    "pc": active_env.observed_cfvec_pc(slot),
                    "instr": int(observe.cfvec_instr[slot].value),
                    "is_rvc": bool(observe.cfvec_is_rvc[slot].value),
                    "trigger": trigger,
                    "exception_bits": read_cfvec_exception_bits(observe, slot),
                }
            )
        records[int(cycle)] = slots

    env.register_cycle_observer(capture)
    return records


def _configure_frontend_execute_trigger(env, pc: int) -> None:
    prefix = "io_csrCtrl_frontendTrigger_"
    values = {
        f"{prefix}tUpdate_bits_addr": 0,
        f"{prefix}tUpdate_bits_tdata_matchType": 0,
        f"{prefix}tUpdate_bits_tdata_select": 0,
        f"{prefix}tUpdate_bits_tdata_action": _TRIGGER_DEBUG_MODE,
        f"{prefix}tUpdate_bits_tdata_chain": 0,
        f"{prefix}tUpdate_bits_tdata_tdata2": int(pc),
        f"{prefix}tEnableVec_0": 1,
        f"{prefix}tEnableVec_1": 0,
        f"{prefix}tEnableVec_2": 0,
        f"{prefix}tEnableVec_3": 0,
        f"{prefix}debugMode": 0,
        f"{prefix}triggerCanRaiseBpExp": 0,
    }
    for name, value in values.items():
        _require_dut_signal(env, name).value = int(value)
    valid_name = f"{prefix}tUpdate_valid"
    _require_dut_signal(env, valid_name).value = 1


@pytest.mark.parametrize("fault_line", ["first", "second"])
@pytest.mark.parametrize(
    "fault,expected_denied",
    [
        pytest.param({"corrupt": 1}, 0, id="corrupt"),
        pytest.param({"denied": 1}, 1, id="corrupt-and-denied"),
    ],
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_cacheable_cross64_refill_fault_delivery(
    env,
    fault_line: str,
    fault: dict[str, int],
    expected_denied: int,
) -> None:
    scenario_label = f"cross64/{fault_line}/{expected_denied}"
    base_seed, seed, rng = scenario_rng(scenario_label)
    latency = rng.randint(8, 20)
    pc = exception_entry(rng, "cross64").pc
    first_line = pc & ~0x3F
    second_line = first_line + 0x40
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": pc,
            "fault_line": fault_line,
            "latency": latency,
            "expected_denied": expected_denied,
            "expected_path": "cross64_refill_fault",
        },
    )
    target_line = first_line if fault_line == "first" else second_line
    clean_line = second_line if fault_line == "first" else first_line
    samples = register_mainpipe_observer(env)
    backend_records = _capture_backend_exception_state(env)
    env.icache_agent.inject_response_fault_at(target_line, **fault)
    initialize_cacheable_stream(
        env,
        pc,
        latency=latency,
        samples=samples,
    )

    assert run_until(
        env,
        lambda: {
            int(record["address"])
            for record in env.icache_agent.get_stats().get("request_records", [])
        }.issuperset({first_line, second_line}),
        max_cycles=6000,
    ), env.icache_agent.get_stats()
    expected_icache_exception = 3 if expected_denied else 5
    expected_exception_bit = (
        _INSTRUCTION_ACCESS_FAULT_BIT if expected_denied else _HARDWARE_ERROR_BIT
    )
    assert run_until(
        env,
        lambda: any(
            sample["to_ifu_valid"] == 1
            and sample["to_ifu_exception"] == expected_icache_exception
            for sample in samples
        ),
        max_cycles=2000,
    ), {"samples": samples[-64:], "icache": env.icache_agent.get_stats()}
    assert run_until(
        env,
        lambda: any(
            record["pc"] == pc
            and record["exception_bits"] == (expected_exception_bit,)
            for record in backend_records
        ),
        max_cycles=2000,
    ), {"backend_records": backend_records, "samples": samples[-64:]}

    stats = env.icache_agent.get_stats()
    request_addrs = [
        int(record["address"])
        for record in stats.get("request_records", [])
        if int(record["address"]) in {first_line, second_line}
    ]
    assert request_addrs.index(first_line) < request_addrs.index(second_line)
    fault_responses = [
        record
        for record in stats.get("response_records", [])
        if int(record["address"]) == target_line
        and int(record["corrupt"]) == 1
        and int(record["denied"]) == expected_denied
    ]
    clean_responses = [
        record
        for record in stats.get("response_records", [])
        if int(record["address"]) == clean_line
        and int(record["corrupt"]) == 0
        and int(record["denied"]) == 0
    ]
    assert {int(record["beat_idx"]) for record in fault_responses} == {0, 1}
    assert {int(record["beat_idx"]) for record in clean_responses} == {0, 1}
    target_records = [
        record for record in backend_records if int(record["pc"]) == pc
    ]
    assert target_records
    assert all(
        record["exception_bits"] == (expected_exception_bit,) for record in target_records
    ), target_records
    assert len({(record["ftq_flag"], record["ftq_value"]) for record in target_records}) == 1
    assert int(stats["corrupt_resp_count"]) == 1
    assert int(stats["denied_resp_count"]) == expected_denied
    assert env.monitor.exception_mark_count > 0
    assert not env.monitor.get_errors()
    assert not env.get_errors()
    if fault_line == "second":
        _check_refill_over_illegal_rvc(env, first_line, fault, expected_denied)


def _check_refill_over_illegal_rvc(env, line, fault, expected_denied):
    # Start a new fetch with an illegal halfword in the clean bank.
    label = "cross64/second/illegal-rvc"
    base_seed, seed, rng = scenario_rng(label)
    pc = line + 0x36
    latency = rng.randint(8, 20)
    record_scenario(env, label, base_seed=base_seed, seed=seed, parameters={
        "pc": pc, "latency": latency, "fault": fault, "fault_address": line + 64,
    })
    start = len(env.icache_agent.response_records)
    env.load_program(bytes(2) + _ADDI_X0_X0_0.to_bytes(4, "little") * 128, pc)
    env.icache_agent.configure(hit_latency=latency, miss_latency=latency, miss_rate=1.0, seed=seed)
    env.icache_agent.inject_response_fault_at(line + 64, **fault)
    env.initialize(reset_vector=pc, bare_mode=True)
    env.monitor.clear()
    env.monitor.set_expected_pc(pc)
    conflicts = []

    def observe(cycle, active):
        def read(name):
            return read_dut_signal(active, f"Frontend_top.Frontend.inner_ifu.{name}", required=True, wide=True)

        if not (read("io_toIBuffer_valid") and read("io_toIBuffer_ready")):
            return
        if read("s2_fetchBlock_0_startVAddr_addr") << 1 == pc:
            assert read("s2_icacheMeta_0_exception_value") == (3 if expected_denied else 5)
            assert read("s2_rvcExceptionMask") & (1 << read("s2_alignShiftNum"))
            conflicts.append(cycle)

    env.register_pre_drive_cycle_observer(observe)
    accepted = _capture_cfvec_deliveries(env, accepted_only=True)
    assert run_until(env, lambda: bool(accepted), max_cycles=6000), env.icache_agent.get_stats()
    assert len(conflicts) == 1, (conflicts, accepted)
    first = accepted[0]
    bit = _INSTRUCTION_ACCESS_FAULT_BIT if expected_denied else _HARDWARE_ERROR_BIT
    assert first["pc"] == pc and first["exception_bits"] == (bit,), first
    assert not first["cross_page"]
    assert len(accepted) == 1, accepted
    responses = env.icache_agent.get_stats()["response_records"][start:]
    for address in (line, line + 64):
        beats = [beat for beat in responses if beat["address"] == address]
        assert {beat["beat_idx"] for beat in beats} == {0, 1}, beats
        assert all(beat["corrupt"] == int(address != line) for beat in beats), beats
        assert all(beat["denied"] == (expected_denied if address != line else 0) for beat in beats), beats
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
def test_cacheable_illegal_rvc_is_followed_by_clean_legal_delivery(env) -> None:
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    latency = rng.randint(8, 20)
    illegal_pc = exception_entry(rng, "illegal_rvc").pc
    base = illegal_pc - 0x3E
    legal_pc = base + 0x40
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": illegal_pc,
            "latency": latency,
            "expected_path": "illegal_rvc_then_clean_delivery",
        },
    )
    payload = bytearray(_CNOP.to_bytes(2, "little") * 96)
    payload[0x3E:0x40] = b"\x00\x00"
    env.load_program(bytes(payload), base)
    env.icache_agent.configure(
        hit_latency=latency,
        miss_latency=latency,
        miss_rate=1.0,
        seed=seed,
    )
    cfvec_cycles = _capture_backend_cfvec_cycles(env)
    initialize_frontend(env, FrontendInitConfig(reset_vector=base, bare_mode=True, reset_cycles=20))
    env.monitor.clear()
    env.monitor.set_expected_pc(base)

    def consecutive_illegal_then_legal() -> bool:
        for cycle, current in cfvec_cycles.items():
            previous = cfvec_cycles.get(cycle - 1, [])
            if not any(
                record["pc"] == illegal_pc
                and record["is_rvc"]
                and record["exception_bits"] == (2,)
                for record in previous
            ):
                continue
            if any(
                record["pc"] == legal_pc
                and record["instr"] == _ADDI_X0_X0_0
                and record["is_rvc"]
                and not record["exception_bits"]
                for record in current
            ):
                return True
        return False

    assert run_until(
        env,
        consecutive_illegal_then_legal,
        max_cycles=6000,
    ), {
        "cfvec_cycles": list(cfvec_cycles.items())[-64:],
        "icache": env.icache_agent.get_stats(),
    }
    legal_cycle = next(
        cycle
        for cycle, current in cfvec_cycles.items()
        if any(
            record["pc"] == legal_pc
            and record["instr"] == _ADDI_X0_X0_0
            and record["is_rvc"]
            and not record["exception_bits"]
            for record in current
        )
        and any(
            record["pc"] == illegal_pc
            and record["is_rvc"]
            and record["exception_bits"] == (2,)
            for record in cfvec_cycles.get(cycle - 1, [])
        )
    )
    assert all(
        2 not in record["exception_bits"] for record in cfvec_cycles[legal_cycle]
    ), cfvec_cycles[legal_cycle]
    illegal_records = [
        record
        for cycle in cfvec_cycles.values()
        for record in cycle
        if record["pc"] == illegal_pc
    ]
    assert illegal_records
    assert all(
        record["is_rvc"] and record["exception_bits"] == (2,)
        for record in illegal_records
    ), illegal_records
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) == 0
    assert env.monitor.exception_mark_count > 0
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_cacheable_execute_pc_trigger_is_delivered_to_cfvec(env) -> None:
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    latency = rng.randint(8, 20)
    pc = exception_entry(rng, "trigger").pc
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "pc": pc,
            "latency": latency,
            "expected_path": "execute_trigger_delivery",
        },
    )
    samples = _capture_backend_cfvec_cycles(env, include_trigger=True)
    initialize_cacheable_stream(env, pc, latency=latency)
    _configure_frontend_execute_trigger(env, pc)
    env.step(2)
    _require_dut_signal(
        env, "io_csrCtrl_frontendTrigger_tUpdate_valid"
    ).value = 0

    def target_triggered() -> bool:
        return any(
            record["pc"] == pc
            and record["trigger"] == _TRIGGER_DEBUG_MODE
            for cycle in samples.values()
            for record in cycle
        )

    assert run_until(env, target_triggered, max_cycles=6000), {
        "cfvec_cycles": list(samples.items())[-64:],
        "icache": env.icache_agent.get_stats(),
    }
    target_records = [
        record
        for cycle in samples.values()
        for record in cycle
        if record["pc"] == pc
    ]
    assert target_records
    assert all(
        record["trigger"] == _TRIGGER_DEBUG_MODE
        and record["instr"] == _ADDI_X0_X0_0
        and not record["is_rvc"]
        and not record["exception_bits"]
        for record in target_records
    )
    assert all(
        record["trigger"] != _TRIGGER_DEBUG_MODE
        for cycle in samples.values()
        for record in cycle
        if record["pc"] != pc
    )
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) == 0
    assert env.monitor.exception_mark_count == 0
    assert not env.monitor.get_errors()
    assert not env.get_errors()
