"""Continuous fetch-fault mixtures and source-bound recovery."""

from __future__ import annotations

import json
import os
from collections import Counter
from itertools import combinations, product
from pathlib import Path

import pytest

from env.core.transactions import BackendRedirectClass
from env.runtime.frontend_init import FrontendInitConfig, PrepareTranslationScenario, initialize_frontend
from env.sequences import TranslationPmpPmaEntry, TranslationPte, TranslationPtwResponseOverride, TranslationScenario
from env.support import PmpPmaConfig, record_scenario, scenario_rng
from env.support.rvc_decoder import expand_rvc
from tests.py.support.dut_support import run_until
from tests.py.support.translation_faults import _capture_cfvec_deliveries, _capture_gpaddr_writes


_FAULTS = {"iaf": (1, "s1_af"), "ipf": (12, "s1_pf"), "igpf": (20, "s2_gpf")}
_PAGE = 0x1000


def _make_plan(rng):
    groups = [kinds for size in (1, 2, 3) for kinds in combinations(_FAULTS, size)]
    rng.shuffle(groups)
    va = rng.randrange(0x8200_0000, 0x8300_0000, 0x40_0000)
    rounds = []
    for kinds in groups:
        # Keep every ordered transition, including repeated faults, mandatory.
        pairs = list(product(kinds, repeat=2))
        rng.shuffle(pairs)
        order = [kind for pair in pairs for kind in pair]
        order.extend(rng.choice(kinds) for _ in range(rng.randint(32, 48) - len(order)))
        for kind in order:
            instructions = []
            for _ in range(rng.randint(32, 64)):
                is_rvc = bool(rng.getrandbits(1))
                raw = ((rng.randint(1, 31) << 7) | (rng.randint(1, 31) << 2) | 1
                       if is_rvc else (rng.randrange(1 << 12) << 20) | 0x13)
                instructions.append((raw, is_rvc))
            fault_pc = va + (2 * len(rounds) + 1) * _PAGE
            pc = fault_pc - sum(2 if rvc else 4 for _, rvc in instructions)
            expected = []
            for raw, rvc in instructions:
                expected.append((pc, expand_rvc(raw) if rvc else raw, rvc))
                pc += 2 if rvc else 4
            rounds.append({
                "combination": "+".join(kinds), "fault": kind, "fault_pc": fault_pc,
                "instructions": instructions, "expected": expected,
                "redirect_delay": rng.randint(2, 12),
                "hold_cycles": rng.randint(0, 16),
            })
    return {"va": va, "pa": 0x8400_0000, "gpa": 0x8800_0000, "rounds": rounds}


@pytest.mark.skipif(os.getenv("TB_ENABLE_DUT_TESTS") != "1", reason="requires real Frontend DUT")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
def test_fetch_fault_mixed_stream(env):
    key = "zhaoxinran/translation/fetch-fault-mixed-stream"
    base_seed, seed, rng = scenario_rng(key)
    plan = _make_plan(rng)
    rounds = plan["rounds"]
    ptw_min, ptw_max = rng.randint(1, 4), rng.randint(8, 24)
    ready_high, ready_low = rng.randint(1, 3), rng.randint(1, 8)
    hit_latency, miss_latency = rng.randint(1, 4), rng.randint(8, 24)
    plan.update(ptw_min=ptw_min, ptw_max=ptw_max, ready_high=ready_high, ready_low=ready_low,
                hit_latency=hit_latency, miss_latency=miss_latency)
    record_scenario(env, key, base_seed=base_seed, seed=seed, parameters=plan)
    overrides = []
    for item in rounds:
        _, field = _FAULTS[item["fault"]]
        patch = ((field, 1),) + ((("s2_entry_v", 0),) if item["fault"] == "igpf" else ())
        for get_gpa in ((0, 1) if item["fault"] == "igpf" else (0,)):
            overrides.append(TranslationPtwResponseOverride(
                vpn=item["fault_pc"] >> 12, s2xlate=3, get_gpa=get_gpa, patch=patch,
            ))
    scenario = TranslationScenario(
        scenario_id="fetch-fault-mixed-stream", va=plan["va"], pa=plan["pa"], gpa=plan["gpa"],
        payload=b"\x13\x00\x00\x00", page_count=2 * len(rounds) + 2,
        s2xlate=3, priv_virt=1, vsatp_asid=5, hgatp_vmid=7,
        s1_pte=TranslationPte(asid=5, vmid=7), s2_pte=TranslationPte(vmid=7),
        ptw_response_latency=ptw_min, ptw_response_latency_max=ptw_max, ptw_response_seed=seed,
        ptw_req_ready_strategy="periodic", ptw_req_ready_high_cycles=ready_high,
        ptw_req_ready_low_cycles=ready_low, ptw_response_overrides=tuple(overrides),
        pmp_entries=(TranslationPmpPmaEntry(
            "pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True), plan["pa"], size=0x40_0000,
        ),),
        pma_entries=(TranslationPmpPmaEntry(
            "pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True),
            plan["pa"], size=0x40_0000,
        ),),
    )
    for item in rounds:
        payload = b"".join(raw.to_bytes(2 if rvc else 4, "little") for raw, rvc in item["instructions"])
        env.load_program(payload, plan["pa"] + item["expected"][0][0] - plan["va"])
    recovery_pc = plan["va"] + 2 * len(rounds) * _PAGE
    env.load_program(b"\x13\x00\x00\x00" * 2048, plan["pa"] + recovery_pc - plan["va"])
    env.icache_agent.configure(hit_latency=hit_latency, miss_latency=miss_latency, miss_rate=0.5, seed=seed)
    deliveries = _capture_cfvec_deliveries(env, accepted_only=True)
    gpaddr_writes = _capture_gpaddr_writes(env)
    ptw_responses = []
    reset_cycles = []
    in_reset = False

    def capture_ptw(cycle, active):
        nonlocal in_reset
        reset = bool(active.dut.reset.value)
        if reset and not in_reset:
            reset_cycles.append(cycle)
        in_reset = reset
        response = active.ptw_agent.last_drive_expectation
        if response is not None:
            ptw_responses.append({"drive_cycle": cycle, **response})

    env.register_cycle_observer(capture_ptw)
    results = []
    completed = False
    try:
        initialize_frontend(env, FrontendInitConfig(
            reset_vector=rounds[0]["expected"][0][0], bare_mode=False,
            after_reset=(PrepareTranslationScenario(scenario, arm=False),),
        ))
        cursor = 0
        for ordinal, item in enumerate(rounds):
            context = {"seed": seed, "round": ordinal, "combination": item["combination"], "fault": item["fault"]}
            env.backend_model.set_can_accept(0)
            env.step(item["hold_cycles"])
            env.backend_model.set_can_accept(1)
            needed = cursor + len(item["expected"]) + 1
            assert run_until(env, lambda: len(deliveries) >= needed or bool(env.get_errors()), max_cycles=4000), context
            assert not env.get_errors(), {**context, "errors": env.get_errors()}
            actual = deliveries[cursor:needed]
            assert [(r["pc"], r["instr"], r["is_rvc"]) for r in actual[:-1]] == item["expected"], {
                **context, "expected": item["expected"], "actual": actual,
            }
            assert all(not r["exception_bits"] for r in actual[:-1]), context
            fault = actual[-1]
            bit, field = _FAULTS[item["fault"]]
            assert fault["pc"] == item["fault_pc"] and fault["exception_bits"] == (bit,), {**context, "actual": fault}
            assert not fault["cross_page"], {**context, "actual": fault}
            assert any(r["vpn"] == item["fault_pc"] >> 12 and r["s2xlate"] == 3
                       and r["get_gpa"] == 0 and r["resp"][field] == 1 for r in ptw_responses), context
            if bit == 20:
                assert any(w["waddr"] == fault["ftq_value"] and w["gpaddr"] == plan["gpa"] + item["fault_pc"] - plan["va"]
                           for w in gpaddr_writes), {**context, "gpaddr_writes": gpaddr_writes[-8:]}
            target = rounds[ordinal + 1]["expected"][0][0] if ordinal + 1 < len(rounds) else recovery_pc
            env.backend_model.set_can_accept(0)
            redirects_before = env.monitor.redirect_count
            env.backend_model.inject_redirect_from_cfvec(
                source_pc=fault["pc"], source_ftq_flag=fault["ftq_flag"], source_ftq_value=fault["ftq_value"],
                source_ftq_offset=fault["ftq_offset"], target_pc=target, reason="mixed-fetch-fault-recovery",
                level=1, redirect_class=BackendRedirectClass.TRAP_HANDLER, delay_cycles=item["redirect_delay"],
            )
            assert run_until(env, lambda: env.monitor.redirect_count > redirects_before, max_cycles=128), context
            env.step(2)
            assert len(deliveries) == needed, {**context, "unexpected_deliveries": deliveries[needed:]}
            results.append({**context, "instructions": len(item["expected"]), "fault_record": fault,
                            "target": target, "redirect_cycle": env.current_cycle})
            cursor = needed
            if (ordinal + 1) % 32 == 0:
                env.logger.info("fault mix progress: rounds=%d/%d checked_instructions=%d",
                                ordinal + 1, len(rounds), sum(r["instructions"] for r in results))
        env.backend_model.set_can_accept(1)
        assert run_until(env, lambda: len(deliveries) >= cursor + 1024 or bool(env.get_errors()), max_cycles=4000)
        recovery = deliveries[cursor:cursor + 1024]
        assert [(r["pc"], r["instr"], r["is_rvc"], r["exception_bits"]) for r in recovery] == [
            (recovery_pc + 4 * index, 0x13, False, ()) for index in range(1024)
        ]
        totals = Counter()
        fault_orders = {}
        for item in results:
            totals[item["combination"]] += item["instructions"]
            fault_orders.setdefault(item["combination"], []).append(item["fault"])
        assert len(totals) == 7 and all(count >= 1024 for count in totals.values()), totals
        for group, order in fault_orders.items():
            assert set(product(group.split("+"), repeat=2)).issubset(zip(order, order[1:])), group
        assert len(reset_cycles) == 1, reset_cycles
        assert not env.get_errors(), env.get_errors()
        completed = True
    finally:
        checked_by_mix = Counter()
        for item in results:
            checked_by_mix[item["combination"]] += item["instructions"]
        Path(env.waveform_path).with_suffix(".fault-mix.json").write_text(json.dumps({
            "completed": completed, "random_scenarios": env.random_scenario_records,
            "completed_fault_rounds": len(results), "planned_fault_rounds": len(rounds),
            "checked_instructions_by_mix": dict(checked_by_mix),
            "checked_recovery_instructions": 1024 if completed else 0,
            "rounds": results, "deliveries": deliveries, "gpaddr_writes": gpaddr_writes,
            "reset_cycles": reset_cycles, "initialization": [item.metadata() for item in env.init_history],
            "translation": env.translation_oracle.get_stats(), "ptw_responses": ptw_responses,
            "icache": env.icache_agent.get_stats(), "ptw": env.ptw_agent.get_stats(), "errors": env.get_errors(),
        }, indent=2) + "\n", encoding="utf-8")
