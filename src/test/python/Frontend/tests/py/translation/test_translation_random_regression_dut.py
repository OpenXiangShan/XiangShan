from __future__ import annotations

import hashlib
import json
import os
from dataclasses import asdict, replace
from pathlib import Path

import pytest

from env.runtime.frontend_init import FrontendInitConfig, InitCallback, initialize_frontend
from env.model.golden_trace import GoldenTrace
from env.sequences import (
    TranslationScenarioBuilder,
    TranslationScenarioRandomizer,
    RunUntilGoldenTraceCompleteSequence,
)
from env.support import record_scenario, scenario_rng
from tests.py.support.dut_support import poll_until
from tests.py.support.translation_scenarios import ptw_responses_complete
from tests.py.support.translation_faults import _capture_cfvec_deliveries
from tests.py.translation.support import make_translation_delivery_scenario, randomize_translation_layout


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


pytestmark = pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)


def _read_int(name: str, default: str) -> int:
    return int(os.getenv(name, default), 0)


def _translation_complete(env) -> bool:
    active = env.translation_oracle.get_active()
    if active is None:
        return False
    if active["expected_path"] == "fault":
        required_gpaddr = next(
            (
                int(item["gpaddr"])
                for item in active["expected_gpaddr_writes"]
                if int(item["page"]) == active["first_fault_page"]
            ),
            None,
        )
        return bool(
            active["fault_seen"]
            and ptw_responses_complete(active, required_only=True)
            and (required_gpaddr is None or any(
                int(write["gpaddr"]) == required_gpaddr for write in active["observed_gpaddr_writes"]
            ))
        )
    expected_cfvec_pages = {
        int(page)
        for page, outcome in zip(
            active["selected_pages"], active["expected_page_outcomes"]
        )
        if bool(outcome.get("ok", False))
    }
    return bool(
        ptw_responses_complete(active, required_only=True)
        and len(active["expected_fetches"]) == len(active["observed_fetch_pas"])
        and expected_cfvec_pages.issubset(active["observed_normal_cfvec_pages"])
        and int(active["observed_normal_cfvec_count"]) >= 2
    )


def _fault_probe_pages(state) -> tuple[int, ...] | None:
    if state.expected_page_outcomes[0]["ok"]:
        return None

    base_vpn = int(state.scenario.va) >> 12
    pages = {0}
    for probe in state.scenario.permission_probes:
        first_page = (int(probe.va) >> 12) - base_vpn
        last_page = ((int(probe.va) + max(1, int(probe.size)) - 1) >> 12) - base_vpn
        pages.update(
            page
            for page in range(first_page, last_page + 1)
            if 0 <= page < len(state.expected_page_outcomes)
        )
    return tuple(sorted(pages))


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_translation_constrained_random_stream_dut(env) -> None:
    seed = _read_int("TB_TRANSLATION_RANDOM_SEED", "0x5a390001")
    count = _read_int("TB_TRANSLATION_RANDOM_COUNT", "6")
    start_ordinal = _read_int("TB_TRANSLATION_RANDOM_START_ORDINAL", "0")
    if count < 1:
        raise ValueError("TB_TRANSLATION_RANDOM_COUNT must be positive")
    if start_ordinal < 0:
        raise ValueError("TB_TRANSLATION_RANDOM_START_ORDINAL must be non-negative")

    plans = []
    for ordinal in range(start_ordinal, start_ordinal + count):
        generated = TranslationScenarioRandomizer(seed).next(ordinal)
        kind = TranslationScenarioRandomizer.kind_for_ordinal(ordinal)
        scenario = randomize_translation_layout(
            env, generated.scenario,
            scenario_label=f"{generated.scenario.scenario_id}/pc",
            stride=0x20_0000 if kind == "superpage" else 0x8000,
        )
        _, delivery_seed, rng = scenario_rng(
            "delivery", base_seed=seed, ordinal=ordinal,
        )
        delivery, expected, holds = make_translation_delivery_scenario(scenario, rng)
        plans.extend(((ordinal, kind, scenario, None, [], None),
                      (ordinal, kind, delivery, expected, holds, delivery_seed)))

    phase_results = []
    deliveries = _capture_cfvec_deliveries(env, accepted_only=True)
    for ordinal, kind, scenario, expected, holds, delivery_seed in plans:
        scenario_parameters = {
            "scenario_id": scenario.scenario_id,
            "mode": scenario.mode,
            "stage2_mode": scenario.stage2_mode,
            "s2xlate": scenario.s2xlate,
            "va": scenario.va,
            "pa": scenario.pa,
            "gpa": scenario.gpa,
            "page_count": scenario.page_count,
            "declared_expected_path": scenario.expected_path,
            "declared_expected_result": scenario.expected_result,
            "payload_sha256": hashlib.sha256(scenario.payload).hexdigest(),
            "payload_hex": scenario.payload.hex(),
            "delivery_seed": delivery_seed,
            "planned_checked_instructions": len(expected) if expected is not None else None,
            "delivery_holds": holds,
            "s1_pte": asdict(scenario.s1_pte),
            "s2_pte": asdict(scenario.s2_pte),
            "s1_sector_lanes": [asdict(lane) for lane in scenario.s1_sector_lanes],
            "response_faults": {
                "s1_pf": scenario.s1_pf,
                "s1_af": scenario.s1_af,
                "s2_gpf": scenario.s2_gpf,
                "s2_gaf": scenario.s2_gaf,
            },
            "privilege": {
                "imode": scenario.priv_imode,
                "virt": scenario.priv_virt,
            },
            "pmp_entries": [asdict(entry) for entry in scenario.pmp_entries],
            "pma_entries": [asdict(entry) for entry in scenario.pma_entries],
            "permission_probes": [
                asdict(probe) for probe in scenario.permission_probes
            ],
            "ptw_response_latency": scenario.ptw_response_latency,
            "ptw_response_latency_max": scenario.ptw_response_latency_max,
            "ptw_response_seed": scenario.ptw_response_seed,
            "ptw_req_ready_strategy": scenario.ptw_req_ready_strategy,
            "ptw_req_ready_probability": scenario.ptw_req_ready_probability,
            "ptw_req_ready_high_cycles": scenario.ptw_req_ready_high_cycles,
            "ptw_req_ready_low_cycles": scenario.ptw_req_ready_low_cycles,
        }
        translation_enabled = str(scenario.mode).lower() != "bare" or int(scenario.s2xlate) != 0
        env.translation_oracle.disarm()
        env.backend_model.set_golden_trace(None)
        def prepare_phase(_env) -> None:
            state = TranslationScenarioBuilder(env).build(scenario)
            if expected is not None:
                env.load_program(b"\x01\x00" * 128, scenario.pa + len(scenario.payload))
            env.monitor.clear()
            env.monitor.set_expected_pc(scenario.va)
            env.translation_oracle.clear()
            env.arm_translation_scenario(state, page_indexes=_fault_probe_pages(state))
            if expected is not None:
                trace = GoldenTrace.from_memory(env.memory, scenario.pa, len(expected))
                delta = scenario.va - scenario.pa
                trace = GoldenTrace([
                    replace(entry, pc=entry.pc + delta,
                            target_pc=entry.target_pc + delta if entry.target_pc is not None else None)
                    for entry in trace.entries
                ])
                env.backend_model.set_golden_trace(trace)
                env.translation_oracle.bind_golden_replay(trace)
            deliveries.clear()
            scenario_parameters.update(
                {
                    "oracle_expected_outcome": state.expected_outcome,
                    "oracle_expected_page_outcomes": list(state.expected_page_outcomes),
                }
            )
            record_scenario(
                env, f"{kind}", base_seed=seed, seed=seed,
                ordinal=ordinal, parameters=scenario_parameters,
            )

        initialize_frontend(
            env,
            FrontendInitConfig(
                reset_vector=scenario.va,
                bare_mode=not translation_enabled,
                reset_cycles=20,
                after_reset=(InitCallback(prepare_phase),),
            ),
        )
        for hold in holds:
            assert poll_until(
                env,
                lambda: len(deliveries) >= hold["after_instructions"] or bool(env.get_errors()),
                max_cycles=4000,
            ), {"scenario_id": scenario.scenario_id, "hold": hold, "delivered": len(deliveries)}
            assert not env.get_errors(), env.get_errors()
            env.backend_model.set_can_accept(0)
            env.step(1)
            assert int(env.backend_to_ibuf_if.decode_can_accept.value) == 0
            before = len(deliveries)
            env.step(hold["cycles"])
            assert len(deliveries) == before, {"scenario_id": scenario.scenario_id, "hold": hold}
            env.backend_model.set_can_accept(1)
        if expected is None:
            assert poll_until(
                env, lambda: _translation_complete(env) or bool(env.get_errors()), max_cycles=12000,
            ), {"scenario_id": scenario.scenario_id, "delivered": len(deliveries)}
        else:
            result = RunUntilGoldenTraceCompleteSequence(max_cycles=12000).run(env)
            env._last_run_until_golden_result = result
            assert result.ok and result.completed and result.pending_work == 0, result
        env.assert_translation_scenario()
        if env.translation_oracle.get_active()["expected_path"] == "fault":
            # Exercise post-fault speculation, then check the responses to
            # walks still in flight at the end of this stimulus window.
            env.step(16)
            assert poll_until(
                env, lambda: not env.ptw_agent.pending and env.ptw_agent.active_resp is None,
                max_cycles=12000,
            ), scenario.scenario_id
            env.assert_translation_scenario()
        if expected is not None:
            actual = deliveries[:len(expected)]
            assert [(r["pc"], r["instr"], r["is_rvc"]) for r in actual] == expected, {
                "scenario_id": scenario.scenario_id, "delivery_seed": delivery_seed,
                "delivered": len(actual), "expected": len(expected),
            }
            assert all(not r["exception_bits"] for r in actual), scenario.scenario_id
            assert len(actual) >= 2048
        assert not env.get_errors(), env.get_errors()
        phase_results.append(
            {
                "kind": kind,
                "scenario_id": scenario.scenario_id,
                "checked_instructions": len(expected) if expected is not None else 0,
                "translation": env.translation_oracle.get_stats(),
            }
        )
        Path(env.waveform_path).with_suffix(".translation-stream.json").write_text(
            json.dumps({"planned_phases": len(plans), "completed_phases": phase_results}, indent=2) + "\n",
            encoding="utf-8",
        )

    assert len(phase_results) == 2 * count
    assert [record["scenario_id"] for record in phase_results] == [
        scenario.scenario_id for _, _, scenario, _, _, _ in plans
    ]
    assert sum(record["checked_instructions"] for record in phase_results) >= 2048 * count
    assert not env.get_errors()
