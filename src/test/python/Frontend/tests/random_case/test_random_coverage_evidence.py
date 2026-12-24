from __future__ import annotations

import json
from pathlib import Path

from .random_case_test_support import _FakeCoordinatorEnv, _coordinator_program_map
from .run_random_campaign import _load_dut_timeline
from .scenario_contract import ScenarioSpec
from .scenario_coordinator import ScenarioCoordinator, TimingPlan


def test_scenario_coordinator_records_realized_top_level_timing_actions(tmp_path: Path) -> None:
    forwarded_events: list[dict] = []
    env = _FakeCoordinatorEnv(forwarded_events.append)
    plan = TimingPlan(
        timing_seed=0x1234,
        icache_seed=0x5678,
        icache_hit_latency=2,
        icache_miss_latency=12,
        icache_miss_rate=0.1,
        warmup_response_lines=1,
        periodic_response_stride=19,
        maximum_backpressure_windows=1,
        backpressure_durations=(2,),
    )
    program_map = _coordinator_program_map()
    coordinator = ScenarioCoordinator(
        scenario_id="cfg-000",
        timing_plan=plan,
        program_map=program_map,
    )
    coordinator.install(env)

    request = {
        "type": "handshake.icache_a",
        "source": "icache_agent",
        "cycle": 9,
        "payload": {"address": 0x80000000},
    }
    pbmte_control = {
        "type": "control.translation_pbmte",
        "source": "frontend_env",
        "cycle": 9,
        "payload": {
            "requested": {"machine": 1, "hypervisor": None},
            "driven": {"machine": 1},
            "unsupported": [],
            "supported": True,
        },
    }
    response = {
        "type": "handshake.icache_d",
        "source": "icache_agent",
        "cycle": 10,
        "payload": {"address": 0x80000000, "beat_idx": 0},
    }
    env.event_sink(request)
    env.event_sink(pbmte_control)
    env.event_sink(response)
    coordinator.observe_cycle(10, env)
    coordinator.observe_cycle(11, env)

    assert forwarded_events == [request, pbmte_control, response]
    assert env.icache_agent.configuration == {
        "hit_latency": 2,
        "miss_latency": 12,
        "miss_rate": 0.1,
        "seed": 0x5678,
    }
    assert env.backend_model.values == [0, 1]
    assert coordinator.action_count == 1
    assert coordinator.has_active_action is False
    assert coordinator.unrealized_action_ids == ()
    realized = {event.event: event.count for event in coordinator.realized_events()}
    assert realized["dut.icache_request"] == 1
    assert realized["dut.icache_response"] == 1
    assert realized["dut.backend_backpressure_cycle"] == 2
    assert realized["dut.backend_backpressure_window"] == 1
    assert realized["dut.icache_response_x_backend_backpressure"] == 1

    timeline_path = tmp_path / "timeline.json"
    timeline = coordinator.write_timeline(
        timeline_path,
        execution_status="REALIZED",
        details={"monitor_errors": 0, "translation_oracle_error_count": 0, "translation_oracle_errors": []},
    )
    scenario = ScenarioSpec(
        scenario_id="cfg-000",
        family="cfg_layout_mix",
        ordinal=0,
        program_seed=1,
        timing_seed=plan.timing_seed,
        risk_tags=("boundary",),
        parameters={"timing_plan": plan.to_dict()},
    )
    loaded, loaded_events, status, reasons = _load_dut_timeline(
        timeline_path,
        scenario,
        program_map,
    )
    assert timeline["actions"][0]["status"] == "REALIZED"
    assert timeline["event_counts"]["control.translation_pbmte"] == 1
    assert any(
        event["type"] == "control.translation_pbmte"
        and event["payload"]["driven"] == {"machine": 1}
        for event in timeline["timeline"]
    )
    assert loaded["scenario_id"] == "cfg-000"
    assert loaded_events
    assert status == "valid"
    assert reasons == []


def test_timeline_loader_rejects_malformed_action_without_raising(tmp_path: Path) -> None:
    program_map = _coordinator_program_map()
    plan = TimingPlan.from_seed(7)
    scenario = ScenarioSpec(
        scenario_id="malformed-action",
        family="cfg_layout_mix",
        ordinal=0,
        program_seed=1,
        timing_seed=plan.timing_seed,
        risk_tags=("boundary",),
        parameters={"timing_plan": plan.to_dict()},
    )
    timeline_path = tmp_path / "timeline.json"
    timeline_path.write_text(
        json.dumps(
            {
                "schema_version": 1,
                "scenario_id": scenario.scenario_id,
                "execution_status": "REALIZED",
                "timing_plan": plan.to_dict(),
                "program_map_binary_sha256": program_map["binary_sha256"],
                "actions": ["truncated-action"],
                "details": {"monitor_errors": 0, "translation_oracle_error_count": 0, "translation_oracle_errors": []},
                "dropped_timeline_events": 0,
                "realized_events": [],
            }
        ),
        encoding="utf-8",
    )

    _, events, status, reasons = _load_dut_timeline(
        timeline_path,
        scenario,
        program_map,
    )

    assert events == ()
    assert status == "invalid"
    assert reasons == [
        "scenario_timeline_incomplete_actions=index-0-not-an-object"
    ]


def test_timeline_loader_rejects_dropped_events_and_oracle_errors(tmp_path: Path) -> None:
    program_map = _coordinator_program_map()
    plan = TimingPlan.from_seed(7)
    scenario = ScenarioSpec(
        scenario_id="invalid-evidence",
        family="translation_timing_cross",
        ordinal=0,
        program_seed=1,
        timing_seed=plan.timing_seed,
        risk_tags=("translation",),
        parameters={"timing_plan": plan.to_dict()},
    )
    timeline_path = tmp_path / "timeline.json"
    timeline_path.write_text(
        json.dumps(
            {
                "schema_version": 1,
                "scenario_id": scenario.scenario_id,
                "execution_status": "REALIZED",
                "timing_plan": plan.to_dict(),
                "program_map_binary_sha256": program_map["binary_sha256"],
                "actions": [],
                "dropped_timeline_events": 2,
                "details": {
                    "monitor_errors": 0,
                    "translation_oracle_error_count": 1,
                },
                "realized_events": [],
            }
        ),
        encoding="utf-8",
    )

    _, events, status, reasons = _load_dut_timeline(
        timeline_path, scenario, program_map
    )

    assert events == ()
    assert status == "invalid"
    assert "scenario_timeline_translation_oracle_errors=1" in reasons
    assert "scenario_timeline_dropped_events=2" in reasons
