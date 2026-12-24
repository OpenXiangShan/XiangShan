"""Historical random scenario intent and observed-event contracts; no DUT run."""
from .scenario_contract import EventRequirement, RealizedEvent, ScenarioSpec, evaluate_realization


def test_scenario_contract_uses_dynamic_many_to_many_coverage() -> None:
    spec = ScenarioSpec(
        scenario_id="cfg-000",
        family="cfg_layout_mix",
        ordinal=0,
        program_seed=1,
        timing_seed=2,
        testpoint_ids=("TP-A", "TP-B"),
        risk_tags=("redirect", "page_boundary"),
        required_events=(
            EventRequirement(event="backend.redirect", relation="T+1", anchor="uncache.d"),
        ),
    )

    payload = spec.to_dict()

    assert payload["minimum_dynamic_instructions"] == 5000
    assert payload["coverage_attribution"]["policy"] == "dynamic_many_to_many"
    assert payload["coverage_attribution"]["single_target_bin"] is False
    assert payload["coverage_attribution"]["planned_testpoint_ids"] == ["TP-A", "TP-B"]


def test_realization_requires_actual_event_counts() -> None:
    spec = ScenarioSpec(
        scenario_id="case",
        family="cfg_layout_mix",
        ordinal=0,
        program_seed=1,
        timing_seed=2,
        risk_tags=("boundary",),
        required_events=(
            EventRequirement(event="trace.committed_instruction", min_count=5000),
            EventRequirement(event="trace.cross_page_instruction"),
        ),
    )
    cross = RealizedEvent("trace.cross_page_instruction", 1, "nemu_committed_trace")
    for count, extra, expected_missing in (
        (5000, (), ["trace.cross_page_instruction"]),
        (4999, (cross,), ["trace.committed_instruction"]),
        (5000, (cross,), []),
    ):
        result = evaluate_realization(
            spec,
            (RealizedEvent("trace.committed_instruction", count, "nemu_committed_trace"), *extra),
            evidence_stage="nemu_program", execution_status="completed", exit_code=0,
        )
        assert [item.event for item in result.missing_events] == expected_missing
        assert result.status == ("NOT_REALIZED" if expected_missing else "REALIZED")


def test_redirect_must_match_the_required_relation_and_anchor():
    requirement = EventRequirement("backend.redirect", "T+1", "uncache.d", evidence_stage="dut")
    spec = ScenarioSpec(
        "case", "cfg_layout_mix", 0, 1, 2, risk_tags=("redirect",), required_events=(requirement,),
    )
    for relation, anchor, expected in (
        ("T+1", "uncache.a", "NOT_REALIZED"),
        ("T+2", "uncache.d", "NOT_REALIZED"),
        ("T+1", "uncache.d", "REALIZED"),
    ):
        event = RealizedEvent("backend.redirect", 1, "dut_top_level_timeline", relation, anchor)
        result = evaluate_realization(
            spec, (event,), evidence_stage="dut_program", execution_status="completed", exit_code=0,
        )
        assert result.status == expected, (relation, anchor)


def test_event_from_other_evidence_stage_cannot_realize_dut_requirement():
    spec = ScenarioSpec("case", "cfg_layout_mix", 0, 1, 2, risk_tags=("cfg",),
        required_events=(EventRequirement("same-event", evidence_stage="dut"),))
    program_event = RealizedEvent("same-event", 1, "nemu_committed_trace")
    result = evaluate_realization(spec, (program_event,), evidence_stage="dut_program_plus_funcov",
                                  execution_status="completed", exit_code=0)
    assert result.status == "NOT_REALIZED"
    dut_event = RealizedEvent("same-event", 1, "dut_top_level_timeline")
    result = evaluate_realization(spec, (program_event, dut_event), evidence_stage="dut_program_plus_funcov",
                                  execution_status="completed", exit_code=0)
    assert result.status == "REALIZED"


def test_other_stages_do_not_satisfy_program_or_funcov_requirements():
    for stage, wrong_source, correct_source in (
        ("program", "dut_top_level_timeline", "nemu_committed_trace"),
        ("funcov", "dut_top_level_timeline", "compatible_functional_coverage_artifact"),
    ):
        spec = ScenarioSpec("case", "cfg_layout_mix", 0, 1, 2, risk_tags=("cfg",),
            required_events=(EventRequirement("event", evidence_stage=stage),))
        wrong = RealizedEvent("event", 1, wrong_source)
        good = RealizedEvent("event", 1, correct_source)
        kwargs = {"evidence_stage": "dut_program_plus_funcov", "execution_status": "completed", "exit_code": 0}
        assert evaluate_realization(spec, (wrong,), **kwargs).status == "NOT_REALIZED"
        assert evaluate_realization(spec, (good,), **kwargs).status == "REALIZED"


def test_empty_applicable_requirements_are_not_scenario_realization():
    spec = ScenarioSpec("case", "cfg_layout_mix", 0, 1, 2, risk_tags=("cfg",),
                        required_events=(EventRequirement("dut-event", evidence_stage="dut"),))
    result = evaluate_realization(spec, (), evidence_stage="nemu_program", execution_status="completed", exit_code=0)
    assert result.status == "NOT_REALIZED"
    assert result.details["no_applicable_requirements"] is True


def test_unknown_evidence_stage_rejected():
    spec = ScenarioSpec("case", "cfg_layout_mix", 0, 1, 2, risk_tags=("cfg",))
    try:
        evaluate_realization(spec, (), evidence_stage="unknown", execution_status="completed", exit_code=0)
    except ValueError:
        return
    raise AssertionError("unknown evidence stage must not be accepted")
