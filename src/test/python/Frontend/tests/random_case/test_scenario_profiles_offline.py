import pytest

from .generate_random_asm import CaseSpec, FAMILIES, generate_case
from .scenario_coordinator import TimingPlan as ReplayTimingPlan
from .scenario_profiles import build_scenario_spec
from .scenario_testpoint_mapping import FAMILY_TESTPOINT_IDS, SV_TESTPOINT_IDS
from .testpoint_catalog import DEFAULT_SOURCE, build_catalog


@pytest.mark.parametrize("family", tuple(FAMILIES))
def test_profile_uses_a_seeded_timing_plan_and_reviewed_catalog(family):
    seed = 81
    _, record = generate_case(CaseSpec(family=family, seed=12, blocks=48))
    catalog = build_catalog(DEFAULT_SOURCE)
    scenario = build_scenario_spec(record, timing_seed=seed, testpoint_catalog=catalog)
    profile = family if family in {"translation_timing_cross", "ibuffer_pressure_cross"} else "default"
    payload = scenario.parameters["timing_plan"]
    replay = ReplayTimingPlan.from_dict(payload)
    assert replay == ReplayTimingPlan.from_seed(seed, profile)
    assert replay.to_dict() == payload
    known = {entry["testpoint_id"] for entry in catalog["testpoints"]}
    expected = tuple(
        tp if tp in known else SV_TESTPOINT_IDS[tp] for tp in FAMILY_TESTPOINT_IDS[family]
    )
    assert scenario.testpoint_ids == expected
    assert set(expected) <= known
    assert [item["testpoint_id"] for item in scenario.parameters["testpoint_intent"]] == list(expected)
    assert any(event.evidence_stage == "dut" for event in scenario.required_events)

    with pytest.raises(ValueError, match="no longer contains the reviewed"):
        build_scenario_spec(record, timing_seed=seed, testpoint_catalog={"testpoints": []})
