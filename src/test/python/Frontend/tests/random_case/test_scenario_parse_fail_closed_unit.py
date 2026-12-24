"""Scenario JSON must not silently turn malformed limits into valid evidence."""
import pytest

from .scenario_contract import EventRequirement, ScenarioSpec, scenario_spec_from_dict


def _valid():
    return ScenarioSpec("case", "cfg_layout_mix", 0, 1, 1, risk_tags=("cfg",),
        required_events=(EventRequirement("dut.stress", evidence_stage="dut"),)).to_dict()


def test_current_scenario_round_trip():
    payload = _valid()
    assert scenario_spec_from_dict(payload).to_dict() == payload


@pytest.mark.parametrize("field,value", [
    ("minimum_dynamic_instructions", 0),
    ("required_events", None),
])
def test_malformed_scenario_fields_rejected(field, value):
    payload = _valid()
    payload[field] = value
    with pytest.raises(ValueError):
        scenario_spec_from_dict(payload)


@pytest.mark.parametrize("field,value", [("min_count", 0), ("min_count", True),
    ("evidence_stage", None)])
def test_malformed_event_requirements_rejected(field, value):
    payload = _valid()
    payload["required_events"][0][field] = value
    with pytest.raises(ValueError):
        scenario_spec_from_dict(payload)
