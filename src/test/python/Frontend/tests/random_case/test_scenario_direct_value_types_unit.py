"""Direct in-memory scenario constructors must preserve exact numeric contracts."""

import pytest

from .scenario_contract import EventRequirement, RealizedEvent, ScenarioSpec


def test_boolean_is_not_a_required_event_count():
    with pytest.raises(ValueError, match="min_count"):
        EventRequirement("event", min_count=True).validate()


def test_boolean_is_not_a_realized_event_count():
    with pytest.raises(ValueError, match="event count"):
        RealizedEvent("event", True, "dut_top_level_timeline").validate()


def test_boolean_is_not_a_program_seed():
    spec = ScenarioSpec("case", "cfg", 0, True, 2, risk_tags=("cfg",))
    with pytest.raises(ValueError, match="program_seed"):
        spec.validate()
