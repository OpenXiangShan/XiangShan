import json
from unittest.mock import Mock

import pytest

from env.sequences import TranslationScenarioBuilder

from . import test_random_bin_trace_dut as replay
from .generate_random_asm import CaseSpec, generate_case
from .random_case_test_support import _FakeCoordinatorEnv, _coordinator_program_map
from .scenario_profiles import build_scenario_spec
from .testpoint_catalog import DEFAULT_SOURCE, build_catalog


def test_random_bin_trace_defers_fixture_initialization_for_explicit_sv39_boot(tmp_path, monkeypatch):
    reset_vector = 0x81000000
    _, record = generate_case(CaseSpec(family="translation_timing_cross", seed=12, blocks=48))
    scenario = build_scenario_spec(record, timing_seed=81, testpoint_catalog=build_catalog(DEFAULT_SOURCE))
    binary = tmp_path / "sample.bin"
    binary.write_bytes(b"\x13\x00\x00\x00")
    trace = tmp_path / "sample.jsonl"
    trace.write_text(json.dumps({"pc": reset_vector, "instr": 0x13}) + "\n")
    spec = tmp_path / "scenario.json"
    spec.write_text(json.dumps(scenario.to_dict()))
    monkeypatch.setenv("TB_BIN_PATH", str(binary))
    monkeypatch.setenv("TB_TRACE_PATH", str(trace))
    monkeypatch.setenv("TB_RANDOM_SCENARIO_SPEC", str(spec))
    monkeypatch.setenv("TB_RANDOM_TIMELINE_PATH", str(tmp_path / "timeline.json"))
    monkeypatch.setenv("TB_RANDOM_CAMPAIGN_MODE", "nightly")
    monkeypatch.setenv("TB_BASE_ADDR", "0x80000000")
    monkeypatch.setenv("TB_RESET_VECTOR", hex(reset_vector))
    monkeypatch.setattr(replay, "_build_verified_program_map",
                        lambda: (_coordinator_program_map(), tmp_path / "map.json"))

    # Stop at page-table setup, before any DUT execution.
    class BootComplete(Exception):
        pass

    env = _FakeCoordinatorEnv(None)
    env.initialize = Mock()
    monkeypatch.setattr(TranslationScenarioBuilder, "build", Mock(side_effect=BootComplete))
    mark = next(m for m in replay.test_random_bin_trace.pytestmark
                if m.name == "parametrize" and m.args[0] == "frontend_init_config")
    assert mark.kwargs.get("indirect")
    config, = mark.args[1]
    assert config.defer
    with pytest.raises(BootComplete):
        replay.test_random_bin_trace(env, config)
    env.initialize.assert_called_once_with(reset_vector=reset_vector, bare_mode=False, reset_cycles=20)
