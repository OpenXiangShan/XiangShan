from __future__ import annotations

import json
import logging
import os
import subprocess
from contextvars import Context
from pathlib import Path
from types import SimpleNamespace

import pytest

from env.support.random_regression import (
    derive_seed,
    read_seed,
    record_scenario,
    scenario_rng,
    scenario_test_context,
)


@pytest.mark.parametrize(
    "args, overrides, expected",
    [
        (["nightly"], {}, ["700", "701", "702"]),
        (["nightly", "--rounds", "2"], {"TB_SEED": "0x20"}, ["32", "33"]),
        (["nightly"], {"TB_RANDOM_NIGHTLY_SEEDS": "9 2"}, ["9", "2"]),
        (["smoke"], {}, ["42"]),
        (["smoke"], {"TB_SEED": "0"}, ["0"]),
        ([], {}, ["700"]),
    ],
)
def test_regression_suite_seeds(tmp_path, args, overrides, expected) -> None:
    suite = Path(__file__).resolve().parents[3] / "scripts/run_random_regression_suite.sh"
    # Supply a deterministic draw without running pytest or the assembly campaign.
    od = tmp_path / "od"
    od.write_text("#!/bin/sh\necho '   700'\n")
    od.chmod(0o755)
    runner = tmp_path / "runner"
    runner.write_text(
        '#!/bin/sh\n'
        'test -z "${TB_BACKEND_RANDOM_SEED+x}" || exit 1\n'
        'echo "$TB_SEED $TB_TRANSLATION_RANDOM_SEED" >> "$SEED_LOG"\n'
    )
    runner.chmod(0o755)
    seed_log = tmp_path / "seeds"
    subprocess.run(
        ["bash", str(suite), *args],
        env={
            "PATH": f"{tmp_path}:{os.environ['PATH']}",
            "TB_FRONTEND_SIM": "vcs",
            "TB_VCS_PYTEST_RUNNER": str(runner),
            "SEED_LOG": str(seed_log),
            "PYTEST_ADDOPTS": "--collect-only",
            **overrides,
        },
        check=True, capture_output=True, text=True,
    )
    assert seed_log.read_text().splitlines() == [f"{seed} {seed}" for seed in expected]


@pytest.mark.parametrize("path", ("cacheable", "uncache"))
def test_scenario_rng_uses_pytest_identity(path) -> None:
    env = SimpleNamespace()
    base_seed, seed, _ = scenario_rng(base_seed=17)
    record = record_scenario(env, base_seed=base_seed, seed=seed)
    identity = f"tests/py/environment/test_random_regression.py::test_scenario_rng_uses_pytest_identity[{path}]"
    assert record["testcase_nodeid"] == identity
    assert record["scenario_label"] == "stimulus"
    assert record["scenario_key"] == f"{identity}::stimulus"
    assert seed == derive_seed(base_seed, record["scenario_key"])


def test_scenario_context_isolates_tests_parameters_labels_and_ordinals() -> None:
    draws = {}
    for identity in ("case.py::test_fetch[cacheable]", "case.py::test_fetch[uncache]", "case.py::test_recovery"):
        with scenario_test_context(identity):
            for label in ("pc", "timing"):
                for ordinal in (0, 1):
                    base_seed, seed, rng = scenario_rng(label, ordinal=ordinal, base_seed=17)
                    record = record_scenario(
                        SimpleNamespace(), label, base_seed=base_seed, seed=seed, ordinal=ordinal,
                    )
                    assert seed == derive_seed(base_seed, record["scenario_key"], ordinal=ordinal)
                    draws[seed] = rng.getrandbits(64)
    assert len(draws) == len(set(draws.values())) == 12
    with scenario_test_context("case.py::test_fetch[cacheable]"):
        _, seed, replay = scenario_rng("pc", base_seed=17)
        assert replay.getrandbits(64) == draws[seed]
        assert scenario_rng("pc", base_seed=18)[1] not in draws


def test_scenario_context_restores_identity_after_exception() -> None:
    original = scenario_rng(base_seed=17)[:2]
    with pytest.raises(AssertionError, match="stop"):
        with scenario_test_context("case.py::test_nested"):
            assert scenario_rng(base_seed=17)[:2] != original
            raise AssertionError("stop")
    assert scenario_rng(base_seed=17)[:2] == original


def test_scenario_requires_explicit_identity_outside_pytest() -> None:
    with pytest.raises(RuntimeError, match="testcase identity"):
        Context().run(scenario_rng)
    with pytest.raises(RuntimeError, match="testcase identity"):
        Context().run(lambda: record_scenario(SimpleNamespace(), base_seed=1, seed=2))
    with pytest.raises(ValueError, match="identity must be non-empty"):
        with scenario_test_context(""):
            pass
    with pytest.raises(ValueError, match="label must be non-empty"):
        scenario_rng("")


def test_read_seed_accepts_prefixed_integer_and_rejects_invalid_value(monkeypatch) -> None:
    monkeypatch.setenv("TB_SEED", "0x5a39")
    assert read_seed() == 0x5A39

    monkeypatch.setenv("TB_SEED", "invalid")
    with pytest.raises(AssertionError, match="TB_SEED must be a valid integer"):
        read_seed()


def test_record_scenario_keeps_replay_identity_and_json_parameters() -> None:
    env = SimpleNamespace()
    with scenario_test_context("case.py::test_translation"):
        record = record_scenario(
            env, "stage2", base_seed=0x5A39, seed=0x1234, ordinal=2,
            parameters={"path": "fault", "latency": (2, 7)},
        )

    assert record == {
        "scenario_key": "case.py::test_translation::stage2",
        "scenario_label": "stage2",
        "testcase_nodeid": "case.py::test_translation",
        "base_seed": 0x5A39,
        "seed": 0x1234,
        "ordinal": 2,
        "parameters_sha256": "a580d74f236658377f416d33e183752d0b2fbdee710da4a0fe232af0cc5480f0",
        "parameters": {"path": "fault", "latency": [2, 7]},
    }
    assert env.random_scenario_records == [record]


def test_record_scenario_persists_each_plan_without_coverage_or_info_logging(tmp_path, caplog) -> None:
    caplog.set_level(logging.WARNING, logger="env.random_regression")
    waveform = tmp_path / "case.fst"
    env = SimpleNamespace(waveform_path=str(waveform), functional_coverage=None)
    first = record_scenario(env, "entry", base_seed=1, seed=2, parameters={"instructions": [0x13, 1]})
    replay_path = waveform.with_suffix(".scenarios.jsonl")
    assert [json.loads(line) for line in replay_path.read_text().splitlines()] == [first]
    second = record_scenario(env, "recovery", base_seed=1, seed=3, parameters={"hold": 8})
    assert [json.loads(line) for line in replay_path.read_text().splitlines()] == [first, second]
    assert env.random_scenario_records == [first, second]
    assert not [record for record in caplog.records if record.name == "env.random_regression"]


@pytest.mark.parametrize("scenario_label,ordinal", [("", 0), ("valid", -1)])
def test_random_scenario_identity_rejects_ambiguous_values(
    scenario_label: str,
    ordinal: int,
) -> None:
    with pytest.raises(ValueError):
        derive_seed(1, scenario_label, ordinal=ordinal)
