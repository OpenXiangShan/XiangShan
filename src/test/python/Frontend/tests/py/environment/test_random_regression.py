from __future__ import annotations

import json
import logging
import os
import shutil
import signal
import subprocess
import time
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


def test_parallel_rounds_refill_failed_slot_and_isolate_results(tmp_path):
    suite = Path(__file__).resolve().parents[3] / "scripts/run_random_regression_suite.sh"
    runner = tmp_path / "runner"
    # Round one needs round three to start. Round two must release its slot first.
    runner.write_text("""#!/bin/bash
echo "detail $TB_SEED $TB_BACKEND_RANDOM_SEED $TB_TRANSLATION_RANDOM_SEED"
echo "root=$TB_ARTIFACT_DIR" >> "$TB_VCS_SUMMARY"
touch "started-$TB_SEED"
await_start() {
  until test -f "started-$1"; do
    (( SECONDS < 8 )) || exit 2
    sleep .05
  done
}
case "$TB_SEED" in
  9) await_start 7 ;;
  2) await_start 9
     touch finished-2
     exit 1 ;;
  7) test -f finished-2 || exit 2 ;;
esac
""")
    runner.chmod(0o755)
    summary = tmp_path / "summary"
    result = subprocess.run(
        ["bash", suite, "nightly", "--jobs", "2"], cwd=tmp_path, capture_output=True, text=True, timeout=15,
        env={
            "PATH": os.environ["PATH"], "PYTEST_ADDOPTS": "--collect-only", "TB_FRONTEND_SIM": "vcs",
            "TB_VCS_PYTEST_RUNNER": str(runner), "TB_VCS_SUMMARY": str(summary),
            "TB_ARTIFACT_DIR": str(tmp_path), "TB_RANDOM_NIGHTLY_SEEDS": "9 2 7", "TB_RANDOM_JOBS": "1",
            "TB_BACKEND_RANDOM_SEED": "20", "TB_TRANSLATION_RANDOM_SEED": "30",
        },
    )
    assert result.returncode == 1, result
    assert "[SUMMARY] rounds=3 passed=2 failed=1" in result.stdout
    assert "detail" not in result.stdout + result.stderr
    assert "TB_RANDOM_NIGHTLY_SEEDS=2 " in result.stderr
    assert "TB_BACKEND_RANDOM_SEED=21 TB_TRANSLATION_RANDOM_SEED=31" in result.stderr
    for i, seed in enumerate((9, 2, 7)):
        root = tmp_path / f"round_{i + 1}_seed_{seed}"
        assert (root / "round.log").read_text().strip() == f"detail {seed} {20 + i} {30 + i}"
        assert summary.read_text().splitlines().count(f"root={root}") == 1


def test_parallel_summary_survives_in_place_script_edit(tmp_path):
    scripts = Path(__file__).resolve().parents[3] / "scripts"
    suite = tmp_path / "scripts/run_random_regression_suite.sh"
    suite.parent.mkdir()
    shutil.copy(scripts / suite.name, suite)
    (suite.parent / "frontend_pylib.sh").symlink_to(scripts / "frontend_pylib.sh")
    (tmp_path / "frontend_config.py").symlink_to(scripts.parent / "frontend_config.py")
    runner = tmp_path / "runner"
    # Append an invalid command after the scheduler has launched the first worker.
    runner.write_text("""#!/bin/bash
if [[ $TB_SEED == 42 ]]; then
  echo 'unexpected )' >> scripts/run_random_regression_suite.sh
fi
""")
    runner.chmod(0o755)
    result = subprocess.run(
        ["bash", suite, "smoke", "--rounds", "2", "--jobs", "2"], cwd=tmp_path,
        env={"PATH": os.environ["PATH"], "TB_FRONTEND_SIM": "vcs", "TB_VCS_PYTEST_RUNNER": str(runner)},
        capture_output=True, text=True, timeout=10, check=True,
    )
    assert suite.read_text().endswith("unexpected )\n")
    assert "[SUMMARY] rounds=2 passed=2 failed=0" in result.stdout


def test_parallel_interrupt_stops_running_rounds(tmp_path):
    suite = Path(__file__).resolve().parents[3] / "scripts/run_random_regression_suite.sh"
    profile = tmp_path / "jobs.ini"
    profile.write_text("[regression]\nTB_RANDOM_JOBS=2\n")
    runner = tmp_path / "runner"
    runner.write_text("""#!/bin/bash
trap 'touch "stopped-$TB_SEED"; exit 143' TERM
touch "started-$TB_SEED"
sleep 15
""")
    runner.chmod(0o755)
    with subprocess.Popen(
        ["bash", suite, "smoke", "--rounds", "3"], cwd=tmp_path, start_new_session=True,
        env={
            "PATH": os.environ["PATH"], "TB_FRONTEND_SIM": "vcs", "TB_CONFIG": str(profile),
            "TB_VCS_PYTEST_RUNNER": str(runner), "TB_ARTIFACT_DIR": str(tmp_path),
        },
    ) as process:
        try:
            for _ in range(100):
                if len(list(tmp_path.glob("started-*"))) >= 2:
                    break
                time.sleep(.05)
        finally:
            process.send_signal(signal.SIGINT)
        assert process.wait(timeout=5) == 130
    for _ in range(40):
        if len(list(tmp_path.glob("stopped-*"))) == 2:
            break
        time.sleep(.05)
    assert {path.name for path in tmp_path.glob("stopped-*")} == {"stopped-42", "stopped-43"}
    assert not (tmp_path / "started-44").exists()


@pytest.mark.parametrize("campaign_status,merge_status,expected", [(0, 0, 0), (1, 0, 1), (0, 1, 1), (2, 0, 1)])
def test_nightly_campaign_merger(tmp_path, campaign_status, merge_status, expected):
    scripts = Path(__file__).resolve().parents[3] / "scripts"
    suite = tmp_path / "scripts" / "run_random_regression_suite.sh"
    suite.parent.mkdir()
    shutil.copy(scripts / suite.name, suite)
    shutil.copy(scripts / "frontend_pylib.sh", suite.parent)
    shutil.copy(scripts.parent / "frontend_config.py", tmp_path)
    (tmp_path / "config").mkdir()
    shutil.copy(scripts.parent / "config/frontend.ini", tmp_path / "config")
    (tmp_path / "build-frontend").mkdir()
    campaign = tmp_path / "tests/random_case/run_random_campaign.sh"
    campaign.parent.mkdir(parents=True)
    campaign.write_text(
        'mkdir random_campaign\ntouch random_campaign/campaign.json\n'
        f'exit {campaign_status}\n'
    )
    merger = tmp_path / "merge"
    merger.write_text('#!/bin/sh\necho "$1" > calls\n' + f'exit {merge_status}\n')
    merger.chmod(0o755)
    result = subprocess.run(
        ["bash", str(suite), "nightly", "--rounds", "1"], cwd=tmp_path,
        env={
            "PATH": os.environ["PATH"],
            "TB_FRONTEND_SIM": "vcs",
            "TB_ARTIFACT_DIR": str(tmp_path),
            "TB_VCS_PYTEST_RUNNER": "/bin/true",
            "TB_VCS_MERGE_CAMPAIGN_VDB": str(merger),
        },
    )
    assert result.returncode == expected
    if campaign_status in (0, 1):
        assert (tmp_path / "calls").read_text().strip() == str(tmp_path / "random_campaign")
    else:
        assert not (tmp_path / "calls").exists()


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
