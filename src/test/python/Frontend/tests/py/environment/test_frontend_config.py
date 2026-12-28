import os
import re
import subprocess
from pathlib import Path

import pytest

from env.support.random_regression import derive_seed
from frontend_config import DEFAULT_CONFIG, SETTINGS, load_settings, write_run_config


SUITE = Path(__file__).resolve().parents[3] / "scripts/run_random_regression_suite.sh"


def test_ini_documents_public_settings():
    template = DEFAULT_CONFIG.read_text(encoding="utf-8")
    keys = set(re.findall(r"^(?:# *)?(TB_[A-Z0-9_]+)\s*=", template, re.MULTILINE))
    assert {"TB_ENABLE_DUT_COVERAGE", "TB_ENABLE_REFERENCE_MODEL", "TB_BACKEND_RANDOM_SEED"} <= keys
    assert keys <= SETTINGS
    assert not any(key.startswith("TB_TRANSLATION_RANDOM_") for key in keys)


@pytest.mark.parametrize("mode, overrides, expected", [
    ("pytest", {}, ("INFO", "WARNING")),
    ("trace", {}, ("INFO", "INFO")),
    ("nightly", {}, ("WARNING", "WARNING")),
    ("nightly", {"TB_LOG_LEVEL": "DEBUG"}, ("DEBUG", "DEBUG")),
    ("nightly", {"TB_ENV_LOG_LEVEL": "INFO"}, ("INFO", "INFO")),
    ("nightly", {"TB_LOG_LEVEL": "INFO", "TB_LOG_CLI_LEVEL": "ERROR"}, ("INFO", "ERROR")),
    ("trace", {"TB_ENV_LOG_LEVEL": "DEBUG"}, ("DEBUG", "INFO")),
])
def test_log_levels_follow_mode_and_environment(tmp_path, mode, overrides, expected):
    profile = tmp_path / "profile.ini"
    profile.write_text("[regression]\nTB_LOG_LEVEL=WARNING\n")
    env = {"TB_CONFIG": str(profile), **overrides}
    settings = {**load_settings(mode, env), **overrides}
    assert (settings["TB_ENV_LOG_LEVEL"], settings["TB_LOG_CLI_LEVEL"]) == expected


def test_regression_settings_only_apply_to_regression_modes(tmp_path):
    profile = tmp_path / "profile.ini"
    profile.write_text(
        "[common]\nTB_ENABLE_CASE_LOG=1\n"
        "[regression]\nTB_ENABLE_CASE_LOG=0\nTB_INCLUDE_FUNCOV_CLOSURE_PENDING=0\n"
        "[nightly]\nTB_INCLUDE_FUNCOV_CLOSURE_PENDING=1\n"
    )
    env = {"TB_CONFIG": str(profile)}
    for mode in ("pytest", "trace"):
        settings = load_settings(mode, env)
        assert "TB_INCLUDE_FUNCOV_CLOSURE_PENDING" not in settings
        assert settings["TB_ENABLE_CASE_LOG"] == "1"
    for mode in ("smoke", "full", "nightly"):
        settings = load_settings(mode, env)
        assert settings["TB_ENABLE_CASE_LOG"] == "0"
        assert settings["TB_INCLUDE_FUNCOV_CLOSURE_PENDING"] == ("1" if mode == "nightly" else "0")


def test_profile_overrides_shared_settings_without_losing_defaults(tmp_path):
    profile = tmp_path / "profile.ini"
    profile.write_text(
        "[common]\nTB_ENABLE_CASE_LOG=0\nTB_REFERENCE_MODEL_STRICT=1\n"
        "[smoke]\nTB_SEED=42\nTB_ENABLE_CASE_LOG=1\n"
        "[trace]\nTB_TRACE_STAGNANT_CYCLES_LIMIT=30000\n"
    )
    env = {"TB_CONFIG": str(profile)}
    smoke = load_settings("smoke", env)
    assert smoke["TB_ENABLE_DUT_COVERAGE"] == "1"
    assert smoke["TB_REFERENCE_MODEL_STRICT"] == "1"
    assert smoke["TB_ENABLE_CASE_LOG"] == "1"
    assert smoke["TB_SEED"] == "42"
    assert "TB_TRACE_STAGNANT_CYCLES_LIMIT" not in smoke
    trace = load_settings("trace", env)
    assert trace["TB_ENABLE_CASE_LOG"] == "0"
    assert trace["TB_TRACE_STAGNANT_CYCLES_LIMIT"] == "30000"
    assert "TB_SEED" not in trace
    assert "TB_REFERENCE_MODEL_STRICT" not in load_settings("smoke", {**env, "TB_REFERENCE_MODEL_STRICT": "0"})


@pytest.mark.parametrize("overrides, count", [({}, "unset"), ({"TB_TRANSLATION_RANDOM_COUNT": "8"}, "8")])
def test_ini_before_suite_seed_selection(tmp_path, overrides, count):
    config = tmp_path / "custom.ini"
    config.write_text(
        "[common]\nTB_FRONTEND_SIM=vcs\nTB_ENABLE_CASE_LOG=1\n"
        "[nightly]\nTB_RANDOM_NIGHTLY_SEEDS=9 2\nTB_RANDOM_NIGHTLY_ROUNDS=5\n"
        "[pytest]\nTB_SEED=99\n"
    )
    runner = tmp_path / "runner"
    runner.write_text(
        '#!/bin/sh\n'
        'echo "settings: $TB_SEED ${TB_TRANSLATION_RANDOM_COUNT-unset} $TB_ENABLE_CASE_LOG"\n'
    )
    runner.chmod(0o755)
    result = subprocess.run(
        ["bash", SUITE, "nightly"], cwd=tmp_path, check=True, capture_output=True, text=True,
        env={
            "PATH": os.environ["PATH"], "TB_CONFIG": config.name, "TB_ENABLE_CASE_LOG": "0",
            "TB_VCS_PYTEST_RUNNER": str(runner), "PYTEST_ADDOPTS": "--collect-only", **overrides,
        },
    )
    assert [s for s in result.stdout.splitlines() if s.startswith("settings:")] == [
        f"settings: 9 {count} 0", f"settings: 2 {count} 0",
    ]


@pytest.mark.parametrize("args, overrides, rounds", [
    ([], {}, 2),
    ([], {"TB_RANDOM_NIGHTLY_ROUNDS": "4"}, 4),
    (["--rounds", "1"], {"TB_RANDOM_NIGHTLY_ROUNDS": "4"}, 1),
])
def test_nightly_rounds(tmp_path, args, overrides, rounds):
    profile = tmp_path / "nightly.ini"
    profile.write_text("[nightly]\nTB_RANDOM_NIGHTLY_ROUNDS=2\nTB_SEED=100\n")
    result = subprocess.run(
        ["bash", SUITE, "nightly", *args], check=True, capture_output=True, text=True,
        env={
            "PATH": os.environ["PATH"], "TB_CONFIG": str(profile), "TB_FRONTEND_SIM": "vcs",
            "TB_VCS_PYTEST_RUNNER": "/bin/true", "PYTEST_ADDOPTS": "--collect-only", **overrides,
        },
    )
    assert result.stdout.count("mode=nightly round=") == rounds


@pytest.mark.parametrize("key", ["TB_RANDOM_NIGHTLY_ROUNDS", "TB_RANDOM_PROGRAMS_PER_FAMILY", "TB_RANDOM_JOBS"])
def test_invalid_nightly_size_stops_before_dut(key):
    result = subprocess.run(
        ["bash", SUITE, "nightly"], capture_output=True, text=True,
        env={"PATH": os.environ["PATH"], key: "0", "PYTEST_ADDOPTS": "--collect-only"},
    )
    assert result.returncode == 2 and "positive integer" in result.stderr
    assert "round=" not in result.stdout


def test_parallel_vcs_requires_isolated_coverage():
    result = subprocess.run(
        ["bash", SUITE, "--rounds", "2", "--jobs", "2"], capture_output=True, text=True,
        env={"PATH": os.environ["PATH"], "TB_FRONTEND_SIM": "vcs", "TB_ENABLE_DUT_COVERAGE": "0"},
    )
    assert result.returncode == 2 and "TB_ENABLE_DUT_COVERAGE=1" in result.stderr
    assert "[START]" not in result.stdout


@pytest.mark.parametrize("content", [
    "[smkoe]\nTB_SEED=5", "[common]\nTB_SEEED=5", "[common]\nTB_RUN_ID=other",
    "[common]\nTB_SEED=5\n  TB_SEED=9", "[DEFAULT]\nTB_SEED=5",
])
def test_invalid_ini_stops_runner(tmp_path, content):
    path = tmp_path / "invalid.ini"
    path.write_text(content)
    result = subprocess.run(
        ["bash", SUITE, "smoke"], capture_output=True, text=True,
        env={"PATH": os.environ["PATH"], "TB_CONFIG": str(path)},
    )
    assert result.returncode == 2 and str(path) in result.stderr
    assert "round=" not in result.stdout


def test_run_config_round_replay(monkeypatch, tmp_path):
    monkeypatch.setenv("FRONTEND_CONFIG_MODE", "nightly")
    monkeypatch.setenv("TB_SEED", "9")
    monkeypatch.setenv("TB_RANDOM_NIGHTLY_SEEDS", "9 2")
    monkeypatch.setenv("TB_RANDOM_NIGHTLY_ROUNDS", "2")
    monkeypatch.setenv("TB_RANDOM_JOBS", "2")
    monkeypatch.setenv("TB_RANDOM_PROGRAMS_PER_FAMILY", "6")
    monkeypatch.setenv("TB_TRANSLATION_RANDOM_SEED", "19")
    monkeypatch.setenv("TB_BACKEND_RANDOM_SEED", "0")
    monkeypatch.delenv("TB_ICACHE_RANDOM_SEED", raising=False)
    monkeypatch.setenv("TB_RUN_COMMAND", "private")
    write_run_config(tmp_path)
    replay = load_settings("nightly", {"TB_CONFIG": str(tmp_path / "run_config.ini")})
    assert replay["TB_SEED"] == "9"
    assert replay["TB_TRANSLATION_RANDOM_SEED"] == "19"
    assert replay["TB_BACKEND_RANDOM_SEED"] == "0"
    assert int(replay["TB_ICACHE_RANDOM_SEED"]) == derive_seed(9, "icache") & 0xFFFFFFFF
    assert "TB_RANDOM_NIGHTLY_SEEDS" not in replay
    assert replay["TB_RANDOM_NIGHTLY_ROUNDS"] == "1"
    assert replay["TB_RANDOM_JOBS"] == "1"
    assert replay["TB_RANDOM_PROGRAMS_PER_FAMILY"] == "6"
    assert "TB_RUN_COMMAND" not in replay
