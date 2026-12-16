# coding=utf-8

from pathlib import Path

import Frontend_api
import Frontend_env
import pytest
import env
from env import FrontendMonitor
from env import api as env_api
from env.monitors.frontend_monitor import FrontendMonitor as CanonicalFrontendMonitor
from env.runtime import fixtures
from env.core.frontend_env import FrontendEnv
from env.runtime.pylib import frontend_build_root_path, frontend_offset_path, frontend_pylib_path


def test_env_root_contains_only_package_init():
    env_root = Path(__file__).resolve().parents[3] / "env"

    assert sorted(path.name for path in env_root.glob("*.py")) == ["__init__.py"]


def test_frontend_api_re_exports_env_api_and_fixtures():
    assert Frontend_api.create_dut is fixtures.create_dut
    assert Frontend_api.dut is fixtures.dut
    assert Frontend_api.api_Frontend_load_program is env_api.api_Frontend_load_program
    assert Frontend_api.api_Frontend_load_program_file is env_api.api_Frontend_load_program_file
    assert Frontend_api.api_Frontend_load_golden_trace is env_api.api_Frontend_load_golden_trace
    assert Frontend_api.api_Frontend_prepare_program_and_nemu_trace is env_api.api_Frontend_prepare_program_and_nemu_trace
    assert Frontend_api.api_Frontend_run_until_commit is env_api.api_Frontend_run_until_commit
    assert Frontend_api.api_Frontend_run_until_golden_complete is env_api.api_Frontend_run_until_golden_complete
    assert Frontend_api.api_Frontend_inject_icache_ecc_ctrl is env_api.api_Frontend_inject_icache_ecc_ctrl
    assert Frontend_api.api_Frontend_inject_icache_ecc_sram is env_api.api_Frontend_inject_icache_ecc_sram
    assert Frontend_api.api_Frontend_inject_redirect is env_api.api_Frontend_inject_redirect
    assert Frontend_api.api_Frontend_check_pc_sequence is env_api.api_Frontend_check_pc_sequence
    assert Frontend_api.api_Frontend_get_branch_stats is env_api.api_Frontend_get_branch_stats
    assert Frontend_api.api_Frontend_set_log_level is env_api.api_Frontend_set_log_level
    assert Frontend_api.api_Frontend_set_bp_ctrl_enable is env_api.api_Frontend_set_bp_ctrl_enable
    assert Frontend_api.api_Frontend_enable_fst_dump is env_api.api_Frontend_enable_fst_dump
    assert Frontend_api.api_Frontend_pause_fst_dump is env_api.api_Frontend_pause_fst_dump
    assert Frontend_api.api_Frontend_flush_fst_dump is env_api.api_Frontend_flush_fst_dump
    assert sorted(Frontend_api.__all__) == [
        "api_Frontend_check_pc_sequence",
        "api_Frontend_enable_fst_dump",
        "api_Frontend_flush_fst_dump",
        "api_Frontend_get_branch_stats",
        "api_Frontend_inject_icache_ecc_ctrl",
        "api_Frontend_inject_icache_ecc_sram",
        "api_Frontend_inject_redirect",
        "api_Frontend_load_golden_trace",
        "api_Frontend_load_program",
        "api_Frontend_load_program_file",
        "api_Frontend_pause_fst_dump",
        "api_Frontend_prepare_program_and_nemu_trace",
        "api_Frontend_run_until_commit",
        "api_Frontend_run_until_golden_complete",
        "api_Frontend_set_bp_ctrl_enable",
        "api_Frontend_set_log_level",
        "create_dut",
        "dut",
    ]


def test_frontend_env_re_exports_env_objects():
    assert Frontend_env.FrontendEnv is FrontendEnv
    assert Frontend_env.env is fixtures.env
    assert Frontend_env.frontend_init_config is fixtures.frontend_init_config
    assert Frontend_env.full_env is fixtures.full_env
    assert sorted(Frontend_env.__all__) == [
        "FrontendEnv",
        "env",
        "frontend_init_config",
        "full_env",
    ]


def test_env_root_re_exports_frontend_monitor():
    assert FrontendMonitor is CanonicalFrontendMonitor
    assert env.FrontendMonitor is CanonicalFrontendMonitor
    namespace = {}
    exec("from env import *", namespace)
    assert namespace["FrontendMonitor"] is CanonicalFrontendMonitor


def test_frontend_pylib_path_selects_sim_package(monkeypatch):
    monkeypatch.setenv("TB_FRONTEND_SIM", "vcs")

    assert frontend_build_root_path().as_posix().endswith("/build-frontend")
    assert frontend_pylib_path().as_posix().endswith("build-frontend/pylib-vcs")
    assert fixtures._frontend_pylib_path() == frontend_pylib_path()


def test_frontend_artifacts_use_build_frontend_root():
    assert fixtures._data_dir() == frontend_build_root_path() / "artifacts"


def test_frontend_offset_path_uses_selected_sim_package(monkeypatch):
    monkeypatch.setenv("TB_FRONTEND_SIM", "verilator")

    assert frontend_offset_path().as_posix().endswith(
        "build-frontend/pylib-verilator/Frontend/Frontend_offset.yaml"
    )


def test_frontend_pylib_path_rejects_unknown_sim(monkeypatch):
    monkeypatch.setenv("TB_FRONTEND_SIM", "unknown")

    with pytest.raises(RuntimeError, match="TB_FRONTEND_SIM"):
        frontend_pylib_path()
