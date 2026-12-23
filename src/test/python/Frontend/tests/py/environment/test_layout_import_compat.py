# coding=utf-8

import pytest

from env.runtime import fixtures
from env.runtime.pylib import frontend_build_root_path, frontend_offset_path, frontend_pylib_path


def test_frontend_pylib_path_selects_sim_package(monkeypatch):
    root = frontend_build_root_path()
    assert root.name == "build-frontend"
    for sim in ("vcs", "verilator"):
        monkeypatch.setenv("TB_FRONTEND_SIM", sim)
        package = root / f"pylib-{sim}"
        assert frontend_pylib_path() == fixtures._frontend_pylib_path() == package
        assert frontend_offset_path() == package / "Frontend" / "Frontend_offset.yaml"
        assert fixtures._data_dir() == root / "artifacts"


def test_frontend_pylib_path_rejects_unknown_sim(monkeypatch):
    monkeypatch.setenv("TB_FRONTEND_SIM", "unknown")

    with pytest.raises(RuntimeError, match="TB_FRONTEND_SIM"):
        frontend_pylib_path()
