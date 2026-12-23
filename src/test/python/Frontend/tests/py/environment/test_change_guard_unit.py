from __future__ import annotations

import os

from change_guard import _HERE, _PYLIB_PATH, build_guard_env


def test_change_guard_env_prepends_frontend_paths_without_dropping_existing_pythonpath() -> None:
    original = {"PYTHONPATH": os.pathsep.join(("/tmp/existing-a", "/tmp/existing-b"))}

    merged = build_guard_env(original)

    pythonpath = merged["PYTHONPATH"].split(os.pathsep)
    assert pythonpath[:2] == [str(_HERE), str(_PYLIB_PATH)]
    assert pythonpath[2:] == ["/tmp/existing-a", "/tmp/existing-b"]
