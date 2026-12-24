# coding=utf-8
"""
Frontend verification environment pytest global config.

This file intentionally stays thin:
  1. add the compiled Frontend pylib to `sys.path`
  2. add the Frontend package root to `sys.path`
  3. ensure the build-frontend artifact directory exists
"""

import os
import sys
from datetime import datetime
from pathlib import Path

import pytest

_TEST_ROOT = os.path.dirname(os.path.abspath(__file__))

if _TEST_ROOT not in sys.path:
    sys.path.insert(0, _TEST_ROOT)

from frontend_config import load_settings, write_run_config

if not os.getenv("FRONTEND_CONFIG_MODE"):
    os.environ.update(load_settings("pytest", os.environ))

from env.runtime.pylib import (
    frontend_build_root_path,
    frontend_pylib_path,
)

_PYLIB_PATH = str(frontend_pylib_path())
_DATA_DIR = str(frontend_build_root_path() / "artifacts")

for _path in (_PYLIB_PATH,):
    if _path not in sys.path:
        sys.path.insert(0, _path)

os.makedirs(_DATA_DIR, exist_ok=True)


@pytest.fixture(autouse=True)
def _random_scenario_context(request):
    from env.support.random_regression import scenario_test_context

    path = request.node.path.relative_to(_TEST_ROOT).as_posix()
    name = request.node.nodeid.split("::", 1)[1]
    with scenario_test_context(f"{path}::{name}"):
        yield


class _FailedTests:
    def __init__(self):
        self.nodeids: dict[str, None] = {}

    def pytest_runtest_logreport(self, report):
        if report.failed:
            self.nodeids[report.nodeid] = None

    def write(self, path: Path) -> None:
        if self.nodeids:
            path.parent.mkdir(parents=True, exist_ok=True)
            temporary = path.with_name(f".{path.name}.{os.getpid()}.tmp")
            temporary.write_text("\n".join(self.nodeids) + "\n", encoding="utf-8")
            temporary.replace(path)
        elif path.is_file():
            path.unlink()


def pytest_addoption(parser):
    parser.addoption(
        "--frontend-dut-only", action="store_true",
        help="Select tests using the Frontend runtime DUT fixture, including indirect users.",
    )


def pytest_collection_modifyitems(config, items):
    if not config.getoption("frontend_dut_only", default=False):
        return

    selected, deselected = [], []
    for item in items:
        # A unit test can override dut with a fake fixture of the same name.
        definitions = item._fixtureinfo.name2fixturedefs.get("dut") if isinstance(item, pytest.Function) else None
        if definitions and definitions[-1].func.__module__ == "env.runtime.fixtures":
            selected.append(item)
        else:
            deselected.append(item)
    config.hook.pytest_deselected(items=deselected)
    items[:] = selected


def pytest_configure(config):
    if not hasattr(config, "workerinput"):
        if not os.getenv("TB_RUN_ID", "").strip():
            os.environ["TB_RUN_ID"] = (
                f"frontend_pytest_{datetime.now().strftime('%Y%m%d_%H%M%S_%f')}_{os.getpid()}"
            )
        # The controller also receives reports from xdist workers.
        config.pluginmanager.register(_FailedTests(), "frontend-failed-tests")
        if not config.getoption("collectonly"):
            from env.runtime.fixtures import run_artifact_path

            write_run_config(run_artifact_path(Path(_DATA_DIR)))
    config.addinivalue_line(
        "markers",
        "funcov_bins(*bin_ids): declare the functional coverage Bin_ID targets for this DUT test",
    )
    config.addinivalue_line(
        "markers",
        "funcov_tps(*tp_ids): declare the testpoint IDs targeted by this DUT test",
    )
    config.addinivalue_line(
        "markers",
        (
            "funcov_closure_pending: keep a currently unreachable coverage-closure "
            "scenario runnable without making it a release-gate failure"
        ),
    )


@pytest.hookimpl(optionalhook=True)
def pytest_testnodedown(node, error):
    del error
    report_path = node.workeroutput.get("toffee_report_path")
    if report_path:
        paths = getattr(node.config, "_frontend_toffee_worker_reports", None)
        if paths is None:
            paths = []
            node.config._frontend_toffee_worker_reports = paths
        paths.append(Path(report_path))


@pytest.hookimpl(trylast=True)
def pytest_sessionfinish(session, exitstatus):
    from env.runtime.fixtures import (
        finish_vcs_batch_dut,
        run_artifact_path,
        toffee_session_report_path,
        write_toffee_session_report,
    )

    config = session.config
    failed_tests = config.pluginmanager.get_plugin("frontend-failed-tests")
    if failed_tests is not None and not config.getoption("collectonly"):
        failed_list = run_artifact_path(Path(_DATA_DIR)) / "failed.lst"
        failed_tests.write(failed_list)
        terminal = config.pluginmanager.get_plugin("terminalreporter")
        if failed_tests.nodeids and terminal is not None:
            terminal.write_line(f"[frontend] failed test list: {failed_list.resolve()}")
            terminal.flush()

    if hasattr(session.config, "workerinput"):
        worker_id = str(session.config.workerinput.get("workerid", "worker"))
        report_path = write_toffee_session_report(
            session, toffee_session_report_path(worker_id)
        )
        if report_path is not None:
            session.config.workeroutput["toffee_report_path"] = str(report_path.resolve())
    else:
        worker_reports = list(getattr(session.config, "_frontend_toffee_worker_reports", []))
        if worker_reports:
            from env.funcov.toffee_bridge import merge_native_toffee_reports

            merge_native_toffee_reports(worker_reports, toffee_session_report_path())
        else:
            write_toffee_session_report(session)
    status_file = os.getenv("TB_PYTEST_EXIT_STATUS_FILE", "").strip()
    if status_file:
        Path(status_file).write_text(f"{int(exitstatus)}\n", encoding="utf-8")
    finish_vcs_batch_dut()


@pytest.hookimpl(hookwrapper=True)
def pytest_runtest_makereport(item, call):
    """Expose phase reports to the fixture that finalizes funcov artifacts."""
    outcome = yield
    report = outcome.get_result()
    setattr(item, f"rep_{report.when}", report)
    if report.failed and os.getenv("TB_FAILURE_LOG", "").strip():
        path = Path(os.environ["TB_FAILURE_LOG"])
        path.parent.mkdir(parents=True, exist_ok=True)
        with path.open("a", encoding="utf-8") as handle:
            handle.write(f"\n===== {item.nodeid} [{report.when}] =====\n")
            handle.write(report.longreprtext)
            handle.write("\n")
