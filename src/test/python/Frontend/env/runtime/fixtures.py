from __future__ import annotations

import fcntl
import json
import logging
import os
import random
import re
import shutil
import sys
import tempfile
from datetime import datetime
from logging import getLogger
from pathlib import Path

import pytest

from .pylib import frontend_build_root_path, frontend_pylib_path

_HERE = Path(__file__).resolve().parents[2]
_REPO_ROOT = _HERE.parents[3]


def _frontend_pylib_path() -> Path:
    return frontend_pylib_path()


_PYLIB_PATH = _frontend_pylib_path()

for _path in (str(_PYLIB_PATH), str(_HERE)):
    if _path not in sys.path:
        sys.path.insert(0, _path)

from ..api import api_Frontend_load_program
from .dut_factory import create_frontend_dut, is_fake_frontend_dut
from ..support.env_config import DEFAULT_ENV_CONFIG
from ..funcov.runtime_context import (
    FrontendFuncovSampleHub,
    default_pilot_csv_path,
)
from ..runtime.artifact_provenance import file_sha256
from ..core.frontend_env import FrontendEnv
from ..support.logging_utils import configure_env_logging
from .frontend_init import FrontendInitConfig, initialize_frontend


logger = getLogger("env.fixtures")


def _data_dir() -> Path:
    p = frontend_build_root_path() / "artifacts"
    p.mkdir(parents=True, exist_ok=True)
    return p


_DEFAULT_RUN_ID: str | None = None
_VCS_BATCH_DUT = None


def _effective_run_id() -> str:
    global _DEFAULT_RUN_ID
    explicit = os.getenv("TB_RUN_ID", "").strip()
    if explicit:
        return explicit
    if _DEFAULT_RUN_ID is None:
        timestamp = datetime.now().strftime("%Y%m%d_%H%M%S_%f")
        _DEFAULT_RUN_ID = f"frontend_pytest_{timestamp}_{os.getpid()}"
    return _DEFAULT_RUN_ID


def _funcov_dir() -> Path:
    raw = os.getenv("TB_FUNCOV_DIR", "").strip()
    if raw:
        p = Path(raw)
    else:
        artifact_root = os.getenv("TB_ARTIFACT_DIR", "").strip()
        if artifact_root:
            p = Path(artifact_root) / "funcov"
        else:
            p = _data_dir() / _safe_path_component(_effective_run_id()) / "funcov"
    p.mkdir(parents=True, exist_ok=True)
    return p


def _session_toffee_coverage(request):
    from ..funcov.toffee_bridge import ToffeeSessionCoverage

    collector = getattr(request.session, "_frontend_toffee_session_coverage", None)
    if collector is None:
        collector = ToffeeSessionCoverage()
        request.session._frontend_toffee_session_coverage = collector
    return collector


def write_toffee_session_report(session, path: Path | None = None) -> Path | None:
    collector = getattr(session, "_frontend_toffee_session_coverage", None)
    if collector is None:
        return None
    return collector.write(path or (_funcov_dir() / "toffee.funcov.json"))


def toffee_session_report_path(worker_id: str | None = None) -> Path:
    suffix = "" if not worker_id else f".{worker_id}"
    return _funcov_dir() / f"toffee.funcov{suffix}.json"


def _safe_path_component(value: str) -> str:
    text = re.sub(r"[^A-Za-z0-9_.=-]+", "_", str(value).strip())
    return text.strip("._") or "run"


def run_artifact_path(default_dir: Path) -> Path:
    raw = os.getenv("TB_ARTIFACT_DIR", "").strip()
    if raw:
        return Path(raw)
    return default_dir / _safe_path_component(_effective_run_id())


def _artifact_root_dir(request, default_dir: Path) -> Path:
    root = run_artifact_path(default_dir)
    root.mkdir(parents=True, exist_ok=True)
    return root


def _split_env_list(raw: str | None) -> list[str]:
    result: list[str] = []
    seen: set[str] = set()
    for token in re.split(r"[\s,;]+", str(raw or "").strip()):
        if not token or token in seen:
            continue
        seen.add(token)
        result.append(token)
    return result


def _flatten_marker_values(values) -> list[str]:
    if isinstance(values, (str, bytes)):
        values = (values,)
    result: list[str] = []
    for value in values:
        if isinstance(value, (list, tuple, set)):
            result.extend(_flatten_marker_values(value))
        else:
            result.extend(_split_env_list(str(value)))
    return result


def _funcov_targets(request) -> dict[str, list[str]]:
    bin_ids = _split_env_list(os.getenv("TB_FUNCOV_TARGET_BINS", ""))
    tp_ids = _split_env_list(os.getenv("TB_FUNCOV_TARGET_TP_IDS", ""))
    testcases = _split_env_list(os.getenv("TB_FUNCOV_TARGET_TESTCASES", ""))
    node = getattr(request, "node", None)
    if node is not None:
        testcases.extend(
            str(value).strip()
            for value in (getattr(node, "originalname", None), getattr(node, "name", None))
            if str(value or "").strip()
        )
        for marker in node.iter_markers("funcov_bins"):
            bin_ids.extend(_flatten_marker_values(marker.args))
            bin_ids.extend(_flatten_marker_values(marker.kwargs.get("bins", [])))
        for marker in node.iter_markers("funcov_tps"):
            tp_ids.extend(_flatten_marker_values(marker.args))
            tp_ids.extend(_flatten_marker_values(marker.kwargs.get("tps", [])))
    return {
        "bin_ids": _split_env_list(" ".join(bin_ids)),
        "tp_ids": _split_env_list(" ".join(tp_ids)),
        "testcases": _split_env_list(" ".join(testcases)),
    }


def _is_enabled(name: str, default: str = "1") -> bool:
    raw = os.getenv(name, default).strip().lower()
    return raw not in {"0", "false", "off", "no"}


def _vcs_batch_run_enabled() -> bool:
    return (
        os.getenv("TB_FRONTEND_SIM", "").strip().lower() == "vcs"
        and _is_enabled("TB_SKIP_DUT_FINISH", default="0")
    )


def _clear_dut_clock_callbacks(dut) -> None:
    xclock = getattr(dut, "xclock", None)
    if xclock is None:
        return
    for method_name in ("ClearRisCallBacks", "ClearFalCallBacks"):
        method = getattr(xclock, method_name, None)
        if callable(method):
            method()
    xclock.exceptions = None


def _read_int_env(name: str, default: str) -> int:
    raw = os.getenv(name, default).strip()
    try:
        return int(raw, 0)
    except ValueError as exc:
        raise AssertionError(f"{name} must be a valid integer, got: {raw}") from exc


def _test_seed() -> int:
    return _read_int_env("TB_SEED", "1")


def _input_path_metadata(name: str) -> tuple[str | None, str | None]:
    raw = os.getenv(name, "").strip()
    if not raw:
        return None, None
    path = Path(raw).resolve()
    return str(path), file_sha256(path) if path.is_file() else "unavailable"


def _funcov_run_metadata(request, env) -> dict:
    report = getattr(getattr(request, "node", None), "rep_call", None)
    outcome = str(getattr(report, "outcome", "unknown") or "unknown").lower()
    try:
        errors = list(env.get_errors())
    except Exception:
        errors = [{"kind": "checker_error_collection_failed"}]
    node = getattr(request, "node", None)
    node_path = getattr(node, "path", None)
    testcase_path = Path(str(node_path)).resolve() if node_path is not None else None
    seed = _test_seed()
    config = getattr(env, "config", None) or DEFAULT_ENV_CONFIG.with_agent_seeds()
    backend = getattr(config, "backend", None) or DEFAULT_ENV_CONFIG.with_agent_seeds().backend
    run_id = _effective_run_id()
    artifact_root = Path(os.getenv("TB_ARTIFACT_DIR", "") or (_data_dir() / _safe_path_component(run_id))).resolve()
    case_log = str(getattr(getattr(env, "dut", None), "_frontend_case_log_path", "") or "").strip()
    execution = {
        "testcase_nodeid": str(getattr(node, "nodeid", "") or "").strip(),
        "testcase_path": None if testcase_path is None else str(testcase_path),
        "testcase_sha256": (
            "unavailable" if testcase_path is None else file_sha256(testcase_path)
        ),
        "run_command": os.getenv("TB_RUN_COMMAND", "").strip(),
        "artifact_root": str(artifact_root),
        "case_log_path": str(Path(case_log).resolve()) if case_log else None,
        "seed": seed,
        "seeds": {
            "test": seed,
            "backend": int(backend.seed),
            "icache": int(config.icache.seed),
            "ptw": int(config.ptw.seed),
        },
        "random_scenarios": list(getattr(env, "random_scenario_records", [])),
        "initialization": [
            item.metadata() for item in vars(env).get("init_history", [])
        ],
    }
    for env_name, field in (("TB_ASM_PATH", "asm"), ("TB_BIN_PATH", "bin"), ("TB_TRACE_PATH", "trace")):
        path, digest = _input_path_metadata(env_name)
        execution[f"{field}_path"] = path
        execution[f"{field}_sha256"] = digest
    return {
        "outcome": outcome,
        "exit_code": 0 if outcome == "passed" else 1,
        "checker": {"status": "pass" if not errors and outcome == "passed" else "fail", "error_count": len(errors), "errors": errors[:32]},
        "run_id": run_id,
        "execution": execution,
    }


def _artifact_tag(request) -> str:
    tc_name = request.node.name if request is not None else "frontend"
    raw_bin = os.getenv("TB_BIN_PATH", "").strip()
    if not raw_bin:
        return tc_name
    return f"{Path(raw_bin).stem}_{tc_name}"


def _normalize_waveform_format(value: str | None) -> str:
    normalized = "" if value is None else str(value).strip().lower()
    return normalized if normalized in {"fst", "vcd", "fsdb"} else "fst"


def _waveform_format_from_dut(dut) -> str:
    if dut is not None and hasattr(dut, "GetWaveFormat"):
        try:
            waveform_format = str(dut.GetWaveFormat()).strip().lower()
            if waveform_format in {"fst", "vcd", "fsdb"}:
                return waveform_format
        except Exception:
            pass
    if os.getenv("TB_FRONTEND_SIM", "").strip().lower() == "vcs":
        return "fsdb"
    return "fst"


def _waveform_path(request, default_dir: Path, *, waveform_format: str | None = None) -> Path:
    tag = _artifact_tag(request)
    raw = os.getenv("TB_WAVEFORM_PATH", "").strip()
    if raw:
        path = Path(raw.format(tc=tag))
        path.parent.mkdir(parents=True, exist_ok=True)
        return path
    wave_dir = Path(os.getenv("TB_WAVEFORM_DIR", str(_artifact_root_dir(request, default_dir))))
    wave_dir.mkdir(parents=True, exist_ok=True)
    return wave_dir / f"{tag}.{_normalize_waveform_format(waveform_format)}"


def _coverage_path(request, default_dir: Path) -> Path:
    coverage_dir = Path(os.getenv("TB_COVERAGE_DIR", str(_artifact_root_dir(request, default_dir))))
    coverage_dir.mkdir(parents=True, exist_ok=True)
    return coverage_dir / f"{_artifact_tag(request)}.dat"


def _vcs_batch_coverage_path(request, default_dir: Path) -> Path:
    coverage_dir = Path(os.getenv("TB_COVERAGE_DIR", str(_artifact_root_dir(request, default_dir))))
    coverage_dir.mkdir(parents=True, exist_ok=True)
    return coverage_dir / f"{_safe_path_component(_effective_run_id())}_vcs_batch.dat"


def _vcs_coverage_vdb_path(request, default_dir: Path) -> Path:
    coverage_dir = Path(
        os.getenv("TB_COVERAGE_DIR", str(_artifact_root_dir(request, default_dir)))
    )
    coverage_dir.mkdir(parents=True, exist_ok=True)
    return coverage_dir / "Frontend.vdb"


def _prepare_vcs_coverage_vdb(request, default_dir: Path) -> Path | None:
    if os.getenv("TB_FRONTEND_SIM", "").strip().lower() != "vcs":
        return None
    if not _is_enabled("TB_ENABLE_DUT_COVERAGE", default="1"):
        return None
    target = _vcs_coverage_vdb_path(request, default_dir)
    if target.exists():
        return target
    pylib = frontend_pylib_path()
    source = pylib / "Frontend" / "Frontend.vdb"
    # The merger replaces the template directory. Only the snapshot needs its lock.
    with (pylib.parent / ".frontend-vdb.lock").open("a+") as lock:
        fcntl.flock(lock, fcntl.LOCK_SH)
        if not source.is_dir():
            raise RuntimeError(f"compiled VCS coverage template not found: {source}")
        shutil.copytree(source, target)
    testdata = target / "snps" / "coverage" / "db" / "testdata"
    if testdata.is_dir():
        for child in testdata.iterdir():
            if child.is_dir():
                shutil.rmtree(child)
            else:
                child.unlink()
    return target


def _dut_coverage_path(request, default_dir: Path) -> Path:
    if _vcs_batch_run_enabled():
        return _vcs_batch_coverage_path(request, default_dir)
    return _coverage_path(request, default_dir)


def _coverage_ignore_path() -> str | None:
    raw = os.getenv("TB_LINE_COVERAGE_IGNORE", "").strip()
    if raw:
        return raw
    path = _HERE / "Frontend.ignore"
    return str(path) if path.is_file() else None


def _coverage_omit_path() -> Path | None:
    raw = os.getenv("TB_LINE_COVERAGE_OMIT", "").strip()
    path = Path(raw) if raw else _HERE / "Frontend.omit"
    return path if path.is_file() else None


def _line_ranges(lines: list[int]) -> list[str]:
    if not lines:
        return []
    ranges = []
    start = prev = lines[0]
    for line in lines[1:]:
        if line == prev + 1:
            prev = line
            continue
        ranges.append(str(start) if start == prev else f"{start}-{prev}")
        start = prev = line
    ranges.append(str(start) if start == prev else f"{start}-{prev}")
    return ranges


def _expanded_coverage_ignore_path() -> str | None:
    ignore = _coverage_ignore_path()
    omit = _coverage_omit_path()
    if omit is None:
        return ignore

    patterns = [
        line.strip()
        for line in omit.read_text(encoding="utf-8").splitlines()
        if line.strip() and not line.lstrip().startswith("#")
    ]
    if not patterns:
        return ignore

    regexes = [re.compile(pattern) for pattern in patterns]
    lines = []
    if ignore:
        lines.extend(Path(ignore).read_text(encoding="utf-8").splitlines())
    for source in sorted((_REPO_ROOT / "build-frontend" / "rtl").glob("*.sv")):
        matched = []
        for lineno, text in enumerate(source.read_text(errors="ignore").splitlines(), 1):
            if any(regex.search(text) for regex in regexes):
                matched.append(lineno)
        ranges = _line_ranges(matched)
        if ranges:
            lines.append(f"*/build-frontend/rtl/{source.name}:{','.join(ranges)}")

    tmp = tempfile.NamedTemporaryFile(
        "w", encoding="utf-8", suffix=".ignore", prefix="frontend-line-coverage-", delete=False
    )
    with tmp:
        tmp.write("\n".join(line for line in lines if line))
        tmp.write("\n")
    return tmp.name


def _log_path(request, default_dir: Path) -> Path:
    tag = _artifact_tag(request)
    raw = os.getenv("TB_CASE_LOG_PATH", "").strip()
    if raw:
        path = Path(raw.format(tc=tag))
        path.parent.mkdir(parents=True, exist_ok=True)
        return path
    log_dir = Path(os.getenv("TB_CASE_LOG_DIR", "").strip() or str(_artifact_root_dir(request, default_dir)))
    log_dir.mkdir(parents=True, exist_ok=True)
    return log_dir / f"{tag}.log"


def _attach_case_log_handler(path: Path) -> logging.Handler:
    handler = logging.FileHandler(str(path), mode="w", encoding="utf-8")
    handler.setLevel(logging.DEBUG)
    handler.setFormatter(
        logging.Formatter(
            "%(asctime)s %(levelname)-8s %(name)s:%(filename)s:%(lineno)d %(message)s"
        )
    )
    env_logger = logging.getLogger("env")
    env_logger.addHandler(handler)
    return handler


def _drive_external_memory_idle(dut) -> None:
    for name in (
        "auto_inner_icache_client_out_d_valid",
        "auto_inner_icache_client_out_d_bits_opcode",
        "auto_inner_icache_client_out_d_bits_source",
        "auto_inner_icache_client_out_d_bits_denied",
        "auto_inner_icache_client_out_d_bits_data",
        "auto_inner_icache_client_out_d_bits_corrupt",
        "auto_inner_instrUncache_client_out_d_valid",
        "auto_inner_instrUncache_client_out_d_bits_source",
        "auto_inner_instrUncache_client_out_d_bits_denied",
        "auto_inner_instrUncache_client_out_d_bits_data",
        "auto_inner_instrUncache_client_out_d_bits_corrupt",
    ):
        signal = getattr(dut, name, None)
        if signal is not None:
            signal.value = 0


def create_dut(request):
    global _VCS_BATCH_DUT
    configure_env_logging()
    tc_name = request.node.name if request is not None else "frontend"
    data_dir = _data_dir()
    case_log_handler = None
    case_log_path = None
    if _is_enabled("TB_ENABLE_CASE_LOG", default="1"):
        case_log_path = _log_path(request, data_dir)
        case_log_handler = _attach_case_log_handler(case_log_path)
    batch_run = _vcs_batch_run_enabled()
    created_batch_dut = False
    vcs_coverage_vdb = None
    if batch_run or os.getenv("TB_FRONTEND_SIM", "").strip().lower() == "vcs":
        vcs_coverage_vdb = _prepare_vcs_coverage_vdb(request, data_dir)
    if batch_run and _VCS_BATCH_DUT is not None:
        dut = _VCS_BATCH_DUT
    else:
        dut = create_frontend_dut(
            tc_name=tc_name,
            dut_logger=logger,
            vcs_coverage_vdb=None if vcs_coverage_vdb is None else str(vcs_coverage_vdb),
            vcs_coverage_name=_safe_path_component(_effective_run_id()),
        )
        if batch_run:
            _VCS_BATCH_DUT = dut
            created_batch_dut = True
    if (
        request is not None
        and _is_enabled("TB_ENABLE_DUT_TESTS", default="0")
        and is_fake_frontend_dut(dut)
    ):
        pytest.skip(
            "compiled Frontend DUT not found; run `make frontend-verilator` "
            "or `make frontend-vcs` to build the selected "
            "build-frontend/pylib-<sim>/Frontend package before enabling "
            "TB_ENABLE_DUT_TESTS=1"
        )
    waveform_format = _waveform_format_from_dut(dut)

    waveform = _waveform_path(request, data_dir, waveform_format=waveform_format)
    coverage = _dut_coverage_path(request, data_dir)
    try:
        if _is_enabled("TB_ENABLE_FST_DUMP", default="1"):
            waveform.parent.mkdir(parents=True, exist_ok=True)
            dut.SetWaveform(str(waveform))
        if _is_enabled("TB_ENABLE_DUT_COVERAGE", default="1") and (
            not batch_run or created_batch_dut
        ):
            dut.SetCoverage(str(coverage))
        logger.info(
            "dut created: tc=%s waveform=%s coverage=%s case_log=%s",
            tc_name,
            waveform,
            coverage,
            case_log_path,
        )
    except Exception:
        logger.exception("dut setup waveform/coverage failed: tc=%s", tc_name)

    dut.reset.value = 1
    dut.clock.value = 0
    _drive_external_memory_idle(dut)
    setattr(dut, "_frontend_case_log_handler", case_log_handler)
    setattr(dut, "_frontend_case_log_path", None if case_log_path is None else str(case_log_path))
    return dut


def finish_vcs_batch_dut() -> None:
    """Finalize the one reused VCS DUT after pytest has released all cases."""
    global _VCS_BATCH_DUT
    if not _vcs_batch_run_enabled() or _VCS_BATCH_DUT is None:
        return
    dut = _VCS_BATCH_DUT
    _VCS_BATCH_DUT = None
    dut.Finish()


def _suppress_dut_finalizer_for_batch_run(dut) -> None:
    """Keep VCS from calling $finish when pytest releases a function-scoped DUT."""
    if not _is_enabled("TB_SKIP_DUT_FINISH", default="0"):
        return
    dut_type = type(dut)
    if getattr(dut_type, "_frontend_batch_finalizer_suppressed", False):
        return
    if "__del__" not in vars(dut_type):
        return
    dut_type.__del__ = lambda _dut: None
    dut_type._frontend_batch_finalizer_suppressed = True


@pytest.fixture(scope="function")
def dut(request):
    dut = create_dut(request)
    _suppress_dut_finalizer_for_batch_run(dut)
    coverage = _dut_coverage_path(request, _data_dir())
    yield dut
    try:
        if _is_enabled("TB_ENABLE_FST_DUMP", default="1") and hasattr(dut, "FlushWaveform"):
            dut.FlushWaveform()
    except Exception:
        logger.exception("dut waveform flush failed")
    handler = getattr(dut, "_frontend_case_log_handler", None)
    if handler is not None:
        try:
            logging.getLogger("env").removeHandler(handler)
            handler.flush()
            handler.close()
        except Exception:
            logger.exception("dut case log handler teardown failed")
    if not _is_enabled("TB_SKIP_DUT_FINISH", default="0"):
        dut.Finish()
    elif _vcs_batch_run_enabled():
        _clear_dut_clock_callbacks(dut)


@pytest.fixture(scope="function")
def frontend_init_config(request):
    """Per-test startup plan; accepts indirect pytest parameters or a factory."""
    config = getattr(request, "param", None)
    if config is None:
        config = FrontendInitConfig()
    elif callable(config):
        config = config()
    if not isinstance(config, FrontendInitConfig):
        raise TypeError(
            "frontend_init_config must be FrontendInitConfig or a factory returning it"
        )
    return config


@pytest.fixture(scope="function")
def env(dut, request, frontend_init_config):
    configure_env_logging()
    random.seed(_test_seed())
    data_dir = _data_dir()
    funcov_dir = _funcov_dir()
    tag = _artifact_tag(request)
    waveform = _waveform_path(request, data_dir, waveform_format=_waveform_format_from_dut(dut))
    coverage = _dut_coverage_path(request, data_dir)
    functional_coverage_enabled = _is_enabled(
        "TB_ENABLE_FUNCTIONAL_COVERAGE", default="0"
    )
    # This switch controls legacy SampleHub + Toffee sampling only.
    runtime_context = None
    toffee_sink = None
    toffee_direct_models = []
    if functional_coverage_enabled:
        targets = _funcov_targets(request)
        runtime_context = FrontendFuncovSampleHub.from_pilot_csv(
            default_pilot_csv_path(),
            testcase_name=request.node.name if request is not None else "frontend",
            artifact_tag=tag,
            output_dir=funcov_dir,
            waveform_path=waveform,
            line_coverage_path=coverage,
            target_bin_ids=targets["bin_ids"],
            target_tp_ids=targets["tp_ids"],
            target_testcases=targets["testcases"],
        )
    tb = FrontendEnv(
        dut,
        event_sink=(
            None
            if runtime_context is None
            else runtime_context.handle_event
        ),
        config=frontend_init_config.env_config,
    )
    if _is_enabled("TB_BIN_TRACE_PIPELINE", default="0"):
        print(f"[frontend] backend_random_seed: {tb.config.backend.seed}", flush=True)
        print(f"[frontend] icache_random_seed: {tb.config.icache.seed}", flush=True)
        print(f"[frontend] ptw_random_seed: {tb.config.ptw.seed}", flush=True)
    if not vars(dut).get("_frontend_clock_initialized", False):
        dut.InitClock("clock")
        setattr(dut, "_frontend_clock_initialized", True)
    tb.waveform_path = str(waveform)
    tb.line_coverage_path = str(coverage)
    tb.functional_coverage = runtime_context
    if runtime_context is not None:
        from env.funcov.toffee_bridge import ToffeeCoverageSink
        from env.funcov.toffee_runtime import create_toffee_runtime

        runtime_context.attach(tb)
        toffee_sink = ToffeeCoverageSink.from_registry(default_pilot_csv_path())
        runtime_context.attach_toffee_sink(toffee_sink)
        tb.toffee_functional_coverage = toffee_sink

        runtime = create_toffee_runtime(
            runtime_context,
            toffee_sink,
        )
        toffee_direct_models.extend(runtime.cycle_models)
        for model in runtime.event_models:
            runtime_context.attach_toffee_event_model(model)
        runtime_context.attach_toffee_owner_model(runtime.owner_model)
        runtime_context.attach_toffee_uncache_model(runtime.uncache_model)
        tb.functional_coverage = toffee_sink

        def sample_functional_coverage(cycle):
            runtime_context.on_cycle(cycle, tb)
            toffee_sink.on_cycle(cycle)
            for model in toffee_direct_models:
                model.on_cycle(cycle)
            toffee_sink.flush_cycle(cycle)

        dut.StepRis(sample_functional_coverage)
    if not frontend_init_config.defer:
        initialize_frontend(tb, frontend_init_config)
    else:
        # A deferred plan must keep the DUT quiescent until its explicit boot.
        tb._write(tb.clock_reset.reset, 1)
    yield tb
    metadata = _funcov_run_metadata(request, tb)
    waveform.parent.mkdir(parents=True, exist_ok=True)
    waveform.with_suffix(".run.json").write_text(
        json.dumps(metadata, indent=2) + "\n", encoding="utf-8",
    )
    if _is_enabled("TB_ENABLE_TOFFEE_LINE_COVERAGE", default="1") and coverage.is_file():
        from toffee_test.reporter import set_line_coverage

        set_line_coverage(request, str(coverage), ignore=_expanded_coverage_ignore_path())
    if runtime_context is not None and toffee_sink is not None:
        toffee_sink.flush_pending()
        session_coverage = _session_toffee_coverage(request)
        session_coverage.add(toffee_sink.cov_groups)
        session_coverage.set_run_metadata(metadata)
        if request.config.getoption("--toffee-report", default=False):
            from toffee_test.reporter import set_func_coverage

            set_func_coverage(request, toffee_sink.cov_groups)


@pytest.fixture(scope="function")
def full_env(env):
    program = [0x00000013] * 64
    api_Frontend_load_program(env, program, 0x80000000)
    return env
