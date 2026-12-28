"""Frontend run settings shared by Bash launchers and standalone pytest."""

import configparser
import os
import sys
from pathlib import Path


DEFAULT_CONFIG = Path(__file__).resolve().parent / "config" / "frontend.ini"
REGRESSION_MODES = {"smoke", "full", "nightly"}
MODES = REGRESSION_MODES | {"pytest", "trace"}
# Only test settings belong here, never tool commands, paths or run identities.
SETTINGS = frozenset("""
TB_FRONTEND_SIM TB_ENABLE_DUT_TESTS TB_SKIP_DUT_FINISH TB_RESET_CYCLES
TB_LOG_LEVEL TB_ENV_LOG_LEVEL TB_LOG_CLI_LEVEL TB_ENABLE_CASE_LOG
TB_ENABLE_DUT_COVERAGE TB_ENABLE_FUNCTIONAL_COVERAGE TB_ENABLE_FST_DUMP
TB_ENABLE_TOFFEE_LINE_COVERAGE TB_ENABLE_TOFFEE_HTML_REPORT
TB_FUNCOV_SAMPLER_DOMAINS TB_FUNCOV_TARGET_BINS TB_FUNCOV_TARGET_TP_IDS
TB_FUNCOV_TARGET_TESTCASES TB_INCLUDE_FUNCOV_CLOSURE_PENDING
TB_ENABLE_REFERENCE_MODEL TB_REFERENCE_MODEL_STRICT
TB_PYTEST_DISABLE_RERUNFAILURES TB_PYTEST_TIMEOUT_SECS
TB_SEED TB_RANDOM_NIGHTLY_SEEDS TB_RANDOM_MAX_TIMELINE_EVENTS TB_RANDOM_FULL_TIMELINE
TB_RANDOM_NIGHTLY_ROUNDS TB_RANDOM_PROGRAMS_PER_FAMILY TB_RANDOM_JOBS
TB_TRANSLATION_RANDOM_COUNT TB_TRANSLATION_RANDOM_START_ORDINAL
TB_TRANSLATION_RANDOM_ALLOW_FAULTS TB_TRANSLATION_RANDOM_SEED
TB_BACKEND_RANDOM_SEED TB_ICACHE_RANDOM_SEED TB_PTW_RANDOM_SEED
TB_RUN_DUT TB_SKIP_NEMU TB_NEMU_MAX_INSTR TB_BASE_ADDR TB_RESET_VECTOR
TB_TRACE_LIMIT TB_TRACE_START_INDEX TB_TRACE_STAGNANT_CYCLES_LIMIT
TB_TRACE_STALL_SNAPSHOT_INTERVAL TB_TRACE_TARGET_CURSOR TB_TRACE_MAX_CYCLES
TB_TRACE_PROGRESS_INTERVAL TB_WAVEFORM_START_CURSOR TB_BIN_TRACE_SUITE_CONTINUE_ON_FAIL
TB_IFU_BIN1103 TB_IFU_HALF_REDIRECT TB_IFU_HALF_WB TB_IFU_HWE_FLUSH
TB_IFU_HWE_MULTICYCLE TB_IFU_HWE_PRESSURE TB_IFU_HWE_PRESSURE_MATRIX
TB_IFU_PRIORITY_NATIVE_BATCH TB_IFU_PRIORITY_NATIVE_CALIBRATION
TB_IFU_HELD_RESPONSE_MAX_CYCLES TB_IFU_HELD_STABLE_CYCLES TB_IFU_REDIRECT_RECOVERY_MAX_CYCLES
TB_BIN815_MAX_CYCLES TB_BPU_ALL_NT_MAX_CYCLES TB_BTB_COMPARE_PROGRAM_MAX_CYCLES
TB_MBTB_COMPARE_PROGRAM_MAX_CYCLES TB_VBTB_SMOKE_MAX_CYCLES
TB_PREFETCH_DEPTH_FILL_MAX_CYCLES TB_PREFETCH_DEPTH_FLUSH_MAX_CYCLES TB_PREFETCH_DEPTH_RECOVERY_MAX_CYCLES
TB_TWO_FETCH_MISS_ASSOC_MAX_CYCLES TB_TWO_FETCH_NO_REPEAT_CYCLES TB_TWO_FETCH_PRESSURE_MAX_CYCLES
TB_TWO_FETCH_REDIRECT_MAX_CYCLES TB_TWO_FETCH_RELEASE_MAX_CYCLES TB_TWO_FETCH_SECOND_TAKEN_MAX_CYCLES
TB_TWO_FETCH_TRAIN_MAX_CYCLES
""".split())


def _parser():
    parser = configparser.ConfigParser(interpolation=None)
    parser.optionxform = str
    return parser


def _apply_log_levels(values, source, mode):
    # Resolve each layer before the next one overrides it. Trace CLI follows
    # the unified level; pytest CLI follows an explicit environment level.
    level = source.get("TB_LOG_LEVEL")
    env_level = source.get("TB_ENV_LOG_LEVEL") or level
    cli_level = source.get("TB_LOG_CLI_LEVEL") or (level if mode == "trace" else env_level)
    if env_level:
        values["TB_ENV_LOG_LEVEL"] = env_level
    if cli_level:
        values["TB_LOG_CLI_LEVEL"] = cli_level


def _file_settings(path, mode):
    parser = _parser()
    with path.open(encoding="utf-8") as stream:
        parser.read_file(stream)
    if parser.defaults():
        raise ValueError(f"{path}: use [common] instead of [DEFAULT]")
    for section in parser.sections():
        if section not in MODES and section not in {"common", "regression"}:
            raise ValueError(f"{path}: unknown section [{section}]")
        for key, value in parser.items(section):
            if key not in SETTINGS:
                raise ValueError(f"{path}: unknown setting {key} in [{section}]")
            if not value or any(c in value for c in "\n\r\0"):
                raise ValueError(f"{path}: {key} requires one nonempty line")
    values = {}
    sections = ["common"]
    if mode in REGRESSION_MODES:
        sections.append("regression")
    if mode != "common":
        sections.append(mode)
    for section in sections:
        if section in parser:
            values.update(parser[section])
            _apply_log_levels(values, parser[section], mode)
    return values


def load_settings(mode, environ):
    """Apply the selected file over shared defaults, preserving explicit environment values."""
    if mode not in MODES and mode != "common":
        raise ValueError(f"unknown Frontend mode: {mode}")
    values = _file_settings(DEFAULT_CONFIG, mode)
    if environ.get("TB_CONFIG"):
        path = Path(environ["TB_CONFIG"]).resolve()
        if path != DEFAULT_CONFIG:
            values.update(_file_settings(path, mode))
    _apply_log_levels(values, environ, mode)
    return {key: value for key, value in values.items() if not environ.get(key)}


def write_run_config(directory):
    from env.support.env_config import DEFAULT_ENV_CONFIG

    mode = os.getenv("FRONTEND_CONFIG_MODE", "pytest")
    values = {key: os.environ[key] for key in sorted(SETTINGS) if os.getenv(key)}
    # Record the actual round, not the list that selected all rounds.
    values.pop("TB_RANDOM_NIGHTLY_SEEDS", None)
    if mode in REGRESSION_MODES:
        values["TB_RANDOM_JOBS"] = "1"
    if mode == "nightly":
        values["TB_RANDOM_NIGHTLY_ROUNDS"] = "1"
    values.setdefault("TB_SEED", "1")
    values.setdefault("TB_ENABLE_DUT_TESTS", "0")
    values.setdefault("TB_ENABLE_FST_DUMP", "1")
    values.setdefault("TB_SKIP_DUT_FINISH", "0")
    config = DEFAULT_ENV_CONFIG.with_agent_seeds()
    for agent in ("backend", "icache", "ptw"):
        values[f"TB_{agent.upper()}_RANDOM_SEED"] = str(getattr(config, agent).seed)
    parser = _parser()
    parser[mode] = values
    directory.mkdir(parents=True, exist_ok=True)
    with (directory / "run_config.ini").open("w", encoding="utf-8") as stream:
        parser.write(stream)


if __name__ == "__main__":
    try:
        for key, value in load_settings(sys.argv[1], os.environ).items():
            print(f"{key}={value}")
    except (ValueError, OSError, configparser.Error) as error:
        sys.exit(f"[frontend][error] {error}")
