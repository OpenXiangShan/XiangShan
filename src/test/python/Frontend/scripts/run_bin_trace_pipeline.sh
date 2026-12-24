#!/usr/bin/env bash
# Run one ready-to-run bin through NEMU trace generation and DUT comparison.
# Example from the repository root with the Python runtime already available:
#
#   TB_NEMU_EXEC=ready-to-run/riscv64-nemu-interpreter \
#     src/test/python/Frontend/scripts/run_bin_trace_pipeline.sh \
#       ready-to-run/<case>.bin
#
# To reuse an existing JSONL trace instead of regenerating it, provide the
# trace as the second argument and set TB_SKIP_NEMU=1. Use
# run_bin_trace_suite.sh for a selected multi-bin regression list.
#
# The DUT stage is bounded by TB_PYTEST_TIMEOUT_SECS. NEMU trace generation is
# expected to finish from the finite program input; add an outer timeout only
# as a whole-pipeline watchdog, using a limit based on measured runtime.
#
# Each run creates a unique directory under the selected simulator's artifact
# root below build-frontend/. A
# complete pass reports a completed golden trace with cursor=total,
# pending_work=0, and monitor_errors=0. See --help for optional paths and
# runtime controls.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
FRONTEND_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
REPO_DIR="$(cd "${FRONTEND_DIR}/../../../.." && pwd)"
source "${SCRIPT_DIR}/frontend_pylib.sh"
frontend_load_config trace
FRONTEND_PYLIB="$(frontend_pylib_path "${REPO_DIR}")"
FRONTEND_ARTIFACTS_ROOT="$(frontend_artifacts_root_path "${REPO_DIR}")"
PIPELINE_STAGE="init"
PIPELINE_REASON="not_started"

print_exit_reason() {
  local status=$?
  if [[ "${status}" -eq 0 ]]; then
    echo "[frontend] exit: code=${status} stage=${PIPELINE_STAGE} reason=${PIPELINE_REASON}"
  else
    echo "[frontend][error] exit: code=${status} stage=${PIPELINE_STAGE} reason=${PIPELINE_REASON}" >&2
  fi
}

trap print_exit_reason EXIT

usage() {
  cat <<'EOF'
Usage:
  ./scripts/run_bin_trace_pipeline.sh <bin_path> [trace_jsonl_path] [nemu_log_path] [pytest_target]

Environment variables:
  TB_RUN_ID           Run identifier used in provenance and default artifact layout
  TB_RUN_COMMAND      Reproduction command stored in the funcov artifact
  TB_SEED             Test/global random seed (default: 1)
  TB_BACKEND_RANDOM_SEED, TB_ICACHE_RANDOM_SEED, TB_PTW_RANDOM_SEED
                      Override individual 32-bit agent seeds derived from TB_SEED
  TB_ARTIFACT_DIR     Root directory for this run's artifacts
  TB_COVERAGE_DIR     Coverage output directory; defaults under TB_ARTIFACT_DIR
  TB_WAVEFORM_DIR     Waveform output directory; defaults under TB_ARTIFACT_DIR
  TB_FUNCOV_DIR       Functional coverage JSON/CSV output directory
  TB_CASE_LOG_DIR     Per-case log output directory
  TB_FUNCOV_TARGET_BINS
                      Explicit comma/space-separated target Bin_ID values
  TB_FUNCOV_TARGET_TP_IDS
                      Optional comma/space-separated target TP_ID values
  TB_DUT_BUILD_MANIFEST
                      Build manifest path; defaults to the TB_FRONTEND_SIM-specific manifest
  TB_SKIP_NEMU        Skip NEMU trace generation and use the existing trace_jsonl_path directly (default: 0)
  TB_NEMU_EXEC         NEMU executable path (default: <repo>/ready-to-run/riscv64-nemu-interpreter)
  TB_NEMU_MAX_INSTR    Pass -I to NEMU when > 0 (default: 0)
  TB_TRACE_LIMIT       Limit converted trace entries when > 0 (default: 0)
  TB_TRACE_START_INDEX  Start golden comparison from this jsonl index (default: 0)
  TB_RUN_DUT           Run DUT pytest after trace generation (default: 1)
  TB_TRACE_STAGNANT_CYCLES_LIMIT
                       Early-stop DUT run when golden cursor is stagnant for this many cycles (default: 20000)
  TB_TRACE_STALL_SNAPSHOT_INTERVAL
                       Print stall snapshots every N stagnant cycles when > 0 (default: 5000)
  TB_TRACE_TARGET_CURSOR
                       Stop at this cursor for bounded debug/window evidence
                       (default: 0, disabled)
  TB_TRACE_MAX_CYCLES  Optional DUT cycle budget for test_bin_trace; 0 means run until
                       golden completion (default: 0)
  TB_PYTEST_TIMEOUT_SECS
                       Hard timeout in seconds for DUT pytest stage (default: 6400)
  TB_PYTEST_TARGET     Pytest target path/nodeid
  TB_BASE_ADDR         Program load base addr for DUT test (default: 0x80000000)
  TB_RESET_VECTOR      DUT reset/start PC for bin run (default: TB_BASE_ADDR)
  TB_LOG_LEVEL         Default env and pytest CLI log level (default: INFO)
  TB_ENABLE_REFERENCE_MODEL
                       Enable shared reference model comparisons (default: 1)
  TB_REFERENCE_MODEL_STRICT
                       Make reference model mismatches fail the case (default: 0)
  TB_LOG_CLI_LEVEL     Pytest CLI log level; overrides TB_LOG_LEVEL for pytest only
  TB_ENV_LOG_LEVEL     Environment logger level; overrides TB_LOG_LEVEL for env only
  PYTEST_ADDOPTS       Extra pytest args
                       default: -s -o log_cli=true --log-cli-level=<TB_LOG_CLI_LEVEL/TB_LOG_LEVEL>
  PYTHON               Python executable (default: python3)

Note:
  Python/runtime environment must be activated before running this script.
EOF
}

if [[ $# -lt 1 || $# -gt 4 ]]; then
  PIPELINE_REASON="invalid_arguments"
  usage
  exit 1
fi

if [[ -z "${TB_RUN_COMMAND:-}" ]]; then
  printf -v TB_RUN_COMMAND '%q ' "$0" "$@"
  TB_RUN_COMMAND="${TB_RUN_COMMAND% }"
fi

BIN_PATH="$1"
BIN_BASENAME="$(basename "${BIN_PATH}")"
BIN_STEM="${BIN_BASENAME%.*}"
RUN_ID_DEFAULT="frontend_${BIN_STEM}_$(date +%Y%m%d_%H%M%S)_$$"
RUN_ID="${TB_RUN_ID:-${RUN_ID_DEFAULT}}"
ARTIFACT_ROOT="${TB_ARTIFACT_DIR:-${FRONTEND_ARTIFACTS_ROOT}/${RUN_ID}}"
TB_RUN_ID="${RUN_ID}"
TB_ARTIFACT_DIR="${ARTIFACT_ROOT}"
TB_COVERAGE_DIR="${TB_COVERAGE_DIR:-${ARTIFACT_ROOT}/coverage}"
TB_WAVEFORM_DIR="${TB_WAVEFORM_DIR:-${ARTIFACT_ROOT}/waveforms}"
TB_FUNCOV_DIR="${TB_FUNCOV_DIR:-${ARTIFACT_ROOT}/funcov}"
TB_CASE_LOG_DIR="${TB_CASE_LOG_DIR:-${ARTIFACT_ROOT}/logs}"

TRACE_PATH="${2:-${ARTIFACT_ROOT}/inputs/${BIN_STEM}.trace.jsonl}"
NEMU_LOG_PATH="${3:-${ARTIFACT_ROOT}/inputs/${BIN_STEM}.nemu.log}"
NEMU_EXEC="${TB_NEMU_EXEC:-${REPO_DIR}/ready-to-run/riscv64-nemu-interpreter}"
NEMU_MAX_INSTR="${TB_NEMU_MAX_INSTR:-0}"
TRACE_LIMIT="${TB_TRACE_LIMIT:-0}"
TRACE_START_INDEX="${TB_TRACE_START_INDEX:-0}"
SKIP_NEMU="${TB_SKIP_NEMU:-0}"
RUN_DUT="${TB_RUN_DUT:-1}"
PYTEST_TARGET_DEFAULT="${FRONTEND_DIR}/tests/py/bin_trace/test_bin_trace_dut.py::test_bin_trace"
PYTEST_TARGET="${4:-${TB_PYTEST_TARGET:-${PYTEST_TARGET_DEFAULT}}}"
BASE_ADDR="${TB_BASE_ADDR:-0x80000000}"
RESET_VECTOR="${TB_RESET_VECTOR:-${BASE_ADDR}}"
TRACE_STAGNANT_CYCLES_LIMIT="${TB_TRACE_STAGNANT_CYCLES_LIMIT:-20000}"
TRACE_STALL_SNAPSHOT_INTERVAL="${TB_TRACE_STALL_SNAPSHOT_INTERVAL:-5000}"
TRACE_TARGET_CURSOR="${TB_TRACE_TARGET_CURSOR:-0}"
TRACE_MAX_CYCLES="${TB_TRACE_MAX_CYCLES:-0}"
PYTEST_TIMEOUT_SECS="${TB_PYTEST_TIMEOUT_SECS:-6400}"
PYTHON_BIN="${PYTHON:-python3}"
PYTEST_DISABLE_RERUNFAILURES="${TB_PYTEST_DISABLE_RERUNFAILURES:-1}"
SEED="${TB_SEED:-1}"
export PYTEST_ADDOPTS="${PYTEST_ADDOPTS:--s -o log_cli=true --log-cli-level=${TB_LOG_CLI_LEVEL}}"

if ! [[ "${RUN_ID}" =~ ^[A-Za-z0-9_.=-]+$ ]]; then
  PIPELINE_STAGE="validate_inputs"
  PIPELINE_REASON="invalid_run_id"
  echo "[frontend][error] TB_RUN_ID must contain only A-Z, a-z, 0-9, _, ., =, or -: ${RUN_ID}" >&2
  exit 2
fi

if [[ "${BIN_STEM}" == "microbench" ]]; then
  NEMU_MAX_INSTR=0
  TRACE_LIMIT=0
  echo "[frontend] microbench detected: using run-to-completion bin-trace flow"
fi

directory_has_entries() {
  local directory="$1"
  local entries=()
  [[ -d "${directory}" ]] || return 1
  shopt -s nullglob dotglob
  entries=("${directory}"/*)
  shopt -u nullglob dotglob
  [[ "${#entries[@]}" -gt 0 ]]
}

for output_dir in "${TB_COVERAGE_DIR}" "${TB_WAVEFORM_DIR}" "${TB_FUNCOV_DIR}" "${TB_CASE_LOG_DIR}"; do
  if directory_has_entries "${output_dir}"; then
    PIPELINE_STAGE="validate_inputs"
    PIPELINE_REASON="artifact_output_not_empty"
    echo "[frontend][error] refusing to overwrite non-empty run output directory: ${output_dir}" >&2
    exit 2
  fi
done

echo "[frontend] repo: ${REPO_DIR}"
echo "[frontend] package: ${FRONTEND_DIR}"
echo "[frontend] bin: ${BIN_PATH}"
echo "[frontend] run_id: ${TB_RUN_ID}"
echo "[frontend] run_command: ${TB_RUN_COMMAND}"
echo "[frontend] seed: ${SEED}"
echo "[frontend] artifact_root: ${TB_ARTIFACT_DIR}"
echo "[frontend] coverage_dir: ${TB_COVERAGE_DIR}"
echo "[frontend] waveform_dir: ${TB_WAVEFORM_DIR}"
echo "[frontend] funcov_dir: ${TB_FUNCOV_DIR}"
echo "[frontend] case_log_dir: ${TB_CASE_LOG_DIR}"
echo "[frontend] trace: ${TRACE_PATH}"
echo "[frontend] nemu_log: ${NEMU_LOG_PATH}"
echo "[frontend] nemu_exec: ${NEMU_EXEC}"
echo "[frontend] python: ${PYTHON_BIN}"
echo "[frontend] run_dut: ${RUN_DUT}"
echo "[frontend] pytest_target: ${PYTEST_TARGET}"
echo "[frontend] base_addr: ${BASE_ADDR}"
echo "[frontend] reset_vector: ${RESET_VECTOR}"
echo "[frontend] trace_stagnant_cycles_limit: ${TRACE_STAGNANT_CYCLES_LIMIT}"
echo "[frontend] trace_stall_snapshot_interval: ${TRACE_STALL_SNAPSHOT_INTERVAL}"
echo "[frontend] trace_target_cursor: ${TRACE_TARGET_CURSOR}"
echo "[frontend] trace_max_cycles: ${TRACE_MAX_CYCLES}"
echo "[frontend] trace_start_index: ${TRACE_START_INDEX}"
echo "[frontend] skip_nemu: ${SKIP_NEMU}"
echo "[frontend] pytest_timeout_secs: ${PYTEST_TIMEOUT_SECS}"
echo "[frontend] pytest_disable_rerunfailures: ${PYTEST_DISABLE_RERUNFAILURES}"
echo "[frontend] env_log_level: ${TB_ENV_LOG_LEVEL}"
echo "[frontend] cli_log_level: ${TB_LOG_CLI_LEVEL}"
echo "[frontend] pytest_addopts: ${PYTEST_ADDOPTS}"

cd "${REPO_DIR}"

if [[ ! -f "${BIN_PATH}" ]]; then
  PIPELINE_STAGE="validate_inputs"
  PIPELINE_REASON="bin_not_found"
  echo "[frontend][error] bin not found: ${BIN_PATH}" >&2
  exit 2
fi

if [[ "${SKIP_NEMU}" == "0" ]]; then
  if [[ ! -x "${NEMU_EXEC}" ]]; then
    PIPELINE_STAGE="validate_inputs"
    PIPELINE_REASON="nemu_exec_not_executable"
    echo "[frontend][error] NEMU executable not found or not executable: ${NEMU_EXEC}" >&2
    exit 2
  fi
fi

if ! [[ "${PYTEST_TIMEOUT_SECS}" =~ ^[0-9]+$ ]] || [[ "${PYTEST_TIMEOUT_SECS}" -le 0 ]]; then
  PIPELINE_STAGE="validate_inputs"
  PIPELINE_REASON="invalid_pytest_timeout"
  echo "[frontend][error] TB_PYTEST_TIMEOUT_SECS must be a positive integer, got: ${PYTEST_TIMEOUT_SECS}" >&2
  exit 2
fi

if ! [[ "${TRACE_STAGNANT_CYCLES_LIMIT}" =~ ^[0-9]+$ ]] || [[ "${TRACE_STAGNANT_CYCLES_LIMIT}" -le 0 ]]; then
  PIPELINE_STAGE="validate_inputs"
  PIPELINE_REASON="invalid_stagnant_cycles_limit"
  echo "[frontend][error] TB_TRACE_STAGNANT_CYCLES_LIMIT must be a positive integer, got: ${TRACE_STAGNANT_CYCLES_LIMIT}" >&2
  exit 2
fi

if ! [[ "${TRACE_STALL_SNAPSHOT_INTERVAL}" =~ ^[0-9]+$ ]]; then
  PIPELINE_STAGE="validate_inputs"
  PIPELINE_REASON="invalid_stall_snapshot_interval"
  echo "[frontend][error] TB_TRACE_STALL_SNAPSHOT_INTERVAL must be a non-negative integer, got: ${TRACE_STALL_SNAPSHOT_INTERVAL}" >&2
  exit 2
fi

if ! [[ "${TRACE_START_INDEX}" =~ ^[0-9]+$ ]]; then
  PIPELINE_STAGE="validate_inputs"
  PIPELINE_REASON="invalid_trace_start_index"
  echo "[frontend][error] TB_TRACE_START_INDEX must be a non-negative integer, got: ${TRACE_START_INDEX}" >&2
  exit 2
fi

if ! [[ "${TRACE_TARGET_CURSOR}" =~ ^[0-9]+$ ]]; then
  PIPELINE_STAGE="validate_inputs"
  PIPELINE_REASON="invalid_trace_target_cursor"
  echo "[frontend][error] TB_TRACE_TARGET_CURSOR must be a non-negative integer, got: ${TRACE_TARGET_CURSOR}" >&2
  exit 2
fi

mkdir -p "$(dirname "${TRACE_PATH}")"
if [[ "${SKIP_NEMU}" == "0" ]]; then
  mkdir -p "$(dirname "${NEMU_LOG_PATH}")"
fi
export PYTHONPATH="${FRONTEND_DIR}:${FRONTEND_PYLIB}:${PYTHONPATH:-}"

# Parse through exit before long runs so edits cannot shift Bash's read offset.
{
if [[ "${SKIP_NEMU}" == "0" ]]; then
  PIPELINE_STAGE="trace_generation"
  PIPELINE_REASON="trace_generation_failed"
  env -u LD_PRELOAD "${PYTHON_BIN}" "${FRONTEND_DIR}/tools/nemu_bin_to_golden_trace.py" \
    "${BIN_PATH}" "${TRACE_PATH}" \
    --nemu-exec "${NEMU_EXEC}" \
    --nemu-log "${NEMU_LOG_PATH}" \
    --nemu-max-instr "${NEMU_MAX_INSTR}" \
    --trace-limit "${TRACE_LIMIT}"

  PIPELINE_REASON="trace_generated"
  echo "[frontend] trace done: ${TRACE_PATH}"
else
  if [[ ! -f "${TRACE_PATH}" ]]; then
    PIPELINE_STAGE="validate_inputs"
    PIPELINE_REASON="trace_not_found"
    echo "[frontend][error] existing trace file not found: ${TRACE_PATH}" >&2
    exit 2
  fi
  PIPELINE_STAGE="trace_generation"
  PIPELINE_REASON="trace_reused"
  echo "[frontend] reuse trace: ${TRACE_PATH}"
fi

if [[ "${RUN_DUT}" != "0" ]]; then
  if [[ ! -f "${FRONTEND_DIR}/tests/py/bin_trace/test_bin_trace_dut.py" ]]; then
    PIPELINE_STAGE="validate_inputs"
    PIPELINE_REASON="missing_pytest_entry"
    echo "[frontend][error] missing pytest entry test file: ${FRONTEND_DIR}/tests/py/bin_trace/test_bin_trace_dut.py" >&2
    exit 2
  fi
  frontend_configure_vcs_preload "${REPO_DIR}"
  PYTEST_CMD=("${PYTHON_BIN}" -m pytest -v)
  if [[ "${PYTEST_DISABLE_RERUNFAILURES}" != "0" ]]; then
    PYTEST_CMD+=(-p no:rerunfailures)
  fi
  PYTEST_CMD+=("${PYTEST_TARGET}")
  PIPELINE_STAGE="dut_pytest"
  PIPELINE_REASON="dut_pytest_failed"
  if timeout --foreground "${PYTEST_TIMEOUT_SECS}" env \
    TB_ENABLE_DUT_TESTS=1 \
    TB_BIN_TRACE_PIPELINE=1 \
    TB_BIN_PATH="${BIN_PATH}" \
    TB_ASM_PATH="${TB_ASM_PATH:-}" \
    TB_RUN_COMMAND="${TB_RUN_COMMAND}" \
    TB_SEED="${SEED}" \
    TB_PYTEST_TIMEOUT_SECS="${PYTEST_TIMEOUT_SECS}" \
    TB_SKIP_NEMU="${SKIP_NEMU}" \
    TB_TRACE_LIMIT="${TRACE_LIMIT}" \
    TB_NEMU_MAX_INSTR="${NEMU_MAX_INSTR}" \
    TB_RUN_ID="${TB_RUN_ID}" \
    TB_ARTIFACT_DIR="${TB_ARTIFACT_DIR}" \
    TB_COVERAGE_DIR="${TB_COVERAGE_DIR}" \
    TB_WAVEFORM_DIR="${TB_WAVEFORM_DIR}" \
    TB_FUNCOV_DIR="${TB_FUNCOV_DIR}" \
    TB_CASE_LOG_DIR="${TB_CASE_LOG_DIR}" \
    TB_FUNCOV_TARGET_BINS="${TB_FUNCOV_TARGET_BINS:-}" \
    TB_FUNCOV_TARGET_TP_IDS="${TB_FUNCOV_TARGET_TP_IDS:-}" \
    TB_FUNCOV_TARGET_TESTCASES="${TB_FUNCOV_TARGET_TESTCASES:-}" \
    TB_DUT_BUILD_MANIFEST="${TB_DUT_BUILD_MANIFEST:-}" \
    TB_TRACE_PATH="${TRACE_PATH}" \
    TB_BASE_ADDR="${BASE_ADDR}" \
    TB_RESET_VECTOR="${RESET_VECTOR}" \
    TB_TRACE_STAGNANT_CYCLES_LIMIT="${TRACE_STAGNANT_CYCLES_LIMIT}" \
    TB_TRACE_STALL_SNAPSHOT_INTERVAL="${TRACE_STALL_SNAPSHOT_INTERVAL}" \
    TB_TRACE_TARGET_CURSOR="${TRACE_TARGET_CURSOR}" \
    TB_TRACE_MAX_CYCLES="${TRACE_MAX_CYCLES}" \
    TB_TRACE_START_INDEX="${TRACE_START_INDEX}" \
    "${PYTEST_CMD[@]}"; then
    PIPELINE_REASON="dut_pytest_passed"
  else
    status=$?
    if [[ "${status}" -eq 124 ]]; then
      PIPELINE_REASON="dut_pytest_timeout"
      echo "[frontend][error] DUT pytest timed out after ${PYTEST_TIMEOUT_SECS}s" >&2
    elif [[ "${status}" -gt 128 ]]; then
      PIPELINE_REASON="dut_pytest_terminated_by_signal"
    else
      PIPELINE_REASON="dut_pytest_assertion_or_error"
    fi
    exit "${status}"
  fi
else
  PIPELINE_STAGE="trace_generation"
  PIPELINE_REASON="dut_skipped"
fi

PIPELINE_STAGE="done"
PIPELINE_REASON="completed"
echo "[frontend] done"
exit 0
}
