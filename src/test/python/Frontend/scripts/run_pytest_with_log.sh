#!/usr/bin/env bash
# Run Frontend pytest and tee its output to a regression log.
#
# Usage: src/test/python/Frontend/scripts/run_pytest_with_log.sh [pytest arguments...]
# Without pytest arguments, runs the Frontend tests directory.
# Both Verilator and VCS write <artifact_root>/failed.lst when tests fail.
# Pass @<artifact_root>/failed.lst to the same runner to rerun those cases.
#
# Environment:
#   TB_ENABLE_DUT_TESTS=1            Enable DUT integration tests.
#   TB_ARTIFACT_DIR=<dir>            Run artifact root (default: build-frontend/artifacts/<run_id>).
#   TB_REG_LOG_DIR=<dir>             Explicit log directory (timestamped filename).
#   TB_REG_LOG_FILE=<path>           Explicit log path; overrides the log directory.
#                                     Default: <artifact_root>/pytest.log.
#   TB_FAILURE_LOG=<path>            Write failed case tracebacks as they occur.
#                                     Default: <artifact_root>/failures.log.
#   TB_PYTEST_EXIT_STATUS_FILE=<path> Preserve pytest status before VCS exits.
#                                     Default: <artifact_root>/pytest.status.
#   TB_ENV_LOG_LEVEL=<level>         Environment log level (default: INFO).
#   TB_LOG_CLI_LEVEL=<level>         Pytest CLI log level (default: TB_ENV_LOG_LEVEL, then WARNING).
#   TB_PYTEST_DISABLE_RERUNFAILURES=0
#                                     Keep pytest rerunfailures enabled (default: disabled).
#   TB_INCLUDE_FUNCOV_CLOSURE_PENDING=1
#                                     Run strict-xfail closure reachability checks
#                                     that the normal regression excludes.
#   TB_ENABLE_TOFFEE_HTML_REPORT=1   Enable the optional toffee-test HTML report.
#                                     Writes <run>/funcov/funcov.html.
#                                     This report is a viewer, not HIT evidence.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
FRONTEND_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
REPO_DIR="$(cd "${FRONTEND_DIR}/../../../.." && pwd)"
source "${SCRIPT_DIR}/frontend_pylib.sh"
frontend_load_config "${FRONTEND_CONFIG_MODE:-pytest}"
FRONTEND_PYLIB="$(frontend_pylib_path "${REPO_DIR}")"

cd "${REPO_DIR}"
RUN_ID="${TB_RUN_ID:-frontend_pytest_$(date +%Y%m%d_%H%M%S_%N)_$$}"
export TB_RUN_ID="${RUN_ID}"
ARTIFACT_DIR="${TB_ARTIFACT_DIR:-$(frontend_artifacts_root_path "${REPO_DIR}")/${RUN_ID}}"
export TB_FAILURE_LOG="${TB_FAILURE_LOG:-${ARTIFACT_DIR}/failures.log}"
export TB_PYTEST_EXIT_STATUS_FILE="${TB_PYTEST_EXIT_STATUS_FILE:-${ARTIFACT_DIR}/pytest.status}"

if [[ -n "${TB_REG_LOG_FILE:-}" ]]; then
  LOG_FILE="${TB_REG_LOG_FILE}"
elif [[ -n "${TB_REG_LOG_DIR:-}" ]]; then
  LOG_FILE="${TB_REG_LOG_DIR}/pytest_$(date +%Y%m%d_%H%M%S).log"
else
  LOG_FILE="${ARTIFACT_DIR}/pytest.log"
fi

mkdir -p "${ARTIFACT_DIR}" "$(dirname "${LOG_FILE}")" "$(dirname "${TB_PYTEST_EXIT_STATUS_FILE}")"

if [[ $# -eq 0 ]]; then
  set -- "${FRONTEND_DIR}/tests"
fi

CLI_LEVEL="${TB_LOG_CLI_LEVEL}"
PYTEST_DISABLE_RERUNFAILURES="${TB_PYTEST_DISABLE_RERUNFAILURES:-1}"
INCLUDE_FUNCOV_CLOSURE_PENDING="${TB_INCLUDE_FUNCOV_CLOSURE_PENDING:-0}"
ENABLE_TOFFEE_HTML_REPORT="${TB_ENABLE_TOFFEE_HTML_REPORT:-0}"
PENDING_ARGS=()
if [[ "${INCLUDE_FUNCOV_CLOSURE_PENDING}" != "1" ]]; then
  PENDING_ARGS=(-m "not funcov_closure_pending")
fi

echo "[frontend] saving regression log to: ${LOG_FILE}"
echo "[frontend] TB_ENV_LOG_LEVEL=${TB_ENV_LOG_LEVEL}"
if [[ "${INCLUDE_FUNCOV_CLOSURE_PENDING}" == "1" ]]; then
  echo "[frontend] including funcov closure pending reachability checks"
else
  echo "[frontend] excluding funcov closure pending reachability checks"
fi
REPORT_ARGS=()
if [[ "${ENABLE_TOFFEE_HTML_REPORT}" != "0" ]]; then
  REPORT_DIR="${ARTIFACT_DIR}/funcov"
  mkdir -p "${REPORT_DIR}"
  REPORT_ARGS=(--toffee-report --report-dir "${REPORT_DIR}" --report-name funcov.html)
  echo "[frontend] native toffee HTML report: ${REPORT_DIR}/funcov.html"
fi
if [[ "${PYTEST_DISABLE_RERUNFAILURES}" != "0" ]]; then
  echo "[frontend] running: pytest -p no:rerunfailures -q --capture=sys -o log_cli=true --log-cli-level=${CLI_LEVEL} ${REPORT_ARGS[*]} ${PENDING_ARGS[*]} $*"
else
  echo "[frontend] running: pytest -q --capture=sys -o log_cli=true --log-cli-level=${CLI_LEVEL} ${REPORT_ARGS[*]} ${PENDING_ARGS[*]} $*"
fi

export PYTHONPATH="${FRONTEND_DIR}:${FRONTEND_PYLIB}:${PYTHONPATH:-}"
python3 - "${ARTIFACT_DIR}" "${FRONTEND_DIR}" "${FRONTEND_PYLIB}" <<'PY'
import hashlib
import json
import locale
from pathlib import Path
import sys

artifact_dir, frontend_dir, pylib = map(Path, sys.argv[1:])
manifest = pylib.parent / f"frontend_build_manifest.{pylib.name.removeprefix('pylib-')}.json"
testpoints = frontend_dir / "docs/02_testpoint/Frontend_testpoint_v1.0.csv"
metadata = {
    "locale": locale.setlocale(locale.LC_CTYPE),
    "python_text_encoding": locale.getpreferredencoding(False),
    "python_utf8_mode": sys.flags.utf8_mode,
}
for key, path in (("testpoint_csv", testpoints), ("dut_manifest", manifest)):
    metadata[key] = {
        "path": str(path),
        "sha256": hashlib.sha256(path.read_bytes()).hexdigest() if path.is_file() else None,
    }
(artifact_dir / "run_metadata.json").write_text(
    json.dumps(metadata, indent=2) + "\n", encoding="utf-8"
)
PY
if [[ "${TB_ENABLE_DUT_TESTS:-0}" == "1" ]]; then
  frontend_configure_vcs_preload "${REPO_DIR}"
fi
PYTEST_CMD=(pytest -q --capture=sys -o log_cli=true --log-cli-level="${CLI_LEVEL}")
if [[ "${PYTEST_DISABLE_RERUNFAILURES}" != "0" ]]; then
  PYTEST_CMD+=(-p no:rerunfailures)
fi
PYTEST_CMD+=("${REPORT_ARGS[@]}")
PYTEST_CMD+=("${PENDING_ARGS[@]}")
PYTEST_CMD+=("$@")
# A run interrupted before sessionfinish must not reuse a previous status.
: > "${TB_PYTEST_EXIT_STATUS_FILE}"
set +e
"${PYTEST_CMD[@]}" 2>&1 | tee "${LOG_FILE}"
RUN_STATUS=$?
set -e
if [[ -f "${TB_PYTEST_EXIT_STATUS_FILE}" ]]; then
  PYTEST_STATUS="$(<"${TB_PYTEST_EXIT_STATUS_FILE}")"
  if [[ "${PYTEST_STATUS}" =~ ^[0-9]+$ ]] && (( PYTEST_STATUS != 0 )); then
    exit "${PYTEST_STATUS}"
  fi
fi
exit "${RUN_STATUS}"
