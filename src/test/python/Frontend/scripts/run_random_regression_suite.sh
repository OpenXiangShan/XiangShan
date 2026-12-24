#!/usr/bin/env bash
# Run each seed in a fresh pytest process with its own artifacts.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
FRONTEND_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
export NOOP_HOME="${NOOP_HOME:-$PWD}"

usage() {
  cat <<'EOF'
Usage: run_random_regression_suite.sh [smoke|nightly] [--rounds N]

  Default    All Frontend DUT tests, one round.
  nightly    All Frontend DUT tests plus random programs in each round.
             TB_RANDOM_NIGHTLY_ROUNDS defaults to 3; --rounds overrides it.
             TB_RANDOM_PROGRAMS_PER_FAMILY defaults to 4 (16 programs per round).
  smoke      Quick subset, one round by default.

TB_SEED starts the sequence. Each round adds one. Without an explicit seed,
default and nightly draw a new starting seed per invocation. Smoke starts at 42.
TB_TRANSLATION_RANDOM_SEED and TB_BACKEND_RANDOM_SEED optionally set
independent starting seeds. Translation defaults to the round seed.
Backend derives its default from the round seed.
TB_TRANSLATION_RANDOM_COUNT defaults to 6. TB_FRONTEND_SIM defaults to verilator.
For nightly, TB_RANDOM_NIGHTLY_SEEDS supplies an explicit list of distinct
seeds instead of --rounds. Set TB_INCLUDE_FUNCOV_CLOSURE_PENDING=1 for pending tests.
For VCS, TB_VCS_PYTEST_RUNNER can supply a pytest wrapper. Set TB_VCS_MERGE_VDB
and TB_VCS_UPDATE_VDB together to merge and publish nightly coverage.

Examples:
  TB_SEED=100 run_random_regression_suite.sh --rounds 5
  TB_RANDOM_NIGHTLY_SEEDS="0x21 0x42" run_random_regression_suite.sh nightly
EOF
}

fail() {
  echo "[frontend-random-suite][error] $*" >&2
  exit 2
}

mode=full
rounds=1
case "${1:-}" in
  smoke) mode=smoke; shift ;;
  nightly) mode=nightly; shift ;;
esac

source "${SCRIPT_DIR}/frontend_pylib.sh"
frontend_load_config "$mode"

seed_list=()
if [[ "$mode" == nightly ]]; then
  rounds="${TB_RANDOM_NIGHTLY_ROUNDS:-3}"
  if [[ -n "${TB_RANDOM_NIGHTLY_SEEDS:-}" ]]; then
    read -r -a seed_list <<< "${TB_RANDOM_NIGHTLY_SEEDS}"
    rounds=${#seed_list[@]}
  fi
  export TB_RANDOM_PROGRAMS_PER_FAMILY="${TB_RANDOM_PROGRAMS_PER_FAMILY:-4}"
  [[ "$TB_RANDOM_PROGRAMS_PER_FAMILY" =~ ^[1-9][0-9]*$ ]] ||
    fail "TB_RANDOM_PROGRAMS_PER_FAMILY must be a positive integer"
fi
case "${1:-}" in
  -h|--help) usage; exit 0 ;;
  --rounds)
    [[ $# -eq 2 ]] || fail "expected --rounds N"
    [[ ${#seed_list[@]} -eq 0 ]] || fail "choose --rounds or TB_RANDOM_NIGHTLY_SEEDS"
    rounds=$2
    shift 2
    ;;
esac
[[ $# -eq 0 ]] || fail "unexpected argument: $1"
[[ "${rounds}" =~ ^[1-9][0-9]*$ && "${rounds}" -gt 0 && "$((rounds))" == "$rounds" ]] || fail "rounds must be a positive integer"

base_seed="${TB_SEED:-42}"
if [[ "$mode" != smoke && -z "${TB_SEED:-}" && ${#seed_list[@]} -eq 0 ]]; then
  base_seed=$(od -An -N4 -tu4 /dev/urandom | tr -d ' ')
fi
declare -A seen=()
validate_seed() {
  local seed=$1
  [[ "$seed" =~ ^(0|[1-9][0-9]*|0[xX][0-9a-fA-F]+)$ ]] || fail "invalid seed: $seed"
}
validate_seed "$base_seed"
validate_seed "${TB_BACKEND_RANDOM_SEED:-0}"
validate_seed "${TB_TRANSLATION_RANDOM_SEED:-0}"
for ((i = 0; i < ${#seed_list[@]}; i++)); do
  seed=${seed_list[i]}
  validate_seed "$seed"
  value=$((seed))
  [[ -z "${seen[$value]:-}" ]] || fail "duplicate seed: $seed"
  seen[$value]=1
done

tests="${FRONTEND_DIR}/tests"
pytest_args=("${tests}" --frontend-dut-only)
if [[ "${mode}" == smoke ]]; then
  smoke_filter='translation_constrained_random_stream_dut or multi_branch_random_positions or multi_cfi_per_ftq_entry or multi_branch_dense_loop or multi_segment_branch_loop or mmio_rvi_non_tail_8b_offsets_deliver_instruction or mmio_fetch_stream or nc_tl_a_backpressure_holds_payload_until_fire or nc_d_response_fault_reports_exception or nc_8b_tail_delivery_uses_correct_second_beat_policy or nc_cfi_instruction_is_delivered_with_control_flow_type or nc_mixed_beat_types_preserve_delivery_order_and_pc_progress or nc_page_tail_delivery_uses_correct_next_page_policy or vector_vtype_instruction_order or ibuffer_empty_bypass'
  pytest_args=(
    "${tests}/py/translation/test_translation_random_regression_dut.py"
    "${tests}/py/bpu/test_multi_branch.py"
    "${tests}/py/mmio/test_mmio_fetch_boundary.py"
    "${tests}/py/uncache/test_nc_fetch_paths.py"
    "${tests}/py/vtype/test_vector_vtype_dut.py"
    "${tests}/py/ibuffer/test_ibuffer_delivery_paths.py"
    -k "${smoke_filter}"
  )
fi

runner="${SCRIPT_DIR}/run_pytest_with_log.sh"
merge_coverage=0
if [[ "${TB_FRONTEND_SIM,,}" == vcs ]]; then
  if [[ -n "${TB_VCS_PYTEST_RUNNER:-}" ]]; then
    runner="${TB_VCS_PYTEST_RUNNER}"
    [[ -x "${runner}" ]] || fail "invalid TB_VCS_PYTEST_RUNNER: ${runner}"
    if [[ "${TB_INCLUDE_FUNCOV_CLOSURE_PENDING:-0}" != 1 ]]; then
      pytest_args+=(-m "not funcov_closure_pending")
    fi
  fi
  if [[ "${mode}" == nightly && "${TB_ENABLE_DUT_COVERAGE}" != 0 && -n "${TB_VCS_MERGE_VDB:-}${TB_VCS_UPDATE_VDB:-}" ]]; then
    [[ -x "${TB_VCS_MERGE_VDB:-}" && -x "${TB_VCS_UPDATE_VDB:-}" ]] ||
      fail "set both TB_VCS_MERGE_VDB and TB_VCS_UPDATE_VDB to executable paths"
    merge_coverage=1
  fi
fi

run_campaign() {
  local root="${TB_ARTIFACT_DIR:-${NOOP_HOME}/build-frontend/artifacts/${TB_RUN_ID}}/random_campaign"
  local campaign=(bash "${tests}/random_case/run_random_campaign.sh" --mode nightly
                  --count "${TB_RANDOM_PROGRAMS_PER_FAMILY}"
                  --master-seed "${TB_SEED}" --output-root "${root}")
  if [[ "${TB_FRONTEND_SIM,,}" == vcs ]]; then
    export TB_SKIP_DUT_FINISH=1
    campaign=(flock -s "${NOOP_HOME}/build-frontend/.frontend-build.lock" "${campaign[@]}")
  fi
  echo "[frontend-random-suite] campaign=${root}"
  "${campaign[@]}" || return 1
  if (( merge_coverage )); then
    local expected
    expected="$("${PYTHON:-python3}" -c 'import json, sys; print(json.load(sys.stdin)["planned_case_count"])' \
      < "${root}/campaign.json")" || return 1
    local databases=("${root}"/cases/*/coverage/Frontend.vdb)
    if [[ ! -d "${databases[0]}" || "${#databases[@]}" != "${expected}" ]]; then
      echo "[frontend-random-suite][error] expected ${expected} VDBs under ${root}/cases" >&2
      return 1
    fi
    "${TB_VCS_MERGE_VDB}" --no-report --output-vdb "${root}/Frontend.vdb" \
      "${databases[@]}" || return 1
    "${TB_VCS_UPDATE_VDB}" "${root}/Frontend.vdb"
  fi
}

export TB_ENABLE_DUT_TESTS=1
[[ -n "${TB_TRANSLATION_RANDOM_COUNT:-}" ]] || unset TB_TRANSLATION_RANDOM_COUNT
suite_id="${TB_RUN_ID:-frontend_random_$(date +%Y%m%d_%H%M%S_%N)_$$}"
failed=0
for ((i = 0; i < rounds; i++)); do
  seed="${seed_list[i]:-$((base_seed + i))}"
  backend_seed=derived
  translation_seed=$seed
  if [[ -n "${TB_BACKEND_RANDOM_SEED:-}" ]]; then
    backend_seed=$((TB_BACKEND_RANDOM_SEED + i))
  fi
  if [[ -n "${TB_TRANSLATION_RANDOM_SEED:-}" ]]; then
    translation_seed=$((TB_TRANSLATION_RANDOM_SEED + i))
  fi
  suffix="round_$((i + 1))_seed_${seed}"
  echo "[frontend-random-suite] mode=${mode} round=$((i + 1))/${rounds} seed=${seed} backend=${backend_seed} translation=${translation_seed}"
  if ! (
    export TB_RUN_ID="${suite_id}_${suffix}"
    export TB_SEED="${seed}" TB_TRANSLATION_RANDOM_SEED="${translation_seed}"
    if [[ "${backend_seed}" != derived ]]; then
      export TB_BACKEND_RANDOM_SEED="${backend_seed}"
    fi
    if (( rounds > 1 )); then
      for var in TB_ARTIFACT_DIR TB_COVERAGE_DIR TB_WAVEFORM_DIR TB_FUNCOV_DIR TB_CASE_LOG_DIR; do
        if [[ -n "${!var:-}" ]]; then
          export "${var}=${!var}/${suffix}"
        fi
      done
      for var in TB_REG_LOG_FILE TB_FAILURE_LOG; do
        if [[ -n "${!var:-}" ]]; then
          export "${var}=${!var}.${suffix}"
        fi
      done
    fi
    round_status=0
    "${runner}" "${pytest_args[@]}" || round_status=1
    if [[ "${mode}" == nightly && ! " ${PYTEST_ADDOPTS:-} " =~ [[:space:]](--collect-only|--co)[[:space:]] ]]; then
      run_campaign || round_status=1
    fi
    exit "${round_status}"
  ); then
    failed=1
    echo "[frontend-random-suite][error] failed seed=${seed}" >&2
    replay=("TB_FRONTEND_SIM=$TB_FRONTEND_SIM")
    if [[ "$mode" == nightly ]]; then
      replay+=("TB_RANDOM_NIGHTLY_SEEDS=$seed" "TB_RANDOM_PROGRAMS_PER_FAMILY=$TB_RANDOM_PROGRAMS_PER_FAMILY")
    else
      replay+=("TB_SEED=$seed")
    fi
    if [[ "$backend_seed" != derived ]]; then
      replay+=("TB_BACKEND_RANDOM_SEED=$backend_seed")
    fi
    if [[ -n "${TB_TRANSLATION_RANDOM_SEED:-}" ]]; then
      replay+=("TB_TRANSLATION_RANDOM_SEED=$translation_seed")
    fi
    replay+=("${TB_REGRESSION_ENTRY:-$0}")
    if [[ "$mode" != full ]]; then
      replay+=("$mode")
    fi
    printf -v command '%q ' "${replay[@]}"
    echo "[frontend-random-suite] replay: ${command% }" >&2
    if [[ -n "${TB_VCS_SUMMARY:-}" ]]; then
      echo "replay=${command% }" >> "$TB_VCS_SUMMARY"
    fi
  fi
done

if (( failed )); then
  exit 1
fi
echo "[frontend-random-suite] regression passed for ${rounds} round(s)"
