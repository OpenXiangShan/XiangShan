#!/usr/bin/env bash
# Run each seed in a fresh pytest process with its own artifacts.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
FRONTEND_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
export NOOP_HOME="${NOOP_HOME:-$PWD}"

usage() {
  cat <<'EOF'
Usage: run_random_regression_suite.sh [smoke|nightly] [--rounds N] [--jobs N]

  Default    All Frontend DUT tests, one round.
  nightly    All Frontend DUT tests plus random programs in each round.
             TB_RANDOM_NIGHTLY_ROUNDS defaults to 3; --rounds overrides it.
             TB_RANDOM_PROGRAMS_PER_FAMILY defaults to 4 (16 programs per round).
  smoke      Quick subset, one round by default.
  --jobs N   Run up to N rounds concurrently (overrides TB_RANDOM_JOBS, default 1).
             Parallel rounds save their full output in each artifact directory's round.log.

TB_SEED starts the sequence. Each round adds one. Without an explicit seed,
default and nightly draw a new starting seed per invocation. Smoke starts at 42.
TB_TRANSLATION_RANDOM_SEED and TB_BACKEND_RANDOM_SEED optionally set
independent starting seeds. Translation defaults to the round seed.
Backend derives its default from the round seed.
TB_TRANSLATION_RANDOM_COUNT defaults to 6. TB_FRONTEND_SIM defaults to verilator.
For nightly, TB_RANDOM_NIGHTLY_SEEDS supplies an explicit list of distinct
seeds instead of --rounds. Set TB_INCLUDE_FUNCOV_CLOSURE_PENDING=1 for pending tests.
For VCS, TB_VCS_PYTEST_RUNNER can supply a pytest wrapper. TB_VCS_MERGE_CAMPAIGN_VDB
receives the campaign directory on completion, including failed campaigns.
Otherwise set TB_VCS_MERGE_VDB and TB_VCS_UPDATE_VDB together for passing campaigns.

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
jobs=$TB_RANDOM_JOBS
while (( $# )); do
  case "$1" in
    -h|--help) usage; exit 0 ;;
    --rounds)
      (( $# >= 2 )) || fail "expected --rounds N"
      [[ ${#seed_list[@]} -eq 0 ]] || fail "choose --rounds or TB_RANDOM_NIGHTLY_SEEDS"
      rounds=$2 ;;
    --jobs)
      (( $# >= 2 )) || fail "expected --jobs N"
      jobs=$2 ;;
    *) fail "unexpected argument: $1" ;;
  esac
  shift 2
done
[[ "${rounds}" =~ ^[1-9][0-9]*$ && "${rounds}" -gt 0 && "$((rounds))" == "$rounds" ]] || fail "rounds must be a positive integer"
[[ "$jobs" =~ ^[1-9][0-9]*$ && "$jobs" -gt 0 && "$((jobs))" == "$jobs" ]] || fail "jobs must be a positive integer"
export TB_RANDOM_JOBS=$jobs
if (( jobs > 1 && rounds > 1 )) && [[ ${TB_FRONTEND_SIM,,} == vcs && "$TB_ENABLE_DUT_COVERAGE" != 1 ]]; then
  fail "parallel VCS rounds require TB_ENABLE_DUT_COVERAGE=1 for isolated VDBs"
fi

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
campaign_merger=
if [[ "${TB_FRONTEND_SIM,,}" == vcs ]]; then
  if [[ -n "${TB_VCS_PYTEST_RUNNER:-}" ]]; then
    runner="${TB_VCS_PYTEST_RUNNER}"
    [[ -x "${runner}" ]] || fail "invalid TB_VCS_PYTEST_RUNNER: ${runner}"
    if [[ "${TB_INCLUDE_FUNCOV_CLOSURE_PENDING:-0}" != 1 ]]; then
      pytest_args+=(-m "not funcov_closure_pending")
    fi
  fi
  if [[ "$mode" == nightly && "$TB_ENABLE_DUT_COVERAGE" != 0 ]]; then
    campaign_merger=${TB_VCS_MERGE_CAMPAIGN_VDB:-}
    if [[ -n "$campaign_merger" ]]; then
      [[ -x "$campaign_merger" ]] || fail "invalid TB_VCS_MERGE_CAMPAIGN_VDB: $campaign_merger"
    elif [[ -n "${TB_VCS_MERGE_VDB:-}${TB_VCS_UPDATE_VDB:-}" ]]; then
      [[ -x "${TB_VCS_MERGE_VDB:-}" && -x "${TB_VCS_UPDATE_VDB:-}" ]] ||
        fail "set both TB_VCS_MERGE_VDB and TB_VCS_UPDATE_VDB to executable paths"
      merge_coverage=1
    fi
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
  echo "[frontend-random-suite] campaign=${root} programs_per_family=${TB_RANDOM_PROGRAMS_PER_FAMILY}"
  if [[ -n "$campaign_merger" ]]; then
    local status=0
    if [[ -e "$root" ]]; then
      echo "[frontend-random-suite][error] refusing to reuse campaign root: ${root}" >&2
      return 1
    fi
    "${campaign[@]}" || status=$?
    (( status <= 1 )) && [[ -f "${root}/campaign.json" ]] || return 1
    "$campaign_merger" "$root" || return 1
    return "$status"
  fi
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
select_round() {
  local i=$1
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
  round_root="${TB_ARTIFACT_DIR:-$NOOP_HOME/build-frontend/artifacts/${suite_id}_${suffix}}"
  if (( rounds > 1 )) && [[ -n "${TB_ARTIFACT_DIR:-}" ]]; then
    round_root+="/$suffix"
  fi
}

run_round() {
  local var round_status=0
  export TB_RUN_ID="${suite_id}_${suffix}"
  if (( jobs > 1 )) || [[ -n "${TB_ARTIFACT_DIR:-}" ]]; then
    export TB_ARTIFACT_DIR="$round_root"
  fi
  export TB_SEED="${seed}" TB_TRANSLATION_RANDOM_SEED="${translation_seed}"
  if [[ "${backend_seed}" != derived ]]; then
    export TB_BACKEND_RANDOM_SEED="${backend_seed}"
  fi
  if (( rounds > 1 )); then
    for var in TB_COVERAGE_DIR TB_WAVEFORM_DIR TB_FUNCOV_DIR TB_CASE_LOG_DIR; do
      if [[ -n "${!var:-}" ]]; then
        export "${var}=${!var}/${suffix}"
      fi
    done
    for var in TB_REG_LOG_FILE TB_FAILURE_LOG TB_PYTEST_EXIT_STATUS_FILE; do
      if [[ -n "${!var:-}" ]]; then
        export "${var}=${!var}.${suffix}"
      fi
    done
  fi
  if (( jobs > 1 )); then
    export TB_REG_LOG_FILE="${TB_REG_LOG_FILE:-$round_root/pytest.log}"
    if [[ -n "${TB_VCS_SUMMARY:-}" ]]; then
      export TB_VCS_SUMMARY="$round_root/round.summary"
      : > "$TB_VCS_SUMMARY"
    fi
  fi
  "${runner}" "${pytest_args[@]}" || round_status=1
  if [[ "${mode}" == nightly && ! " ${PYTEST_ADDOPTS:-} " =~ [[:space:]](--collect-only|--co)[[:space:]] ]]; then
    run_campaign || round_status=1
  fi
  return "$round_status"
}

report_failure() {
  local command replay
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
}

# Parse dispatch and final reporting together before any long-running round.
# Exit inside the block so Bash never resumes reading an edited script by offset.
{
if (( jobs == 1 )); then
  for ((i = 0; i < rounds; i++)); do
    select_round "$i"
    echo "[frontend-random-suite] mode=${mode} round=$((i + 1))/${rounds} seed=${seed} backend=${backend_seed} translation=${translation_seed}"
    if ! (run_round); then
      failed=1
      echo "[frontend-random-suite][error] failed seed=${seed}" >&2
      report_failure
    fi
  done
  (( failed == 0 )) || exit 1
  echo "[frontend-random-suite] regression passed for ${rounds} round(s)"
  exit 0
fi

# Each background round leads a process group. Disable job control inside it
# so pytest, flock and the campaign stay in that group during cancellation.
declare -a pids=() started=() failures=()
stop_rounds() {
  local pid
  trap '' INT TERM HUP
  for pid in "${pids[@]}"; do
    kill -TERM -- "-$pid" 2>/dev/null || :
  done
  wait || :
  echo "[frontend-random-suite] stopped: completed=$completed/$rounds" >&2
}
next=0
completed=0
start=$SECONDS
heartbeat=$((start + 300))
trap stop_rounds EXIT
trap 'exit 130' INT
trap 'exit 143' TERM HUP
echo "[frontend-random-suite] mode=$mode rounds=$rounds jobs=$jobs"
while (( completed < rounds )); do
  while (( next < rounds && next - completed < jobs )); do
    select_round "$next"
    mkdir -p "$round_root"
    started[next]=$SECONDS
    echo "[START] round=$((next + 1)) seed=$seed log=$round_root/round.log"
    set -m
    (set +m; run_round) > "$round_root/round.log" 2>&1 &
    pids[next]=$!
    set +m
    ((next += 1))
  done

  for i in "${!pids[@]}"; do
    pid=${pids[i]}
    kill -0 "$pid" 2>/dev/null && continue
    select_round "$i"
    status=PASS
    if ! wait "$pid"; then
      status=FAIL
      failures+=("$i")
      ((failed += 1))
    fi
    unset 'pids[i]'
    ((completed += 1))
    echo "[$status] round=$((i + 1)) seed=$seed elapsed=$((SECONDS - started[i]))s log=$round_root/round.log"
    if [[ -n "${TB_VCS_SUMMARY:-}" ]]; then
      echo "round=$((i + 1)) seed=$seed status=$status log=$round_root/round.log" >> "$TB_VCS_SUMMARY"
      if [[ -f "$round_root/round.summary" ]]; then
        cat "$round_root/round.summary" >> "$TB_VCS_SUMMARY"
      fi
    fi
    echo "[PROGRESS] completed=$completed/$rounds running=$((next - completed)) passed=$((completed - failed)) failed=$failed"
  done
  if (( SECONDS >= heartbeat )); then
    for i in "${!pids[@]}"; do
      select_round "$i"
      echo "[RUNNING] round=$((i + 1)) seed=$seed elapsed=$((SECONDS - started[i]))s"
    done
    heartbeat=$((SECONDS + 300))
  fi
  if (( next == rounds || next - completed == jobs )) && (( completed < rounds )); then
    sleep 1
  fi
done
trap - EXIT INT TERM HUP
echo "[SUMMARY] rounds=$rounds passed=$((completed - failed)) failed=$failed elapsed=$((SECONDS - start))s"
for i in "${failures[@]}"; do
  select_round "$i"
  echo "[FAILED] round=$((i + 1)) seed=$seed log=$round_root/round.log" >&2
  report_failure
done
exit "$((failed != 0))"
}
