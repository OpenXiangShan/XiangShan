#!/usr/bin/env bash

frontend_load_config() {
  local mode="$1" loader assignments entry
  [[ "${FRONTEND_CONFIG_MODE:-}" != "$mode" ]] || return 0
  loader="$(dirname "${BASH_SOURCE[0]}")/../frontend_config.py"
  if [[ -n "${TB_CONFIG:-}" && "$TB_CONFIG" != /* ]]; then
    export TB_CONFIG="$PWD/$TB_CONFIG"
  fi
  assignments="$(env -u LD_PRELOAD "${FRONTEND_PYTHON:-python3}" "$loader" "$mode")" || return 2
  while IFS= read -r entry; do
    [[ -z "$entry" ]] || export "$entry"
  done <<< "$assignments"
  export FRONTEND_CONFIG_MODE="$mode"
}

frontend_pylib_path() {
  local repo_dir="$1"
  local sim="$TB_FRONTEND_SIM"

  case "${sim,,}" in
    verilator|vcs) printf '%s/build-frontend/pylib-%s\n' "${repo_dir}" "${sim,,}" ;;
    *)
      echo "[frontend][error] TB_FRONTEND_SIM must be one of: verilator vcs" >&2
      return 2
      ;;
  esac
}

frontend_artifacts_root_path() {
  local repo_dir="$1"
  printf '%s/build-frontend/artifacts\n' "${repo_dir}"
}

frontend_configure_vcs_preload() {
  local repo_dir="$1"
  local dut_lib

  [[ "${TB_FRONTEND_SIM,,}" == "vcs" ]] || return 0

  dut_lib="$(frontend_pylib_path "${repo_dir}")/Frontend/libUTFrontend.so"
  if [[ ! -f "${dut_lib}" ]]; then
    echo "[frontend][error] completed VCS DUT library not found: ${dut_lib}" >&2
    echo "[frontend][error] rerun make frontend-vcs before starting a VCS DUT test" >&2
    return 2
  fi
  case ":${LD_PRELOAD:-}:" in
    *":${dut_lib}:"*) ;;
    *) export LD_PRELOAD="${dut_lib}${LD_PRELOAD:+:${LD_PRELOAD}}" ;;
  esac
}
