#!/bin/bash
# 仅手动启动。没有定时器、旧控制器退出回调或自动续跑。
set -euo pipefail
umask 077
here="$(cd "$(dirname "$0")" && pwd -P)"
[[ $# == 4 && "$1" == --start && "$3" =~ ^(pool|repair|blind)$ && "$4" =~ ^[a-zA-Z0-9_]+$ ]] || {
    echo 'usage: launch.sh --start ROOT pool|repair|blind UNIQUE_LABEL' >&2; exit 2; }
root="$(realpath -e "$2")"
source "$here/use_vector_rm.sh"
[[ "$root" == "$MEMBLOCK_PROJECT" ]] || { echo 'ROOT must contain this checkout' >&2; exit 2; }
python3 -B "$here/prepare.py" --check
export MB_ROLL_TOOL="$here/pool.py" MB_ROLL_DB="$root/campaign.sqlite" MB_ROLL_ROLE="$3"
name="roll_$4"
mode="rm_dev_20261202_$name"
run="$root/$name"
sources="$root/rolling.sources.json"
[[ -f "$sources" && -f "$MB_ROLL_DB" && ! -e "$run" && ! -e "$run.controller.log" ]] || exit 2
jobs=50
if [[ "$3" == repair ]]; then jobs=4; fi
cd "$root/XiangShan/mem_ut/ver/ut/memblock/sim"
python3 -B "$MB_ROLL_TOOL" "$MB_ROLL_DB" plan "$root" "$3" "$run.tasks.json"
python3 -B "$here/audit.py" "$MB_ROLL_DB" watch >"$run.audit.log" 2>&1 &
watcher=$!
trap 'kill "$watcher" 2>/dev/null || true; wait "$watcher" 2>/dev/null || true' EXIT
rc=0
bash "$here/run_rm_regression.sh" --mode "$mode" --task-manifest "$run.tasks.json" \
    --source-manifest "$sources" --output-dir "$run" --remote-host eda01 --compile \
    --no-wave --no-coverage --no-fcov --verbosity UVM_NONE --monitor --record \
    --error-limit 1 --timeout-ns 100000000 --min-free-gib 50 --jobs "$jobs" >"$run.controller.log" 2>&1 || rc=$?
printf '%s\n' "$rc" >"$run.controller.rc.tmp"
mv "$run.controller.rc.tmp" "$run.controller.rc"
kill "$watcher" 2>/dev/null || true
wait "$watcher" 2>/dev/null || true
trap - EXIT
python3 -B "$here/audit.py" "$MB_ROLL_DB" once
python3 -B "$here/settle.py" "$MB_ROLL_DB" "$run"
exit "$rc"
