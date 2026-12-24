#!/usr/bin/env bash
# 仅设置当前shell；不要source回归目录的环境脚本。
if [[ "${BASH_SOURCE[0]}" == "$0" ]]; then
    printf '请使用 source %q\n' "$0" >&2
    exit 2
fi

export MEMBLOCK_PROJECT="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/../../../../../../.." && pwd -P)"
export MEMBLOCK_XS_HOME="$MEMBLOCK_PROJECT/XiangShan"
export MEMBLOCK_RTL_HOME="${MEMBLOCK_RTL_HOME:-$MEMBLOCK_PROJECT/rtl_v2_f2145ad6dd}"
export MEMBLOCK_RTL_HOME="$(realpath -e "$MEMBLOCK_RTL_HOME")"
export MEMBLOCK_RM_DEV_MODE=rm_dev_20261202

if [[ "$(realpath -e "$(dirname -- "${BASH_SOURCE[0]}")")" != "$MEMBLOCK_XS_HOME/mem_ut/ver/ut/memblock/scripts/rolling_v2" || ! -r "$MEMBLOCK_XS_HOME/AGENTS.md" || ! -r "$MEMBLOCK_RTL_HOME/build/rtl/filelist.f" ]]; then
    printf '独立worktree或配套RTL不可读，请检查环境路径。\n' >&2
    return 2
fi

# 覆盖从其它shell环境继承的入口，远端同样显式定位自己的框架。
export MEMBLOCK_SCRIPT_DIR="$MEMBLOCK_XS_HOME/mem_ut/ver/ut/memblock/scripts"
export REMOTE_WORKDIR="$MEMBLOCK_XS_HOME/mem_ut/ver/ut/memblock/sim"
export REMOTE_ENTRY="$MEMBLOCK_SCRIPT_DIR/eda01_entry.sh"
export REMOTE_STATE_DIR="$REMOTE_WORKDIR/.eda_remote"
unset EDA_REGRESSION_REMOTE_ENTRY REMOTE_PID_FILE REMOTE_LAUNCH_LOG
printf -v EDA_REGRESSION_REMOTE_BOOTSTRAP '%s; export MEMBLOCK_XS_HOME=%q MEMBLOCK_PROJECT=%q MEMBLOCK_RTL_HOME=%q MEMBLOCK_SCRIPT_DIR=%q' \
    'source /usr/share/Modules/init/bash >/dev/null 2>&1 || true; module load synopsys/vcs/Q-2020.03-SP2 license; module load synopsys/verdi/R-2020.12-SP1 license' \
    "$MEMBLOCK_XS_HOME" "$MEMBLOCK_PROJECT" "$MEMBLOCK_RTL_HOME" "$MEMBLOCK_SCRIPT_DIR"
export EDA_REGRESSION_REMOTE_BOOTSTRAP
