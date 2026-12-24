#!/usr/bin/env bash
set -euo pipefail

here="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
source "$here/use_vector_rm.sh"
python3 -B "$here/prepare.py" --check
cd "$MEMBLOCK_XS_HOME/mem_ut/ver/ut/memblock/sim"

args=("$@")
for ((i=0; i<${#args[@]}; i++)); do
    case "${args[i]}" in
        --mode)
            value="${args[i+1]-}"
            if [[ "$value" != "$MEMBLOCK_RM_DEV_MODE" && "$value" != "${MEMBLOCK_RM_DEV_MODE}_"* ]]; then
                printf 'mode必须使用 %s 或其下划线后缀，不能复用回归mode。\n' "$MEMBLOCK_RM_DEV_MODE" >&2
                exit 2
            fi
            ;;
        --wave)
            printf '此独立RM验收入口不生成波形。\n' >&2
            exit 2
            ;;
        --output-dir)
            value="${args[i+1]-}"
            [[ -n "$value" ]] || { printf '%s\n' '--output-dir缺少路径。' >&2; exit 2; }
            resolved="$(realpath -m -- "$value")"
            if [[ "$resolved" != "$MEMBLOCK_PROJECT/"* ]]; then
                printf '结果目录必须位于独立开发目录内：%s\n' "$MEMBLOCK_PROJECT" >&2
                exit 2
            fi
            ;;
    esac
done

exec "$MEMBLOCK_SCRIPT_DIR/run_eda_regression.sh" \
    --mode "$MEMBLOCK_RM_DEV_MODE" --verbosity UVM_NONE \
    --no-wave --no-coverage --no-fcov "${args[@]}"
