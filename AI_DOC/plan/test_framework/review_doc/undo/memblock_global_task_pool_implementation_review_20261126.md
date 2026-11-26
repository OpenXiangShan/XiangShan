# 多配置全局任务池实现 Review

日期：2026-11-26；验收状态更新于2026-11-27。全局池功能coding及必要验证已完成，独立最终验收未发现代码blocker。仓库软件50项通过；真实20为25/25、真实50为55/55、带身份集成2/2通过；原002、003各125/125通过，release4受审清理375/375已完成。campaign累计3137/20800，release6新fast replay RTL问题经两路独立波形review确认，后续状态为STOPPED_RTL_CONFIRMED；所有未完成原seed保留，功能验收不表示campaign COMPLETE。release5第二次清理已真实收尾，receipt及固定verify均确认375/375；清理后独立信用审核通过，累计信用保持3050。最终归档和本地commit另行记录，独立清理许可始终逐批适用。

关联plan：`AI_DOC/plan/test_framework/plan/do/memblock_global_task_pool_formal_plan_20261126.md`。

## 1. 术语与抽象功能说明

| 英文术语 | 当前文档中的中文含义 | 对应代码对象或落点 | 使用场景/示例 |
|---|---|---|---|
| task | 同一tc/ts/cfg/参数的一组seed | TASK_ORDER、tasks目录 | A有2seed，B有3seed，共用同一池 |
| job | 一次编译或一个seed的远端作业 | compile、seed:1001 | 同一seed不能分配给两个任务 |
| controller | 持有mode锁的唯一调度进程 | run_eda_regression.sh | 全部配置共用一个controller |
| owner | controller仍承担远端退出确认与证据持久化责任的作业 | OWNER_ACTIVE、owners.tsv | SSH前先登记；finalized成功后才释放 |
| token | 每次远端执行的独立身份串 | TOKEN、ACK/RC | 旧RC即使seed相同也不能完成新job |
| ACK / RC | worker启动确认/结束返回码文件 | status/*.ack、*.rc | token、job、PGID须一致才可接收 |
| PGID | 远端进程组标识 | PGID | 联停只发送到已验证进程组 |
| active index | 仍需服务的活动作业索引 | ACTIVE_JOB_ORDER | 已完成job移出，未知owner不能释放槽 |
| pending cursor | 单调寻找下一未发seed的位置 | NEXT_PENDING_INDEX | A发完后直接进入B，不从头扫描 |
| watcher | 增量查看活动日志错误的子进程 | start_watcher | 仅看活动job；退出最终摘要另行补查 |
| finalization | 稳定取日志、分类及持久化后关闭责任 | finalize_exited_job | 最终错误先提交，再移除owner |
| final-only | 只在稳定最终日志出现的错误 | maybe_publish_final_trigger | 非零UVM摘要也触发全局首错 |
| finalized | 已发布的单job收尾事实 | status/*.finalized | 不是仅看到worker退出即可建立 |
| global stop | 任意任务触发后全池停止补发并联停 | STOP_REQUESTED | A错误时B活动也联停，C保留PENDING |
| dispatch closed / drain | 因空间门槛永久停止本轮补发/让活动自然结束 | DISPATCH_CLOSED | 空间低不直接TERM活动job |
| projection | 从全局最终结果分出每任务只读视图 | project_eda_task_results.py | 子PASS不等于父批次PASS |
| run identity | 首个seed之前冻结的原运行来源与产物身份 | run_identity.json | 缺少该身份的旧日志不能事后补证清理 |
| source manifest | 外层提供的完整源码路径与SHA清单 | run_source_manifest.json | 原JSON字节冻结，不代表自动证明先前编译来源 |
| release | 绑定新mode、源码、simv及保护集的清理上下文 | release JSON | apply前必须仍与当前产物一致 |
| certificate | 删除前保存的真实PASS证据 | certificates | 含真实结束行、final SHA及保留事实 |
| receipt | 逐文件删除凭据 | receipt JSONL | 中途失败仅能证明已记录的文件 |
| quarantine | 远端身份不确定时留下的隔离记录 | mode.quarantine.tsv | 不得当作空槽继续运行 |
| fingerprint | simv编译能力与身份摘要 | .eda_compile_fingerprint | wave/coverage/fcov复用仍遵循旧门禁 |

## 2. 功能范围、修改前后与正确性检查

原runner一次只绑定一组全局tc/ts/cfg/plus目录。外层逐配置启动controller时，上一配置慢seed尾部会空出槽但下一配置仍需等待。过程反复扫描整个seed集合并物化完整总表，不适合17899seed的公共池。

本轮新增严格七字段任务清单，各task配置独立冻结；单个controller按扁平顺序填全局槽。配置A长尾仍活动时，可启动配置B。活动索引只负责缩小服务范围，原token/ACK/RC、owner、隔离和稳定日志协议继续提供身份真源。单配置接口仍可用，旧七列结果不变；清单模式总表只追加归属列，子投影仍七列。

六类STATE_COUNT是可重建计数缓存，唯一修改入口按旧状态减、新状态加；同状态重复设置不重复累计。最终全表重算核对缓存，不以缓存替代原逐seed状态。NEXT_PENDING_INDEX只在取得候选时前进，不回退；暂停恢复产生新清单，不在同一轮修改游标。

| 检查点 | 实现约束 | 已有证据/边界 |
|---|---|---|
| 参数不串任务 | job局部参数来自JOB_TASK及冻结TASK_* | fill专项不同cfg/plus目录/override通过 |
| 并发总上限 | 所有owner共用JOBS；未知责任不释放 | fake及真实20/50峰值均通过 |
| 首错不漏 | watcher及最终摘要联合，owner关闭前同步提交 | final、two_errors专项通过 |
| 首错先记录再TERM | 完整状态/事件/commit发布后才STOP | stop专项纳秒顺序通过 |
| 磁盘低不误杀 | 首次及补发前限频查询，关闭补发后drain | disk/disk_query/disk_drain通过 |
| 结果不伪造 | 子视图只投影，不生成子controller.rc | 父结果与owner状态仍须消费端验证 |
| 清理不丢证据 | 整批严格PASS、独立清单审核、逐项receipt | 清理20项通过；release4真实375/375完成，release5另行审核及执行 |

## 3. 调用关系与状态来源

| 阶段 | 调用及职责 | 状态来源/结果 |
|---|---|---|
| 输入 | validate_manifest → prepare → freeze_task_configs | 结构全验证后发布规范输入；再冻结cfg/effective |
| 建立作业 | create_managed_job → write_owner_manifest → SSH | 先填owner、加入活动索引，再持久化，最后远端启动 |
| 常规服务 | service_candidates → observe_rc/probe/handle_monitor_triggers | 清单模式只服务活动责任，旧模式保留原全表路径 |
| 收尾 | finalize_exited_job → classify_seed_job → maybe_publish_final_trigger → handle_monitor_triggers | 最终错误在owner有效时提交；finalized/owner发布失败保留责任 |
| 补位 | check_pool_disk_budget → next_pending_job → create_managed_job | 低空间关门；有空槽按原任务顺序发射 |
| 总收尾 | cleanup_controller → 全局物化 → project_eda_task_results | 原协议安全退出；最终一次task投影 |
| 清理准备 | context → locked → facts → publish | 从真实完整日志及配置生成受审候选 |
| 受审删除 | approved → context/locked → facts → unlink_verified | 只删同一受审字节快照中的确切文件 |
| 历史验证 | approved → historical context → verify | 核对保留事实及receipt；不要求后续工作区原样不动 |

以下按函数先给外部抽象职责，再列当前源码及按执行顺序的中文伪代码。源码是当前实现支撑，不表示所有相邻旧协议都在本轮重写。

## 4. Runner关键函数修改

### 4.1 `freeze_task_configs()`

抽象功能描述：在启动远端前为每项任务形成不可串用的配置输入，并把清单展开为唯一seed归属。它不承担远端调度。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`freeze_task_configs`。下列片段支撑本函数的责任及修改后边界。

```bash
freeze_task_configs() {
    local task tc ts cfg source_dir source_cfg frozen effective user_string arg seed
    local -a args=()
    if [[ -n "$TASK_MANIFEST" ]]; then
        python3 "$SCRIPT_DIR/prepare_eda_task_manifest.py" --input "$TASK_MANIFEST" --output-dir "$OUTPUT_DIR" || return 2
    else
        mkdir -p "$OUTPUT_DIR/tasks/default" || return 2
        printf '%s\n' "${SEEDS[@]}" >"$OUTPUT_DIR/tasks/default/seeds.txt" || return 2
        printf '%s\n' "${USER_PLUSARGS[@]}" >"$OUTPUT_DIR/tasks/default/user_plusargs.txt" || return 2
        printf 'default\t%s\t%s\t%s\t%s\n' "$TC" "$TS" "$CFG" "$PLUS_FILE" >"$OUTPUT_DIR/tasks.tsv" || return 2
    fi
    SEEDS=()
    printf 'seed\ttask_id\ttc\tts\tcfg\n' >"$OUTPUT_DIR/job_tasks.tsv" || return 2
    while IFS=$'\t' read -r task tc ts cfg source_dir; do
        TASK_ORDER+=("$task"); TASK_TC[$task]="$tc"; TASK_TS[$task]="$ts"; TASK_CFG[$task]="$cfg"
        source_dir="$(normalize_plus_file_dir "$source_dir")" || return 2
        source_cfg="$(resolve_cfg_file "$source_dir" "$cfg")" || return 2
        frozen="$OUTPUT_DIR/tasks/$task/frozen_plus_cfg"
        [[ -n "$TASK_MANIFEST" ]] || frozen="$OUTPUT_DIR/frozen_plus_cfg"
        mkdir -p "$frozen" || return 2
        cp -- "$source_cfg" "$frozen/$cfg.cfg" && chmod 0444 "$frozen/$cfg.cfg" || return 2
        validate_cfg_plusargs "$frozen/$cfg.cfg" || return 2
        args=(); user_string=""; PLUSARG_SEEN=(); USER_PLUSARGS=()
        while IFS= read -r arg; do
            [[ -n "$arg" ]] || continue
            validate_plusarg "$arg" || return 2
            args+=("$arg"); user_string+="${user_string:+ }$arg"
        done <"$OUTPUT_DIR/tasks/$task/user_plusargs.txt"
        effective="$(make -s -C "$SIM_DIR" eda_print_effective_plusargs cfg="$cfg" plus_file="$frozen" plus_arg="$user_string" | paste -sd' ' -)" || return 2
        TASK_PLUS[$task]="$frozen"; TASK_HASH[$task]="$(sha256sum "$frozen/$cfg.cfg" | awk '{print $1}')"
        TASK_USER[$task]="$user_string"
        printf '%s\n' "$effective" >"$OUTPUT_DIR/tasks/$task/effective_plusargs.txt" || return 2
        {
            printf 'task_id=%s\ntc=%s\nts=%s\ncfg=%s\nmode=%s\njobs=%s\n' "$task" "$tc" "$ts" "$cfg" "$MODE" "$JOBS"
            printf 'source_plus_file=%s\nsource_cfg=%s\nfrozen_cfg=%s\ncfg_sha256=%s\n' "$source_dir" "$source_cfg" "$frozen/$cfg.cfg" "${TASK_HASH[$task]}"
            printf 'user_plusargs=%s\neffective_plusargs=%s\n' "$user_string" "$effective"
            printf 'wave=%s\ncoverage=%s\nfcov=%s\ntimeout_ns=%s\nverbosity=%s\nmonitor=%s\nrecord=%s\nerror_limit=%s\n' "$WAVE_ON" "$COVERAGE_ON" "$FCOV_ON" "$TIMEOUT_NS" "$VERBOSITY" "$MONITOR_ON" "$RECORD_ON" "$ERROR_LIMIT"
        } | atomic_write "$OUTPUT_DIR/tasks/$task/config.txt" || return 2
        while IFS= read -r seed; do
            SEEDS+=("$seed"); SEED_TASK[$seed]="$task"
            printf '%s\t%s\t%s\t%s\t%s\n' "$seed" "$task" "$tc" "$ts" "$cfg" >>"$OUTPUT_DIR/job_tasks.tsv" || return 2
        done <"$OUTPUT_DIR/tasks/$task/seeds.txt"
        if [[ "${#TASK_ORDER[@]}" -eq 1 ]]; then
            TC="$tc"; TS="$ts"; CFG="$cfg"; PLUS_FILE="$source_dir"; CFG_FILE="$source_cfg"
            FROZEN_PLUS_FILE="$frozen"; CFG_HASH="${TASK_HASH[$task]}"; EFFECTIVE_PLUSARGS="$effective"
            USER_PLUSARGS_STRING="$user_string"
        fi
    done <"$OUTPUT_DIR/tasks.tsv"
    USER_PLUSARGS=(); [[ -z "$USER_PLUSARGS_STRING" ]] || read -r -a USER_PLUSARGS <<<"$USER_PLUSARGS_STRING"
    printf '%s\n' "${SEEDS[@]}" >"$OUTPUT_DIR/seeds.txt" || return 2
    printf '%s\n' "${USER_PLUSARGS[@]}" >"$OUTPUT_DIR/user_plusargs.txt" || return 2
    printf '%s\n' "$EFFECTIVE_PLUSARGS" >"$OUTPUT_DIR/effective_plusargs.txt" || return 2
}
```

中文伪代码：清单模式先规范输入；旧模式建立default任务。依任务冻结cfg并校验，读取其覆盖参数并调用Makefile合并；保存任务config及seed归属。首任务提供旧根文件兼容视图。

### 4.2 `service_candidates()`

抽象功能描述：为原服务入口提供本轮应检查的作业集合，不判断作业是否已结束。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`service_candidates`。下列片段支撑本函数的责任及修改后边界。

```bash
service_candidates() {
    SERVICE_JOBS=()
    if [[ -n "$TASK_MANIFEST" && "$ACTIVE_INDEX_READY" -eq 1 ]]; then
        SERVICE_JOBS=("${ACTIVE_JOB_ORDER[@]}")
    else
        SERVICE_JOBS=("${JOB_ORDER[@]}")
    fi
}
```

中文伪代码：清单模式且索引已建立时返回活动索引；否则返回原完整JOB_ORDER。

### 4.3 `refresh_active_jobs()`

抽象功能描述：在服务之后移除已确认不再承担责任的索引项；它不自行释放owner。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`refresh_active_jobs`。下列片段支撑本函数的责任及修改后边界。

```bash
refresh_active_jobs() {
    local job
    local -a kept=()
    for job in "${ACTIVE_JOB_ORDER[@]}"; do
        [[ "${OWNER_ACTIVE[$job]:-0}" -eq 0 ]] || kept+=("$job")
    done
    ACTIVE_JOB_ORDER=("${kept[@]}")
}
```

中文伪代码：遍历当前活动索引；只保留OWNER_ACTIVE不为0的项；整体替换索引。

### 4.4 `write_owner_manifest()`

抽象功能描述：将当前仍承担责任的作业身份持久化，供退出审计和后续controller检查。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`write_owner_manifest`。下列片段支撑本函数的责任及修改后边界。

```bash
write_owner_manifest() {
    local tmp="$OWNER_FILE.tmp.$$.$RANDOM" job
    local -a candidates=()
    service_candidates; candidates=("${SERVICE_JOBS[@]}")
    {
        printf 'job_id\ttoken\tpgid\tremote_phase\trun_id\thost\tcreated_epoch\tupdated_at\n'
        for job in "${candidates[@]}"; do
            [[ "${OWNER_ACTIVE[$job]:-0}" -eq 1 ]] || continue
            printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
                "$job" "${TOKEN[$job]}" "${PGID[$job]:-UNKNOWN}" "${REMOTE_PHASE[$job]}" \
                "${JOB_RUN_ID[$job]:-$RUN_ID}" "${JOB_HOST[$job]:-$FINAL_REMOTE_HOST}" "${OWNER_CREATED[$job]}" "$(date '+%F_%T_%Z')"
        done
    } >"$tmp" || { rm -f "$tmp"; return 1; }
    mv -fT "$tmp" "$OWNER_FILE" || { rm -f "$tmp"; return 1; }
}
```

中文伪代码：取得服务候选；写表头和每个active owner身份；原子发布；失败向调用者传播。

### 4.5 `write_quarantine()`

抽象功能描述：把无法证明远端身份安全的作业保存为隔离事实，阻止以后误复用mode。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`write_quarantine`。下列片段支撑本函数的责任及修改后边界。

```bash
write_quarantine() {
    local tmp="$QUARANTINE_FILE.tmp.$$.$RANDOM" job wrote=0
    local -a candidates=()
    service_candidates; candidates=("${SERVICE_JOBS[@]}")
    {
        printf 'mode\trun_id\thost\tjob_id\ttoken\tpgid\tresult_state\tremote_phase\treason\tupdated_at\n'
        for job in "${candidates[@]}"; do
            [[ "${REMOTE_PHASE[$job]:-}" == "REMOTE_UNKNOWN" ]] || continue
            printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
                "$MODE" "${JOB_RUN_ID[$job]:-$RUN_ID}" "${JOB_HOST[$job]:-$FINAL_REMOTE_HOST}" "$job" "${TOKEN[$job]:-unknown}" \
                "${PGID[$job]:-UNKNOWN}" "${RESULT_STATE[$job]:-PENDING}" \
                "${REMOTE_PHASE[$job]}" "${UNKNOWN_REASON[$job]:-unknown}" "$(date '+%F %T %Z')"
            wrote=1
        done
    } >"$tmp" || { rm -f "$tmp"; return 1; }
    if [[ "$wrote" -eq 1 ]]; then mv -fT "$tmp" "$QUARANTINE_FILE"; else rm -f "$tmp" "$QUARANTINE_FILE"; fi
}
```

中文伪代码：遍历服务候选，只记录REMOTE_UNKNOWN；存在未知项则原子发布，否则沿原规则移除空隔离。

### 4.6 `set_seed_state()`

抽象功能描述：统一更新单seed分类与可重建统计缓存，并发布状态文件。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`set_seed_state`。下列片段支撑本函数的责任及修改后边界。

```bash
set_seed_state() {
    local job="$1" state="$2" reason="${3:-}" seed
    seed="${JOB_SEED[$job]}"
    local previous="${RESULT_STATE[$job]}"
    if [[ "$state" != "$previous" ]]; then
        STATE_COUNT[$previous]=$(( ${STATE_COUNT[$previous]} - 1 ))
        STATE_COUNT[$state]=$(( ${STATE_COUNT[$state]} + 1 ))
    fi
    RESULT_STATE[$job]="$state"
    [[ -z "$reason" ]] || FAILURE_REASON[$job]="$reason"
    {
        printf 'state=%s\n' "$state"
        printf 'reason=%s\n' "$reason"
        printf 'updated_at=%s\n' "$(date '+%F %T %Z')"
    } | atomic_write "$STATUS_DIR/$seed.state"
}
```

中文伪代码：读旧状态；状态变化则旧类减一新类加一；赋新状态及原因；原子写state文件。

### 4.7 `write_monitor_events()`

抽象功能描述：将已经接受的错误事件保存为全局审计表，并在清单模式附上任务归属。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`write_monitor_events`。下列片段支撑本函数的责任及修改后边界。

```bash
write_monitor_events() {
    local job seed
    {
        printf 'seed\tcount\ttriggered_at\tline'
        [[ -z "$TASK_MANIFEST" ]] || printf '\ttask_id\ttc\tts\tcfg'
        printf '\n'
        for job in "${JOB_ORDER[@]}"; do
            [[ -n "${TRIGGER_COUNT[$job]:-}" ]] || continue
            seed="${JOB_SEED[$job]}"
            printf '%s\t%s\t%s\t%s' "$seed" "${TRIGGER_COUNT[$job]}" "${TRIGGER_TIME[$job]}" "${TRIGGER_LINE[$job]}"
            if [[ -n "$TASK_MANIFEST" ]]; then
                local task="${JOB_TASK[$job]}"
                printf '\t%s\t%s\t%s\t%s' "$task" "${TASK_TC[$task]}" "${TASK_TS[$task]}" "${TASK_CFG[$task]}"
            fi
            printf '\n'
        done
    } | atomic_write "$OUTPUT_DIR/monitor_events.tsv"
}
```

中文伪代码：遍历原job顺序；只输出已有触发计数的seed；清单模式追加task/tc/ts/cfg后原子发布。

### 4.8 `write_progress_records()`

抽象功能描述：为监控提供当前进度，并在初始化、首错和最终边界物化全局结果。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`write_progress_records`。下列片段支撑本函数的责任及修改后边界。

```bash
write_progress_records() {
    local final="${1:-0}" planned="${#SEEDS[@]}" running=0 pass=0 fail=0 infra=0 incomplete=0 aborted=0 pending=0 unknown=0
    local job state completed settled remaining progress
    local -a success=() failed=() not_run=()
    if [[ -n "$TASK_MANIFEST" && "$final" -eq 0 ]]; then
        pass="${STATE_COUNT[PASS]}"; fail="${STATE_COUNT[FAIL]}"; infra="${STATE_COUNT[INFRA]}"
        incomplete="${STATE_COUNT[INCOMPLETE]}"; aborted="${STATE_COUNT[ABORTED]}"; pending="${STATE_COUNT[PENDING]}"
        for job in "${ACTIVE_JOB_ORDER[@]}"; do
            [[ "${OWNER_ACTIVE[$job]:-0}" -eq 1 ]] || continue
            [[ "${REMOTE_PHASE[$job]:-}" != REMOTE_UNKNOWN ]] || unknown=$((unknown+1))
            [[ "$job" != seed:* ]] || running=$((running+1))
        done
        progress="planned=$planned completed=$((pass+fail)) running=$running pass=$pass fail=$fail infra=$infra incomplete=$incomplete aborted=$aborted pending=$pending remote_unknown_jobs=$unknown"
        if [[ "$progress" != "$LAST_PROGRESS" ]]; then
            log_info "$progress"; LAST_PROGRESS="$progress"
            [[ "$RECORD_ON" -eq 0 ]] || printf '%s\n' "$progress" | atomic_write "$OUTPUT_DIR/progress.log" || return 1
        fi
        return 0
    fi
    for job in "${JOB_ORDER[@]}"; do
        [[ "${REMOTE_PHASE[$job]:-}" == REMOTE_UNKNOWN ]] && unknown=$((unknown + 1))
        [[ "$job" == seed:* ]] || continue
        state="${RESULT_STATE[$job]}"
        case "$state" in
            PASS) pass=$((pass + 1)); success+=("${JOB_SEED[$job]}") ;;
            FAIL) fail=$((fail + 1)); failed+=("${JOB_SEED[$job]}") ;;
            INFRA) infra=$((infra + 1)); failed+=("${JOB_SEED[$job]}") ;;
            INCOMPLETE) incomplete=$((incomplete + 1)); failed+=("${JOB_SEED[$job]}") ;;
            ABORTED) aborted=$((aborted + 1)); failed+=("${JOB_SEED[$job]}") ;;
            PENDING)
                pending=$((pending + 1))
                if [[ "$final" -eq 1 && "${REMOTE_PHASE[$job]:-}" == PENDING ]]; then
                    not_run+=("${JOB_SEED[$job]}")
                fi
                ;;
        esac
        case "${REMOTE_PHASE[$job]:-}" in LAUNCHING|OWNED|RC_SEEN) running=$((running + 1));; esac
    done
    if [[ -n "$TASK_MANIFEST" && "$final" -eq 1 ]]; then
        [[ "$pass" -eq "${STATE_COUNT[PASS]}" && "$fail" -eq "${STATE_COUNT[FAIL]}" && "$infra" -eq "${STATE_COUNT[INFRA]}" && "$incomplete" -eq "${STATE_COUNT[INCOMPLETE]}" && "$aborted" -eq "${STATE_COUNT[ABORTED]}" && "$pending" -eq "${STATE_COUNT[PENDING]}" ]] || {
            log_error "pool state count does not match authoritative results"; return 1;
        }
    fi
    completed=$((pass + fail)); settled=$((pass + fail + infra + incomplete + aborted)); remaining=$((planned - completed))
    progress="planned=$planned completed=$completed remaining=$remaining running=$running pass=$pass fail=$fail infra=$infra incomplete=$incomplete aborted=$aborted remote_unknown_jobs=$unknown not_run=${#not_run[@]}"
    if [[ "$progress" != "$LAST_PROGRESS" || "$final" -eq 1 ]]; then log_info "$progress"; LAST_PROGRESS="$progress"; fi
    [[ "$RECORD_ON" -eq 1 ]] || return 0
    {
        printf 'run_id=%s\ntestcase=%s\ncfg=%s\nmode=%s\n' "$RUN_ID" "$TC" "$CFG" "$MODE"
        printf '%s\nsettled=%s\n' "$progress" "$settled"
        printf 'success_seeds=%s\nfailed_seeds=%s\nupdated_at=%s\n' "${success[*]:-}" "${failed[*]:-}" "$(date '+%F %T %Z')"
    } | atomic_write "$OUTPUT_DIR/progress.log" || return 1
    printf '%s\n' "${success[@]}" | atomic_write "$OUTPUT_DIR/success_seeds.txt" || return 1
    printf '%s\n' "${failed[@]}" | atomic_write "$OUTPUT_DIR/failed_seeds.txt" || return 1
    [[ "$final" -eq 0 ]] || printf '%s\n' "${not_run[@]}" | atomic_write "$OUTPUT_DIR/not_run_seeds.txt" || return 1
    {
        printf 'seed\tresult_state\tremote_phase\trc\tuvm_count\tlog\treason'
        if [[ -n "$TASK_MANIFEST" ]]; then printf '\ttask_id\ttc\tts\tcfg'; fi
        printf '\n'
        for job in "${JOB_ORDER[@]}"; do
            [[ "$job" == seed:* ]] || continue
            printf '%s\t%s\t%s\t%s\t%s\t%s\t%s' "${JOB_SEED[$job]}" "${RESULT_STATE[$job]}" \
                "${REMOTE_PHASE[$job]}" "${RC[$job]:-}" "${UVM_COUNT[$job]:-}" \
                "${FINAL_LOG[$job]:-${LOG_PATH[$job]:-}}" "${FAILURE_REASON[$job]:-}"
            if [[ -n "$TASK_MANIFEST" ]]; then
                local task="${JOB_TASK[$job]}"
                printf '\t%s\t%s\t%s\t%s' "$task" "${TASK_TC[$task]}" "${TASK_TS[$task]}" "${TASK_CFG[$task]}"
            fi
            printf '\n'
        done
    } | atomic_write "$OUTPUT_DIR/results.tsv"
}
```

中文伪代码：普通清单过程读取六类计数和活动责任，仅写短progress并返回。其它边界全表统计；最终核对缓存；按旧列及可选任务归属列写结果和清单。

### 4.9 `handle_monitor_triggers()`

抽象功能描述：接收已验证错误、持久化首错事实并请求全池停止；不执行远端finalization。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`handle_monitor_triggers`。下列片段支撑本函数的责任及修改后边界。

```bash
handle_monitor_triggers() {
    [[ "$MONITOR_ON" -eq 1 ]] || return 0
    local job seed trigger trigger_seed trigger_token count line triggered_at found=0 commit_failed=0
    local -a candidates=()
    service_candidates; candidates=("${SERVICE_JOBS[@]}")
    for job in "${candidates[@]}"; do
        [[ "$job" == seed:* ]] || continue
        seed="${JOB_SEED[$job]}"; trigger="$MONITOR_DIR/$seed.trigger"
        [[ -f "$trigger" && -z "${TRIGGER_HANDLED[$job]+x}" ]] || continue
        trigger_seed="$(read_key "$trigger" seed)"; trigger_token="$(read_key "$trigger" token)"
        count="$(read_key "$trigger" count)"; line="$(read_key "$trigger" line)"; triggered_at="$(read_key "$trigger" triggered_at)"
        if [[ "$trigger_seed" != "$seed" || "$trigger_token" != "${TOKEN[$job]}" || ! "$count" =~ ^[1-9][0-9]*$ ]]; then
            RECORD_INFRA_FAILURE=1; STOP_REASON="invalid monitor trigger for seed $seed"; STOP_REQUESTED=1; continue
        fi
        [[ -n "$FIRST_ERROR_JOB" ]] || FIRST_ERROR_JOB="$job"
        TRIGGER_HANDLED[$job]=1; TRIGGER_COUNT[$job]="$count"; TRIGGER_LINE[$job]="$line"; TRIGGER_TIME[$job]="$triggered_at"
        UVM_COUNT[$job]="$count"
        if ! set_seed_state "$job" FAIL "UVM error/fatal threshold $ERROR_LIMIT reached"; then
            RECORD_INFRA_FAILURE=1
            commit_failed=1
        fi
        found=1
    done
    [[ "$found" -eq 1 ]] || return 0
    write_monitor_events || commit_failed=1
    if [[ "$RECORD_ON" -eq 1 ]]; then write_progress_records 2 || commit_failed=1; fi
    if [[ "$commit_failed" -eq 0 && "$MONITOR_COMMIT" != COMMITTED ]]; then
        {
            printf 'run_id=%s\ncommitted_at=%s\ncommitted_epoch_ns=%s\n' \
                "$RUN_ID" "$(date '+%F %T %Z')" "$(date +%s%N)"
            printf 'first_error_job=%s\ntask_id=%s\n' "$FIRST_ERROR_JOB" "${JOB_TASK[$FIRST_ERROR_JOB]}"
        } | atomic_write "$OUTPUT_DIR/monitor_failure.committed" || commit_failed=1
    fi
    if [[ "$commit_failed" -ne 0 ]]; then
        # 已发现错误与已完成持久提交不同；失败项必须在finalization重试时重新提交。
        for job in "${candidates[@]}"; do
            [[ -z "${TRIGGER_COUNT[$job]:-}" ]] || unset 'TRIGGER_HANDLED[$job]'
        done
        RECORD_INFRA_FAILURE=1; MONITOR_COMMIT="FAILED"; STOP_REASON="monitor failure record commit failed"
        printf 'run_id=%s\nfailed_at=%s\n' "$RUN_ID" "$(date '+%F %T %Z')" \
            | atomic_write "$OUTPUT_DIR/monitor_failure.uncommitted" || true
        STOP_REQUESTED=1
        return 1
    fi
    MONITOR_COMMIT="COMMITTED"
    for job in "${JOB_ORDER[@]}"; do
        [[ -n "${TRIGGER_COUNT[$job]:-}" ]] || continue
        log_error "seed ${JOB_SEED[$job]} reached UVM error/fatal threshold: count=${TRIGGER_COUNT[$job]} line=${TRIGGER_LINE[$job]}"
    done
    STOP_REASON="monitor error threshold reached"
    STOP_REQUESTED=1
}
```

中文伪代码：遍历活动候选校验seed/token/计数；固化首个错误job；写FAIL、事件和总表；首次提交commit时间。任一发布失败取消TRIGGER_HANDLED供finalization重试，仍失败保留owner并走记录INFRA；成功后置全局STOP，后续错误不覆盖首次commit。

### 4.10 `observe_rc()`

抽象功能描述：沿既有协议消费活动作业的匹配结束文件并推进收尾；不凭缺失文件推定退出。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`observe_rc`。下列片段支撑本函数的责任及修改后边界。

```bash
observe_rc() {
    local job file before_phase old_end interval_changed=0 phase_changed=0
    local -a candidates=()
    service_candidates; candidates=("${SERVICE_JOBS[@]}")
    for job in "${candidates[@]}"; do
        case "${REMOTE_PHASE[$job]:-}" in OWNED|RC_SEEN|EXIT_CONFIRMED) ;; *) continue ;; esac
        file="${RC_FILE[$job]:-}"; [[ -n "$file" ]] || continue
        before_phase="${REMOTE_PHASE[$job]}"; old_end="${END_EPOCH_NS[$job]:-}"
        if consume_matching_rc_file "$job" "$file"; then
            [[ "${END_EPOCH_NS[$job]}" == "$old_end" ]] || interval_changed=1
            [[ "$before_phase" != OWNED ]] || phase_changed=1
        fi
    done
    [[ "$interval_changed" -eq 0 || -n "$TASK_MANIFEST" ]] || recompute_peak_live_from_intervals
    [[ "$phase_changed" -eq 0 ]] || write_owner_manifest || RECORD_INFRA_FAILURE=1
}
```

中文伪代码：从服务候选读取ACK/RC及生命周期；沿原matching校验与finalization处理；旧模式可立即重算峰值，清单模式延后到总收尾。

### 4.11 `recover_matching_rc_with_retry()`

抽象功能描述：在远端终态与共享文件可见性分离时有限恢复同一身份RC。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`recover_matching_rc_with_retry`。下列片段支撑本函数的责任及修改后边界。

```bash
recover_matching_rc_with_retry() {
    local job="$1" attempts="${2:-$SSH_RETRIES}" context="${3:-terminal}" file tmp cmd attempt
    local before_phase ssh_ok
    file="${RC_FILE[$job]}"
    for ((attempt = 1; attempt <= attempts; attempt++)); do
        handle_monitor_triggers || true
        before_phase="${REMOTE_PHASE[$job]}"
        if consume_matching_rc_file "$job" "$file"; then
            [[ -n "$TASK_MANIFEST" ]] || recompute_peak_live_from_intervals
            if [[ "$before_phase" == OWNED ]]; then write_owner_manifest || RECORD_INFRA_FAILURE=1; fi
            log_info "$job recovered matching RC context=$context attempt=$attempt source=shared"
            return 0
        fi
        tmp="$file.recovered.$$.$RANDOM"
        cmd="$(quote_cmd cat "$file")"
        ssh_ok=0
        if ssh_once_bounded "$RC_RECOVERY_READ_TIMEOUT" "$cmd" "${JOB_HOST[$job]:-$FINAL_REMOTE_HOST}" \
            >"$tmp" 2>/dev/null; then
            ssh_ok=1
        fi
        handle_monitor_triggers || true
        before_phase="${REMOTE_PHASE[$job]}"
        if [[ "$ssh_ok" -eq 1 ]]; then
            if validate_matching_rc_file "$job" "$tmp"; then
                if mv -fT "$tmp" "$file" && consume_matching_rc_file "$job" "$file"; then
                    [[ -n "$TASK_MANIFEST" ]] || recompute_peak_live_from_intervals
                    if [[ "$before_phase" == OWNED ]]; then write_owner_manifest || RECORD_INFRA_FAILURE=1; fi
                    log_info "$job recovered matching RC context=$context attempt=$attempt source=ssh"
                    return 0
                fi
            else
                log_warn "$job rejected non-matching RC candidate context=$context attempt=$attempt phase=${REMOTE_PHASE[$job]}"
            fi
        fi
        rm -f "$tmp"
        handle_monitor_triggers || true
        if (( attempt < attempts )); then sleep 1; fi
    done
    return 1
}
```

中文伪代码：每次先本地检查，再按原有界SSH恢复；只接受当前job/token/PGID的完整RC；清单模式不在每次恢复重算全表峰值。

### 4.12 `create_managed_job()`

抽象功能描述：为单次远端执行建立完整责任和身份，成功后启动所归属任务；不改变其它任务参数。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`create_managed_job`。下列片段支撑本函数的责任及修改后边界。

```bash
create_managed_job() {
    local job="$1" operation="$2" seed="$3" log_path="$4" token safe ack rc_file launcher entry remote_cmd worker_cmd env_cmd
    local task="${JOB_TASK[$job]:-${TASK_ORDER[0]}}" task_tc task_ts task_cfg task_hash task_plus
    local -a task_args=()
    task_tc="${TASK_TC[$task]}"; task_ts="${TASK_TS[$task]}"; task_cfg="${TASK_CFG[$task]}"
    task_hash="${TASK_HASH[$task]}"; task_plus="${TASK_PLUS[$task]}"
    [[ -z "${TASK_USER[$task]}" ]] || read -r -a task_args <<<"${TASK_USER[$task]}"
    register_job "$job"
    safe="${job//:/_}"; token="${RUN_ID}_${safe}_${RANDOM}${RANDOM}"
    ack="$STATUS_DIR/$safe.ack"; rc_file="$STATUS_DIR/$safe.rc"; launcher="$LAUNCHER_DIR/$safe.log"
    TOKEN[$job]="$token"; PGID[$job]="UNKNOWN"; REMOTE_PHASE[$job]="LAUNCHING"; SIGNAL_DISPOSITION[$job]="NEVER"
    OWNER_ACTIVE[$job]=1; OWNER_CREATED[$job]="$(date +%s)"; JOB_OPERATION[$job]="$operation"; JOB_SEED[$job]="$seed"
    JOB_HOST[$job]="$FINAL_REMOTE_HOST"; JOB_RUN_ID[$job]="$RUN_ID"
    ACK_FILE[$job]="$ack"; RC_FILE[$job]="$rc_file"; LOG_PATH[$job]="$log_path"
    ACTIVE_JOB_ORDER+=("$job")
    rm -f "$ack" "$rc_file" "$launcher"
    if ! write_owner_manifest; then
        log_error "cannot persist LAUNCHING owner for $job"
        REMOTE_PHASE[$job]="REMOTE_UNKNOWN"
        UNKNOWN_REASON[$job]="initial owner manifest publish failed before SSH launch"
        RECORD_INFRA_FAILURE=1; STOP_REQUESTED=1; STOP_REASON="owner manifest publish failed"
        write_quarantine || true
        return 1
    fi

    local -a worker_args=(
        "$SCRIPT_PATH" --remote-worker --ack "$ack" --rc "$rc_file" --token "$token"
        --job-id "$job" --operation "$operation" --entry "$SCRIPT_DIR/eda01_entry.sh"
        --seed "$seed" --tc "$task_tc" --ts "$task_ts" --cfg "$task_cfg" --cfg-hash "$task_hash" --mode "$MODE"
        --verbosity "$VERBOSITY" --wave "$WAVE_VALUE" --coverage "$CCOV_VALUE" --fcov "$FCOV_VALUE"
        --note "$NOTE" --timeout-ns "$TIMEOUT_NS" --plus-file "$task_plus"
        --bootstrap "$REMOTE_BOOTSTRAP"
    )
    if [[ "$operation" == "batch_run" ]]; then
        for arg in "${task_args[@]}"; do worker_args+=(--plusarg "$arg"); done
    fi
    worker_cmd="$(quote_cmd "${worker_args[@]}")"; env_cmd="$(quote_cmd "EDA_REGRESSION_RUN_TOKEN=$token")"
    if [[ -n "${EDA_REGRESSION_REMOTE_ENTRY:-}" ]]; then
        env_cmd+=" $(quote_cmd "EDA_REGRESSION_REMOTE_ENTRY=$EDA_REGRESSION_REMOTE_ENTRY")"
    fi
    remote_cmd="exec nohup env $env_cmd setsid $worker_cmd > $(printf '%q' "$launcher") 2>&1 < /dev/null &"
    (close_inherited_lock_fd; exec ssh "${SSH_OPTS[@]}" "$FINAL_REMOTE_HOST" "$remote_cmd") >/dev/null 2>&1 \
        || log_warn "launch SSH was not confirmed for $job; waiting for ACK/token discovery"

    local deadline=$((SECONDS + LAUNCH_TIMEOUT))
    while [[ ! -f "$ack" && "$SECONDS" -lt "$deadline" ]]; do
        [[ "$operation" == "batch_run" ]] && handle_monitor_triggers || true
        [[ "$STOP_REQUESTED" -eq 0 ]] || break
        recover_file_over_ssh "$ack" && break
        sleep 1
    done
    [[ -f "$ack" ]] || recover_file_over_ssh "$ack" || true
    if [[ -f "$ack" ]] && validate_ack_file "$job"; then return 0; fi
    if discover_job_token "$job"; then
        log_warn "$job ACK recovered by token discovery (pgid=${PGID[$job]})"
        return 0
    fi
    mark_remote_unknown "$job" "$job launch/ACK state cannot be proven; delayed launch remains possible"
    return 1
}
```

中文伪代码：查JOB_TASK形成局部tc/ts/cfg/hash/plusargs；填LAUNCHING owner并加入活动索引；持久化owner后才SSH；失败保留未知责任。等待ACK期间继续原监控和身份核验。

### 4.13 `classify_seed_job()`

抽象功能描述：以稳定最终日志和worker返回事实决定单seed业务分类。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`classify_seed_job`。下列片段支撑本函数的责任及修改后边界。

```bash
classify_seed_job() {
    local job="$1" log rc actual error_summary fatal_summary complete_pass
    log="${FINAL_LOG[$job]}"; rc="${RC[$job]:-}"
    actual="$(count_uvm_reports "$log")"; UVM_COUNT[$job]="$actual"
    error_summary="$(awk '/^[[:space:]]*UVM_ERROR[[:space:]]*:/ {v=$NF} END {print v+0}' "$log")"
    fatal_summary="$(awk '/^[[:space:]]*UVM_FATAL[[:space:]]*:/ {v=$NF} END {print v+0}' "$log")"
    # 完整日志可能仅保留报告摘要，最终首错仍必须参与全局联停。
    if (( error_summary + fatal_summary > actual )); then
        actual=$((error_summary + fatal_summary)); UVM_COUNT[$job]="$actual"
    fi
    complete_pass=0
    if grep -qE 'TEST CASE PASSED|TEST_PASS' "$log" && grep -qE '\$finish at simulation time|UVM Report Summary' "$log"; then complete_pass=1; fi
    if [[ "${RESULT_STATE[$job]}" == "FAIL" && -n "${TRIGGER_COUNT[$job]:-}" ]]; then return 0; fi
    if grep -qiE 'License checkout failed|Unable to checkout|SNPS_VCS_INTERNAL_ERROR|Cannot find.*simv|No space left on device|Stale file handle' "$log"; then
        set_seed_state "$job" INFRA "simulation infrastructure error"
    elif (( actual > 0 || error_summary > 0 || fatal_summary > 0 )); then
        set_seed_state "$job" FAIL "UVM errors/fatals in final log"
    elif [[ -z "$rc" ]]; then
        set_seed_state "$job" INFRA "remote process exited without recoverable RC"
    elif [[ "${SIGNAL_DISPOSITION[$job]}" != "NEVER" ]]; then
        if [[ "$complete_pass" -eq 1 ]]; then set_seed_state "$job" PASS "complete PASS log after signal"; else set_seed_state "$job" ABORTED "$STOP_REASON"; fi
    elif [[ "$rc" -eq 0 && "$complete_pass" -eq 1 ]]; then
        set_seed_state "$job" PASS "worker rc=0"
    elif [[ "$rc" -ne 0 ]]; then
        set_seed_state "$job" FAIL "worker rc=$rc"
    else
        set_seed_state "$job" INCOMPLETE "simulation ended without complete PASS markers"
    fi
}
```

中文伪代码：统计逐条错误与ERROR/FATAL摘要，取较大数。已由monitor置FAIL则保留；依次判断基础设施、UVM、缺RC、被信号结束、RC与成功标志，写分类。

### 4.14 `maybe_publish_final_trigger()`

抽象功能描述：将最终日志才出现的阈值错误转成正常monitor输入，不自行发信号。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`maybe_publish_final_trigger`。下列片段支撑本函数的责任及修改后边界。

```bash
maybe_publish_final_trigger() {
    local job="$1" seed count trigger line
    seed="${JOB_SEED[$job]}"; count="${UVM_COUNT[$job]:-0}"; trigger="$MONITOR_DIR/$seed.trigger"
    [[ "$MONITOR_ON" -eq 1 && "$count" -ge "$ERROR_LIMIT" && -z "${TRIGGER_HANDLED[$job]+x}" ]] || return 0
    line="$(grep -m1 -E '^[[:space:]]*UVM_(ERROR|FATAL)[[:space:]]+@' "${FINAL_LOG[$job]}" 2>/dev/null || echo 'final log error threshold')"
    {
        printf 'seed=%s\ntoken=%s\ncount=%s\nline=%s\ntriggered_at=%s\n' \
            "$seed" "${TOKEN[$job]}" "$count" "$line" "$(date '+%F %T %Z')"
    } | atomic_write "$trigger"
}
```

中文伪代码：monitor开启、错误数到阈值且未处理时，取错误行或摘要说明，写当前seed/token/计数trigger。

### 4.15 `finalize_exited_job()`

抽象功能描述：把已确认退出的作业完成稳定证据持久化，再结束其owner责任。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`finalize_exited_job`。下列片段支撑本函数的责任及修改后边界。

```bash
finalize_exited_job() {
    local job="$1" persist_failed=0 marker
    [[ "${REMOTE_PHASE[$job]}" == "EXIT_CONFIRMED" ]] || return 1
    stop_watcher "$job"
    if [[ -z "${RC[$job]:-}" ]]; then recover_matching_rc_with_retry "$job" 1 finalization || true; fi
    if ! fetch_stable_remote_log "$job"; then
        if [[ "$job" == seed:* && "${RESULT_STATE[$job]}" != "FAIL" ]]; then
            set_seed_state "$job" INFRA "stable remote log snapshot failed" || persist_failed=1
        elif [[ "$job" == compile ]]; then
            RESULT_STATE[$job]="INFRA"
            FAILURE_REASON[$job]="stable compile log snapshot failed"
        fi
    elif [[ "$job" == seed:* ]]; then
        classify_seed_job "$job" || persist_failed=1
        maybe_publish_final_trigger "$job" || persist_failed=1
        handle_monitor_triggers || persist_failed=1
    elif [[ "$job" == compile ]]; then
        if [[ -z "${RC[$job]:-}" ]]; then
            RESULT_STATE[$job]="INFRA"
            FAILURE_REASON[$job]="remote process exited without recoverable RC"
        elif [[ "${RC[$job]}" -eq 0 ]]; then
            RESULT_STATE[$job]="PASS"
        else
            RESULT_STATE[$job]="FAIL"
        fi
    fi
    if [[ "$job" == compile ]]; then
        log_info "finalized $job result=${RESULT_STATE[$job]:-compile} rc=${RC[$job]:-unknown}; awaiting fingerprint commit"
        return 0
    fi
    if [[ "$RECORD_ON" -eq 1 ]]; then write_progress_records 0 || persist_failed=1; fi
    marker="$STATUS_DIR/${job//:/_}.finalized"
    {
        printf 'job_id=%s\nresult_state=%s\nremote_phase=%s\ncommitted_at=%s\n' \
            "$job" "${RESULT_STATE[$job]}" "${REMOTE_PHASE[$job]}" "$(date '+%F %T %Z')"
    } | atomic_write "$marker" || persist_failed=1
    if [[ "$persist_failed" -ne 0 ]]; then
        mark_finalization_failure "$job" "seed finalization records were not fully committed"
        return 1
    fi
    OWNER_ACTIVE[$job]=0
    if ! write_owner_manifest; then
        OWNER_ACTIVE[$job]=1
        mark_finalization_failure "$job" "owner removal publish failed"
        return 1
    fi
    log_info "finalized $job result=${RESULT_STATE[$job]} rc=${RC[$job]:-unknown}"
}
```

中文伪代码：停止watcher并补RC，抓稳定日志并分类；seed同步产生和消费最终trigger。写finalized；任一写失败保留owner。owner移除发布成功后才完成收尾。compile仍等待指纹提交。

### 4.16 `probe_active_jobs()`

抽象功能描述：按原framed RPC证明仍有责任作业的存活和终态，保持未知身份的保守处理。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`probe_active_jobs`。下列片段支撑本函数的责任及修改后边界。

```bash
probe_active_jobs() {
    local -a jobs=() job
    local -a candidates=()
    service_candidates; candidates=("${SERVICE_JOBS[@]}")
    for job in "${candidates[@]}"; do
        [[ "${OWNER_ACTIVE[$job]:-0}" -eq 1 && "${PGID[$job]:-}" =~ ^[1-9][0-9]*$ ]] || continue
        case "${REMOTE_PHASE[$job]}" in OWNED|RC_SEEN) jobs+=("$job");; esac
    done
    [[ "${#jobs[@]}" -gt 0 ]] || return 0
    if ! run_remote_rpc PROBE "${jobs[@]}"; then
        for job in "${jobs[@]}"; do mark_remote_unknown "$job" "remote probe response incomplete or SSH failed"; done
        return 1
    fi
    for job in "${jobs[@]}"; do
        case "${RPC_STATUS[$job]}" in
            ALIVE) : ;;
            EXITED|IDENTITY_MISMATCH) settle_terminal_rpc_status "$job" "${RPC_STATUS[$job]}" "remote probe" || true ;;
            *) mark_remote_unknown "$job" "remote probe returned ${RPC_STATUS[$job]}" ;;
        esac
    done
}
```

中文伪代码：只遍历服务候选；对当前owner执行原probe；按原终态恢复规则处理返回；失败沿原基础设施/隔离流程。

### 4.17 `signal_active_jobs()`

抽象功能描述：对全池活动责任按已验证身份发送控制信号并留下审计。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`signal_active_jobs`。下列片段支撑本函数的责任及修改后边界。

```bash
signal_active_jobs() {
    local op="$1" disposition="$2"; shift 2
    local -a jobs=("$@")
    local job
    [[ "${#jobs[@]}" -gt 0 ]] || return 0
    if ! run_remote_rpc "$op" "${jobs[@]}"; then
        for job in "${jobs[@]}"; do mark_remote_unknown "$job" "$op response incomplete or SSH failed"; done
        return 1
    fi
    {
        printf 'operation=%s\nsent_at=%s\nsent_epoch_ns=%s\n' \
            "$op" "$(date '+%F %T %Z')" "$(date +%s%N)"
        for job in "${jobs[@]}"; do printf 'job=%s status=%s\n' "$job" "${RPC_STATUS[$job]:-UNKNOWN}"; done
    } | atomic_write "$OUTPUT_DIR/${op,,}.sent" || RECORD_INFRA_FAILURE=1
    for job in "${jobs[@]}"; do
        case "${RPC_STATUS[$job]}" in
            SIGNALED) SIGNAL_DISPOSITION[$job]="$disposition" ;;
            EXITED|IDENTITY_MISMATCH) settle_terminal_rpc_status "$job" "${RPC_STATUS[$job]}" "$op" || true ;;
            *) mark_remote_unknown "$job" "$op returned ${RPC_STATUS[$job]}" ;;
        esac
    done
}
```

中文伪代码：取服务候选和调用方指定集合，沿原token/PGID RPC发信号；只在明确SIGNALED时更新信号状态，终态仍需RC确认。

### 4.18 `active_jobs()`

抽象功能描述：返回仍需远端控制的责任作业，供全局联停使用。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`active_jobs`。下列片段支撑本函数的责任及修改后边界。

```bash
active_jobs() {
    local job
    for job in "${JOB_ORDER[@]}"; do
        [[ "${OWNER_ACTIVE[$job]:-0}" -eq 1 ]] || continue
        case "${REMOTE_PHASE[$job]}" in LAUNCHING|OWNED|RC_SEEN) printf '%s\n' "$job";; esac
    done
}
```

中文伪代码：使用服务候选，沿原owner和阶段条件输出job；不能把未知责任当成完成。

### 4.19 `active_seed_count()`

抽象功能描述：计算全池已占用的seed责任槽位，作为统一并发上限。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`active_seed_count`。下列片段支撑本函数的责任及修改后边界。

```bash
active_seed_count() {
    if [[ -n "$TASK_MANIFEST" ]]; then
        local job n=0
        for job in "${ACTIVE_JOB_ORDER[@]}"; do [[ "$job" != seed:* || "${OWNER_ACTIVE[$job]:-0}" -eq 0 ]] || n=$((n+1)); done
        printf '%s\n' "$n"
    else
        active_jobs | awk '$0 ~ /^seed:/ {n++} END {print n+0}'
    fi
}
```

中文伪代码：清单模式只数活动索引中owner仍有效的seed；旧模式沿active_jobs统计。

### 4.20 `pending_seed_exists()`

抽象功能描述：判断扁平任务队列是否还有未访问的候选。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`pending_seed_exists`。下列片段支撑本函数的责任及修改后边界。

```bash
pending_seed_exists() { (( NEXT_PENDING_INDEX < ${#SEED_JOB_ORDER[@]} )); }
```

中文伪代码：比较单调游标与SEED_JOB_ORDER长度，不扫描全表。

### 4.21 `next_pending_job()`

抽象功能描述：从扁平顺序取得下一未启动seed，供补发使用；不启动远端。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`next_pending_job`。下列片段支撑本函数的责任及修改后边界。

```bash
next_pending_job() {
    next_job=""
    while (( NEXT_PENDING_INDEX < ${#SEED_JOB_ORDER[@]} )); do
        next_job="${SEED_JOB_ORDER[$NEXT_PENDING_INDEX]}"
        NEXT_PENDING_INDEX=$((NEXT_PENDING_INDEX+1))
        [[ "${RESULT_STATE[$next_job]}" != PENDING || "${REMOTE_PHASE[$next_job]}" != PENDING ]] || return 0
    done
    next_job=""
    return 1
}
```

中文伪代码：游标逐项前进，跳过已非PENDING/PENDING者；遇到合法候选返回；越界返回空与失败。

### 4.22 `check_pool_disk_budget()`

抽象功能描述：在空间门槛启用时关闭不安全的新补发，同时保留活动作业自然收尾。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`check_pool_disk_budget`。下列片段支撑本函数的责任及修改后边界。

```bash
check_pool_disk_budget() {
    [[ "$MIN_FREE_GIB" -gt 0 && "$DISPATCH_CLOSED" -eq 0 ]] || return 0
    (( SECONDS - LAST_DISK_CHECK >= 5 )) || return 0
    LAST_DISK_CHECK=$SECONDS
    local free_bytes
    free_bytes="$(python3 - "$SIM_DIR" "$OUTPUT_DIR" <<'PYDISK'
import os, sys
try:
    print(min(os.statvfs(p).f_bavail * os.statvfs(p).f_frsize for p in sys.argv[1:]))
except OSError:
    sys.exit(1)
PYDISK
)" || free_bytes=""
    if [[ ! "$free_bytes" =~ ^[0-9]+$ ]]; then
        DISPATCH_CLOSED=1; STOP_REASON="SPACE_QUERY_FAILED"
    elif (( free_bytes < MIN_FREE_GIB * 1073741824 )); then
        DISPATCH_CLOSED=1; STOP_REASON="DISK_LOW"
    fi
    if [[ "$DISPATCH_CLOSED" -eq 1 ]]; then
        printf 'reason=%s\navailable_bytes=%s\nminimum_gib=%s\n' "$STOP_REASON" "$free_bytes" "$MIN_FREE_GIB" | atomic_write "$OUTPUT_DIR/dispatch_closed" || RECORD_INFRA_FAILURE=1
        log_warn "$STOP_REASON: stop filling slots; active jobs will drain"
    fi
}
```

中文伪代码：关闭或已关门直接返回；五秒限频。查询SIM与OUTPUT较小空间；失败或不足则永久DISPATCH_CLOSED，写关门事实；不置全局STOP。

### 4.23 `cleanup_controller()`

抽象功能描述：沿原协议收敛整池责任并发布全局最终结果，任务投影是其末尾只读步骤。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，函数：`cleanup_controller`。下列片段支撑本函数的责任及修改后边界。

```bash
cleanup_controller() {
    [[ "$CLEANUP_DONE" -eq 0 && "$CLEANUP_RUNNING" -eq 0 ]] || return 0
    CLEANUP_RUNNING=1; STOP_REQUESTED=1
    local job
    # A watcher may have published a trigger just before an external signal.
    # Commit it before stopping watchers or sending TERM/KILL to remote jobs.
    handle_monitor_triggers || true
    for job in "${JOB_ORDER[@]}"; do stop_watcher "$job"; done
    for job in "${JOB_ORDER[@]}"; do
        [[ "${OWNER_ACTIVE[$job]:-0}" -eq 1 && "${REMOTE_PHASE[$job]:-}" == LAUNCHING && "${PGID[$job]:-}" == UNKNOWN ]] || continue
        discover_job_token "$job" || mark_remote_unknown "$job" "cleanup cannot prove LAUNCHING job identity; delayed launch remains possible"
    done
    observe_rc; probe_active_jobs || true
    handle_monitor_triggers || true
    for job in "${JOB_ORDER[@]}"; do
        [[ "${OWNER_ACTIVE[$job]:-0}" -eq 1 && "${REMOTE_PHASE[$job]:-}" == EXIT_CONFIRMED ]] || continue
        finalize_exited_job "$job" || true
    done
    mapfile -t alive < <(active_jobs)
    signal_active_jobs SIGNAL_TERM TERM_SENT "${alive[@]}" || true
    sleep 2; observe_rc; probe_active_jobs || true
    mapfile -t alive < <(active_jobs)
    signal_active_jobs SIGNAL_KILL KILL_SENT "${alive[@]}" || true
    sleep 1; observe_rc; probe_active_jobs || true
    for job in "${JOB_ORDER[@]}"; do
        [[ "${OWNER_ACTIVE[$job]:-0}" -eq 1 && "${REMOTE_PHASE[$job]:-}" == EXIT_CONFIRMED ]] || continue
        finalize_exited_job "$job" || true
    done
    for job in "${JOB_ORDER[@]}"; do
        if [[ "${OWNER_ACTIVE[$job]:-0}" -eq 1 && "${REMOTE_PHASE[$job]:-}" != REMOTE_UNKNOWN \
            && "${REMOTE_PHASE[$job]:-}" != EXIT_CONFIRMED ]]; then
            mark_remote_unknown "$job" "cleanup could not confirm remote exit"
        fi
    done
    write_quarantine || RECORD_INFRA_FAILURE=1
    write_owner_manifest || RECORD_INFRA_FAILURE=1
    if [[ -n "${SIMV_BASELINE:-}" && "$(simv_identity)" != "$SIMV_BASELINE" ]]; then SIMV_CHANGED=1; fi
    [[ -z "$TASK_MANIFEST" ]] || recompute_peak_live_from_intervals
    write_progress_records 1 || RECORD_INFRA_FAILURE=1
    if compute_batch_result; then FINAL_RESULT="PASS"; else FINAL_RESULT="FAIL"; fi
    if ! write_summary "$FINAL_RESULT"; then
        RECORD_INFRA_FAILURE=1
        FINAL_RESULT="FAIL"
        write_summary FAIL || {
            log_error "failed to publish summary.log; writing summary.failure"
            {
                printf 'result=FAIL\nreason=summary.log publish failed\n'
                printf 'run_id=%s\nmode=%s\nresult_dir=%s\nupdated_at=%s\n' \
                    "$RUN_ID" "$MODE" "$OUTPUT_DIR" "$(date '+%F %T %Z')"
            } | atomic_write "$OUTPUT_DIR/summary.failure" || true
        }
    fi
    if [[ -n "$TASK_MANIFEST" && "$RECORD_ON" -eq 1 ]]; then
        python3 "$SCRIPT_DIR/project_eda_task_results.py" "$OUTPUT_DIR" || {
            RECORD_INFRA_FAILURE=1; FINAL_RESULT=FAIL; write_summary FAIL || true;
        }
    fi
    rm -f "$LOCK_INFO"
    if [[ "$LOCK_HELD" -eq 1 ]]; then flock -u "$LOCK_FD" 2>/dev/null || true; LOCK_HELD=0; fi
    CLEANUP_DONE=1; CLEANUP_RUNNING=0
}
```

中文伪代码：先处理最后trigger，再停止watcher及核对责任；TERM/有限等待/KILL/确认退出；保留未知隔离；核验simv，最后重算峰值及完整结果。写summary后投影任务；投影失败改父INFRA；最后释放mode锁。

### 4.24 输入入口、主循环与公共字段

旧单配置选择参数继续存在；新增TASK_MANIFEST决定入口，显式选择参数标记SELECTION_EXPLICIT，用于拒绝两套输入同时生效。TASK_TC/TS/CFG/PLUS/HASH/USER在配置冻结后只读，SEED_TASK/JOB_TASK是归属真源。FIRST_ERROR_JOB只第一次触发赋值；DISPATCH_CLOSED本轮只从0变1。STATE_COUNT由set_seed_state更新，最终全表检查。

主循环抽象功能描述：对所有配置持续服务当前责任，在安全且有空槽时按输入顺序补发，并在全局错误或空间关门收尾后结束。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`，SIMULATION主循环。
```bash
PHASE="SIMULATION"
refresh_active_jobs
write_progress_records 2 || RECORD_INFRA_FAILURE=1
while :; do
    handle_monitor_triggers || true
    observe_rc
    refresh_active_jobs
    check_pool_disk_budget
    now=$SECONDS
    if (( now - LAST_PROBE_AT >= PROBE_INTERVAL )); then probe_active_jobs || true; LAST_PROBE_AT=$now; fi
    handle_monitor_triggers || true
    [[ "$RECORD_INFRA_FAILURE" -eq 0 ]] || { STOP_REQUESTED=1; [[ -n "$STOP_REASON" ]] || STOP_REASON="record infrastructure failure"; }
    [[ "$STOP_REQUESTED" -eq 0 ]] || break

    while [[ "$DISPATCH_CLOSED" -eq 0 ]] && (( $(active_seed_count) < JOBS )) && pending_seed_exists; do
        handle_monitor_triggers || true
        check_pool_disk_budget
        [[ "$STOP_REQUESTED" -eq 0 && "$DISPATCH_CLOSED" -eq 0 ]] || break
        if [[ "$(simv_identity)" != "$SIMV_BASELINE" ]]; then
            SIMV_CHANGED=1; STOP_REASON="simv changed during batch"; STOP_REQUESTED=1; break
        fi
        next_pending_job || break
        [[ -n "$next_job" ]] || break
        seed="${JOB_SEED[$next_job]}"
        task="${JOB_TASK[$next_job]}"
        log="$SIM_DIR/$MODE/log/tc=${TASK_TC[$task]}_ts=${TASK_TS[$task]}_cfg=${TASK_CFG[$task]}_seed=${seed}_rtl_${NOTE}.log"
        if [[ -e "$log" ]]; then set_seed_state "$next_job" INFRA "unique simulation log already exists"; REMOTE_PHASE[$next_job]="EXIT_CONFIRMED"; continue; fi
        if create_managed_job "$next_job" batch_run "$seed" "$log"; then
            [[ "$MONITOR_ON" -eq 0 ]] || start_watcher "$next_job"
            log_info "launched seed=$seed pgid=${PGID[$next_job]} log=$log"
            current_active="$(active_seed_count)"
            (( current_active <= JOBS )) || { RECORD_INFRA_FAILURE=1; STOP_REASON="scheduler exceeded jobs limit"; STOP_REQUESTED=1; }
            (( current_active <= PEAK_ACTIVE )) || PEAK_ACTIVE="$current_active"
        fi
        [[ "$STOP_REQUESTED" -eq 0 ]] || break
    done
    write_progress_records 0 || { RECORD_INFRA_FAILURE=1; STOP_REASON="progress record write failed"; STOP_REQUESTED=1; }
    handle_monitor_triggers || true
    refresh_active_jobs
    if { ! pending_seed_exists || [[ "$DISPATCH_CLOSED" -eq 1 ]]; } && [[ "$(active_seed_count)" -eq 0 ]]; then break; fi
    sleep "$POLL_INTERVAL"
done

```

中文伪代码：先刷新活动索引及初始化总表；每轮消费trigger、RC，刷新索引并检查磁盘，再probe和复查trigger。未STOP时按全局槽位补发，每个补发前再次检查trigger与限频磁盘门槛、simv身份；取得单调候选后启动其任务。发布短进度后，无候选或已关门且无活动责任即结束；否则继续轮询。

## 5. `prepare_eda_task_manifest.py`函数与边界

### 5.1 `unique_object()`

抽象功能描述：供JSON解析器拒绝重复键，避免同一清单有两种解释。

源码位置：`mem_ut/ver/ut/memblock/scripts/prepare_eda_task_manifest.py`，函数：`unique_object`。片段用于确认上述职责、输入验证与状态副作用。

```python
def unique_object(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError("duplicate JSON key: " + key)
        result[key] = value
    return result
```

中文伪代码：依次插入键；遇已存在键抛错；返回唯一映射。

### 5.2 `plain_text()`

抽象功能描述：给清单文本字段提供统一非空与控制字符检查。

源码位置：`mem_ut/ver/ut/memblock/scripts/prepare_eda_task_manifest.py`，函数：`plain_text`。片段用于确认上述职责、输入验证与状态副作用。

```python
def plain_text(value, label):
    if not isinstance(value, str) or not value or any(ord(c) < 32 or ord(c) == 127 for c in value):
        raise ValueError(label + " must be nonempty text without control characters")
    return value
```

中文伪代码：要求非空字符串且不含控制字符；非法抛错，否则原样返回。

### 5.3 `validate_manifest()`

抽象功能描述：把外部JSON规范为完整可信的任务列表，尚不发布文件。

源码位置：`mem_ut/ver/ut/memblock/scripts/prepare_eda_task_manifest.py`，函数：`validate_manifest`。片段用于确认上述职责、输入验证与状态副作用。

```python
def validate_manifest(source):
    """返回已验证、路径规范化的任务；所有检查完成前不发布文件。"""
    data = json.loads(source.read_text(), object_pairs_hook=unique_object)
    if not isinstance(data, dict) or set(data) != {"schema_version", "tasks"}:
        raise ValueError("root requires exactly schema_version and tasks")
    if type(data["schema_version"]) is not int or data["schema_version"] != 1:
        raise ValueError("unsupported schema_version")
    tasks = data["tasks"]
    if not isinstance(tasks, list) or not 1 <= len(tasks) <= 100000:
        raise ValueError("tasks must contain 1..100000 entries")
    ids, seeds = set(), set()
    for task in tasks:
        if not isinstance(task, dict) or set(task) != FIELDS:
            raise ValueError("task fields must be exactly " + ",".join(sorted(FIELDS)))
        for key in ("task_id", "tc", "ts", "cfg"):
            value = plain_text(task[key], key)
            if not NAME.fullmatch(value) or value in (".", ".."):
                raise ValueError("invalid " + key)
        if task["task_id"] in ids:
            raise ValueError("duplicate task_id")
        ids.add(task["task_id"])
        raw = Path(plain_text(task["plus_file"], "plus_file"))
        task["plus_file"] = plain_text(str((source.parent / raw).resolve(strict=True)), "canonical plus_file")
        if not isinstance(task["seeds"], list) or not task["seeds"]:
            raise ValueError("seeds must be a nonempty array")
        for seed in task["seeds"]:
            if type(seed) is not int or not 1 <= seed <= 2147483646:
                raise ValueError("seed must be an integer in 1..2147483646")
            if seed in seeds:
                raise ValueError("duplicate seed across tasks")
            seeds.add(seed)
            if len(seeds) > 100000:
                raise ValueError("total seeds exceeds 100000")
        if not isinstance(task["plusargs"], list):
            raise ValueError("plusargs must be an array")
        keys = set()
        for token in task["plusargs"]:
            match = PLUSARG.fullmatch(plain_text(token, "plusarg"))
            if not match or match[1] in RESERVED or match[1] in keys:
                raise ValueError("invalid/reserved/duplicate plusarg")
            keys.add(match[1])
    return data
```

中文伪代码：严格检查根和七字段、名称及唯一ID；路径按JSON目录规范化；逐seed检查真实整数范围及全局唯一；检查plusarg保留key和重复key；全部通过返回。

### 5.4 `prepare()`

抽象功能描述：为runner构建全部规范任务输入，发布前保持私有。

源码位置：`mem_ut/ver/ut/memblock/scripts/prepare_eda_task_manifest.py`，函数：`prepare`。片段用于确认上述职责、输入验证与状态副作用。

```python
def prepare(source, output):
    """在私有暂存目录完整构建，再发布规范化任务输入。"""
    data = validate_manifest(source)
    output.mkdir(parents=True, exist_ok=True)
    names = ("tasks", "tasks.tsv", "task_manifest.json")
    if any((output / n).exists() or (output / n).is_symlink() for n in names):
        raise ValueError("manifest outputs already exist")
    # 在输出同挂载暂存，避免跨文件系统 rename；只删除自身暂存文件。
    stage = Path(tempfile.mkdtemp(prefix=".task_input.", dir=str(output)))
    published = []
    try:
        (stage / "tasks").mkdir()
        rows = []
        for task in data["tasks"]:
            directory = stage / "tasks" / task["task_id"]
            directory.mkdir()
            (directory / "seeds.txt").write_text("".join(str(s) + "\n" for s in task["seeds"]))
            (directory / "user_plusargs.txt").write_text("".join(a + "\n" for a in task["plusargs"]))
            rows.append("\t".join(task[k] for k in ("task_id", "tc", "ts", "cfg", "plus_file")))
        (stage / "tasks.tsv").write_text("\n".join(rows) + "\n")
        (stage / "task_manifest.json").write_text(json.dumps(data, ensure_ascii=False, indent=2) + "\n")
        for name in names:
            os.replace(str(stage / name), str(output / name))
            published.append(name)
    except Exception:
        for name in reversed(published):
            target = output / name
            if target.is_dir():
                shutil.rmtree(str(target))
            else:
                target.unlink()
        raise
    finally:
        shutil.rmtree(str(stage))
```

中文伪代码：验证清单；拒绝已有目标；同挂载私有stage写任务seeds/user与规范JSON/TSV；按名发布，失败只撤自身新发布产物并清理私有stage。

### 5.5 `main()`

抽象功能描述：承接命令行入口，以明确返回码告知runner输入是否可接受。

源码位置：`mem_ut/ver/ut/memblock/scripts/prepare_eda_task_manifest.py`，函数：`main`。片段用于确认上述职责、输入验证与状态副作用。

```python
def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path)
    parser.add_argument("--output-dir", required=True, type=Path)
    args = parser.parse_args()
    try:
        prepare(args.input.resolve(strict=True), args.output_dir.resolve())
    except (ValueError, OSError, TypeError) as exc:
        print("invalid task manifest: " + str(exc), file=sys.stderr)
        return 2
    return 0
```

中文伪代码：解析input/output；规范路径后prepare；输入或文件错误打印说明返回2；成功0。

## 6. `project_eda_task_results.py`函数与边界

### 6.1 `atomic()`

抽象功能描述：在全局收尾阶段为单个任务视图原子发布文本。

源码位置：`mem_ut/ver/ut/memblock/scripts/project_eda_task_results.py`，函数：`atomic`。片段用于确认上述职责、输入验证与状态副作用。

```python
def atomic(path, text):
    temporary = path.with_name(path.name + '.tmp.' + str(os.getpid()))
    temporary.write_text(text)
    os.replace(str(temporary), str(path))
```

中文伪代码：同目录写临时文件；replace到目标。

### 6.2 `main()`

抽象功能描述：从全局稳定总表一次生成所有task的只读视图，不执行调度或重新判定日志。

源码位置：`mem_ut/ver/ut/memblock/scripts/project_eda_task_results.py`，函数：`main`。片段用于确认上述职责、输入验证与状态副作用。

```python
def main(root):
    summary = dict(line.split('=', 1) for line in (root / 'summary.log').read_text().splitlines() if '=' in line)
    task_ids = [line.split('\t')[0] for line in (root / 'tasks.tsv').read_text().splitlines()]
    grouped = {task: [] for task in task_ids}
    with (root / 'results.tsv').open(newline='') as handle:
        reader = csv.DictReader(handle, delimiter='\t')
        fields = reader.fieldnames[:7]
        for row in reader:
            grouped[row['task_id']].append({k: row[k] for k in fields})
    for task, rows in grouped.items():
        directory = root / 'tasks' / task
        output = io.StringIO(newline='')
        writer = csv.DictWriter(output, fieldnames=fields, delimiter='\t', lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)
        atomic(directory / 'results.tsv', output.getvalue())
        counts = Counter(row['result_state'] for row in rows)
        result = 'PASS' if counts['PASS'] == len(rows) else 'FAIL'
        text = 'result={}\nparent_result={}\nparent_rc={}\nglobal_stop={}\nplanned={}\n'.format(
            result, summary['result'], 0 if summary['result'] == 'PASS' else 1, summary['stop_reason'], len(rows))
        for state in ('PASS', 'FAIL', 'INFRA', 'INCOMPLETE', 'ABORTED', 'PENDING'):
            text += '{}={}\n'.format(state.lower(), counts[state])
        atomic(directory / 'summary.log', text)
```

中文伪代码：读根summary与tasks；遍历总表按task分组，只保留旧七列。逐任务写结果，统计分类，记录任务result和父result/rc/stop。异常上抛由runner改父INFRA。

## 7. `eda_pass_cleanup.py`函数与边界

### 7.1 `require()`

抽象功能描述：为清理合同统一拒绝不满足条件的输入。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`require`。片段用于确认上述职责、输入验证与状态副作用。

```python
def require(condition, message):
    if not condition:
        raise ValueError(message)
```

中文伪代码：条件不成立抛ValueError；成立无副作用。

### 7.2 `digest()`

抽象功能描述：计算受审文件内容摘要，供配置和文件身份比较。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`digest`。片段用于确认上述职责、输入验证与状态副作用。

```python
def digest(path):
    h = hashlib.sha256()
    with Path(path).open('rb') as stream:
        for chunk in iter(lambda: stream.read(4 * 1024 * 1024), b''):
            h.update(chunk)
    return h.hexdigest()
```

中文伪代码：分块读文件累积SHA256，返回十六进制摘要。

### 7.3 `load()`

抽象功能描述：读取清理JSON事实，供更高层合同检查。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`load`。片段用于确认上述职责、输入验证与状态副作用。

```python
def load(path):
    return json.loads(Path(path).read_text())
```

中文伪代码：读指定文件并JSON解析，错误上抛。

### 7.4 `keys()`

抽象功能描述：读取协议和配置键值事实，不据此单独认证PASS。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`keys`。片段用于确认上述职责、输入验证与状态副作用。

```python
def keys(path):
    return dict(line.split('=', 1) for line in Path(path).read_text().splitlines() if '=' in line)
```

中文伪代码：按首个等号拆有效行，生成映射。

### 7.5 `ordinary()`

抽象功能描述：限定候选为规范绝对路径的独立普通文件。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`ordinary`。片段用于确认上述职责、输入验证与状态副作用。

```python
def ordinary(path):
    path = Path(path)
    require(path.is_absolute() and path.resolve() == path and not path.is_symlink(), '非规范普通路径: ' + str(path))
    info = path.lstat()
    require(stat.S_ISREG(info.st_mode) and info.st_nlink == 1, '非独立普通文件: ' + str(path))
    return info
```

中文伪代码：验证规范路径且非symlink；lstat要求普通文件且link数1；返回身份属性。

### 7.6 `identity()`

抽象功能描述：冻结一个存在文件的路径身份与内容，防读取期间已变化。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`identity`。片段用于确认上述职责、输入验证与状态副作用。

```python
def identity(path):
    info = ordinary(path)
    result = dict(path=str(path), inode=info.st_ino, size=info.st_size,
                  mtime_ns=info.st_mtime_ns, sha256=digest(path))
    end = ordinary(path)
    require((info.st_ino, info.st_size, info.st_mtime_ns) ==
            (end.st_ino, end.st_size, end.st_mtime_ns), '读取期间文件改变')
    return result
```

中文伪代码：获取普通文件属性；计算hash；重取属性并比较inode/size/mtime；返回完整字典。

### 7.7 `same()`

抽象功能描述：核对当前文件仍等于受审或保留身份。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`same`。片段用于确认上述职责、输入验证与状态副作用。

```python
def same(item):
    require(identity(Path(item['path'])) == item, '证据或候选文件已改变: ' + item['path'])
```

中文伪代码：重取identity并完整比较；不一致抛错。

### 7.8 `publish()`

抽象功能描述：不覆盖地发布新审计JSON，保证审核材料不会被悄悄重写。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`publish`。片段用于确认上述职责、输入验证与状态副作用。

```python
def publish(path, value):
    """新审计文件不得覆盖；在同目录完成写入后发布。"""
    path = Path(path)
    require(not path.exists() and not path.is_symlink(), '审计文件已存在: ' + str(path))
    temporary = path.with_name(path.name + '.new.' + str(os.getpid()))
    with temporary.open('x') as stream:
        json.dump(value, stream, ensure_ascii=False, indent=2)
        stream.write('\n'); stream.flush(); os.fsync(stream.fileno())
    # 使用link避免覆盖并发创建的目标。
    try:
        os.link(str(temporary), str(path))
    finally:
        temporary.unlink()
```

中文伪代码：拒绝已有目标；写排他临时文件并fsync；link发布到目标；清理自身临时文件。

### 7.9 `context()`

抽象功能描述：核对清理release及源码/产物关系，给后续准备、执行或历史验证提供绑定上下文。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`context`。片段用于确认上述职责、输入验证与状态副作用。

```python
def context(release_path, historical=False):
    """确认所绑定的新mode、源码与仿真产物，返回只读清理上下文。"""
    release = load(release_path)
    require(set(release) == {'schema_version', 'output_dir', 'sim_dir', 'mode', 'source_manifest',
                            'source_manifest_sha256', 'simv_sha256', 'protected_seeds', 'protected_paths'}, 'release字段不符')
    require(type(release['schema_version']) is int and release['schema_version'] == 1, 'release版本不符')
    require(re.fullmatch(r'[A-Za-z0-9_.-]+', release['mode']) and release['mode'] not in ('.', '..'), 'mode不合法')
    for key in ('output_dir', 'sim_dir', 'source_manifest'):
        path = Path(release[key]); require(path.is_absolute() and path.resolve() == path, 'release路径不规范')
    require(isinstance(release['protected_seeds'], list) and
            all(type(s) is int and 1 <= s <= 2147483646 for s in release['protected_seeds']), '保护seed不合法')
    require(isinstance(release['protected_paths'], list) and all(isinstance(p, str) and Path(p).is_absolute()
            and str(Path(p).resolve()) == p for p in release['protected_paths']), '保护路径不合法')
    require(digest(Path(release['source_manifest'])) == release['source_manifest_sha256'], 'source清单改变')
    sources = load(Path(release['source_manifest']))
    require(isinstance(sources, list) and sources, 'source清单为空')
    for item in sources:
        require(set(item) == {'path', 'sha256'} and Path(item['path']).is_absolute(), 'source项不合法')
        if not historical:
            require(digest(Path(item['path'])) == item['sha256'], '源码已改变: ' + item['path'])
    sim = Path(release['sim_dir']); output = Path(release['output_dir'])
    config = keys(output/'config.txt')
    require(config['mode'] == release['mode'] and config.get('sim_dir') == str(sim), '原运行sim/mode不匹配')
    # 仅支持启动前由运行入口冻结并绑定的身份；旧批次不得事后补造源码证明。
    run_path = output/'run_identity.json'
    ordinary(run_path)
    require(config.get('run_identity_sha256') == digest(run_path), '缺少原运行冻结身份或摘要不符')
    run = load(run_path)
    require(set(run) == {'schema_version', 'sim_dir', 'output_dir', 'mode', 'source_manifest_sha256',
                         'simv_sha256', 'frozen_epoch_ns'}, '原运行身份字段不符')
    require(type(run['schema_version']) is int and run['schema_version'] == 1 and
            type(run['frozen_epoch_ns']) is int and run['frozen_epoch_ns'] > 0, '原运行冻结身份无效')
    require(run['sim_dir'] == str(sim) and run['output_dir'] == str(output) and run['mode'] == release['mode'] and
            run['source_manifest_sha256'] == release['source_manifest_sha256'] and
            run['simv_sha256'] == release['simv_sha256'], 'release与原运行构建身份不匹配')
    if not historical:
        require(digest(sim/release['mode']/'exec/simv') == release['simv_sha256'], 'simv已改变')
    return release, output, sim
```

中文伪代码：检查精确字段、版本、路径、mode及保护集；验证source清单SHA及当前源码。原config真实sim_dir、run_identity SHA与release联合绑定，阻止旧结果搭新build或换锁。非历史再核当前simv；历史核原身份，返回release/output/sim。

### 7.11 `locked()`

抽象功能描述：与controller共用mode排他锁，确保删除时没有并发控制者。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`locked`。片段用于确认上述职责、输入验证与状态副作用。

```python
@contextmanager
def locked(release, sim):
    """与controller持有同一mode锁，清理期间不能启动新批次。"""
    root = sim/'.eda_regression/locks'; mode = release['mode']
    with (root/(mode+'.lock')).open('a+') as stream:
        fcntl.flock(stream, fcntl.LOCK_EX | fcntl.LOCK_NB)
        inactive(release, sim)
        yield
```

中文伪代码：非阻塞加锁；检查owner不存在、owners/quarantine仅可为空或表头；满足后进入调用体，退出释放锁。

### 7.10 `inactive()`

抽象功能描述：在每次受审删除前复核责任文件，出现新owner或隔离立即保留剩余现场。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`inactive`。片段用于确认上述职责、输入验证与状态副作用。

```python
def inactive(release, sim):
    """每项删除前重查远端责任事实，发现新owner立即保留剩余现场。"""
    root = sim/'.eda_regression/locks'; mode = release['mode']
    for suffix in ('.owner', '.owners.tsv', '.quarantine.tsv'):
        path = root/(mode+suffix)
        require(not path.is_symlink(), 'owner事实为symlink')
        if suffix == '.owner':
            require(not path.exists(), 'controller owner仍存在')
        elif path.exists():
            lines = path.read_text().splitlines()
            if lines and lines[0].startswith('job_id\t'):
                lines = lines[1:]
            require(not any(l.strip() for l in lines), '存在活动或未知owner')
```

中文伪代码：检查原sim的owner/owners/quarantine均非symlink且无活动内容；异常抛错，不释放剩余删除许可。

### 7.12 `stable()`

抽象功能描述：将清理限定为整池严格PASS、无错误和关门现场的稳定批次。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`stable`。片段用于确认上述职责、输入验证与状态副作用。

```python
def stable(output):
    """只接收整批严格PASS；任何首错、未发或未知状态保留现场。"""
    summary = keys(output/'summary.log')
    require(summary.get('result') == 'PASS', '全局非PASS，禁止清理')
    for key in ('fail', 'infra', 'incomplete', 'aborted', 'pending', 'remote_unknown_jobs',
                'remaining', 'not_run', 'record_infra_failure', 'simv_changed'):
        require(summary.get(key) == '0', '全局状态未安全收敛: ' + key)
    for name in ('monitor_failure.committed', 'monitor_failure.uncommitted', 'dispatch_closed'):
        require(not (output/name).exists(), '全局停止现场需保护')
    monitor = output/'monitor'
    require(not monitor.is_symlink(), 'monitor目录为symlink')
    if monitor.exists():
        require(not any(p.name.endswith('.trigger') for p in monitor.iterdir()), '存在错误trigger，与严格PASS矛盾')
    return summary
```

中文伪代码：检查result PASS；所有非PASS/未发/未知/记录故障/产物变化计数为0；拒绝首错、dispatch_closed及任意monitor trigger。

### 7.13 `facts()`

抽象功能描述：从仍存在的完整真实日志及协议事实构建PASS证书和三类确切候选。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`facts`。片段用于确认上述职责、输入验证与状态副作用。

```python
def facts(output, release):
    """收集每个真实PASS的协议与结束检查，并限定其三类过程文件。"""
    stable(output)
    config = keys(output/'config.txt'); certificates = []; entries = []
    pool = load(output/'task_manifest.json')
    require(pool.get('schema_version') == 1 and pool.get('tasks'), 'pool清单无效')
    tasks = {t['task_id']:t for t in pool['tasks']}
    require(len(tasks) == len(pool['tasks']), 'pool任务重复')
    planned = [(t['task_id'], str(seed)) for t in pool['tasks'] for seed in t['seeds']]
    require(len({seed for _,seed in planned}) == len(planned), 'pool seed重复')
    with (output/'results.tsv').open(newline='') as stream:
        rows = list(csv.DictReader(stream, delimiter='\t'))
    require(rows and len({r['seed'] for r in rows}) == len(rows), 'seed表为空或重复')
    require([(r['task_id'],r['seed']) for r in rows] == planned and
            keys(output/'summary.log').get('planned') == str(len(planned)) and
            keys(output/'summary.log').get('pass') == str(len(planned)), 'results/pool/summary归属不一致')
    for row in rows:
        require(all(row.get(k) == v for k, v in [('result_state', 'PASS'), ('remote_phase', 'EXIT_CONFIRMED'),
                                                ('rc', '0'), ('uvm_count', '0')]), '非严格PASS')
        seed = row['seed']; require(re.fullmatch(r'[1-9][0-9]*', seed), 'seed格式不合法')
        if int(seed) in release['protected_seeds']:
            continue
        task = row['task_id']; require(re.fullmatch(r'[A-Za-z0-9_.-]+', task) and task not in ('.', '..'), 'task不合法')
        taskdir = output/'tasks'/task; cfg = keys(taskdir/'config.txt')
        frozen_task = tasks[task]
        require((taskdir/'seeds.txt').read_text().splitlines() == [str(s) for s in frozen_task['seeds']], 'task seeds不匹配')
        require((taskdir/'user_plusargs.txt').read_text().splitlines() == frozen_task['plusargs'], 'task覆盖参数不匹配')
        require((taskdir/'effective_plusargs.txt').read_text().strip() == cfg.get('effective_plusargs'), 'effective与config不一致')
        require(' '.join(frozen_task['plusargs']) == cfg.get('user_plusargs'), 'user参数与config不一致')
        require(cfg.get('mode') == release['mode'] and cfg.get('task_id') == task and
                all(cfg[k] == frozen_task[k] for k in ('tc','ts','cfg')), 'pool/task config不匹配')
        expected_cfg = taskdir/'frozen_plus_cfg'/(cfg['cfg']+'.cfg')
        require(cfg['frozen_cfg'] == str(expected_cfg) and digest(expected_cfg) == cfg['cfg_sha256'], '冻结cfg摘要不匹配')
        final = output/'status'/('seed_'+seed+'.final.log')
        require(str(final) == row['log'], 'final路径不符')
        ack = keys(output/'status'/('seed_'+seed+'.ack'))
        rc = keys(output/'status'/('seed_'+seed+'.rc'))
        end = keys(output/'status'/('seed_'+seed+'.finalized'))
        state = keys(output/'status'/(seed+'.state'))
        require(end.get('result_state') == 'PASS' and end.get('remote_phase') == 'EXIT_CONFIRMED' and
                end.get('job_id') == 'seed:'+seed and state.get('state') == 'PASS', 'finalized/state不匹配')
        for key in ('protocol', 'job_id', 'token', 'pgid'):
            require(ack.get(key) and ack[key] == rc.get(key), 'ACK/RC身份不匹配')
        require(ack['protocol'] == 'EDA_REGRESSION_JOB_V1' and ack['job_id'] == 'seed:'+seed and
                ack.get('end') == 'ACK_END' and ack.get('pid') == ack['pgid'] == ack.get('sid') and rc.get('end') == 'RC_END' and rc.get('rc') == '0' and
                int(ack['pgid']) > 1 and int(rc['ended_epoch_ns']) >= int(ack['started_epoch_ns']), '协议未正常完成')
        run = load(output/'run_identity.json')
        require(run['frozen_epoch_ns'] <= int(ack['started_epoch_ns']) and
                (output/'run_identity.json').stat().st_mtime_ns <= (output/'status'/('seed_'+seed+'.ack')).stat().st_mtime_ns,
                '运行身份晚于首次执行，不支持事后补造')
        text = final.read_text(errors='replace')
        reports = re.findall(r'^\s*UVM_(?:ERROR|FATAL)\s*:\s*(\d+)\s*$', text, re.M)
        require(reports and all(int(n) == 0 for n in reports), '摘要包含非零错误')
        checks = re.findall(r'^.*END_CHECK([^\n]*)$', text, re.M)
        if checks:
            require(all(re.fullmatch(r'\s+PASS\s*', c) for c in checks), '必要结束检查未明确成功')
        else:
            # 此vseq仅在end_test_check返回后输出该UVM_LOW标记；无需改SV增加重复标志。
            require(cfg['tc'] == 'basicTest' and cfg['ts'] == 'memblock_dispatch_real_smoke_vseq' and
                    re.search(r'^UVM_INFO[^\n]*\[memblock_dispatch_real_smoke_vseq\] real dispatch smoke virtual sequence completed\s*$', text, re.M), '缺少真实结束审计成功证据')
        require(('TEST CASE PASSED' in text or 'TEST_PASS' in text) and '$finish' in text and
                re.search(r'^\s*UVM_ERROR\s*:\s*0\s*$', text, re.M) and
                re.search(r'^\s*UVM_FATAL\s*:\s*0\s*$', text, re.M) and
                not re.search(r'^\s*UVM_(ERROR|FATAL)\s+@', text, re.M), '完整结束检查失败')
        retained = [output/'status'/('seed_'+seed+ext) for ext in ('.ack', '.rc', '.finalized')]
        retained += [output/'status'/(seed+'.state'), taskdir/'config.txt', taskdir/'effective_plusargs.txt',
                     taskdir/'user_plusargs.txt', taskdir/'seeds.txt', Path(cfg['frozen_cfg'])]
        certificate = dict(seed=seed, task_id=task, job_id=ack['job_id'], token=ack['token'], pgid=ack['pgid'],
                           final=identity(final), retained=[identity(p) for p in retained],
                           end_checks=[l for l in text.splitlines() if re.search('TEST_PASS|TEST CASE PASSED|\\$finish|UVM_ERROR\\s*:|UVM_FATAL\\s*:|END_CHECK|real dispatch smoke virtual sequence completed', l)])
        certificates.append(certificate)
        for key in ('tc', 'ts', 'cfg'):
            require(row[key] == cfg[key] and re.fullmatch(r'[A-Za-z0-9_.-]+', cfg[key]), 'task配置不匹配')
        require(re.fullmatch(r'[A-Za-z0-9_.-]+', config['note']), 'note不合法')
        raw = Path(release['sim_dir'])/release['mode']/'log'/('tc={tc}_ts={ts}_cfg={cfg}_seed={seed}_rtl_{note}.log'.format(seed=seed, note=config['note'], **{k:cfg[k] for k in ('tc','ts','cfg')}))
        raw_fact = identity(raw)
        require(raw_fact['size'] == certificate['final']['size'] and raw_fact['sha256'] == certificate['final']['sha256'], 'raw/final矛盾，保留现场')
        for p in (raw, final, output/'launcher'/('seed_'+seed+'.log')):
            if any(p == Path(q) or Path(q) in p.parents for q in release['protected_paths']):
                raise ValueError('候选命中保护路径: '+str(p))
            entries.append(dict(identity(p), seed=seed, task_id=task))
    require(len({e['path'] for e in entries}) == len(entries), '候选重复')
    return certificates, entries
```

中文伪代码：先stable；核对清单、results和总数；每seed核对任务归属/seed/user/effective/cfg、finalized/state及ACK/RC身份和时序。验证显式结束检查或实际vseq成功标记、UVM0/TEST_PASS/finish；保存必要原文及保留文件身份。raw和final SHA/size必须相等；只列raw/final/launcher且排除保护，拒绝重复候选。

### 7.14 `prepare()`

抽象功能描述：在没有删除动作时生成供独立审核的清单和PASS证书。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`prepare`。片段用于确认上述职责、输入验证与状态副作用。

```python
def prepare(release_path, manifest):
    release, output, sim = context(release_path)
    with locked(release, sim):
        release, output, sim = context(release_path)
        certificates, entries = facts(output, release)
        publish(manifest, dict(schema_version=1, release=identity(release_path), helper_sha256=digest(Path(__file__).resolve()),
                               global_facts=[identity(output/p) for p in ('summary.log', 'results.tsv', 'config.txt', 'task_manifest.json', 'run_identity.json')],
                               certificates=certificates, entries=entries))
```

中文伪代码：读取原运行身份绑定context并加mode锁；锁内再次读context和facts；发布release身份、helper SHA、全局事实、证书和候选。

### 7.15 `approved()`

抽象功能描述：核对同一受审清单字节快照及审核绑定，不推定人工审核存在。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`approved`。片段用于确认上述职责、输入验证与状态副作用。

```python
def approved(manifest, review):
    ordinary(manifest)
    raw = manifest.read_bytes()
    data = json.loads(raw); same(data['release'])
    require(data['helper_sha256'] == digest(Path(__file__).resolve()), 'helper版本已改变')
    approval = load(review)
    require(approval.get('result') == 'CLEANUP_REVIEW_PASS' and approval.get('reviewer') and
            approval.get('manifest_sha256') == hashlib.sha256(raw).hexdigest() and
            approval.get('helper_sha256') == data['helper_sha256'] and
            approval.get('release_sha256') == data['release']['sha256'], '未取得绑定的独立清单审核')
    data['_approved_manifest_sha256'] = hashlib.sha256(raw).hexdigest()
    return data
```

中文伪代码：读manifest原字节并解析；核对release及helper；review必须PASS且reviewer非空，manifest/helper/release SHA匹配；存已审快照SHA供receipt。

### 7.16 `unlink_verified()`

抽象功能描述：只删除隔离后仍等于受审身份的单个文件，路径替换时保留现场。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`unlink_verified`。片段用于确认上述职责、输入验证与状态副作用。

```python
def unlink_verified(item):
    """同目录隔离原路径后再次核对；路径被替换时保留替换文件。"""
    path = Path(item['path'])
    ordinary(path)
    holding = Path(tempfile.mkdtemp(prefix='.reviewed_pass.', dir=str(path.parent)))
    moved = holding/'candidate'
    try:
        os.rename(str(path), str(moved))
        current = identity(moved)
        require(all(current[k] == item[k] for k in ('inode','size','mtime_ns','sha256')), '隔离时身份已改变，保留现场')
        moved.unlink()
    except Exception:
        if moved.exists() or moved.is_symlink():
            # 硬链接发布不覆盖同时出现的新原路径；恢复失败则保留隔离现场。
            try:
                os.link(str(moved), str(path), follow_symlinks=False)
                moved.unlink()
            except OSError:
                pass
        raise
    finally:
        if not any(holding.iterdir()):
            holding.rmdir()
```

中文伪代码：检查普通文件；在同目录建私有holding并rename候选；重算身份，完全一致才unlink。异常尝试不覆盖地恢复；无法恢复则保留holding，绝不覆盖新原路径。

### 7.17 `apply()`

抽象功能描述：依据独立审核精确执行三类过程文件删除，并逐项持久化receipt。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`apply`。片段用于确认上述职责、输入验证与状态副作用。

```python
def apply(manifest, review, receipt):
    data = approved(manifest, review)
    release, output, sim = context(Path(data['release']['path']))
    with locked(release, sim):
        same(data['release'])
        release, output, sim = context(Path(data['release']['path']))
        same(data['release'])
        certs, entries = facts(output, release)
        require(entries == data['entries'] and certs == data['certificates'], '当前候选与受审清单不一致')
        for item in data['global_facts']:
            same(item)
        # 先保留全部长期证明；逐项receipt在每次删除后同步写出。
        require(not receipt.exists() and not receipt.is_symlink(), 'receipt已存在，禁止覆盖或猜测续删')
        with receipt.open('x') as stream:
            header = dict(type='HEADER', manifest_sha256=data['_approved_manifest_sha256'], review_sha256=digest(review),
                          planned=len(entries), started_epoch_ns=time.time_ns())
            stream.write(json.dumps(header)+'\n'); stream.flush(); os.fsync(stream.fileno())
            for entry in entries:
                stable(output)
                inactive(release, sim)
                item = {k:entry[k] for k in ('path','inode','size','mtime_ns','sha256')}; same(item)
                # 锁阻止新controller；所有候选由当前事实重新构造，禁止通配符/目录删除。
                unlink_verified(item)
                stream.write(json.dumps(dict(type='DELETED', **entry, deleted_epoch_ns=time.time_ns()))+'\n')
                stream.flush(); os.fsync(stream.fileno())
            stream.write(json.dumps(dict(type='COMPLETE', deleted=len(entries), ended_epoch_ns=time.time_ns()))+'\n')
            stream.flush(); os.fsync(stream.fileno())
```

中文伪代码：approved后context并加锁；锁内核release/context，重建facts，要求证书和候选与受审一致；核全局事实。拒绝已有receipt；写header并fsync，逐项stable、inactive及same后unlink_verified，写删除凭据并fsync；全部完成才写COMPLETE。

### 7.18 `verify()`

抽象功能描述：认证已删除文件确有受审逐项凭据，供历史结果核验使用；不增加回归信用。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`verify`。片段用于确认上述职责、输入验证与状态副作用。

```python
def verify(manifest, review, receipt):
    """核验缺失日志有精确删除凭据；部分receipt只认证已记载条目。"""
    data = approved(manifest, review)
    release, output, sim = context(Path(data['release']['path']), historical=True)
    records = [json.loads(l) for l in receipt.read_text().splitlines()]
    require(records and records[0].get('type') == 'HEADER' and
            records[0].get('manifest_sha256') == data['_approved_manifest_sha256'] and records[0].get('review_sha256') == digest(review), 'receipt绑定错误')
    deleted = {r['path']:r for r in records if r.get('type') == 'DELETED'}
    require(len(deleted) == sum(r.get('type') == 'DELETED' for r in records), '重复receipt')
    expected = {e['path']:e for e in data['entries']}
    require(set(deleted) <= set(expected), 'receipt含未审路径')
    stable(output)
    for item in data['global_facts']:
        same(item)
    for cert in data['certificates']:
        for item in cert['retained']:
            same(item)
    for path, entry in expected.items():
        if path in deleted:
            require(all(deleted[path][k] == v for k,v in entry.items()) and not Path(path).exists() and
                    not Path(path).is_symlink(), '删除凭据不匹配')
        else:
            same({k:entry[k] for k in ('path','inode','size','mtime_ns','sha256')})
    complete = records[-1].get('type') == 'COMPLETE'
    if complete:
        require(records[-1]['deleted'] == len(expected) == len(deleted), '部分删除不得认证完成')
    return dict(status='COMPLETE' if complete else 'PARTIAL', deleted=len(deleted), planned=len(expected))
```

中文伪代码：校验审核及历史context；receipt header绑定一致、无重复和未审路径；核stable、全局及保留事实。已记录删除必须身份匹配且文件缺失，未记录者必须仍原样存在；COMPLETE须条目全部齐，否则返回PARTIAL。

### 7.19 `main()`

抽象功能描述：提供prepare/apply/verify CLI并以拒绝返回码报告合同不满足。

源码位置：`mem_ut/ver/ut/memblock/scripts/eda_pass_cleanup.py`，函数：`main`。片段用于确认上述职责、输入验证与状态副作用。

```python
def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('action', choices=('prepare','apply','verify'))
    parser.add_argument('--release', type=Path)
    parser.add_argument('--manifest', required=True, type=Path)
    parser.add_argument('--review', type=Path)
    parser.add_argument('--receipt', type=Path)
    args = parser.parse_args()
    try:
        if args.action == 'prepare':
            require(args.release is not None, '缺少release'); prepare(args.release.resolve(strict=True), args.manifest)
        else:
            require(args.review is not None and args.receipt is not None, '缺少review/receipt')
            if args.action == 'apply':
                apply(args.manifest, args.review, args.receipt)
            else:
                print(json.dumps(verify(args.manifest, args.review, args.receipt)))
    except (ValueError, OSError, KeyError, TypeError) as exc:
        print('cleanup refused: '+str(exc), file=sys.stderr); return 2
    return 0
```

中文伪代码：按action检查必要参数；调用对应入口；verify打印状态；合同/文件/结构错误返回2。

## 8. 软件测试、真实验证与剩余门槛

证据根目录：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124`。新增50个独立软件子场景已登记 `AI_DOC/seq/global_task_pool_soft_framework_testcases_20261126.csv`；fake fixture只替换远端执行位置，保留真实runner/RPC身份与文件协议，不作为真实RTL通过证据。

| 来源 | 当前结果 | 覆盖/限制 |
|---|---|---|
| pool_manifest_tests_final.log | 9项PASS | 非法JSON/seed/路径/参数与无shell执行 |
| pool_tests_run7.log | 12场景PASS | 跨cfg补位、全局首错、summary-only、空间drain、20/50模拟峰值 |
| pool_identity_freeze_maincheck3.log | 9项PASS | 运行前身份、NFS节点设备号差异与错误inode拒绝 |
| pool_cleanup_round3_fix_tests.log | 20项PASS | 合同拒绝、精确三文件、保护、身份变化、receipt、后续源码变化历史验证 |
| pool_legacy_plus_file.log | PASS | 49cfg及旧plus目录行为 |
| pool_legacy_fcov.log | PASS | 功能覆盖率编译能力门禁 |
| pool_legacy_identity_final.log | PASS | 原身份/RC race专项 |
| pool_legacy_runtime_final.log / pool_legacy_runtime_head_baseline_20261126.log / pool_legacy_runtime_corrected_20261126.log | HEAD既有基线失败，非PASS | 原测试cfg/output同目录；拆分后当前及HEAD同报default masked cfg verbosity，非本轮引入 |
| pool_real20b_20261126 | 25/25 PASS | fresh compile、权威V2 RTL、peak_live20、unknown0 |
| pool_real50_20261126 | 55/55 PASS | peak_live50、unknown0，各分类及记录故障均0 |
| pool_integrated_20261126 | 2/2 PASS | fresh compile、运行前身份、2718项source含权威RTL；cleanup仅prepare，日志全保留 |

测试文件覆盖：`test_prepare_eda_task_manifest.py` 负责纯输入拒绝；`test_run_eda_regression_task_pool.py` 通过 `fixtures/fake_pool_remote_entry.sh` 观察job实际参数、时间区间、首错与联停；`test_eda_pass_cleanup.py` 在独立临时夹具构造协议与日志，不接触真实回归目录。fixtures产生summary-only错误、两错误、长短混合及并发屏障，CSV逐子场景列明判据。

功能验收现已具备：2718项完整source含新增Python，179task/17899seed准备dry-run通过（45.277秒、零EDA）；临时consumer结束标记及job_tasks归属独立review通过；原002、003分别完整认证125PASS，release4严格PASS清理375/375及历史信用核验通过。dry-run只证明全规模输入准备，运行期有界扫描由源码和专项约束，不称为全量服务耗时实测。后续每批仍需真实收尾认证、逐批清理审核；旧runtime基线失败继续列为风险，未改变生产优先级。

## 9. Plan对齐检查

正式plan路径见文首。2026-11-27独立最终验收确认功能coding和必要验证齐备；完成本轮文档收口及主端自查后按执行规则归档，review继续留在review_doc/undo。归档与campaign状态分别维护。

| Plan要求 | 当前实现 | 判定 |
|---|---|---|
| 单controller、全局20或50、跨cfg补位 | TASK_*归属、单一JOBS及活动索引 | 软件及真实20/50通过 |
| 规范输入及旧模式兼容 | 七字段strict JSON；旧入口转default任务 | 其余兼容专项通过；runtime为HEAD同现基线失败，已披露并接受限制 |
| owner先于SSH、final-only先于释放 | create/finalize顺序明确 | 已实现；两项发布失败注入通过 |
| 有界活动扫描、单调pending、最终投影一次 | 三项独立落实，低频收尾仍可全表 | 静态边界及专项通过；全清单输入dry-run通过，不冒称全规模服务性能实测 |
| 磁盘只关补发、查询失败关闭 | 首次、外循环及内补发前调用 | 三磁盘场景通过 |
| 已知RTL与原seed信用 | 原001零信用，原002/003各125完整认证，I/N分离 | 累计3050；原001125及原blocked101保持未授信，后继只放行受审有限窗口 |
| 新mode受审PASS清理 | prepare/apply/verify合同落地 | 软件及release4真实375/375通过；后续每批单独审核 |

## 10. 实现与Plan不一致项

本轮有意调整已回写plan的IMPLEMENTATION_DELTA；不能写成从未存在设计变化。

| Plan原有逻辑 | 当前源码 | 调整原因与位置 | 处理结论 |
|---|---|---|---|
| controller内最终task投影 | 独立project_eda_task_results.py | 标准库一次遍历易审查，未新增调度者；源码及伪代码见第6章 | 保持并已回写 |
| 最终错误主要按逐条报告推导 | classify_seed_job取逐条与摘要较大值 | 防止final-only摘要错误漏联停；第4章完整片段 | 保持并已回写 |
| 可按收敛task/有限PASS批清理 | 首版只整池严格PASS，排他mode锁 | 缩小并发删除风险，以有限批次实现容量管理；第7章stable/locked/facts | 保持并已回写 |
| 逐项核身份后unlink | 同目录隔离后再核身份 | 防止核验与删除间路径替换；第7章unlink_verified | 保持并已回写 |
| 结束检查原则描述 | 显式END_CHECK或真实vseq成功行联合认证 | 真实vseq未单独打印END_CHECK，不为清理改SV；第7章facts | 保持并已回写 |
| 源码/产物绑定未分应用和历史 | apply核当前；verify允许后续合法变化 | 避免合法coding使旧PASS证书失效；第7章context/verify | 保持并已回写 |

这些项的当前源码、抽象职责和逐步中文伪代码均在第4/6/7章一一对应。未完成验收仍以第8/9章为准。

## 11. Plan未说明但Coding落实的细节

1. 六类计数支持终态升级：原PASS被最终trigger提升FAIL时旧减新加；最终重算校验防缓存漂移。详见第4章set_seed_state/write_progress_records。该边界已并入plan最小状态要求。
2. 规范输入先在同挂载私有stage构建，失败只撤自身产物，不碰用户目录。详见第5章prepare。属于输入工程细节，保留review即可。
3. 受审manifest必须从同一原字节同时解析和算hash，receipt保存该快照hash；不能审核A内容却删除B内容。锁内重查release防上下文漂移。详见第7章approved/apply；已回写plan。
4. receipt逐项fsync，只有全部删除才写COMPLETE；存在receipt拒绝猜测续删。详见第7章apply/verify，属于部分执行证据闭环。
5. raw/final不一致直接拒绝清理；有效vseq完成原文进入end_checks证书。详见第7章facts，不用ROOT summary覆盖矛盾日志。已回写plan。

## 12. 非本次修改的逻辑分析

已执行git status --short对照。本文覆盖runner、四个Python helper、四份测试及fake_pool_remote_entry.sh全部本轮功能，source-manifest实际集成在第13章展开，以及usage/execution/AGENTS和CSV同步。

| 类别 | 路径或方向 | 不纳入本轮功能结论的原因 |
|---|---|---|
| 其它已授权缺陷修复 | common_data_transaction.sv、memblock_dispatch_types.sv、soft_test_memblock_pending_mmio_directed_sequence.sv | 属于cancel目标采样与42项软件专项，另有cancel implementation review |
| 缺陷及结果记录 | W47 RTL、W48 RM Buglist、basic_all真实CSV | 已知NC地址覆盖及cancel修复回归记录，不能由池软件PASS声称RTL修好 |
| 旧flow和plan同步 | redirect_flow.md、cancel_window do plan、cancel_target_capture undo plan及review | 属于前一修复链，不改变本轮池调度合同 |
| 未执行旧方案 | shared_context_tlb_lookup、completed_translation_reference_protection等undo | 不以本轮池实现自动归档或称完成 |
| 仿真/生成产物 | mode目录和临时campaign证据 | 保留独立执行事实，不作为可提交源码 |

未发现其它未说明的本轮生产源码文件；后续主端若继续修改helper、恢复器或测试，须更新本文与CSV，不可沿用此快照冒称最终闭环。


## 13. 运行前身份冻结及第三轮清理门禁

本节补齐最终delta，前面清理源码已刷新为当前20项通过版本。独立复核记录位于 `~/.tmp/public_translation_plan_20261124/pool_cleanup_final_independent_review_20261126.md`，确认trigger矛盾、原sim锁绑定、删除中新增责任、旧结果配新构建四项均关闭。

修改前清理仅绑定当前release/source/simv，旧结果可能被配上自洽的新build；只进锁时查owner也不足以停止中途出现的新责任。当前context要求原config sim_dir与run_identity联合匹配release，facts核冻结时间不晚于ACK并保留身份为global_facts；stable拒绝任意trigger，inactive在每个删除前重查责任。缺原身份的旧20/50专项全部保留日志，不能事后补造。

身份文件mtime与ACK文件mtime都在同一NFS比较；进程frozen_epoch_ns只与ACK进程时间比较。两个节点NFS设备号不同不表示内容不同，因此fingerprint跨节点比较忽略设备号，仍核inode、size、秒级mtime/ctime及SHA。读取期间同节点前后身份检查继续包含device。

`freeze_eda_run_identity.py`只确认运行前输入和当前已登记产物一致，不扫描全树决定清单是否完整；完整性及fresh compile前来源证明仍由外层负责。调用者必须持mode锁、任何seed前执行；旧无身份路径可运行但无本轮清理资格。

### 13.1 `require()`

抽象功能描述：为运行身份校验统一拒绝不满足合同的条件。

源码位置：`mem_ut/ver/ut/memblock/scripts/freeze_eda_run_identity.py`，函数：`require`。此片段用于支撑运行前拒绝与发布边界。

```python
def require(ok, message):
    if not ok:
        raise ValueError(message)
```

中文伪代码：条件为假抛ValueError，否则继续。

### 13.2 `unique_object()`

抽象功能描述：让源码JSON只有唯一字段解释，防重复键被覆盖。

源码位置：`mem_ut/ver/ut/memblock/scripts/freeze_eda_run_identity.py`，函数：`unique_object`。此片段用于支撑运行前拒绝与发布边界。

```python
def unique_object(pairs):
    result = {}
    for key, value in pairs:
        require(key not in result, 'JSON重复字段: ' + key)
        result[key] = value
    return result
```

中文伪代码：逐键检查不曾出现再写入，重复立即拒绝。

### 13.3 `regular()`

抽象功能描述：限制来源及产物为规范绝对路径普通文件。

源码位置：`mem_ut/ver/ut/memblock/scripts/freeze_eda_run_identity.py`，函数：`regular`。此片段用于支撑运行前拒绝与发布边界。

```python
def regular(path):
    require(path.is_absolute() and path.resolve() == path and not path.is_symlink(), '路径不规范或为symlink: ' + str(path))
    info = path.stat()
    require(stat.S_ISREG(info.st_mode), '非普通文件: ' + str(path))
    return info
```

中文伪代码：核路径规范且非symlink；stat要求普通文件；返回属性。

### 13.4 `sha()`

抽象功能描述：计算文件SHA并证明单节点读取期间身份未改变。

源码位置：`mem_ut/ver/ut/memblock/scripts/freeze_eda_run_identity.py`，函数：`sha`。此片段用于支撑运行前拒绝与发布边界。

```python
def sha(path):
    before = regular(path)
    value = hashlib.sha256()
    with path.open('rb') as stream:
        for block in iter(lambda: stream.read(4 * 1024 * 1024), b''):
            value.update(block)
    after = regular(path)
    require((before.st_dev, before.st_ino, before.st_size, before.st_mtime_ns, before.st_ctime_ns) ==
            (after.st_dev, after.st_ino, after.st_size, after.st_mtime_ns, after.st_ctime_ns), '读取期间文件改变')
    return value.hexdigest(), after
```

中文伪代码：读前记录device/inode/size/mtime/ctime；分块hash；读后再核同一身份；返回hash及属性。

### 13.5 `no_seed()`

抽象功能描述：阻止为已开始执行批次事后补造身份，允许启动前PENDING state。

源码位置：`mem_ut/ver/ut/memblock/scripts/freeze_eda_run_identity.py`，函数：`no_seed`。此片段用于支撑运行前拒绝与发布边界。

```python
def no_seed(output):
    """拒绝为已经开始的批次补造运行身份，允许启动前的PENDING状态文件。"""
    status = output/'status'
    require(not status.is_symlink(), 'status不能是symlink')
    if status.exists():
        require(not any(p.name.startswith('seed_') and p.suffix in ('.ack', '.rc', '.finalized')
                        for p in status.iterdir()), 'seed已经启动，不允许事后冻结身份')
```

中文伪代码：status不得symlink；存在任意seed ACK/RC/finalized即拒绝。

### 13.6 `freeze()`

抽象功能描述：在首个seed前核对外层来源与已登记产物，发布只读原字节清单和原运行身份。

源码位置：`mem_ut/ver/ut/memblock/scripts/freeze_eda_run_identity.py`，函数：`freeze`。此片段用于支撑运行前拒绝与发布边界。

```python
def freeze(source_manifest, sim, output, mode):
    """校验外层提供的完整源码清单和现有simv，将原字节清单及身份一次新建。"""
    require(re.fullmatch(r'[A-Za-z0-9_.-]+', mode) and mode not in ('.', '..'), 'mode不合法')
    require(sim.is_dir() and sim.resolve() == sim and output.is_dir() and output.resolve() == output, 'sim/output必须是规范目录')
    no_seed(output)
    source_target = output/'run_source_manifest.json'; target = output/'run_identity.json'
    require(not any(p.exists() or p.is_symlink() for p in (source_target, target)), '运行身份或源码副本已经存在')
    regular(source_manifest)
    raw = source_manifest.read_bytes()
    sources = json.loads(raw, object_pairs_hook=unique_object)
    require(isinstance(sources, list) and sources, '源码清单须为非空数组')
    seen = set()
    for item in sources:
        require(isinstance(item, dict) and set(item) == {'path', 'sha256'}, '源码项字段不符')
        require(isinstance(item['path'], str) and isinstance(item['sha256'], str) and
                re.fullmatch(r'[0-9a-f]{64}', item['sha256']), '源码路径或摘要类型不符')
        path = Path(item['path'])
        require(item['path'] == str(path.resolve(strict=True)), '源码路径原字符串不规范')
        require(str(path) not in seen, '源码路径重复')
        seen.add(str(path))
        actual, _ = sha(path)
        require(actual == item['sha256'], '源码已改变: ' + str(path))
    simv = sim/mode/'exec/simv'; binary_hash, binary_info = sha(simv)
    require(os.access(simv, os.X_OK) and binary_info.st_mode & 0o111, 'simv不可执行')
    fingerprint = simv.with_name('.eda_compile_fingerprint')
    regular(fingerprint)
    rows = [line.split('=', 1) for line in fingerprint.read_text().splitlines() if '=' in line]
    require(len(dict(rows)) == len(rows), '编译指纹字段重复')
    fp = dict(rows)
    # NFS的st_dev由挂载节点决定，远端fingerprint与本地只比较inode/size/时间及内容hash。
    identity = '{}:{}:{}:{}:{}'.format(binary_info.st_dev, binary_info.st_ino, binary_info.st_size,
                                      binary_info.st_mtime_ns//1000000000, binary_info.st_ctime_ns//1000000000)
    require(fp.get('mode') == mode and fp.get('simv') == str(simv) and
            fp.get('sha256') == binary_hash and
            re.fullmatch(r'[0-9]+:[0-9]+:[0-9]+:[0-9]+:[0-9]+', fp.get('identity', '')) and
            fp['identity'].split(':')[1:] == identity.split(':')[1:], 'simv与原编译指纹不匹配')
    value = dict(schema_version=1, sim_dir=str(sim), output_dir=str(output), mode=mode,
                 source_manifest_sha256=hashlib.sha256(raw).hexdigest(), simv_sha256=binary_hash,
                 frozen_epoch_ns=time.time_ns())
    encoded = (json.dumps(value, ensure_ascii=False, indent=2)+'\n').encode()
    published = []
    with tempfile.TemporaryDirectory(prefix='.run_identity.', dir=str(output)) as directory:
        for name, content in (('run_source_manifest.json', raw), ('run_identity.json', encoded)):
            staged = Path(directory)/name
            with staged.open('xb') as stream:
                stream.write(content); stream.flush(); os.fsync(stream.fileno())
            staged.chmod(0o444)
        # 即将发布时再拒绝已启动seed；正式调用方还须持有controller的mode锁。
        no_seed(output)
        try:
            for name in ('run_source_manifest.json', 'run_identity.json'):
                os.link(str(Path(directory)/name), str(output/name))
                published.append(output/name)
        except Exception:
            for path in reversed(published):
                path.unlink()
            raise
    return hashlib.sha256(encoded).hexdigest()
```

中文伪代码：验证目录/mode、无seed事实及无既有身份；严格读清单、拒重复键/path和不匹配SHA。核simv可执行与fingerprint路径/mode/hash/inode/size/时间，跨节点忽略device。构建七字段身份；同目录临时文件fsync并0444；再查no_seed后用link不覆盖发布，失败只回滚自身产物。

### 13.7 `main()`

抽象功能描述：将运行身份冻结作为runner可调用的明确成功或拒绝入口。

源码位置：`mem_ut/ver/ut/memblock/scripts/freeze_eda_run_identity.py`，函数：`main`。此片段用于支撑运行前拒绝与发布边界。

```python
def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ('source-manifest', 'sim-dir', 'output-dir'):
        parser.add_argument('--'+name, required=True, type=Path)
    parser.add_argument('--mode', required=True)
    args = parser.parse_args()
    try:
        result = freeze(args.source_manifest.resolve(strict=True), args.sim_dir.resolve(strict=True),
                        args.output_dir.resolve(strict=True), args.mode)
        print('run_identity_sha256='+result)
    except (ValueError, OSError, TypeError, KeyError) as exc:
        print('run identity refused: '+str(exc), file=sys.stderr)
        return 2
    return 0
```

中文伪代码：解析source/sim/output/mode并规范路径；freeze成功打印身份hash，合同或文件错误返回2。

### 13.8 Runner实际集成的明确边界

抽象功能描述：正式入口让需要清理资格的新task池在首seed前冻结身份，失败不进入seed发射。它不追补旧run，也不取代编译前来源认证。

源码位置：`mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh`。该source-manifest入口已实际集成并经过带身份2/2真实专项；最终runner独立复核pool_final_retry_review_20261126.md已完成、无code blocker；consumer另有独立review已通过，不能由runner review代签。

```bash
if [[ -n "$SOURCE_MANIFEST" ]]; then
    if identity_record="$(python3 "$SCRIPT_DIR/freeze_eda_run_identity.py" \
        --source-manifest "$SOURCE_MANIFEST" --sim-dir "$SIM_DIR" \
        --output-dir "$OUTPUT_DIR" --mode "$MODE")" && \
        [[ "$identity_record" =~ ^run_identity_sha256=([0-9a-f]{64})$ ]]; then
        RUN_IDENTITY_HASH="${BASH_REMATCH[1]}"
        write_config || { RECORD_INFRA_FAILURE=1; STOP_REASON="run identity config publication failed"; cleanup_controller; trap - EXIT INT TERM; exit 5; }
    else
        RECORD_INFRA_FAILURE=1; STOP_REASON="prelaunch run identity freeze failed"
        cleanup_controller; trap - EXIT INT TERM; exit 5
    fi
fi

```

中文伪代码：已有编译或指纹检查通过且持mode锁时，如果传source清单，则调用freeze helper；必须得到严格64位hash输出才保存RUN_IDENTITY_HASH并原子重写config。任一步失败记录基础设施错误、安全收尾并返回5，绝不发seed。未传清单沿原路径；参数校验另外要求只能与task-manifest配合。config新增sim_dir/source_manifest/run_identity_sha256。

### 13.9 新增测试与Plan变化

新增6项cleanup测试：trigger矛盾、错误SIM/新build、缺身份旧run、身份晚于ACK、真实vseq结束原文、删除中新owner；总20项。新增9项freeze测试含NFS设备号差异通过、inode错误和原字符串非canonical拒绝。池新增owner_publish/finalized_publish/commit_publish共12场景：前者持久化失败保留REMOTE_UNKNOWN且不发第二job，后者阻止后续job。CSV总50个软件场景；证据分别pool_cleanup_round3_fix_tests.log、pool_identity_freeze_maincheck3.log和pool_tests_run7.log。

Plan原来仅要求清理release来源绑定，现追加原运行前身份和source helper以堵住旧run搭配新build，及删除前逐项重查责任；均已回写IMPLEMENTATION_DELTA。源码与伪代码见第7/13章。runner集成已应用，带身份fresh compile小批2/2 PASS；其source清单2718项含权威RTL。历史阶段记录（身份集成完成时，已被第16章最终验收覆盖）：当时cleanup仅prepare、专项日志全部保留、常规小批清理未开始、001尚在运行且执行器仅限首批。当前状态见第16章，当时快照见第15章。


### 13.10 首错发布失败重试与身份原字符串校验

Plan早期将trigger已读与提交完成合并，独立review发现commit失败后该标记会阻止finalization重试。当前handle_monitor_triggers在提交失败分支取消TRIGGER_HANDLED，错误计数与首次身份保留；finalization再次调用该入口，失败仍向上报告persist_failed，owner不能释放。这一P2已修，commit_publish注入证明下一job不发；最终独立复核文件pool_final_retry_review_20261126.md已完成，确认无可复现代码缺陷、上轮P2闭环；旧FAILED故障注入现场继续保留。具体当前源码及中文伪代码见4.9与finalize章节。

身份helper现在要求清单原path字符串等于Path的规范字符串，避免重复分隔或点目录先被Path隐藏；noncanonical_raw_path_rejected为新增第9项。具体片段见13.6 freeze。

临时恢复器已修复双节点clock比较误判，不把NFS时间与进程时钟直接相比；这不改变ACK/RC及身份认证门槛。consumer对非smoke结束标记和job_tasks漏检的修正仍在补，不属于生产runner的完整源码复制范围，也正式首批启动依据独立review及限定执行门禁，不能仅据clock修复放行自动后批。


## 14. 旧运行参数专项与临时consumer补充

### 14.1 既有基线失败的边界

原runtime_parameter_priority测试把输入 `cfg` 目录与第一轮输出 `cfg` 目录设为同一路径，因此未经修改HEAD测试即由“output directory is not empty”拒绝；日志 `pool_legacy_runtime_final.log` 保存该事实。主端仅在临时副本拆分目录后，当前runner和原HEAD runner都报 `runner default masked cfg verbosity`，对应 `pool_legacy_runtime_corrected_20261126.log` 与 `pool_legacy_runtime_head_baseline_20261126.log`。两阶段均非本轮新增池逻辑导致，测试临时修改已完整撤回，test的git diff为零。

本轮不修改生产参数优先级来让既有测试绿，也不将该专项记为PASS。旧单配置默认参数语义保持，已通过plus_file的49cfg、fcov、identity专项提供其它兼容证据；runtime失败仍是明确的基线验证风险，不能概括“全部单cfg兼容专项通过”。

### 14.2 临时consumer数据自测与独立review边界

早期数据自测239项（最新242项见第15章）、failures0、errors0、success=true，无EDA、无删除；直接证据：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/consumer_data_selftest_20261126_1795686126569259624/selftest_report.json`。其中覆盖固定场景真实完成标记、job_tasks归属、父批次稳定、双节点时钟与原seed/config合同。此为临时campaign恢复器测试，保持与仓库50项软件CSV分离，不在本轮CSV混入239项。

早期阶段记录（已被第15章最新状态覆盖）：当时固定场景completion/job_tasks独立review仍在进行，consumer数据自测239项；该自测本身不证明真实EDA通过。正式首批已启动，尚无仿真结果；仅限一批；常规真实小批清理也尚待验收。runner最终独立复核 `pool_final_retry_review_20261126.md` 已完成，无code blocker、P2闭环，确认真实20/50与带身份集成证据；该review只覆盖其明确范围，不能替consumer或每批精确清理清单签通过。


## 15. 首批受限恢复的历史阶段记录

本章表格保留首次启动时的历史快照，不能作为当前状态。最新功能验收见文首、第8/9章和第16章；本章后续按时间追加的记录保留原有审查边界。

| 事项 | 首次启动时的历史事实 | 当时结论与限制 |
|---|---|---|
| 临时consumer | 242项PASS，errors/failures0；E/pool_consumer_fix_evidence_20261126.json | 179组/106种ts数据正例，不能当作RTL全部通过；不混仓库50项CSV |
| consumer独立review | E/pool_consumer_final_independent_review_20261126.md最终答复确认通过、两个blocker关闭 | 同名.log保存详细过程；不伪造已被-o覆盖的详细报告 |
| 临时执行器 | 18项软件自测，独立详细快照仅放行--execute --max-batches 1 | 不放行自动144批；正常首批后PAUSED_BATCH_LIMIT |
| 全清单dry-run | 179task/17899seed，rc0，45.277秒，零EDA | 证明输入全规模准备；不替代真实仿真或服务复杂度实测 |
| 真实001批 | release1，125seed（036剩99+037前26），50并发；fresh compile PASS，正在填池/仿真 | 主端持续监控，尚无仿真PASS结论；不自动启动下一批 |
| 来源绑定 | 2718项生产source，清单SHA与integrated freshcompile一致 | f67b830a156beabd4cb08043b48ae792e3b246e332355c53de8f4b9145359c15 |
| 清理 | 未apply，所有专项日志保留 | prepare成功不等于清理验收或删除许可 |

consumer证据明确90种ts缺少可读合法历史PASS样本，只具源码及纯数据正例；首次真实运行必须保留完整日志。consumer242测试虽覆盖全部179组输入，不能写成179组真实DUT PASS。

历史执行器review边界（后续B1/B2及长链review已处理）：`E/pool_executor_independent_review_detailed_snapshot_20261126.md` 当时指出：外层TERM未完整转交/等待；Popen后controller_process记录失败可跳过wait；可消费rc1被统一标PAUSED_ANALYSIS，基础设施原因实际应由主端标PAUSED_INFRA。这些在仅首批且无自动恢复范围内不阻断，但不能泛称外层已全面支持安全取消、记录失败责任维持或全部暂停分类。默认144批未被放行，首批达到上限正常暂停，不是campaign完成；失败停止并先收敛真实controller/owner。

临时consumer非阻断P3只涉及显示口径：085–088的10010/10012/10016/10025是普通slots；加末尾CHECK_STORE后完整总表为10011/10013/10017/10026。当前仅在plan/review登记，不动冻结manifest、参数或CSV，保留原规模。该P3不影响当前001批036/037。

本次文档更新不启动EDA、不写源码/参数/CSV、不删除文件、不移动归档或提交；主端持有真实首批会话并继续监控。


## 本次首批稳定失败与受限恢复进展（2026-11-26）

release1原001批已稳定退出，1FAIL49ABORTED75PENDING、0PASS，peak_live50、unknown0、record0、simv_changed0，首错提交先于TERM。原参数带波形复现seed1086505115相同81649.900ns地址错，主端和A路原FSDB复核为W47既有NC回流覆盖候选；第二独立分类待完成。累计仍2800/20800，不增加PASS，不删除本批日志或波形。

临时执行器新增显式冻结窗口及真实子进程等待修正：`selected_window()`验证原连续范围，`project_release()`保持原144批并仅首个实际选中批compile，check_release重建预期而不放宽任意manifest差异；run_controller从Popen成功到wait返回始终保持责任，INT/TERM转交一次，启动记录失败先请求停止并wait；execute保存真实rc，停止请求禁止后批，父基础设施停止归PAUSED_INFRA。修改前无起点且默认144批；修改后默认一批，正常窗口末尾保持PAUSED_BATCH_LIMIT。26项软件自测通过，包含真实普通子进程信号和记录失败，不能称为真实EDA验证。

原001125seed均保持在未授信原集合；release2仅准备原002（03774seed、03851seed），首批重新编译，独立源码review及第二责任分类未完成前不启动。此状态补充不代表plan全部验收、清理合同验证或归档完成。


[IMPLEMENTATION_DELTA] 2026-11-26 两路独立原FSDB核查及主端复核均确认seed1086505115属于W47既有NC地址覆盖根因；稳定现场和十项B路断言已补原W47章节，未建重复缺陷。原001记录STOPPED_RTL_CONFIRMED，全部125原seed保持未授信。

[IMPLEMENTATION_DELTA] 临时执行器第一轮恢复源码review发现B1：run_controller返回字典早于finally恢复handler，恢复期间的停止事实可能遗漏；release2未启动并保留旧绑定，不能直接使用。已将stop_guard提升至整个execute_release，覆盖controller退出、认证、记账及下一批准备；每批准备前和Popen前查询同一停止事实。run_controller只负责当前真实进程一次转交与wait，复用release门禁；独立调用则自身建立门禁，返回结果在恢复后构造。execute_release_guarded只返回待发布参数，外层恢复处理器后再核最后stop并发布唯一结果，避免在恢复边界先冻结正常终态。29项软件测试PASS，新增consumer期间TERM、下一批source期间INT、局部恢复边界TERM；reviewer边界复现经修正为PAUSED_BY_USER。该修正正在独立复审。release3冻结first2/max1且尚未启动，不代表真实002通过。


[IMPLEMENTATION_DELTA] 2026-11-26 局部复审确认B1已关闭，另发现B2：公布process之后才清forwarded，信号交接可重复转交。仅把forwarded=False放到process公布前，保持公布后补转交；新增公布边界测试，30项软件自测PASS。release3不启动且保留旧绑定，新release4仍限定first2/max1，等待B2独立局部复核。该顺序保证信号handler一旦看到新process，其已置True的转交事实不会再被主流程清掉。


[IMPLEMENTATION_DELTA] B2独立局部复审通过，报告为 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool_recovery_b2_review_20261126.md`；六项真实本地子进程INT/TERM交接均一次转交并wait。仅放行release4 first2/max1原002125seed。已启动fresh compile，未产生本批PASS信用；总计仍2800/20800，001125全部保留，原101known blocked不变。资源复核256核、available约795GiB、盘约212GiB，VCSRuntime_Net1024/19在用；50总并发、min-free50、monitor/record/error-limit1，无波形、UVM_LOW。旧release2/3未启动且不改绑定。


[IMPLEMENTATION_DELTA] 2026-11-26 原002受限窗口已完成：release4父controller rc0、125/125 PASS，peak_active/peak_live均50，FAIL/INFRA/incomplete/ABORTED/PENDING/unknown/record/simv_changed全部0；外层真实wait后consumer认证125项COMPLETE，执行器rc0并以PAUSED_BATCH_LIMIT收尾，未启动003。03774、03851原seed已认证，ACK/RC证明两配置确实重叠。累计2925/20800，仍17774原pending及101原阻塞未获PASS；原001125仍完整包含在remaining，含新确认W47失败，不丢ABORTED/PENDING。正式campaign状态PAUSED_ANALYSIS，受审窗口已用尽；后续跨release累计信用、下个窗口和长期PASS清理认证仍需完成，不能把单窗口rc0称全量COMPLETE。证据为 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/pool_release4_final_acceptance_20261126.json` 与 `pool_release4_cross_cfg_overlap_20261126.json`。本轮没有apply新清理，没有归档plan或git提交；计划仍undo，保持未完成验收边界。


[IMPLEMENTATION_DELTA] 原002受审严格PASS清理完成：独立审核125证书/375具体raw、final、launcher，共61171977321bytes；apply rc0，receipt377行包含HEADER+375DELETED+COMPLETE，原helper.verify返回COMPLETE375/375。审核与凭据为E/pool_release4_cleanup_review_20261126.json、pool_release4_cleanup_receipt_20261126.jsonl、pool_release4_cleanup_verify_20261126.json。回收约56.97GiB，全部保留协议/config/results/证书和001失败/专项/FSDB。没有从receipt新增PASS。

[IMPLEMENTATION_DELTA] 临时跨release继承已按单前驱、平铺来源和I/N分离实现；新PASS仍完整日志一次认证，Reader记录实际读字节SHA，ledger成功落盘后才接受内存信用。349项交付软件检查为阶段证据；独立外审另跑107项并指出实际旧release1缺selection，fixture未保留旧形状。主端仅新增verify_deferred_failure，固定原release1路径及原execution/start/manifest/consumer SHA核对001零信用、原pending/blocked/任务不变；旧文件不改，不泛化容忍缺字段。5项真实旧形状与负例PASS，实际清理后verify_inherited_credit已PASS125、frontier2，兼容独立信用审核SHA540026f1dccff0db3bb5b93612be4ff3935daf8ea29043132dee63667575e06e。该补修仍在独立局部review；只准备first3/max1，不自动批准多窗口或尾批收敛。


[IMPLEMENTATION_DELTA] 2026-11-26 release5原003已完成125/125 PASS，父controller及外层真实wait均rc0，peak_active/peak_live50，全部非PASS/unknown/record/simv_changed计数0；consumer以完整日志认证并冻结evidence_binding，ledger持久接受I125/N125，总3050/20800。原038累计100/100、039为76/100；remaining原pending17649、blocked101，原001125完整保留未授信。受限窗口以PAUSED_BATCH_LIMIT收尾，不表示campaign完成；主端接受E/pool_release5_final_acceptance_20261126.json。后续来源审核、连续有限窗口review及本批精确清理清单仍独立处理，未修改RTL或checker，plan继续undo。


[IMPLEMENTATION_DELTA] 最终冻结SHA的独立长链12项及执行器47项软件测试全部通过，E/pool_chain_final_independent_review_20261126.md未发现first4/max2窗口代码blocker。放行仍以原003真实收尾及独立来源审核为前置，004 fresh compile、005须同source/simv/fingerprint且004完整成功；不将59方法加总到生产50项重复计数，不批准全144批或自动清理。新增恢复软件CSV逐方法登记77项，长链最终SHA整套独立PASS已更新。


[IMPLEMENTATION_DELTA] 原003新增125来源已独立审核：E/pool_release5_credit_review_20261126.json SHA6e29581b94a99e5f961cd7a2db2c474762a8a5b2ee228bdcbef352023318c050，核125完整final字节与首次consumer的646项evidence_binding一致，复用原002严格receipt；该审核不重新授信，原003cleanup=null、日志仍在。E/pool_release5_cross_cfg_overlap_20261126.json以125份ACK/RC确认两cfg真实交叉且peak50。本批清理manifest已有125证书/375候选共42612282662bytes，独立审查仍进行；首轮审核脚本误要求TEST CASE PASSED而实际TEST_PASS被原合同接受，仅审核脚本修正重跑，生产helper/manifest未修改且尚未删除。后续若清理，必须另建兼容来源审核，不改本原审核。


## 16. 功能最终验收与持续回归边界（2026-11-27）

独立最终只读验收为 `E/pool_final_plan_acceptance_review_20261126.md`。主端重新阅读目标diff、正式plan、受审结果与精确清理凭据，未发现全局池代码blocker；当前收口只修改文档状态，不改变冻结runner/helper或仿真输入。代码支持单controller、总50并发、跨cfg补位、首错先记录后联停、空间低关闭补发、运行前身份及受审严格PASS清理。

原002、003分别125/125 PASS；主端真实wait rc0、unknown/记录/产物变更均0，consumer完整认证后持久归账，累计3050/20800。原001125全部保持未授信，原blocked101不变；不能混淆FAIL、ABORTED与PENDING，也不能把剩余回归写为COMPLETE。两窗口ACK/RC证明跨cfg真实重叠，peak50。

release4的125证书/375受审具体文件已清理，receipt包含HEADER、375条DELETED及COMPLETE；固定helper.verify为COMPLETE375/375。release5独立清单审核后apply真实rc0，377帧receipt与固定helper.verify均确认COMPLETE375/375。新增清理兼容信用审核及主端接受已完成，原cleanup=null审核仍原样保留，继承250已有PASS且累计保持3050。

临时恢复器职责保持原plan范围：冻结有限窗口、等待真实子controller退出、先完整认证新PASS再持久账本、按原seed集合平铺继承。最终SHA独立长链12项及执行器47项软件检查通过，具体报告为 `E/pool_chain_final_independent_review_20261126.md`；只允许first4/max2，004 fresh compile，005须004完整成功且source/simv/fingerprint未变。实现和证据保持在C/E，不为归档新增仓库调度层或泛化自动恢复。

本轮接受的验证限制：旧runtime_parameter_priority在HEAD同现失败，未计PASS、未改生产优先级；90种ts缺合法历史真实PASS的首次日志继续保护；全规模dry-run不等同全20800真实通过。已知W47 RTL问题仍保留失败与FSDB，不修改RTL/checker。后续运行必须持续监控、首错分类及逐批审核清理。

功能归档记录（2026-11-27）：依据E/pool_final_docs_closeout_review_20261127.md修正第13.9历史状态后，主端确认无归档blocker，关联plan已移至plan/do。review按规则保留review_doc/undo；本地功能提交仅纳入17项全局池实现与配套文档，不代表全campaign完成，不包含遗留SV/RM/cancel修改。

后续回归记录（2026-11-27）：E/pool_local_commit_independent_verify_20261127.md确认功能提交0951c661d3恰好17项且摘要未变。E/pool_release5_cleanup_main_acceptance_20261127.json和pool_release5_credit_after_cleanup_main_acceptance_20261127.json记录第二次清理与信用连续性；004/005有限窗口已按独立长链review启动，004编译通过且发射中，不能预记其PASS或声称campaign完成。


后续回归收尾（2026-11-27）：release6原004父controller及外层真实wait均rc1；87 PASS、1 FAIL、37 ABORTED、0 PENDING，unknown/record_infra/simv_changed均0，首错提交早于TERM且owner已收敛。consumer完整认证87并持久ledger后，campaign累计3137/20800，未完成17663（其中既有blocked101）；原039累计100/100、041为63/100，042首seed1657842922异常地址不一致。005未启动，失败及联停现场全部保留，当前PAUSED_ANALYSIS。E/pool_release6_final_acceptance_20261127.json为主端收尾核验；独立debug使用原cfg/seed/业务plus/10000请求/UVM_LOW，仅增加波形和独立mode，尚未确认责任，不修改RTL或checker。


新RTL确认收尾（2026-11-27）：两路独立原FSDB review（global_pool_code_review不可变快照与独立codex exec B，脚本/导出不同）及主端第三路NPI一致确认cacheable fast replay异常VA丢失，区别于W47 NC入口。已登记AI_DOC/buglist/rtl/v2/rtl_buglist_2026-W48_20261123.md；最终状态STOPPED_RTL_CONFIRMED，累计3137/20800不变，005及后续未启动。原FAIL/ABORTED/专项/FSDB全部保留，RTL与checker未修改；E/pool042_final_classification_acceptance_20261127.json绑定三路证据。此前PAUSED_ANALYSIS为历史分析阶段。
