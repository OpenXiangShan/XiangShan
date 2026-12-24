# MemBlock V2 向量回归

本目录提供双 RM 回归的任务计划、滚动调度、核账和离线测试。计划包含 558 组任务、13,575 个种子和 1 亿笔主事务。新台账从 0 开始，独立于开发期间的回归结果。前置确认保留两个原始场景，最后 20 场为盲测。默认并发上限为 50，复测最多占 4 路。关闭波形、代码覆盖率和功能覆盖率，日志等级为 UVM_NONE。

## 离线验收

在此目录执行以下命令。测试用临时台账和本地模拟 SSH，不连接 EDA 或运行 DUT。

```bash
python3 -B test_policy.py
python3 -B test_controller.py
```

## 准备独立目录

使用单独的工作目录 ROOT，将此分支检出到 ROOT/XiangShan。运行输出、源码清单和台账放在 ROOT 下。使用匹配的外置 V2 RTL，本版本对应 f2145ad6dd。执行机器和 EDA 机器需能以同一绝对路径访问工作目录及 RTL。环境脚本沿用现有 VCS 和 Verdi 模块设置。

从当前脚本目录执行下列准备步骤。把示例中的 RTL 路径改为实际路径。prepare.py 只创建缺失的本地配置、源码清单和两份单场任务清单。已有清单会校验一致性。init 仅用于新台账，拒绝覆盖已有文件。

```bash
export MEMBLOCK_RTL_HOME=/path/to/v2-rtl
source ./use_vector_rm.sh
ROOT="$MEMBLOCK_PROJECT"
python3 -B prepare.py
python3 -B prepare.py --check
python3 -B pool.py "$ROOT/campaign.sqlite" init
python3 -B pool.py "$ROOT/campaign.sqlite" status
```

## 手动执行

启动仿真前确认 EDA 资源和运行权限。分别使用 gate_450170355.json 和 gate_1018005333.json，保持原始参数。下例展示一个场景的命令。每次使用唯一的运行名，保存控制器真实退出码。失败时保留日志并排查，只有核对结果后才执行 audit.py gate。

```bash
seed=450170355
label="confirm_${seed}_01"
out="$ROOT/$label"
rc=0
bash run_rm_regression.sh --mode "rm_dev_20261202_$label" \
    --task-manifest "$ROOT/gate_$seed.json" --source-manifest "$ROOT/rolling.sources.json" \
    --output-dir "$out" --compile --jobs 1 --monitor --record --error-limit 1 \
    --timeout-ns 100000000 --min-free-gib 50 || rc=$?
printf '%s\n' "$rc" >"$out.controller.rc"
```

通过人工复核后，使用 `python3 -B audit.py "$ROOT/campaign.sqlite" gate "$seed" "$out" "复核依据"` 记录每个确认场景。两场均通过后，`bash launch.sh --start "$ROOT" pool batch01` 启动正常池。每批使用唯一标签。单场失败独立收集，显式全局停机、磁盘不足及基础设施异常保留保护措施。PASS 先进入 CHECK，核对参数、退出回执及双 RM 后才入账。

复测用 repair，预留槽位用 pool.py 的 reserve 命令。其余任务通过后，使用 pool.py 的 seal 命令绑定源码清单的 SHA-256，再用 blind 执行盲测。更换源码应使用新的冻结目录并重审台账，切勿在运行中覆盖清单。原始计划的 plus_file 在生成任务时解析到当前检出目录。plan/effective_sha256.json 保存每组有效参数的摘要，变更配置或种子计划时需同步复核。
