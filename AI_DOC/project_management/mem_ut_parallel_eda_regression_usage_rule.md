# mem_ut 远端并发仿真脚本使用说明

本文说明 `mem_ut` 的远端编译一次、多 seed 并发仿真脚本如何使用，以及发生
UVM 错误联停后如何区分根因失败 seed、被联停 seed 和未启动 seed。

主 agent 执行完整的回归监控、根因分析、Buglist、专项复测和恢复闭环时，还必须阅读：

```text
AI_DOC/project_management/mem_ut_parallel_regression_execution_rule.md
```

适用脚本：

```text
mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh
```

适用场景：

- 在当前节点触发 `eda01` 上的 VCS 编译和仿真。
- 编译一次后复用同一 `simv` 执行多个 seed。
- 限制同时运行的 seed 数量。
- 临时传递 testcase runtime plusargs。
- 监控所有活动仿真日志，在 UVM 错误达到阈值后联停本批次。
- 汇总成功、根因失败、联停退出、基础设施失败和未启动 seed。

## 1. 执行位置与基本约束

从主仿真目录执行：

```bash
cd mem_ut/ver/ut/memblock/sim
```

查看脚本当前支持的参数：

```bash
../scripts/run_eda_regression.sh --help
```

执行前应满足：

1. 当前节点可以通过 `ssh eda01` 连接远端 EDA 节点；默认 host 不通时，脚本会尝试 `172.28.10.101`。
2. 默认 `../seq/plus_cfg/<cfg>.cfg` 必须存在且可读；使用 `--plus-file` 时，指定目录中的同名 cfg 必须存在且可读。
3. `--output-dir` 指定的目录必须为空；不指定时，脚本在 `.eda_regression/` 下自动创建带 run id 的目录。
4. 同一个 `mode` 同时只能有一个 controller 使用，避免不同批次覆盖同一 `simv` 或日志目录。
5. 不要在回归运行期间重新编译或替换同一 `mode` 的 `simv`。

## 2. 快速使用

### 2.1 编译一次并执行随机 seed

```bash
../scripts/run_eda_regression.sh \
  --tc tc_sanity \
  --cfg default \
  --mode base_fun_regression \
  --count 100 \
  --jobs 20 \
  --compile
```

该命令先执行一次编译，再使用 100 个自动生成且互不重复的 seed 仿真，最多同时运行 20 个。

### 2.2 复用已有 simv 执行多个指定 seed

```bash
../scripts/run_eda_regression.sh \
  --tc tc_sanity \
  --cfg default \
  --mode base_fun_regression \
  --seeds 666670,666671,666672 \
  --jobs 3 \
  --no-compile
```

显式 seed 的数量决定本批次仿真次数。此时即使同时传入 `--count`，`--count` 也不参与调度，但其参数值仍必须合法。

也可以重复使用 `--seed`：

```bash
../scripts/run_eda_regression.sh \
  --tc tc_sanity \
  --seed 666670 \
  --seed 666671 \
  --no-compile
```

### 2.3 临时传递 plusargs

```bash
../scripts/run_eda_regression.sh \
  --tc tc_sanity \
  --cfg default \
  --seed 666673 \
  --no-compile \
  --plusarg +MEMBLOCK_MAIN_TRANS_NUM=100 \
  --plusarg +MEMBLOCK_LOAD_TRANS_NUM=50
```

`--plusarg` 可以重复传入。用户 plusarg 与 cfg 中存在同名 key 时，用户传入值覆盖 cfg 值，最终只向仿真命令传递一次该 key。

### 2.4 选择专用 plus cfg 目录

```bash
../scripts/run_eda_regression.sh \
  --tc basicTest \
  --cfg tc_csr_scalar_load_10k \
  --plus-file ../seq/csr_scalar_stress/cfg \
  --seed 666675 \
  --dry-run
```

`--plus-file` 只接受目录，不接受任意 cfg 文件名。绝对路径直接使用；相对路径按 controller 启动时的当前
工作目录解析。runner 会把目录规范化为物理绝对路径，要求目录可读、可遍历，并验证
`<目录>/<cfg>.cfg` 的真实目标仍直接位于该目录内，拒绝 cfg symlink 逃逸。验证通过后只把所选 cfg
复制到结果目录的 `frozen_plus_cfg/`，后续 effective plusargs、compile 和 seed run 均使用冻结副本。

### 2.5 Debug、波形和覆盖率

```bash
../scripts/run_eda_regression.sh \
  --tc tc_sanity \
  --cfg default \
  --seed 666674 \
  --mode base_fun_debug \
  --compile \
  --debug
```

`--debug` 在未显式指定相关选项时默认派生：

- `--wave`
- `--verbosity UVM_DEBUG`

显式传入 `--no-wave` 或 `--verbosity <level>` 时，以显式参数为准。

需要代码覆盖率时使用：

```bash
../scripts/run_eda_regression.sh \
  --tc tc_sanity \
  --mode base_fun_cov \
  --compile \
  --coverage
```

波形和 coverage 能力属于编译能力。`--no-compile --wave` 或
`--no-compile --coverage` 要求已有 fingerprint 中的 `simv` 具备对应能力，否则脚本会在仿真前失败。

功能覆盖率使用独立选项 `--fcov`，默认关闭。先在 ignored 的 `cfg/user_compile_cfg.local.svh` 定义所需模块宏，再重新编译：

```bash
../scripts/run_eda_regression.sh --tc basicTest --cfg default \
  --mode base_fun_fcov --seed 666675 --compile --fcov
```

四个模块开关及示例见 `mem_ut/ver/ut/memblock/env/fcov/README.md`。`--coverage` 不会自动开启功能覆盖率。`--no-compile` 要求功能覆盖率总开关与编译指纹完全一致；功能覆盖率开启时还要求个人编译头内容摘要一致，否则必须重编。旧指纹缺少 `fcov` 字段时仅按关闭兼容，没有指纹的旧程序不能用于 `--fcov`；这类旧程序的实际编译配置无法追溯，需要确定配置时应使用 `--compile`。

### 2.6 只检查参数和配置

```bash
../scripts/run_eda_regression.sh \
  --tc tc_sanity \
  --cfg default \
  --count 20 \
  --jobs 4 \
  --plusarg +MEMBLOCK_MAIN_TRANS_NUM=10 \
  --dry-run
```

`--dry-run` 会完成本地参数、cfg 和 effective plusargs 检查并生成配置记录，不连接远端执行编译或仿真。

## 3. 参数说明

### 3.1 Testcase 与 seed

| 参数 | 默认值 | 说明 |
|---|---:|---|
| `--tc <name>` | 脚本无默认值 | 单配置模式必填；清单模式从每项任务读取，不能再传此选项。主 agent 未获指定时使用 `basicTest`。 |
| `--cfg <name>` | `default` | `seq/plus_cfg/<name>.cfg` 的名称，不带 `.cfg`。 |
| `--plus-file <dir>` | `seq/plus_cfg` | plus cfg 源目录；支持绝对或相对目录，相对路径按 controller 当前工作目录解析。 |
| `--ts <name>` | `virtual_base_sequence` | virtual sequence 名称。 |
| `--mode <name>` | `base_fun` | 编译和仿真产物使用的 mode。 |
| `--count <n>` | `1` | 未指定 seed 时自动生成的 seed 数量，范围 `1..100000`。 |
| `--seed <n>` | 无 | 指定一个 seed，可重复传入。 |
| `--seeds <list>` | 无 | 逗号或空格分隔的多个 seed。 |
| `--plusarg +KEY=VALUE` | 无 | runtime plusarg，可重复传入。 |

seed 范围为 `1..2147483646`。脚本会先将十进制 seed 规范化再去重，因此 `1` 和 `01` 只执行一次。

### 3.2 编译与仿真

| 参数 | 默认值 | 说明 |
|---|---:|---|
| `--jobs <n>` | `20` | 整个 controller 的最大并发 seed 数，范围 `1..1000`；清单中的所有配置共用此上限。 |
| `--task-manifest <JSON>` | 无 | 冻结多配置任务清单；格式、互斥和结果归属见第14章。 |
| `--source-manifest <JSON>` | 无 | 仅task模式可选；首seed前持mode锁冻结来源和运行身份，见15.1。 |
| `--min-free-gib <n>` | `0`，关闭 | 可用空间低于门槛时永久停止本轮补发，活动作业自然收尾；范围 `0..1000000`。 |
| `--compile` | 关闭 | 先执行一次 managed compile，再执行 seed 仿真。 |
| `--no-compile` | 开启 | 不编译，直接复用当前 mode 的 `simv`。 |
| `--wave` / `--no-wave` | 关闭 | 开启或关闭 FSDB 波形。 |
| `--coverage` / `--no-coverage` | 关闭 | 开启或关闭 VCS 代码覆盖率。 |
| `--fcov` / `--no-fcov` | 关闭 | 开启或关闭 SV 功能覆盖率总开关，模块由个人编译头选择。 |
| `--verbosity <level>` | `UVM_LOW` | 支持 `UVM_NONE/LOW/MEDIUM/HIGH/FULL/DEBUG`。 |
| `--debug` | 关闭 | 默认派生 wave on 和 `UVM_DEBUG`。 |
| `--timeout-ns <n>` | `100000000` | UVM timeout，单位 ns。 |

### 3.3 监控与记录

| 参数 | 默认值 | 说明 |
|---|---:|---|
| `--monitor` / `--no-monitor` | 开启 | 是否监控活动仿真日志并执行错误联停。 |
| `--error-limit <n>` | `1` | 单个 seed 的 `UVM_ERROR + UVM_FATAL` 触发阈值。 |
| `--record` / `--no-record` | 开启 | 是否输出动态进度和每 seed 汇总记录。 |

`--no-monitor` 只关闭提前联停。seed 结束后仍会根据最终日志中的 UVM 错误判定为 `FAIL`。

`--no-record` 只关闭 `progress.log`、`results.tsv`、成功/失败/未启动 seed 清单等动态记录；安全审计文件、每 seed state 和最终 `summary.log` 仍保留。

### 3.4 远端控制

| 参数 | 默认值 | 说明 |
|---|---:|---|
| `--remote-host <host>` | `eda01` | 远端 EDA 节点。 |
| `--output-dir <path>` | 自动生成 | 结果目录，必须为空且本地与远端共享可见。 |
| `--poll-interval <sec>` | `1` | controller 主循环轮询间隔。 |
| `--launch-timeout <sec>` | `30` | 等待 worker ACK 的超时。 |
| `--probe-interval <sec>` | `5` | 远端进程组存活探测间隔。 |
| `--ssh-retries <n>` | `3` | 远端操作失败后的重试次数。 |
| `--dry-run` | 关闭 | 只做本地检查，不执行远端操作。 |

## 4. Plusargs 规则

每个 plusarg 必须使用以下形式：

```text
+KEY=VALUE
```

规则如下：

1. key 必须以字母或下划线开头，只能包含字母、数字和下划线。
2. value 不能为空，只允许字母、数字、`_ . / , : @ % + -`。
3. 同一次命令不能重复传入相同 key。
4. 以下 key 由正式脚本参数控制，不能通过 `--plusarg` 传递：
   - `ntb_random_seed`
   - `UVM_TESTNAME`
   - `UVM_VERBOSITY`
   - `UVM_TIMEOUT`
   - `TEST_MODE`
   - `VSEQ_MAIN`
   - `wave_type`
   - `gen_wave`
5. runtime plusargs 只传给 seed 仿真，不传给 compile job。
6. 实际生效列表记录在结果目录的 `effective_plusargs.txt`；用户直接输入列表记录在 `user_plusargs.txt`。

## 5. 编译一次和 simv 复用

### 5.1 首次执行

首次为某个 mode 建立 `simv` 时使用 `--compile`：

```bash
../scripts/run_eda_regression.sh \
  --tc tc_sanity \
  --mode base_fun_regression \
  --seed 1001 \
  --compile
```

compile 作为 managed job 执行，只运行一次。编译成功后脚本记录：

```text
<mode>/exec/.eda_compile_fingerprint
```

fingerprint 包含 wave、代码覆盖率、`fcov` 总开关、`user_compile_cfg_sha256` 本地编译配置摘要、`simv` hash 和文件身份。个人编译头缺少时按公共模板计算摘要，正常编译会先复制模板；功能覆盖率开启且配置在编译期间发生变化时拒绝登记指纹。

### 5.2 后续复用

后续使用同一 mode 时传入 `--no-compile`：

```bash
../scripts/run_eda_regression.sh \
  --tc tc_sanity \
  --mode base_fun_regression \
  --count 100 \
  --jobs 20 \
  --no-compile
```

脚本在启动 seed 前验证 `simv` 是否存在，以及 fingerprint 是否满足本次 wave/coverage/fcov 请求及本地模块配置。运行期间如果同一 mode 的 `simv` 身份变化，批次结果为 `FAIL`。

## 6. UVM 错误监控与全部联停

监控默认开启。每个已启动 seed 都有独立 watcher 增量读取仿真日志，匹配：

```text
UVM_ERROR @ ...
UVM_FATAL @ ...
```

watcher 增量监测逐条报告；稳定最终日志还会比较逐条报告数与 `UVM_ERROR/UVM_FATAL` 摘要总数，取较大值。因此即使只在退出时出现非零摘要，也不能漏掉联停。最终错误必须在 owner 释放前同步提交。

当任一 seed 的错误数量达到 `--error-limit` 后，流程为：

```text
根因 seed -> RESULT_STATE=FAIL
          -> 写 status/<seed>.state
          -> 写 monitor_events.tsv
          -> record 开启时刷新 progress/results
          -> 写 monitor_failure.committed
          -> 打印根因错误
          -> 停止继续启动新 seed
          -> TERM/KILL 本批次仍活动的远端进程组
          -> 获取各 seed 稳定最终日志并分类
```

脚本保证正常联停前先提交根因记录。可通过以下时间戳审计顺序：

- `monitor_failure.committed` 中的 `committed_epoch_ns`
- `signal_term.sent` 或 `signal_kill.sent` 中的 `sent_epoch_ns`

正常情况下应满足：

```text
committed_epoch_ns < sent_epoch_ns
```

## 7. 如何判断哪个 seed 失败、哪些 seed 被联停

### 7.1 根因失败 seed

查看：

```bash
cat <result_dir>/monitor_events.tsv
```

格式：

```text
seed    count    triggered_at    line
1021    1        ...             UVM_ERROR @ 100: ...
```

该文件记录达到阈值并触发联停的根因 seed、错误数量、触发时间和首条错误行。testcase、cfg 和 mode 可从同目录的 `summary.log` 或 `config.txt` 获取。

### 7.2 被联停 seed

默认 `--record` 开启时查看：

```bash
column -t -s $'\t' <result_dir>/results.tsv
```

主要字段：

| 字段 | 含义 |
|---|---|
| `seed` | seed。 |
| `result_state` | `PASS/FAIL/INFRA/INCOMPLETE/ABORTED/PENDING`。 |
| `remote_phase` | 远端生命周期。正常收敛后通常为 `EXIT_CONFIRMED`。 |
| `rc` | 远端 worker 返回码。 |
| `uvm_count` | 最终稳定日志中的 UVM error/fatal 数量。 |
| `log` | controller 保存的稳定最终日志路径。 |
| `reason` | 最终分类原因。 |

联停时常见结果：

| 状态 | 含义 |
|---|---|
| `FAIL` | 根因 seed，或最终日志自身包含 UVM 错误/worker 非零退出。 |
| `ABORTED` | 因其它 seed 触发联停而收到 TERM/KILL，且没有形成完整 PASS 日志。 |
| `PASS` | 虽然收到联停信号，但信号到达前已经形成完整 PASS 日志。 |
| `PENDING` | 尚未启动。最终会进入 `not_run_seeds.txt`。 |
| `INFRA` | 日志、license、磁盘、simv 或远端控制等基础设施错误。 |
| `INCOMPLETE` | 进程结束但日志既没有完整 PASS，也没有明确错误证据。 |

因此不能仅凭“收到 TERM”认定某个 seed 为 `ABORTED`，应以 `results.tsv` 的最终分类为准。

### 7.3 信号发送记录

查看哪些 job 收到联停信号：

```bash
cat <result_dir>/signal_term.sent
cat <result_dir>/signal_kill.sent
```

示例：

```text
operation=SIGNAL_TERM
job=seed:1021 status=SIGNALED
job=seed:1022 status=SIGNALED
```

信号文件记录远端控制动作，不代表最终业务分类。最终仍以 `results.tsv` 和 `status/<seed>.state` 为准。

### 7.4 失败和未启动清单

默认 `--record` 开启时：

- `failed_seeds.txt`：包含 `FAIL`、`INFRA`、`INCOMPLETE`、`ABORTED`，不区分根因与被联停。
- `success_seeds.txt`：最终为 `PASS` 的 seed。
- `not_run_seeds.txt`：联停或异常结束时仍未启动的 seed。
- `status/<seed>.state`：单个 seed 的最终 state、reason 和更新时间。

要区分根因失败和联停退出，组合读取：

```text
monitor_events.tsv -> 根因 seed
results.tsv        -> 全部 seed 最终分类
signal_*.sent      -> 实际发送信号的 job
not_run_seeds.txt  -> 尚未启动的 seed
```

### 7.5 `--no-record` 模式

使用 `--no-record` 时不生成 `results.tsv` 和成功/失败/未启动清单，但仍保留：

- `monitor_events.tsv`，仅发生 monitor trigger 时生成。
- `monitor_failure.committed` 或 `monitor_failure.uncommitted`，仅发生 monitor trigger 时生成。
- `signal_term.sent` / `signal_kill.sent`，仅执行对应联停动作时生成。
- `status/<seed>.state`
- `status/seed_<seed>.final.log`
- `summary.log`

此模式下可以通过 `monitor_events.tsv` 找根因，通过各 `status/<seed>.state` 判断其余 seed 是 `PASS`、`ABORTED`、`FAIL` 或其它状态。

## 8. 结果目录说明

默认结果目录：

```text
mem_ut/ver/ut/memblock/sim/.eda_regression/<run_id>/
```

常用文件：

| 文件 | 作用 | `--no-record` 时保留 |
|---|---|---|
| `config.txt` | testcase、cfg、mode、开关和路径配置。 | 是 |
| `seeds.txt` | 本批次计划 seed。 | 是 |
| `user_plusargs.txt` | 用户传入的 plusargs。 | 是 |
| `effective_plusargs.txt` | cfg 合并后实际生效的 plusargs。 | 是 |

`config.txt` 的 `fcov=on/off` 和 `user_compile_cfg_sha256` 记录功能覆盖率请求及个人编译配置摘要。

`config.txt` 中的 `source_plus_file`、`source_cfg`、`frozen_cfg` 和 `cfg_sha256` 共同记录 cfg 的规范化源目录、
规范化源文件、冻结副本和内容 hash，便于确认一次回归实际使用的 cfg 来源。
| `summary.log` | 本批次最终 PASS/FAIL 和计数汇总。 | 是 |
| `monitor_events.tsv` | 达到阈值的根因 seed 事件；仅触发 monitor 时生成。 | 是，按需生成 |
| `monitor_failure.committed` | 根因记录已在联停前提交；仅触发 monitor 时生成。 | 是，按需生成 |
| `signal_term.sent` | TERM 请求和每 job 响应；仅发送 TERM 时生成。 | 是，按需生成 |
| `signal_kill.sent` | KILL 请求和每 job 响应；仅发送 KILL 时生成。 | 是，按需生成 |
| `status/<seed>.state` | 每 seed 状态和原因。 | 是 |
| `status/seed_<seed>.final.log` | 稳定最终仿真日志快照。 | 是 |
| `progress.log` | 动态和最终进度。 | 否 |
| `results.tsv` | 每 seed 最终结果表。 | 否 |
| `success_seeds.txt` | PASS seed 清单。 | 否 |
| `failed_seeds.txt` | 非 PASS 已结算 seed 清单。 | 否 |
| `not_run_seeds.txt` | 未启动 seed 清单。 | 否 |

`summary.log` 主要字段：

| 字段 | 含义 |
|---|---|
| `result` | 整批结果，`PASS` 或 `FAIL`。 |
| `planned` | 计划 seed 数。 |
| `completed` | `PASS + FAIL` 数量。 |
| `settled` | 已归类为 `PASS/FAIL/INFRA/INCOMPLETE/ABORTED` 的数量。 |
| `remaining` | `planned - completed`，包含非 PASS 的其它终态，因此不等于未运行数。 |
| `not_run` | 最终仍为 `PENDING/PENDING` 的未启动 seed 数。 |
| `pass/fail/infra/incomplete/aborted/pending` | 各结果分类数量。 |
| `remote_unknown_jobs` | 无法确认远端生命周期的 job 数。 |
| `peak_active` | controller 调度到的最大活动 seed 数。 |
| `peak_live` | 根据 seed ACK/RC 纳秒区间计算的真实最大远端存活重叠数。 |
| `monitor_commit` | `NONE/COMMITTED/FAILED`。 |
| `stop_reason` | 批次停止原因。 |

只有全部 seed 最终为 `PASS`，且没有 active/unknown owner、quarantine、记录故障或 `simv` 变化时，整批 `result` 才为 `PASS`。

### 8.1 远端终态、RC 恢复和 quarantine 语义

worker 退出、共享文件系统看到 RC 文件和远端 probe 看到进程组终态不是一个原子事件。controller 收到
`EXITED` 或 `IDENTITY_MISMATCH` 且本轮尚未消费 RC 时，会进入有限稳定窗口：按 `--ssh-retries`
次数先检查共享路径，再通过带命令级 timeout 的 SSH 读取远端 RC。只有 protocol、job、token、PGID、
返回码、结束时间和 `RC_END` 全部匹配当前 owner 的 RC 才会被原子发布和消费；错误 token/job/PGID、
截断文件和单次 SSH 失败不会推进状态。

终态处理规则：

- `EXITED` 且恢复到 matching RC：`EXIT_CONFIRMED` 后正常 finalization。
- `EXITED` 且 matching RC 永不到：远端退出已经由 framed RPC 证明，compile/seed 记为 `INFRA`，不写
  quarantine。
- `IDENTITY_MISMATCH` 且恢复到 matching RC：原 worker 退出已由匹配 RC 证明，转
  `EXIT_CONFIRMED`，不写 quarantine。
- `IDENTITY_MISMATCH` 且 matching RC 永不到：仍为真实身份风险，转 `REMOTE_UNKNOWN` 并 quarantine。

PROBE、SIGNAL_TERM 和 SIGNAL_KILL 对 `EXITED`/`IDENTITY_MISMATCH` 使用同一规则；只有 RPC 明确返回
`SIGNALED` 时才更新 signal disposition。stale owner 启动前审计仍保持原有保守策略，不应用当前
controller 的 RC 稳定窗口放宽。

## 9. 常用结果检查命令

查看整批结论：

```bash
grep -E '^(result|planned|pass|fail|infra|incomplete|aborted|pending|not_run|stop_reason)=' \
  <result_dir>/summary.log
```

查看根因 seed：

```bash
column -t -s $'\t' <result_dir>/monitor_events.tsv
```

查看全部 seed 分类：

```bash
column -t -s $'\t' <result_dir>/results.tsv
```

查看被联停 seed：

```bash
awk -F '\t' 'NR == 1 || $2 == "ABORTED"' <result_dir>/results.tsv
```

查看最终失败或基础设施异常：

```bash
awk -F '\t' 'NR == 1 || $2 ~ /^(FAIL|INFRA|INCOMPLETE)$/' <result_dir>/results.tsv
```

查看单个 seed：

```bash
cat <result_dir>/status/<seed>.state
less <result_dir>/status/seed_<seed>.final.log
```

## 10. 回归恢复与专项波形复现

### 10.1 根据上一轮状态恢复

脚本没有 `--resume` 参数，且 `--output-dir` 必须为空，因此不能在原结果目录内原地续跑。恢复时必须
等待上一轮脚本完全退出、状态文件提交且 mode lock 释放，然后创建新的结果目录和显式 seed 批次。

恢复 seed 按以下规则处理：

- `ABORTED` 必须使用原 seed 重新执行。
- `not_run_seeds.txt` 中的原 seed 尚未执行，可以废弃，并重新构造相同数量的新随机 seed。
- 新 seed 不得与历史已执行 seed、保留的 `ABORTED` seed 或其它新 seed 重复。
- `FAIL` 根因 seed 必须先使用原 seed 完成修复专项复测。
- `INFRA/INCOMPLETE` 在问题排除后原则上使用原 seed 重跑。
- testcase、cfg、virtual sequence、用户 plusargs、timeout 和计划执行总数必须保持一致。

不得直接使用 `failed_seeds.txt` 作为恢复列表，因为该文件同时包含 `FAIL`、`INFRA`、`INCOMPLETE`
和 `ABORTED`。恢复前应分别从 `results.tsv` 和 `not_run_seeds.txt` 取得分类，并在外部构造最终 seed
列表，再通过 `--seeds` 显式传入：

```bash
../scripts/run_eda_regression.sh \
  --tc <原tc> \
  --cfg <原cfg> \
  --ts <原ts> \
  --mode <原mode> \
  --seeds <原ABORTED和新构造seed列表> \
  --no-compile \
  <原用户plusargs>
```

### 10.2 使用原 seed 收集波形

原回归没有波形时，可以在上一轮完全退出后复用原 mode，使用首错候选原 seed 重新编译并开启 debug：

```bash
../scripts/run_eda_regression.sh \
  --tc <原tc> \
  --cfg <原cfg> \
  --ts <原ts> \
  --mode <原mode> \
  --seed <首错候选seed> \
  --jobs 1 \
  --compile \
  --debug \
  <原用户plusargs>
```

该命令会覆盖原 mode 的编译产物。执行前必须保留原结果目录和 fingerprint 信息，并确认原 controller
退出、mode lock 释放且 `remote_unknown_jobs=0`。需要保留原 `simv` 时可改用独立 debug mode。

波形复现没有出现原始错误时，只能保留为待确认分析，不得依据不同现象直接修改代码。

## 11. 退出码

| 退出码 | 含义 |
|---:|---|
| `0` | dry-run 成功，或整批仿真最终 `PASS`。 |
| `1` | 仿真批次最终 `FAIL`，包括 testcase 失败、联停、基础设施结果或记录故障。 |
| `2` | 命令行、cfg、seed、plusarg、输出目录等本地输入错误。 |
| `3` | 远端连接、共享目录证明、bootstrap 或初始记录基础设施失败。 |
| `4` | mode lock 被占用，或 stale owner/quarantine 审计失败。 |
| `5` | compile、simv 存在性或 fingerprint 能力检查失败。 |

## 12. 常见问题

### 12.1 提示 mode 正在使用

说明同一 mode 已有 controller，或上一批留下 owner。先检查：

```bash
ls -l .eda_regression/locks/<mode>.*
```

不要直接删除 active owner 或 quarantine。应先确认远端 job 已退出并分析 owner/quarantine 内容，避免误放行仍在运行的仿真。

### 12.2 `simv` 缺失或 fingerprint 不匹配

使用 `--compile` 重新建立该 mode，或改用与已有 `simv` wave/coverage/fcov 能力及本地模块配置一致的参数。不要在不同编译配置之间无条件复用同一个 mode。

### 12.3 cfg 不存在

确认文件存在：

```bash
ls ../seq/plus_cfg/<cfg>.cfg
```

### 12.4 根因 seed 是 FAIL，但其它 seed 没有全部显示 ABORTED

这是允许的。信号到达前已经完整结束的 seed 可为 `PASS`；尚未启动的 seed 为 `PENDING` 并进入 `not_run_seeds.txt`；只有收到联停且没有完整 PASS 日志的 seed 才为 `ABORTED`。

### 12.5 只想看失败，不想提前联停

使用：

```bash
--no-monitor
```

各 seed 会继续完成，最终根据各自稳定日志分类。

## 13. 维护要求

后续修改 `run_eda_regression.sh` 的公开参数、默认值、结果字段、监控联停顺序、结果分类或输出文件时，必须同步更新本文档，并至少执行：

```bash
bash -n mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh
mem_ut/ver/ut/memblock/scripts/run_eda_regression.sh --help
git diff --check -- AI_DOC/project_management/mem_ut_parallel_eda_regression_usage_rule.md AGENTS.md
```


## 14. 多配置共享全局任务池

### 14.1 输入与调度

`--task-manifest` 接收一个 JSON 文件，与 `--tc/--ts/--cfg/--plus-file/--plusarg/--seed/--seeds/--count` 全部互斥；其它编译、监控、并发和超时选项为整池公共设置。示例清单：

```json
{
  "schema_version": 1,
  "tasks": [
    {"task_id": "load", "tc": "basicTest", "ts": "memblock_dispatch_real_smoke_vseq",
     "cfg": "tc_dispatch_real_smoke", "plus_file": "frozen_cfg",
     "seeds": [1001, 1002], "plusargs": ["+MEMBLOCK_MAIN_TRANS_NUM=10000"]},
    {"task_id": "mixed", "tc": "basicTest", "ts": "memblock_dispatch_real_smoke_vseq",
     "cfg": "tc_dispatch_real_mixed_wb_smoke", "plus_file": "frozen_cfg",
     "seeds": [1003], "plusargs": []}
  ]
}
```

```bash
../scripts/run_eda_regression.sh --task-manifest "$HOME/.tmp/pool/tasks.json" \
  --mode shared_pool --jobs 20 --compile --monitor --record \
  --min-free-gib 50 --output-dir "$HOME/.tmp/pool/results"
```

根对象只能包含 `schema_version` 和 `tasks`；版本必须为整数1。每项必须且只能包含示例中的七个字段，无省略默认值。`tasks` 为非空数组；任务数及总 seed 数最多100000；`task_id` 唯一且各任务 seed 全局唯一。seed 必须是 `1..2147483646` 的 JSON 整数，拒绝字符串、布尔及浮点数。名称仅允许字母、数字、`_ . -`，拒绝 `.`、`..` 与控制字符；重复 JSON key、未知字段和非法 plusargs 在远端操作前拒绝。

清单内 `plus_file` 的相对路径以 **JSON 所在目录** 为基准；这与旧单配置 `--plus-file` 以启动目录为基准不同。随后沿既有 cfg 解析检查和 Makefile 合并路径冻结每个任务配置。每任务 `plusargs` 覆盖其 cfg 同名参数，不能使用第4章保留 key。不同任务即使 cfg 同名，也有各自冻结目录和摘要。

全局按任务数组、各任务 seeds 数组的顺序填空槽。前一配置仍有慢 seed 活动时，空位立即填入后续配置；不会等待该配置整组结束。`--jobs 50` 表示全池最多50个活动责任项，不能解释为每配置50个。首次编译使用首项任务，整池要求相同编译能力；任务不能各自设置 wave、coverage、fcov、超时或 monitor。固定场景的实际请求数仍由 cfg/主表决定，不能因统一添加 MAIN=10000 就把固定场景记为10000笔。

### 14.2 结果归属与权威边界

清单模式新增 `task_manifest.json`（规范化清单）、`tasks.tsv` 和 `job_tasks.tsv`。`tasks/<task_id>/` 保留 seeds、user/effective 参数、config 与冻结 cfg。根 `config.txt` 和兼容参数文件只反映首项任务，不能用来解释其它任务；每任务 config 包含公共运行选项。

根 `results.tsv` 保留原七列并追加 `task_id/tc/ts/cfg`，monitor 事件同样追加归属。初始化、首错及最终时生成完整总表；正常过程仅刷新短 `progress.log` 与逐 seed 事实，不能把尚未更新的总表当实时终态。

全局收尾后仅投影一次 `tasks/<task_id>/results.tsv`（原七列）和 `summary.log`，子摘要含 `result/parent_result/parent_rc/global_stop` 及分类计数。子目录没有独立 controller；不得伪造子 `controller.rc=0`，也不能仅凭子 `result=PASS` 认定整批成功。消费者应先确认全局 controller 稳定退出、根摘要及 owner/unknown 状态，再逐 seed 核验 ACK、RC、finalized 与完整最终日志。投影失败按记录基础设施错误处理，父结果具有最终权威。

首错在全池生效，`monitor_failure.committed` 固定第一次接受的 `first_error_job/task_id`；后到错误仍保留事件但不覆盖首错提交时间。此身份表示 controller 首次接受的错误，不能声称为物理时间绝对最早错误。全局 commit 必须早于全局 TERM；尚未发射的其它配置保留 PENDING。

### 14.3 空间门槛与收尾

`--min-free-gib` 默认0，因此原单配置行为不受影响。启用后，首次填槽前、外层轮询及每次补发前检查缓存，每5秒最多查询一次 SIM 和结果目录文件系统，取两者较小可用空间。低于门槛记录 `DISK_LOW`；查询失败记录 `SPACE_QUERY_FAILED`。两者均永久关闭本轮补发并写 `dispatch_closed`，活动作业继续完成；无活动后非零退出，原 PENDING seed 保留。空间恢复不能自动重新开放；应形成新恢复清单。真实 UVM 错误仍优先执行全局联停。

## 15. 严格 PASS 过程文件清理

`eda_pass_cleanup.py` 提供 `prepare/apply/verify`，不负责仿真调度、信用归账或删除目录。首版仅接受 **整池严格PASS且已退出** 的有限批次，持有与 controller 相同 mode 的排他锁；任何首错、dispatch_closed、活动/未知 owner、PENDING 或非PASS分类均拒绝。

`release` 精确绑定新 mode、SIM/结果目录、源码清单及其 SHA、simv SHA、保护 seed/路径。`prepare --release <release.json> --manifest <manifest.json>` 在完整最终日志仍在时认证真实结束证据、任务/seed/cfg/effective 和 ACK/RC，冻结证书及确切候选。仅可列入 raw 仿真日志、对应 status final 日志、launcher 日志三类普通独立文件；raw/final 大小和SHA必须一致。FAIL、ABORTED、专项、FSDB及其它受保护现场不纳入。

每一批实际清单必须经独立 subagent 审核；审核JSON须包含 `result=CLEANUP_REVIEW_PASS`、reviewer 和绑定清单/helper/release的SHA。`apply --manifest <manifest.json> --review <review.json> --receipt <receipt.jsonl>` 只处理已审条目：锁内重查源码/产物/证据，逐项核身份，同目录隔离后复查再删除并同步逐项receipt。身份变化保留现场，不覆盖新原路径。不得自行生成审核PASS，也不得把旧清理helper扩前缀直接用于新mode。

必要结束检查必须是实际日志证据：显式 `END_CHECK` 全部为PASS；当前 basicTest 的 `memblock_dispatch_real_smoke_vseq` 使用 `end_test_check()` 返回后的 `real dispatch smoke virtual sequence completed`、TEST_PASS、finish及UVM0联合认证，成功标记原文进入证书。其它没有明确结束证据的sequence保留日志。

`verify --manifest <manifest.json> --review <review.json> --receipt <receipt.jsonl>` 核验长期证书、原hash、独立审核及逐项删除凭据；后续合法coding/重编译不使历史证书失效，但受审helper版本和保留事实仍须一致。部分receipt只证明已记录条目，不能冒充完整清理；未记载日志缺失按证据缺失处理。完成清理不自动增加campaign信用。


### 15.1 运行前身份门禁（2026-11-26）

当前清理helper要求每批在首个seed启动前已有 `run_identity.json`，原config记录 `sim_dir/run_identity_sha256`。身份精确绑定sim/output/mode、source清单SHA、simv SHA与冻结时间；清理release必须匹配该原运行身份，不能用当前自洽的新源码/新simv替换旧结果的来源。缺少原身份的既有20/50专项保留日志，禁止事后补造后清理。

`freeze_eda_run_identity.py --source-manifest <JSON> --sim-dir <SIM> --output-dir <OUTPUT> --mode <MODE>` 要求调用者已持mode锁，且任何seed的ACK/RC/finalized均尚不存在。源码清单是非空 `[{"path":"/canonical/absolute/file","sha256":"..."}]`，拒绝重复键/路径、symlink及摘要矛盾；外层负责清单完整性，须包括Python helper、runner、生产SV、Makefile等真实输入。helper复制原JSON字节为 `run_source_manifest.json`，不覆盖发布只读身份及副本，并核对可执行simv与原编译fingerprint。NFS节点的设备号可不同，因此跨节点仅比较inode/size/秒级mtime/ctime及内容SHA，不比较st_dev；同一节点读前后仍检查文件未变化。

`--source-manifest` 已集成正式runner，仅允许task模式可选此参数，在现有编译/指纹检查后、首个seed前持锁冻结身份并重写config的sim_dir/source_manifest/run_identity_sha256；冻结或config发布失败则不发seed。旧无身份单配置专项继续运行，清理资格不因此自动具备。

此冻结证明运行前所见输入与当时登记的执行产物绑定，**不能证明这些源码就是此前编译输入**；外层仍需在fresh compile前冻结来源并单独绑定编译证据。不得将运行前身份称为自动补出的编译来源证明。

清理另外拒绝任意残留 `.trigger`；原SIM锁必须由config和run身份联合绑定。每一项删除前再次检查owner/owners/quarantine及全局错误；中途出现新责任即停止剩余项，部分receipt无COMPLETE。身份进程时间不晚于ACK进程时间，身份文件mtime不晚于同NFS的ACK文件mtime；避免把节点时钟与NFS时间混用。


### 15.2 首错记录失败重试及当前验收边界

首错持久化失败与“已完成处理”是不同状态：任何事件/结果/commit发布失败时，runner取消对应 `TRIGGER_HANDLED`，令后续finalization重试同一错误提交。重试仍失败则保持owner责任和记录INFRA，不能因为曾读到trigger就释放槽发下一job。`commit_publish` 与owner/finalized发布失败注入共同验证此路径。

当前软件专项为输入9、池12、清理20、身份9，共50个独立场景。真实20为25/25 PASS、peak_live20；真实50为55/55 PASS、peak_live50；带运行身份集成为fresh compile后2/2 PASS，source清单2718项含权威RTL。上述专项日志继续保留。2026-11-27功能验收已核实恢复消费者结束标记及job_tasks归属的独立review、两个正式125seed窗口和一次375文件受审清理闭环；这不代表全部campaign完成，也不为后续批次预签清理许可。每次prepare仍不表示实际删除，必须以该批真实receipt和verify为准。


## 16. controller 私有 SSH 连接复用

远端命令共用当前 controller 在 `$HOME/.tmp/es.XXXXXXXX` 下创建的 SSH socket，目录权限为0700，使用 `ControlMaster=auto` 和 `ControlPersist=60`，减少逐 seed 启动、日志读取与收尾的连接开销。目录创建失败时回退独立连接。没有增加命令行参数，也没有改变并发上限、调度顺序、巡检周期和结果格式。

连接复用只改变命令传输。worker 仍按原 token、ACK、RC 和远端身份检查认定归属及退出，不能用 SSH 连接是否存活判断仿真结果；所有持锁 SSH 子进程先关闭继承的 mode 锁描述符。

controller 完成原有任务收尾后，只对自己目录下的 socket 执行有界 `ssh -O exit`。关闭失败时保留 socket 等待60秒持久连接超时，仅删除已经为空的私有目录，不修改用户 SSH 配置或关闭用户既有连接。正式回归过程中不得替换活动 controller 或远端 worker 使用的脚本；切换版本须等旧批次和远端责任收敛，重新冻结来源，按编译输入变化要求编译。

配置的 `--jobs` 表示全池上限。短仿真可能受逐任务启动和最终日志核验限制，不能仅凭上限声称达到对应真实并发；吞吐与重叠区间应以本批 ACK/RC 和最终结果证据评估。

任务责任清单每次发布统一采样一次 `updated_at`，该次发布的各行使用相同时间；创建时间、ACK/RC、token、责任状态及原子替换顺序保持原有语义。此优化减少逐行执行外部 `date` 的开销，时间戳只用于记录，不参与放宽退出或结果判定。

ACK/RC 帧的已知字段在每次校验中只读取一次，保持首个同名字段及原身份、数字、终帧校验；消费 RC 时复用本次局部解析结果。解析结果随函数返回销毁，不跨任务缓存，不改变调度、巡检、首错或责任释放条件；实现兼容 eda01 的 Bash 4.2。

稳定最终日志的远端 `stat -> cat -> stat` 在同一次 SSH 命令内完成。标准输出只承载原日志字节，标准错误末尾返回带本次 nonce 的精确元数据帧；仍比较前后文件身份、实际字节数，并原子发布最终日志。登录诊断可出现在元数据帧之前，缺帧、重复帧、文件变化或传输失败仍按原重试及失败规则处理。此次仅减少日志获取的传输次数，不改变首错、退出身份、验收或归账条件。


### 16.1 低打印等级下的首错观察

`start_watcher()`对当前任务的VCS仿真日志和独占launcher标准输出同时跟随。VCS的`-l`文件可能在UVM_NONE下保留缓冲，标准输出已出现的真实错误应立即进入原首错记录与联停流程。两个来源分别累计真实UVM_ERROR/UVM_FATAL报告，任一路达到`--error-limit`即生成带seed/token的原格式trigger；同一报告在两个文件中的副本不相加。

launcher必须由本任务远端重定向先创建，worker再发布ACK，主端确认任务身份后才启动watcher。来源由GNU tail输出的完整路径标题区分，不能跟随历史或其他seed文件。watcher仍只提交候选事件，由控制器核验身份、持久化FAIL/events/progress及committed后联停；最终通过认证继续使用稳定完整VCS日志与真实退出协议。`--no-monitor`仍只按正常退出收尾，不提前联停。

2026-11-30已完成双通道真实tail/FIFO及原handler的11项独立测试、VCS文件保持65536字节时stdout报错的完整控制器专项和no-monitor对照。既有全局池与身份竞态专项的本轮结果单独记录，不用这些工具专项替代真实DUT原seed验证。
