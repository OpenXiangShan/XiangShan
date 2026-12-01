# memblock 参数管理规则

## 触发条件

当任务涉及 `mem_ut` 参数新增、迁移、重命名或默认值调整时，必须先阅读本规则。范围包括：

- 新增或修改 `memblock_env_cfg`、`user_cfg.local.sv`、agent cfg/user ctrl 字段。
- 新增或修改 `env/plus.sv`、`seq_csr_common.sv`、`seq/plus_cfg/*.cfg`。
- 新增或修改 testcase preset cfg、testcase 个性化参数入口。
- 新增或修改编译期宏参数、connect/interface takeover 开关。
- 修改运行期状态表、monitor raw queue 或 CSR runtime snapshot 的参数归属说明。

如果任务同时涉及 cfg、sequence 或 L2TLB，还必须继续阅读：

- `mem_ut/ver/ut/memblock/rule/memblock_cfg_add_rule.md`
- `mem_ut/ver/ut/memblock/rule/memblock_sequence_add_rule.md`
- `mem_ut/ver/ut/memblock/rule/memblock_l2tlb_agent_rule.md`
- `mem_ut/ver/ut/memblock/rule/memblock_code_comment_rule.md`

## 通用中文注释规则

新增或修改参数、状态字段、plus 控制字段、cursor/counter/epoch 字段时，必须遵循：

```text
mem_ut/ver/ut/memblock/rule/memblock_code_comment_rule.md
```

参数或字段的作用对象、默认语义、约束关系和状态影响必须在源码中添加中文注释，并同步更新相关设计文档。

## 参数分类

新增参数前必须先判断作用对象，再决定落点。

| 分类 | 作用对象 | 落点 | 说明 |
|---|---|---|---|
| 环境组件控制参数 | agent/env 组件是否开启、driver/monitor/sequencer 行为 | `memblock_env_cfg`，个人覆盖走 `user_cfg.local.sv` | 不放 `plus.sv`，不由 testcase 直接改 agent cfg |
| 测试框架公共参数 | dispatch 公共 sequence/helper/transaction 约束 | `env/plus.sv -> seq_csr_common.sv -> getter` | plus 负责输入解析，`seq_csr_common` 是正式读取入口 |
| 测试用例个性化参数 | 单个 testcase preset/debug knob | `seq/plus_cfg/<tc>.cfg`，由 Makefile/regress 命令显式选择 cfg | testcase 源码不散落写 `plus::MEMBLOCK_*` |
| 编译期宏参数 | connect-time 静态选择、条件编译、固定宏默认值 | `cfg/memblock_compile_params.svh` | runtime plusarg 不能改变编译期连接结构 |
| 运行期状态 | monitor raw queue、状态表、CSR runtime snapshot | 对应 runtime package/table | 不是配置参数，不放 `seq_csr_common` 或 env cfg |

## 公共测试框架参数规则

公共框架参数必须同时维护：

```text
mem_ut/ver/ut/memblock/env/plus.sv
mem_ut/ver/ut/memblock/seq/base_seq_help/seq_csr_common.sv
mem_ut/ver/ut/memblock/seq/plus_cfg/default.cfg
```

要求：

- `plus.sv` 定义字段、默认值和命令行解析格式。
- `default.cfg` 提供同名默认项，使 Makefile runtime cfg 路径可见。
- `seq_csr_common.sv` 读取 plus 最终值，执行 clamp/fatal/warning 等合法性处理，并提供 getter。
- 公共 sequence/helper 不长期直接读 `plus::MEMBLOCK_*`，应读 `seq_csr_common::get_*()`。
- 新增使能类参数默认值必须保守，避免无意启动 directed 行为。
- 仅用于保持既有诊断严格性的检查开关可以默认开启，但必须说明关闭时精确跳过的 report 条件；不得借此关闭 key、exception、flush、生命周期或 DUT 行为检查。若 agent 因编译顺序不能读取 `seq_csr_common`，必须通过 `memblock_sync_pkg` 同步同一冻结值，不建立第二个参数来源。

## testcase preset 规则

testcase 需要定制 `MEMBLOCK_*` 参数时，使用“指定 testcase + 指定 Makefile cfg”：

```text
make eda_run tc=<tc_name> mode=<mode_name> cfg=<cfg_name>
```

要求：

- testcase 专属 cfg 文件放在 `mem_ut/ver/ut/memblock/seq/plus_cfg/<cfg_name>.cfg`。
- Makefile 通过 `cfg=<cfg_name>` 和 `plus_file=../seq/plus_cfg` 选择 cfg 文件，并在运行命令中
  将 cfg 文件里的有效 `+KEY=VALUE` 行展开成真实 runtime plusargs。
- 展开 cfg 时必须过滤掉被用户 `plus_arg` 覆盖的同名 key，再追加用户 `plus_arg`，保证
  `plus.sv` 使用 `$value$plusargs` 读取首个匹配值时仍满足用户命令行优先。
- 不在 testcase build/main body 中散落写 `plus::MEMBLOCK_* = ...`。
- testcase 源码不新增 cfg loader、preset helper 或按 testcase 名称自动读 cfg 的逻辑。
- 用户命令行 `plus_arg` 追加在 cfg 展开出的 plusargs 之后，且 cfg 展开阶段会过滤同名 key，优先级高于 testcase cfg preset。
- 新增 testcase preset 时，新增 `seq/plus_cfg/<cfg_name>.cfg`，并在回归命令或回归 ini 中显式写
  `cfg=<cfg_name>`。
- `cfg` 名称建议与 testcase 同名，例如
  `tc=tc_dispatch_real_store_wb_smoke cfg=tc_dispatch_real_store_wb_smoke`。
- 不再维护 `memblock_tc_plus_cfg_loader.sv` 这类 SV cfg loader；出现类似需求时优先改
  Makefile/regress 命令的 `cfg=` 选择。

示例：

```bash
make eda_run tc=tc_dispatch_real_store_wb_smoke mode=base_fun cfg=tc_dispatch_real_store_wb_smoke
```

V2 `STD` 不再提供 `MEMBLOCK_STD_REAL_WB_PASS_EN` runtime 参数，也不允许通过 issue accept
注入 synthetic pass。`issueStd` 只记录发射，必须等待真实 `writebackStd_0/1`；真实事件无法
唯一归一化时由 adapter `uvm_fatal`，不能用参数切换为静默 drop。

推荐检查 testcase cfg key 是否已在 `plus.sv` 中声明：

```bash
for f in mem_ut/ver/ut/memblock/seq/plus_cfg/default.cfg mem_ut/ver/ut/memblock/seq/plus_cfg/tc_dispatch_real*.cfg; do
  sed 's/[#].*$//; s,//.*$,,; s/^+//; /^[[:space:]]*$/d; s/=.*//' "$f"
done | rg '^MEMBLOCK_' | sort -u > /tmp/memblock_cfg_keys.txt

rg -n '`MEMBLOCK_PLUS_ARGS_DEFINE\(MEMBLOCK_|load_(bit|hex64|int|string)\("MEMBLOCK_' \
  mem_ut/ver/ut/memblock/env/plus.sv \
  | sed -n 's/.*MEMBLOCK_/MEMBLOCK_/p' \
  | sed 's/[^A-Za-z0-9_].*$//' | sort -u > /tmp/memblock_plus_keys.txt

comm -23 /tmp/memblock_cfg_keys.txt /tmp/memblock_plus_keys.txt
```

输出必须为空。

## 环境组件参数规则

agent/env 组件控制参数统一进入 `memblock_env_cfg` 和 user cfg 机制。

要求：

- 公共默认值必须在 `memblock_env_cfg` 可见。
- 个人本地覆盖只能写在 ignored 的 `cfg/user_cfg.local.sv`。
- 新增个人覆盖字段必须带 `<field>_valid`，默认 `1'b0`。
- 不用 `plus.sv` 直接控制 `sqr_sw/drv_sw/mon_sw/xz_sw/channel_id/driver mode`。

## 编译期宏参数规则

connect/interface 连接阶段必须确定的静态参数统一放在：

```text
mem_ut/ver/ut/memblock/cfg/memblock_compile_params.svh
```

要求：

- 每个宏必须有明确默认行为；数值宏提供默认值，功能覆盖率存在性宏以未定义表示默认关闭。
- connect 文件只消费宏，不解析 runtime plusarg 或 testcase 名称。
- runtime plusarg 只控制 runtime sequence/helper 行为，不能假装改变编译期连接结构。
- 修改宏默认值必须同步说明默认行为和覆盖方式。

功能覆盖率编译开关：

- 目录统一使用 `env/fcov/vector_unit_stride`、`load_unit`、`store_unit`、`dtlb`，模型与对应 bind/SVA 同目录维护。
- 四个模块分别由 `MEMBLOCK_FCOV_VECTOR_US_EN`、`MEMBLOCK_FCOV_LOAD_UNIT_EN`、`MEMBLOCK_FCOV_STORE_UNIT_EN`、`MEMBLOCK_FCOV_DTLB_EN` 控制；DTLB 内部不细分。
- 四个宏默认未定义，只有模块宏与 `fcov=on` 产生的 `MEMBLOCK_UT_FCOV` 同时存在才编译模型及 bind；不要用定义为 0 表示关闭。
- 本地编译覆盖只写入 ignored 的 `cfg/user_compile_cfg.local.svh`，由统一宏头引入；公共模板为 `cfg/user_compile_cfg.local.default.svh`，默认不定义模块宏。
- `compile`、`rtl`、`batch_run` 通过 `ensure_user_compile_cfg_local` 在文件缺少时复制模板，禁止覆盖已有个人设置。绕过 Makefile 时必须先创建本地头。
- 不建立 env cfg、`user_ctrl` 或 runtime plus 镜像；模块配置变化后必须重编。回归脚本使用 `--fcov`，并校验已有编译指纹中的总开关和本地配置摘要。

局部模块 RM/check 编译开关：

- 新增、调整或评审局部模块模型及其编译开关时，必须优先阅读 [RM 分析与构建规则](../../../../../AI_DOC/project_management/mem_ut_rm_analysis_build_rule.md)。
- 每个局部模块使用一个 `MEMBLOCK_RM_<MODULE>_EN` 存在性宏，默认未定义；定义为 `0` 仍表示开启。
- 宏在统一宏头登记，个人选择走 `cfg/user_compile_cfg.local.svh`，同步公共模板注释示例与参数管理说明；不覆盖已有个人设置。
- 同一宏统一隔离 `sub_env/<module>_env` 下模型、monitor/interface、专属类型、白盒断言、bind，以及公共 env/package 中相应声明、创建和连接，不能只关闭报错或 runtime create。
- 不建立 runtime plus、`user_ctrl` 或 env cfg 存在性镜像，不依赖功能覆盖率宏或 `fcov=on`；宏变化后必须重编。
- 本条规定后续模块的登记要求，不表示已经添加任何具体模块宏或改动现有编译结构。

当前 L2TLB 特例：

- `MEMBLOCK_L2TLB_CONNECT_TAKEOVER_EN` 默认值为 1，表示 mem_ut 默认由 `L2TLB_agent` 接管 DTLB/L2TLB response 通路。
- `MEMBLOCK_L2TLB_SEQ_EN` 是 runtime sequence enable，默认值为 1；默认主动响应 request。
- 编译期覆盖 `MEMBLOCK_L2TLB_CONNECT_TAKEOVER_EN=0` 表示关闭 `L2TLB_agent` 接管，agent interface 保持非激活默认值；该模式不是只观察 DUT 原始 PTW/L2TLB response。
- 如果后续需要只观察 DUT 原始 PTW/L2TLB response，必须另建 passive monitor 或 mirror 方案，不能复用当前 takeover 关闭模式。
- 如果编译期关闭 takeover 又 runtime 打开 `MEMBLOCK_L2TLB_SEQ_EN=1`，sequence 应 fatal。
- V2 L2TLB 结构宏 `MEMBLOCK_DUT_L2TLB_DFILTER_SIZE` 和 `MEMBLOCK_DUT_L2TLB_FLUSH_HOLD_CYCLES` 只放在 `memblock_compile_params.svh`，并由 `memblock_dispatch_types.sv` 暴露 typed localparam；不得建立 plus 镜像。
- L2TLB runtime response 调度 plus 包含 `MEMBLOCK_L2TLB_MAX_OUTSTANDING`、`MEMBLOCK_L2TLB_RESP_REORDER_EN`、三档 response latency/weight 和 `MEMBLOCK_L2TLB_IDLE_STOP_CYCLE`。sequence 通过 `seq_csr_common` getter 获取已经校验和按结构上限收敛的值。
- `MEMBLOCK_L2TLB_PPN_REUSE_EN=0`、`MEMBLOCK_L2TLB_PPN_REUSE_HISTORY_SIZE=5`、`MEMBLOCK_L2TLB_PPN_REUSE_WT=40` 是 responder 的公共 runtime PPN reuse 参数，必须同样经过 `plus.sv -> seq_csr_common -> getter`。只有 enable 后才收集 completed-response history；history 不是 compile-time filter 容量、connect-time capability 或 CSR runtime state。enable 时 `HISTORY_SIZE` 必须在 `1..256`，`WT` 必须在 `0..100`。
- `MEMBLOCK_L2TLB_MIN_LATENCY`、`MEMBLOCK_L2TLB_MAX_LATENCY` 已删除；旧历史文档中的同名字段仅作为历史记录，不得重新加入 `plus.sv`、preset cfg 或 getter。

当前 V2 LSQ enqueue 参数规则：

- `MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM`、`MEMBLOCK_DUT_LSQ_LD_ENQ_WIDTH`、
  `MEMBLOCK_DUT_LSQ_ST_ENQ_WIDTH` 只放在 `memblock_compile_params.svh`，当前V2固定分别为6/6/4。
- 当前interface/xaction/driver/setter仍显式展开六个slot，`check_compile_param_consistency()`必须在任何激励
  前拒绝非6/6/4 tuple。后续只有其它profile同步参数化全部显式consumer后，才能放开该精确检查；不得
  仅覆盖三个宏就宣称已经完成版本切换。
- `MEMBLOCK_DUT_MAX_UOP_SIZE` 和 `MEMBLOCK_DUT_VLEN` 是主参数；`UOP_IDX_W`、
  `MAX_LS_ELEM`、`NUM_LS_ELEM_W` 必须由表达式派生，不建立可独立覆盖的第二权威。
- `MEMBLOCK_ENQ_PER_CYCLE` 是固定模式的 runtime 总 slot 目标，合法范围为 `1..SLOT_NUM`；
  load/store 物理上限不建立同义 runtime plus。
- `MEMBLOCK_ENQ_PER_CYCLE_RAND_EN=1` 时，ZERO/MIDDLE/MAX 三类权重控制返回 0、中间值和
  物理最大值的类别总概率。`MIDDLE_WEIGHT=-1` 表示 AUTO，有效值为 `SLOT_NUM-1`。
- 随机模式允许 `ZERO_WEIGHT` 成为唯一非零权重；`1/0/0`表示idle-only，只有三类全0非法。
  总权重必须在64-bit无符号上下文逐项完成。zero-only不消费uid、不产生terminal，也不修改既有
  no-progress/global-stop策略；只用于存在外部结束条件的场景。
- 随机返回 0 只表示 sequence 主动发送一拍全零 idle，不改变 DUT backpressure、issue hold、
  pass/fail 或 terminal 语义，也不得消费 next-admit uid。
- Candidate 最终数量继续受连续 uid 前缀、load/store 编译期 6/4 和实际 LQ/SQ free count约束；
  6/4 不是软件模型必须长期保留的空项数。

## 运行期状态规则

以下内容不是参数配置：

- `memblock_sync_pkg` 中的同步标志和 raw monitor queue。
- `common_data_transaction` 中的主表、状态表、TLB 表、issue queue。
- `mmu_csr_runtime_state` 中的 CSR runtime snapshot。
- monitor 采样结果、replay/redirect/flush 运行期状态。

这些对象由运行期状态表或 monitor adapter 维护，不迁入 `seq_csr_common`、`memblock_env_cfg` 或 plus cfg。

## 校验函数命名规则

后续新增合法性检查、模式一致性检查或上下文一致性检查函数时，函数名必须带
`check_` 前缀。

适用场景包括：

- CSR/runtime 状态与接口字段一致性检查。
- opcode/fuOpType 推导结果与 DUT monitor 字段一致性检查。
- TLB/L2TLB req `s2xlate` 与 runtime CSR、`hyperinst` 语义一致性检查。
- 参数取值范围、权重组合、模式组合的合法性检查。

`check_` 函数只表达校验或诊断，不承担构造 key、插入表项、修改 runtime 状态或驱动
interface 的职责。构造、填充、插入、驱动类函数继续使用 `make_`、`build_`、
`fill_`、`insert_`、`drive_` 等动词，不使用 `check_`。

## 文档与验证

修改参数管理后必须同步检查：

```text
AI_DOC/project_management/mem_ut_parameter_management.md
mem_ut/ver/ut/memblock/rule/plus_demo_migration_plan.md
mem_ut/ver/ut/memblock/rule/memblock_parameter_management_rule.md
```

涉及 L2TLB 参数时，还必须同步检查：

```text
mem_ut/ver/ut/memblock/rule/memblock_l2tlb_agent_rule.md
AI_DOC/analysis/source_sv/dispatch_framework_sv/memblock_l2tlb_base_sequence.md
AI_DOC/plan/test_framework/plan/do/dispatch_plan_v2_framework_design_20260614.md
AI_DOC/plan/test_framework/plan/do/l2tlb_base_seq_plan_20260614.md
AI_DOC/plan/test_framework/plan/do/dispatch_plan_v2_development_detail_20260614.md
AI_DOC/analysis/framework_design/dispatch_backend_interface_closure_code_changes.md
```

基础静态检查：

```bash
git diff --check -- mem_ut/ver/ut/memblock AI_DOC/project_management AI_DOC/analysis AI_DOC/plan
```

如修改影响编译路径、package include、class 定义、connect 宏或 default sequence，必须从 `mem_ut/ver/ut/memblock/sim` 执行远端编译：

```bash
make eda_compile tc=tc_sanity mode=base_fun
```

如修改会影响运行期默认行为，还应执行：

```bash
make eda_run tc=tc_sanity mode=base_fun
```
