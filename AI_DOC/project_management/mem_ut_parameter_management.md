# mem_ut 参数分类管理说明

## 1. 目标

本文用于记录 `mem_ut` 测试环境中参数的归属边界，避免环境组件配置、测试框架公共参数、测试用例个性化参数、编译期宏参数混用。

核心原则是：参数必须先按作用对象分类，再决定放置位置和读取方式。

## 2. 参数分类准则

### 2.1 环境组件控制参数

环境组件控制参数统一由 `memblock_env_cfg` 管理。

这类参数的作用对象是 UVM 环境组件本身，例如 agent 是否开启、driver/monitor/sequencer 是否工作、agent channel 编号、agent driver/monitor 模式等运行期组件行为。

典型字段包括：

- `sqr_sw`
- `drv_sw`
- `mon_sw`
- `xz_sw`
- `channel_id`
- agent 级别的 driver mode / monitor mode / sequencer mode
- agent runtime mode / active mode 等组件运行期控制

约束规则：

- 公共默认值应在 `memblock_env_cfg` 中可见。
- 个人本地覆盖继续通过 `user_cfg.local.sv` 和 `<field>_valid` 机制完成。
- 不应通过测试框架参数直接修改 agent cfg，除非有明确桥接逻辑并写清优先级。

### 2.2 测试框架公共参数

测试框架公共参数统一由 `seq_csr_common` 管理。

这类参数的作用对象是公共 dispatch 测试框架、公共 sequence、公共 helper 或公共数据生成流程。它们不是某一个 testcase 的私有参数，而是多个 sequence/helper 会共享读取的参数快照。

典型字段包括：

- 主表生成规模和生成模式，例如 `main_trans_num`、`use_manual_main_table`
- op 类型权重，例如 load/store/atomic/prefetch 权重
- runtime发射和入队行为上限，例如`enq_per_cycle`、`load_pip_num_limit`、`sta_pip_num_limit`、`std_pip_num_limit`
- 自动主表虚拟地址窗口、TLB 物理地址映射窗口、PTE 权重和 MDP 字段权重
- send priority 相关公共参数
- replay / redirect / flushSb / L2TLB responder 等公共 sequence 行为参数
- CSR initial/dynamic profile、静态 enable allowlist 与 PMP/PMA region 属性权重
- DCache/Uncache response delay 权重与 ready record 的顺序/乱序选择参数
- 公共 timeout / idle stop / max cycle 参数

约束规则：

- 参数权重或赋值可以通过 `plus.sv` 指定。
- `plus.sv` 是输入解析层，`seq_csr_common` 是公共框架参数的最终读取入口。
- 公共 helper、公共 sequence、公共 transaction 约束不应长期直接读取 `plus::MEMBLOCK_*`，而应读取 `seq_csr_common::get_*()`。
- `seq_csr_common` 只保存测试框架参数，不保存 DUT CSR 实时状态、不保存运行期队列状态、不保存 monitor 采样结果。

`MEMBLOCK_HARD_XZ_CHECK_EN` 是非通用 `xz_sw` 路径的公共 X/Z 诊断开关，默认值为 `0`。testcase build 阶段由 `plus.sv -> seq_csr_common` 冻结；由于 agent package 的编译顺序早于 `seq_pkg`，agent 通过 `memblock_sync_pkg` 的只读镜像查询同一冻结值。设为 `1` 时，L2TLB transport、issue ready、DCache/Uncache responder、integer/vector writeback 等既有硬 X/Z 诊断统一报告 `UVM_ERROR`，但不再使用 `UVM_FATAL`；设为 `0` 时这些非通用诊断不执行。各 agent 自身的 `xz_sw` 与 `TCNT_CHECK_SIG_XZ` 行为不受此参数改变。

`MEMBLOCK_CHECK_TRIGGER_EN` 是 DUT scalar writeback 输出 monitor 的 trigger metadata 公共诊断开关，默认值为 `1`，以保持已有 `INT_WB_CAP`、`INT_WB_METADATA`、`INT_WB_TRIGGER`、`INT_WB_TRIGGER_UNSUPPORTED` 与 `INT_WB_STA0_TRIGGER_PROVENANCE` 的严格检出。testcase build 阶段由 `plus.sv -> seq_csr_common` 冻结；只有 `dispatch_monitor_event_adapter` 通过 `get_trigger_check_en()` 读取。设为 `0` 时，只跳过输出 monitor 的 trigger capability/action/provenance 诊断；LSQ enqueue 输入 item 的 `trigger` 合同、key、exceptionVec、replay/flush、CBO、UID/RM 和 DUT trigger 行为均不改变。

主表地址窗口与 TLB 物理映射窗口规则：

- `MEMBLOCK_MAIN_VADDR_BASE/RANGE` 只控制自动主表 normal transaction 的 `src_0/imm/vaddr` 生成范围。
- `MEMBLOCK_PADDR_BASE/RANGE` 只控制 `tlb_map_builder` 为 TLB entry 选择的物理 PPN 范围。
- `MEMBLOCK_MAIN_MEM_RANGES_EN` 同时选择物理访问策略：为 `1` 时两个 memory-facing
  responder 注册 `MEMBLOCK_PADDR_BASE/RANGE` 为严格窗口，TLB按该配置范围生成PPN；
  为 `0` 时 backing按48-bit PA懒分配，普通TLB最终PA采用实际外部路由与观测PMA属性交集。
  该开关不改变主表虚拟地址或任何DUT接口宽度。旧B08固定512GiB规则已由
  `memblock_l2tlb_routed_ppn_coverage_plan_20261102.md`替代，权限/fault专项保留原候选路径。
- `MEMBLOCK_L2TLB_PPN_REGION_RANDOM_WT=50` 为普通sparse NC/IO/PMA-MMIO合法候选主动重选
  窗口的百分比，范围0..100；非法候选总重选，安全PBMT00+c1候选保持原值。
- `MEMBLOCK_L2TLB_PPN_REGION_ID=-1` 为等权窗口随机；0..6依次为外部全集、DRAM、APLIC M、
  APLIC S、UART页、TIMER、PLIC。非负值是专项固定窗口，shape不相容时不静默更改PBMT。
  两参数都经plus→seq_csr_common冻结，静态物理路由profile不可通过runtime参数改拓扑。
- 两组参数默认数值可以相同以保持 Bare smoke 兼容，但参数语义和 consumer 必须独立；translated testcase 可以配置不同 VA/PA 窗口。
- `MEMBLOCK_BOUNDARY_PROFILE_GEN_EN=1` 时，自动 boundary profile 是 `MAIN_VADDR` 的一个 consumer：
  它从窗口内选择对齐 anchor，并保证本次访问的末字节仍在窗口内。该局部约束同时避免 Sv39
  low-half canonical 边界附近的非法自动输入。
- manual directed 不由 `MEMBLOCK_MAIN_VADDR_BASE/RANGE` 全局拦截；仅自动 boundary 路径消费该窗口，
  因此有意构造的 non-canonical、page-fault 或其它异常地址仍可进入测试框架。

### 2.2.1 DUT物理结构、runtime行为限制和集中收敛规则

`MEMBLOCK_AMO_STA_PIPE_INDEX` 是原子地址片使用的物理 STA 编号，默认 0，取值 0 或 1，
且必须小于 `MEMBLOCK_DUT_STA_PIPE_NUM`。通过 plus 和 `seq_csr_common` 在启动时冻结，
与普通 STA 每拍最多发射几笔无关。设置为 1 时，同一原子的所有地址片走 STA1；默认数据走 STD0。

`MEMBLOCK_AMOCAS_Q_PAIRED_STD_EN` 默认 0，取值 0 或 1。只在具备两个 STA 与两个 STD 的环境中
允许开启。开启后只改变 CAS.Q 的物理数据通道：数据标签 0、2 与地址通道同编号，1、3 与地址通道异编号。
与 `MEMBLOCK_AMO_STA_PIPE_INDEX` 配合可选择两种整核可达的配对；不改变逻辑标签、冻结的数据或普通 Store。

参数必须按以下三层建立单一权威：

```text
编译期物理结构：
  memblock_compile_params.svh中的MEMBLOCK_DUT_*宏
  -> memblock_dispatch_types.sv中的同名typed localparam
  -> interface/driver/scheduler/物理循环直接读取

runtime行为参数：
  plus.sv -> seq_csr_common快照/getter
  -> 只表达本testcase使用量、权重、随机模式或时序策略

runtime资源收敛：
  seq_csr_common::validate_and_clamp()
  -> apply_runtime_resource_limits()
  -> 统一按compile localparam执行fatal或warning+clamp
```

必须遵守：

1. DUT interface数组维度、packed字段宽度、物理slot/pipe/port数量、connect-time capability只能由`memblock_compile_params.svh`配置，不得在`plus.sv`或testcase cfg中建立同义镜像。
2. `memblock_dispatch_types.sv`可以为`seq_pkg`暴露同名typed localparam，但不得再次写数值；agent package因编译顺序不能依赖`seq_pkg`时直接消费同一宏。
3. 物理循环、slot越界、fired-mask布局和scheduler物理扫描上限直接读取compile宏/localparam，不经过runtime getter。
4. runtime plus只保留行为限制。例如`MEMBLOCK_ENQ_PER_CYCLE`控制固定模式每拍候选数，三类`MEMBLOCK_*_PIP_NUM_LIMIT`控制本testcase最多使用多少issue pipe；这些值不能扩大物理资源。
5. 所有直接受物理资源约束的runtime参数必须集中在`seq_csr_common::apply_runtime_resource_limits()`处理。其它sequence/helper不得再次写固定上限或复制clamp。
6. `check_*`函数只做纯校验，不修改runtime字段；需要fatal/clamp并写回参数的函数使用`apply_`、`normalize_`或现有`validate_and_clamp()`入口。
7. 删除硬件结构plus参数时必须同时删除字段定义、加载、default cfg、runtime快照、getter和全部consumer；除非用户明确要求兼容迁移，不为已删除名称保留扫描、warning、fatal或wrapper。
8. 后续物理参数变化时应修改当前版本profile提供的compile宏，但必须先确认全部显式interface、xaction、
   driver、monitor、connect和setter consumer已经参数化；当前V2 LSQ字段链尚未满足该条件，因此由compile
   consistency拒绝非6/6/4 tuple，不能只改宏值假装完成版本切换。

当前LSQ enqueue和scalar issue规则：

- `MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM`是LSQ enqueue物理slot数，当前V2固定为6。
- `MEMBLOCK_DUT_LSQ_LD_ENQ_WIDTH/MEMBLOCK_DUT_LSQ_ST_ENQ_WIDTH`是V2每拍load/store element物理上限，
  当前固定为6/4；它们不是必须保留的LQ/SQ空项数。
- 当前interface/xaction/driver/setter显式展开6个slot，`check_compile_param_consistency()`必须在激励前要求
  slot/load/store tuple精确为6/6/4。其它tuple只有在对应profile参数化全部显式consumer后才能开放。
- `MEMBLOCK_DUT_LOAD_PIPE_NUM/MEMBLOCK_DUT_STA_PIPE_NUM/MEMBLOCK_DUT_STD_PIPE_NUM`是scalar issue物理pipe数，V2默认3/2/2。
- `MEMBLOCK_ENQ_PER_CYCLE`必须位于`[1:MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM]`，越界直接fatal。
- `MEMBLOCK_ENQ_PER_CYCLE_RAND_EN=1`时，`get_enq_per_cycle()`按`ZERO/MIDDLE/MAX`三类总权重在`[0:MEMBLOCK_DUT_LSQ_ENQ_SLOT_NUM]`内采样；MIDDLE的`-1`表示AUTO，派生为物理slot数减1。
- 三类enqueue权重属于runtime行为概率，不镜像物理结构。`ZERO_WEIGHT`允许成为唯一非零权重，
  `ZERO/MIDDLE/MAX=1/0/0`表示idle-only；只有三类全0非法。总权重使用`longint unsigned`逐项累加，
  避免32-bit表达式先溢出。zero-only不会消费uid或产生terminal，只能用于存在外部结束条件的场景；
  非空主表的主动flow若没有外部结束条件，将按既有no-progress/UVM timeout策略保持等待。
- `collect_lsq_candidates()`每拍只采样一次总slot目标，再分别按编译期load/store 6/4和实际LQ/SQ free count截断；不得新增同义per-type runtime limit，也不得把RTL registered-credit公式塞进物理宽度参数或allocator中形成永久保留空项。若后续模拟真实Dispatch admission，`lsqCanAccept`必须作为LSQ/non-LSQ共用的独立运行期gate实现，按整个batch累计申请量统一检查`LQ free >= load allocation + 6`和`SQ free >= store allocation + 4`，不能只对AMO/CBO特判，也不能对StoreQueue内部CMO request重复检查。
- `MEMBLOCK_L2_RSP_DELAY_*_WT`、`MEMBLOCK_UNCACHE_RSP_DELAY_*_WT` 与两个 `*_RSP_REORDER_EN`
  只表示 responder 的运行期延迟分布和返回选择策略，统一通过 `plus.sv -> seq_csr_common -> getter` 读取；
  DCache/Uncache 各自四档权重不得全零。它们不改变 A-channel 准入、D.ready backpressure 或 DUT 实际请求数。
- `MEMBLOCK_L2_GRANTDATA_DENIED_WT`、`MEMBLOCK_L2_GRANTDATA_CORRUPT_WT`、
  `MEMBLOCK_L2_CBO_ACK_DENIED_WT`、`MEMBLOCK_L2_CBO_ACK_CORRUPT_WT`、
  `MEMBLOCK_UNCACHE_DENIED_WT` 和 `MEMBLOCK_UNCACHE_CORRUPT_WT` 是 DCache/Uncache responder 的
  公共 runtime D-error 权重，合法范围均为 `[0:100]`、默认均为 0。它们只在对应 response record
  创建时通过 getter 采样一次，不进入主表、LSQ、commit/deq、pass/fail 或 terminal 判断；非法范围由
  `seq_csr_common::validate_and_clamp()` fail-fast。
- `MEMBLOCK_DUT_DCACHE_A_MAX_OUTSTANDING`、`MEMBLOCK_DUT_UNCACHE_MAX_OUTSTANDING` 是 V2 memory
  responder 的物理 in-flight 上限，只能定义在 `memblock_compile_params.svh` 并经
  `memblock_dispatch_types.sv` 导出 typed localparam；不得新增同名 plus 或 testcase cfg 覆盖。
- 三类`*_PIP_NUM_LIMIT`按对应compile pipe数执行warning+clamp；三类随机开关只决定固定返回limit还是在`[1:limit]`采样。
- `MEMBLOCK_REAL_LSQ_ENQ_MAX`、`MEMBLOCK_REAL_ENQ_WIDTH`和三个`MEMBLOCK_REAL_*_PIPE_NUM`已经退出配置系统，不得重新引入兼容字段或wrapper。

### 2.3 测试用例个性化参数

测试用例个性化参数通过 Makefile `cfg=<cfg_name>` 和必要的用户 `plus_arg` 控制。

这类参数只服务于某一个 testcase 或少量 directed testcase，用于选择该 testcase 的场景、开关、debug 模式或本地 preset。它们不是公共框架必须统一消费的参数。

允许场景：

- testcase 本地 directed 开关
- testcase 专用 debug knob
- testcase 内部用于选择某种 smoke/preset 的参数
- 用户命令行覆盖某个 testcase 默认值

约束规则：

- testcase 个性化参数不直接散落写在 testcase 源码中；应采用“指定 testcase + 指定 Makefile cfg”的方式管理。
- 每个需要 preset 的 testcase 应新建或绑定一个专用 cfg 文件，在 cfg 文件中集中写
  `+MEMBLOCK_*=...` 形式的 cfg 项；cfg 文件不是 SystemVerilog 源码，不写
  `plus::MEMBLOCK_* = ...` 赋值语句。
- testcase 源码不负责选择、加载或解析 cfg，不新增 `memblock_tc_plus_cfg_loader.sv`
  这类 SV cfg loader。
- Makefile 负责通过 `cfg=<cfg_name>` 选择 `seq/plus_cfg/<cfg_name>.cfg`，并把 cfg 中有效的
  `+KEY=VALUE` 行展开成 runtime plusargs 传给仿真器；不依赖 SV testcase 解析 cfg。
- 展开 cfg 时，Makefile 会过滤掉被用户 `plus_arg` 覆盖的同名 key，再追加用户
  `plus_arg`；这样 `plus.sv` 用 `$value$plusargs` 读取首个匹配值时，仍能保证用户显式
  plusarg 优先级高于 preset cfg。
- 公共 helper 仍应只读 `seq_csr_common`，不要因为 testcase preset cfg 设置 plus 而绕过公共入口。
- 如果某个 testcase 参数开始被多个公共 sequence/helper 共同依赖，应升级为测试框架公共参数，迁入 `seq_csr_common` 管理。
- `plus_arg` 追加在 Makefile 展开的 cfg plusargs 之后，且 cfg 展开阶段会过滤同名 key，因此用户命令行 plusarg 优先级高于 testcase cfg preset。

当前 lintsissue 非阻塞发射参数：

- `MEMBLOCK_DISPATCH_ISSUE_NONBLOCKING_EN=0`：默认保持阻塞等待行为，driver 等当前 xaction 中所有 valid port fire 后返回。
- `MEMBLOCK_DISPATCH_ISSUE_NONBLOCKING_EN=1`：driver 每个 xaction 只采样一次 ready，只把真实 `valid&&ready` port 置入 `memblock_dispatch_fired_mask`；未 ready item 不从 issue queue 删除，下轮继续仲裁。
- 该参数属于公共测试框架参数，读取路径必须是 `plus.sv -> seq_csr_common::get_dispatch_issue_nonblocking_en() -> xaction`，agent driver 只读 xaction 字段，不直接访问 `plus` 或 `seq_csr_common`。

测试用例添加规则：

- 新增 testcase 时，如果需要定制 `MEMBLOCK_*` 参数，必须同时新增或指定该 testcase 对应的 cfg 文件，并在运行命令或回归 ini 中显式写 `cfg=<cfg_name>`。
- cfg 文件命名应能反查 testcase，例如 `tc_dispatch_real_store_smoke.cfg` 对应 `tc_dispatch_real_store_smoke`。
- cfg 文件中直接写该 testcase 需要覆盖的 `+MEMBLOCK_*=...` cfg 项。
- testcase 中不新增散落的 `plus::MEMBLOCK_*` 赋值；已有 testcase 若继续演进，应逐步迁移到 cfg 文件。
- 用户命令行 plusarg 的优先级需要高于 testcase cfg 默认值；cfg 只提供 testcase preset，不应无条件覆盖用户显式指定的值。

推荐运行方式：

```bash
make eda_run tc=tc_dispatch_real_store_wb_smoke mode=base_fun cfg=tc_dispatch_real_store_wb_smoke
make eda_run tc=tc_dispatch_real_store_wb_smoke mode=base_fun cfg=tc_dispatch_real_store_wb_smoke
```

当前 dispatch 的完成来源约束：

- `MEMBLOCK_STA_REAL_WB_PASS_EN=1`：STA IQ feedback hit 不作为 normal pass，等待真实 STA writeback monitor。
- STD 没有 `MEMBLOCK_STD_REAL_WB_PASS_EN` runtime 参数；V2 下 issueStd accept 只记录 dispatched，
  必须等待真实 `writebackStd_0/1` monitor event 才能设置 STD writeback/pass。

STA 的早期 bring-up 兼容路径仍可按既有参数显式控制；STD 不提供 synthetic pass 兼容开关，
缺失或无法唯一归一化的真实 writeback 会在 adapter 中 `uvm_fatal`，避免主动 flow 静默卡住。

### 2.4 编译期宏参数

编译期宏参数通过统一宏文件管理。

这类参数不是 runtime plusarg，通常用于编译期宽度、feature 开关、条件编译、connect 连接选择和默认宏常量。

适合放入宏文件的内容包括：

- 编译期 `define`
- 固定宽度宏
- feature 编译开关
- 条件编译控制
- connect/interface 连接阶段必须使用的静态开关
- 不应由 runtime plusarg 修改的静态常量

当前统一宏文件为：

```text
mem_ut/ver/ut/memblock/cfg/memblock_compile_params.svh
```

约束规则：

- 需要指定宏参数时，应优先通过统一宏文件设置。
- 宏文件中每个宏参数都必须提供明确默认行为，保证未显式覆盖时编译行为确定；数值宏提供默认值，功能覆盖率存在性宏以未定义表示默认关闭。
- interface/connect-time 静态参数统一归入宏参数控制，不再单独散落为 plus、testcase 或 env cfg 临时入口。
- 不应把编译期宏散落在 sequence、agent、driver、monitor 或 testcase 内部。
- 宏文件只管理编译期参数，不承担 runtime 配置职责。

### 2.4.1 功能覆盖率模块开关

功能覆盖率模型和 bind 属于编译期结构，由 `memblock_compile_params.svh` 统一引入本地编译配置；不增加 `memblock_env_cfg`、`user_ctrl` 或 runtime plus 镜像。

| 宏 | 默认行为 | 控制范围 |
|---|---|---|
| `MEMBLOCK_FCOV_VECTOR_US_EN` | 未定义，关闭 | `env/fcov/vector_unit_stride` 模型及 bind |
| `MEMBLOCK_FCOV_LOAD_UNIT_EN` | 未定义，关闭 | `env/fcov/load_unit` 模型、bind、SVA 空壳 |
| `MEMBLOCK_FCOV_STORE_UNIT_EN` | 未定义，关闭 | `env/fcov/store_unit` 模型、bind、SVA 空壳 |
| `MEMBLOCK_FCOV_DTLB_EN` | 未定义，关闭 | `env/fcov/dtlb` 全部五类模型及 18 条 bind |

本地个人编译配置使用 ignored 的 `cfg/user_compile_cfg.local.svh`，公共模板使用 `cfg/user_compile_cfg.local.default.svh`。Makefile 的 `ensure_user_compile_cfg_local` 仅在个人文件缺少时复制模板；模板不定义任何模块宏。模块宏必须与 `fcov=on` 产生的全局宏 `MEMBLOCK_UT_FCOV` 同时开启才生效，定义为 0 仍表示开启。

本地开启示例：在个人编译头加入 `` `define MEMBLOCK_FCOV_DTLB_EN ``，然后运行 `make eda_run tc=tc_sanity mode=fcov_local fcov=on`。回归脚本对应 `--compile --fcov`；`--coverage` 仍只控制代码覆盖率。本地宏变化必须重编，不能只改配置后直接运行旧 `simv`。详细目录和操作见 `mem_ut/ver/ut/memblock/env/fcov/README.md`。

### 2.4.2 局部模块 RM/check 开关

新增、调整或评审局部模块 RM/check 宏时，必须优先阅读 [RM 分析与构建规则](mem_ut_rm_analysis_build_rule.md)。

当前 DTLB 实现使用 `MEMBLOCK_RM_DTLB_EN`，默认未定义、关闭。它统一隔离
`mem_ut/ver/ut/memblock/subenv/subenv_dtlb/dtlb_rm` 下的模型、monitor、bind、辅助类型，
以及顶层 RM 的标量 Load/Store 异常证据、提交比较和写回 X/Z 检查。
公共模板只提供注释示例；个人编译头保留未定义即可沿用原环境。
该开关独立于功能覆盖率，不要求 `fcov=on`；定义为 `0` 仍表示开启，关闭时应删除或注释定义并重新编译。

每个新建局部模块使用一个 `MEMBLOCK_RM_<MODULE>_EN` 存在性宏，默认未定义。它控制
`mem_ut/ver/ut/memblock/sub_env/<module>_env` 下的整套专属模型、monitor、interface、白盒检查、断言、bind，
以及对应的 package 依赖、主 env 声明、构建、配置引用和连接；关闭时不能残留 DUT 内部层次引用或组件依赖。

宏统一登记于 `cfg/memblock_compile_params.svh`，个人启用仍通过 ignored 的
`cfg/user_compile_cfg.local.svh`；公共模板 `cfg/user_compile_cfg.local.default.svh` 仅添加注释示例，
默认不定义。定义为 `0` 仍表示开启，关闭须取消定义；修改后必须重编。

整套组件存在性不增加 env cfg、`user_ctrl` 或 runtime plus 镜像，不依赖 `MEMBLOCK_UT_FCOV` 或
`fcov=on`。实际运行期行为配置按原分类管理，但不能绕过模块宏创建组件。
这里仅登记后续建模的宏管理约定，不表示已经实现具体模块或宏。

### 2.5 L2TLB 参数当前分层

V2 L2TLB responder 的结构参数与 runtime 行为参数必须分开管理：

- `MEMBLOCK_DUT_L2TLB_DFILTER_SIZE`、`MEMBLOCK_DUT_L2TLB_FLUSH_HOLD_CYCLES` 是 compile-time DUT 结构/时序合同，只在 `mem_ut/ver/ut/memblock/cfg/memblock_compile_params.svh` 定义，并由 `memblock_dispatch_types.sv` 暴露 typed localparam。
- `MEMBLOCK_L2TLB_MAX_OUTSTANDING`、`MEMBLOCK_L2TLB_RESP_REORDER_EN`、`MEMBLOCK_L2TLB_RESP_MID_LATENCY`、`MEMBLOCK_L2TLB_RESP_LONG_LATENCY`、三个 `MEMBLOCK_L2TLB_RESP_*_WT` 和 `MEMBLOCK_L2TLB_IDLE_STOP_CYCLE` 是 runtime response 调度参数，统一经过 `env/plus.sv -> seq_csr_common -> getter`。
- `MEMBLOCK_L2TLB_PPN_REUSE_EN=0`、`MEMBLOCK_L2TLB_PPN_REUSE_HISTORY_SIZE=5`、`MEMBLOCK_L2TLB_PPN_REUSE_WT=40` 是 runtime PPN reuse 参数。只有 `EN=1` 时 responder 才在真实 response completion 收集最近 `M` 个 record，并只在新的 4KB miss build 前按 `WT` 尝试复用 valid PPN；它们不改变连接、TLB key、CSR 真值或 DUT 物理容量。`M` 必须位于 `1..256`、`WT` 必须位于 `0..100`，校验与读取同样统一经过 `seq_csr_common` getter。
- `MEMBLOCK_L2TLB_MIN_LATENCY`、`MEMBLOCK_L2TLB_MAX_LATENCY` 已删除，不得在 preset cfg、getter、历史迁移入口之外重新出现；历史文档应注明以当前 V2 L2TLB execution plan 为准。

### 2.6 CSR sequence 参数当前分层

CSR 参数统一经过以下读取链：

```text
env/plus.sv 解析 runtime plusarg
  -> seq_csr_common::load_from_plus() 复制到 memblock_csr_sequence_cfg_t
  -> seq_csr_common::check_csr_sequence_cfg() 在首包前统一校验
  -> initial/dynamic randomizer 按值拷贝只读使用
```

当前 `MEMBLOCK_CSR_*` 共 110 项，分组如下：

| 分组 | 数量 | 参数范围与用途 |
|---|---:|---|
| control marker 调度 | 3 | `MEMBLOCK_CSR_CONTROL_ENABLE/MIN_INTERVAL/MAX_INTERVAL`，控制 AUTO 主表 CSR marker 生成，不控制 CSR driver mode。 |
| initial profile | 31 | `MEMBLOCK_CSR_INIT_*`，覆盖 SATP/VSATP/HGATP mode、ASID/VMID 范围、MXR/SUM/VMXR/VSUM 和 priv context 候选。 |
| 静态 enable allowlist | 26 | 13 个允许随机 enable 各有 `_0_WT/_1_WT`；其它 17 个 action/payload/unused enable 固定为 0，不建立 plusarg。 |
| dynamic profile | 37 | 六个 `MEMBLOCK_CSR_CHANGE_*_ENABLE` 加 ATP mode/ID、权限与 priv context 候选；关闭组复制 committed state。 |
| PMP/PMA profile | 13 | exception enable/base/range，以及 PMP R/W/X、PMA C/ATOMIC 各自 `_0_WT/_1_WT`。 |

参数约束：

- 每个随机候选都必须有唯一对应的权重参数；固定 PPN、完整 CSR 静态 payload、trigger idle、action idle 和 protocol idle 不建立 plusarg。
- 权重必须非负；参与求解的 pair/triple 不能全 0。ID 范围必须满足 `min <= max`，HGATP VMID 不得超过 14 bit。
- `PMP W -> R` 是联合约束；exception region 必须 4KB 对齐、非空、位于平台 PMEM、与 normal region 不重叠且不越过 48-bit PA。
- `memblock_csr_sequence_cfg_t` 是 `seq_csr_common::init()` 后的冻结值快照。sequence/helper 不直接读取 `plus::MEMBLOCK_CSR_*`，driver/monitor 不读取 plus。
- `default.cfg` 中新增 CSR profile 必须保持旧场景无行为变化；完整配置只由 `tc_memblock_csr_random_config.cfg` 和 `memblock_csr_random_config_vseq` 启用。
- 专项 cfg 的 `INIT_PRIV_VIRT` 与 `CHANGE_PRIV_VIRT` 当前固定为 0，因为现有 AUTO 主表预建 TLB map 尚未为动态 stage-2 context 注册对应 entry；U/S/M 候选仍参与 `PRIV_CONTEXT` 组。

### 2.7 校验函数命名规则

后续新增合法性检查、模式一致性检查或上下文一致性检查函数时，函数名必须带
`check_` 前缀。

适用场景包括：

- CSR/runtime 状态与接口字段一致性检查
- opcode/fuOpType 推导结果与 DUT monitor 字段一致性检查
- L2TLB req `s2xlate` 与 runtime CSR、`hyperinst` 语义一致性检查
- 参数取值范围、权重组合、模式组合的合法性检查

`check_` 函数只表达校验或诊断，不承担构造 key、插入表项、修改 runtime 状态或驱动
interface 的职责。构造、填充、插入、驱动类函数继续使用 `make_`、`build_`、
`fill_`、`insert_`、`drive_` 等动词，不使用 `check_`。
