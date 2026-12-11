# MemBlock V2 原子 STA 通道实现审查

## 1. 范围

### 术语与抽象功能说明

| 英文术语 | 中文含义 | 代码落点 | 示例 |
|---|---|---|---|
| STA、STD、LDA | 地址发射、写数据发射、Load 类写回通道 | issue scheduler、MemBlock 写回 | STA1 发地址，STD0 传写数据，LDA0 收结果 |
| lane、slot | 物理通道、指令内部拆分编号 | `issue_pipe_index`、`uop_index` | CAS.Q 地址 slot 0/2 均从 STA1 发 |
| owner、barrier | 独占原子执行窗口的事务、限制其他指令发射的屏障 | `active_atomic_barrier_uid` | 其他反馈不能占用这个事务的反馈计数 |
| ROB key、epoch | ROB 环回位与索引、一次有效握手的代次 | `rob_key`、`issue_epoch` | 两片 CAS.Q 同 ROB、不同 slot/epoch |
| RM、CHECK_STORE | 参考模型、最终内存效果检查 | `memblock_rm.sv` | 异常 AMO 检查零写效果 |
| VDB、URG | VCS 覆盖率数据、生成逐行报告的工具 | `cov/simv.vdb` | STA1 的状态更新显示 1/1 |

[已执行方案](../../plan/do/memblock_atomic_sta_lane_formal_plan_20261211.md)。测试框架基线 `08e8cda5f1`，DUT `015cc225bb165353b4deab0673ba0fbfe4643587`。原实现只给原子地址选择 STA0；本次允许固定选择 STA1，多个地址片保留一个物理来源，使反馈、写回及内存检查继续闭环。

## 2. 变更逐项核对

下表路径相对于 `mem_ut/ver/ut/memblock`。第三列先描述对外职责，末列按源码顺序说明内部逻辑及副作用。

| 文件 / 位置 | 原逻辑 | 抽象功能描述 | 中文伪代码与副作用 |
|---|---|---|---|
| `env/plus.sv`、`seq/plus_cfg/default.cfg` | 无配置入口 | 提供默认兼容的通道配置 | 声明和加载带默认值 0 的整型参数；公共 cfg 同样登记 0。 |
| `seq/base_seq_help/seq_csr_common.sv` 初始化、`apply_runtime_resource_limits`、`get_amo_sta_pipe_index` | 仅校验普通 STA 发射资源 | 一次冻结并公开原子物理通道 | 初始化读取非负整数；资源检查拒绝大于 1 或达到物理端口数的索引；读取者确认配置初始化后取得索引。普通发射宽度不参与该判断。 |
| `seq/base_seq_help/issue_queue_scheduler.sv`：`route_atomic_target_slots`、`is_issue_item_state_eligible` | 入队固定 0，拒绝非零通道 | 把原子地址/数据片送到合法队列 | 原地址 slot 和数据 slot 的生成规则保持；地址取冻结配置，数据固定 0。筛选时地址检物理范围、数据检 STD0，屏障 owner 与 exact queue 身份仍必须同时成立。 |
| 同文件 `select_issue_candidates`、`mark_issue_fire` | 挑选和重试时覆盖通道为 0；握手不保存物理通道 | 保持已选通道并登记有效握手 | 选 held 片或按原先排序挑出新片后不再改其通道。握手将通道传给原子快照；快照拒绝时不推进片状态；成功后置已发位、记日志、保留原有候选删除和完成判定。 |
| `seq/base_seq_help/status_transaction.sv` 初始化；`common_data_transaction.sv`：`clear_atomic_owner_runtime`、`mark_atomic_issue_snapshot` | 仅保存各片代次及地址片顺序 | 保持一次原子执行的地址来源和反馈顺序 | 新状态初始化、清理都置 0，是否有效由已发地址数判断。登记片前校验地址在范围内、后续地址片与首片同路、数据片为 STD0；保留首片翻译登记。首地址握手写物理来源，随后推进已发顺序及代次。 |
| `seq/base_seq_help/dispatch_monitor_event_adapter.sv`：`attach_atomic_sta_feedback_snapshot` | 先拒绝非端口 0 的反馈 | 按实际发射通道给慢反馈归属 | 先取有效 owner 与未消费的地址片；非该端口返回普通 SQ 路径；该端口继续检查 hit，输出已存 UID、slot、epoch。 |
| `seq/base_seq_help/writeback_status_handler.sv`：`handle_atomic_feedback_event` | 按原 slot/epoch 消费 | 暴露本次消费反馈的真实物理来源 | 维持原资格与顺序检查，成功日志附上实际端口。 |
| `env/src/memblock_rm/memblock_rm.sv`：`observer_check_atomic_issue_monitor` | 实际原子 STA 只接受端口 0 | 独立观察并校验顶层实际输入 | 只有识别到真实原子握手时才读取期望通道；用配置约束实际端口，并同时检查 ROB、操作码、slot 及 required mask。合法片继续缓存 pdest 以核对 LDA0 写回。STD0 和架构检查没有改动。 |

重试保持原 held 片，清理仍从原有原子运行状态入口进行。本变更没有增加队列扫描、提交等待或 RM 与 scheduler 间的控制依赖。慢反馈本身不携带足以重新建立任意 owner 的指令身份；仍依赖既有单原子窗口。

## 3. 与 plan 不一致的实现

行为与执行前方案一致。URG 用例过滤采用 VCS 实际输出的完整 test 路径（短 test 名未匹配），不影响 RTL 或仿真。首次自动 URG 步骤非零的记录保留，复查以 `urg_amoadd_sta{0,1}_fixed` 为准。

## 4. Plan 未说明但实现补充的细节

存储首片实际发射通道、检查后续片同路、用已发数表示字段有效、按实际端口输出调试日志，均与计划保持一致；没有隐式接受新调度模式。

## 5. 验证结果

VCS 编译成功。以下六项远端仿真的各自 RC 均为 0，且 UVM 检查通过。原始记录目录：
`/nfs/home/lixiangrui/.tmp/memblock_atomic_sta_lane_20261211.BJw9bc`。

| 用例 | seed | 结果 |
|---|---:|---|
| `basicTest / virtual_base_sequence` | 363706810 | PASS |
| `tc_dispatch_real_smoke` | 363706811 | PASS |
| AMOADD.D 默认 STA0 | 363706809 | PASS；实际 STA0 发射、STA0 反馈及 LDA0 写回；目标 Line 0/1 |
| AMOADD.D 配置 STA1 | 20505005 | PASS；实际 STA1 发射、STA1 反馈及 LDA0 写回；CHECK_STORE 比较通过；目标 Line 1/1 |
| CAS.Q 配置 STA1 | 666666 | PASS；4 条 CAS.Q 的 slot 0/2 及对应两次反馈都在 STA1，各产生 LDA0 两次写回；CHECK_STORE 通过 |
| 非对齐 AMO 配置 STA1 | 1472279988 | PASS；异常 0x40 与 RM 一致；CHECK_STORE 记录 0 项写效果 |

目标为 `top_tb.U_MEMBLOCK` 中 `build/rtl/MemBlock.sv:8026` 的 `inner_state <= 2'h2;`。专项仅用于目标行对照：两个实验是不同 seed，波形已独立确认真正切换的是地址物理端口；专项 VDB 编译宏与历史全量基线不同，不用它直接计算累计总分。

独立方案评审发现并修订 RM 原先硬编码 STA0 的遗漏，修订后复核通过；实现独立复核无阻塞。未验证随机选择 STA 通道，因为该参数按每次运行固定。没有做主分支合并或远端推送。
