# MemBlock V2 原子地址 STA 通道选择

## 1. 定位、专有名词与抽象功能说明

| 名词 | 本处含义和示例 |
|---|---|
| STA / STD / LDA0 | 原子地址入口、原子操作数入口、共享的第 0 路 Load 写回。选择 STA1 后仍从 STD0 送数据、LDA0 收结果。 |
| lane / slot | lane 是物理端口编号；slot 是指令内部片编号。AMOCAS.Q 的地址 slot 0 和 2 可都走物理 STA1。 |
| UID / ROB key / issue epoch | 软件事务号、硬件 ROB 标识、每片握手代号。慢反馈按已发片顺序归属，不用仅作非拥有快照的原子 SQ 索引认领。 |
| barrier / held piece | 单原子发射屏障和等待握手的冻结片。ready 为低时保留同一片和通道。 |
| cfg / RM / CHECK_STORE / VDB | 运行配置、参考模型、内存结果检查、覆盖率数据库；配置控制激励，RM 检查架构结果，URG 从 VDB 核对具体 Line。 |

范围是固定选择物理 STA0 或 STA1，并沿用原子单事务屏障及检查。基线是测试分支 08e8cda5f1 和本轮覆盖 RTL 015cc225bb。默认行为与既有配置相同；不模拟后端的动态队列负载排序，也不改 RTL、STD 通道或写回。

## 2. 配置与主流程

新增运行参数 MEMBLOCK_AMO_STA_PIPE_INDEX，默认 0，取值 0 或 1，并严格小于 MEMBLOCK_DUT_STA_PIPE_NUM；越界报错，不截断。运行期的普通 STA 每拍候选数量与原子物理通道选择是独立量。本参数经 plus 的声明和读取、seq_csr_common 初始化与集中资源校验、getter 进入 scheduler；登记 default.cfg 和参数管理文档。用例复用已存 cfg，以运行期 plusarg 启用 STA1，不复制配置。

发射流程：原子入队时选定 STA 物理通道 → 单原子屏障挑选并冻结一片 → 现有 driver 发送目标端口 → 真实 valid/ready 时记录 UID、片号、issue epoch 和实际 STA 端口 → 反馈适配器检验同一端口 → 既有 LDA0 写回、提交、RM 内存效果检查。

## 3. 关键函数

### seq_csr_common 初始化及 apply_runtime_resource_limits

抽象功能描述：冻结本次测试的物理地址通道。

源码级伪代码：`amo_sta_pipe_index = get_non_negative_int(plus::MEMBLOCK_AMO_STA_PIPE_INDEX); if (index > 1 || index >= DUT_STA_PIPE_NUM) fatal;`

中文伪代码：读取本次默认或覆盖参数，经既有非负整数校验后存入静态配置。资源校验拒绝不支持的物理通道。不调整普通 STA 发射数量。

### get_amo_sta_pipe_index

抽象功能描述：供发射和被动检查读取冻结配置。

源码级伪代码：`check_initialized(); return amo_sta_pipe_index;`

中文伪代码：先确认本次配置完成初始化，然后返回相同索引。

### route_atomic_target_slots

抽象功能描述：把原子指令拆为地址和数据候选项。

源码级伪代码：`item.issue_pipe_index = target == STA ? get_amo_sta_pipe_index() : 0;`

中文伪代码：沿用原来的地址 slot 0/2、数据 slot 清单及已发过滤。遇到未发片，建立包含事务身份的候选，填写地址选择或固定 STD0，然后入队。

### is_issue_item_state_eligible

抽象功能描述：核验候选仍归本次有效原子事务。

源码级伪代码：`port_ok = target == STA ? index < DUT_STA_PIPE_NUM : target == STD && index == 0; return existing_owner_and_queue_checks && port_ok;`

中文伪代码：保留既有活跃屏障、事务代次及精确队列身份检查。地址片检查物理范围，数据片检查端口为 0，拒绝其他目标。

### select_issue_candidates

抽象功能描述：选出本拍唯一允许发出的原子片，或重试冻结片。

源码级伪代码：`selected = held_or_selected_queue_item; preserve selected.issue_pipe_index;`

中文伪代码：如有冻结片先检查仍可发，按其目标返回。否则保留现有排序和 STD 优先策略、CAS.Q slot 0 先于 2 的约束，选中的片保留队列索引后冻结。

### mark_issue_fire

抽象功能描述：接收驱动器的真实握手记账。

源码级伪代码：`mark_atomic_issue_snapshot(uid, target, slot, item.issue_pipe_index, issue_epoch);`

中文伪代码：在原来的身份、代次、已发检查通过后，把握手 item 的实际通道传给快照函数。快照失败停止本片记账，成功沿用原逻辑。

### mark_atomic_issue_snapshot

抽象功能描述：记录已握手片与其反馈关联。

源码级伪代码：`validate port; require same STA port after first STA fire; existing snapshot; status.atomic_sta_issue_pipe_index = pipe on STA;`

中文伪代码：地址片检查端口范围，已有地址片时核对同一 lane；数据片限制为 STD0。首片仍执行现有翻译上下文登记。通过后沿用片号和代号留档，记录实际地址 lane；用地址已发数表示 lane 有效。

### status_transaction 初始化及 clear_atomic_owner_runtime

抽象功能描述：让每次新事务与原子状态清理恢复空状态。

源码级伪代码：`atomic_sta_issue_pipe_index = 0; atomic_sta_fire_count = 0;`

中文伪代码：在现有初始化和原子运行清理点将新增字段清零。屏障和重发边界不变。

### attach_atomic_sta_feedback_snapshot

抽象功能描述：将真实 STA 慢反馈认领为下一个已发原子片。

源码级伪代码：`if (!active || !peek_next_atomic_feedback(...)) return false; if (raw.port_id != recorded_pipe) return false; attach existing UID/slot/epoch;`

中文伪代码：先复用活跃 owner 与下一个已发片查询；只有反馈物理端口与其一致才认领，保留原 hit 和身份检查。其他端口流入原先普通 SQ 反馈处理。

### handle_atomic_feedback_event

抽象功能描述：消耗已认领的慢反馈并留下证据。

源码级伪代码：`existing validation and record_atomic_feedback; report observed wb_event.port_id;`

中文伪代码：沿用原始校验，再按 slot、代次消费反馈，成功日志附加实际反馈端口。

### observer_check_atomic_issue_monitor

抽象功能描述：独立核对 DUT 真实输入，维护后续 LDA0 结果身份。

源码级伪代码：`expected_pipe = seq_csr_common::get_amo_sta_pipe_index(); reject actual_pipe != expected_pipe;`

中文伪代码：在现有两个 STA 的有效握手采样上，用冻结配置替代固定零；仍独立核对 ROB、操作码和 slot，保存 pdest 供后续写回核对，并记录通过的 STA 握手证据；STD0 校验和架构 RM 不改。

## 4. 验收与提交

1. 编译一次，默认 basicTest/virtual_base_sequence、真实 dispatch smoke 和 AMOADD.D 默认 STA0 验证兼容。
2. 复用 AMOADD.D、AMOCAS.Q、非对齐 AMO 既有 CHECK_STORE cfg，以 STA1 运行。用 driver 真实握手记账、实际 STA1 反馈、LDA0 写回及 RM 结果核对；CAS.Q 要看到两个 slot，异常用例不产生正常写效果。若运行失败保留证据并明确归因。
3. 开启代码覆盖率，单独提取 STA1 AMOADD.D 的 URG Line 报告；核对 MemBlock.sv 中 STA1 来源状态更新（基线行 8026）由 0 变为命中。只使用顶层 agent，不 force RTL。固定 RTL/编译条件，跨批合并先验证映射，不以总体百分比替代逐行证据。
4. 把实测用例与结果登记到真实 DUT CSV；同步 AMO flow、生成实现 review，按执行规则归档并做本地 Git 提交。

## 与初步 plan 差异说明

修改目的：使原子地址的物理通道可选，而且独立验证 DUT 实际接受的通道。以下只列行为差异；实现按第 2～4 节执行。

- seq_csr_common 初始化及 apply_runtime_resource_limits：以前只冻结普通 STA 数量；现在另冻结原子物理索引并独立校验。
- get_amo_sta_pipe_index：以前没有独立的原子通道参数；现在使用此函数获取统一期望。
- route_atomic_target_slots：以前所有候选的通道都置 0；现在只有数据片仍固定为 0。
- is_issue_item_state_eligible：以前统一拒绝非零端口；现在按地址、数据路径分别判断。
- select_issue_candidates：以前复制候选后重置通道；现在不重置，所以等待不会从 STA1 跳回 STA0。
- mark_issue_fire：以前转交 slot 和目标；现在额外转交实际通道。
- mark_atomic_issue_snapshot：以前只保存片序和代号；现在同时保存实际 STA 通道。
- status_transaction 初始化及 clear_atomic_owner_runtime：以前只清理已发片等计数；现在一道清理实际通道。
- attach_atomic_sta_feedback_snapshot：以前只认 STA0；现在认领已真实握手片所在的 STA。
- handle_atomic_feedback_event：以前日志只有片号；现在同步输出反馈通道。
- observer_check_atomic_issue_monitor：以前被动检查仍拒绝 STA1；现在对照配置检验已接受的物理输入。
