# MemBlock V2 S05：CAS.Q 配对发射与 STD1 行覆盖计划

## 1. 专有名词与抽象功能说明

| 英文术语 | 中文含义 | 代码落点与例子 |
| --- | --- | --- |
| CAS.Q | 128 位原子比较并交换 | 一条指令有两个地址片和四个数据片 |
| STA / STD | 访存地址 / 数据发射物理通道 | 物理 STD1 可以接收逻辑片 0、2 或 1、3 |
| IQ / slot | 发射队列 / 逻辑分片标签 | 标签来自 fuOpType[8:6]，与物理端口编号无关 |
| RM / CHECK_STORE | 参考模型 / 最终写效果检查 | 核对采样输入、两个旧值写回和最终内存 |
| epoch / UID | 执行代次 / 主表逻辑指令身份 | 拒绝把旧代次的握手作为新一次发射 |
| URG / Line | 覆盖率报告工具 / 生成 RTL 行覆盖 | 核对 AtomicsUnit.sv:600/604/608/612 |

DUT：V2 015cc225bb165353b4deab0673ba0fbfe4643587。独立审核：`~/.tmp/atomic_sta1_coverage/std1_independent_review.md`。两组互补配对得到批准，全量固定到 STD1 不在批准范围内。

## 2. 激励选择与构造

解码顺序上传四个同组 CAS.Q 微操作，映射数据标签 1、0、3、2。NewDispatch 根据 STA IQ 占用排序后交错选择；Scheduler 去掉 decode uopIdx 偶数的 STA 入队，保留同编号 STD 入队。因此同组内两个地址片走相同 STA，数据标签 0、2 与该 STA 使用相同物理编号，1、3 使用另一编号。整核在两条 STA IQ 同占用时首选 STA1；若前置普通 Store 的地址等待老 Load 而占住 STA1，则可在 CAS.Q 路由选择时首选 STA0；已选定的结果在等待 ROB 清空期间保留。

| 配对开启，地址片物理通道 | STD0 标签 | STD1 标签 | 目标行 |
| --- | --- | --- | --- |
| STA0 | 0、2 | 1、3 | 600、604 |
| STA1 | 1、3 | 0、2 | 608、612 |

复用 `tc_dispatch_real_casq_check_store.cfg`，通过运行参数开启新模式。比较成功用原有 prefill，比较失败用关闭 prefill 的对照；从 RM 日志分别确认是否真正发生。任务检查激励真实握手，并保留默认配置对照。

## 3. 实现职责

- `seq_csr_common::get_amo_std_pipe_index()` 的抽象职责：为已确定操作和逻辑片提供启动配置规定的物理数据通道。新增 `MEMBLOCK_AMOCAS_Q_PAIRED_STD_EN` 默认 0，仅取 0/1；启用需要两个 STA 和两个 STD。关、非 CAS.Q 时返回 0；开且为 CAS.Q 时，逻辑片 0/2 返回原 STA 编号，1/3 返回另一编号。
- `route_atomic_target_slots()` 的抽象职责：将单条原子的合法分片拆为后续可发射项。入队时冻结物理通道，维持原一片一次发射、地址片同一 STA、重试保持及 slot mask；普通 Store 不经过此路径。
- `is_issue_item_state_eligible()` 与 `mark_atomic_issue_snapshot()` 的抽象职责：校验候选通道与真实发射状态。复用同一个通道选择规则，将原 STD0 定值校验改为期望通道相等，代次和队列校验维持原样。

## 4. 验收与协同支持

RM 输入监视中的 `observer_atomic_std_sample_matches()` 的抽象职责：比较实际 STD 握手和其冻结的目标数据片身份。RM 适配仅传入共同规则选定的期望物理通道，保留 ROB、标签、数据和执行代次检查；本计划不改变 RM 的业务模型或 CHECK_STORE 的判断算法。用既有覆盖测量报告核对直属 AtomicsUnit 实例四项各 1/1；本计划不增设覆盖模型。保留默认、STA0 配对、STA1 配对的可追溯 PASS 和实际物理发射证明。

## 5. 执行结果

真实 DUT 专项 6/6 PASS，两组地址端口选择合计四条目标 Line 均从 0/1 转为 1/1。保持原向量和其他行排除口径。
受控软件自测在当前与实现前的可执行文件均出现同样的 CSR 监视采样错误，未纳入覆盖，详见实现复查。
