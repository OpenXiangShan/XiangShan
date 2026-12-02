# TIP（Time-Proportional Instruction Profiling）归因核心设计

本文说明将 TIP 的逐周期指令时间归因机制接入香山 ChiselMap 的候选设计。当前归因核心是独立的 Chisel 模块，尚未连接到 V3 生产 ROB，也没有实现 CSR、PMU 或 Linux `perf` 接口。本文讨论的是待集成设计，不代表当前 ChiselMap 报告已经采用 TIP 统计口径。

## 1. 目标与数据流

TIP 的目标是把程序执行期间的每个周期归因给一条指令。它与“指令从进入流水线到提交经历了多少周期”的 latency 统计不同：多个指令的 latency 可以重叠，而 TIP 对每周期只分配固定总权重。

候选数据流如下：

```text
ROB、提交和异常事件
  → 事件适配层提供准确的 PC 与责任信息
  → TipCounter 将周期分类并计算权重
  → ChiselMap 按 (hart, pc, category) 累加
  → CSV/TXT 导出及后续符号化分析
```

ChiselMap 只负责按 key 聚合。TIP 归因器负责判断周期类别、选择 PC 并给出本次增量。

### 与当前 ROB ChiselMap 统计的区别

当前 V3 的 ROB 统计和 TIP 候选都使用 ChiselMap 按 PC 聚合，但归因规则不同：

| 统计项 | 当前 ROB ChiselMap | TIP 候选 |
|---|---|---|
| 触发时机 | 代表槽位提交时记录提交计数和延迟；队头满足等待写回条件时逐周期计数 | ROI 内每周期分类；每个周期的权重必须被归因或记为未分配 |
| 统计值 | `PC`/`PCRobHead` 是次数；`PCLatency` 是提交时计算的阶段时间差之和；阻塞表是队头等待写回的周期数 | Computing、Stalled、Flushed、Drained 各类别分得的周期权重 |
| PC 选择 | 提交/延迟使用压缩 ROB 的代表槽位 PC；阻塞使用 ROB 队头 entry 的代表 PC | 目标是使用真实架构指令 PC：提交 lane、最老有效 head 或精确 flush owner |
| 结果含义 | latency 区间可能互相重叠；队头阻塞表只计特定写回等待条件 | 将每周期权重分配到指令类别，类别和未分配项应满足周期守恒 |

当前 `PCRobBlock` 和 `PCRobUopBlock` 在 V3 中使用相同的写回未完成判定。它们不是 TIP 的 Flushed/Stalled 分类，也不能相加当作两类独立原因。当前报告的 `PCLatency` 同样不是 TIP：它在代表槽位提交时汇总时间戳差，不能解释为程序总时间的互斥分摊。

因此，现有 ChiselMap 可以提供对照数据和聚合基础，但不能仅通过改变输出表名就变成 TIP。TIP 需要新增逐周期分类逻辑，并由适配层提供准确的提交集合、最老指令 PC、flush owner 和统计边界。V3 压缩 ROB 目前无法直接保证这些输入都是精确架构指令级信息；在解决该适配问题前，TIP 候选不能代表当前 ROB 的真实归因结果。

## 2. 事件接口契约

候选模块接口为 `TipCounter(width, pcWidth, hartWidth, tableName)`。适配层必须提供符合下表语义的输入：

| 输入 | 要求 | V3 接入时需要核实的来源 |
|---|---|---|
| `hart` | 核编号 | `io.hartId` |
| `commit(i)` | 本周期真正提交的架构指令 PC，按程序顺序排列 | `commitSlotValid`/`commitDebugUop` 只有压缩槽位代表信息，不能直接视为精确架构指令集合 |
| `head` | ROB 非空时最老的有效在途指令 PC；包括 refill 后的有效队头 | 结合 `deqPtr`、`debug_microOp`、压缩 half 和有效位判断 |
| `empty` | 逻辑 ROB 为空，不把恢复期间的失效旧 entry 当作有效指令 | 结合 empty 状态和恢复状态核实 |
| `commitFlush(i)` | 提交项携带的、确实会导致 ROB 排空的冲刷责任标志 | 冲刷元数据需要随完整 ROB 身份保存并读取 |
| `exceptionOwner` | 本周期精确异常对应的责任 PC | 依据精确异常位置确定，不能直接使用任意 `io.redirect` |
| `clear` | ROI/统计边界；硬件归因状态与宿主累计 map 同步清理 | 需要 emulator warmup/ROI 边界协议 |

不能把任意 redirect 当成 flush owner。年轻分支发现错预测时，更老指令可能仍在正常执行；若立刻把这些周期都记给该分支，会把被更老有效工作隐藏的时间误算成分支 penalty。也不能只用 ROB 环形数组下标比较指令身份，而忽略指针回绕标志、half 和有效状态，否则槽位复用后可能归到陈旧 PC。

## 3. 周期分类和归因规则

每周期按以下优先关系分类：

| 类别 | 条件 | 归因方式 |
|---|---|---|
| Computing | 本周期有提交 | 在提交指令间平分一个周期的总权重 |
| Stalled | 无提交且 ROB 非空 | 将一个周期归给最老的有效在途指令 |
| Flushed | 无提交、ROB 为空且有有效 flush owner | 将一个周期归给冲刷责任指令 |
| Drained | 无提交、ROB 为空且没有 flush owner | 暂存周期数，待 PC 可知时补记给 refill 后的首条指令 |

### 3.1 Computing 的整数精确分摊

设最大提交宽度为 `W`，定义 `S = lcm(1, 2, ..., W)`。若一个周期提交 `n` 条指令，每条指令增加 `S/n` 个 `cycleUnits`。因此每周期总增量恒为 `S`，不需要浮点运算，也不会因整数除法产生舍入误差。

例如 `W=4` 时 `S=12`：提交 2 条时每条加 6，提交 3 条时每条加 4。导出后需用 `cycleUnits / S` 换算为周期；不能把 `cycleUnits` 直接标成 cycles。`S` 需要随配置一并提供给结果解释工具。

### 3.2 Stalled

无提交而 ROB 非空时，将当前周期权重 `S` 加给最老的有效在途指令。这个类别表示“最老指令阻止提交期间”的时间，不说明根因。若要进一步区分 cache、TLB、依赖或序列化等原因，必须增加有可靠事件来源的分类，不能只根据指令类型推断 cache miss。

### 3.3 Flushed 与 OIR

归因核心保留最近提交或精确异常的责任信息，可视为 OIR（Outstanding Instruction Record）。普通提交时，候选使用本周期最年轻的有效提交 lane 更新该记录及其 flush 标记。精确异常优先更新 OIR，即使同周期还有更老指令提交：当前周期的 Computing 权重仍分给提交指令，后续 ROB 排空时的 Flushed 权重则归给精确异常指令。异常 owner 可在当周期旁路使用，不必等待寄存器更新。

目前分支冲刷、异常及其他冲刷都归入同一个 `Flushed` category；更细分类需要适配层提供可靠区分信号。

### 3.4 Drained 与延期归因

ROB 为空且没有 flush owner 时，前端空窗周期暂时没有可归因 PC。候选将这段长度存入 `pending`，不伪造 PC。有效队头重新出现时，向该 PC 的 `Drained` category 补记 `pending × S`，再清零 pending。补记可以与 refill 当周期的 Stalled 或 Computing 增量同时发生，因此需要独立输出 lane。

若仿真在 refill 前结束，pending 仍未分配给 PC。最终集成必须导出这部分 `Unassigned` 权重，不能丢弃或记给 PC 0。

## 4. 候选硬件结构

候选模块以 `Vec[Valid[PC]]` 接收提交事件，另接 head、empty、flush/exception owner 和 clear。它保存 OIR 与 pending 两类跨周期状态，并通过多个 ChiselMap lane 同周期输出归因结果：

- `0 .. width-1`：每条提交指令一个 Computing lane；
- `width`：Stalled 或 Flushed lane；
- `width+1`：refill 时结算旧 pending 的 Drained lane。

输出 key 为 `(hart, pc, category)`，value 为 `cycleUnits`。表按 `cycleUnits` 排序。边界 `clear` 周期不产生 map 增量，并清除 OIR 和 pending。宿主 C++ map 也必须在同一边界清空；只关闭运行期开关不会自动清理归因器寄存器。

候选实现用断言检查 pending 递增溢出、pending 到 cycleUnits 的乘法范围，以及 ROB 非空但既无 head PC 又无提交时违反输入契约的情况。这些断言无法替代适配层对 PC 身份正确性的验证。

## 5. V3 接入风险与边界

V3 压缩 ROB 的一个 half 可能代表多条架构指令，而现有 debug 信息并不保留每条原始 PC。严格的逐架构指令 TIP 至少需要以下方案之一：

1. 在验证配置中关闭 ROB 压缩及相关 fusion，并确认每个事件 lane 对应一条架构指令；
2. 扩充元数据保存路径，恢复真实提交集合、每条原始 PC 及程序顺序。

仅按现有代表槽位接入，只能形成 slot-based TIP-like profile，必须明确标注，不能因周期权重守恒就称为精确的逐指令 TIP。

适配层还要在压缩 entry 中选择真正最老的有效 half：former 已完成或提交而 latter 仍在途时，不能固定归给 former。恢复期间的 `entries.valid`、写回状态、完整 ROB 指针身份也要核实。

## 6. 验证与验收

接入 V3 前应覆盖：

- 2、3、4 条同时提交时权重分别正确；同 PC 多 lane 合并正确；
- 非空停顿 N 周期全部归给真正最老的有效指令；
- 更老有效工作隐藏分支恢复延迟时，不错误累计 Flushed；
- ROB 空 flush N 周期归给正确 OIR，精确异常当周期旁路及异常/提交并发优先级正确；
- drain 后 refill 只补记一次，且 refill 可与提交同周期发生；
- redirect、异常、half 变化、ROB 指针回绕及槽位复用不会使用陈旧 PC；
- reset、ROI clear、warmup、运行期开关，以及仿真在 pending drain 状态结束时的处理正确；
- 每个 hart 满足守恒：`Computing + Stalled + Flushed + Drained + Unassigned = S × ROI cycles`。

先验证归因核心，再双路接入小程序，与可靠参考事件/日志逐项比对。周期总量守恒是必要条件，但还要核对周期是否分配给了正确 PC。只有事件契约、守恒和真实 PC 归因都通过后，才考虑默认接入。

候选模块的开发阶段曾通过独立定向 RTL/DPI/C++ 测试，覆盖 9 个周期、108 个 cycleUnits、四种类别、异常与提交并发及 clear 边界。该测试 harness 未随本文提交；这些结果不证明 V3 ROB 适配、warmup 集成或完整 TIP 系统已经完成。若需要复现，应将测试 harness 和依赖说明作为单独、可审查的测试内容提供。

## 7. 后续扩展

可先按 `(hart, pc, category)` 聚合，再离线符号化并合并到函数级。调用栈火焰图需要动态调用/返回或可靠栈回溯信息；普通 PC 热点不能还原调用栈。采样版还需设计周期权重、采样策略、pending 导出和溢出处理，再评估 CSR、PMU 或 Linux `perf` 接口。
