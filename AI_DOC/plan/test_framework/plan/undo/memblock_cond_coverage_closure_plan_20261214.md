# MemBlock V2 条件覆盖率激励补齐方案

首轮现有配置独立评审条件通过，对应 C01、C02 的严格 NC、C03a 的正常同缓存行跨 16B 和 C04。通过条件包括冻结实际参数、模式、seed 和目标事务关联证据。适用 RTL 为 `f2145ad6dd8cd2568711123c28ea5859ef1a60f6`。当前方案的条件行来自同版本烟测。

## 术语

| 名词 | 在本方案中的含义与落点 |
| --- | --- |
| Cond / URG / VDB | VCS 的条件覆盖率、生成报告的工具、仿真覆盖数据库。通过 `-cond ids` 取得实例条件和行编号。 |
| cfg / vseq | `seq/plus_cfg` 下现有运行配置及 `basicTest` 在 `main_phase` 启动的场景序列，通过 `cfg` 和 `ts` 选择。 |
| responder / TileLink D | 测试环境对内存或设备访问的响应序列及其返回通道，例如 L2 的 GrantData 或 Uncache 对应响应。 |
| NC / MMIO | 非缓存内存和映射到地址空间的设备访问，`UncacheEntry.sv` 分开写回。 |
| MSHR / AMO / CAS.Q | 缓存未命中状态项、原子操作、128 位比较交换。CAS.Q 用四拍 store data 准备原子请求。 |
| replay / redirect / GPA | 暂不能完成的请求重试、按 ROB 身份取消指令、访客物理地址。翻译 replay 经 DTLB 与既有 responder 关联。 |
| RM / 功能覆盖率 | 独立的参考模型和功能采样模型。验收中保留现行 DUT 检查。 |

## 目标与顺序

1. 以已完成的最新通过用例建立 Cond 原始报告和标量口径，检查 [缺口分析](../../../../analysis/testcase_flow/memblock_cond_coverage_gap_20261214.md) 的 C01–C05 是否仍未命中。
2. 每个目标先找到现有 `basicTest`、`cfg`、`ts` 和合法请求字段。优先用小规模固定入口确认收到目标事务，再扩大随机规模。
3. 仅当现有参数无法产生可重复的事务关联、预置地址或顺序时，提交针对通用缺口的框架继承方案或专用场景设计。涉及源码时，在取得授权后按条件成熟度逐组实施。
4. 不可达或范围外的候选走独立评审。如果后续需要修改排除，按当前构型证明并核对变更前后同一 VDB 的精确分子和分母。

## 激励构建与验证

| 优先级 | 优先现有入口 | 请求、响应和验收证据 |
| --- | --- | --- |
| P1 C01 | `basicTest/memblock_dispatch_real_smoke_vseq` 搭配 `tc_dispatch_real_smoke`。对 `MEMBLOCK_L2_GRANTDATA_DENIED_WT` 与 `MEMBLOCK_L2_GRANTDATA_CORRUPT_WT` 分别用 `0/0`、`100/0`、`0/100`。 | 选择冷 cacheable 地址。L2 响应序列在首次受理请求时固定该缓存行的错误种类。对照 denied 响应及单独 corrupt 响应的实际 D opcode、source 和拍次。 |
| P1 C02 NC | `memblock_dispatch_real_smoke_vseq` 搭配 `tc_dispatch_real_mmu_sv39_strict_nc_100k` 生成 NC。对 `MEMBLOCK_UNCACHE_DENIED_WT` 与 `MEMBLOCK_UNCACHE_CORRUPT_WT` 分别用 `0/0`、`100/0`、`0/100`。 | 先选对齐标量 load，按地址属性和事务身份与 Uncache 响应对齐观察。 |
| 待补证 C02 MMIO | 以混合 Sv39 cfg 为基础，研究显式 `PBMT=2` 的翻译配置与合法 PMA 路由。 | 确认翻译生效并由真实访问进入设备路径，再按三个响应条件对照。 |
| P1 C03a | `tc_dispatch_real_mmu_sv39_pbmt0_non_nc_100k.cfg` 搭配 `memblock_dispatch_real_mmu_sv39_pbmt0_non_nc_vseq`。已有 `MEMBLOCK_BOUNDARY_PROFILE_GEN_EN` 和 `MEMBLOCK_BOUNDARY_CROSS_16B_SAME_LINE_WT` 可集中生成跨 16B、同 cache line 的访问。 | 相同地址族分别发 load/store，保留对齐对照和合法 split 两段。两个请求归到同一指令。重定向子用例采用确定的旧、新 ROB 顺序，由现有控制器取消旧事务。 |
| 待补证 C03b | 先用 C03a 的单条成功结果校对拆分顺序，再核对现有跨 4 KiB 边界生成和两页映射的确定性控制。 | 选定低片或高片，使用两页独立的有效性或权限设定，并核对受理及目标片响应的实际顺序。首轮验证限定在 C03a 的正常拆分。 |
| P2 C04 | `tc_dispatch_real_amoaddd_check_store.cfg`、`tc_dispatch_real_casq_check_store.cfg` 与已注册原子场景 | 对照普通 AMO 与 CAS.Q。使用已有入口保持正确的地址对齐、数据拍数量和顺序，记录每个被接受的数据拍和末拍。 |
| 待补证 C05 | 调查 `memblock_pmm_real_vseq.sv` 中的真实 DUT HGATP 与 HLV/HSV 入口及 L2TLB agent 的请求和应答。 | 暂缓首轮执行。现成 `dtlb_02_guest` 使用局部 DTLB 驱动且禁用共享 L2TLB agent。需先证明通过既有后端 CSR、指令发射和 responder 可以产生 GPA 缺失后的正常请求、匹配应答及同一事务推进，之后提交该组复审。 |

探索过程保存冻结的运行配置、seed、最终日志、运行模式和 VDB。每个目标需要有合法事务驱动证据和相同实例的 URG 行状态，失败运行用于归因。发现预期异常时按既有结果语义和终态检查验收。

已执行 C01 正常冷行对照和 C04 两个原有配置。C01 冷行使用 seed `666666` 与拓扑模式 1，两个条件的正常行均命中。C04 使用 seed `6112026` 与 `6112030`，目标条件行均命中。首轮另有一个合法页故障的对照 seed `2026121401`，两项补数条件在各实例均未命中。具体日志和精确仓定位见缺口分析的首轮定向运行结果。

## 测试框架扩展边界

初次试验使用配置，不新增函数或参数。若 C03 仍缺地址和顺序的共同固定能力，再单列构建期的小批次固定场景。其输入为合法指令尺寸、基础地址和阶段选择，输出为现有主表格式的事务及场景标签，随后由原调度器和 agent 消费。起始地址先检查有效地址范围，再按长度生成跨界事务与对照。重定向按现有顶层事件控制构建。不得把内部状态或目标覆盖行作为激励生成、停止或通过条件。是否扩展必须由同一 cfg 的实际事务记录支持，新增逻辑方案另补受影响函数及详细伪代码。

## 验收

- 冻结同一 RTL 和覆盖编译配置。只纳入有 `PASS`、`EXIT_CONFIRMED`、返回值 0、UVM ERROR/FATAL 为零、真实结束和匹配 URG test 名的结果，并核对整批 controller 和远端收尾状态。
- 指标采用实例、RTL 文件与行、条件 ID、行 ID、操作数取值。报告明确新命中、仍未命中和范围裁剪差额。发现失败时保留原 seed 及证据，经过责任复核后按项目流程登记。
- 若以后新增真实 DUT 用例，同步 `AI_DOC/seq` 清单，保留场景、`ts`、`cfg`、预期与已执行状态。待补证组完成后单独提交复审。

## RM 协同支持

沿用现有 RM 和 scoreboard。保留请求身份、D 通道响应、重定向和写回证据供专项比对。本方案无 RM 或 checker 实现任务。

## 功能覆盖率协同支持

记录受理事务的地址分类、响应种类、原子数据拍数及取消阶段，便于后续独立核对功能覆盖点。本方案无 covergroup 实现任务。
