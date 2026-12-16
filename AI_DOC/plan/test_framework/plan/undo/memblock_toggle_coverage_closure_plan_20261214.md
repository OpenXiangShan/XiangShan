# MemBlock V2 Toggle 覆盖率补测待评审方案

## 1. 专有名词与抽象功能说明

| 名词 | 本方案含义与示例 |
|---|---|
| Toggle / 方向项 | 指定实例与信号位的一种二值边沿。例如 `io_valid` 的 `0→1` 与 `1→0` 单独验收。 |
| URG / VDB | VCS 库及生成报告的工具。以同一个 `simv` 的 VDB 及按测试名筛选的 PASS 集合复算。 |
| cfg / plusarg / seed | 主测试可复用配置、运行参数和随机种子。例 `tc_dispatch_real_smoke` 加一个单独的地址范围配置。 |
| PASS 白名单 | 以控制器已完成结果和唯一 VDB 测试名确认的成功测试集合，供 URG `-tests`。 |
| DUT / RTL / 顶层激励 | 待测 MemBlock、其生成 HDL 及通过现有 agent 驱动的业务输入或响应。 |
| PMP/PMA、DTLB、PBMT | 物理保护与属性、数据地址翻译缓存、页表内存类型。分别核对地址合法性、翻译事务及缓存属性。 |
| LSQ、DCache、TileLink、GrantData | 待处理访存队列、一级数据缓存、一致性接口及其带数据的 D 回包。 |
| CSR、OPTYPE、MBIST | 控制寄存器、性能事件组合操作编码、阵列自测试。 |
| elfile | URG 排除文件。本方案候选定位到当前实例、指标校验值、信号位和方向。 |
| RM / 功能覆盖率 | 参考行为与功能场景检查。当前代码覆盖补测复用已有检查。 |

既有 cfg 的小规模首轮方案经独立评审有条件通过。当前文档只定义闭环施工与验收，实施范围与项目 coding 授权规则一致。关联 [缺口分析](../../../../analysis/testcase_flow/memblock_toggle_coverage_gaps_20261214.md)。

## 2. 冻结数据并登记目标

1. 等待本轮控制器的稳定结算数据。将任务 ID、testcase、cfg、seed、退出与稳定日志状态对账，以每个 PASS 的唯一 VDB test 名建立白名单。校验工具列出的实际参与测试与白名单完全一致。保留每个失败的完整错误证据、测试配置和原始 coverage 条目。按已有 Buglist 流程进行责任分类。
2. 对稳定 PASS 生成按方向的原始报告和同范围报告，核对 13 棵向量专属子树和现有编译排除。用分析清单逐位检查新合并结果，将报告中的位段拆成 `(instance, signal, bit, direction)` 再比对 delta。冻结目标组和前后共同分母。
3. 按原因确认实验优先级。对于已有合法激励入口和已知命中同族对照的 TGL-01 至 TGL-04，先做最小配置实验。对于 TGL-05、TGL-06、TGL-08 已经有硬连接或状态证明的子项，保存精确排除候选。TGL-07 作为 UT 当前输入受限的独立范围议题。

## 3. 复用现有框架构造测试

| 顺序 | 目标和激励构建 | 验收与回退 |
|---|---|---|
| 1 | 用主测试 `basicTest` 和 `memblock_dispatch_real_smoke_vseq` 做 TGL-01。使用 `tc_dispatch_real_smoke`、`tc_dispatch_real_store_wb_smoke` 各做单事务入口对照。在同一主序列正式试验中冻结整型 load/store 非零权重、规模、地址及对齐条件。通过已有 `MEMBLOCK_MAIN_VADDR_BASE/RANGE` 和物理地址范围入口选合法页，优先使用已经可控的配置。 | 对照 trace 中有效 issue、L2 beat 和写回，确认目标实例槽实际访问，从 `inner_sbuffer:io_in_0_bits_data[0]` 和 `io_in_0_bits_mask[8]` 两个方向开始逐项统计。无法通过 cfg 固定数据切换时进入第 4 项。 |
| 2 | 参考 `basicTest / memblock_dtlb_04_pmp_vseq / dtlb_04_pmp` 的局部矩阵，配置目录为 `seq/plus_cfg/dtlb/0403-0407`。顶层试验需冻结启用共享 CSR、翻译及 issue 的现有 Sv39 配置和有效 PMP 配置，再按同一个合法地址 region 做允许、拒绝、允许。 | 观察 CSR 更新后实际命中的 entry、`inner_pmp_checkers_0:io_resp_ld` 两个方向和目标访问完成/合法异常。地址位编码无法从合法平台空间产生时登记证明，继续检查有效位。 |
| 3 | 使用同一冷 cacheable Load 入口，分别固定 `MEMBLOCK_L2_GRANTDATA_DENIED_WT/MEMBLOCK_L2_GRANTDATA_CORRUPT_WT` 为 `0/0`、`100/0`、`0/100`。匹配 AcquireBlock 的 source 和实际 GrantData。denied 同带 corrupt，选择受每条 cache line 的历史约束。 | DCache 入口两位已在阶段快照完整命中。以它们验证响应，查实际 LoadUnit0 的 `all_match` 后 `s2_d_denied/s2_d_corrupt` 两个方向。完成该目标需同一次仿真实际捕获 0 和 1。若既有 cfg 无法形成目标相位，再做同 source/MSHR、target beat 的受控转发。 |
| 4 | 公共缺口才继承当前 virtual sequence。受控 Store/Load 序列使用现有 dispatch/issue/commit 正常入口，从已接受的 Store 读回两种互补合法数据，切换地址和访问大小一次只改变一组因素。专用 TGL-04 留在定向阶段，由既有 CSR 事务接口向 `0x323+i` 写合法字段，监视 `w_wen` 及其回落。 | 公共模式的目标输入序列在本地构造阶段一次性生成。运行期访问局部事务，重点路径不做 DUT 全表逐拍扫描。最后用实际握手与匹配请求核实驱动，保留正常主序列对照。 |
| 5 | 若独立批准 TGL-07 的功能范围，使用顶层专用驱动接合法 CLINT/MSI 输入或 Trace sideband，分别在脉冲、停顿和连续 valid 下送互补 payload。 | 现有 agent 观察输出队形和时序。当前 RTL 版本编译保持一致，初始侧带路径由实际接线核对。 |

测试输入来自现有 agent/协议接口。内部信号只用于观测和定位，新增测试不 force DUT 内部信号。

## 4. 排除评审与回归验收

- 逐项记录原始缺失方向、位、生成 RTL 证据、版本、校验值、恢复条件和独立评审结论。对子树内相同的证明，只在覆盖对象及其行为都一致时批量表达。历史 Line 排除仅引用其原始理由。
- 对精确方向候选从同版 VDB 导出模板，验证签名与位范围，用 `-excl_strict` 独立试算静态候选并比对删除数。现有向量范围单独复算，其删除可包含已覆盖方向。禁止把命中变化记成分母变化带来的提升。
- 对审核确认的 44 个静态方向项已完成报告级试算。最终 22 PASS 的命中数保持 822,834，方向分母为 2,588,134。以临时报表和逐位记录作为后续正式登记依据。用同编译构型的实际 PASS 进行差分，验收目标方向项出现、既有握手语义通过、合并测试清单可复查以及当前活动回归结果稳定。每种模式记录相同分母下新增方向数、剩余项和失败原因。
- 正式执行前独立复核当前数据、输入合法性、框架复用边界和排除候选。新增真实 DUT testcase 时同步用例 CSV。方案进入正式实现阶段以前保持在 `undo`。

## 5. RM 协同支持

复用现有写回、异常和回包检查。保留目标地址、source、ROB 与台架观测的握手日志。本 plan 不需要实现 RM、checker 或 scoreboard。

## 6. 功能覆盖率协同支持

保留配置、方向位、窗口与事务标签。功能条件可作为后续功能覆盖率线索，本 plan 不需要实现 coveragent 或 covergroup。
