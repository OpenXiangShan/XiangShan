# MemBlock V2 Line 覆盖率排除分析（2026-12-11）

> 2026-12-16 归档说明　原工作目录 `/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_coverage_all_20261209` 的源码和仿真证据已归档至 `/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/archive/.codex_coverage_all_20261209`。下文链接指向归档副本。

本次统计的是 V2 MemBlock 标量访存单元验证范围。基线为 2026-12-09 回归中 1,533 条 PASS 的合并 VDB，RTL 提交为 `015cc225bb165353b4deab0673ba0fbfe4643587`。加入 I06、I08、I12 排除项后，用同一 VDB 复算的 Line 为 **159,949 / 167,060 = 95.7434%**，有 **7,111** 项未命中。本次没有新增仿真命中，变化来自调整统计范围。

## L2TLB、PTW 与 MBIST

表中的实例路径均相对于 `top_tb.U_MEMBLOCK`。表中 Line 计数来自原合并 VDB：这里的“总项 / 已命中 / 未命中”是排除前计数。

| 模块／场景 | 实例或代码 | 排除原因 | 总项 / 已命中 / 未命中 |
|---|---|---|---:|
| 真实 L2TLB 和 PTW | `inner_ptw`（`L2TLBWrapper`）整树 | UVM 的 L2TLB agent 在一级 DTLB 与真实 L2TLB 之间接管请求并返回翻译结果。真实二级翻译和页表遍历不属于本轮验证范围，原回归已在编译时排除。 | 原 VDB 不计数 |
| PTW 下游 TileLink A/D 缓冲（T6） | `inner_ptw_to_l2_buffer` 整树，包括 A 请求队列 `nodeOut_a_q` 和 D 响应队列 `nodeIn_d_q` | 这是 `inner_ptw` 的同级实例，原规则没有覆盖它。回归由上游 agent 代答，且 testbench 固定 A 的 `ready=1`、D 的 `valid=0`，没有真实页表读响应。 | 51 / 40 / 11 |
| DCache Data SRAM MBIST 控制流水（D7） | `inner_dcache.dcache.bankedDataArray.mbistPl` | 这一级只负责 Data SRAM 自测的阵列选择及读写控制。当前 MemBlock 没有可驱动的 MBIST 请求端口。 | 407 / 399 / 8 |
| DCache Tag SRAM MBIST 控制流水（D7） | `inner_dcache.dcache.tagArray.mbistPl` | 同样属于 SRAM 自测，处理 Tag 阵列选择、读写地址、数据和掩码。普通访存不会驱动这一级。 | 120 / 112 / 8 |
| MemBlock MBIST 接口透传（I09） | `inner_mbistIntf` | 当前生成 RTL 把接口的 `req`、`all`、读写使能绑为 0，`ack` 和 `outdata` 未接出；没有可用的外部事务来验证接口透传。 | 11 / 10 / 1 |
| MemBlock MBIST 统一分发与回读汇聚（I09） | `inner_mbistPl` | 该流水把 MBIST 操作分发到目标阵列并汇聚读回数据；上游接口没有有效测试请求。 | 96 / 86 / 10 |
| SMS 预取器的 MBIST 控制流水（I09） | `inner_mbistSmsPl` | 只排除 SMS 预取器的 SRAM 自测流水。它同样依赖未接通的 MBIST 接口。 | 35 / 27 / 8 |
| MemBlock 顶层 MBIST 回读透传（I09） | `MemBlock.sv:30989`：`assign inner_bd_1_outdata = _inner_mbistPl_mbist_outdata;` | 该行属于未接出的 MBIST 回读链。它位于共享的 MemBlock 顶层，报告中按源码语句精确排除。 | 1 / 0 / 1 |

D7 合计从分母移除 527 项，其中 16 项未命中。I09 合计移除 143 项，其中 20 项未命中；包括三个专用实例和一条顶层语句。排除后仍统计一级 DTLB 和 `inner_dtlbRepeater`、DCache Data/Tag 正常访存逻辑、SMS 功能路径，以及 MemBlock 顶层其他逻辑。D7、I09、T6 属于当前 UT 范围外；在接通 MBIST 控制器或真实 PTW 的专用环境中，应重新纳入相应覆盖范围。

证据：[L2TLB agent 上游接管](/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/archive/.codex_coverage_all_20261209/mem_ut/ver/ut/memblock/tb/L2tlb_agent_connect.sv#L154) · [PTW 下游 Tie-off](/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/archive/.codex_coverage_all_20261209/mem_ut/ver/ut/memblock/tb/dut_inst.sv#L1421) · [MemBlock MBIST 输入和输出连接](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan/build/rtl/MemBlock.sv#L30990) · [原 VDB 实例统计](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/memblock_line_scope_instances.csv)。

## 当前暂不支持的预取及整核旁带场景

| 特性 | 排除范围 | 当前暂不支持的原因与恢复条件 | 总项 / 已命中 / 未命中 |
|---|---|---|---:|
| I06：L3 `sink=2` 预取地址转发 | `MemBlock.sv` 第 8091、8093、8095、8097、31022 行，按 Line 基本块排除 | **当前 RTL 构型暂不支持产生有效 L3 预取。** 顶层已有地址和 `addr_valid` 输出；`sink` 是内部字段。此构型的有效 Stream/Stride 请求不产生 `sink=2`，因此四级地址寄存和输出路径未触发。换用能产生有效 L3 预取的构型后重新纳入。 | 5 / 0 / 5 |
| I08：Trace group0–2 | `MemBlock.sv` 中三组 Trace 的有效载荷捕获、group0 的 trap/priv 捕获，以及相应输出赋值；按 13 个 Line 基本块排除 21 项 | **当前 UT 暂不支持 Trace 激励。** 顶层存在后端 Trace 输入及给 L2Top 的输出，testbench 把三组输入 `valid` 固定为 0。接入 Trace 驱动或在整核 Trace 验证中重新纳入。 | 21 / 0 / 21 |
| I12：CLINTTime / MSI payload | `inner_io_mem_to_ooo_topToBackendBypass_clintTime_pipMod`、`inner_io_mem_to_ooo_topToBackendBypass_msiInfo_pipMod` 两个专用实例 | **当前 UT 暂不支持有效载荷注入。** 顶层已提供计时值和消息中断信息输入，现有 testbench 两路输入 `valid` 都固定为 0，现有 agent 只观察转发输出。接入上游输入驱动后重新纳入。 | 14 / 10 / 4 |

本次合计移除 40 个 Line 项，其中 30 项未命中。I06 和 I08 只过滤共享顶层中的目标语句；保留 L1/L2 预取逻辑、Trace 其他顶层接线和中断旁路的其他成员。

证据：[L3 预取地址流水](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan/build/rtl/MemBlock.sv#L8090) · [Stream 的 valid 与 sink](/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan/build/rtl/StreamBitVectorArray.sv#L1456) · [Trace 输入接线](/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/archive/.codex_coverage_all_20261209/mem_ut/ver/ut/memblock/tb/dut_inst.sv#L2089) · [CLINTTime/MSI 输入接线](/nfs/home/lixiangrui/.tmp/v2dut.nrM0eWtp/archive/.codex_coverage_all_20261209/mem_ut/ver/ut/memblock/tb/dut_inst.sv#L2009)。

## 此前已生效的其他 Line 排除

| 类别 | 排除范围 | 排除原因 | 总项 / 已命中 / 未命中 |
|---|---|---|---:|
| 向量专属模块 | 向量 Load/Store 拆分、合并、拆分接线、Segment 和 FOF 子树 | 本文统计标量 LSU；共享的 LoadUnit、StoreUnit、LSQ 仍保留。 | 12,879 / 3,791 / 9,088 |
| 验证辅助模块 | 绑定到 DUT 层级、实例名以 `_fcov` 或 `_sva` 结尾的子树 | 功能采样和断言属于验证代码，不计入 RTL Line 分母。 | 6,669 / 6,537 / 132 |
| 已核实不可达的 RTL 语句 | DCache MSHR（D1/D2）、NC lane0 回流（L4/U4）、DTLB/PTW filter（T4）、预取（H3 部分、H4/H5）及少量互斥分支（I04、S01/S04/S07/S09） | 仅逐行排除已有静态证据的语句：索引、输入或配置固定，或者合法握手／状态条件互斥。详情见[逐行清单](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/unreachable_line_exclusions.csv)。 | 1,646 / 0 / 1,646 |

原编译另启用了 `+define+SYNTHESIS`，未编入受该宏屏蔽的仿真初始化等代码。这些语句同样不在原 VDB 分母中。

## 复算结果与入口

| 统计口径 | 命中 | 总项 | 未命中 | Line |
|---|---:|---:|---:|---:|
| 原 VDB 的 `U_MEMBLOCK` 子树 | 170,961 | 189,015 | 18,054 | 90.4484% |
| 依次去除向量和验证辅助实例 | 160,633 | 169,467 | 8,834 | 94.7872% |
| 加入此前确认的静态不可达行 | 160,633 | 167,821 | 7,188 | 95.7169% |
| 再排除 T6：PTW 下游 A/D 缓冲 | 160,593 | 167,770 | 7,177 | 95.7221% |
| 再排除 D7：DCache Data/Tag MBIST 流水 | 160,082 | 167,243 | 7,161 | 95.7182% |
| 再排除 I09：MBIST 外部返回与透传 | 159,959 | 167,100 | 7,141 | 95.7265% |
| **再排除 I06、I08、I12：当前暂不支持的路径** | **159,949** | **167,060** | **7,111** | **95.7434%** |

- **后续编译**：[coverage_exclude.cfg](../../../mem_ut/ver/ut/memblock/cfg/vcs_mk/coverage_exclude.cfg) 通过 `ccov=on` 时的 `-cm_hier` 排除专用子树，包括 I12 的两个流水。I06、I08 和 I09 的顶层语句在 Line 报告中按基本块过滤，不能用实例排除代替。
- **已有 VDB**：[build_combined_elfile.py](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/build_combined_elfile.py) 生成[本次排除文件](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/memblock_line_exclude_unsupported.elfile)，已用 URG 复算出[最终报告](/nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9/filtered_unsupported_line_report/hierarchy.html)。旧报告和旧排除文件保留。顶层语句的行号、基本块和校验值对应本轮 VDB；更新 RTL 后先按实例及语句重新核对，再生成排除文件。

在本轮分析目录重跑报告：

```bash
cd /nfs/home/lixiangrui/.tmp/coverage_all_20261209/urg_analysis.tEZhm9
python3 -B build_combined_elfile.py --output memblock_line_exclude_unsupported.elfile
urg -full64 -dir memblock_pass1533_merged.vdb \
    -elfile memblock_line_exclude_unsupported.elfile \
    -metric line -format both -show ratios \
    -report filtered_unsupported_line_report
```
