# MemBlock V2 Toggle 覆盖缺口分析

日期为 2026-12-14。当前为原始数据复核及待评审方案。目标设计为 V2 RTL `f2145ad6dd8cd2568711123c28ea5859ef1a60f6`，测试框架基于 `08e8cda5f167eb38e46f11a05fe855133f8baeb7` 及覆盖编译工作树的已有适配。已通过新编译日志中的解析路径确认引用 `RTL/XiangShan_latest_v2_20261210/build/rtl`。新批次 82 项已于 2026-12-14 21:08:15 CST 结算。22 个严格 PASS 纳入合并，另有 60 项 FAIL。

## 覆盖口径与证据

一个 Toggle 项是一个实例中一个信号位的一个二值边沿，分别计 `0→1` 与 `1→0`。URG 将相同命中状态的相邻位合并显示。清单以“完整实例:信号[位段]:方向”作为复查键，保留生成 RTL 声明行、URG 文本行、模板行和模块与指标校验值。比较前后快照时按位展开，避免报告重新分组造成的假差异。X/Z 转移、仅观察初值或用两个 seed 各自维持一个不同常量都不足以证明出现过真实边沿。

| 数据 | U_MEMBLOCK 原始方向项 | 去掉向量、验证辅助子树的方向项 | 证据用途 |
|---|---:|---:|---|
| 2026-12-09 历史 PASS1533，RTL `015cc225bb165353b4deab0673ba0fbfe4643587` | 1,528,121 / 2,779,822 = 54.97% | 1,401,413 / 2,316,040 = 60.51% | 参考高密度缺口。旧库包含辅助绑定模块及软件自测。历史聚合库 `pass1533` 可用，并且当前仅独立读取。 |
| 当前 RTL 的独立 smoke，seed 948879651 | 17,245 / 2,588,178 = 0.67% | 17,031 / 2,319,442 = 0.73% | 独立模式的采样口径核验。 |
| 本轮首个冻结 PASS，`case_044` / seed 256454284 | 712,390 / 2,588,178 = 27.52% | 708,845 / 2,319,442 = 30.56% | 仅作阶段快照，单配置为 `prefetch.r` 加 GrantData corrupt。最终通过清单核验以 controller 结算为准。 |
| 本轮 3 个已结算 PASS 快照，seeds 256454284、1772650859、948879651 | 759,588 / 2,588,178 = 29.35% | 755,992 / 2,319,442 = 32.59% | 覆盖 case 044/045，对应 prefetch.r 的 corrupt/denied 对照。 |

证据根目录 `~/.tmp/cov_closure_20261214/tgl`。各记录分别位于 `history_raw`、`smoke_raw`、`campaign_first_pass/report` 和 `campaign_snapshot_1955/report`。对应 `history_extract`、`smoke_extract`、`campaign_first_pass/extract` 和 `campaign_snapshot_1955/extract` 下的 `audit.json` 和 `uncovered_tgl.csv.gz` 可复查。历史 938 个实例、本版本各 906 个实例的方向总数及命中数逐实例与 URG 守恒，未解析行及缺源码定位均为零。对数组报告的 `Other bits of` 条目按完整范围减去逐项显示的坐标，审计时比对各实例 `Total Bits`。

历史与本版原始 Toggle 分母差 191,644 项。历史报告有 195,206 个验证辅助方向项，本版 `fcov=off` 为 0。两版去掉向量和辅助后仍差 3,402 项。差量含真实形状变化，旧库按自己的分母和校验值复核。首个本轮 PASS 之前，controller 已确认 seed 1301893402 为 FAIL，PASS 快照通过 `-tests` 精确选择 seed 256454284，到生成时只列一条测试。3 PASS 快照的 `pass_tests.txt` 与 URG `tests.txt` 在统一 VDB 路径写法后逐项一致。失败 seed 1301893402 的 `launcher/seed_1301893402.log:150769` 汇总 10 条 UVM_ERROR，包括 `RM_EXCEPTION_ADDRESS_MISMATCH`。留存日志待责任分类。

[方向项复核清单](memblock_toggle_review_bins_20261214.csv) 由 3 PASS 快照抽取，共 82 行。其中 44 个逐位方向项有字面常量或状态证明，提交独立评审。L3 地址报告标识保留原始位段，候选位段列限定为 `[63:48]`。全量未覆盖清单提供特性索引和 RTL 定位。

最终 22 个严格 PASS 覆盖 case 042 至 045，分别为 9/9/1/3 项。最终控制器的名单与已生成的 22-PASS 报告完全一致。原始方向项为 822,834 / 2,588,178（31.79%）。去除向量专属及验证辅助子树后，标量范围为 819,238 / 2,319,442（35.32%）。同一白名单的 22 个测试均已核验稳定最终日志，全部方向项逐实例与 URG 一致。覆盖证据见 `~/.tmp/cov_closure_20261214/tgl/checkpoint_settled_80`。最终白名单、ACK/RC 正常结束及日志核验见 `~/.tmp/cov_closure_20261214/branch/final_pass22`。

## 排除边界

- 编译已有 `-cm_hier ../cfg/vcs_mk/coverage_exclude.cfg`，实际内容为 `-tree top_tb.U_MEMBLOCK.inner_ptw`。VDB 确认该子树方向项为零。历史和本版保留 VCS `SYNTHESIS` 下实际编译的统计形状。
- 向量排除以 `inner_VlSplitConnectLdu{,_1}`、`inner_VsSplitConnectStu{,_1}`、`inner_vlSplit_{0,1}`、`inner_vsSplit_{0,1}`、`inner_vlMergeBuffer`、`inner_vsMergeBuffer_{0,1}`、`inner_vSegmentUnit`、`inner_vfofBuffer` 13 棵专属子树计算。当前共 268,736 项。共享 LoadUnit、StoreUnit、LSQ、MemBlock 保留。历史验证辅助实例后缀 `_fcov` 和 `_sva` 不计入 RTL 报告口径。
- 历史 Line 额外涉及 PTW TileLink buffer、5 棵 MBIST 子树和 2 棵 CLINT/MSI 流水。当前清单把它们标识为 `历史范围候选`，合计 36,454 项，计入上表的标量报告值。旧 `Block` 排除的 ID 和签名按 Line 指标生成。Toggle 需要用本版 `Toggle [direction] signal [part] signature` 及本版模块和指标校验值复核。
- `inner_ptw_to_l2_buffer` 不等于已排除的 `inner_ptw`。生成 RTL `MemBlock.sv:10756` 对外有 A/D 端口，首个 smoke 中 A valid 双向命中。需先确认当前 DTLB responder 模式和实际回包约束，保留实测活跃位。MBIST 子树也有时钟/复位等公共方向项。历史原因可复用到逐位证明，不应移除已有可观察变化。
- 共享顶层中的 Trace、CLINT/MSI、MBIST 和 L3 预取须逐信号逐位审议。独立复核确认了 44 个精确静态候选的源码证明。

## 缺口分组和顶层激励

报告中的特性候选为按实例路径与常用端口名生成的可查索引。以下人工追踪为可进入复核的优先分组。两版同名信号可作为调查依据，缺口以本轮稳定合并后的逐位状态为准。

| 组 | 位置和边沿条件 | 原因、可达性证据 | 激励及验收 |
|---|---|---|---|
| TGL-01 DCache、LSQ、Store 缓冲大总线和重复槽 | `inner_dcache.dcache`、`inner_lsq`、`inner_sbuffer` 的 data/mask/tag/index。目标位需经有效事务依次看到 0、1、0。历史三个分组各有 185,074、136,666、47,610 未覆盖方向项，当前单 seed 的分布受 prefetch-only 限制。 | 旧库同族节点已有大范围命中，表明路径能活动。剩余逐位需要区分地址范围、访问对齐、数据取值、槽实际占用和固定截断。重复计算上下游别名时分别保留实例键。 | 先用单 Load 与单 Store cfg 检查入口，再在公共主序列使用混合 Load/Store 权重与合法地址窗。首轮观察 `inner_sbuffer:io_in_0_bits_data[0]` 和 `io_in_0_bits_mask[8]` 的两个方向，分别核对真实 Store 数据与选择高半字节窗的请求。现有合法数据构造若无法保证互补波形，再继承主序列做合法 Store/Load 模式。高地址位需在当前 PMA、翻译和平台约束允许后才扫。 |
| TGL-02 PMP、DTLB、异常 | `inner_pmp*`、`inner_dtlb*` 的 PMP region bit、配置、匹配和权限结果。历史缺口 PMP 183,906、DTLB 44,329。 | 地址范围、PMP entry 选择和访问权限条件各自限制。现有 `MEMBLOCK_CSR_CHANGE_PMP_PMA_ENABLE`、异常 region、R/W/X 权重提供实际入口。仅增加相同 seed 族没有证据。 | `dtlb_04_pmp` 的专用矩阵用于局部路径佐证。MemBlock 顶层首轮需冻结 Sv39 合法映射、允许与拒绝的 PMP 配置并记录实际 CSR 消费及发射。目标为 `inner_pmp_checkers_0:io_resp_ld` 双向，检查该 lane 的有效查询与完成/访问异常。 |
| TGL-03 GrantData 错误位和回包数据 | `inner_dcache.dcache` 的 GrantData denied、corrupt、data 等，同一接口须实际收到对应 D beat。 | 本轮 case 042/043/044/045 分开设置 denied/corrupt。需要看真实 A 和按 source 返回的 D，100% 错误权重对某些位缺少正常回包的对照。 | DCache 的 `auto_client_out_d_bits_denied/corrupt` 两个输入已在本轮 3 PASS 各有两个方向，作为入口对照。残留精确目标为 `inner_LoadUnit_0:s2_d_denied/s2_d_corrupt`。真实目标需 `all_match` 后寄存，复跑后若无匹配，转到同 MSHR 与 beat 的受控转发场景。GrantData denied 同带 corrupt。错误选择按 cache line 历史，双向应在同次仿真的不同合法 line 或已确认的响应序列观察。 |
| TGL-04 性能事件 CSR | `inner_pfevent.perfEvents_<i>:w_wen` 及其本地 CSR；`PFEvent.sv:93` 起按 `0x323+i` 解码，`perfEventsModule.sv:96` 起按字段写。 | `MemBlock.sv:30845` 连接真实 CSR 延迟链，当前 connect 第 72–74 行已提供顶层 `valid/addr/data`。0–15 的本地配置存在而事件输出未接消费者。16–23 连到 LSU 选择链。 | 归入定向阶段。用现有 CSR 事务驱动目标地址和有效事件值，依次写低、目标高、低并隔开有效脉冲。三组 OPTYPE 使用合法 0/1/2/4。记录每实例 `w_wen`、本地配置与 16–23 的事件选择输出。 |
| TGL-05 L3 预取 | `top_tb.U_MEMBLOCK:auto_inner_l3_pf_sender_out_addr_valid` 及 `addr[63:48]`。 | `MemBlock.sv:31164` 将高 16 位固定 0，双向边沿不可达。对 valid，`StreamBitVectorArray.sv:1456` 起在有效时 sink 恒等于 1，`L1Prefetcher.sv:284` 起的备用 Stride 输入也用 sink=1，`MutiLevelPrefetchFilter.sv:8249` 起 L3 仲裁要求有效 sink=2，当前生成构型无有效 L3 源。 | 这些方向项提交精确排除候选。功能补测使用能生成合法 sink=2 的设计构型或模块 UT，至当前 MemBlock 的 L1/L2 路径保持独立。对于 addr[47:0] 先确认无有效写入以及 reset/初始化/X 的记录影响再决定。 |
| TGL-06 NC 回流 lane0 | `inner_lsq.loadQueue.uncacheBuffer.pipelineReg_2:io_in_valid/io_out_valid`。 | `LoadQueueUncache.sv:11086` 将输入 valid 绑 0，`PipelineRegModule_2.sv:184` 起 reset 清有效，空状态进入占用需 `ready && valid`，输出连接 `io_ncOut_0_valid` 于 `LoadQueueUncache.sv:11127`。两个 valid 位可逐方向提案。 | 保留活动 lane 的 PBMT NC 对照。lane0 其余 payload/ready 先检查独立驱动和可观察性，不按子树批量排除。 |
| TGL-07 Trace、CLINT、MSI | `io_traceCoreInterfaceBypass_fromBackend_toEncoder_groups_0_valid`，以及对应 groups 1/2 和 `io_fromTopToBackend_{clintTime,msiInfo}_valid`。 | `tb/dut_inst.sv:2009` 与 `:2089` 起把当前顶层测试输入固定为 0。设计有真实接收路径，`MemBlock.sv:8084` 和 `:30798` 可定位。 | 专用接口激励范围候选。若纳入，按顶层协议发送独立脉冲、连续有效的互补 payload，观测约定时序，Trace group0 另校验 trap 情况，计时和消息分别检查。现有标量用例不通过内部 force 模拟。 |
| TGL-08 MBIST | `inner_mbistIntf:mbist_req` 及 `MemBlock.sv:31146` 起列出的请求读写使能。 | 当前 MBIST 输入接常数 0。时钟、复位、未用输出各有独立覆盖语义，逐项核对即可区分。 | 将已查到的直接常量方向作为精确候选，其他项按真实观察保留。有 DFT 场景时使用带合法读写请求与选择线的模块/集成端口检查。 |

定向序列与公共 cfg 的具体执行顺序见 [待评审方案](../../plan/test_framework/plan/undo/memblock_toggle_coverage_closure_plan_20261214.md)。源文件位置引用当前生成的 RTL。扫描后仍需逐项核对的组留在清单中，未绑定到人工分组的项保持待复核。

独立评审记录位于 `~/.tmp/cov_closure_20261214/tgl_independent_review.md`。44 个静态方向项已在最终同版 22-PASS 白名单上使用 `-excl_strict` 完成报告级试算。DUT 命中保持 822,834，分母从 2,588,178 减至 2,588,134。证据位于 `~/.tmp/cov_closure_20261214/tgl/final_pass22_preview`。Trace、CLINT 和 MSI 的 10 个输入 valid 方向项等待台架范围决定。

本次基线使用 RTL `f2145ad6`。复查时可用 [22 个 PASS 测试名单](/nfs/home/lixiangrui/.tmp/mem_ut_cov_merge_20261216.5j9gw3fz/archive/pass_tests.txt) 从[归档的原始覆盖库](/nfs/home/lixiangrui/.tmp/mem_ut_cov_merge_20261216.5j9gw3fz/archive/.codex_cov_branch_20261214/mem_ut/ver/ut/memblock/sim/cov_branch_baseline_82_20261214/cov/simv.vdb/vcs_cov/simv_rtl.cm.vdb)筛选对应测试。 [Toggle 排除试算文件](/nfs/home/lixiangrui/.tmp/cov_closure_20261214/tgl/final_pass22_preview/reviewed_preview.elfile) 仅用于复查 44 个方向项的分母变化。
