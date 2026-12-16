# MemBlock V2 条件覆盖率缺口分析

本轮目标是标量 MemBlock 的 VCS 条件覆盖率。用最新 RTL 的单笔整型 load 烟测定位候选条件，以 82 项回归中通过的 22 项建立覆盖率基线，再用独立专项验证候选条件。

## 版本与分母

| 报告 | RTL 提交 | U_MEMBLOCK 命中 / 总项 | 未命中 |
| --- | --- | ---: | ---: |
| 历史 1,533 个 PASS 合并 | `015cc225bb165353b4deab0673ba0fbfe4643587` | 886,351 / 1,244,523 = 71.22% | 358,172 |
| 最新单 seed 948879651，原始 | `f2145ad6dd8cd2568711123c28ea5859ef1a60f6` | 154,231 / 1,226,761 = 12.57% | 1,072,530 |
| 最新单 seed，扣除 13 个向量专属根子树 | 同上 | 148,141 / 1,164,551 = 12.72% | 1,016,410 |
| 最新单 seed，再扣除本报告含有的历史专用排除子树 | 同上 | 147,542 / 1,158,729 = 12.73% | 1,011,187 |
| 最新 22 个 PASS，原始 | 同上 | 605,611 / 1,226,761 = 49.37% | 621,150 |
| 最新 22 PASS，扣除 13 棵向量树 | 同上 | 598,258 / 1,164,551 = 51.37% | 566,293 |
| 最新 22 PASS，再扣除历史专用排除子树 | 同上 | 597,518 / 1,158,729 = 51.57% | 561,211 |

以 `top_tb.U_MEMBLOCK` 这一条层次汇总为原始口径。历史配置记录来自 `~/.tmp/coverage_all_20261209/campaign_config.json`，当前编译日志从 `RTL/XiangShan_latest_v2_20261210/build/rtl` 读入生成 RTL。历史含功能覆盖率绑桩，当前编译 `fcov=off`；旧 VDB 有 `cond 35`、`branch 0`，当前是 `cond 35`、`branch 3`。历史统计用于验证 URG 方法和识别历史场景。旧版本覆盖率和行号均保留其原有身份。

报告由 eda01 的 `Q-2020.03-SP2` 生成，以 `urg -full64 -dir <vdb> -metric cond -cond ids -show ratios -format text -report <dir>` 复查。烟测 `results.tsv` 记载 `PASS / EXIT_CONFIRMED / 0 / 0`，最终日志包含 `real dispatch smoke virtual sequence completed`、`TEST_PASS`、UVM ERROR/FATAL 均为零和仿真正常结束。报告及提取脚本保存在 `~/.tmp/cov_closure_20261214/cond`。

父控制器最终结算 82 项，22 PASS、60 FAIL，远端未知作业为零，仿真可执行文件身份未变化。收尾后从完整日志、任务清单与 VDB 重新核对 PASS 名单，22 个身份与已经生成的 URG 报告逐项一致。最终白名单和证据摘要位于 `campaign_final/{pass_tests.txt,evidence.json,evidence.sha256}`，报告及全量缺口清单位于 `checkpoint_22/{report,uncovered_cond_rows.csv.gz}`。按上述标量口径计数，最大单模块缺口为 TLBFA_1 64,971 行、PMP 40,942 行、PMPChecker_12 38,693 行、MissEntry 36,373 行、TLBFA_3 35,441 行和 TLBFA_2 34,607 行。

## 实例与条件行清单

`smoke_cond_full_rows.csv.gz` 提供模块、实例、生成 RTL 文件和行号、条件编号、行编号、取值、表达式和 URG 报告行。唯一实例通过同目录的 `smoke_cond_full_rows.csv.singleton.tsv` 映射模块明细。多实例模块使用实例明细。模块合并行标为 `MODULE_AGGREGATE`，统计时只将唯一实例的合并行用于该唯一实例。同一个条件编号的编号作用域是实例和当次 VDB。

单行的数字是工具定义的敏化组合。长表达式也可能显示 `ALL ZEROS` 或指定敏化操作数。提取结果按实例复算为 154,231 个命中和 1,072,530 个未命中，与 URG 层次汇总相符。表达式可能由多条生成 RTL 和传递状态构成。表中的阶段证据给出静态激励路径，命中须由正式通过用例的报告确认。

| 组 | 实例、RTL 定位及目标条件行 | 造成缺口的场景与顶层激励 |
| --- | --- | --- |
| C01 DCache 补数错误 | `inner_dcache.dcache.missQueue.entries_0`，`MissEntry.sv:776` 条件 101 行 3，`777` 条件 102 行 3。对应收到 `denied=1` 或 `corrupt=1` 且此前粘滞错误位为 0。两个 RTL 文件的 SHA-256 相同，历史报告中这两个同实例、同表达式行均已命中。 | 以冷 cacheable load 为入口，分别经已有 L2 responder 选择 denied 响应和单独 corrupt 响应，保留匹配 source 及多拍顺序。L2 的 `reserve_l2_a_history` 在请求受理时固定错误种类，denied 的 GrantData 带 corrupt。行 2 在历史报告同样缺失，须先分别查清协议与当前 responder 的拍间错误位限制。 |
| C02 标量 NC/MMIO 错误 | `inner_lsq.loadQueue.uncacheBuffer.entries_0`，`UncacheEntry.sv:515` 条件 81 行 3（MMIO）、`550` 条件 82 行 3（NC），`corrupt=1 && denied=0`。正常回流入口为 `305` 条件 48 行 4（NC）和 `306` 条件 52 行 4（MMIO）。 | 首轮复用 Sv39 strict NC。MMIO 待验证显式 `PBMT=2` 和合法 PMA 路由，确认有效翻译及实际属性后按握手身份关联写回。分别用 denied LoadData 和 corrupt-only 响应核对 `mem_base_sequence.sv:5899–5913` 所定义的应答位。 |
| C03a 标量跨 16B 拆分 | `inner_loadMisalignBuffer`，`LoadMisalignBuffer.sv:568` 条件 446 行 3。 `inner_storeMisalignBuffer`，`StoreMisalignBuffer.sv:680` 条件 369 行 3。两行都是拆分请求 ready/valid 同时为 1。 | 各发一次合法 cacheable 跨 16B 标量操作。先走固定地址成功对照，再按首段和次段受理情况加入后发重定向。地址跨页时为两个虚拟页分别建立映射。 |
| C03b 拆分异常响应 | 相同两个实例，`LoadMisalignBuffer.sv:504` 条件 422 行 3，`StoreMisalignBuffer.sv:605` 条件 297 行 3，分别表示有效 split 响应且 `hasException || isUncache`。 | 候选暂缓。需要先确认能通过现有顶层事务建立跨 4 KiB 的两页映射及目标片翻译故障。证据必须表明 DUT 已受理拆分并收到属于目标片的有效异常响应。 |
| C04 AMO 数据拍 | `inner_atomicsUnit`，`AtomicsUnit.sv:525` 条件 4 行 4，`~_GEN_15`、`_GEN_14` 和 `data_valid` 更新项同时成立。相邻条件 5 行 2 检查更新项自身为真。 | 复用单数据拍 AMO 及 CAS.Q 专项，当前 RTL 的条件项分别判断普通 AMO 的 1 拍、其他 CAS 的 2 拍、CAS.Q 的 4 拍。地址与数据拍必须按已有 sequence 约束匹配。 |
| C05 两阶段翻译 replay | `inner_dtlb_ld_tlb_ld`，`TLBNonBlock.sv:997` 条件 692 行 4，`4150` 条件 187 行 4。前者是暂不能得到 GPA 的 replay 谓词，后者接收有效 `getGpa` 响应。 | 暂缓进入首轮。`dtlb_02_guest` 关闭 L2TLB agent 并使用局部 DTLB 驱动，可作为模块行为参考。当前框架的真实 DUT PMM 场景提供后端 CSR/HGATP、HLV/HSV 和预置翻译映射，可用于调查真正的顶层触发链。需要证明缺少 GPA 后发出相关请求、既有 responder 返回匹配的 `getGpa`，并观察相同事务继续推进。 |

表中实例均以 `top_tb.U_MEMBLOCK` 开头。候选取值可通过 `candidate_rows.tsv` 与原始实例报告交叉定位。烟测实例本体未命中数量中，StoreQueue 为 59,758，MissEntry 0 为 6,221，LoadUnit 0 为 7,789，DTLBNonBlock load 实例为 6,212，LoadMisalignBuffer 为 4,786，AtomicsUnit 为 2,554，StoreMisalignBuffer 为 924，UncacheEntry 0 为 150。计数包含位级、敏化和共享逻辑，其规模不能直接用作新增场景数量。

在当前批次已完成的记录中，`case_042/1301893402` 出现 `RM_EXCEPTION_ADDRESS_MISMATCH`，与同 RTL、同 seed 的 W50 已登记问题签名一致。沿用原有波形和审核记录进行关联。当前运行的日志保存于 `~/.tmp/cov_closure_20261214/branch_campaign_baseline_fresh/status/seed_1301893402.final.log`，原有证据索引见 `~/.tmp/coverage_all_20261209/latest_v2_retest_20261210/CURRENT_HANDOFF.md`。

## 历史排除复核

- 向量范围沿用历史清单的 13 个根子树，本轮在 `MemBlock.sv:17401` 至 `19530`、`30233` 至 `30640` 核对拆分、合并、Segment、FOF 和四条向量专属连接流水。共享 LoadUnit、StoreUnit、LSQ 和 MemBlock 本体进入标量分析。该范围在本轮烟测含 6,090 个命中和 56,120 个未命中。
- 本轮编译的 `coverage_exclude.cfg` 已排除 `inner_ptw`。主 worktree 的历史文件还列有 PTW 下游缓冲、专用 MBIST、CLINTTime 和 MSI 子树。烟测报告中找到其中 5 个有条件计数的子树，合计 599 个命中和 5,223 个未命中。其余专用路径须等新报告重新核对是否存在条件项。
- 历史 1,646 项静态 Line 排除以及 I06 L3 预取、I08 Trace、I09 顶层 MBIST 透传均按旧 Line 标识记录。本轮 Cond 精确排除需要最新实例、表达式和行组合证明。已覆盖项是否随范围裁剪移出与为新增不可达项按行排除分别记录。
- 目前可复查清单包含报告缺口和静态激励路径。责任未定的仿真失败保留原证据。技术排除需要独立复核，不能靠扩大模块排除提升分数。

## 首轮定向运行结果

使用独立模式 `cov_cond_c01_normal_20261214` 编译一次，后续运行复用相同可执行文件。三批控制器均返回 0，`remote_unknown_jobs=0`，四个 seed 的最终状态均为 `PASS / EXIT_CONFIRMED / 0 / 0`。每份 URG 报告按单个已认证 PASS 测试生成。

| 组 | cfg / seed | 结果 |
| --- | --- | --- |
| C01 初次对照 | `tc_dispatch_real_smoke` / `2026121401` | load 命中预期页故障 `0x2000`，两个补数条件在所有 `MissEntry` 实例均未采样。最终日志第 1444–1450 行可关联翻译、写回和 RM 结果。 |
| C01 正常冷行 | `tc_dispatch_real_smoke` / `666666`，拓扑模式 1，L2 denied/corrupt 权重均为 0 | 地址 `0x86ec2ac0` 通过 Bare 路径得到可缓存访问，Load 数据与 RM 相符，异常位为 0。`missQueue.entries_0` 的 `MissEntry.sv:776` 条件 101 行 1 和 `:777` 条件 102 行 1 均命中，组合为 `0 0`。 |
| C04 AMOADD.D | `tc_dispatch_real_amoaddd_check_store` / `6112026` | `AtomicsUnit.sv:525` 条件 4 行 4 与条件 5 行 2 均命中。最终日志第 1519 行记录 `fu_op=0xf`，第 1543 行记录 1 个写效果比较通过。 |
| C04 CAS.Q | `tc_dispatch_real_casq_check_store` / `6112030` | 同两行均命中。最终日志第 1597 行记录 `fu_op=0x2c`，第 1582–1587 行有 4 次接收 STD 的记录，第 1683 行记录 6 个写效果比较通过。 |

运行结果、各 seed 白名单和报告位于 `~/.tmp/cov_closure_20261214/cond/{c01_normal_run,c01_normal_cacheable,c04_run}`。重点行汇总文件命名为 `target_rows_<seed>.tsv`。22 PASS 基线中，`entries_0` 的 101/3 与 102/3 已命中，两个 2 号行仍缺。若目标要追踪指定错误包和锁存时序，继续依据相同实例定位。基线中的 `AtomicsUnit` 4/4、5/2 均缺，两个 C04 专项各自补齐。

首轮现有配置独立评审条件通过，新增 Cond 精确排除批准零项。评审记录位于 `~/.tmp/cov_closure_20261214/cond_independent_review.md`。补齐方案和待复核事项见 [条件覆盖率激励补齐方案](../../plan/test_framework/plan/undo/memblock_cond_coverage_closure_plan_20261214.md)。

本次基线使用 RTL `f2145ad6`。复查时可用 [22 个 PASS 测试名单](/nfs/home/lixiangrui/.tmp/mem_ut_cov_merge_20261216.5j9gw3fz/archive/pass_tests.txt) 从[归档的原始覆盖库](/nfs/home/lixiangrui/.tmp/mem_ut_cov_merge_20261216.5j9gw3fz/archive/.codex_cov_branch_20261214/mem_ut/ver/ut/memblock/sim/cov_branch_baseline_82_20261214/cov/simv.vdb/vcs_cov/simv_rtl.cm.vdb)筛选对应测试。
