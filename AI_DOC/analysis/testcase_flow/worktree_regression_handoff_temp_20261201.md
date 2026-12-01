# Worktree 回归交接与清理候选临时记录（2026-12-01）

记录时间：2026-12-01T10:04:32+08:00。主测试分支：`mem_ut_uvm_v2`；本次基线：`46a1b2770624fc5c29877193aee0b90bd2d841c3`。

用途：保存本轮 worktree 回归状态，供后续在主测试分支继续执行。本文是临时交接快照，不是新的执行结果、不替换原始日志和归账账本。本轮仅写文档和盘点，没有启动回归、删除 worktree、终止历史进程或修改测试代码。

## 1. 术语及当前结论

- 正式认证 PASS：由原结果校验程序核验并已经归账的通过次数；专项复测不能重复计入。
- ABORTED：被首错联停的执行，不能视为通过。PENDING：未启动。
- USER_WITHDRAWN：用户将后续配置改为单 seed 后撤销的额外 seed；不是 PASS。
- patch 等价：提交哈希不同，但 `git cherry` 判断补丁等价；不能仅以分支不是祖先判断未合入。
- 本轮最终状态：`PAUSED_ANALYSIS`。最后正式批次失败并已收敛，整体 campaign 未完成；不得沿用较早的 `READY` 状态。

源 worktree：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_memblock_rm_shared_context_20261124`；分支 `codex/memblock-rm-shared-context-20261124`，HEAD `4c6b3a8cb4665782db5c38af7ab0b35e4fd38f6d`。其 18 个提交均已逐条 cherry-pick 到主测试分支；此前逐项核验完整提交说明和每次提交后的 tree 相同。主分支现有代码已推送 origin；本次新建交接文档尚未提交。

## 2. 范围、已完成数与剩余数

最初清单为 216 个 VSEQ/cfg 组合（205 个真实 DUT、11 个软件/框架自测），8 个既定 RTL 关联组合初始排除；原正式范围为 208 个组合×100 seed＝20800 次。后续用户明确将尚未完成的配置改为每配置一个 seed，不能继续按原剩余 seed 全量启动。

| 分区 | 数量 | 含义 |
|---|---:|---|
| 历史认证通过 | 16375 | 既有归账 |
| 后续认证的旧运行通过 | 138 | 与前项互斥 |
| 当前选定、尚未通过 | 34 | 每项一个原 seed；本轮 0 新 PASS |
| 原已知阻塞 | 600 | 保留原分区，不自行扩缩 |
| 新选定的已知 RTL 阻塞 | 1 | group_196 / seed1965808978；已有两轮历史 review |
| 暂缓 | 125 | deferred，不等于 PASS 或取消 |
| 用户撤销的额外 seed | 3527 | USER_WITHDRAWN，不再补跑 |
| 合计 | 20800 | 互斥分区闭合 |

累计正式认证 PASS 为 **16513**。原目标未取得 PASS 的 4287 次，分成 34 待处理、601 阻塞、125 暂缓、3527 用户撤销。当前可恢复候选为 34 个组合/34 个 seed，须先处理其中失败项；不能宣称还有 4287 次均需运行，也不能宣称整轮 COMPLETE。

当前 34 项最后一批：controller 实际退出码 1；summary 为 FAIL；0 PASS、3 FAIL、26 ABORTED、5 PENDING，remote_unknown_jobs=0、record_infra_failure=0、simv_changed=0。该批没有新增正式信用。

原始 scope/execution_result 中仍保留初始化时的 READY 等状态；它们不是最后执行结论。最后实际事实以父 controller.rc、summary.log、results.tsv 和 credit_certification.json 为准，本轮没有回写旧账本。

## 3. 最后失败、专项与恢复阻塞

### 3.1 三个正式失败

三项均为 `basicTest / memblock_dispatch_real_smoke_vseq`，每 seed 10000 主表项；原批 UVM_NONE、无波形。失败报告 ID 为 `INT_WB_STA0_TRIGGER_PROVENANCE`，文字为 `STA0 trigger=0 without breakpoint needs uncache/CBO provenance`。

| group | cfg | seed | 首错时间 | 波形专项结果 |
|---|---|---:|---|---|
| 205 | fcov_r4_rar_stld_mix | 1529478006 | 4782.900ns | FAIL，同点同报告 |
| 206 | fcov_r6_store_attr_pmp | 949912562 | 5538.400ns | FAIL，同点同报告 |
| 208 | fcov_r2_store_io | 1889741136 | 2403.400ns | FAIL，同点同报告 |

三个原 seed 的 debug 已 fresh compile、UVM_LOW、开波形，3 FAIL、remote_unknown_jobs=0。已有 NPI 取值文件，但本次盘点未找到针对这三个新样本的最终两轮独立定责结论；不得仅因报告相同，直接沿用 group_196 的 W38 归因，把这三项自动剔除或认定为新 RTL。下一次继续时先读取已有波形和 NPI，完成责任分类。

已知 group_196/1965808978 的历史 review 为 `speed_023_sta0_classification_review1.json` 和 `speed_023_sta0_classification_review2.json`，均在下述 E 目录；它们只能证明对应历史样本。

### 3.2 已通过专项及最新 selftest 回归

- `speed_026_cleanup_original3_soft/results`：4/4 PASS、unknown0。DUT 原 seed1660741868、599926101、1650885744各10000请求，另有软件 seed105026。它们是专项，正式新增信用为0；在后来的34项中前三者仍分别是 ABORTED、ABORTED、PENDING。
- 主分支基础编译成功；普通 `virtual_base_sequence / default / seed19301131` smoke PASS，结果 `~/.tmp/merge_verify_smoke_20261130`。这项不计本 campaign 名额。
- 当前 virtualization RM 软件自测 seed19301130 在主分支和 worktree 均 FAIL；worktree 于2026-12-01重新编译复现。人工采样19、20、21后直接跳40，生产 RM 报 `RM_D_BUFFER_SAMPLE_GAP` 并清除首页事实，随后 `first D error did not select captured prefix`。源码分析建议给 fixture 补22～40的连续空批次；尚未修改代码，独立审查代理未收到可用任务，因此没有有效review通过结论。
- 11月28日该selftest的100 PASS属于旧RM版本的历史结果；不能覆盖当前版本已复现的失败，也不擅自撤销旧版本真实已通过记录。

## 4. 恢复所需证据与精确入口

以下绝对路径须保留。C 与 E 是外置记录目录；它们不在 worktree 内，但内容可能引用 worktree 中的波形、simv和源码。删除 worktree 会让部分证据失效。

- C：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124`。
- E：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124`。
- 正式运行根：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130`。
- 原34项清单：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/task_manifest.json`。
- 真实启动参数：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/invocation.json`。
- 实际父退出码：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/controller.rc`。
- 最终结果：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/results/summary.log`、`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/results/results.tsv`。
- 零新增信用证明：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/credit_certification.json`。
- 原scope/继承：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/scope_ledger.json`、`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/inheritance_proof.json`。
- 跨轮账本：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/campaign_state.tsv`。
- 原严格consumer：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/consume_global_pool_campaign_fcovfix_20261129_v7.py`。
- 恢复桥接实现及历史方案：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/speed_026_resume_candidate.py`、`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/speed_026_resume_plan.md`；不直接重跑旧apply/launch，旧结果目录已经非空。
- 实际源码冻结：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/speed_026_cleanup_validation_inputs/source_manifest.json`；2718项，旧SHA `9591d664821b4e5a1f467932770a1efef8627152194c5ea982c830c134766a88`。
- 三项波形专项：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/speed_026_sta0_debug_20261130/results`。
- NPI：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/speed_026_sta0_<seed>_rootcause_npi.jsonl`，以及同seed的`_npi.jsonl`。
- 波形实际位于源worktree的 `mem_ut/ver/ut/memblock/sim/shared_ctx_sta0_debug026_20261130/wave/`，每个seed的具体文件名可从debug最终日志的 `Create FSDB file` 行取得。
- 主分支失败自测：`/nfs/home/lixiangrui/.tmp/merge_verify_20261130`；worktree复测：`/nfs/home/lixiangrui/.tmp/wt_selftest_compare_20261201`。

最后正式启动条件：mode=`shared_ctx_cleanup026_20261130`，jobs上限192，实际peak_live28，min-free-gib50，UVM_NONE，timeout100000000ns，monitor/record开启、error-limit1，无波形/覆盖率/fcov；每task的cfg、plus_file、seed和plusargs见冻结清单。192只是旧上限，不代表可用资源或本次达到192并发。

恢复到主测试分支的顺序：

1. 先处理上述三项失败的责任分类和必要修复/原seed复测；软件自测fixture问题单独处理，当前任务不自动授权coding。
2. 保留旧34项results不变，从主分支建立新的空结果目录和独立mode。将新任务的源码/运行cwd指向主分支；每task使用原冻结cfg及原seed，保留原10000请求等行为参数。
3. 新编译显式设置 `MEMBLOCK_XS_HOME` 为主分支根、`MEMBLOCK_RTL_HOME=/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan`，不要依赖旧worktree/build/rtl符号链接；旧链接实际指主分支旧build/rtl，曾与真实编译RTL不一致。
4. 为主分支重新冻结真实编译输入、fresh compile并绑定新的运行身份。不能把旧source manifest中worktree路径简单替换后声称旧身份仍有效；旧consumer/helper对路径和SHA有绑定，迁移需要重新核验。
5. 26个ABORTED使用原seed；5个PENDING本次建议继续原seed方便追踪；3个FAIL先完成原参数复测。未有review结论前，仍保留全部34项，不自行缩成31项。
6. 新运行完成后按父退出码、summary、results、unknown0和完整证据认证；沿用UID/seed去重归账，专项不双计。仅全部runnable目标完成也不能把blocked/deferred/withdrawn写成全campaign COMPLETE。
7. 启动前重新查看资源、许可证、磁盘、当前mode owner和远端进程，再选择并发度。

### 4.1 34项原seed与最后状态

| task | cfg | seed | 最后状态 |
|---|---|---:|---|
| group_181 | fcov_r5_nc_rar_stld | 59004063 | ABORTED |
| group_182 | fcov_r7_ldin_offset_matrix | 151641984 | ABORTED |
| group_183 | fcov_r9_lsq_partial | 2123511566 | ABORTED |
| group_184 | fcov_r3_store_cross16 | 689094231 | ABORTED |
| group_185 | fcov_r8_dcache_prefetch_source | 2138956961 | ABORTED |
| group_186 | fcov_r4_pbmt_response_fault | 1660741868 | ABORTED |
| group_187 | fcov_r6_store_attr_nc_mmio | 2109265344 | ABORTED |
| group_188 | fcov_r2_load_nc | 974986255 | ABORTED |
| group_189 | fcov_r2_response_reorder | 963758855 | ABORTED |
| group_190 | fcov_r3_tlb_pf_load | 1047161994 | ABORTED |
| group_191 | fcov_r2_store_word | 1710298831 | ABORTED |
| group_192 | fcov_r3_csr_pair | 408269203 | ABORTED |
| group_193 | fcov_r2_store_byte | 1972112796 | ABORTED |
| group_194 | fcov_mixed_reuse_v1 | 599926101 | ABORTED |
| group_195 | fcov_r2_tlb_af_load | 766209865 | ABORTED |
| group_197 | fcov_r3_l2_corrupt | 767232800 | ABORTED |
| group_198 | fcov_r2_store_nc | 1047301404 | ABORTED |
| group_199 | fcov_r3_load_cross16 | 1659550597 | ABORTED |
| group_200 | fcov_r7_ldin_int_wb_lb | 1483085958 | ABORTED |
| group_201 | fcov_r2_load_io | 51219205 | ABORTED |
| group_202 | fcov_r9_lsq_stld_safe | 1759937878 | ABORTED |
| group_203 | fcov_r9_lsq_rar_safe | 571787755 | ABORTED |
| group_204 | fcov_r8_dcache_error | 2140121131 | ABORTED |
| group_205 | fcov_r4_rar_stld_mix | 1529478006 | FAIL |
| group_206 | fcov_r6_store_attr_pmp | 949912562 | FAIL |
| group_207 | fcov_r7_ldin_fp_matrix | 1669195880 | ABORTED |
| group_208 | fcov_r2_store_io | 1889741136 | FAIL |
| group_209 | fcov_r2_load_offset | 21342114 | ABORTED |
| group_210 | fcov_r2_response_latency | 689230919 | ABORTED |
| group_211 | fcov_r2_rar_reuse | 736244047 | PENDING |
| group_212 | fcov_r2_store_double | 1884445032 | PENDING |
| group_213 | fcov_store_boundaries_v1 | 1650885744 | PENDING |
| group_214 | fcov_r4_nc_store_cross | 1554379781 | PENDING |
| group_215 | fcov_r9_lsq_partial_safe | 857080689 | PENDING |

### 4.2 关键证据摘要（便于迁移后核验）

| 文件 | SHA256 |
|---|---|
| `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/scope_ledger.json` | `26fdf8ae5a7e852821433143c42ea47965f95d430ec078f75834f36f408963ea` |
| `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/task_manifest.json` | `32ad5e44d04391681b71a0b39197b3e69047856f75907fb8f5d33476095d5c4a` |
| `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/invocation.json` | `89de11a8353f6f1dcce688dda3bc4d04b250d740bde6aedd216eafb5bda25449` |
| `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/controller.rc` | `4355a46b19d348dc2f57c046f8ef63d4538ebb936000f3c9ee954a27460dd865` |
| `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/credit_certification.json` | `13f8518ebad533670946126800931c46e285a1668f7615ba2b564ee7828b0245` |
| `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/results/summary.log` | `6a0a966ffbf4f26bc009cbe6e106d4671effd3f2cb8334f2b8c48db63dfbfcba` |
| `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/results/results.tsv` | `686e2e131b0c16ef4a67100466a179ef4acd738d9da1bc3ec0408297dc9d67b0` |
| `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/global_pool_single_seed_resume026_20261130/batches/remaining34/results/run_identity.json` | `a00817d64d527db8473ff0160df962e85093689d901850c9f430e8cdd97c42b9` |
| `/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/campaign_state.tsv` | `64b6a352f58ed94207d1debbb126cf61db62e54b7867adcb1977c6de735f4abc` |

## 5. Worktree清单及删除建议

盘点范围为当前Git仓库登记的14个worktree：主目录1个、附属13个。不包含未登记的残留普通目录、其他Git仓库和`.tmp`结果目录。远端进程以eda01的`/proc/<pid>/cwd`核对，单次快照不能代替实际删除前再次审计。

| 目录（均位于XiangShan_V2下） | 提交覆盖 | 未提交情况 | 当前建议 |
|---|---|---|---|
| `XiangShan` | 主测试分支 | tracked变更0；未跟踪0 | 保留；后续恢复入口 |
| `.codex_csr_prefix_fix_20261025` | 27项中26项patch等价，1项未直接匹配 | tracked变更27；未跟踪70 | 不可删：27条已跟踪变更、70个未跟踪文件；包含代码/方案 |
| `.codex_l2tlb_stage_verify` | 34项全部patch等价 | tracked变更29；未跟踪1 | 不可直接删：29条已跟踪变更；须保存/核对暂存工作 |
| `.codex_l2tlb_stage_verify_r3` | 34项全部patch等价 | tracked变更30；未跟踪1 | 不可直接删：30条变更；r4/r7/r8的build_memblock依赖此目录 |
| `.codex_l2tlb_stage_verify_r4` | 34项全部patch等价 | tracked变更31；未跟踪1 | 不可直接删：31条变更；r7/r8链接经此目录 |
| `.codex_l2tlb_stage_verify_r7` | 34项全部patch等价 | tracked变更32；未跟踪1 | 不可直接删：32条变更和历史波形 |
| `.codex_l2tlb_stage_verify_r8` | 34项全部patch等价 | tracked变更32；未跟踪1 | 不可直接删：32条变更和历史波形 |
| `.codex_memblock_amo_20261103` | HEAD已是主分支祖先 | tracked变更0；未跟踪0 | 代码可弃，但暂不可删：eda01仍有8个历史进程cwd在此；另有17份FSDB |
| `.codex_memblock_rm_shared_context_20261124` | 18项全部patch等价；此前逐提交tree/message核验一致 | tracked变更0；未跟踪1 | 待证据/恢复路径迁移后可删：当前本轮波形、simv、恢复脚本引用仍在此 |
| `.codex_memblock_virtualization_20261117` | 6项中4项patch等价，另2项range-diff对应主分支23f5d630f6/2b332e9655的适配版本 | tracked变更0；未跟踪0 | 干净；可作为归档后删除候选，先保存28份历史FSDB；2项非逐字补丁相等须保留对照 |
| `.codex_mother_integration_20261028` | 67项全部patch等价 | tracked变更0；未跟踪1 | 代码可弃；先归档12份FSDB、5份VCD及signal.rc，再删 |
| `XiangShan-rtl-pre94` | HEAD已是主分支祖先 | tracked变更0；未跟踪0 | 最明确可删除候选：干净、未发现占用、无sim日志/波形；删除前仍复查外部引用/嵌套submodule |
| `XiangShan-scala-cov` | HEAD已是主分支祖先 | tracked变更1；未跟踪13 | 不可删：AGENTS修改及13个未跟踪文件，包含独有Scala观测源码和脚本 |
| `XiangShan-test` | 77项全部patch等价 | tracked变更5；未跟踪21 | 不可删：5条已跟踪变更、21个未跟踪文件，含定向测试代码/报告 |

工作区干净仅指Git可见文件：ignored的simv、编译目录、日志和波形不会出现在git status中。不能用`git worktree remove --force`代替保存这些资料。

### 5.1 仿真资料盘点（不是可直接释放空间）

以下是递归查看sim目录的文件逻辑字节数，未进入csrc、partitionlib、simv.daidir，不跟随目录符号链接，也未做硬链接去重；不是du物理占用，更不是允许删除清单。

| worktree | 日志数 | 日志GiB | FSDB数 | FSDB MiB |
|---|---:|---:|---:|---:|
| `XiangShan` | 380 | 0.23 | 48 | 74.46 |
| `.codex_csr_prefix_fix_20261025` | 1028 | 10.70 | 3 | 3.50 |
| `.codex_l2tlb_stage_verify` | 8 | 0.00 | 2 | 1.70 |
| `.codex_l2tlb_stage_verify_r3` | 5 | 0.00 | 1 | 1.16 |
| `.codex_l2tlb_stage_verify_r4` | 6 | 0.00 | 0 | 0.00 |
| `.codex_l2tlb_stage_verify_r7` | 6 | 0.00 | 2 | 2.25 |
| `.codex_l2tlb_stage_verify_r8` | 4 | 0.00 | 1 | 1.04 |
| `.codex_memblock_amo_20261103` | 119 | 0.16 | 17 | 18.85 |
| `.codex_memblock_rm_shared_context_20261124` | 15579 | 49.67 | 34 | 599.98 |
| `.codex_memblock_virtualization_20261117` | 156 | 0.05 | 28 | 31.57 |
| `.codex_mother_integration_20261028` | 4768 | 305.66 | 12 | 615.88 |
| `XiangShan-rtl-pre94` | 0 | 0.00 | 0 | 0.00 |
| `XiangShan-scala-cov` | 0 | 0.00 | 0 | 0.00 |
| `XiangShan-test` | 28 | 0.00 | 6 | 6.91 |

### 5.2 删除前仍需处理的外部依赖

- RM worktree：C/E旧身份、编译来源清单和NPI/buglist中的绝对波形路径；迁移后保留旧路径映射与摘要，不修改旧运行事实。
- L2TLB验证worktree：r4→r3，r7/r8→r4→r3的build_memblock符号链接。
- AMO worktree：eda01历史进程72967/72990/73135等仍存在；本轮没有终止。先确认归属和用途，收敛后才处理目录。
- eda01另有主目录旧编译进程以及未登记目录`.codex_fault3_sq_cancel_20261012`的旧进程；不属于本次14个worktree的可删除授权，不擅自处理。
- 母分支和虚拟化worktree：代码已整合或有对应适配提交，但历史失败波形可能仍是正式文档证据，须逐项归档。

本轮最终建议：1个明确删除候选（pre94）；3个归档/迁移后候选（RM、母集成、虚拟化）；1个代码已合入但有进程占用（AMO）；其余8个附属worktree有未提交内容需保留。主目录继续保留。

## 6. 本轮操作边界

本文仅保存实际证据和后续入口，没有实施删除或再次回归。继续任务时先阅读本文并复核最新工作区、进程、证据和账本；任何后续变化以新时间戳补充，不覆盖本快照。

## 7. 2026-12-01 主分支恢复实录（后续状态）

用户随后授权直接删除11个附属worktree及其目录内资料；已完成删除和相关AMO进程收敛，目前只保留主目录、XiangShan-scala-cov和XiangShan-test。以上第5章为删除前历史快照，不再表示当前目录存在。旧RM worktree内波形已删除，外置原结果不覆盖。

用户已授权依据回归和Buglist规则修复本轮RM及测试框架问题；没有RTL修改授权。主分支HEAD为46a1b2770624fc5c29877193aee0b90bd2d841c3，2718项输入内容与旧清单一致，使用主分支真实路径重新冻结；不能把旧路径身份当作新运行身份。

恢复目录：`/nfs/home/lixiangrui/.tmp/main_resume_20261201`。原34项cfg、seed和参数保存在`remaining34.json`及`frozen_cfg/`；主分支来源在`source_manifest.json`。主分支fresh compile三原失败seed，mode为`main_sta0_debug_20261201`，权威RTL仍为`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan`。

专项结果`sta0_debug3/results`：controller.rc=1，3 FAIL、0 PASS、remote_unknown_jobs=0；controller已退出。seed1529478006/949912562/1889741136分别在4782.900ns、5538.400ns、2403.400ns复现原STA0检查错误。新波形在主仓`mem_ut/ver/ut/memblock/sim/main_sta0_debug_20261201/wave/`，实际信号证据是恢复目录的`sta0_<seed>_npi_remote.jsonl`。未带remote后缀的NPI文件为本地license失败，无信号证据。

主端波形核查：前两样本MAB入队和最终写回均trigger0，疑似既有W38根因；第三样本Uncache请求nc0、memBackTypeMM1，SQ mmioStout经otherStout输出STA0，debug MMIO/NC均0，支持框架仅凭debug位判断来源不足。三者仍须有效独立review，不能自动统一归为已知RTL绕过。

当前状态为**PAUSED_ANALYSIS**：独立评审任务正文传递反复失败，未形成有效责任分类及方案review，尚未修改源码或恢复31个非FAIL任务。coding授权持续有效，不是等待用户授权。正式PASS仍16513，待处理选定任务仍34，本轮专项新增信用0。继续时先读恢复目录`TASK_REVIEW.md`与`execution_state.json`，完成独立review、正式缺陷记录及最小修复，再原seed复测和恢复。


### 7.1 责任分类及修复进展

2026-12-01后续已完成有效独立review，原“传输失败、未coding”是历史暂停点。两MAB seed1529478006和949912562经过sta0_review_a/b两轮独立确认，为W38既有RTL trigger元数据问题复发，补入原章节，不改RTL、不计PASS。seed1889741136为PBMT IO主存背衬SQ写回被框架误拒，已登记W49测试框架章节并完成正式方案最终review。

仅修改两个SV：adapter原fatal条件末端增加当前有效MONITOR来源的Store MMIO tag；software-only夹具尾部改22..40连续空batch。原trigger、CBO/flushPipe、生产gap、唯一STA0、总线及最终效果检查保持。独立实现review见恢复根implementation_review_cli.md和主仓AI_DOC/plan/test_framework/review_doc/undo/memblock_sta0_pbmt_io_fixture_implementation_review_20261201.md。2718项源码清单只有这两个SV摘要变化，新清单source_manifest_fixed.json。

fresh compile专项fix_probe2已编译PASS。软件fixture原seed19301130在200.500ns完成217项检查，UVM0、正常finish，任务已PASS；真实DUT原seed1889741136/10000请求仍运行，尚无最终结果，专项信用仍0。待整批稳定收尾后运行两个MAB负向和既有DCache gap自测，再正式恢复。

恢复集合resume32.json及known_blocked2.json已独立review，32+2精确覆盖原34，无历史PASS、deferred、withdrawn重叠。正式当前PASS16513；分区为可执行32、已知阻塞603、暂缓125、用户撤回3527，总计20800。即使32全部通过，整个campaign仍不能称COMPLETE。下一正式批使用新空结果目录、总池20、UVM_NONE、无波形/coverage/fcov、monitor/record、error-limit1和原参数；专项PASS不自动增加正式信用。


### 7.2 原seed验收通过并恢复正式32项

2026-12-01T11:58:19.409113+08:00：fix_probe2全局2/2 PASS、rc0、unknown0；PBMT IO完整10000请求1452188.400ns TEST_PASS，fixture217检查通过。negative3的两MAB仍原时刻原fatal（预期负向，保持RTL阻塞）；gap software自测首次UVM_NONE隐藏PASS标记被保守判INCOMPLETE，原记录保留，仅提高UVM_LOW后gap_negative严格1/1 PASS。所有专项controller均已退出，mode可复用，专项信用0。

正式32结果根/nfs/home/lixiangrui/.tmp/main_resume_20261201/resume32/results，复用本次fresh compile、source_manifest_fixed和同simv/fingerprint，新的run_identity在首seed前冻结。资源采样256CPU、可用约531GiB、共享盘618GiB，总池20。按recovery32_review.md受审原seed集合恢复，UVM_NONE无波形、monitor/record首错联停保持。运行中不更新PASS信用；收尾后按真实RC、UVM和完整结束证据认证。


### 7.3 正式32项首错联停

2026-12-01T12:15:19.239492+08:00：resume32全局已稳定退出rc1，4PASS、1FAIL、19ABORTED、8PENDING，unknown0、record_infra_failure0、simv_changed0、peak_live20。失败group204 / fcov_r8_dcache_error / seed2140121131在170588.400ns触发INT_WB_STA0_TRIGGER_PROVENANCE；不能仅据相同ID判为已知MAB，正在failure204_debug新mode保持原cfg/seed/10000请求fresh compile波形复现。

4个PASS为59004063、2123511566、408269203、1047301404，等待独立完整证据认证，尚不增加正式16513信用。19个联停及8个未开始均保留原seed；当前状态PAUSED_ANALYSIS。此前最小框架修复和原seed专项通过保持有效，不因新失败撤销既有证据。


### 7.4 四项正式通过认证

2026-12-01T04:20:14.612728+00:00：resume32四个PASS经两份独立只读认证，主端再次核验原结果及最终日志摘要、退出和完成证据后仅加账一次。正式PASS16513→16517；选定待处理28（失败2140121131及27个ABORTED/PENDING原seed）。全局余量4283包含已知阻塞603、暂缓125、撤回3527及上述28，状态仍PAUSED_ANALYSIS。证书为恢复根resume32_credit_certification.json及resume32_credit_certification_cli.md。

新failure204_debug fresh compile和原seed波形复现已稳定退出，170588.400ns重现相同fatal，unknown0。正在独立责任review，不提前记为RTL问题。


### 7.5 新失败定责及27项恢复

2026-12-01T04:23:14.563486+00:00：2140121131经sta0_review_a和b_cli独立确认，属于W38既有MAB parent trigger RTL缺陷。完整流程、波形和review补入W38原章；不改RTL、checker或失败结果。已知阻塞604，正式PASS16517，可执行27、暂缓125、用户撤回3527，总计20800。恢复根resume27.json为19ABORTED+8PENDING原seed、原cfg与参数，2718源码摘要无变化，复用fresh compile产物；新结果resume27/results，总池20、UVM_NONE无波形，monitor/record首错1。


### 7.6 正式27项收敛及26项认证

2026-12-01后续resume27运行收敛为26PASS、0FAIL、1ABORTED、0PENDING，父controller真实退出143，unknown0、record_infra_failure0、simv_changed0。最后group187 / fcov_r6_store_attr_nc_mmio / seed2109265344长时间terminal_done_uid0、next_uid83停滞，主agent主动TERM保留现场，不是用户要求停止。脚本stop_reason固定文字不改变实际发起人。

26个PASS经主端及独立CLI逐项验证真实ACK/RC/退出、finalized、完整业务完成、TEST_PASS、UVM双零、finish、2718项source及simv，并与历史16513及resume32四项去重。证书为`/nfs/home/lixiangrui/.tmp/main_resume_20261201/resume27/main_certification.json`，独立报告为`/nfs/home/lixiangrui/.tmp/main_resume_20261201/resume27_credit_review_cli.md`。已仅加账一次，正式PASS16517→16543；分区为1待处理、604已知RTL阻塞、125暂缓、3527用户撤回，总计20800。该池整体不是PASS。

原seed2109265344的LOW+FSDB诊断在616.750ns明确issue开关0后返回。七路DUT发射valid从1000ps起至波形终点691268500ps恒0，无真实接收；LSQ只入队导致停滞。责任及最小方案独立review通过，属于W49已有独立cfg遗漏issue的同根框架问题，补原章，不登记新RTL。仅生产cfg新增中文注释与MEMBLOCK_DISPATCH_ISSUE_SEQ_EN=1，保留cfg原64与campaign覆盖10000等其余参数；旧冻结证据不改。新2718项source仅此runtime cfg摘要不同，source_manifest_issuefix.json、新冻结frozen_cfg_issuefix/group_187、新清单stall187_retest.json及新结果stall187_retest/results用于原seed专项；尚未获得专项结果，不能计该seed通过。


### 7.7 最后一项修复验收及本轮最终状态

2026-12-01：group187原seed2109265344已完整通过10000请求，1450929.000ns正常结束。新结果`/nfs/home/lixiangrui/.tmp/main_resume_20261201/stall187_retest/results`严格1/1 PASS、父rc0、EXIT_CONFIRMED、UVM双零、unknown0、record_infra_failure0、simv_changed0；其余未完成分类均0。2718项新来源和simv核验一致，独立责任、方案、实现和终态验收均已通过。最终独立报告为`/nfs/home/lixiangrui/.tmp/main_resume_20261201/stall187_final_certification_cli.md`。

该次完整原seed修复复测同时结清此前ABORTED的原名额，只授信一次，不另跑一轮重复计数。正式PASS16543→**16544**。本次选定34项最终为**31 PASS + 3既有RTL阻塞**，已无尚未运行或尚未验收的可执行项；3个保留阻塞为group204/2140121131、group205/1529478006、group206/949912562，均W38既有MAB parent trigger缺陷，原失败和波形保留，RTL未修改。

跨轮分区：PASS16544、已知RTL阻塞604、暂缓125、用户撤回3527，互斥总计20800。整体最终状态为**STOPPED_RTL_CONFIRMED**，不能称整个campaign COMPLETE。逐项状态见`/nfs/home/lixiangrui/.tmp/main_resume_20261201/selected34_current_status.tsv`，账本为`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/campaign_state.tsv`，最终状态为恢复根execution_state.json。所有本轮controller已退出且unknown0，审计为恢复根final_controller_audit.json。

本轮改动未git commit或push。用户另行维护的RTL测试点CSV、README及module_dependency_audit未纳入本轮修改；本轮范围diff --check通过。下一轮如处理保留RTL，应单独明确RTL coding授权；不得通过关闭checker或替换seed把已知失败写成PASS。
