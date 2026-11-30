# basicTest 全量清单与百 seed 回归记录

日期：2026-11-24。版本：V2；分支：`mem_ut_uvm_v2`；核验提交：`15101253e2874df71a3e8590d930a901d778a4d4`。

## 1. 名词与统计口径

- testcase：本轮统一使用 UVM 入口 `basicTest`。
- VSEQ：组织各组件测试序列的虚拟序列；具体场景由 VSEQ、cfg 及临时参数共同确定。
- seed：随机种子；同一固定场景使用不同种子，通常改变延迟、仲裁或随机数据，不改变手工主表的固定关系。
- 主表项：测试框架主表中的一行，可能是访存，也可能是 CSR、失效或存储效果检查控制项。
- 固定场景：请求数量由手工构建或有限矩阵决定，不使用公共主表数量参数扩量；多数属于定向测试。
- UID：测试框架中一条逻辑指令的编号；同一 UID 被冲刷后可出现新的执行实例。
- 翻译派生参考：最新实现于真实提交同步回调中读取公共 CSR/PTE 后计算的地址、权限和异常结论；不长期保存每 UID 期望页表。
- RM：参考模型，同步捕获派生预期，后台按提交顺序比较独立实际证据。
- PASS、FAIL、ABORTED、未启动：分别为通过、失败、被批次联停、尚未调度；后三者均不能计为通过。

## 2. 清单与执行范围

正式清单：

- [真实 DUT 用例清单](../../seq/basic_all_real_dut_testcases_20261124.csv)：205 个组合。
- [软件和框架自测清单](../../seq/basic_all_soft_framework_testcases_20261124.csv)：11 个组合。

总计 216 个组合，116 个可运行 VSEQ 入口。173 份 cfg 与这些入口配对，不能按 VSEQ 与 cfg 做笛卡尔积。
抽象基类 `memblock_csr_scalar_stress_vseq_base` 不作为独立运行入口。另有四份 cfg 属于独立的非 basicTest
软件 testcase，未混入本轮范围。

按用户要求，排除最近两个已知 RTL 根因涉及的 8 个组合，清单中保留排除原因。剩余 208 个组合，每个
运行 100 个 seed，总计划 20800 次。排除项涉及 W46 CMO 异常状态机重入及 W47 NC Load 异常地址被覆盖，
没有扩大为排除全部 CBO、NC 或异常测试。

| 场景类别 | 未排除组合数 | 每 seed 的规模 |
|---|---:|---|
| 公共主表场景 | 90 | 10000 主表项；控制项与业务访存分别统计 |
| routed PPN 公共主表 | 1 | 10000 主表项 |
| CSR 标量压力 | 4 | 10000 业务访存，保留控制项后总表为 10010/10012/10016/10025 |
| DTLB 固定矩阵 | 78 | 保留矩阵；实际请求及探测次数从完成日志记录，不能用检查次数代替 |
| StoreUnit 固定模式 | 8 | 两管线合计 2、4 或 10 笔 STA 输入，见 CSV |
| CBO 定向主表 | 7 | 6 笔访存，部分另有 1 个存储效果检查项 |
| PMM 定向主表 | 4 | 4 笔访存 |
| cancel 定向主表 | 1 | 3 笔访存 |
| PBMT 响应异常定向主表 | 1 | 2 笔访存 |
| manual control | 1 | 1 笔访存及 3 个控制项 |
| 后端控制帧运输自测 | 1 | 无业务访存，检查真实 driver 的控制帧运输 |
| 软件和框架自测 | 11 | 无真实 DUT 业务访存，保留软件检查规模 |
| 空基线 | 1 | 无业务访存 |

固定场景主要是定向用例，也包含模块固定矩阵和软件自测。手工关系固定不代表所有时序和数据固定；
100 个 seed 的有效随机维度由各场景实现决定，不承诺每次都生成不同的业务指令。

### 清单独立复核修正

1. `memblock_dtlb_hwpf_training_vseq` 和 `memblock_dtlb_sms_training_vseq` 支持公共主表扩量，但原 VA 窗口
   仅 64KiB。仅这两个组合在运行参数中增加 `+MEMBLOCK_MAIN_VADDR_RANGE=10000000`，即 256MiB，
   配合 10000 主表项；不修改原 cfg 或测试源码。
2. StoreUnit 基类默认 single，实际两管线各一笔，共 2 笔 STA 输入；已更正清单 id158。
3. 旧 cfg 中未注册参数 `MEMBLOCK_CROSS_16B_SAME_LINE_WT` 仅作静态警告保留，未声称其生效。

独立清单复核报告：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/inventory_independent_review.md`。
执行清单 JSON：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/inventory.json`；复核前版本另行保留。

## 3. 首批结果与原 seed 复现

首批为清单 id040：`basicTest / memblock_dispatch_real_smoke_vseq / tc_dispatch_real_smoke`。
运行覆盖仅 `+MEMBLOCK_MAIN_TRANS_NUM=10000`，计划 100 seed，使用 monitor、record 和首错联停。
远端重新编译通过，已启动 seed 的日志确认主表规模为 10000；首错时尚未执行完这些请求。

| 轮次 | PASS | FAIL | ABORTED | 未启动 | 远端未知进程 |
|---|---:|---:|---:|---:|---:|
| 首批 100 seed | 0 | 1 | 9 | 90 | 0 |
| 原 seed 单次 debug | 0 | 1 | 0 | 0 | 0 |

首错 seed：`1682102589`，仿真时间 `20118.900ns`：

```text
RM_LS_COMPARE uid 120 first VPN completed UID translation unavailable
```

含义：UID120 到达故障提交比较边界时，RM 无法取得该次执行的第一页翻译参考。原参数 debug 稳定复现
同一错误。报错位置属于 RM，不等于已确认 RM 根因，更不能据此认定 RTL 缺陷。

原批次：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/runs/000_dispatch_smoke`。
Debug：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/debug/000_seed1682102589`。
两轮 `summary.log` 均确认 `remote_unknown_jobs=0`，controller 已退出。没有启动后续组合。

波形绝对路径：

```text
/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/XiangShan/mem_ut/ver/ut/memblock/sim/basic_all100_20261124_debug/wave/tc=basicTest_ts=memblock_dispatch_real_smoke_vseq_cfg=tc_dispatch_real_smoke_seed=1682102589_rtl_eda_reg_20261124_095438_1224897_18296.fsdb
```

## 4. 早期分析与恢复条件（历史）

当前执行 worktree：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_memblock_rm_shared_context_20261124`。用户已授权并实施最新公共翻译参考与控制解耦方案；最终完整编译、基础仿真和 RM 软件专项（96 场景、191 检查）已通过。原 seed `1682102589` 已按原参数完整通过 10000 主表项复测，controller rc=0、summary/results均PASS、remote_unknown_jobs=0，UVM_ERROR/FATAL均0。新增边界自测及专项矩阵仍在验收。控制器和结果位于 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/original_seed_1`，专项全部通过后恢复原 9 个 ABORTED seed 和 90 个未启动名额。历史 E1 保护方案不再实施，最终以公共解耦方案及 implementation review 为准。

### 历史责任分类与原恢复条件

以下保留发现时的责任分类和旧 E1 方案讨论；其中等待授权、保留 UID 页表快照等描述已被本轮授权及公共解耦方案替代。

当前状态：`PAUSED_AUTH`。源码未修改；首错已通过独立责任分类，确认是新发现的测试框架翻译参考生命周期缺陷；最小修复方案已通过第二轮独立评审，无必须修改项。正式记录见 [W48 缺陷记录](../../buglist/rm/v2/rm_buglist_2026-W48_20261123.md)。

已确认的日志顺序：

1. `19355.900ns`，UID120 保存 VPN `0x8cc21` 的历史完成响应，token244、response sample1891、generation115。
2. 波形中 `19365.900ns` 起 UID120 的 Load PF 写回 valid 拉高，`19370.900ns` 边沿可采；`19373.400ns` 为框架处理该事件的日志时刻，ROB 为 `0/120`。
3. `19943.400ns`，释放 UID120 的 LQ 映射；该操作本身不清翻译参考。
4. `20095.900ns`，同 VPN 的 token415 新请求被接受，sample3986。
5. `20118.900ns`，UID120 故障提交比较报缺少第一页参考。
6. `20135.900ns`，token415 才完成，不能用这次未来响应补作 UID120 过去执行的参考。

独立责任分类及主 agent 复核确认，共享请求标记按 VPN/翻译阶段寻找 WAITING 候选，未排除已经写回的 UID；其
`mark_request_fire()` 会清除 issue 时保存的命中参考。已将请求、普通响应及同代 fence/release 的参考写入口一起纳入保护，补齐同拍 WB 完整水位。独立波形和源码复核支持测试框架归因，没有新 RTL 缺陷证据。

已按项目 Buglist 规则登记测试框架责任；[修复方案](../../plan/test_framework/plan/undo/memblock_completed_translation_reference_protection_plan_20261124.md)已通过最终复核，当前等待测试框架 coding 授权。测试框架修改需明确 coding 授权；不能通过关闭检查、
提交时回查当前映射或使用未来响应绕开错误。获准修复后必须重新编译，先以原参数和原 seed 完成专项复测，
再恢复 9 个原 ABORTED seed 及 90 个未启动名额，保留各轮结果且维持该组合总计 100 个通过 seed 的目标。


## 5. v3专项失败与修复历史（2026-11-25）

当前状态：`PAUSED_ANALYSIS`。新worktree解耦实现已通过多轮独立实现review；最新编译产物的`virt_soft_final_3`完成107场景/217检查，`original_seed_final_3`完成原seed1682102589与10000主表项，controller/summary/results均PASS且UVM0/unknown0。

`special_final_3`的前14项专项通过（包括修复后的074 PBMT、manual control、PMM、AMO、CBO）。第15项102，seed6112424，dtlb_03_cross，在493.300ns驱动DTLB旧路径`io_requestor_0_req_bits_isPrefetch`失败；原参数debug102_1完整重编译复现同错，远端进程已收敛，unknown0。后两专项184/199未启动。

主agent根据真实compile日志确认本轮权威RTL位于`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/RTL/XiangShan/build/rtl`，实际请求字段为`fromHwPrefetch`；worktree/build/rtl仍指向另一套旧产物，不能作为本次编译对象。正在独立review路径与缺省字段适配闭包，未放宽驱动失败或功能检查，当前无新RTL功能缺陷证据。

证据根：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124`。正式208组百seed回归尚未release、未启动；目标20800次不变，原seed专项只计040组一个名额，其余专项不计正式100seed。当前代码尚未commit，plan仍在undo，待专项全部验收后归档。


### 2026-11-25专项102后续状态

原seed6112424完整重编译后，旧fromHwPrefetch路径适配首错消失；功能矩阵在LD3出现权限X。debug102_2再次完整重编译稳定复现，独立波形确认fixture漏驱动size，X经访问末地址、预PF传到真实pf_ld，PF0同构。当前为测试框架责任，暂无RTL缺陷证据。最小方案独立review中，尚未实施size修复。原14专项PASS保留，102整体未通过，184/199未跑，正式208组合百seed回归仍未放行。详情见本轮W48 RM周文件新增独立章节。


### 2026-11-25专项102修复复测

size最小方案独立review通过后完成实施，原seed6112424完整重新编译，real102_retest_2已PASS：48请求/48返回/24矩阵/8初始化，controller rc0、UVM_ERROR/FATAL0、remote_unknown_jobs0。最新源码最终验收改用全新final_runner_v4输出：107场景217检查、原seed10000请求和17专项，保留v3失败历史。正式208组合20800 seed回归仍未放行，不能用专项结果提前计入全部正式名额。




## 6. 最新统一验收与正式恢复边界（2026-11-25）

2026-11-25最终v4验收：同一最新源码编译产物的107独立场景/217检查自测、原seed1682102589的10000主表项以及17项原参数专项全部实际PASS（19/19）；controller rc=0、summary/results PASS、UVM_ERROR/FATAL=0、remote_unknown_jobs=0。原102在real102_retest_2完整重编译通过48/48/24/8。独立final_static_audit_v4为PASS，覆盖33源文件、97连续说明块。

本次仅完成实现与19项专项验收；正式208组×100名额=20800次尚未完成，原seed只计040组1次，剩余20799次仍须按原manifest恢复。不得把本状态标成整个正式campaign的COMPLETE；8个既定RTL关联排除项保持。

当前不是等待授权或分析阻塞：用户授权范围内的修复、独立review和专项验收均已完成；原040组FAIL1/ABORTED9/未启动90仅保留为历史，原seed最新PASS计1名额，9个ABORTED与90个未启动仍按原seed恢复。正式campaign实际启动、完成和停止状态由原控制器独立记录；此处不代写RUNNING或COMPLETE。

## 2026-11-25 正式回归005暂停与修复

040、000、001、002、003、004已各完成100 seed，共600/20800；040每seed均10000主表项，固定场景保持原规模。
005原seed1758590809及1546005922在313.300ns报取消快照depth15/bound14，原批联停收敛、其余98未启动。
原参数debug同点复现，独立review及主agent NPI确认定向线程仍写旧redirect队列，实际redirect始终为0；属于测试框架适配遗漏。
仅将定向注入端改为现有公共intent并消费自身批准通知，保留3条主表、全部victim保护、非零LQ/SQ检查和容量14。
原两个seed在shared_ctx_decoupled_005_fixed fresh compile全部PASS，controller rc0、UVM0、unknown0，有效参数与原批字节一致。
结果：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure005_original_retest1`。
专项不重复计数，恢复放行后已通过应为602、剩余20198；新计划为after005_resume_plan，旧执行目录与失败证据不覆盖。
实施review：`AI_DOC/plan/test_framework/review_doc/undo/memblock_directed_cancel_intent_implementation_review_20261125.md`。
实际恢复启动和后续停止点以campaign_state.tsv及新controller记录为准，不能把修复完成当成整个campaign完成。

005收尾补充：相邻000、074及199均已严格PASS，199完成10000主表项；恢复控制器独立review PASS，原seed及命令冻结不变。修复源码与文档将单独本地提交，随后实际启动after005计划。


## 2026-11-25 正式回归021既有RTL阻塞与后续恢复

040及000–012各100 seed严格通过，累计1400/20800；005含原FAIL2专项及正式恢复98，未重复记账。
021的首3个原seed在STA0 trigger来源检查失败，剩余97未启动；原首seed1975115625保持原MAIN10000重新编译debug，同1946.050ns复现。
两轮独立定责及主agent复核确认与W38既有MAB parent trigger遗漏同根；详见W38原章节本次复现补记，未新建重复Buglist。

021不修改RTL或checker，也不调整跨16B激励，100个原名额及全部失败/未启动证据保留。
根据用户已有问题继续的要求，新after021恢复计划只运行022起193组19300个原seed，首组fresh compile，后续复用同mode产物；
monitor/record/error-limit1、jobs20、timeout1e8、实际请求数均保持。旧after005执行计划不重跑。
计数恒为1400已PASS+100已知阻塞+19300待执行=20800；后续全通过也不能将整个campaign写成COMPLETE。
新计划路径：`/nfs/home/lixiangrui/.tmp/basic_campaign_20261124/after021_resume_plan/manifest.json`；实际启动、首错与进度以新controller/ledger为准。

## 主分支历史状态补充（2026-11-30）

主测试分支在2026-11-24保留的旧记录为：当时状态标记`PAUSED_AUTH`，认为源码未修改，等待测试框架 coding 授权；原批次 FAIL1、ABORTED9、未启动90，专项复测尚未执行。该记录对应早期 E1 保护方案，随后用户明确授权并在 worktree 实施了公共翻译参考与控制解耦方案，因此此处只保留为历史快照。后续实现、review、原 seed复测、专项验证与正式回归状态，以上游合并后的 buglist 和当前 campaign 证据目录为准。

历史路径：worktree 实施前，主分支曾引用已改名/替代的`AI_DOC/plan/test_framework/plan/undo/memblock_completed_translation_reference_protection_plan_20261124.md`；该方案由`AI_DOC/plan/rm_plan/do/memblock_rm_shared_context_decoupled_formal_plan_20261124.md`取代。
