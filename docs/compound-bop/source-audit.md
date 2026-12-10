# Compound BOP 数据与结构审计

本文对应 [架构提案](compound-bop-architecture.md)。采样基准、学习策略、请求计数位置随实验而异，下面给出复算入口。配套小文件集中在 `evidence/`，原始大型仿真日志与 FIR 可在给出的归档路径读取。

<a id="rtl"></a>

## 实现与设计沿革

- **规范参考**　架构委员会 XPP-26007 的分支提交为 `50d2691933ed083057b7c273450e3230d0a514e8`，文件 Git blob 为 `a26610b09c67535c46c400a94c49a0e0d8f845b3`。经 GitHub Contents API 读取全文，其组织从访问序列的观察导出训练方案，再列实验及硬件成本。本提案采用该论证顺序。本次基线的 offset 数和存储位取自原始双 BOP 的实际 FIR。[XPP-26007](https://github.com/OpenXiangShan/architecture-committee/blob/xpp-26007/xpp/xpp-26007.md)
- **早期 RTL 评审**　常规训练流水、满 DQ 只丢延迟副本、RR 先消费、Student 后释放、phase fence 和同页 PA 快捷路径来自 11 月 26 日评审。默认策略数值以 12 月 2 日已运行的提交为准。[原评审](</nfs/home/lixin/kmhv3-rtl/perf/XiangShan/docs/compound-bop-rtl-review-20261126.md>)、[原 RTL 设计与 GEM5 扫描历史](</nfs/home/lixin/kmhv3-rtl/perf/XiangShan/docs/compound-bop-rtl-design.md>)
- **最终配置**　33% run 的工作流名称包含待测 XiangShan 提交 `7b97fc960a9cffd8ef39f993900ca6568daec346`，该提交的 XSCache gitlink 为 `7b171ef6b95628bd95ffaf5d18345f11c1827d21`。`git ls-tree <root> XSCache` 可复核。工作流自身的调度分支由 GitHub 单独记录。本文的配置、面积和行为以这个待测 gitlink 为准。[33% run](https://github.com/OpenXiangShan/XiangShan/actions/runs/46808076756)、[XSCache 冻结版本](https://github.com/OpenXiangShan/XSCache/tree/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/compoundBop)
- **原始双 BOP**　归档 `LegacyDualBOPConfig` 在同一 DefaultConfig 中将 Compound 替换成旧的 `BOPParameters()`。实际例化的 P/V 局部参数由 `Prefetcher.scala` 覆盖。读取两个真实实例的 RR、score、FilterTable、DQ 和输出，能够核对 P37/V72、P8/V4 槽、P2048/V4096 位、P 不跨页和 V 可跨页。旧的两个关键源码文件与冻结配置归档的 SHA-256 匹配。[局部配置](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/Prefetcher.scala#L308-L365)、[旧实现](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/BestOffsetPrefetch.scala)、[配置替换](</nfs/home/lixin/tmp_ci/compound-bop-spec06-gcc16-0.3c-20261125-181526/legacy-dual-bop/LegacyDualBOPConfig.scala>)、[哈希核对](evidence/rtl-source-provenance.json)

| 设计陈述 | 冻结源码位置 |
|---|---|
| offset 列表、V/P 域配置、全部参数和派生位宽 | [CompoundBOPParameters.scala](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/compoundBop/CompoundBOPParameters.scala#L9-L175) |
| trainCommit、phase 交接、边界发射、fullVAddrBits、same-page 地址、计数器 | [CompoundBOP.scala](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/compoundBop/CompoundBOP.scala#L14-L155) |
| 连续前缀 lane、bank 判定、score 饱和、roundDrain、domain winner、fallback | [TeacherScoreTable.scala](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/compoundBop/TeacherScoreTable.scala#L68-L208)、[BankedRecentRequestTable.scala](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/compoundBop/BankedRecentRequestTable.scala) |
| 双指针 DQ、到期条件、独立释放、满时丢副本 | [SharedDelayQueue.scala](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/compoundBop/SharedDelayQueue.scala#L11-L62) |
| `pairs_low9`、每槽单端口 SRAM、立即/延迟源、按行 valid、phase 清表 | [StudentFilterTable.scala](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/compoundBop/StudentFilterTable.scala#L16-L137) |
| pool/C/N/M、best、extra 排名、Vbest 翻转、原 P 的反向 marginal、每域注入替换与 issue gate | [StudentCoverageLearner.scala](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/compoundBop/StudentCoverageLearner.scala#L32-L276) |
| TLB 重试、去重键、两域独立 buffer、两路仲裁器、recent 可选结构 | [CompoundPrefetchBuffer.scala](https://github.com/OpenXiangShan/XSCache/blob/7b171ef6b95628bd95ffaf5d18345f11c1827d21/src/main/scala/coupledL2/prefetch/compoundBop/CompoundPrefetchBuffer.scala#L21-L374) |

<a id="trace"></a>

## Trace 的观察点与数据

| 结论 | 数据口径及文件 |
|---|---|
| bwaves 双路使用 +32、+2，仅合并候选会失去这些偏移 | 十个敏感切片的固定输入 trace，早期 merged D2 原型。见研究记录 §6 的缺口归因，搜索 `bwaves_13153` 和 `+8/+10/+5`。[GEM5 原研究](</nfs/home/lixin/myworkspace/simulator/bankconflict/GEM5/docs/design-docs/ts_bop_degree_study.md>) |
| 对 P 施加 300 拍延迟，双域本地目标覆盖从 75.66/59.36% 变为 72.58/57.83% | 回放配置 V2/P2，仅切换 P 的 delayed insertion。两组加权为 checkpoint-weighted、access-weighted，读取 `local_coverage`。十个切片测量期数据。[聚合 CSV 快照](evidence/trace-delay.csv)、[逐片 CSV](</nfs/home/lixin/myworkspace/simulator/bankconflict/GEM5/docs/design-docs/images/ts_bop_async_dual_context_checkpoint.csv>) |

<a id="gem5"></a>

## GEM5 完整 0.3c 与 16 片求解

| 配置 | SPEC2006/GHz | 来源 |
|---|---:|---|
| 原始双 BOP | 22.930199 | [run 44481902345](https://github.com/OpenXiangShan/GEM5/actions/runs/44481902345)、[分数快照](evidence/gem5-44481902345-score.txt) |
| 早期默认 Compound | 22.948302 | [run 44481907978](https://github.com/OpenXiangShan/GEM5/actions/runs/44481907978)、[分数快照](evidence/gem5-44481907978-score.txt) |
| trial_0168，1 test | 22.952753 | [run 45348831151](https://github.com/OpenXiangShan/GEM5/actions/runs/45348831151)、[分数快照](evidence/gem5-45348831151-score.txt) |
| trial_0149，2 tests | 22.971454 | [run 45348832323](https://github.com/OpenXiangShan/GEM5/actions/runs/45348832323)、[分数快照](evidence/gem5-45348832323-score.txt) |

早期默认与双 BOP 的模型提交为 `5694f90411`，两组 trial 复测提交为 `55107ce6a2`。表中的快照取自四个 run 的 score artifact，artifact ID 依次为 14511743309、14510739270、14902151679、14903170497。相对性能皆以同表第一行原始分数除得。早期默认 Compound 的 issued −5.40% 来自 GEM5 研究文档 §8.3 的全套统计，GEM5 与 RTL 出口的计数语义不同。四个 score artifact 只含分数，trial_0149、trial_0168 的整套 issued 仍缺对应流量汇总。16 个敏感点是搜索集，表中性能是选中 trial 后另跑的整套集合。[历史结果及计数表](</nfs/home/lixin/myworkspace/simulator/bankconflict/GEM5/docs/design-docs/ts_bop_degree_study.md>)、[16 片求解 run](https://github.com/OpenXiangShan/GEM5/actions/runs/45105992694)、[求解记录](</tmp/compound_bop_solver_45105992694_final/history.jsonl>)

<a id="dse"></a>

## 短窗口与静态 DSE

| 证据 | 指标、分母及用途 |
|---|---|
| GEM5 容量 × 宽度 × primary | 六个切片，长窗口 50 万预热 + 500 万测量，七组已复测。各片 IPC 比值等权几何平均，六片实际送 L2 的 `pfIssued_srcs::HWP_BOP` 合计，统一对同轮 maxTestNum=2、每槽 2048 bit、33%。正文的七行、zeusmp 门限两点都来自原报告。同报告注明 GEM5 的 RR 16 项与 Student 64 项延迟队列独立建模，RTL 则共享 16 项基址，Teacher 端口和反压也不同。[实验报告与七组长窗表](</nfs/home/lixin/tmp_local/compound-bop-filter-capacity-gem5-20261203/report.md>)、[长窗原汇总](</nfs/home/lixin/tmp_local/compound-bop-filter-capacity-gem5-20261203/long/summary.md>) |
| 固定流哈希假阳性 | 六片中的五片满足样本条件，固定每片 V/P offset、地址、时间。表命中且精确集合未命中的次数除以训练数，按槽和样本加权。bwaves 行按 1815/2048、924/2048、924/1024 读取为 13.42%、8.64%、17.72%。[CSV 快照](evidence/trace-capacity.csv)、[回放脚本](</nfs/home/lixin/tmp_local/compound-bop-filter-capacity-gem5-20261203/replay_filter.py>) |
| GEM5 secondChance 原型 | 六片 50 万 + 100 万窗口。33% 对 2% 的 IPC 和实际送 L2 请求量持平，33%+SC 对 33% 的 IPC 几何平均和 HWP_BOP 请求总量变化为 −0.423%、+8.36%。报告按计数反推翻转 phase。[完整汇总](</nfs/home/lixin/tmp_local/compound-bop-second-chance-50w100w-20261201/summary/summary.md>)、[计数语义](</nfs/home/lixin/tmp_local/compound-bop-second-chance-50w100w-20261201/summary/field_notes.md>) |
| 连续历史 phase/oracle | 16 条 trace 扫描，正文使用其中 10 条长 trace 的等权表。每条至多 4 万条预热训练、10 万条测量，`roundMax=33`，提前终止关闭，primary/extra 均为 0%，secondChance 开启。使用顶层 `summary.md`，历史 `window-reset/` 有不同的窗口边界定义。[连续历史汇总](</nfs/home/lixin/tmp_local/compound-bop-static-phase-oracle-20261208/summary.md>)、[原始 JSON](</nfs/home/lixin/tmp_local/compound-bop-static-phase-oracle-20261208/summary.json>) |
| RTL secondChance 与 Teacher FIFO | Vbest 的六片短窗观察见 go/no-go 报告，解释了某些切片为何由 P-only 转双发，该报告的短窗推荐早于全套结果。FIFO 的本地六片从 63.4 到 55.0 train/round，FIFO 2→4 的六片 50 万 + 100 万等权 IPC −3.542%、请求数之和 −12.584%、zeusmp IPC −17.481%。[Vbest 逐片](</nfs/home/lixin/tmp_local/compound-bop-second-chance-vbest-rtl-50w100w-20261202/go-no-go-analysis.md>)、[FIFO 2](</nfs/home/lixin/tmp_local/compound-bop-teacher-test-fifo-rtl-50w100w-20261203/result-analysis.md>)、[FIFO 4](</nfs/home/lixin/tmp_local/compound-bop-teacher-test-fifo-max4-rtl-50w100w-20261203/summary.md>) |
| 辅助交叉检查 | 包括早期逐点 primary 门限 CSV、FIFO 固定二进制调 28%～33% 的四片短窗、RTL FIFO 缩表六片短窗及 test1 对照。它们补充局部行为观察，统一 RTL 表的每一行另从 145 片同源重算。[GEM5 primary 门限逐项](</nfs/home/lixin/tmp_local/compound-bop-primary-threshold-combined-20261201.csv>)、[FIFO 四片阈值扫描](</nfs/home/lixin/tmp_ci/compound-bop-fifo-primary-threshold-local-20261207/report.md>)、[缩表六片](</nfs/home/lixin/tmp_local/compound-bop-filter-half-rtl-50w100w-20261203/summary.md>)、[test1 六片](</nfs/home/lixin/tmp_local/compound-bop-test1-threshold-rtl-50w100w-20261208/summary.md>) |

<a id="results"></a>

## RTL 完整结果的数字链路

对 145 份测量日志提取末次 ROB 指令与周期、BOP 出口计数。双 BOP 和旧 Compound 用归档的原始计数/validation 数据。新配置用 `summarize.py::parse_tail` 核对同一次采样中四类角色计数恰等于总出口握手数。以 `expected_slices` 对齐输入、切片和权重，以 `normalize` 对每个输入单独做“加权和 ÷ 该输入实际覆盖率”，再加总 55 份结果。分数从每输入加权 CPI 折算运行时间，各项目求分后作几何平均。JSON 的 `score`、`score_delta_vs_dual_pct`、`traffic.issue`、`traffic_delta_vs_dual_pct.issue` 即主表的四个数值字段。[汇总脚本](</nfs/home/lixin/tmp_ci/compound-bop-0p3c-best-summary-20261210/summarize.py>)、[JSON 快照](evidence/rtl-0p3c.json)、[原汇总](</nfs/home/lixin/tmp_ci/compound-bop-0p3c-best-summary-20261210/normalized-summary.md>)、[CPI 聚合源码](</nfs/home/lixin/tmp_ci/compound-bop-fixed-spec06-0.3c-20261127-sQykwxUH/ci-parse-frozen.py>)

| JSON 键 | 实验来源 |
|---|---|
| dual | `dual-baseline.json` 中 P/V 的 `bop_req`，归档包含 LegacyDualBOPConfig、运行 seed 1322 和测试清单。[原始计数](</nfs/home/lixin/tmp_ci/compound-bop-fixed-spec06-0.3c-20261127-sQykwxUH/dual-baseline.json>)、[基线溯源](</nfs/home/lixin/tmp_ci/compound-bop-fixed-spec06-0.3c-20261127-sQykwxUH/dual-provenance.json>) |
| pct0、pct3 | `pct0/<slice>/validation.json` 与 `pct3/<slice>/validation.json`，性能来自同目录树的 `progress.json`。模型比较证书记录唯一改动为 extra 的 3→0 倍乘常量。[旧版回归](</nfs/home/lixin/tmp_ci/compound-bop-fixed-spec06-0.3c-20261127-sQykwxUH/回归进度与结果.md>)、[构建校验](</nfs/home/lixin/tmp_ci/compound-bop-fixed-spec06-0.3c-20261127-sQykwxUH/zero-build/build.py>)、[证书](</nfs/home/lixin/tmp_ci/compound-bop-fixed-spec06-0.3c-20261127-sQykwxUH/zero-build/threshold-check.json>) |
| sc33 | [run 46808076756](https://github.com/OpenXiangShan/XiangShan/actions/runs/46808076756)，日志目录 `/nfs/home/cirunner/perf-report/cr261202-7b97fc960-DefaultConfig` |
| sc38 | [run 47023954531](https://github.com/OpenXiangShan/XiangShan/actions/runs/47023954531)，日志目录 `/nfs/home/cirunner/perf-report/cr261203-649cb16bd-DefaultConfig` |
| sc43 | [run 47023959964](https://github.com/OpenXiangShan/XiangShan/actions/runs/47023959964)，日志目录 `/nfs/home/cirunner/perf-report/cr261203-23f1d563c-DefaultConfig` |
| fifo33 | [run 47052100370](https://github.com/OpenXiangShan/XiangShan/actions/runs/47052100370)，日志目录 `/nfs/home/cirunner/perf-report/cr261203-2c8970344-DefaultConfig` |
| fifo33_half | [run 47077978334](https://github.com/OpenXiangShan/XiangShan/actions/runs/47077978334)，日志目录 `/nfs/home/cirunner/perf-report/cr261203-7638453aa-DefaultConfig` |

旧版域拆分不分 primary/extra，汇总脚本将各域总数放在对应 primary 字段。域内角色分析应限于有真实 role 计数的五组新实验。12 月 3 日的 33% 报告给出 INT/FP、逐片 seed 差异和未经输入归一的出口合计，后者为 −6.450%。正文用 12 月 10 日统一口径的 −6.126%。差值 5.20 和 7.91 都是同一流量基准的百分点差。未提供同配置重复测量所得的统计置信区间。[33% 历史报告](</nfs/home/lixin/tmp_ci/compound-bop-second-chance-ci-snapshot-20261202/完整回归结果.md>)、[统一结论](</nfs/home/lixin/tmp_ci/compound-bop-0p3c-best-summary-20261210/结论.md>)

<a id="storage"></a>

## 存储位核算与复现

`python3 storage.py` 使用 ripgrep 流式读取两份已展开的 FIR，按模块实例、寄存器类型、存储深度和实际引用的 SRAM 宏名称核对。若归档移动，传入 `--dual <SimTop.fir> --compound <SimTop.fir>`。脚本输出与正文面积表逐行一致。[计算脚本](storage.py)、[输出快照](evidence/storage.md)

- **基线**　运行使用的原始双 BOP 为打包预编译类加 LegacyDualBOPConfig 的产物。`source-context.json` 的两份 Scala 源文件与上述冻结 gitlink 中同名文件逐字节相同，且基线 provenance 包含基准 FIR SHA-256 `b3ddd203f8be1984bb1887527a6dad4ffe27b0cd5cac94b4e207afb18ec9c61a`。预算脚本直接匹配该 FIR 的实际模块。[基线 FIR](</nfs/home/lixin/tmp_ci/compound-bop-spec06-gcc16-0.3c-20261125-181526/legacy-dual-bop/build/rtl/SimTop.fir>)、[基线源码信息](</nfs/home/lixin/tmp_ci/compound-bop-spec06-gcc16-0.3c-20261125-181526/legacy-dual-bop/source-context.json>)
- **Compound**　使用 33% CI 冻结策略对应的本地 Vbest 展开 FIR。构建归档中的 Parameters SHA-256 为 `0161f159cc8b37a583c8c6ead7e83bd3f31a89b0389ab716a17e3c08128c86d0`，StudentCoverageLearner 为 `bbb5ed5ae3e332d582a43f095e9fffc98b29d1ac64430ea1e1435ece5752c77e`。两者分别与 `git -C XSCache show 7b171ef6:<path> | sha256sum` 的结果一致。`build.log` 打印 V/P=72/37、槽=2/6、RR=256/12、bank=4、maxTestNum=2、phase=33/24、DQ=16/300、Filter=2048×8、primary/extra=33/3、secondChance=true、issueThreshold=14、recent 关闭。FIR 的 Teacher 直接连接 BankedRecentRequestTable，二者逐拍传递实际接受的测试及其响应。这些资料与 CI 目标提交核对了策略及本次计数所用的结构和宽度，CI 流量和分数则取自 CI 归档本身。[本地 FIR](</nfs/home/lixin/tmp_local/compound-bop-second-chance-vbest-rtl-50w100w-20261202/build/rtl/SimTop.fir>)、[展开日志](</nfs/home/lixin/tmp_local/compound-bop-second-chance-vbest-rtl-50w100w-20261202/build.log>)、[源哈希](</nfs/home/lixin/tmp_local/compound-bop-second-chance-vbest-rtl-50w100w-20261202/source.sha256>)、[目标 Git 对应关系](evidence/rtl-source-provenance.json)

表项中的 P、V 均指同一个核的一个 L2 预取器，1 KiB = 8192 bit。score 的 offset 列表是常量。注明为 valid 的字段已计入相应行，避免重复计算。

| 行 | 原始双 BOP 的字段与公式（bit） | 最终 Compound 的字段与公式（bit） |
|---|---|---|
| RR tag + valid | 2×256×(12+1) | 4×64×(12+1) |
| 覆盖位与行 valid | 覆盖 4×4096 + 8×2048，valid 为 4×64+8×32 | 覆盖 (2+6)×2048，valid 为 8×32 |
| Teacher 分数 | (72+37)×5 | 109×5 |
| Teacher 控制 | 每域 3 份 offset（prefetch、best、phaseBest）、指针、round、bestScore、4 个布尔量，V 为 3×10+7+6+5+4=52，P 为 3×7+6+6+5+4=42 | state 2、phase 1、basePtr 7、round 6、outstanding 3、全局 score/ptr 5+7、两域 score/ptr 2×(5+7)，共 55 |
| Pool | valid + offset + absOffset + conf + 上期与本期 C，V 为 4×(1+10+10+2+12+12)，P 为 8×(1+7+7+2+11+11) | 8×(1+9+2+12+12)，比较时算绝对值 |
| 双向 M | 无 | 2 个方向×2 个 V 槽×6 个 P 槽×12 位 |
| N、selected 和域 gate | N 为 12+11，selected 的 offset 及两布尔位为 (10+2)+(7+2)，两域 gate 为 2×4 | N 为 12，两个 selected 各 9 位 offset 加 valid、domain、role，域 gate 为 2×4 |
| DQ | V/P 各 16 项，两组行为 16×(44+10+1)+16×(42+10+1)，加两组 head/tail 共 2×2×4 | 16×(50+9)，另有 3 个 4 位指针、2 个 5 位 occupancy。总 966 |
| 训练队列 | 两组 4×153 bit + 每组 2+2 位指针、1 位满标志，共 1234 | 一组 4×153+2+2+1=617。每份训练 bundle 包含 tag 32、set 10、needT 1、source 8、vaddr 44、hit/prefetched 各 1、pfsource 4、reqsource 5、evict_tag/set 32/10、CDP 与训练标志共 5 |
| 请求缓冲项 | V 为 16×(1+44+42+1+4+1+8+10 + valid 1)=1792。P 的一项 skid 为 32+10+44+1+8+5+2+7 + full 1=110 | 16×(1+44+36+1+8+42+1+4+1+9 + valid/outstanding/lifetime 共 3)=2400。36 位为训练 PPN，42 位为物理行地址 |

**合计边界**　上表中域级 gate、selected、Teacher 常驻控制、队列指针及每项标志纳入，未赋位预算的有 SRAM/MBIST 外围、RR/Filter 读写流水、顶层发射 s1（含旧 P 的 s1，与一项 skid 是不同状态）、Student phase 交接暂存、TLB 响应、两级仲裁器和诊断/性能寄存器。组合、时钟树、布线和 SRAM 宏物理形状须另做工艺实现评估。独立复算为 (46,007−25,171)/8192=2.543457 KiB，(46,007−25,171)/46,007=45.29%。[逐项计算结果](evidence/storage.md)
