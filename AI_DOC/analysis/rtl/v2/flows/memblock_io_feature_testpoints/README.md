# V2 MemBlock 一级模块 IO 特性与分层测试点

## 范围与版本

- 初次核验日期：2026-11-29；生命周期组织修订日期：2026-11-30；分支：`mem_ut_uvm_v2`。
- 核验工作树 HEAD：`15101253e2874df71a3e8590d930a901d778a4d4`。这是本次核验提交，不将其冒充为 RTL 生成时提交。
- 功能语义主要来源：`src/main/scala/xiangshan/mem/MemBlock.scala` 及各模块 Scala。
- 实例、接口、位宽和连接准则：本地 `build/rtl/MemBlock.sv` 及其直接实例的 `build/rtl/*.sv`；编译清单为 `build/rtl/filelist.f`。本次不更新源码、不重新生成 RTL。
- 生成头为 `CIRCT firtool-1.62.1`；未找到能证明这些产物生成时完整 Git HEAD 的清单，故以产物 SHA-256 固定分析对象。Scala 用于理解，若端口被裁剪，以生成结果为准。
- 顶层 RTL SHA-256：`21163f7c7bbb207b4d4d253ce4709637ccd12d8dd4e6a4105adf03d8ed5452b0`。

## 本次确认的范围

以用户确认范围为准，正式分析共 **24 份模块文档**：16 份公共模块、6 份向量模块、2 份预取模块。`TLBNonBlock` 三个生成变体合并为一份；`LoadQueue`、`StoreQueue` 是用户特别指定展开的二级模块，其余模块不继续下钻。

排除 `PTWRepeaterNB`、`L2TLBWrapper`、`FrontendBridge`，以及总线互连、流水、复位、性能计数和 MBIST。生成产物仍有 75 个直接实例、51 种类型，这是层次事实，并非本次覆盖分母。

[详细确认范围](confirmed_scope.md)。

## 2026-12-01 按功能行为修订

[当前测试点主表](memblock_feature_testpoints_20261130.csv)覆盖 14 项一级特性，共 1,239 项带编号的场景，其中 1,208 项为叶子。四级、五级按请求、交接、资源竞争、时序或异常结果展开。同一行为在多个槽位、实例或接口上的采集要求按功能编号关联到[逐项采集映射](memblock_capture_mapping_20261201.csv)。

- 从主表选定功能编号，在映射表的“功能编号”列筛选即可查看该功能涉及的端口和条件。已有引用也可以从“采集项编号”反查主表。2,709 条原记录均保留原条件、检查目标、观察位置、采样约束及来源。映射表共 2,738 行数据，包含本轮新增的组合条件、配对采集项和观察缺口。
- 分别记录功能命中与逐端口、逐实例、逐合法取值的命中。主表中用逻辑或连接多路事件时，每一路仍需按映射采集。多边界传递以相应阶段和事务标识核对。来源栏中列为参考的边界沿用原有计分约定。原文中的层级称谓用于追溯，当前归属以功能编号为准。
- 六个槽位的读申请归入一个 LQ 测试点，写申请同理。并发时另查多个槽位申请 LQ、多个槽位申请 SQ、不同槽位分别申请两类队列。SQ 退出则保留首个与后续片段的区别，后一路握手时要核对前一路也完成握手。
- SQ 地址与数据同拍回填覆盖两路地址口与两路数据口的四种配对，并按槽号相同和不同分别采集。同槽是否属于同一笔写请求，结合该槽的分配、重定向与回收记录核对。
- LQ 入队容量门槛列为观察缺口。当前生成 RTL 在指定的黑盒边界未导出该门槛，待取得等价的占用依据后再计入可采集分母。SQ 的容量门槛可直接观察。

本轮完成两轮静态复核。第一轮从功能检查合并范围、仲裁差异与跨接口条件，第二轮从接口和采集映射反查来源、观察范围及采样约束。动态可达性和实际命中率待仿真验证。

## 2026-12-01 模块依赖复核（本轮重整前的快照）

当时的 CSV 含 2,547 个有 ID 的功能行，其中 2,533 个为叶子。相对 11 月 30 日快照新增 168 个五级条件，修订 4 个原检查点。请按[遗漏确认记录](module_dependency_audit_20261201.md)核对归属和隐含依赖，使用[当前 CSV](memblock_feature_testpoints_20261130.csv)查看完整条件。

## 2026-11-30 基线阅读入口

- [最终 MemBlock 特性与分层测试点](memblock_feature_testpoints.md)：主 agent 综合双视角后的功能树和所有叶子的 IO 条件。
- [最终机器可读清单](memblock_feature_testpoints.json)：`functional_testpoints` 为正式功能树；旧 `testpoints` 和 `features` 保留初版观察及统计追溯，不作为当前功能分母；当前一级统计见 `functional_features`。
- [最终测试点 CSV 与分组复核汇总](csv_review_20261130.md)：按已确认格式导出的2379个功能测试点、完整性核对、reviewer与静态验证边界。
- [最终测试点 CSV](memblock_feature_testpoints_20261130.csv)：可直接用于后续测试点评审与拆解。
- [自顶向下分析](memblock_top_down.md)／[映射清单](top_down_mapping.json)：保留初次独立分析，供追溯，当前功能归属以最终树为准。
- [自底向上分析](memblock_bottom_up.md)／[映射清单](bottom_up_mapping.json)：保留初次独立分析，供追溯，当前功能归属以最终树为准。
- [复查总记录](review_summary.md)：24 模块、两方向与最终树的独立复查证据。
- [生命周期修订记录](lifecycle_revision.md)、[独立复查](review_lifecycle.md)、[向量预取及共享边界交叉复查](review_lifecycle_special.md)：本轮组织及语义的复查结论。
- [当前生命周期静态检查](lifecycle_static_audit.json)：正式功能树映射、全部端口条件及本轮 JSON 哈希。
- [初版静态检查](final_static_audit.json)、[初版全量采集复核](final_capture_static_audit.json)：2026-11-29 来源观察与4412个表达式的历史核验记录，其旧功能计数及哈希不代表当前正式树。

文档按“特性 → 子功能 → 场景组 → 具体条件”阅读；必要时才使用第五级。先看最终文件的一级总览，再进入对应分支。表中局部 IO 配合观察对象别名使用；JSON 已展开实际路径，多个实例分别采集。排除项有明确原因，不能把条目数量当覆盖率。

11月30日基线整理为 **14项一级特性、2379个正式功能叶，最深4级**，满足最多5级要求。2392条旧来源观察完整保留，新增25条当前事件并发观察，共2417条观察、4437个逐实例采集项；另57项明确排除。23个多来源功能归并了38条重复边界功能行，向量489条、预取155条各自独立一级。已发现问题全部关闭；本轮只归并LSQ及必要相邻职责，不声称全树已完成去重。

“LSQ入队、出队与容量管理”现有70个功能叶，二级按入队申请与分配管理、容量与资源状态管理、正常退出与条目释放管理、取消与条目回收管理组织。同一功能在顶层、LSQ和子队列上的条件列为多个观察点，逐观察及实例保留采集要求；申请、ROB提交、退出交接与注册释放报告仍按真实语义区分。

## 模块文档

| 分类 | 模块文档 |
|---|---|
| 公共访存、队列、翻译与保护 | [LoadUnit](modules/LoadUnit.md) |
| 公共访存、队列、翻译与保护 | [StoreUnit](modules/StoreUnit.md) |
| 公共访存、队列、翻译与保护 | [MemExeUnit](modules/MemExeUnit.md) |
| 公共访存、队列、翻译与保护 | [LoadMisalignBuffer](modules/LoadMisalignBuffer.md) |
| 公共访存、队列、翻译与保护 | [StoreMisalignBuffer](modules/StoreMisalignBuffer.md) |
| 公共访存、队列、翻译与保护 | [AtomicsUnit](modules/AtomicsUnit.md) |
| 公共访存、队列、翻译与保护 | [LsqWrapper](modules/LsqWrapper.md) |
| 公共访存、队列、翻译与保护 | [LoadQueue](modules/LoadQueue.md) |
| 公共访存、队列、翻译与保护 | [StoreQueue](modules/StoreQueue.md) |
| 公共访存、队列、翻译与保护 | [Sbuffer](modules/Sbuffer.md) |
| 公共访存、队列、翻译与保护 | [DCacheWrapper](modules/DCacheWrapper.md) |
| 公共访存、队列、翻译与保护 | [Uncache](modules/Uncache.md) |
| 公共访存、队列、翻译与保护 | [TLBNonBlock](modules/TLBNonBlock.md) |
| 公共访存、队列、翻译与保护 | [PTWNewFilter](modules/PTWNewFilter.md) |
| 公共访存、队列、翻译与保护 | [PMP](modules/PMP.md) |
| 公共访存、队列、翻译与保护 | [PMPChecker_12](modules/PMPChecker_12.md) |
| 向量访存 | [VLSplitImp](modules/VLSplitImp.md) |
| 向量访存 | [VSSplitImp](modules/VSSplitImp.md) |
| 向量访存 | [VLMergeBufferImp](modules/VLMergeBufferImp.md) |
| 向量访存 | [VSMergeBufferImp](modules/VSMergeBufferImp.md) |
| 向量访存 | [VSegmentUnit](modules/VSegmentUnit.md) |
| 向量访存 | [VfofBuffer](modules/VfofBuffer.md) |
| 预取 | [SMSPrefetcher](modules/SMSPrefetcher.md) |
| 预取 | [L1Prefetcher](modules/L1Prefetcher.md) |

## 分析与采集边界

Scala 解释功能语义；生成 Verilog 决定模块、端口、位宽、连接及当前配置的实际存在性。正式条件只使用 MemBlock 顶层、选定一级模块 IO，以及用户额外指定的 LoadQueue/StoreQueue IO。不得读取它们的内部寄存器、状态机或更深子模块端口。

所有正式条件均为当前观察时刻的 IO 组合；需要历史事务才能确认的原始场景不凭同拍代理条件冒充命中。模块接口存在有效结果报告时，可单列该报告事件；没有有效性标志的跨拍结果只说明检查边界。请求出现、接受、背压分别使用 valid、valid && ready、valid && !ready；Valid-only 端口不补造 ready。

最终树的一级为 MemBlock 功能特性，向量访存和预取各自独立。树最多五级，叶子保留完整 IO 条件、来源、采样说明与独立预期行为。覆盖命中不等于正确性检查通过。本次只做静态分析，没有实现 covergroup 或运行仿真。

## 可复核的源码数据

- [直接一级实例与类型端口](rtl_inventory.json)：原始 51 类型、75 实例和真实端口声明；其中排除模块仅用于确认层次事实。
- [顶层端口与全部一级接线](rtl_bindings.json)：1,335 个顶层端口，75 个实例完整命名连接。
- [LoadQueue/StoreQueue 例外展开清单](lsq_expanded_inventory.json)：实际二级路径、端口、接线与哈希。

## 旧知识关系与修订

历史 [MemBlock 子模块交互分析](../../memblock_submodule_interaction_testpoints.md) 可作功能线索；它含更深层次与旧产物行号，不直接决定本次观察边界。当前文档按用户确认范围收敛，用户已有的 StoreQueue 分层测试点草稿保持不变。

2026-11-29 首次建立专题；同日根据用户确认，撤出无须分析的模块，合并 TLB 变体，并加入 LoadQueue/StoreQueue 特例。

2026-11-30 按用户确认的条目生命周期重整LSQ一级及相邻职责，保留两份独立方向文档和原始catalog作为来源。组织原则见[特性拆分规则](../../../../../project_management/flow/mem_ut_feature_decomposition_rule.md)；条件、采样及建仓原则另见[功能覆盖率建模分析准则](../../../../../project_management/flow/mem_ut_functional_coverage_modeling_analysis_rule.md)，两份规则独立维护。
