# MemBlock IO 特性专题复查总记录

版本：V2；初次复查：2026-11-29；生命周期修订复查：2026-11-30；工作树HEAD：`15101253e2874df71a3e8590d930a901d778a4d4`。Scala解释语义，生成Verilog是实际模块、端口和接线准则。本轮只修改说明文档和分析清单，没有修改实现、测试源码、构建或运行仿真。

## 状态与审查职责

24份模块说明、顶层事件、跨模块组合、完整性补充以及两份独立方向分析均已完成独立静态复查。主agent最终综合稿已经由三个subagent分工独立复查，并在修订、重新生成后完成复核；所有已发现问题均已关闭，无已知未关闭项。

|对象|作者／审查者|记录|结论|
|---|---|---|---|
|公共执行6模块|module_scalar／module_vector|[执行组](module_review_common_execution.md)|修正后静态通过|
|公共队列6模块，含LoadQueue/StoreQueue|module_scalar／module_infrastructure；合并时module_vector复核cause5传播|[队列组](module_review_common_queues.md)|修正后静态通过|
|翻译保护4模块|module_infrastructure／module_vector|[翻译保护组](module_review_translation.md)|修正后静态通过|
|向量6与预取2模块|module_vector／module_infrastructure|[向量预取组](module_review_special.md)|修正后静态通过|
|MemBlock顶层事件|主agent及module_scalar补充／module_scalar与module_vector交叉审查|[顶层](module_review_top.md)、[补充](module_review_gap_additions.md)|修正后静态通过|
|跨模块IO组合|主agent／module_scalar、module_vector|[跨模块](module_review_cross.md)|修正后静态通过|
|从顶层职责向下落脚|module_scalar／module_vector|[自顶向下review](review_top_down.md)|修正后静态通过|
|从24模块串联抽象|module_infrastructure／module_vector|[自底向上review](review_bottom_up.md)|修正后静态通过|
|最终执行、顶层与跨模块语义|主agent／module_scalar|[执行语义复查](review_final_execution.md)|重新生成后复核通过|
|最终全量来源、采集、翻译保护与可读性|主agent／module_infrastructure|[全量采集复查](review_final_capture.md)|重新生成后复核通过|
|最终向量与预取专题|主agent／module_vector|[向量预取复查](review_final_special.md)|重新生成后复核通过|
|LSQ生命周期功能树与全部观察映射|module_scalar／module_infrastructure|[生命周期独立复查](review_lifecycle.md)、[当前审计](lifecycle_static_audit.json)|取消数量重复归属修正后全量复核通过|
|生命周期组织、向量预取及共享边界|module_scalar／module_vector|[生命周期交叉复查](review_lifecycle_special.md)|修订后静态复核通过|

前11项为2026-11-29初版核验；末两项对应2026-11-30当前正式功能树。两份独立方向分析保持初次观点供追溯，未声称已同步重写；当前功能归属由最终JSON的functional_testpoints决定。

## 审查中关闭的主要问题

- valid-only端口不补造ready；模块实例接常量或背压不可达时不跨实例推广。LoadUnit向量/拆分入口、旧MMIO返回和写回ready均核实实际接线。
- Cache miss、replay、MSHR匹配及数据beat已就绪分别观察，不从miss=0或hit=1推断完整访问成功。
- PMP响应注册且无resp_valid，当前请求不能配旧响应；PMP区域几何输入还需debug区域额外约束，权限配置不直接称拒绝。
- 触发动作0/1/15和异常位采用真实编码；动作字段为0也可能来自零填充，字段分类不直接证明断点异常。
- SQ出队数量与当前队首类型错拍，原子flush.valid已含!empty，cause5生成恒0，向量NC返回及部分整寄存器写宽度不可达，均显式登记排除。
- 由LoadUnit恒0原因沿真实直连传播至LSQ/LQ，六个下游目标同步排除；该合并修订已独立复核关闭。
- 向量FOF同指令比较包含ROB flag/value；合并申请握手不等于redirect筛选后的实际分配。
- 预取专属TLB lane3归预取；外部l2_tlb_req和共享页表返回不凭“prefetch”实例名误归纯预取；vecValid只表示写入许可。
- 顶层及参与模块自身reset同时退出才采集，组合MemExeUnit仅顶层门控；多实例分别采集。

## 最终综合稿关闭记录

- 9条L1Prefetcher条件中的 `pf_ctrl_enable`、`stride_train_*_valid` 最初未加实例路径。已按实际模块全部端口名展开，三个reviewer均在修订后确认关闭。
- 7条总线/缓存错误报告移入异常一级；SQ索引flag=0/1的名称只描述字段值，避免误读为当拍回绕；3条顶层读写回补充共享结果来源。
- 84条异常场景名称及14条末级路径改为中文；名称同步至对应模块说明，条件、来源ID及功能归属保持一致。
- 最终全量复核覆盖4412个采集表达式、24447处真实端口引用、39个观察对象；未发现非法端口、非法位选、来源遗漏或重复。详细结果见 [全量采集审计](final_capture_static_audit.json)和 [专题审计](final_special_static_audit.json)。

## 数据规模与验证界限

五份正式源catalog共2449条：2392可采集观察、57排除。24模块内2281条，另MemBlock顶层150条、跨模块18条。2392是来源观察数，不等于互异功能数。原catalog、旧testpoints及excluded逐字段保留；本轮新增25条当前IO并发观察，合计2417条观察、4437个逐实例采集项（旧4412＋新25）。

当前正式树有14个一级、2379个功能叶，全部4级。23个多来源叶归并38条重复边界行，逐观察及实例保留计分要求。LSQ一级70叶，对应80条旧观察和25条新增观察，二级按入队、容量、正常退出、取消回收四项职责组织。ROB提交、SQ向Sbuffer交接、注册释放数量及可能保持的取消数量分别界定，不按当前接口共现推断同事务因果。向量489条与预取155条的来源集合不变。本轮不宣称其他分支已完成全面去重。

机械检查核验ID完整/唯一、模块与实例类型、端口及位选、原catalog条件一致、最终层级、vector/prefetch一级、RTL哈希、Markdown链接与空白格式；语义由独立源码review核对。新增并发条件静态未见直接互斥接线，未作动态或形式可达性证明。审查记录中的计数及哈希是相应轮次快照，当前正式功能分母由functional_testpoints和lifecycle_static_audit确定；final_static_audit及final_capture_static_audit保留为初版核验记录。

本次没有动态仿真、covergroup实现或checker执行，不能声称这些条件已经命中或行为正确。事务数据、顺序、精确延迟、取消年龄关系和历史配对仍属于明确单列的独立正确性检查边界。
