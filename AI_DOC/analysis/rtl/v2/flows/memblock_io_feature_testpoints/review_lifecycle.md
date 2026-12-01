# LSQ条目生命周期重构独立复查

日期：2026-11-30；版本：V2；审查者：module_infrastructure。状态：修订后独立静态复查通过。

## 范围与方法

本次复查正式功能树的职责划分与观察记录映射，以Scala解释功能、生成Verilog确认端口与实际接线；不修改RTL、UVM、构建或源catalog。已阅读项目文档语言、文件管理、功能覆盖率建模分析准则，以及2026-11-30独立建立的现行特性拆分规则；未读取未生效测试点拆分草案。

旧稿把2392个源观察行直接列为独立叶子，并按接口或模块重复组织了相同功能。新稿应以functional_testpoints作为正式功能树，以observations保存原2392行追溯；57个排除项保持独立。LSQ条目生命周期按入队申请与分配管理、容量与资源状态管理、正常退出与条目释放管理、取消与条目回收管理四个二级展开；接口位置只作为采集信息。

## 先行源码语义核对

|对象|静态证据与判断|功能划分要求|
|---|---|---|
|分配申请的TOP、LSQ和LQ/SQ边界|MemBlock.sv:20362顶层req直连LSQ；LsqWrapper.sv:1972–1973、3583–3584将req.valid分别与needAlloc[0]/[1]组合驱动子队列valid。|相同槽位相同队列申请可归一个正式功能，逐边界观察仍保留；不得相或掩盖实例或边界覆盖。|
|申请与实际分配|StoreQueue.scala:366–405和VirtualLoadQueue.scala:168–190在redirect年龄筛选后才建立allocated。当前IO无实际分配报告。|保留申请事件，不能命名为实际分配成功；redirect并发不自动证明申请被取消。|
|容量与空状态|StoreQueue.sv:59693以指针距离>0x34报告sqFull；StoreQueue.scala:1554与VirtualLoadQueue.scala:156把empty寄存输出。|不能称物理全满，也不能从当前empty与申请组合推断更新后的队列仍空。LSQ与子队列直连empty可共用功能。|
|ROB提交、向Sbuffer交接及释放|StoreQueue.scala:296寄存scommit，1341–1360握手后按sqNeedDeq且!wline建立completed，339–356以后释放并寄存sqDeq；StoreQueue.sv:40553、59698确认。|三个时刻非等价，分别保留提交输入、交接事件和释放数量报告子场景，不能冒充同一条目的同拍完成。|
|SQ交接与Sbuffer入口|LsqWrapper.sv:4286–4287为SQ直连；MemBlock.sv:22990–22991的Sbuffer入口0 valid还合入VSegmentUnit。|SQ与LSQ交接是等价观察；Sbuffer入口包含其他来源，必须保留来源差异。|
|LQ退出数量|VirtualLoadQueue.scala:138–154经commitCount、lastCommitCount到lqDeq，VirtualLoadQueue.sv:13872确认寄存输出。|是释放数量报告，不是ROB load提交计数；LQ读结果报告仍归读访问功能。|
|取消数量与当前redirect|StoreQueue.scala:1510–1541和VirtualLoadQueue.scala:101–109将已有条目取消及入队申请取消汇总并注册，输出无report_valid并保持；生成RTL两者直接输出寄存计数。|只能称观察到非零取消数量报告；不能与当前redirect硬配，也不能凭当前IO拆开已有/在途申请份额。|
|LQ/SQ取消的redirect边界|LSQWrapper.scala分别使用brqRedirect与flushAfterRedirect；MemBlock.sv:20211–20225中valid和ROB同源，level不同。|valid同拍不代表自刷语义完全等价；顶层redirect也不能直接当作无延迟复制。|
|申请与退出/redirect并发|当前LSQ申请与lqDeq/sqDeq数量、redirect.valid可由IO组合表达。|只证明本拍并发；不证明复用刚释放的条目、容量恢复或同一请求取消。|

先行建议全文保存在临时目录reviewer_advice.md，并已交付作者。作者完成新schema后，已核对功能归并、全量sourceID完整唯一、观察映射、真实端口/位选、reset门控和所有路径不超过5级；结果见下文。

## 正式稿发现与关闭

首轮正式树2381叶中，`LSQ-20_03_0_0_0`和`LSQ-20_04_0_0_0`仍在异常一级，分别与SQ/LQ取消数量重复计功能。独立核对LsqWrapper.sv:3509、4848与MemBlock.sv:22837–22840直连接线后，要求作者分别归并入FUNC_LSQ_CANCEL_SQ/LQ。修订后两个功能各含子队列、LSQ和顶层三个观察，逐边界计分，原记录及条件不变，问题已关闭。最终功能叶2379个；23个多来源功能合并减少38条重复边界功能行。

审计工具首轮仅把source_ids视为映射全集，忽略new_observation_ids造成25条假报警；已修正为两个字段并集，并核对observations及coverage_requirement逐一一致。这是工具适配问题，不计为作者缺陷。

## 全量复核结果

- 五源catalog2449条内容与本轮前快照完全一致；旧testpoints2392行和excluded57行逐字段完全一致。兼容旧路径不充当正式功能归属。
- 正式functional_testpoints共2379叶，14个一级，全部4级。2417个新旧观察（2392旧＋25新）各有且仅有一个正式功能主归属。23个归并功能保留主要/补充观察、采样边界及所有观察逐项计分要求，不通过OR扩大命中。
- LSQ一级70叶，二级严格为入队申请与分配管理、容量与资源状态管理、正常退出与条目释放管理、取消与条目回收管理。隐藏模块名后仍有独立职责，三级按申请类别、资源状态、提交/交接/释放、取消报告与并发细化。接口层次仅作采集信息。
- 原4412个表达式与源条件、适用实例、scope和双reset门控逐项一致。原24447处端口引用、新增124处端口引用全部存在且位选合法，不限io_/auto_前缀，未留裸标识符。25新增表达式另按真实端口全集从condition_local独立重建后比较，全部一致。
- 新增12条申请与本队列释放数量报告并发，12条申请与同LSQ边界对应取消redirect输入并发，1条LQ/SQ释放报告并发。逐队列/槽位/needAlloc位/redirect方向核对，未使用历史身份、内部状态或预期结果作门控。它们只表示当前IO条件共现，不证明即时容量抵消、刚释放项复用或该申请被取消；静态分析未见强制互斥接线，但未作形式可达证明或动态命中验证。
- TOP_DEQ非零汇总与LQ1–8/SQ1–2数量枚举分开保留。ROB scommit经提交资格通知单列，SQ→Sbuffer握手/背压与释放数量报告分开。退出片段口0背压的共享入口传播保留Q.valid及Sbuffer本地reset，不由共享payload推断SQ来源。
- LQ_EXEC与LSQ同类有效执行报告合并在读访问；SQ_FLUSH_REQ/WAIT/WFI归写通路排空与休眠；取消数量所有三边界归LSQ生命周期，裸redirect仍归异常。向量489条与预取155条的来源集合及所有原条件/实例完整保持。
- Markdown恰含2379个正式功能叶，每个观察ID及其完整局部条件各出现一次；57个排除项各一次。functional_features计数与实际叶数一致。JSON逐功能的required_observation_ids与source_ids/new_observation_ids并集一致，required_capture_count与其真实采集项数一致。
- `git diff --check -- AI_DOC AGENTS.md mem_ut/ver/ut/memblock/rule`通过。本次审计工具仅位于$HOME/.tmp，未修改RTL/UVM/构建或冻结catalog。

## 最终结论与边界

本轮生命周期重构独立静态复查通过，已发现的取消数量重复归属问题修复后再次全量复核，无已知未关闭项。功能分母、观察记录及实例采集数已经分开；只对本轮LSQ及必要相邻职责归并，不宣称其他13一级已全面去重。

本次没有动态仿真、covergroup执行、checker验证或形式可达性证明；当前IO共现不代替同事务端到端正确性。机器核验详情见lifecycle_static_audit.json。审计对象JSON SHA-256：`ae9a43fabc52a0ea3829721442c21da36fd8836f6a0b2c7f81b795dd4481f3b2`。若之后修改条件、来源或映射，应重新审计。

最后状态同步复核：25条新增观察的review文字已改为独立静态核验完成，并明确未做动态或形式可达性证明；随后再次运行全量审计为0项错误，条件、映射与统计保持不变。
