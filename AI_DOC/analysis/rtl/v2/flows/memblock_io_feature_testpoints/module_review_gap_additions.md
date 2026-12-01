# 完整性补充条件独立复查

日期：2026-11-29；V2；范围为 `top_gap_additions.json` 的17条新增顶层条件和 `scalar_gap_additions.json` 的2条原子动作条件。原子多微操作10条沿用已独立复查的 `common_execution_additions.json`，不重复增加。

## 方法与边界

以Scala理解执行许可、触发动作、提前唤醒及反馈语义；以当前生成MemBlock.sv、AtomicsUnit.sv的端口和父层真实接线确认观察点、位宽及合法可达来源。只使用当前IO，未引入内部状态、历史事务或同拍配置到结果的因果推断。Valid-only表示只有有效位，无ready不能使用握手概念。顶层新增显式!reset；原子单元显式本地!reset，文档还要求MemBlock顶层reset同时为0，覆盖分级复位。

动作编码依据 `Bundle.scala:755–766`：0为断点异常动作，1为调试动作，15为无动作。`DebugLevel.scala:409–421`实际生成只选择0、1、15，没有把TraceOn/Off/Notify当成本实现正向结果。

## 逐类核验与修正

|范围|数量|静态核验与边界|结论|
|---|---|---|---|
|ROB许可输入|2|`MemBlock.scala:1424–1429`和生成MemBlock.sv:22612–22615将pendingMMIOld、pendingst送入LSQ；`LoadQueueUncache.scala:122–126`、`StoreQueue.scala:851`存在寄存和身份匹配，所以只能命名当前许可输入，不能与当前Uncache请求拼为同事务。|通过，无需改动功能分类。|
|触发器配置动作|2|4位action字段在真实tUpdate.valid下分类0/1；`MemBlock.scala:417、830–838`有CSR延迟及触发器寄存，输入配置不代表当前访存已采用。|通过，显式补顶层复位门控。|
|debugMode输入状态|2|真实1位输入0/1均为环境配置状态，无独立状态转移事件。不能称进入/退出调试模式。|通过。|
|写地址写回动作|4|两个口均有valid及4位trigger，无ready。口0复用StoreUnit_0、拆分缓冲及其他store结果；口1直接来自StoreUnit_1。原子结果通过读写回口0，而非写地址写回口。|修正端口分工和来源文字；保留0/1字段分类。|
|提前唤醒|3|`LoadUnit.scala:879–886`与生成MemBlock.sv:11802、13422、14962实际连接三个LoadUnit的wakeup有效输出。合法标量发射或重放能产生，不等于最终数据完成。|修正可达性说明，删除旧MMIO入口作为有效来源的笼统说法。|
|store发射反馈|4|`StoreUnit.scala:362、522`使普通store hit表示翻译反馈及未要求跨界重试；`AtomicsUnit.scala:445–446`原子反馈hit固定1；`MemBlock.sv:31245–31264`选择两种来源。|通过；hit=1仅表示该反馈不要求本轮重试，不称完成成功。|
|原子单元动作结果|2|真实out.valid和out.trigger分类0/1；`AtomicsUnit.scala:231–265、479–486`保存动作并送结果，`AtomicsUnit.sv:836–846`保留对应输出；当前CSR配置不是本结果的同拍因果门控。|通过，补本地和顶层双复位采样说明。|

## 实质修正依据

原写地址写回口1的说明复制了口0复用说明。生成 `MemBlock.sv:16227–16241`直接将StoreUnit_1的stout有效位及trigger送到顶层口1，已改成独立说明并更正source。口0由 `MemBlock.sv:30836–30841`选择三类store来源，实际原子写回由 `MemBlock.scala:523–529`走读写回口。两种路径已分清。

另一个关键边界是动作0的意义：`StoreQueue.scala:855`将部分MMIO写回载荷的trigger置零，并在1072–1075送往mmioStout。因而写地址写回口0的有效trigger=0也可能只是该源的零值填充，不能把单一编码命名为“真实触发器已经产生断点异常”。四条正式新增名称改为“携带动作编码”；断点异常是否发生仍需结合有效异常报告独立检查。这一修正保留用户要求的IO可采集性，避免把属性字段误当结果事实。

三个wake-up的正向可达性改为合法标量发射/重放。当前三个LoadUnit旧uncache.valid均被MemBlock接0；已有的nc_ldin、普通发射及重放可以提供合法来源，不用被裁剪旧路径作证明。

## 一致性与结论

已同步 `top_gap_additions.json`、`top_catalog.json`、`top_io_events.md`，17条新增同ID字段完全一致；同步补充 `top_function_gaps.md`的候选更正。`scalar_gap_additions.json`保留2条独立新增，供主agent合并，未直接修改scalar_catalog以避免并行冲突。

逐条端口存在、方向位宽、条件字段、有效门控、无历史/内部状态、ID一致性及Markdown对应检查通过。原133条顶层记录保留，正式顶层仍为150条，新增17条；原子新增2条均正向。没有未关闭的实质发现。此次为静态分析，不代表仿真已触发这些条件、覆盖率已达成或正确性检查已运行。

## 五条cross合并修订追加确认

2026-11-29再次独立核实X_ATOMIC_DRAIN和四条X_V*MERGE。AtomicsUnit.sv:877–879明确valid包含!empty，原交叉valid且empty不可达，当前已excluded，与AMO-05处理一致。四条向量当前condition只引用直接相连请求valid/ready，名称“合并申请”准确；VMergeBuffer.scala:141–145在实际分配前还按redirect产生cancelEnq，不能把裸请求握手说成已新建条目。

复查发现四条suggested_path末级仍有“分配”旧名、两条lane1的notes也有旧词，已同步到“合并申请”并注明redirect筛除边界。其余条件、真实接线证据和状态未扩大修改。module_review_cross.md待确认语句已替换为上述实际审查结论；此5条修订无未关闭项，未运行仿真。

## 最终合并状态

本文保留审查当时的交付记录和数量快照；所列修正与新增已全部合并至正式源 catalog，不再等待合并。最终分母与关闭状态见 [复查总记录](review_summary.md)，后续修订以最终树复查记录为准。
