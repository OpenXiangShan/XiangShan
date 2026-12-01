# 公共执行六模块独立静态复查

日期：2026-11-29；版本：V2；范围以 `confirmed_scope.md` 为准。本文复查 LoadUnit、StoreUnit、MemExeUnit、LoadMisalignBuffer、StoreMisalignBuffer、AtomicsUnit 的全部原有279条记录，以及本轮补充分仓。未改RTL、UVM、脚本或构建文件，未运行仿真。

## 复查方法与名词

IO表示模块输入输出端口；valid表示当前载荷有效，ready表示本拍能够交接。两者均存在时，以valid与ready同时为1描述接口握手；Valid-only接口只有valid，不编造ready。MSHR是Cache缺失请求的在途记录；beat是一次返回的数据片段。SQ是store队列；ROB是后端用于维护指令顺序的队列。HSV是虚拟机显式写，CBO是Cache块操作。LR/SC是保留读与条件写，AMO是其他原子操作，CAS是比较交换。

逐条读取模块文档和目录条件，以Scala明确操作语义、编码及有效性，再以生成RTL端口、常量接线和可达逻辑确认当前配置。内部实现只作静态证据，不进入正式condition。正确性预期单列，接口同拍出现不冒充跨拍同事务或已经完成。

新增补充分类旨在落实文中已经声称的“分别分仓”，不以一个或条件代替各分类均已覆盖。复位同时要求顶层MemBlock.reset与被观察模块自身reset为0，防止分级复位退出过程中误计数。MemExeUnit没有本地reset端口，只要求顶层reset为0。

## LoadUnit

原87条全部核对。普通标量入口还承载软件预取，按package.scala:531–575核对的操作编码正确；接受入口的总条件保留一般名称，向量与拆分子请求分别命名。

- 真实接线修正：`MemBlock.sv`与`rtl_bindings.json`显示，向量入口只有实例0、1，拆分load入口只有实例1。实例1、2的ldout.ready接1，背压只适用于实例0。三个实例旧lsq_uncache.valid均接0，原LDU-13_01_0_0_0转为排除；nc_ldin是独立返回数据入口。
- `LoadUnit.scala:1625–1641`对重放原因取优先编码，并非全部根因同时报告。`LoadUnit.sv:1891–1908`的生成优先编码完全没有cause5分支，位5恒0，原LDU-11_01_0_5_0排除；不能因端口保留就认为路预测重放可达。
- `DCacheWrapper.scala:757–779`的forward_result_valid只确认请求有效、MSHR在途及地址块匹配，forward_mshr另报所需beat已到。原LDU-20收紧为“查询匹配结果”，新增二者相与的“数据可用”条件。错误位分类由匹配结果valid门控，不与本拍新查询混配。
- 查询请求只代表向SQ/Sbuffer/UncacheBuffer发起查询；无独立valid的迟一拍转发响应不拿当前查询门控。原查询名称改成具体接口事件。
- 异常名字按package.scala:825–848改成中文类型；load写回条件保留真实valid与ready。补翻译故障类别、Cache读/读预取/写预取命令及向量反馈异常类别。

结论：修正后通过当前边界静态复查；96条正向、2条排除。请求握手不自动证明已经写回或无异常。

## StoreUnit

原38条全部核对。`package.scala:574–605`的字节至双字写、HSV以及CBO.ZERO/CLEAN/FLUSH/INVAL编码均与当前输入相符。

- STU-01裸握手原名“普通store”过窄，改成标量store、HSV或CBO地址入口。
- `StoreUnit.scala:362、522`说明hit由翻译未miss且未要求跨界重放决定。hit=1仍可能有异常，也没有表示写入Cache。两个反馈分仓分别命名为“要求重新执行”和“不要求本轮重试”，取消成功完成暗示。
- `MemBlock.sv`实际只给StoreUnit_0接入拆分store请求；StoreUnit_1该valid接0。拆分入口与向量/拆分并发条件限定实例0。
- stout、vecstout和misalign_stout没有ready，保留valid-only观察；三个拆分响应属性分别命名为重试、MMIO、非缓存。原SQ地址及mask报告不把两个接口同拍当作固定时序关系。
- 异常按真实中文类型命名，补齐翻译故障和向量反馈异常类别。生成RTL并无Scala中可能出现的独立DCache接口，不新增该接口目标。

结论：修正后通过；43条正向，无排除条目。

## MemExeUnit

原8条全部核对。`ExeUnit.scala:439`提供包装语义；生成`MemExeUnit.sv:58–95`与`Std.sv:58–77`显示，该模块没有clock、reset或内部缓冲，ready直接传递，valid与data直接透传，fuType、fuOpType、SQ flag/value也直接传递。

全零/全一数据、SQ回绕位、入口交接、出口交接和背压条件均存在，位宽为64位数据、1位SQ flag、6位SQ value。输出背压不应解释为本模块已缓存数据。组合模块沿用MemBlock采样沿及顶层复位门控。

结论：8条正向均通过；仅补采样边界说明，不构造flush或内部队列特性。

## LoadMisalignBuffer

原41条全部核对。`LoadMisalignBuffer.scala:307–325、504–519`从零值载荷形成两个拆分请求，只重写实际需要字段。

- 生成`LoadMisalignBuffer.sv:935–981、1077–1129`表明两个子请求寄存器的mmio、nc、is128bit复位为0，此后只保持或清0；相应三个值为1的分类排除。不能用仿真随机初值建立合法正向目标。
- 非最终子请求不等于第一次访问；`LoadMisalignBuffer.scala:510–514`还可能发出misalignNeedWakeUp唤醒重试。保留isFinalSplit的非最终/最终语义，额外分别采集公开misalignNeedWakeUp的两个值。
- 子响应重试原因原文声称逐位分仓，实际只有或总条件；补独立位条件。其中cause5、cause10依据上游生成`LoadUnit.sv:1891–1908`恒0而列为排除；该响应由MemBlock直接接入缓冲。
- 普通结果使用真实writeBack.valid与ready，向量反馈只有valid。异常条件只称“响应携带某异常”，不跳过vecActive等模块内部处理条件直接声称该异常一定被采纳。`LoadMisalignBuffer.scala:192–194、522–533`是该区分的依据。
- redirect与当前请求仅命名为并发，取消与否另由年龄关系检查。所有入口多路、普通/向量、最终子请求类别均已展开。

结论：修正后通过；51条正向、5条排除。

## StoreMisalignBuffer

原40条全部核对。`StoreMisalignBuffer.scala:227–231`的crossPageWithHit已包含有效条目、跨页及SQ指针匹配；crossPageCanDeq只表达可出队阶段，不能单独称为跨页命中。withSamePtr已包含向量、同ROB/uop、跨页与可出队约束，保留对应名字。

- 子请求is128bit从零值载荷产生，生成`StoreMisalignBuffer.sv:735、766、848、881`只保持/清0，值1分类排除。
- 修正缓冲非空条目复制来的“撤销匹配请求”预期；非空只由`toVecSplit.empty := !req_valid`表达，不能由其推导撤销或跨页。
- 两路revoke无当前请求valid，保留信号事件，不用本拍新载荷解释此前移交的撤销。两个向量反馈端口均无ready，按各自valid采集并分别补hasException类别。
- 补need_rep=0/1独立类别，以及crossPageWithHit与doDeq同时有效的实际匹配跨页出队条件。普通writeBack握手与两个向量反馈维持各自协议。

结论：修正后通过；46条正向、1条排除。

## AtomicsUnit

原65条全部核对。`package.scala:606–640`与`CacheConstants.scala:27–57`分别核对原子操作及Cache命令。高3位编码微操作序号，低6位编码操作；CAS.Q需两个地址微操作和四份数据，不能每个地址fire都称为一条新原子指令开始。

- `AtomicsUnit.scala:84–99、147–166`说明Valid-only storeDataIn接收数据序号0至3，没有ready，也没有当前地址匹配字段。名称改成“数据输入出现”，数据归属仅作独立检查；补两个端口各自0/1/2/3序号及CAS.Q地址0/2序号条件。
- `AtomicsUnit.sv:877–879`将flush_sbuffer.valid定义为!empty与当前阶段的合取，所以原AMO-05的valid且empty恒0，转排除。新增仅观察empty状态的条件，明确它不证明此前曾请求排空或本拍完成一次排空。`MemBlock.sv:6802`证明empty实际为Sbuffer与Uncache共同为空，修正“旧store通路”名称。
- `AtomicsUnit.scala:348–367`只在miss且replay时重发Cache请求，在非miss时锁存结果；miss且无replay表示等待MissQueue处理。原“replay即重试”“!replay即普通结果”条件分别修正，并补等待类别。
- DTLB请求和响应只作为各自事件，不拼成同拍同事务；第一次响应可能尚未被模块采纳，接口输入故障不直接称最终异常。Cache错误字段按各自有效输入分仓，是否形成异常还依赖错误使能与操作类别。
- 输出异常名改成中文，原子Cache命令名改为LR/SC、加、交换、异或等可读名称，不把SC成功从miss或replay推导出来。

结论：修正后通过；84条正向、1条排除。

## 交付与一致性

修改六份模块Markdown；`scalar_catalog.json`未由本reviewer直接改写。`common_execution_fixes.json`保留旧ID并只列271条记录发生变化的字段，其中多数变化是显式本地reset门控和可读名称；`common_execution_additions.json`提供58条新增记录。两者由主agent合并。需一并保留instances、status、exclusion_reason、ports等修正字段。

合并后六模块共337条：328条正向、9条排除。正式Markdown表仅列正向条目，排除记录独立说明。静态检查逐条验证真实端口存在、方向位宽、条件无历史/内部状态、Markdown条件与合并视图一致及实例适用范围。生成RTL与Scala引用均是本地源码证据，不表示运行结果。本轮没有未关闭的实质发现；整个专题和最终MemBlock树的独立复查状态由主agent另行汇总。

## 最终合并状态

本文保留审查当时的交付记录和数量快照；所列修正与新增已全部合并至正式源 catalog，不再等待合并。最终分母与关闭状态见 [复查总记录](review_summary.md)，后续修订以最终树复查记录为准。
