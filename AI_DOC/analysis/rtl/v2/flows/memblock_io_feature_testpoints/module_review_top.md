# MemBlock顶层IO清单独立复查

审查者：module_scalar；日期：2026-11-29。范围为top_catalog.json与top_io_events.md，不改模块分析。

## 审查结论

静态review通过。133条条件逐项对照生成MemBlock.sv，引用端口全部存在，位宽与比较常量一致；正式条件仅使用当前顶层IO，未使用历史状态或内部信号。无未修正项。未运行仿真。

## 真实发现与已完成修正

|问题|原描述的不足|已完成修正|依据|
|---|---|---|---|
|sfence的rs1/rs2语义含混|rs1=0/1容易被理解成寄存器编号或源值|改为“指定/所有地址、指定/所有ASID/VMID”，明确1表示源寄存器x0|Fence.scala:71–72、Bundle.scala:591–602|
|sfence阶段命名过泛|00称普通、10称虚拟机一阶段，没有说明具体指令|明确SFENCE.VMA/HFENCE.VVMA/HFENCE.GVMA及互斥编码；00不声称一定是宿主地址空间|Fence.scala:67–77、TLBStorage.scala:188、216–217|
|Lda裸握手被命名为普通读|该入口也承载软件预取和hypervisor load|改标量地址入口接收，操作类别只由独立编码条件界定|MemBlock.scala:862起、package.scala:531–565|
|写通路已空容易理解为当前内部组合|顶层输出是寄存的汇总空报告|名称改发布store通路排空报告，说明RegNext及与当前内部信号的边界|MemBlock.scala:1785–1786|
|std写回可能被误解成写内存完成|valid只代表数据微操作被数据通路接收且非AMO|补充数据微操作完成边界，不声称存储已经生效|MemBlock.scala:554–558，MemBlock.sv:30866–30871|
|回滚输出命名过度归因|memoryViolation合并了多处回滚来源|收紧为发布访存回滚请求，具体原因需独立归属检查|MemBlock.scala中memoryViolation仲裁连接|
|redirect级别只有数字|读者难理解0/1含义|明确flushAfter与包含目标自身的flush|package.scala:179–185|

## 逐类核验

- 三路Lda入口均有真实ready；普通读取编码0..6、软件预取8/9/10与package.scala一致。输入payload均有valid与ready门控。
- 两路Sta、Std和向量入口均按真实握手；所有顶层写回没有ready，统一只用valid。
- 写回异常位3/4/5/13/21分别为断点、load地址未对齐、load访问故障、load页故障、load客户机页故障，与package.scala:825–848一致。未声称这些是所有输出类别。
- 触发动作0为BreakpointExp、1为DebugMode、15为None，与Bundle.scala:755–762一致。
- 六路LSQ分配以各自valid和needAlloc位组合，没有为Valid-only分配口造ready。
- sfence三种合法hv/hg类型相符，未建立11合法正向目标；四组rs1/rs2类别有自身sfence.valid门控。
- sfence和redirect输入未与内部当前响应拼接；顶层输出均按各自有效事件记录，没有跨拍同事务推断。
- 对本表引用的所有输出检查顶层assign、直接子模块连接及常量化：未发现被常量置0而仍列为active的条件。Std ready受向量数据竞争，可达背压；写回valid并非常量。
- WFI安全为多个通路安全输出的与；文中只命名安全报告，不证明睡眠已进入。DCache/Uncache错误以真实error.valid门控。
- TL A/B/C/D/E各有真实ready；握手方向和背压条件一致。顶层外部请求/探测/响应没有混称同事务。

## 数据与文档同步检查

已重新由同一top_catalog生成top_io_events表，133个ID与condition逐项一致，并增加本表引用端口的方向/位宽附录。source中补齐顶层RTL声明行号。条件中无prev、ANY、COUNT、模板索引或省略号。
