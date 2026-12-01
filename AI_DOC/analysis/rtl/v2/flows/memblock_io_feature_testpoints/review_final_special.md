# 最终测试点树：向量与预取独立复查

版本：V2；复查日期：2026-11-29；复查者：module_vector。范围是 special_catalog 的522个 active 条目、7个 excluded，以及全树向量/预取专题归属。以 Scala 解释语义，以当前生成 Verilog 模块头及 MemBlock 实例连接确认真实 IO。结论：发现项已关闭，本范围静态复查通过，无已知未关闭项。

## 专用名词

active 是纳入当前 IO 采集清单的条件；excluded 是明确排除且不进入采集分母的条件。完整路径是 MemBlock.<真实实例>.<真实模块端口>。FOF 是首故障读的长度修正语义；ROB flag 与 value 共同标识指令，不能仅比较 value。Valid-only 指接口只有 valid，不补造 ready。

## 实质发现与关闭

FSP-01：最终 JSON 中9条 L1Prefetcher 条件最初未把真实模块端口 pf_ctrl_enable 或 stride_train_0/1/2_valid 展开为完整实例路径。源 catalog 与 Markdown 局部条件正确；生成器遗漏了没有 io_ 前缀的端口。

涉及 L1PF-LOCAL-OFF-L0/L1/L2，以及 L1PF-STRIDE-L0/L1/L2-EN0/EN1。已提供 final_review_fixes_special.json；主agent完成最终文件修正。复查全部9条现均使用 MemBlock.inner_l1PrefetcherOpt.<端口>。重新逐条还原4412个完整表达式，与对应源condition比较通过，并独立扫描未展开端口，错误数为0。该项已关闭，不更改冻结的五源 catalog。

## 逐模块结论

|模块|active／excluded|复查结论|
|---|---:|---|
|VLSplitImp|79／0|两真实实例分别展开，读操作类型、EEW、掩码、VL、起点、步长、申请与片段输出均与当前 IO 对应。|
|VSSplitImp|70／3|两实例、地址与Valid-only数据通路区分；地址/数据同项使用SQ flag/value；合法整寄存器写不可达EEW保持排除。|
|VLMergeBufferImp|114／0|两申请、三反馈、两写回分别展开；同工作项比较mBIndex，异常/触发动作/布局具有有效门控。|
|VSMergeBufferImp|32／0|两个实例独立采集；hit不代表最终写内存成功或无异常；部分重放是当前反馈字段的组合。|
|VSegmentUnit|85／1|分段输入具有nf非零条件；读写/寻址/EEW、翻译、缓存与写回均有真实接口；无有效位的PMP事务归属保持排除。|
|VfofBuffer|37／0|两个输入与两个反馈的同指令比较包含完整ROB flag/value；长度比较同样具备该条件；输出无ready。|
|L1Prefetcher|58／1|三路流式训练、三路步长训练及本地/全局使能真实存在；L1有ready，L2/L3为Valid-only；9条路径遗漏已关闭。|
|SMSPrefetcher|47／2|三路训练、AGT/PHT、阈值/跨度输入与L2发布语义一致；历史预测已学习不由当前配置冒充；无L1输出及PMP归属保持排除。|

## 专题归属及边界

18条TLB-L3专用通道归预取；PTW通道6的5项归预取、外部通道7的5项及混合返回归共享翻译；SIZE4的3项归向量。依据分别为 MemBlock.sv:23427–23453、23897–23898、23941–23946，以及 LoadUnit.scala 的向量 alignedType 来源。StoreMisalignBuffer非空与redirect并发仍归公共跨界，没有把vecValid字节写使能作为向量类型。

FOF同指令和长度关系具有两路valid及完整ROB flag/value比较。四条跨模块合并申请仅表示真实直连握手，不宣称redirect后必然分配；VMergeBuffer.scala 的cancelEnq仍可能阻止建立条目。共享保护未标成标量独占，外部PTW lane不冒充预取。

Valid-only不编造ready，延迟错误不与当前请求强配历史归属；正确性预期与命中条件分列。active不使用prev、内部状态、FSM或模板索引。叶子路径内异常编码已经中文化，和源编码逐项一致；冻结源catalog保留原编码名，最终JSON的name与中文叶子路径同步，source_id用于追溯。

## 核查结果

- 全部2392 active、57 excluded集合与五源清单一致；special的522 active各出现一次，7 excluded保持排除。
- 全树4412实例采集项、24447次显式端口引用通过真实路径、端口、适用实例及顶层/本地reset核查；去除采样reset门控后与源condition等价。
- Markdown与JSON的完整局部条件逐行一致；路径最大4级，符合最多5级约束。
- special全部99处位选范围通过；八模块当前RTL SHA256与基线清单一致；专题12项检查全部通过。
- 详见 final_special_static_audit.json。文档格式检查通过。

当前工作仅为静态源码与接口复查。未实现covergroup、未运行编译或仿真，不能声称上述条件已经动态命中或功能正确。后续实现必须逐实例采集并独立检查预期行为。

## 最后一次重渲染复查

主agent合并其他复查建议并重新生成最终Markdown/JSON后，本轮重新执行全集检查。此前部分异常叶子的name仍为编码名、path已为中文名；当前name与path均同步中文化。对special涉及的69个改名条目，逐项依据condition中的异常位或pf/gpf/af字段核对ExceptionNO定义，读/写访问故障、地址未对齐、页故障、客户机页故障、断点及硬件错误映射正确，没有因改名改变门控条件。其余453个special条目名称保持原义。

4412项完整表达式、24447次端口引用、Markdown条件、实际实例、reset门控及12项专题检查再次通过。9条L1Prefetcher路径修正仍然保留，无已知未关闭项。

最终模块名称同步确认：已逐ID复核final_review_fixes.json中的84条异常／故障名称及2条SQ flag名称，对应modules表格、最终JSON名称与真实condition一致；异常位与ExceptionNO定义一致，条件未变。README与review_summary的24模块、14一级、2392有效／57排除、4412采集项及当前最深4级等统计与最终JSON一致；向量489、预取155统计正确。
