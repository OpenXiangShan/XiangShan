# MemExeUnit IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

将已准备的64位store数据、类型和SQ索引组合转送给存储侧。当前生成模块只有16个端口，没有内部缓冲。

- Scala主要来源：`src/main/scala/xiangshan/backend/exu/ExeUnit.scala:439`。
- Verilog准则：`build/rtl/MemExeUnit.sv`；SHA-256：`2af99ba54a3effbb6149c296b86e153f4407a2899dc22f0d9c2515f090101a62`。
- 实际实例：`MemBlock.inner_stdExeUnits_0`、`MemBlock.inner_stdExeUnits_1`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

采集时顶层`MemBlock.reset`必须为0；本组合模块没有reset端口。未知值不计入覆盖。

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，排除系统复位及未知值；MemExeUnit为组合通路，沿用系统观察沿。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|STD-01|接收一份 store 数据|`io_in_valid && io_in_ready`|数据与对应 SQ 身份应一起送出。|接收事件；按 `io_in_bits_uop_fuOpType` 分类，合法取值由发射端决定。|
|STD-02|输出一份 store 数据|`io_out_valid && io_out_ready`|核对输出与本拍输入一致。|输出握手；同时采集 `io_out_bits_data`、`io_out_bits_uop_sqIdx_flag`、`io_out_bits_uop_sqIdx_value`。|
|STD-03|输出被下游挡住|`io_out_valid && !io_out_ready`|上游应遵循连接通路的握手约定。|出现背压；此模块无寄存器，不把多拍保持当成本模块已缓冲。|
|STD-04|数据为全零或全一|`io_in_valid && io_in_ready && (io_in_bits_src_0 == 64'h0 \|\| io_in_bits_src_0 == 64'hffffffffffffffff)`|核对位传递。|该条是零或全一的合并集合；分别覆盖的精确数据分类见补充条目。|
|STD-05_01_0_0_0| 接收SQ索引回绕标志flag=0的数据请求 |`io_in_valid && io_in_ready && io_in_bits_uop_sqIdx_flag == 0`|输出保留 flag 与 value。|b=0、1 分开计；索引值由 `io_in_bits_uop_sqIdx_value` 采集。|
|STD-05_01_0_0_1| 接收SQ索引回绕标志flag=1的数据请求 |`io_in_valid && io_in_ready && io_in_bits_uop_sqIdx_flag == 1`|输出保留 flag 与 value。|b=0、1 分开计；索引值由 `io_in_bits_uop_sqIdx_value` 采集。|
|STD_DATA_全零|接收全零store数据|`io_in_valid && io_in_ready && io_in_bits_src_0 == 64'h0`|核对位传递。|64位典型数据图样。|
|STD_DATA_全一|接收全一store数据|`io_in_valid && io_in_ready && io_in_bits_src_0 == 64'hffffffffffffffff`|核对位传递。|64位典型数据图样。|


## 合法性、裁剪与排除项

没有clock、reset、flush和ROB flag。数据与SQ身份直接通过；不能建立内部队列、flush清除或多拍保持的覆盖目标。

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>正式条件引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`io_in_bits_src_0`|输入|`[63:0]`|
|`io_in_bits_uop_sqIdx_flag`|输入|`1`|
|`io_in_ready`|输出|`1`|
|`io_in_valid`|输入|`1`|
|`io_out_ready`|输入|`1`|
|`io_out_valid`|输出|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；独立review状态由总任务另行登记，作者不自行宣称全任务完成。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0`，本模块没有本地 reset 端口，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_execution.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
