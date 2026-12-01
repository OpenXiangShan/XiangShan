# MemBlock 顶层 IO 可采集事件

版本与产物哈希见[总入口](README.md)。本文件仅使用当前生成 `MemBlock.sv` 的顶层端口。

## 采样与命名

在MemBlock时钟上升沿观察更新前端口，顶层`MemBlock.reset`为0才采集。写回接口没有ready，按valid事件采样，不能从Scala Decoupled类型补造ready。顶层sfence延迟两拍、redirect先寄存后到内部，不能把顶层本拍输入与内部当前结果直接拼成同次事务。条件仅表示场景发生，结果正确性独立检查。完整路径为 `MemBlock.<端口>`。

sfence中的rs1/rs2是源寄存器是否为x0的标志：1表示x0（所有地址/所有ID），0表示使用指定addr/id。hv/hg的00、10、01分别是SFENCE.VMA、HFENCE.VVMA、HFENCE.GVMA，不能把11列为合法类别。依据 `src/main/scala/xiangshan/backend/fu/Fence.scala:67`。

|编号|通俗场景|完整当前IO条件|预期检查|边界说明|
|---|---|---|---|---|
|TOP_LD_ACCEPT_0|标量地址发射口0接收请求|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready`|对应接口的结果、数据与事务归属由独立检查核对。|该入口承载普通load、hypervisor load及软件预取；裸握手只证明入口接收，不单独证明普通load类别。具体类型由独立操作编码仓区分。|
|TOP_LD_STALL_0|标量读发射口0受背压|`io_ooo_to_mem_issueLda_0_valid && !io_ooo_to_mem_issueLda_0_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_OP_0_0|读口0接收字节有符号读取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd0`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_0_1|读口0接收半字有符号读取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd1`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_0_2|读口0接收字有符号读取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd2`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_0_3|读口0接收双字读取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd3`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_0_4|读口0接收字节无符号读取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd4`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_0_5|读口0接收半字无符号读取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd5`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_0_6|读口0接收字无符号读取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd6`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_SWPF_0_8|标量入口0接收软件取指预取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd8`|对应接口的结果、数据与事务归属由独立检查核对。|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|TOP_SWPF_0_9|标量入口0接收软件读预取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd9`|对应接口的结果、数据与事务归属由独立检查核对。|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|TOP_SWPF_0_10|标量入口0接收软件写预取|`io_ooo_to_mem_issueLda_0_valid && io_ooo_to_mem_issueLda_0_ready && io_ooo_to_mem_issueLda_0_bits_uop_fuOpType == 9'd10`|对应接口的结果、数据与事务归属由独立检查核对。|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|TOP_LD_WB_0|读写回口0发布有效结果|`io_mem_to_ooo_writebackLda_0_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_0_3|读写回口0报告断点|`io_mem_to_ooo_writebackLda_0_valid && io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_3`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_0_4|读写回口0报告读地址非对齐|`io_mem_to_ooo_writebackLda_0_valid && io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_4`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_0_5|读写回口0报告读访问故障|`io_mem_to_ooo_writebackLda_0_valid && io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_5`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_0_13|读写回口0报告读页故障|`io_mem_to_ooo_writebackLda_0_valid && io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_13`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_0_21|读写回口0报告读客户机页故障|`io_mem_to_ooo_writebackLda_0_valid && io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_21`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_TRIGGER_0_0|读写回口0报告断点动作|`io_mem_to_ooo_writebackLda_0_valid && io_mem_to_ooo_writebackLda_0_bits_uop_trigger == 4'd0`|对应接口的结果、数据与事务归属由独立检查核对。|动作编码以TriggerAction定义为准；None=15，0为断点动作。结果事件不能反推触发器配置正确。|
|TOP_LD_TRIGGER_0_1|读写回口0报告调试动作|`io_mem_to_ooo_writebackLda_0_valid && io_mem_to_ooo_writebackLda_0_bits_uop_trigger == 4'd1`|对应接口的结果、数据与事务归属由独立检查核对。|动作编码以TriggerAction定义为准；None=15，0为断点动作。结果事件不能反推触发器配置正确。|
|TOP_LD_ACCEPT_1|标量地址发射口1接收请求|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready`|对应接口的结果、数据与事务归属由独立检查核对。|该入口承载普通load、hypervisor load及软件预取；裸握手只证明入口接收，不单独证明普通load类别。具体类型由独立操作编码仓区分。|
|TOP_LD_STALL_1|标量读发射口1受背压|`io_ooo_to_mem_issueLda_1_valid && !io_ooo_to_mem_issueLda_1_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_OP_1_0|读口1接收字节有符号读取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd0`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_1_1|读口1接收半字有符号读取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd1`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_1_2|读口1接收字有符号读取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd2`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_1_3|读口1接收双字读取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd3`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_1_4|读口1接收字节无符号读取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd4`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_1_5|读口1接收半字无符号读取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd5`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_1_6|读口1接收字无符号读取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd6`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_SWPF_1_8|标量入口1接收软件取指预取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd8`|对应接口的结果、数据与事务归属由独立检查核对。|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|TOP_SWPF_1_9|标量入口1接收软件读预取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd9`|对应接口的结果、数据与事务归属由独立检查核对。|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|TOP_SWPF_1_10|标量入口1接收软件写预取|`io_ooo_to_mem_issueLda_1_valid && io_ooo_to_mem_issueLda_1_ready && io_ooo_to_mem_issueLda_1_bits_uop_fuOpType == 9'd10`|对应接口的结果、数据与事务归属由独立检查核对。|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|TOP_LD_WB_1|读写回口1发布有效结果|`io_mem_to_ooo_writebackLda_1_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_1_3|读写回口1报告断点|`io_mem_to_ooo_writebackLda_1_valid && io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_3`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_1_4|读写回口1报告读地址非对齐|`io_mem_to_ooo_writebackLda_1_valid && io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_4`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_1_5|读写回口1报告读访问故障|`io_mem_to_ooo_writebackLda_1_valid && io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_5`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_1_13|读写回口1报告读页故障|`io_mem_to_ooo_writebackLda_1_valid && io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_13`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_1_21|读写回口1报告读客户机页故障|`io_mem_to_ooo_writebackLda_1_valid && io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_21`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_TRIGGER_1_0|读写回口1报告断点动作|`io_mem_to_ooo_writebackLda_1_valid && io_mem_to_ooo_writebackLda_1_bits_uop_trigger == 4'd0`|对应接口的结果、数据与事务归属由独立检查核对。|动作编码以TriggerAction定义为准；None=15，0为断点动作。结果事件不能反推触发器配置正确。|
|TOP_LD_TRIGGER_1_1|读写回口1报告调试动作|`io_mem_to_ooo_writebackLda_1_valid && io_mem_to_ooo_writebackLda_1_bits_uop_trigger == 4'd1`|对应接口的结果、数据与事务归属由独立检查核对。|动作编码以TriggerAction定义为准；None=15，0为断点动作。结果事件不能反推触发器配置正确。|
|TOP_LD_ACCEPT_2|标量地址发射口2接收请求|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready`|对应接口的结果、数据与事务归属由独立检查核对。|该入口承载普通load、hypervisor load及软件预取；裸握手只证明入口接收，不单独证明普通load类别。具体类型由独立操作编码仓区分。|
|TOP_LD_STALL_2|标量读发射口2受背压|`io_ooo_to_mem_issueLda_2_valid && !io_ooo_to_mem_issueLda_2_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_OP_2_0|读口2接收字节有符号读取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd0`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_2_1|读口2接收半字有符号读取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd1`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_2_2|读口2接收字有符号读取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd2`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_2_3|读口2接收双字读取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd3`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_2_4|读口2接收字节无符号读取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd4`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_2_5|读口2接收半字无符号读取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd5`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_LD_OP_2_6|读口2接收字无符号读取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd6`|对应接口的结果、数据与事务归属由独立检查核对。|读操作编码依据src/main/scala/xiangshan/package.scala:538-544；仅指请求接收，不推断写回。|
|TOP_SWPF_2_8|标量入口2接收软件取指预取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd8`|对应接口的结果、数据与事务归属由独立检查核对。|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|TOP_SWPF_2_9|标量入口2接收软件读预取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd9`|对应接口的结果、数据与事务归属由独立检查核对。|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|TOP_SWPF_2_10|标量入口2接收软件写预取|`io_ooo_to_mem_issueLda_2_valid && io_ooo_to_mem_issueLda_2_ready && io_ooo_to_mem_issueLda_2_bits_uop_fuOpType == 9'd10`|对应接口的结果、数据与事务归属由独立检查核对。|软件预取编码依据src/main/scala/xiangshan/package.scala:561-563。|
|TOP_LD_WB_2|读写回口2发布有效结果|`io_mem_to_ooo_writebackLda_2_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_2_3|读写回口2报告断点|`io_mem_to_ooo_writebackLda_2_valid && io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_3`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_2_4|读写回口2报告读地址非对齐|`io_mem_to_ooo_writebackLda_2_valid && io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_4`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_2_5|读写回口2报告读访问故障|`io_mem_to_ooo_writebackLda_2_valid && io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_5`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_2_13|读写回口2报告读页故障|`io_mem_to_ooo_writebackLda_2_valid && io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_13`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_EX_2_21|读写回口2报告读客户机页故障|`io_mem_to_ooo_writebackLda_2_valid && io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_21`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_LD_TRIGGER_2_0|读写回口2报告断点动作|`io_mem_to_ooo_writebackLda_2_valid && io_mem_to_ooo_writebackLda_2_bits_uop_trigger == 4'd0`|对应接口的结果、数据与事务归属由独立检查核对。|动作编码以TriggerAction定义为准；None=15，0为断点动作。结果事件不能反推触发器配置正确。|
|TOP_LD_TRIGGER_2_1|读写回口2报告调试动作|`io_mem_to_ooo_writebackLda_2_valid && io_mem_to_ooo_writebackLda_2_bits_uop_trigger == 4'd1`|对应接口的结果、数据与事务归属由独立检查核对。|动作编码以TriggerAction定义为准；None=15，0为断点动作。结果事件不能反推触发器配置正确。|
|TOP_STA_ACCEPT_0|写地址发射口0接收请求|`io_ooo_to_mem_issueSta_0_valid && io_ooo_to_mem_issueSta_0_ready`|对应接口的结果、数据与事务归属由独立检查核对。|写地址入口也可能路由原子、比较交换或缓存维护操作。裸握手只证明地址微操作被接收，不证明已写内存。|
|TOP_STA_STALL_0|写地址发射口0受背压|`io_ooo_to_mem_issueSta_0_valid && !io_ooo_to_mem_issueSta_0_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STA_WB_0|写地址写回口0发布有效结果|`io_mem_to_ooo_writebackSta_0_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STD_ACCEPT_0|写数据发射口0接收请求|`io_ooo_to_mem_issueStd_0_valid && io_ooo_to_mem_issueStd_0_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STD_STALL_0|写数据发射口0受背压|`io_ooo_to_mem_issueStd_0_valid && !io_ooo_to_mem_issueStd_0_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STD_WB_0|写数据写回口0发布有效结果|`io_mem_to_ooo_writebackStd_0_valid`|对应接口的结果、数据与事务归属由独立检查核对。|该输出valid由数据通路fire且非AMO类型产生，报告数据微操作已接收；不代表store已写入内存。依据MemBlock.scala:554–558。|
|TOP_VEC_ACCEPT_0|向量发射口0接收请求|`io_ooo_to_mem_issueVldu_0_valid && io_ooo_to_mem_issueVldu_0_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_VEC_STALL_0|向量发射口0受背压|`io_ooo_to_mem_issueVldu_0_valid && !io_ooo_to_mem_issueVldu_0_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_VEC_WB_0|向量写回口0发布有效结果|`io_mem_to_ooo_writebackVldu_0_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STA_ACCEPT_1|写地址发射口1接收请求|`io_ooo_to_mem_issueSta_1_valid && io_ooo_to_mem_issueSta_1_ready`|对应接口的结果、数据与事务归属由独立检查核对。|写地址入口也可能路由原子、比较交换或缓存维护操作。裸握手只证明地址微操作被接收，不证明已写内存。|
|TOP_STA_STALL_1|写地址发射口1受背压|`io_ooo_to_mem_issueSta_1_valid && !io_ooo_to_mem_issueSta_1_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STA_WB_1|写地址写回口1发布有效结果|`io_mem_to_ooo_writebackSta_1_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STD_ACCEPT_1|写数据发射口1接收请求|`io_ooo_to_mem_issueStd_1_valid && io_ooo_to_mem_issueStd_1_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STD_STALL_1|写数据发射口1受背压|`io_ooo_to_mem_issueStd_1_valid && !io_ooo_to_mem_issueStd_1_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STD_WB_1|写数据写回口1发布有效结果|`io_mem_to_ooo_writebackStd_1_valid`|对应接口的结果、数据与事务归属由独立检查核对。|该输出valid由数据通路fire且非AMO类型产生，报告数据微操作已接收；不代表store已写入内存。依据MemBlock.scala:554–558。|
|TOP_VEC_ACCEPT_1|向量发射口1接收请求|`io_ooo_to_mem_issueVldu_1_valid && io_ooo_to_mem_issueVldu_1_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_VEC_STALL_1|向量发射口1受背压|`io_ooo_to_mem_issueVldu_1_valid && !io_ooo_to_mem_issueVldu_1_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_VEC_WB_1|向量写回口1发布有效结果|`io_mem_to_ooo_writebackVldu_1_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_ALLOC_0_0|分配槽0出现读队列分配请求|`io_ooo_to_mem_enqLsq_req_0_valid && io_ooo_to_mem_enqLsq_needAlloc_0[0]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_0_1|分配槽0出现写队列分配请求|`io_ooo_to_mem_enqLsq_req_0_valid && io_ooo_to_mem_enqLsq_needAlloc_0[1]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_1_0|分配槽1出现读队列分配请求|`io_ooo_to_mem_enqLsq_req_1_valid && io_ooo_to_mem_enqLsq_needAlloc_1[0]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_1_1|分配槽1出现写队列分配请求|`io_ooo_to_mem_enqLsq_req_1_valid && io_ooo_to_mem_enqLsq_needAlloc_1[1]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_2_0|分配槽2出现读队列分配请求|`io_ooo_to_mem_enqLsq_req_2_valid && io_ooo_to_mem_enqLsq_needAlloc_2[0]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_2_1|分配槽2出现写队列分配请求|`io_ooo_to_mem_enqLsq_req_2_valid && io_ooo_to_mem_enqLsq_needAlloc_2[1]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_3_0|分配槽3出现读队列分配请求|`io_ooo_to_mem_enqLsq_req_3_valid && io_ooo_to_mem_enqLsq_needAlloc_3[0]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_3_1|分配槽3出现写队列分配请求|`io_ooo_to_mem_enqLsq_req_3_valid && io_ooo_to_mem_enqLsq_needAlloc_3[1]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_4_0|分配槽4出现读队列分配请求|`io_ooo_to_mem_enqLsq_req_4_valid && io_ooo_to_mem_enqLsq_needAlloc_4[0]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_4_1|分配槽4出现写队列分配请求|`io_ooo_to_mem_enqLsq_req_4_valid && io_ooo_to_mem_enqLsq_needAlloc_4[1]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_5_0|分配槽5出现读队列分配请求|`io_ooo_to_mem_enqLsq_req_5_valid && io_ooo_to_mem_enqLsq_needAlloc_5[0]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_ALLOC_5_1|分配槽5出现写队列分配请求|`io_ooo_to_mem_enqLsq_req_5_valid && io_ooo_to_mem_enqLsq_needAlloc_5[1]`|对应接口的结果、数据与事务归属由独立检查核对。|这是边界分配请求事件；顶层没有enqLsq ready，不把它称作在所有redirect场景下均成功分配。|
|TOP_REDIRECT|顶层接收重定向输入|`io_redirect_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_REDIRECT_LEVEL_0|收到flushAfter级别重定向|`io_redirect_valid && io_redirect_bits_level == 1'b0`|对应接口的结果、数据与事务归属由独立检查核对。|level=0只清除目标之后的指令；Scala package.scala:179–185。顶层redirect先寄存后传给子模块，不能与内部当前结果直接判为同一取消事件。|
|TOP_REDIRECT_LEVEL_1|收到包含目标自身的flush级别重定向|`io_redirect_valid && io_redirect_bits_level == 1'b1`|对应接口的结果、数据与事务归属由独立检查核对。|level=1清除目标自身及之后指令；Scala package.scala:179–185。|
|TOP_VIOLATION|发布访存回滚请求|`io_mem_to_ooo_memoryViolation_valid`|对应接口的结果、数据与事务归属由独立检查核对。|合并LsqWrapper与LoadUnit等回滚来源；valid证明回滚请求发布，不能独立归因于某一特定历史读写冲突。|
|TOP_FLUSH_SB|后端请求排空写缓冲|`io_ooo_to_mem_flushSb`|写缓冲和非缓存通路最终排空及sbIsEmpty时序由独立检查负责。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_SB_EMPTY|顶层发布store通路排空报告|`io_mem_to_ooo_sbIsEmpty`|对应接口的结果、数据与事务归属由独立检查核对。|该输出是RegNext(sbuffer.flush.empty && uncache.flush.empty)，包含Sbuffer所检查的SQ空条件；是寄存报告，不与当前内部empty直接拼成同拍事实。依据MemBlock.scala:1785–1786。|
|TOP_CANCEL_lq|顶层报告LQ取消计数非零|`io_mem_to_ooo_lqCancelCnt != 0`|对应接口的结果、数据与事务归属由独立检查核对。|计数报告事件；不能与当前redirect直接认作同次取消。|
|TOP_DEQ_lq|顶层报告LQ释放条目|`io_mem_to_ooo_lqDeq != 0`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_CANCEL_sq|顶层报告SQ取消计数非零|`io_mem_to_ooo_sqCancelCnt != 0`|对应接口的结果、数据与事务归属由独立检查核对。|计数报告事件；不能与当前redirect直接认作同次取消。|
|TOP_DEQ_sq|顶层报告SQ释放条目|`io_mem_to_ooo_sqDeq != 0`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_STORE_COMMIT|后端提交一个或多个store|`io_ooo_to_mem_lsqio_scommit != 0`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_MMIO_LOAD_0|读通路0发布MMIO等待通知|`io_mem_to_ooo_lsqio_loadMmio_0`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_MMIO_LOAD_1|读通路1发布MMIO等待通知|`io_mem_to_ooo_lsqio_loadMmio_1`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_MMIO_LOAD_2|读通路2发布MMIO等待通知|`io_mem_to_ooo_lsqio_loadMmio_2`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_MMIO_STORE|写通路发布MMIO等待通知|`io_mem_to_ooo_lsqio_storeMmio`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_SFENCE_00|地址空间失效输入：指定地址、指定ASID/VMID|`io_ooo_to_mem_sfence_valid && io_ooo_to_mem_sfence_bits_rs1 == 1'b0 && io_ooo_to_mem_sfence_bits_rs2 == 1'b0`|对应接口的结果、数据与事务归属由独立检查核对。|rs1/rs2是“源寄存器为x0”的布尔标志，不是寄存器编号或源值：1表示x0，0表示非x0。rs1=1选择所有地址，rs1=0使用addr；rs2=1选择全部ID，rs2=0使用id。ID是ASID或VMID，随SFENCE/HFENCE类型解释。依据Fence.scala:67–77。顶层输入比内部sfence早两拍，本条件不声称内部本拍失效。|
|TOP_SFENCE_01|地址空间失效输入：指定地址、所有ASID/VMID|`io_ooo_to_mem_sfence_valid && io_ooo_to_mem_sfence_bits_rs1 == 1'b0 && io_ooo_to_mem_sfence_bits_rs2 == 1'b1`|对应接口的结果、数据与事务归属由独立检查核对。|rs1/rs2是“源寄存器为x0”的布尔标志，不是寄存器编号或源值：1表示x0，0表示非x0。rs1=1选择所有地址，rs1=0使用addr；rs2=1选择全部ID，rs2=0使用id。ID是ASID或VMID，随SFENCE/HFENCE类型解释。依据Fence.scala:67–77。顶层输入比内部sfence早两拍，本条件不声称内部本拍失效。|
|TOP_SFENCE_10|地址空间失效输入：所有地址、指定ASID/VMID|`io_ooo_to_mem_sfence_valid && io_ooo_to_mem_sfence_bits_rs1 == 1'b1 && io_ooo_to_mem_sfence_bits_rs2 == 1'b0`|对应接口的结果、数据与事务归属由独立检查核对。|rs1/rs2是“源寄存器为x0”的布尔标志，不是寄存器编号或源值：1表示x0，0表示非x0。rs1=1选择所有地址，rs1=0使用addr；rs2=1选择全部ID，rs2=0使用id。ID是ASID或VMID，随SFENCE/HFENCE类型解释。依据Fence.scala:67–77。顶层输入比内部sfence早两拍，本条件不声称内部本拍失效。|
|TOP_SFENCE_11|地址空间失效输入：所有地址、所有ASID/VMID|`io_ooo_to_mem_sfence_valid && io_ooo_to_mem_sfence_bits_rs1 == 1'b1 && io_ooo_to_mem_sfence_bits_rs2 == 1'b1`|对应接口的结果、数据与事务归属由独立检查核对。|rs1/rs2是“源寄存器为x0”的布尔标志，不是寄存器编号或源值：1表示x0，0表示非x0。rs1=1选择所有地址，rs1=0使用addr；rs2=1选择全部ID，rs2=0使用id。ID是ASID或VMID，随SFENCE/HFENCE类型解释。依据Fence.scala:67–77。顶层输入比内部sfence早两拍，本条件不声称内部本拍失效。|
|TOP_SFENCE_STAGE_00|SFENCE.VMA类型失效输入|`io_ooo_to_mem_sfence_valid && io_ooo_to_mem_sfence_bits_hv == 1'b0 && io_ooo_to_mem_sfence_bits_hg == 1'b0`|对应接口的结果、数据与事务归属由独立检查核对。|hv/hg由Fence操作类型互斥生成：SFENCE=00、HFENCE.VVMA=10、HFENCE.GVMA=01。SFENCE在虚拟化环境也可作用于VS地址空间，因此00不笼统命名为仅宿主一阶段；11不是合法指令类别。这里只采输入类型，不推断失效已完成。|
|TOP_SFENCE_STAGE_10|HFENCE.VVMA类型失效输入|`io_ooo_to_mem_sfence_valid && io_ooo_to_mem_sfence_bits_hv == 1'b1 && io_ooo_to_mem_sfence_bits_hg == 1'b0`|对应接口的结果、数据与事务归属由独立检查核对。|hv/hg由Fence操作类型互斥生成：SFENCE=00、HFENCE.VVMA=10、HFENCE.GVMA=01。SFENCE在虚拟化环境也可作用于VS地址空间，因此00不笼统命名为仅宿主一阶段；11不是合法指令类别。这里只采输入类型，不推断失效已完成。|
|TOP_SFENCE_STAGE_01|HFENCE.GVMA类型失效输入|`io_ooo_to_mem_sfence_valid && io_ooo_to_mem_sfence_bits_hv == 1'b0 && io_ooo_to_mem_sfence_bits_hg == 1'b1`|对应接口的结果、数据与事务归属由独立检查核对。|hv/hg由Fence操作类型互斥生成：SFENCE=00、HFENCE.VVMA=10、HFENCE.GVMA=01。SFENCE在虚拟化环境也可作用于VS地址空间，因此00不笼统命名为仅宿主一阶段；11不是合法指令类别。这里只采输入类型，不推断失效已完成。|
|TOP_WFI_wfiReq|出现休眠请求|`io_wfi_wfiReq`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_WFI_wfiSafe|顶层报告休眠安全|`io_wfi_wfiSafe`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_ERROR_dcache|顶层发布dcache总线错误|`io_dcacheError_ecc_error_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_ERROR_uncache|顶层发布uncache总线错误|`io_uncacheError_ecc_error_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_IFETCHPF_0|读通路0发出取指预取提示|`io_ifetchPrefetch_0_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_IFETCHPF_1|读通路1发出取指预取提示|`io_ifetchPrefetch_1_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_IFETCHPF_2|读通路2发出取指预取提示|`io_ifetchPrefetch_2_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_L2PF|发布L2预取地址|`auto_inner_l2_pf_sender_out_addr_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_L3PF|发布L3预取地址|`auto_inner_l3_pf_sender_out_addr_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_L2_HINT|接收L2提示|`io_l2_hint_valid`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_L2_FLUSH_DONE|接收L2排空完成指示|`io_l2_flush_done`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_A|DCache对外请求通道握手|`auto_inner_dcache_client_out_a_valid && auto_inner_dcache_client_out_a_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_A_STALL|DCache对外请求通道背压|`auto_inner_dcache_client_out_a_valid && !auto_inner_dcache_client_out_a_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_B|DCache对外探测通道握手|`auto_inner_dcache_client_out_b_valid && auto_inner_dcache_client_out_b_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_B_STALL|DCache对外探测通道背压|`auto_inner_dcache_client_out_b_valid && !auto_inner_dcache_client_out_b_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_C|DCache对外释放或探测应答通道握手|`auto_inner_dcache_client_out_c_valid && auto_inner_dcache_client_out_c_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_C_STALL|DCache对外释放或探测应答通道背压|`auto_inner_dcache_client_out_c_valid && !auto_inner_dcache_client_out_c_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_D|DCache对外返回通道握手|`auto_inner_dcache_client_out_d_valid && auto_inner_dcache_client_out_d_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_D_STALL|DCache对外返回通道背压|`auto_inner_dcache_client_out_d_valid && !auto_inner_dcache_client_out_d_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_E|DCache对外Grant确认通道握手|`auto_inner_dcache_client_out_e_valid && auto_inner_dcache_client_out_e_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|
|TOP_TL_E_STALL|DCache对外Grant确认通道背压|`auto_inner_dcache_client_out_e_valid && !auto_inner_dcache_client_out_e_ready`|对应接口的结果、数据与事务归属由独立检查核对。|当前IO组合，按MemBlock时钟上升沿观察更新前值，顶层`MemBlock.reset`为0才采集。|

## 本表使用的顶层端口核对

<details><summary>方向与位宽</summary>

|端口|方向（相对MemBlock）|位宽|
|---|---|---|
|`auto_inner_dcache_client_out_a_ready`|输入|`1`|
|`auto_inner_dcache_client_out_a_valid`|输出|`1`|
|`auto_inner_dcache_client_out_b_ready`|输出|`1`|
|`auto_inner_dcache_client_out_b_valid`|输入|`1`|
|`auto_inner_dcache_client_out_c_ready`|输入|`1`|
|`auto_inner_dcache_client_out_c_valid`|输出|`1`|
|`auto_inner_dcache_client_out_d_ready`|输出|`1`|
|`auto_inner_dcache_client_out_d_valid`|输入|`1`|
|`auto_inner_dcache_client_out_e_ready`|输入|`1`|
|`auto_inner_dcache_client_out_e_valid`|输出|`1`|
|`auto_inner_l2_pf_sender_out_addr_valid`|输出|`1`|
|`auto_inner_l3_pf_sender_out_addr_valid`|输出|`1`|
|`io_dcacheError_ecc_error_valid`|输出|`1`|
|`io_ifetchPrefetch_0_valid`|输出|`1`|
|`io_ifetchPrefetch_1_valid`|输出|`1`|
|`io_ifetchPrefetch_2_valid`|输出|`1`|
|`io_l2_flush_done`|输入|`1`|
|`io_l2_hint_valid`|输入|`1`|
|`io_mem_to_ooo_lqCancelCnt`|输出|`[6:0]`|
|`io_mem_to_ooo_lqDeq`|输出|`[3:0]`|
|`io_mem_to_ooo_lsqio_loadMmio_0`|输出|`1`|
|`io_mem_to_ooo_lsqio_loadMmio_1`|输出|`1`|
|`io_mem_to_ooo_lsqio_loadMmio_2`|输出|`1`|
|`io_mem_to_ooo_lsqio_storeMmio`|输出|`1`|
|`io_mem_to_ooo_memoryViolation_valid`|输出|`1`|
|`io_mem_to_ooo_sbIsEmpty`|输出|`1`|
|`io_mem_to_ooo_sqCancelCnt`|输出|`[5:0]`|
|`io_mem_to_ooo_sqDeq`|输出|`[1:0]`|
|`io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_13`|输出|`1`|
|`io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_21`|输出|`1`|
|`io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_3`|输出|`1`|
|`io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_4`|输出|`1`|
|`io_mem_to_ooo_writebackLda_0_bits_uop_exceptionVec_5`|输出|`1`|
|`io_mem_to_ooo_writebackLda_0_bits_uop_trigger`|输出|`[3:0]`|
|`io_mem_to_ooo_writebackLda_0_valid`|输出|`1`|
|`io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_13`|输出|`1`|
|`io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_21`|输出|`1`|
|`io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_3`|输出|`1`|
|`io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_4`|输出|`1`|
|`io_mem_to_ooo_writebackLda_1_bits_uop_exceptionVec_5`|输出|`1`|
|`io_mem_to_ooo_writebackLda_1_bits_uop_trigger`|输出|`[3:0]`|
|`io_mem_to_ooo_writebackLda_1_valid`|输出|`1`|
|`io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_13`|输出|`1`|
|`io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_21`|输出|`1`|
|`io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_3`|输出|`1`|
|`io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_4`|输出|`1`|
|`io_mem_to_ooo_writebackLda_2_bits_uop_exceptionVec_5`|输出|`1`|
|`io_mem_to_ooo_writebackLda_2_bits_uop_trigger`|输出|`[3:0]`|
|`io_mem_to_ooo_writebackLda_2_valid`|输出|`1`|
|`io_mem_to_ooo_writebackSta_0_valid`|输出|`1`|
|`io_mem_to_ooo_writebackSta_1_valid`|输出|`1`|
|`io_mem_to_ooo_writebackStd_0_valid`|输出|`1`|
|`io_mem_to_ooo_writebackStd_1_valid`|输出|`1`|
|`io_mem_to_ooo_writebackVldu_0_valid`|输出|`1`|
|`io_mem_to_ooo_writebackVldu_1_valid`|输出|`1`|
|`io_ooo_to_mem_enqLsq_needAlloc_0`|输入|`[1:0]`|
|`io_ooo_to_mem_enqLsq_needAlloc_1`|输入|`[1:0]`|
|`io_ooo_to_mem_enqLsq_needAlloc_2`|输入|`[1:0]`|
|`io_ooo_to_mem_enqLsq_needAlloc_3`|输入|`[1:0]`|
|`io_ooo_to_mem_enqLsq_needAlloc_4`|输入|`[1:0]`|
|`io_ooo_to_mem_enqLsq_needAlloc_5`|输入|`[1:0]`|
|`io_ooo_to_mem_enqLsq_req_0_valid`|输入|`1`|
|`io_ooo_to_mem_enqLsq_req_1_valid`|输入|`1`|
|`io_ooo_to_mem_enqLsq_req_2_valid`|输入|`1`|
|`io_ooo_to_mem_enqLsq_req_3_valid`|输入|`1`|
|`io_ooo_to_mem_enqLsq_req_4_valid`|输入|`1`|
|`io_ooo_to_mem_enqLsq_req_5_valid`|输入|`1`|
|`io_ooo_to_mem_flushSb`|输入|`1`|
|`io_ooo_to_mem_issueLda_0_bits_uop_fuOpType`|输入|`[8:0]`|
|`io_ooo_to_mem_issueLda_0_ready`|输出|`1`|
|`io_ooo_to_mem_issueLda_0_valid`|输入|`1`|
|`io_ooo_to_mem_issueLda_1_bits_uop_fuOpType`|输入|`[8:0]`|
|`io_ooo_to_mem_issueLda_1_ready`|输出|`1`|
|`io_ooo_to_mem_issueLda_1_valid`|输入|`1`|
|`io_ooo_to_mem_issueLda_2_bits_uop_fuOpType`|输入|`[8:0]`|
|`io_ooo_to_mem_issueLda_2_ready`|输出|`1`|
|`io_ooo_to_mem_issueLda_2_valid`|输入|`1`|
|`io_ooo_to_mem_issueSta_0_ready`|输出|`1`|
|`io_ooo_to_mem_issueSta_0_valid`|输入|`1`|
|`io_ooo_to_mem_issueSta_1_ready`|输出|`1`|
|`io_ooo_to_mem_issueSta_1_valid`|输入|`1`|
|`io_ooo_to_mem_issueStd_0_ready`|输出|`1`|
|`io_ooo_to_mem_issueStd_0_valid`|输入|`1`|
|`io_ooo_to_mem_issueStd_1_ready`|输出|`1`|
|`io_ooo_to_mem_issueStd_1_valid`|输入|`1`|
|`io_ooo_to_mem_issueVldu_0_ready`|输出|`1`|
|`io_ooo_to_mem_issueVldu_0_valid`|输入|`1`|
|`io_ooo_to_mem_issueVldu_1_ready`|输出|`1`|
|`io_ooo_to_mem_issueVldu_1_valid`|输入|`1`|
|`io_ooo_to_mem_lsqio_scommit`|输入|`[3:0]`|
|`io_ooo_to_mem_sfence_bits_hg`|输入|`1`|
|`io_ooo_to_mem_sfence_bits_hv`|输入|`1`|
|`io_ooo_to_mem_sfence_bits_rs1`|输入|`1`|
|`io_ooo_to_mem_sfence_bits_rs2`|输入|`1`|
|`io_ooo_to_mem_sfence_valid`|输入|`1`|
|`io_redirect_bits_level`|输入|`1`|
|`io_redirect_valid`|输入|`1`|
|`io_uncacheError_ecc_error_valid`|输出|`1`|
|`io_wfi_wfiReq`|输入|`1`|
|`io_wfi_wfiSafe`|输出|`1`|

</details>

## 静态review结论

独立审查记录见 [module_review_top.md](module_review_top.md)。全部133条条件的端口存在性、方向、位宽及有效门控已核实；已修正sfence选择标志、失效类型和寄存报告命名，未发现未修正项。没有运行仿真，本结论不表示已获得动态覆盖率或验证了功能结果。


## 完整性检查补充的顶层条件（待独立review）

原133条保持不变。本节17条为静态完整性检查补充，完整结构及可达性依据见 `top_gap_additions.json`。端口存在与接线可达性已经作者核验，新增17条也已完成独立复查，见 [补充项复查记录](module_review_gap_additions.md)。

|编号|通俗场景|完整当前IO条件|预期检查|边界说明|
|---|---|---|---|---|
|TOP_ROB_pendingMMIOld|ROB输入MMIO load执行许可|`!reset && (io_ooo_to_mem_lsqio_pendingMMIOld)`|对应许可所指向的ROB事务、执行次序和非缓存请求归属由独立检查核对。|只采当前许可输入电平；许可与pendingPtr共同指示待执行事务，内部存在寄存，不能与当前Uncache请求拼成同事务。|
|TOP_ROB_pendingst|ROB输入store执行许可|`!reset && (io_ooo_to_mem_lsqio_pendingst)`|对应许可所指向的ROB事务、执行次序和非缓存请求归属由独立检查核对。|只采当前许可输入电平；许可与pendingPtr共同指示待执行事务，内部存在寄存，不能与当前Uncache请求拼成同事务。|
|TOP_TRIGGER_CFG_ACTION_0|写入访存触发器配置：断点动作|`!reset && (io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid && io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action == 4'd0)`|配置写入和后续实际触发行为须由独立检查核对。|Valid-only配置入口；只证明本拍输入动作字段，顶层CSR延迟与内部配置寄存使其不能和当前访存结果建立因果。|
|TOP_TRIGGER_CFG_ACTION_1|写入访存触发器配置：调试动作|`!reset && (io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid && io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action == 4'd1)`|配置写入和后续实际触发行为须由独立检查核对。|Valid-only配置入口；只证明本拍输入动作字段，顶层CSR延迟与内部配置寄存使其不能和当前访存结果建立因果。|
|TOP_TRIGGER_DEBUG_MODE_0|访存触发器debugMode输入为0|`!reset && (io_ooo_to_mem_csrCtrl_mem_trigger_debugMode == 1'b0)`|调试环境下的触发器抑制及结果行为由独立检查核对。|配置电平，不表示进入或退出调试模式事件；不与当前请求硬拼成采用该配置的同事务。|
|TOP_TRIGGER_DEBUG_MODE_1|访存触发器debugMode输入为1|`!reset && (io_ooo_to_mem_csrCtrl_mem_trigger_debugMode == 1'b1)`|调试环境下的触发器抑制及结果行为由独立检查核对。|配置电平，不表示进入或退出调试模式事件；不与当前请求硬拼成采用该配置的同事务。|
|TOP_ST_TRIGGER_0_0|写地址写回口0携带断点动作编码0|`!reset && (io_mem_to_ooo_writebackSta_0_valid && io_mem_to_ooo_writebackSta_0_bits_uop_trigger == 4'd0)`|对应有效写回的动作、异常与事务归属由独立检查核对。|此口复用StoreUnit_0、StoreMisalignBuffer和其他store写回；原子结果实际走读写回口0。仅统计有效载荷动作编码。尤其StoreQueue的MMIO写回会将trigger填0，编码0本身不能证明发生真实断点异常，需结合异常报告单独检查。Valid-only，没有ready。|
|TOP_ST_TRIGGER_0_1|写地址写回口0携带调试动作编码1|`!reset && (io_mem_to_ooo_writebackSta_0_valid && io_mem_to_ooo_writebackSta_0_bits_uop_trigger == 4'd1)`|对应有效写回的动作、异常与事务归属由独立检查核对。|此口复用StoreUnit_0、StoreMisalignBuffer和其他store写回；原子结果实际走读写回口0。仅统计有效载荷动作编码。尤其StoreQueue的MMIO写回会将trigger填0，编码0本身不能证明发生真实断点异常，需结合异常报告单独检查。Valid-only，没有ready。|
|TOP_ST_TRIGGER_1_0|写地址写回口1携带断点动作编码0|`!reset && (io_mem_to_ooo_writebackSta_1_valid && io_mem_to_ooo_writebackSta_1_bits_uop_trigger == 4'd0)`|对应有效写回的动作、异常与事务归属由独立检查核对。|本口由StoreUnit_1.stout直连，不包含原子结果或口0的其他store写回复用。只统计有效载荷动作编码；与当前配置写入没有同拍因果关系。Valid-only，没有ready。|
|TOP_ST_TRIGGER_1_1|写地址写回口1携带调试动作编码1|`!reset && (io_mem_to_ooo_writebackSta_1_valid && io_mem_to_ooo_writebackSta_1_bits_uop_trigger == 4'd1)`|对应有效写回的动作、异常与事务归属由独立检查核对。|本口由StoreUnit_1.stout直连，不包含原子结果或口0的其他store写回复用。只统计有效载荷动作编码；与当前配置写入没有同拍因果关系。Valid-only，没有ready。|
|TOP_LD_WAKEUP_0|读唤醒口0发布目标寄存器|`!reset && (io_mem_to_ooo_wakeup_0_valid)`|唤醒目标、后续重试及最终写回由独立检查核对。|Valid-only提前唤醒报告，不等于load最终成功或数据写回。|
|TOP_LD_WAKEUP_1|读唤醒口1发布目标寄存器|`!reset && (io_mem_to_ooo_wakeup_1_valid)`|唤醒目标、后续重试及最终写回由独立检查核对。|Valid-only提前唤醒报告，不等于load最终成功或数据写回。|
|TOP_LD_WAKEUP_2|读唤醒口2发布目标寄存器|`!reset && (io_mem_to_ooo_wakeup_2_valid)`|唤醒目标、后续重试及最终写回由独立检查核对。|Valid-only提前唤醒报告，不等于load最终成功或数据写回。|
|TOP_ST_FEEDBACK_0_0|store发射反馈口0报告hit=0|`!reset && (io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid && io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit == 1'b0)`|反馈事务、hit/重试决策及后续执行正确性由独立检查核对。|hit=0表示本轮反馈要求重试。顶层在普通store与原子反馈间选择，条件不区分来源。Valid-only，没有ready。|
|TOP_ST_FEEDBACK_0_1|store发射反馈口0报告hit=1|`!reset && (io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid && io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit == 1'b1)`|反馈事务、hit/重试决策及后续执行正确性由独立检查核对。|hit=1表示此反馈不要求本轮重试，不代表整条store、提交或写内存完整成功。顶层在普通store与原子反馈间选择，条件不区分来源。Valid-only，没有ready。|
|TOP_ST_FEEDBACK_1_0|store发射反馈口1报告hit=0|`!reset && (io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid && io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit == 1'b0)`|反馈事务、hit/重试决策及后续执行正确性由独立检查核对。|hit=0表示本轮反馈要求重试。顶层在普通store与原子反馈间选择，条件不区分来源。Valid-only，没有ready。|
|TOP_ST_FEEDBACK_1_1|store发射反馈口1报告hit=1|`!reset && (io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid && io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit == 1'b1)`|反馈事务、hit/重试决策及后续执行正确性由独立检查核对。|hit=1表示此反馈不要求本轮重试，不代表整条store、提交或写内存完整成功。顶层在普通store与原子反馈间选择，条件不区分来源。Valid-only，没有ready。|

### 本轮新增使用的顶层端口

|端口|方向（相对MemBlock）|位宽|
|---|---|---|
|`io_mem_to_ooo_staIqFeedback_0_feedbackSlow_bits_hit`|输出|`1`|
|`io_mem_to_ooo_staIqFeedback_0_feedbackSlow_valid`|输出|`1`|
|`io_mem_to_ooo_staIqFeedback_1_feedbackSlow_bits_hit`|输出|`1`|
|`io_mem_to_ooo_staIqFeedback_1_feedbackSlow_valid`|输出|`1`|
|`io_mem_to_ooo_wakeup_0_valid`|输出|`1`|
|`io_mem_to_ooo_wakeup_1_valid`|输出|`1`|
|`io_mem_to_ooo_wakeup_2_valid`|输出|`1`|
|`io_mem_to_ooo_writebackSta_0_bits_uop_trigger`|输出|`[3:0]`|
|`io_mem_to_ooo_writebackSta_0_valid`|输出|`1`|
|`io_mem_to_ooo_writebackSta_1_bits_uop_trigger`|输出|`[3:0]`|
|`io_mem_to_ooo_writebackSta_1_valid`|输出|`1`|
|`io_ooo_to_mem_csrCtrl_mem_trigger_debugMode`|输入|`1`|
|`io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_bits_tdata_action`|输入|`[3:0]`|
|`io_ooo_to_mem_csrCtrl_mem_trigger_tUpdate_valid`|输入|`1`|
|`io_ooo_to_mem_lsqio_pendingMMIOld`|输入|`1`|
|`io_ooo_to_mem_lsqio_pendingst`|输入|`1`|
