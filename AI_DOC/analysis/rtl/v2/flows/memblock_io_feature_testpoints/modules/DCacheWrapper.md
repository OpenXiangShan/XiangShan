# DCacheWrapper IO层面功能特性

版本：V2；日期：2026-11-29；本次静态核验工作树HEAD为 `15101253e2874df71a3e8590d930a901d778a4d4`，不将其冒充为RTL生成时提交。

## 职责与分析边界

作为MemBlock数据Cache的一级边界，接收多路load、store与原子请求，连接一致性总线，发布重试、转发、释放和错误报告。

- Scala主要来源：`src/main/scala/xiangshan/cache/dcache/DCacheWrapper.scala:1782`。
- Verilog准则：`build/rtl/DCacheWrapper.sv`；SHA-256：`3e2c941d61bc136078644b98198671e0098d2f1edf2c3a588da1ea16eaca0e8e`。
- 实际实例：`MemBlock.inner_dcache`。
- 端口与父级接线：`../rtl_inventory.json`、`../rtl_bindings.json`。

## 条件与采样约定

所有正式条件仅组合本模块当前IO，在MemBlock时钟沿观察更新前端口，仅在顶层MemBlock reset及当前观察模块自身reset均为0时采集，并排除未知值。`valid && ready`只在真实ready存在时表示接收，无ready通道只以valid表示出现。各行是独立场景，属于同一功能的一组属性可共享仓，但不同lane或合法编码均已展开成独立条目。数据正确、顺序正确和异常优先级属于预期检查，不作为条件命中门控。

转发响应等跨拍、无响应有效位的场景不使用历史状态或内部寄存器补充条件，也不将本拍请求配旧响应。不能由当前IO组合证明的原拆分已收紧为查询输入或有明确valid的后级报告。

## 按接口功能分组的特性与完整条件

### 入口、结果与属性分类

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|DCACHEWRAPPER_01_L0|读取请求接收|`io_lsu_load_0_req_valid && io_lsu_load_0_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|一次 load 请求已进入缓存接口。|
|DCACHEWRAPPER_01_L1|读取请求接收|`io_lsu_load_1_req_valid && io_lsu_load_1_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|一次 load 请求已进入缓存接口。|
|DCACHEWRAPPER_01_L2|读取请求接收|`io_lsu_load_2_req_valid && io_lsu_load_2_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|一次 load 请求已进入缓存接口。|
|DCACHEWRAPPER_02_L0|读取入口背压|`io_lsu_load_0_req_valid && !io_lsu_load_0_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存暂时不能接收当前 load。|
|DCACHEWRAPPER_02_L1|读取入口背压|`io_lsu_load_1_req_valid && !io_lsu_load_1_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存暂时不能接收当前 load。|
|DCACHEWRAPPER_02_L2|读取入口背压|`io_lsu_load_2_req_valid && !io_lsu_load_2_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存暂时不能接收当前 load。|
|DCACHEWRAPPER_03_L0|读取响应未报告缓存行缺失|`io_lsu_load_0_resp_valid && !io_lsu_load_0_resp_bits_miss`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|resp.valid有效且miss=0，只表示当前响应没有报告缓存行缺失；仍可能同时有bank冲突或其他重试要求，不能单凭该条件判定load成功完成。|
|DCACHEWRAPPER_04_L0|读取缺失返回|`io_lsu_load_0_resp_valid && io_lsu_load_0_resp_bits_miss`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|load 响应报告本次请求缺失。|
|DCACHEWRAPPER_05_L0|读取 bank 冲突报告|`io_lsu_load_0_resp_valid && io_lsu_load_0_s2_bank_conflict`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|对外报告本拍对应流水级发生 bank 冲突。|
|DCACHEWRAPPER_06_L0|Cache报告缺失或权限升级路径需要重试|`io_lsu_load_0_resp_valid && io_lsu_load_0_s2_mq_nack`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|s2_mq_nack还可由取消、写回冲突或B转T权限升级占位失败产生，不能只称miss队列拒绝。LoadPipe.scala:530。|
|DCACHEWRAPPER_07_L0|读取流水级取消|`io_lsu_load_0_s1_kill \|\| io_lsu_load_0_s1_kill_data_read \|\| io_lsu_load_0_s2_kill`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|load 上游要求取消缓存访问或数据读。|
|DCACHEWRAPPER_07_L1|读取流水级取消|`io_lsu_load_1_s1_kill \|\| io_lsu_load_1_s1_kill_data_read \|\| io_lsu_load_1_s2_kill`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|load 上游要求取消缓存访问或数据读。|
|DCACHEWRAPPER_07_L2|读取流水级取消|`io_lsu_load_2_s1_kill \|\| io_lsu_load_2_s1_kill_data_read \|\| io_lsu_load_2_s2_kill`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|load 上游要求取消缓存访问或数据读。|
|DCACHEWRAPPER_08_L0|128 位访问|`io_lsu_load_0_req_valid && io_lsu_load_0_req_ready && io_lsu_load_0_is128Req`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|load 发出 128 位访问请求。|
|DCACHEWRAPPER_08_L1|128 位访问|`io_lsu_load_1_req_valid && io_lsu_load_1_req_ready && io_lsu_load_1_is128Req`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|load 发出 128 位访问请求。|
|DCACHEWRAPPER_08_L2|128 位访问|`io_lsu_load_2_req_valid && io_lsu_load_2_req_ready && io_lsu_load_2_is128Req`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|load 发出 128 位访问请求。|
|DCACHEWRAPPER_09|存储请求接收|`io_lsu_store_req_valid && io_lsu_store_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|带地址、数据、字节 mask 和 ID 的存储请求被接收。|
|DCACHEWRAPPER_10|存储命中完成事件|`io_lsu_store_main_pipe_hit_resp_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存报告某存储 ID 在主流水中命中完成。|
|DCACHEWRAPPER_12|原子请求接收|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|原子接口接收一笔操作；按 cmd 分类覆盖。|
|DCACHEWRAPPER_22|缓存行释放通知|`io_lsu_release_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|对外发布已释放缓存行地址。|
|DCACHEWRAPPER_23|总线错误报告|`io_error_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存向 MemBlock 发布有效错误地址。|
|DCACHEWRAPPER_25_L0|load 延迟错误输入/报告位出现|`io_lsu_load_0_resp_bits_tl_error_delayed_tl_denied \|\| io_lsu_load_0_resp_bits_tl_error_delayed_tl_corrupt`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只统计接口 delayed error 置位，不把它与本拍 resp.valid 视为同一次响应。|
|DCACHEWRAPPER_25_L1|load 延迟错误输入/报告位出现|`io_lsu_load_1_resp_bits_tl_error_delayed_tl_denied \|\| io_lsu_load_1_resp_bits_tl_error_delayed_tl_corrupt`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只统计接口 delayed error 置位，不把它与本拍 resp.valid 视为同一次响应。|
|DCACHEWRAPPER_25_L2|load 延迟错误输入/报告位出现|`io_lsu_load_2_resp_bits_tl_error_delayed_tl_denied \|\| io_lsu_load_2_resp_bits_tl_error_delayed_tl_corrupt`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|只统计接口 delayed error 置位，不把它与本拍 resp.valid 视为同一次响应。|
|DCACHEWRAPPER_CACHECMD_4|原子接口接收原子交换命令（4）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 4`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_6|原子接口接收保留读LR命令（6）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 6`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_7|原子接口接收条件写SC命令（7）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 7`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_8|原子接口接收原子加命令（8）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 8`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_9|原子接口接收原子异或命令（9）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 9`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_10|原子接口接收原子或命令（10）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 10`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_11|原子接口接收原子与命令（11）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 11`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_12|原子接口接收有符号原子取最小命令（12）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 12`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_13|原子接口接收有符号原子取最大命令（13）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 13`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_14|原子接口接收无符号原子取最小命令（14）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 14`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_15|原子接口接收无符号原子取最大命令（15）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 15`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_24|原子接口接收128位原子比较交换命令（24）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 24`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_26|原子接口接收32位原子比较交换命令（26）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 26`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|
|DCACHEWRAPPER_CACHECMD_27|原子接口接收64位原子比较交换命令（27）|`io_lsu_atomics_req_valid && io_lsu_atomics_req_ready && io_lsu_atomics_req_bits_cmd == 27`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|cmd编码：src/main/scala/xiangshan/cache/CacheConstants.scala:27–57。|

### 重放与提示

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|DCACHEWRAPPER_11|存储重试事件|`io_lsu_store_replay_resp_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存要求某存储 ID 重试。|
|DCACHEWRAPPER_13|原子重试响应|`io_lsu_atomics_resp_valid && io_lsu_atomics_resp_bits_replay`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|原子响应明确要求 replay。|

### 非缓存与缓存维护

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|DCACHEWRAPPER_14|缓存维护请求接收|`io_cmoOpReq_valid && io_cmoOpReq_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存维护命令及地址被接收；按 opcode 分类。|
|DCACHEWRAPPER_15|缓存维护错误返回|`io_cmoOpResp_valid && io_cmoOpResp_ready && (io_cmoOpResp_bits_denied \|\| io_cmoOpResp_bits_corrupt)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|维护响应到达且带 denied 或 corrupt。|
|DCACHEWRAPPER_28|Cache 控制访问输入|`auto_uncache_in_a_valid && auto_uncache_in_a_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|DCache 控制地址空间的 A 通道访问完成握手。|
|DCACHEWRAPPER_CMO_0|缓存维护请求被接收：清洁，仅回写脏数据|`io_cmoOpReq_valid && io_cmoOpReq_ready && io_cmoOpReq_bits_opcode == 0`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|
|DCACHEWRAPPER_CMO_1|缓存维护请求被接收：刷新，回写并失效|`io_cmoOpReq_valid && io_cmoOpReq_ready && io_cmoOpReq_bits_opcode == 1`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|
|DCACHEWRAPPER_CMO_2|缓存维护请求被接收：失效，撤销缓存副本|`io_cmoOpReq_valid && io_cmoOpReq_ready && io_cmoOpReq_bits_opcode == 2`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|CLEAN=0、FLUSH=1、INVAL=2；StoreQueue.scala:844 取 fuOpType[1:0]，对应 package.scala:590–594。|

### Cache与外部总线

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|DCACHEWRAPPER_16|一致性请求发送|`auto_client_out_a_valid && auto_client_out_a_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存向下游发送 A 通道请求；按 opcode/param 分类。|
|DCACHEWRAPPER_17|一致性探测接收|`auto_client_out_b_valid && auto_client_out_b_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存接收下游 B 通道探测。|
|DCACHEWRAPPER_18|释放或探测响应发送|`auto_client_out_c_valid && auto_client_out_c_ready`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|缓存发送 C 通道数据或响应；按 opcode 分类。|
|DCACHEWRAPPER_19|下游返回错误|`auto_client_out_d_valid && auto_client_out_d_ready && (auto_client_out_d_bits_denied \|\| auto_client_out_d_bits_corrupt)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|D 通道返回的事务带总线错误。|

### 依赖、顺序与转发查询

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|DCACHEWRAPPER_20_L0|缺失数据直接前递|`io_lsu_forward_D_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|对外提供 D 通道返回数据前递。|
|DCACHEWRAPPER_20_L1|缺失数据直接前递|`io_lsu_forward_D_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|对外提供 D 通道返回数据前递。|
|DCACHEWRAPPER_20_L2|缺失数据直接前递|`io_lsu_forward_D_2_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|对外提供 D 通道返回数据前递。|
|DCACHEWRAPPER_21_L0|MSHR 查询前递命中事件|`io_lsu_forward_mshr_0_forward_result_valid && io_lsu_forward_mshr_0_forward_mshr`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|一次有效 MSHR 查询得到有效可前递结果。|
|DCACHEWRAPPER_21_L1|MSHR 查询前递命中事件|`io_lsu_forward_mshr_1_forward_result_valid && io_lsu_forward_mshr_1_forward_mshr`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|一次有效 MSHR 查询得到有效可前递结果。|
|DCACHEWRAPPER_21_L2|MSHR 查询前递命中事件|`io_lsu_forward_mshr_2_forward_result_valid && io_lsu_forward_mshr_2_forward_mshr`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|一次有效 MSHR 查询得到有效可前递结果。|
|DCACHEWRAPPER_26_L0|MSHR 前递查询输入|`io_lsu_forward_mshr_0_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|发出待缺失数据的 MSHR 前递查询。|
|DCACHEWRAPPER_26_L1|MSHR 前递查询输入|`io_lsu_forward_mshr_1_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|发出待缺失数据的 MSHR 前递查询。|
|DCACHEWRAPPER_26_L2|MSHR 前递查询输入|`io_lsu_forward_mshr_2_valid`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|发出待缺失数据的 MSHR 前递查询。|
|DCACHEWRAPPER_27_L0|MSHR 前递错误事件|`io_lsu_forward_mshr_0_forward_result_valid && (io_lsu_forward_mshr_0_denied \|\| io_lsu_forward_mshr_0_corrupt)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|已有有效 MSHR 前递结果携带 denied/corrupt。|
|DCACHEWRAPPER_27_L1|MSHR 前递错误事件|`io_lsu_forward_mshr_1_forward_result_valid && (io_lsu_forward_mshr_1_denied \|\| io_lsu_forward_mshr_1_corrupt)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|已有有效 MSHR 前递结果携带 denied/corrupt。|
|DCACHEWRAPPER_27_L2|MSHR 前递错误事件|`io_lsu_forward_mshr_2_forward_result_valid && (io_lsu_forward_mshr_2_denied \|\| io_lsu_forward_mshr_2_corrupt)`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|已有有效 MSHR 前递结果携带 denied/corrupt。|

### 提交、排出与排空

|稳定编号|通俗特性|当前IO采集条件|预期行为（独立检查）|边界说明|
|---|---|---|---|---|
|DCACHEWRAPPER_24|休眠安全确认|`io_wfi_wfiReq && io_wfi_wfiSafe`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|休眠请求与缓存安全确认同时存在。|

## 合法性、裁剪与排除项

只有load0保留resp_valid，load1/2仅在请求侧建立有效分类；其裸miss位列为excluded。delayed错误位只命名为端口错误置位，不称为本拍响应错误。

|编号|被排除的组合|不计入正向覆盖分母的原因|
|---|---|---|
|DCACHE_RESPONSE_NO_VALID_1|排除：load口1裸miss位（排除）|`io_lsu_load_1_resp_bits_miss`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|不能在当前IO中确认对应响应有效。；排除原因：生成RTL无该lane的resp_valid；不能用当前req.valid门控旧响应。真实miss类别应在LoadUnit后级有效cause报告采集。|
|DCACHE_RESPONSE_NO_VALID_2|排除：load口2裸miss位（排除）|`io_lsu_load_2_resp_bits_miss`|对应请求、响应或报告的数据、身份、地址、异常及协议正确性由独立检查确认。|不能在当前IO中确认对应响应有效。；排除原因：生成RTL无该lane的resp_valid；不能用当前req.valid门控旧响应。真实miss类别应在LoadUnit后级有效cause报告采集。|

## 编码证据与端口核对

操作编码：`src/main/scala/xiangshan/package.scala:531–644`；Cache命令编码：`src/main/scala/xiangshan/cache/CacheConstants.scala:27–57`；重放原因：`src/main/scala/xiangshan/mem/lsqueue/LoadQueueReplay.scala:37–77`；异常编码：`src/main/scala/xiangshan/package.scala:825–848`。

异常位对应：3=断点，4=load地址未对齐，5=load访问故障，6=store地址未对齐，7=store访问故障，13=load页故障，15=store页故障，19=硬件错误，21=load客户机页故障，23=store客户机页故障。分类只使用该模块实际存在的位。CBO下游命令CLEAN=0、FLUSH=1、INVAL=2，依据StoreQueue.scala:844取fuOpType低两位。

<details><summary>本表引用的真实端口、方向和位宽</summary>

|端口|方向（相对本模块）|位宽|
|---|---|---|
|`auto_client_out_a_ready`|输入|`1`|
|`auto_client_out_a_valid`|输出|`1`|
|`auto_client_out_b_ready`|输出|`1`|
|`auto_client_out_b_valid`|输入|`1`|
|`auto_client_out_c_ready`|输入|`1`|
|`auto_client_out_c_valid`|输出|`1`|
|`auto_client_out_d_bits_corrupt`|输入|`1`|
|`auto_client_out_d_bits_denied`|输入|`1`|
|`auto_client_out_d_ready`|输出|`1`|
|`auto_client_out_d_valid`|输入|`1`|
|`auto_uncache_in_a_ready`|输出|`1`|
|`auto_uncache_in_a_valid`|输入|`1`|
|`io_cmoOpReq_bits_opcode`|输入|`[2:0]`|
|`io_cmoOpReq_ready`|输出|`1`|
|`io_cmoOpReq_valid`|输入|`1`|
|`io_cmoOpResp_bits_corrupt`|输出|`1`|
|`io_cmoOpResp_bits_denied`|输出|`1`|
|`io_cmoOpResp_ready`|输入|`1`|
|`io_cmoOpResp_valid`|输出|`1`|
|`io_error_valid`|输出|`1`|
|`io_lsu_atomics_req_bits_cmd`|输入|`[4:0]`|
|`io_lsu_atomics_req_ready`|输出|`1`|
|`io_lsu_atomics_req_valid`|输入|`1`|
|`io_lsu_atomics_resp_bits_replay`|输出|`1`|
|`io_lsu_atomics_resp_valid`|输出|`1`|
|`io_lsu_forward_D_0_valid`|输出|`1`|
|`io_lsu_forward_D_1_valid`|输出|`1`|
|`io_lsu_forward_D_2_valid`|输出|`1`|
|`io_lsu_forward_mshr_0_corrupt`|输出|`1`|
|`io_lsu_forward_mshr_0_denied`|输出|`1`|
|`io_lsu_forward_mshr_0_forward_mshr`|输出|`1`|
|`io_lsu_forward_mshr_0_forward_result_valid`|输出|`1`|
|`io_lsu_forward_mshr_0_valid`|输入|`1`|
|`io_lsu_forward_mshr_1_corrupt`|输出|`1`|
|`io_lsu_forward_mshr_1_denied`|输出|`1`|
|`io_lsu_forward_mshr_1_forward_mshr`|输出|`1`|
|`io_lsu_forward_mshr_1_forward_result_valid`|输出|`1`|
|`io_lsu_forward_mshr_1_valid`|输入|`1`|
|`io_lsu_forward_mshr_2_corrupt`|输出|`1`|
|`io_lsu_forward_mshr_2_denied`|输出|`1`|
|`io_lsu_forward_mshr_2_forward_mshr`|输出|`1`|
|`io_lsu_forward_mshr_2_forward_result_valid`|输出|`1`|
|`io_lsu_forward_mshr_2_valid`|输入|`1`|
|`io_lsu_load_0_is128Req`|输入|`1`|
|`io_lsu_load_0_req_ready`|输出|`1`|
|`io_lsu_load_0_req_valid`|输入|`1`|
|`io_lsu_load_0_resp_bits_miss`|输出|`1`|
|`io_lsu_load_0_resp_bits_tl_error_delayed_tl_corrupt`|输出|`1`|
|`io_lsu_load_0_resp_bits_tl_error_delayed_tl_denied`|输出|`1`|
|`io_lsu_load_0_resp_valid`|输出|`1`|
|`io_lsu_load_0_s1_kill`|输入|`1`|
|`io_lsu_load_0_s1_kill_data_read`|输入|`1`|
|`io_lsu_load_0_s2_bank_conflict`|输出|`1`|
|`io_lsu_load_0_s2_kill`|输入|`1`|
|`io_lsu_load_0_s2_mq_nack`|输出|`1`|
|`io_lsu_load_1_is128Req`|输入|`1`|
|`io_lsu_load_1_req_ready`|输出|`1`|
|`io_lsu_load_1_req_valid`|输入|`1`|
|`io_lsu_load_1_resp_bits_miss`|输出|`1`|
|`io_lsu_load_1_resp_bits_tl_error_delayed_tl_corrupt`|输出|`1`|
|`io_lsu_load_1_resp_bits_tl_error_delayed_tl_denied`|输出|`1`|
|`io_lsu_load_1_s1_kill`|输入|`1`|
|`io_lsu_load_1_s1_kill_data_read`|输入|`1`|
|`io_lsu_load_1_s2_kill`|输入|`1`|
|`io_lsu_load_2_is128Req`|输入|`1`|
|`io_lsu_load_2_req_ready`|输出|`1`|
|`io_lsu_load_2_req_valid`|输入|`1`|
|`io_lsu_load_2_resp_bits_miss`|输出|`1`|
|`io_lsu_load_2_resp_bits_tl_error_delayed_tl_corrupt`|输出|`1`|
|`io_lsu_load_2_resp_bits_tl_error_delayed_tl_denied`|输出|`1`|
|`io_lsu_load_2_s1_kill`|输入|`1`|
|`io_lsu_load_2_s1_kill_data_read`|输入|`1`|
|`io_lsu_load_2_s2_kill`|输入|`1`|
|`io_lsu_release_valid`|输出|`1`|
|`io_lsu_store_main_pipe_hit_resp_valid`|输出|`1`|
|`io_lsu_store_replay_resp_valid`|输出|`1`|
|`io_lsu_store_req_ready`|输出|`1`|
|`io_lsu_store_req_valid`|输入|`1`|
|`io_wfi_wfiReq`|输入|`1`|
|`io_wfi_wfiSafe`|输出|`1`|

</details>

## 核验状态

已静态核对本表全部端口与当前生成RTL声明，正式条件无历史算子、内部寄存器、二级以下端口、模板索引或省略写法。所有lane与关键合法值在 `../scalar_catalog.json` 中逐条展开。本次没有仿真或覆盖模型实现；本模块独立静态review已完成，发现项与依据见 [公共队列组复查记录](../module_review_common_queues.md)。相关修正已合并到正式 `scalar_catalog.json`，并经过最终树独立复查。

## 本轮独立复查补充


`s2_mq_nack`包含缺失队列拒绝、取消、写回冲突或权限升级占位失败等原因，只按接口汇总重试报告命名。load1/2没有resp_valid的既有排除项继续保留。

## 独立复查与统一采样门控

本文件的正式条件在 `MemBlock.clock` 上升沿更新前采样；`MemBlock.reset==0` 且当前观察实例的 `reset==0`，参与表达式的端口没有 X/Z 时才记录。多实例分别采集，当前 IO 事件不解释为未记录的历史过程。

[本模块独立复查记录](../module_review_common_queues.md)。当前有效/排除条目以正式 catalog 和最终汇总为准；复查记录中的数量保留各轮核验时点。
