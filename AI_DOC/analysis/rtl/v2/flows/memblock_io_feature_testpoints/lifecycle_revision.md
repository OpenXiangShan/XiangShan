# LSQ生命周期功能树修订记录

日期：2026-11-30；版本：V2。本轮仅文档和分析JSON，未改RTL/UVM/构建、五源catalog或旧2392观察记录。

## 组织变化

一级“请求接入与队列资源”改为“LSQ入队、出队与容量管理”；二级严格为入队申请与分配管理、容量与资源状态管理、正常退出与条目释放管理、取消与条目回收管理。模块和IO边界只作观察位置，不作同级功能。

JSON新增functional_testpoints作为正式树，保留testpoints作为旧观察追溯。每功能以source_ids保存旧来源、new_observation_ids保存新增来源、observation_ids保存两者并集；同时具有observations、primary_observation_id、observation_relation和coverage_requirement。原条件及逐实例完整表达式逐字段保留到observations；多个边界不OR，分别采集后完整计分。其他一级暂保持1:1，不声称全树已去重。

## 真实语义边界

- TOP_ALLOC、LSQ-01、LQ/SQ_ALLOC按队列及槽位合并；只表示申请，不能表达实际allocated建立。
- 子队列与LSQ同一empty、取消数量报告归并；LQ&&SQ同拍空另列。取消计数可能保持且没有report_valid，不称本拍发生新取消。
- SQ和LSQ同lane Sbuffer SEND/BLOCK合并；口0共享背压作为同叶补充。Sbuffer.in0裸握手因分段向量来源未强行合并。
- ROB提交、退出握手与释放数量严格分开。TOP_DEQ非零汇总与LQ1–8/SQ1–2精确数量分别保留；非零不能代替全部枚举。
- LQ_EXEC与LSQ对应load执行报告合并归读；SQ_FLUSH_REQ/WAIT/WFI迁排空休眠；向量/预取专属观察及condition集合未变。
- 新增25条并发观察：12条每队列每槽申请&&本队列非零释放；12条申请&&同LSQ边界对应redirect；1条LQ&&SQ非零释放。仅称当前事件并发，不称容量即时抵消或申请被取消。

## 统计

- `catalog_observation_count`：2392。
- `new_observation_count`：25。
- `source_capture_item_count`：4412。
- `new_capture_item_count`：25。
- `functional_testpoint_count`：2379。
- `merged_function_count`：23。
- `source_reduction_by_merging`：38。
- `lifecycle_function_count`：70。
- `lifecycle_source_observation_count`：80。
- `excluded_count`：57。
- `maximum_function_depth`：4。

## 多来源功能映射

|正式功能ID|功能叶|旧观察ID|
|---|---|---|
|FUNC_LSQ_ALLOC_LQ_0|槽位0提出LQ条目分配申请|LSQ-01_01_0_0_0、TOP_ALLOC_0_0、LQ_ALLOC_0|
|FUNC_LSQ_ALLOC_SQ_0|槽位0提出SQ条目分配申请|LSQ-01_02_0_0_0、TOP_ALLOC_0_1、SQ_ALLOC_0|
|FUNC_LSQ_ALLOC_LQ_1|槽位1提出LQ条目分配申请|LSQ-01_01_1_0_0、TOP_ALLOC_1_0、LQ_ALLOC_1|
|FUNC_LSQ_ALLOC_SQ_1|槽位1提出SQ条目分配申请|LSQ-01_02_1_0_0、TOP_ALLOC_1_1、SQ_ALLOC_1|
|FUNC_LSQ_ALLOC_LQ_2|槽位2提出LQ条目分配申请|LSQ-01_01_2_0_0、TOP_ALLOC_2_0、LQ_ALLOC_2|
|FUNC_LSQ_ALLOC_SQ_2|槽位2提出SQ条目分配申请|LSQ-01_02_2_0_0、TOP_ALLOC_2_1、SQ_ALLOC_2|
|FUNC_LSQ_ALLOC_LQ_3|槽位3提出LQ条目分配申请|LSQ-01_01_3_0_0、TOP_ALLOC_3_0、LQ_ALLOC_3|
|FUNC_LSQ_ALLOC_SQ_3|槽位3提出SQ条目分配申请|LSQ-01_02_3_0_0、TOP_ALLOC_3_1、SQ_ALLOC_3|
|FUNC_LSQ_ALLOC_LQ_4|槽位4提出LQ条目分配申请|LSQ-01_01_4_0_0、TOP_ALLOC_4_0、LQ_ALLOC_4|
|FUNC_LSQ_ALLOC_SQ_4|槽位4提出SQ条目分配申请|LSQ-01_02_4_0_0、TOP_ALLOC_4_1、SQ_ALLOC_4|
|FUNC_LSQ_ALLOC_LQ_5|槽位5提出LQ条目分配申请|LSQ-01_01_5_0_0、TOP_ALLOC_5_0、LQ_ALLOC_5|
|FUNC_LSQ_ALLOC_SQ_5|槽位5提出SQ条目分配申请|LSQ-01_02_5_0_0、TOP_ALLOC_5_1、SQ_ALLOC_5|
|FUNC_LSQ_EMPTY_LQ|LQ当前报告已空|LQ_EMPTY、LSQ-21_01_0_0_0|
|FUNC_LSQ_EMPTY_SQ|SQ当前报告已空|SQ_EMPTY、LSQ-21_02_0_0_0|
|FUNC_LSQ_EXIT_0_BLOCK|退出片段口0受到Sbuffer背压|SQ_sbuffer_BLOCK_0、LSQ-11_01_0_0_0、X_STORE_SB_BLOCK|
|FUNC_LSQ_EXIT_0_ACCEPT|退出片段口0被Sbuffer接收|SQ_sbuffer_SEND_0、LSQ-10_01_0_0_0|
|FUNC_LSQ_EXIT_1_BLOCK|退出片段口1受到Sbuffer背压|SQ_sbuffer_BLOCK_1、LSQ-11_01_1_0_0|
|FUNC_LSQ_EXIT_1_ACCEPT|退出片段口1被Sbuffer接收|SQ_sbuffer_SEND_1、LSQ-10_01_1_0_0|
|FUNC_LSQ_CANCEL_LQ|LQ报告取消回收数量非零|LQ_CANCEL、TOP_CANCEL_lq、LSQ-20_04_0_0_0|
|FUNC_LSQ_CANCEL_SQ|SQ报告取消回收数量非零|SQ_CANCEL、TOP_CANCEL_sq、LSQ-20_03_0_0_0|
|FUNC_READ_EXEC_REPORT_0|通路0发布load执行报告|LSQ-03_01_0_0_0、LQ_EXEC_0|
|FUNC_READ_EXEC_REPORT_1|通路1发布load执行报告|LSQ-03_01_1_0_0、LQ_EXEC_1|
|FUNC_READ_EXEC_REPORT_2|通路2发布load执行报告|LSQ-03_01_2_0_0、LQ_EXEC_2|

全部2392旧来源ID在functional_testpoints恰有一次主归属，57excluded原样保留；25新观察独立标记；[生命周期独立复核](review_lifecycle.md)及[向量、预取与共享边界交叉复核](review_lifecycle_special.md)均已通过，无已知未关闭项。作者核验不替代独立review；本轮未执行动态仿真或形式可达性证明。
