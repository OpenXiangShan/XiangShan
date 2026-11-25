# 定向取消场景公共 redirect 意图适配实现 Review

日期：2026-11-25。状态：源码、独立实现review及原两个seed动态验证均PASS；正式20800次回归继续恢复，尚未完成。
关联方案：`AI_DOC/plan/rm_plan/do/memblock_rm_shared_context_decoupled_formal_plan_20261124.md`归档后第13项IMPLEMENTATION_DELTA。
工作区：`/nfs/home/lixiangrui/work/memblock_ut/XiangShan_V2/.codex_memblock_rm_shared_context_20261124`，基线99774b263d。

## 1. 术语与抽象功能说明

| 英文术语 | 当前中文含义 | 代码落点 | 示例 |
|---|---|---|---|
| intent | 尚未成为DUT输入的redirect请求 | submit_redirect_intent、exception_event_q | UID0请求flushAfter |
| accepted ack | 公共控制器批准通知，不能当作真实采样 | accepted_redirect_intent_by_id | 发起线程消费自己的通知 |
| canceled ack | 原意图被仲裁取消的通知 | canceled_redirect_intent_by_id | 定向场景消费后报错 |
| backend frame | LSQ控制与redirect共同未来边沿的运输单元 | memblock_backend_cycle_scheduler | 两个worker准备好才批准 |
| victim / anchor | 被冲刷的年轻指令及用来确定范围的ROB指令 | UID1/2与UID0 | UID1 Load、UID2 Store位于UID0之后 |
| reservation / DUT_VISIBLE | 软件LSQ预占及实际采样后已对DUT可见状态 | status.lsq_reservation_state | 两笔victim均已入队但未issue |
| snapshot / sample | 真实取消数快照及公共采样编号 | cancel_snapshot_history_q | 必须等真实redirect定位目标拍 |
| worker | 向真实driver运输item的sequence | redirect/lsqcommit sequence | 后端模式只消费frame队列 |

本修改由定向场景把原冲刷请求交给公共运输；实际输入、软件取消资源应用、DUT取消数比较和RM均保持原职责。

## 2. 问题与修改边界

原seed1758590809及1546005922在固定3条场景313.300ns报LSQ_CANCEL depth15/bound14。
独立debug同点复现，主agent NPI核验243.3ns软件称已注入后，真实io_redirect_valid到结束仍为0，LQ/SQ取消数为0。
原因是定向线程直接建立record并写旧drive queue，但backend模式的唯一worker只消费公共frame。
未锚定record使快照按原合同保留，最终容量保护报错。

源码仅修改`mem_ut/ver/ut/memblock/seq/virtual_sequence/memblock_dispatch_real_cancel_reconcile_vseq.sv`。
不改RTL、RM、公共scheduler/worker、配置、队列容量及主表；既有3条主表、delay32、全部victim保护、
ROB范围检查、非零LQ/SQ对账与结束审计保留。新增局部int与有界等待不形成全表扫描或新公共状态。

## 3. 修改函数与调用关系

抽象功能描述：`memblock_dispatch_real_cancel_reconcile_vseq::drive_directed_redirect_when_ready()`在两笔victim
已获得真实LSQ位置时，提出UID0的定向flushAfter，并等待公共批准。它消费自己的通知，真实输入和结果
由公共运输、monitor及原终检证明。

功能变化：旧函数直接建立取消记录与冻结，再向旧队列写payload并立即把redirect_injected置1；新函数
只提交一次现有intent，公共服务决定批准拍，发起者收到批准并消费通知后才置标志。变量名保持以缩小改动，
其注释明确只代表批准；不能根据该标志断言实际DUT已经采样。

源码位置：上述文件，`drive_directed_redirect_when_ready()`的victim和ROB范围检查之后。
函数功能简析：输入仍是UID0 ROB及UID1/2状态；输出是一个公共意图和消费后的局部成功标志。

```systemverilog
        if (!data.submit_redirect_intent(0, redirect, intent_id)) begin
            `uvm_fatal(get_type_name(), "failed to submit directed redirect intent")
        end
        accepted_wait_cycles = 0;
        forever begin
            if (data.consume_redirect_intent_accepted(intent_id)) begin
                redirect_injected = 1'b1;
                `uvm_info(get_type_name(),
                          $sformatf("approved directed flushAfter intent=%0d at ROB=%0d/%0d after %0d wait cycles",
                                    intent_id, redirect.rob_key.flag,
                                    redirect.rob_key.value, accepted_wait_cycles),
                          UVM_LOW)
                return;
            end
            if (data.consume_redirect_intent_canceled(intent_id)) begin
                `uvm_fatal(get_type_name(), "directed redirect intent was canceled")
            end
            if (data.is_global_stop_requested()) begin
                `uvm_fatal(get_type_name(), "global stop arrived before directed redirect approval")
            end
            if (accepted_wait_cycles >= 256) begin
                `uvm_fatal(get_type_name(), "timeout waiting for directed redirect approval")
            end
            @(negedge service_vif.clk);
            accepted_wait_cycles++;
        end
```

中文伪代码第一段：该逻辑把定向请求接入真实公共后端路径，不再提前创建无人运输的取消记录。

中文伪代码第二段：只提交一次UID0请求；API拒绝则立即失败。初始化等待计数为0，每次先检查并消费
本意图批准通知；成功时置redirect_injected、打印批准日志并返回。否则检查并消费取消通知，若存在立即
失败。然后检查全局停止和256拍等待上限，任一触发都失败；没有完成时等待下一时钟下降沿，递增计数后重试。
该上限是错误诊断，正常退出始终由自身批准通知决定。并发公共service先后执行只影响下一次轮询，map通知
持续保存直到被自己消费，不依赖同一delta的短脉冲。

中文伪代码第三段：submit_redirect_intent读取UID0的ROB、动态身份及reset/control元数据，进入原反馈队列；
consume accepted/canceled只查询并删除对应ID通知，不能消费别人的请求。公共handler仲裁后reserved事件
交scheduler，双worker准备好且未来共同边沿确定后，scheduler才建立cancel record并发布批准通知。
原monitor实际输入anchor、精确sample对账和end_test_check继续证明完成，并检查全部队列清空。

| 调用对象 | 本链路职责 | 返回后的影响 |
|---|---|---|
| submit_redirect_intent | 构造合法有身份的控制请求，已有等价请求去重 | 返回非零ID后只等待，不重复提交 |
| consume_redirect_intent_accepted | 删除自己的批准通知 | 场景标记批准并返回，不遗留收尾map |
| consume_redirect_intent_canceled | 删除自己的取消通知 | 本定向场景预期不被取消，立即报错 |
| 公共handler和scheduler | 仲裁、准备双worker、批准并运输 | 决定record与实际输入时序，定向端不直接驱动 |
| service_cancel_reconcile | 按真实anchor检查软件和DUT取消数 | 非零LQ/SQ计数只能由真实匹配增加 |

## 4. 正确性与边界检查

- UID0已提交也可作为flushAfter anchor：现有API允许active或terminal，仍校验ROB；没有伪造UID或事件身份。
- 保留原victim入队/未issue条件、主表3条、payload、delay32，公共运输额外等待是否仍在窗口内由原seed和
  非零LQ/SQ检查验证；不预先放大delay或删检查。
- 批准通知必须消费，否则原全局排空会等待map；本实现恰好消费自己的通知一次。
- 不向旧队列投递，不提高14容量、不清record、不抛snapshot、不回填DUT取消数、不依赖RM进度。
- 一次事件的局部轮询是O(1)，没有新增高频全表扫描。
- reset或更老redirect若取消请求，场景明确失败，不冒充成功；真实reset后的恢复仍由公共控制负责。

## 5. 与 plan 不一致的实现

归档前plan未包含005定向旧队列适配，已在归档后IMPLEMENTATION_DELTA第13项单独标明；不能把这次
额外修复算作原方案已有代码。修改遵循独立review的最小方案，未扩展为重构公共service或新增owner。

## 6. Plan 未说明但实现补充的细节

局部等待采用场景原有256拍诊断尺度；日志明确写approved，避免把批准误说成已实际驱动。
源码redirect_injected注释同步为公共批准语义；最终真实完成证明仍是原非零取消和终检。
除此之外均与已review最小方案保持一致。

## 7. 文档、review与验证

同步归档plan的IMPLEMENTATION_DELTA、W48 Buglist、redirect_flow和virtual_sequence_unified_dispatch_flow；
package/filelist没有新增文件或class，参数入口无变化，无需修改。
独立定责及方案review报告：`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure005_classification_proposal_review.md`。
主agent NPI原值：同目录`wave005_main_extract.jsonl`。`git diff --check`通过。
原两个失败seed保持原cfg冻结副本、固定3条、timeout100000000ns、无用户plusarg，在独立mode
shared_ctx_decoupled_005_fixed重新编译验证全部PASS；结果目录同临时根`failure005_original_retest1`。
controller rc0、summary及两逐seed PASS、EXIT_CONFIRMED/UVM0/unknown0；有效plusargs及冻结cfg与原批
字节相同。两seed均3UID合法terminal、3次RM比较PASS，原非零LQ/SQ检查和end_test_check全部通过。
关闭波形的修复复测不声称直接量得新的redirect波形；真实完成证明来自保留的精确采样对账和非零检查。
独立实现review：同临时根`failure005_implementation_independent_review.md`；独立动态review：
`failure005_dynamic_independent_review.md`，reviewer均/root/decouple_commit_audit、PASS。
原600PASS加原失败2专项可计602/20800，剩余20198，不额外计算邻接专项，不以局部实现完成替代全回归完成。
相邻000后端周期自测、074 PBMT原专项、199真实Load邻接均严格PASS，199完成10000主表项。
三个结果分别为同临时根failure005_neighbor_000/074/199，各controller rc0、summary/逐seedPASS、UVM0/unknown0。
恢复控制器由另一agent准备，主agent及/root/decouple_commit_audit独立复核；子PASS产物/记录故障门禁已修正并
通过4项隔离验证。最终恢复review：同临时根failure005_resume_independent_review.md。剩余202组20198原seed
冻结为after005_resume_plan，首批fresh compile，后续复用同产物，禁止覆写旧结果。
本次目标源码只一文件，全部修改及新增连续源码块均已覆盖，git diff --check通过；没有已知局部阻塞。
