# 待发布 redirect 的 STA IQ 成功事实保留实现 Review

日期：2026-11-25。状态：生产静态review、软件专项、原seed原参数和五项相邻验证均通过，恢复脚本另行复审。
基线：681b91cf8e。范围：022回归首错的测试框架最小修复。

## 1. 术语与抽象功能说明

| 英文术语 | 当前含义 | 代码落点 | 示例 |
|---|---|---|---|
| batch | 同物理采样周期的语义事件集合 | process_monitor_event_batch | 同拍出现IQ成功与更老违例 |
| IQ hit | 当前地址发射获得成功反馈的事实 | sta_issue_feedback_success | 事实位为1仍不能提交 |
| real WB | 地址或数据真实写回 | real_wb_valid | 正常Store仍等待STA/STD |
| redirect | 后端冲刷请求 | selected_redirect / active_redirect | 待运输的请求尚未active |
| issue epoch / replay seq | 当前发射编号和重发代次 | issue_epoch/replay_seq | 旧成功不能给新发射置位 |
| owner | 唯一恢复状态持有者 | request_redirect_flush | 仍在共同发布阶段创建 |
| compatible mode | IQ成功可作为完成的旧兼容模式 | STA_REAL_WB_PASS_EN=0 | 本修复不得调用兼容完成 |
| catcher | 局部软件负向测试的报告捕获器 | memblock_backend_iq_order_expected_catcher | 仅一次无IQ WB调用期间捕获精确顺序fatal |
| stale | 与当前发射身份不符的旧反馈 | issue_epoch/replay_seq | 旧issue成功不能给当前实例置位 |
| flush cleanup | 冲刷时撤销旧dispatch结果 | clear_uid_dispatch_result | IQ事实清零，不能被新发射沿用 |
| shadow / admission | 软件LSQ资源模型及请求准入标记，不是DUT响应 | lsq_ctrl / admit_lsq_and_route_issue | 两条人工程序占用软件位置后才标记发射 |

## 2. 修改前、修改后与正确性

修改前同批redirect直接丢弃被覆盖的IQ反馈，后端运输延迟期间后到WB仍进入严格顺序检查，误报STA_ORDER。真实DUT当前issue的IQ成功在385660.1ns采样，WB在385670.1ns采样，主service385672.1ns报错；具体内部逐级流水已独立复核。

修改后仅保留同批被覆盖的当前STA纯IQ成功事实，仍丢弃该事件的完成和重发动作。真实WB及元数据检查、冲刷范围、active过滤和共同帧发布保持原流程。成功位唯一生产读取者是STA_ORDER；提交条件不读取它，因此不会提前形成正常提交、异常完成或改变真实激励。

## 3. 生产函数修改

抽象功能描述：`dispatch_monitor_batch_handler::process_monitor_event_batch()`在唯一monitor service中仲裁同拍事件；本次在既有覆盖分支内保存真实成功事实，为运输等待期间后到WB保留顺序证据，不拥有恢复状态或driver。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq_help/dispatch_monitor_batch_handler.sv`，同批 `event_covered_by_redirect` 分支。以下为新增连续源码，原日志与continue紧随其后。

```systemverilog
                    // 中文注释：待发布redirect不能抹掉已发生的当前STA IQ成功事实。
                    // 仅保存供后到真实WB检查顺序的标记；仍执行下面的drop，
                    // 不进入兼容完成/replay入口，不提前建立redirect owner。
                    if (normalized_events[idx].source == MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK &&
                        normalized_events[idx].target == MEMBLOCK_ISSUE_TARGET_STA &&
                        normalized_events[idx].iq_feedback_valid &&
                        normalized_events[idx].iq_feedback_hit &&
                        !normalized_events[idx].iq_feedback_failed &&
                        !event_is_replay(normalized_events[idx]) &&
                        !event_has_fault(normalized_events[idx]) &&
                        !normalized_events[idx].real_wb_valid &&
                        writeback_handler.target_real_wb_pass_enabled(MEMBLOCK_ISSUE_TARGET_STA)) begin
                        void'(data.mark_issue_feedback_success(
                            normalized_events[idx].uid, MEMBLOCK_ISSUE_TARGET_STA,
                            normalized_events[idx].issue_epoch,
                            normalized_events[idx].replay_seq, normalized_events[idx].cycle));
                    end
```

中文伪代码：该分支负责让真实IQ事实和丢弃完成动作保持独立。先要求事件来源和目标均为STA反馈，IQ有效且成功，没有失败、replay、fault或真实WB，并确认真实STA写回模式开启。满足时把事件冻结的UID、issue、replay和采样时刻交给既有记录函数；任何返回值都继续原日志和丢弃，不进入完整反馈handler。记录函数检查当前active、killed、fault、terminal、dispatched及issue/replay，只成功设置IQ事实与诊断时刻；adapter仍先完成ROB/SQ和当前动态身份归属。其他事件完全沿原路径。

调用关系：真实monitor adapter归属并聚合事件 → batch选择redirect和覆盖范围 → 公共mark_issue_feedback_success保存事实 → 后到WB仍由原handle_real_writeback_event和mark_target_normal_pass处理。replay/flush/reset由原清理入口撤销事实；未新增状态、队列、扫描或参数，高频开销仅为现有事件上的常数判断。

## 4. 软件专项修改

修改前原body直接进入既有后端帧检查，未单独覆盖同批redirect丢弃IQ事实的边界。修改后在一次body入口增加有限15场景和两条补充生命周期检查；人工事件只在soft sequence内使用。没有扩展生产路径参数或实际激励。

### 4.1 局部顺序错误捕获器

抽象功能描述：catch()由UVM报告回调使用，仅为一次人工无IQ写回提供负向测试结果；只有精确顺序fatal被计数和捕获，其他报告保留原传播。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_backend_cycle_sequence.sv`，第6行起。本连续源码支撑本小节职责和状态边界。

```systemverilog
class memblock_backend_iq_order_expected_catcher extends uvm_report_catcher;
    int unsigned caught_count;
    virtual function action_e catch();
        if (get_severity() == UVM_FATAL && get_id() == "WB_STATUS_STA_ORDER") begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction
endclass
```

中文伪代码：本段承担负向自测的结果采集。收到报告后先同时比较级别为UVM_FATAL、ID为WB_STATUS_STA_ORDER；匹配时把局部caught_count加一并返回CAUGHT，阻止这一条预期报告终止软件自测。其他级别或ID返回THROW，仍交原报告链处理。子调用get_severity/get_id只读当前报告，不修改生产状态；该catcher不会常驻真实DUT流程。

### 4.2 测试夹具与十五组输入构造

抽象功能描述：check_covered_iq_fact()在原软件后端自测入口初始化完成后运行，用独立的两条人工主表及事件调用生产batch处理器，验证IQ事实与完成资格的边界；不驱动真实DUT。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_backend_cycle_sequence.sv`，第23行起。本连续源码支撑本小节职责和状态边界。

```systemverilog
    task check_covered_iq_fact();
        dispatch_monitor_batch_handler batch;
        writeback_status_handler writer;
        memblock_backend_iq_order_expected_catcher catcher;
        memblock_issue_q_item_t fired[$];
        memblock_wb_event_t events[$];
        memblock_wb_event_t iq, redirect_event, wb;
        status_transaction status;
        bit saved_real_wb;
        int unsigned pending_count;
        batch = new("covered_iq_batch");
        writer = new("covered_iq_writer");
        batch.bind_writeback_handler(writer);
        saved_real_wb = seq_csr_common::sta_real_wb_pass_en;
        for (int scenario=0; scenario<15; scenario++) begin
            seq_csr_common::sta_real_wb_pass_en = scenario != 9;
            data.reset_all_tables(2);
            lsq_ctrl.reset();
            commit_handler.reset_lsqcommit_runtime_state();
            build_directed_main_table();
            admit_lsq_and_route_issue();
            fire_all_issue_items(fired);
            status = data.get_status(1);
            iq = data.make_empty_wb_event();
            iq.valid = 1; iq.has_uid = 1; iq.uid = 1;
            iq.has_rob = 1; iq.rob_key = status.get_rob_key();
            iq.source = MEMBLOCK_WB_EVENT_SOURCE_STA_FEEDBACK;
            iq.target = MEMBLOCK_ISSUE_TARGET_STA;
            iq.has_issue_epoch = 1; iq.issue_epoch = status.sta_issue_epoch;
            iq.has_replay_seq = 1; iq.replay_seq = status.replay_seq;
            iq.iq_feedback_valid = 1; iq.iq_feedback_hit = 1;
            redirect_event = data.make_empty_wb_event();
            redirect_event.valid = 1; redirect_event.has_uid = 1; redirect_event.uid = 0;
            redirect_event.has_rob = 1; redirect_event.rob_key = data.get_status(0).get_rob_key();
            redirect_event.source = MEMBLOCK_WB_EVENT_SOURCE_MEMORY_VIOLATION;
            redirect_event.redirect_valid = 1; redirect_event.redirect.valid = 1;
            redirect_event.redirect.rob_key = redirect_event.rob_key;
            redirect_event.redirect.flush_itself = 1; redirect_event.redirect.level = 1;
```

中文伪代码：本段承担每组软件事件的独立输入构造。先创建局部batch、writer及事件容器，把writer绑定到batch，并保存原真实WB模式配置。有限循环只执行15组；除第9组外启用真实WB模式。每组依次清空公共人工主表、LSQ控制器及commit运行态，再建立两条定向主表、分配并路由、记录其发射事实。从UID1的当前状态提取ROB、STA issue epoch和replay代次，构造有效STA纯IQ成功反馈；再从更老UID0提取ROB，构造flush_itself有效的访存违例redirect。reset_all_tables负责移除前一场景状态；build/admit/fire等继承helper只生成软件资源及已发射身份，make_empty_wb_event提供清零事件，get_status/get_rob_key读取当前人工身份，均不产生真实DUT证据。

### 4.3 反例变形与统一不提前完成检查

抽象功能描述：本分支在每组基准事件上只改变待测边界条件，再通过原batch处理入口检查：仅当前合法纯成功反馈可以保留IQ事实，所有组都不能凭它完成或提交。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_backend_cycle_sequence.sv`，第61行起。本连续源码支撑本小节职责和状态边界。

```systemverilog
            case (scenario)
                1: iq.issue_epoch++;
                2: iq.replay_seq++;
                3: begin iq.iq_feedback_hit=0; iq.iq_feedback_failed=1; end
                4: iq.replay_valid=1;
                5: iq.has_exception=1;
                6: iq.real_wb_valid=1;
                7: iq.source=MEMBLOCK_WB_EVENT_SOURCE_STD_FEEDBACK;
                8: iq.target=MEMBLOCK_ISSUE_TARGET_LOAD;
                10: data.active_redirect=redirect_event.redirect;
                11: status.active=0;
                12: status.issue_killed=1;
                13: status.fault=1;
                14: status.terminal_done=1;
            endcase
            events.delete(); events.push_back(redirect_event); events.push_back(iq);
            batch.process_monitor_event_batch(events);
            if (status.sta_issue_feedback_success != (scenario==0) ||
                status.sta_writeback || status.sta_pass || status.writeback ||
                status.pass || status.rob_commit || status.replay_pending)
                `uvm_fatal("BACKEND_IQ_FACT", $sformatf("covered IQ fact scenario=%0d changed completion or identity",scenario))
```

中文伪代码：本段承担15组输入差异与共同结果断言。按scenario依次制造旧issue、旧replay、IQ miss并failed、replay事件、fault事件、混入realWB、非STA来源、非STA目标；第9组由上段切到兼容模式，第10组提前设置active redirect，第11至14组分别使人工状态inactive、killed、fault、terminal。每组清空事件列表，再按更老redirect和IQ反馈顺序入队，交process_monitor_event_batch执行真实生产仲裁。结果要求IQ成功位仅第0组为1；所有组的STA写回、STA通过、整体写回、整体通过、ROB提交、replay_pending都必须仍为0，否则精确BACKEND_IQ_FACT fatal终止。batch子调用执行生产的归一化、redirect选择、过滤和既有handler；人工状态变形只存在软件测试中，不改变生产过滤规则。

### 4.4 active过滤、重复事实、后到写回与flush清理

抽象功能描述：这两条场景后续分支分别验证active冲刷继续过滤WB，以及pending期间已保存的当前IQ事实可供后到真实WB沿原handler完成，且flush清理撤销事实。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_backend_cycle_sequence.sv`，第82行起。本连续源码支撑本小节职责和状态边界。

```systemverilog
            if (scenario==10) begin
                foreach (fired[idx]) if (fired[idx].target==MEMBLOCK_ISSUE_TARGET_STA) wb=make_pass_wb_event(fired[idx]);
                events.delete(); events.push_back(wb);
                batch.process_monitor_event_batch(events);
                if (status.sta_writeback || status.sta_pass)
                    `uvm_fatal("BACKEND_IQ_FACT", "active redirect allowed covered WB")
            end
            if (scenario==0) begin
                // 同一事实重复记录幂等；pending意图尚未active，后批WB仍走原handler。
                pending_count=data.exception_event_q.size();
                events.delete(); events.push_back(iq);
                batch.process_monitor_event_batch(events);
                if (data.exception_event_q.size()!=pending_count)
                    `uvm_fatal("BACKEND_IQ_FACT", "IQ success created recovery work")
                foreach (fired[idx]) if (fired[idx].target==MEMBLOCK_ISSUE_TARGET_STA) wb=make_pass_wb_event(fired[idx]);
                events.delete(); events.push_back(wb);
                batch.process_monitor_event_batch(events);
                if (!status.sta_writeback || !status.sta_pass || status.rob_commit)
                    `uvm_fatal("BACKEND_IQ_FACT", "current WB did not use original completion path")
                void'(data.clear_uid_dispatch_result(1));
                if (status.sta_issue_feedback_success)
                    `uvm_fatal("BACKEND_IQ_FACT", "flush result cleanup retained IQ fact")
            end
        end
```

中文伪代码：本段承担第10和第0组的阶段性检查。第10组从已发射STA构造人工正常WB，单独送入batch，再要求STA writeback/pass仍为0，证明active过滤不因修复失效。第0组先保存异常工作队列长度，重送同一IQ事件，要求长度不变，证明重复事实不会新增恢复工作。再从已发射STA身份构造人工WB送入batch，要求STA writeback/pass变为1而ROB commit仍为0，证明仍走原真实写回完成入口。随后调用clear_uid_dispatch_result清除UID1的dispatch结果，要求IQ事实位归零。make_pass_wb_event复用发射身份生成软件事件，process_monitor_event_batch仍执行生产检查；clear_uid_dispatch_result复用既有flush结果清理，不新增状态或owner。

### 4.5 缺失IQ的严格负向检查

抽象功能描述：本段使用局部catcher验证原STA_ORDER检查仍然存在：没有任何IQ成功事实的人工正常写回必须触发且仅触发一次原fatal。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_backend_cycle_sequence.sv`，第106行起。本连续源码支撑本小节职责和状态边界。

```systemverilog
        // 无IQ的正常WB必须仍命中原fatal；捕获范围只包围这一次人工调用。
        data.reset_all_tables(2); lsq_ctrl.reset(); commit_handler.reset_lsqcommit_runtime_state();
        build_directed_main_table(); admit_lsq_and_route_issue(); fire_all_issue_items(fired);
        seq_csr_common::sta_real_wb_pass_en=1;
        foreach (fired[idx]) if (fired[idx].target==MEMBLOCK_ISSUE_TARGET_STA) wb=make_pass_wb_event(fired[idx]);
        catcher=new();
        uvm_report_cb::add(null,catcher);
        void'(writer.handle_real_writeback_event(wb));
        uvm_report_cb::delete(null,catcher);
        if (catcher.caught_count!=1)
            `uvm_fatal("BACKEND_IQ_FACT", "missing IQ no longer triggers strict STA_ORDER")
```

中文伪代码：本段承担不能放宽顺序检查的负向证据。先重建两条人工主表及发射身份，启用真实WB模式，从STA发射项构造正常WB但不注入IQ成功。创建catcher并仅在本次调用前注册；直接调用writer.handle_real_writeback_event触发原严格顺序检查，随后立即移除回调。若捕获数不是1则BACKEND_IQ_FACT fatal，防止未来检查删除或重复触发被误认为成功。注册/删除的子调用只控制这一小段报告捕获范围；真实写回handler沿生产路径读取当前身份及IQ事实，不会因测试代码降低检查。

### 4.6 replay清理、状态恢复与通过标记

抽象功能描述：本段验证已有replay清理撤销IQ事实，并在结束时恢复人工状态和原配置，避免新增自测污染后续原有软件检查。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_backend_cycle_sequence.sv`，第117行起。本连续源码支撑本小节职责和状态边界。

```systemverilog
        // 原replay清理必须撤销成功事实，防止下次发射沿用旧IQ。
        status=data.get_status(1);
        void'(data.mark_issue_feedback_success(1,MEMBLOCK_ISSUE_TARGET_STA,
            status.sta_issue_epoch,status.replay_seq,$time));
        void'(data.mark_replay_pending(1,MEMBLOCK_ISSUE_TARGET_STA,
            status.sta_issue_epoch,status.replay_seq,$time));
        if (status.sta_issue_feedback_success || !status.replay_pending)
            `uvm_fatal("BACKEND_IQ_FACT", "replay cleanup retained IQ fact")
        data.reset_all_tables(2); lsq_ctrl.reset(); commit_handler.reset_lsqcommit_runtime_state();
        seq_csr_common::sta_real_wb_pass_en=saved_real_wb;
        `uvm_info("BACKEND_IQ_FACT", "covered IQ fact 15 boundaries and strict missing-IQ negative PASS", UVM_LOW)
    endtask
```

中文伪代码：本段承担replay生命周期与测试收尾。读取当前UID1状态，用当前issue/replay身份调用mark_issue_feedback_success置入合法事实，再调用mark_replay_pending模拟同一STA需要重发；随后要求IQ事实为0且replay_pending为1，否则fatal。最后清空人工主表、LSQ和commit运行态，把真实WB模式恢复到进入task前值，打印15边界与缺IQ负向PASS。mark_issue_feedback_success只记录当前合法成功事实；mark_replay_pending按既有规则清理旧完成/事实并建立重发状态；各reset只处理软件夹具，不伪造真实DUT反馈。

### 4.7 原body中的一次性调用

抽象功能描述：body()仍是原后端软件检查总入口；新增task只在运行辅助对象准备完、原主表构造前调用一次，结束后继续原测试主体。

源码位置：`mem_ut/ver/ut/memblock/seq/base_seq/soft_test/soft_test_memblock_backend_cycle_sequence.sv`，第137行起。本连续源码支撑本小节职责和状态边界。

```systemverilog
        ensure_dispatch_runtime_helpers();
        bind_soft_commit_observer();
        scheduler = memblock_backend_cycle_scheduler::get();
        commit_handler = lsq_commit_handler::get();
        commit_handler.bind_lsq_ctrl(lsq_ctrl);
        commit_handler.reset_lsqcommit_runtime_state();
        lsq_ctrl.reset();
        check_covered_iq_fact();
        build_directed_main_table();
        admit_lsq_and_route_issue();
        fire_all_issue_items(fired_items);
```

中文伪代码：本段承担新增软件检查与原测试衔接。先准备dispatch辅助对象并绑定软件commit观察器，取得公共scheduler与commit handler，把LSQ控制器绑定后清空运行态。随后只调用一次check_covered_iq_fact完成本章局部检查，再按原顺序构造主表、admit并路由、发射原检查项。ensure/bind/get/reset这些已有helper仅建立软件测试依赖及干净状态；新task结束已恢复原模式和状态，不改变之后正常帧、rollback帧或fault帧的原检查流程。

软件专项已由 `failure022_soft_retest2` 的 seed6112522 严格通过；15组输入差异分别登记CSV，缺IQ严格负向和replay清理各独立一行，共17行。上述源码片段覆盖全部新增catcher/task/body调用，task长函数按连续逻辑块展开，未省略新增关键分支。

## 5. 对应方案与同步

对应已归档后端方案 `AI_DOC/plan/test_framework/plan/do/memblock_v2_backend_cycle_frame_formal_plan_20261117.md`，本次作为独立回归缺陷修复补充，不提前激活owner。精确方案B的独立评审见 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure022_fix_plan_review.md`，PLAN_REVIEW_PASS。

### 实现与 Plan 不一致项

原plan的同拍redirect-first规则未区分IQ事实与完成动作，本次确认新缺陷后补充“仅保存纯成功事实，仍丢弃动作”的例外，已同步归档plan和writeback flow。共同运输和恢复合同没有变化。

### Plan 未说明但 Coding 落实的细节

局部soft catcher是保留严格检查的负向证据，仅在单次人工调用范围捕获精确ID；不影响真实DUT flow。有限15场景的用例CSV逐项列出，专项不重复记为原正式20800名额。

## 6. 验证与未覆盖边界

独立实现review已静态通过，报告见 `/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure022_implementation_independent_review.md`。软件专项 `failure022_soft_retest2`、seed6112522：PASS1/1、EXIT_CONFIRMED、rc0、UVM错误0、unknown0、simv_changed0、record_infra_failure0；日志包含 `BACKEND_IQ_FACT` 15边界与严格缺IQ负向PASS。原seed878948380当前 `failure022_original_retest1` 尚在运行，不宣称PASS；后端/CBO/异常/违例邻项待完成。原seed可复用刚fresh compile的软件专项同mode产物，但必须核对两次simv摘要与源码一致，不能省略编译证据。第一轮编译尝试在修正soft重复调用前主动TERM，未运行seed、unknown0，保留failure022_soft_retest1；第二轮重新编译使用failure022_soft_retest2，不复用中途产物。

## 7. 非本次修改的逻辑分析

工作区三份历史未跟踪公共翻译保护/lookup方案不是本修复实现，不暂存、不归档。真实CSV的022状态来自当前回归收敛记录，属于回归记录同步；W48新增本Bug。权威RTL不修改，主仓不修改。

## 8. 最终验证补充

独立动态结论DYNAMIC_REVIEW_PASS、COMPILE_CHAIN_REVIEW_PASS，报告`/nfs/home/lixiangrui/.tmp/public_translation_plan_20261124/failure022_dynamic_final_review.md`。软件seed6112522 fresh compile通过；同mode原seed878948380复用新产物，原cfg/plusargs/timeout保持，UID0至9999各一次最终比较及静默排空全部通过，controller0/UVM0/unknown0。相邻077、007、006、012、005均严格PASS。

覆盖以真实日志为准：原seed实际PF8502、AF494、正常1004；007只为cbo_fault配置通过，没有实际fault；005检查定向flushAfter/cancel恢复。不得把配置名或软件构造当成真实DUT事件证据。编译链由运行中700文件冻结摘要、mtime/size、真实解析路径、共享产物fingerprint和串行协议共同审计；没有编译前源码hash或每job产物hash，独立review明确该证据边界。原seed及五邻项compile0是复用同一fresh compile产物，不误写为每个命令compile1。正式回归尚未完成，当前1481/20800，021阻塞100。
