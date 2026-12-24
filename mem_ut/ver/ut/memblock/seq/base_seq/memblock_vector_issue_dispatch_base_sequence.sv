`ifndef MEMBLOCK_VECTOR_ISSUE_DISPATCH_BASE_SEQUENCE__SV
`define MEMBLOCK_VECTOR_ISSUE_DISPATCH_BASE_SEQUENCE__SV
// 抽象职责：冻结向量身份并查询公共取消判断；agent调用虚函数，不依赖seq_pkg类型。
class memblock_vector_dispatch_xaction extends vecissue_agent_agent_xaction;
    `uvm_object_utils(memblock_vector_dispatch_xaction)
    common_data_transaction data;
    memblock_vec_issue_item_t item_by_lane[2];
    memblock_rob_key_t item_rob_key_by_lane[2];
    bit [1:0] occupied;
    function new(string name="memblock_vector_dispatch_xaction");
        super.new(name); data=common_data_transaction::get();
        item_rob_key_by_lane[0]='{default:'0};
        item_rob_key_by_lane[1]='{default:'0};
        lane_forward_store_baseline[0]='{default:'0};lane_forward_store_baseline[1]='{default:'0};
        lane_forward_store_wait_holds[0]=0;lane_forward_store_wait_holds[1]=0;
    endfunction
    // 抽象职责：lane年龄结算前同时间步有界等待当前sample的capture、硬件、provider与pre-A root发布；
    // 不推进物理时间、不修改执行/响应/队列/binding/consumed状态，超时后按原结算路径继续。
    virtual task dispatch_wait_producers(input longint unsigned sample_seq);
        memblock_vector_pre_a_root_t root;
        time saved_time;
        realtime saved_realtime;
        longint unsigned saved_sample;
        if(data==null || data.vector_external_provider==null ||
           !memblock_sync_pkg::dispatch_monitor_capture_en ||
           !memblock_sync_pkg::reset_backend_done || memblock_sync_pkg::l2tlb_reset_active() ||
           data.is_global_stop_requested() || data.is_global_stop_prepare_requested() ||
           data.flush_in_progress || data.active_redirect.valid ||
           data.has_pending_redirect_drive()) return;
        saved_time=$time;saved_realtime=$realtime;
        saved_sample=memblock_sync_pkg::peek_current_dut_global_sample();
        if(saved_sample!=sample_seq)
            `uvm_fatal("VEC_PRE_A_SYNC",$sformatf("producer wait entered at sample=%0d expected=%0d",
                saved_sample,sample_seq))
        for(int unsigned delta=0;delta<32;delta++) begin
            if(memblock_sync_pkg::vector_external_capture_valid &&
               memblock_sync_pkg::vector_external_capture_sample==sample_seq &&
               memblock_sync_pkg::vector_pre_a_hardware.sample_seq==sample_seq &&
               data.vector_external_provider.published_sample()==sample_seq &&
               data.vector_external_provider.read_pre_a_root(root) &&
               root.complete && root.sample_seq==sample_seq) return;
            uvm_wait_for_nba_region();#0;
            if($time!=saved_time || $realtime!=saved_realtime ||
               memblock_sync_pkg::peek_current_dut_global_sample()!=saved_sample)
                `uvm_fatal("VEC_PRE_A_SYNC",$sformatf("producer wait crossed time/sample expected=%0d current=%0d time=%0t/%0t",
                    saved_sample,memblock_sync_pkg::peek_current_dut_global_sample(),saved_time,$time))
        end
        if($time!=saved_time || $realtime!=saved_realtime ||
           memblock_sync_pkg::peek_current_dut_global_sample()!=saved_sample)
            `uvm_fatal("VEC_PRE_A_SYNC",$sformatf("producer wait timeout crossed time/sample expected=%0d current=%0d",
                saved_sample,memblock_sync_pkg::peek_current_dut_global_sample()))
    endtask
    // 中文注释：两lane独立诊断基线，只由下方hook维护；身份失效/换代只重建，绝不清年龄。
    // event_sample只跟随最后已结算FLOW，不能每拍跟driver sample推进而漏掉晚结算。
    // 普通 global Merge 路径的只读上下文；不保存 class handle。
    typedef struct {
        bit scalar_head;
        memblock_sync_pkg::vector_lane_merge_pressure_t pressure;
        memblock_vec_issue_item_t held;
        memblock_uid_t head_uid;
        memblock_lq_key_t head_lq;
        memblock_lq_map_key_t head_key;
        memblock_rob_key_t head_rob;
        bit [6:0] head_uop_idx;
        bit [8:0] held_fuop;
    } memblock_global_merge_normal_ctx_t;
    // 向量通道逐拍核对物理标量头。连续证据和一次消费记录各自维护。
    typedef struct {
        bit valid;
        memblock_vec_issue_item_t held;
        memblock_lq_key_t head_lq;
        memblock_sync_pkg::vector_lane_merge_pressure_t pressure;
        memblock_sync_pkg::vector_scalar_cache_owner_t owner;
        int unsigned flush_epoch;
        longint unsigned reset_epoch,sample_seq;
        memblock_sync_pkg::vector_scalar_replay_observation_t trace;
    } scalar_head_miss_history_t;
    scalar_head_miss_history_t scalar_head_history[2];
    bit scalar_head_miss_used[2][string];
    extern function bit lane_scalar_head_miss_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq);
    typedef struct {
        bit valid;
        memblock_vec_issue_item_t held;
        memblock_uid_t uid;
        int unsigned epoch,completed;
        memblock_sync_pkg::vector_lane_blocker_t blocker;
        // 中文注释：当前held/blocker基线首次建立时记录；同身份逐拍不前移，不清driver年龄。
        longint unsigned established_sample,event_sample;
    } lane_progress_baseline_t;
    lane_progress_baseline_t lane_progress_baseline[2];
    // 通道和物理 source 各自记录已消费的真实外部 A 事件。重建阻塞基线不重置。
    memblock_sync_pkg::vector_external_a_t lane_external_a_seen[2][16];
    // 中文注释：每lane只保存当前全局阈值阻塞链的完成基线，不是执行或资源状态。
    // 首见/换代仅重建；失效撤valid；建立sample固定，完成事件至多领取一次。
    typedef struct {
        bit valid;
        memblock_vec_issue_item_t held;
        memblock_uid_t uid;
        int unsigned epoch,completed;
        memblock_sync_pkg::vector_lane_merge_pressure_t pressure;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
        longint unsigned established_sample,event_sample;
    } lane_global_progress_baseline_t;
    lane_global_progress_baseline_t lane_global_progress_baseline[2];
    // 有序头占用本通道 splitBuffer 时，只保存连续阻塞身份和首次观察拍。
    typedef struct {
        bit valid;
        memblock_vec_issue_item_t held;
        memblock_uid_t uid;
        int unsigned epoch;
        memblock_lq_key_t head_lq;
        memblock_sync_pkg::vector_lane_internal_merge_pressure_t pressure;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
        longint unsigned established_sample,last_sample;
    } lane_stop2_baseline_t;
    lane_stop2_baseline_t lane_stop2_baseline[2];
    extern function bit decode_ordered_stop2(input int unsigned lane,
        input longint unsigned sample_seq,output lane_stop2_baseline_t snapshot);
    extern function bit lane_stop2_internal_a_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq);
    memblock_sync_pkg::vector_forward_sq_t lane_sq_previous[2];
    bit lane_sq_reported[2];
    // 普通向量读持有 C_FF 依赖时，单独跟踪跨 16 字节的标量写提交边沿。
    memblock_sync_pkg::vector_forward_store_wait_t lane_commit_prior[2];
    lane_global_progress_baseline_t lane_commit_used[2];
    memblock_sync_pkg::vector_forward_sq_t lane_commit_target[2];
    int unsigned lane_commit_reports[2];
    extern function bit lane_forward_commit_progress(input int unsigned lane,input bit same,
        input memblock_vector_runtime rt,input longint unsigned sample_seq,
        input memblock_sync_pkg::vector_forward_store_wait_t prior);
    bit whole_two_line_wait_reported;
    // FOF 只记录相邻两拍的出队证据，不与普通头互借基线。
    lane_global_progress_baseline_t lane_fof_sq_identity[2];
    // 通道独立记录 FOF 未结请求的连续身份。握手消费位保留在原依赖表。
    lane_global_progress_baseline_t lane_fof_a_identity[2];
    memblock_sync_pkg::dispatch_raw_vec_flow_t lane_fof_a_miss[2];
    string lane_fof_a_key[2];
    extern function bit fof_single_miss(input memblock_vector_runtime rt,input int unsigned idx,
        output string miss_key);
    memblock_sync_pkg::vector_forward_sq_t lane_fof_sq_previous[2];
    extern function bit decode_fof_oldest_data(input bit use_lq_owner,
        output memblock_uid_t uid,output int unsigned idx);
    extern function bit fof_sq_single_receipt(input memblock_vector_runtime rt,input int unsigned idx,
        input memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,input longint unsigned sample_seq);
    extern function bit lane_forward_sq_progress(input int unsigned lane,input bit same,
        input memblock_vector_runtime head_rt,input memblock_sync_pkg::vector_forward_sq_t prior);
    // 共享Merge容量的同宏成员各自保留诊断基线；仅全局hook维护，首次/换代不清龄。
    // 固定2×8项；ALLOC失效撤valid，完成观测即消费，不修改执行/资源或外部WAIT状态。
    typedef struct {
        bit valid;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
        int unsigned completed;
        longint unsigned established_sample,event_sample;
    } lane_global_member_baseline_t;
    lane_global_member_baseline_t lane_global_member_baseline[2][8];
    // forward-store 有界保持基线：只保存目标阻塞链身份，不保存全局 MSHR 位图。
    typedef struct {
        bit valid;
        memblock_uid_t head_uid,held_uid;
        int unsigned head_epoch,held_epoch,head_uop_idx,held_uop_idx,held_replay_seq;
        memblock_vec_issue_kind_e held_kind;
        bit [8:0] held_fuop;
        bit [6:0] replay_slot;
        memblock_lq_key_t head_lq;
        memblock_lq_map_key_t head_key;
        memblock_rob_key_t head_rob,block_rob;
        memblock_sq_key_t block_sq,sq_deq,sq_enq,sq_data_ready;
        bit block_allocated,block_committed,block_addrvalid,block_datavalid;
        bit block_completed,block_unaligned,block_isvec,block_vec_mb_commit;
        bit block_mmio,block_nc,block_cross16,block_has_exception,block_wait_store_s2;
        bit block_st_data_ready,block_st_data_ready_reg;
        bit deq_allocated,deq_committed,deq_addrvalid,deq_datavalid,deq_completed;
        bit deq_unaligned,deq_isvec,deq_vec_mb_commit,deq_mmio,deq_nc,deq_cross16;
        bit deq_has_exception,deq_wait_store_s2,deq_st_data_ready,deq_st_data_ready_reg;
        bit sb_full,sb_all_blocked,sb_all_mshr_matched;
        bit [15:0] inflight_mshr_mask;
        bit [15:0] sb_valid_mask,sb_inflight_mask,sb_sameblock_mask;
        bit [15:0][41:0] sb_ptag;
        bit [15:0][47:0] mshr_line_addr;
        bit [15:0][63:0] mshr_generation,mshr_allocation_sample;
        bit [15:0][4:0] mshr_rank;
        int unsigned max_rank;
        bit max_rank_valid;
        longint unsigned raw_version;
        longint unsigned established_sample,last_sample;
        int unsigned no_progress_samples;
    } lane_forward_store_baseline_t;
    lane_forward_store_baseline_t lane_forward_store_baseline[2];
    int unsigned lane_forward_store_wait_holds[2];
    // 中文注释：只统计严格pressure owner宏的真实FLOW或首次MSHR接受使本lane重启无进展窗口的次数，不参与发射/响应。
    int unsigned lane_global_blocker_renewals[2];
    int unsigned lane_cross_flush_head_reports[2];
    int unsigned lane_blocker_renewals[2];
    // 仅同一次driver同步结算可消费的严格身份资格；每次progress入口先清，WAIT读取后消费。
    bit lane_blocker_qualified[2];
    longint unsigned lane_blocker_qualified_sample[2];
    // 只诊断保持次数，不计入执行/FLOW进展；不参与响应调度。
    int unsigned lane_external_wait_holds[2];
    // 新MAB资格命中次数只供低频证据输出，绝不进入进展/清龄或发射仲裁。
    int unsigned mab_wait_proofs;

    // 抽象职责：只读当前入口因果阻塞身份和adapter正式分配/完成凭据，判定一次真实进展。
    // 高频路径只有固定lane及ROB map/成员索引读取，不扫描主表，不参与发射选择或执行结算。
    virtual function bit dispatch_lane_blocker_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq);
        bit global_progress,local_progress,mshr_progress,internal_a_progress;
        bit progress;
        if(lane>=2) return 0;
        // 分别维护各项基线，最后合并本通道的进展。
        global_progress=lane_global_merge_blocker_progress(lane,pending,sample_seq);
        local_progress=lane_local_blocker_progress(lane,pending,sample_seq);
        mshr_progress=lane_local_first_mshr_progress(lane,pending,sample_seq);
        internal_a_progress=lane_local_internal_a_progress(lane,pending,sample_seq);
        progress=lane_stop2_internal_a_progress(lane,pending,sample_seq);
        if(lane_scalar_head_miss_progress(lane,pending,sample_seq)) progress=1;
        progress=progress || global_progress || local_progress || mshr_progress || internal_a_progress;
        if(!pending || progress) clear_forward_store_baseline(lane);
        return progress;
    endfunction
    extern function bit normal_global_cross_flush_flow(
        input memblock_vector_runtime rt,
        input memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,flow);
    extern function bit lane_global_merge_blocker_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq);

    extern function bit lane_global_first_mshr_progress(input int unsigned lane,
        input longint unsigned sample_seq);
    extern function bit lane_global_internal_a_progress(input int unsigned lane,
        input longint unsigned sample_seq);
    extern function bit lane_global_dependency_stage_progress(input int unsigned lane,
        input longint unsigned sample_seq,input bit internal_a_stage,input bit stop2=0,input bit external_a_stage=0,input bit fof_internal=0);


    extern function bit lane_local_request_progress(input int unsigned lane,idx,
        input longint unsigned sample_seq,input memblock_vector_runtime rt,held_rt);
    extern function bit lane_local_first_mshr_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq);
    extern function bit lane_local_internal_a_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq);
    extern function bit lane_local_dependency_stage_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq,input bit internal_a_stage);

    // 抽象职责：原本lane split blocker的完成进展核验；身份重建另记sample，不奖励进展。
    function bit lane_local_blocker_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq);
        memblock_sync_pkg::vector_lane_blocker_t blocker,previous;
        memblock_sync_pkg::vector_merge_validity_t merge;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,flow;
        memblock_vec_load_allocation_binding_t binding;
        memblock_vector_runtime rt,held_rt;
        memblock_vec_issue_item_t held;
        memblock_uid_t uid;
        memblock_rob_key_t rob;
        main_control_transaction tr;
        int unsigned idx,count;
        bit same,progress;
        if(lane>=2) return 0;
        lane_blocker_qualified[lane]=0;
        if(!pending || !occupied[lane] || item_by_lane[lane].kind!=MEMBLOCK_VEC_ISSUE_DATA ||
           !memblock_sync_pkg::vector_lane_capture_current(sample_seq)) begin
            lane_progress_baseline[lane].valid=0;return 0;
        end
        held=item_by_lane[lane];blocker=memblock_sync_pkg::vector_lane_blocker[lane];
        if(!blocker.valid || blocker.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
           blocker.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
           !data.vector_runtime_is_live(held.uid) || dispatch_lane_canceled(lane)) begin
            progress=0;
            if(!blocker.valid) progress=lane_local_handoff_progress(lane,sample_seq);
            lane_progress_baseline[lane].valid=0;return progress;
        end
        held_rt=data.vec_runtime_table[held.uid];
        if(held_rt.is_store || held.dynamic_epoch!=held_rt.dynamic_epoch ||
           held.vuopIdx>=held_rt.data_uop_num ||
           blocker.held_rob_flag!=held_rt.rob_key.flag || blocker.held_rob_value!=held_rt.rob_key.value ||
           blocker.held_uop_idx!=held.vuopIdx) begin
            lane_progress_baseline[lane].valid=0;return 0;
        end
        rob='{flag:blocker.rob_flag,value:blocker.rob_value};
        if(!data.lookup_active_uid_by_rob(rob,uid) || !data.vector_runtime_is_live(uid)) begin
            lane_progress_baseline[lane].valid=0;return 0;
        end
        rt=data.vec_runtime_table[uid];idx=blocker.uop_idx;
        if(rt.is_store || idx>=rt.data_uop_num) begin lane_progress_baseline[lane].valid=0;return 0;end
        binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
        merge=memblock_sync_pkg::vector_merge_validity[blocker.slot];
        tr=data.get_main_transaction(uid);
        if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
           !allocation.allocation || allocation.observation_version!=blocker.raw_version ||
           allocation.slot!=blocker.slot || allocation.generation!=blocker.generation ||
           allocation.allocation_sample!=blocker.allocation_sample ||
           allocation.rob_flag!=blocker.rob_flag || allocation.rob_value!=blocker.rob_value ||
           allocation.uop_idx!=idx || allocation.pdest!=blocker.pdest ||
           !merge.valid || merge.rob_flag!=blocker.rob_flag || merge.rob_value!=blocker.rob_value ||
           merge.uop_idx!=idx || merge.pdest!=blocker.pdest || merge.generation!=blocker.generation ||
           merge.allocation_sample!=blocker.allocation_sample ||
           rt.uop[idx].fire_count==0 || rt.uop[idx].last_fire_lane!=lane ||
           allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq ||
           tr.vec_table.uop[idx].pdest!=blocker.pdest || !rt.load_flow_budget_valid[idx] ||
           rt.uop[idx].written_back || rt.uop[idx].fault || rt.uop[idx].canceled) begin
            lane_progress_baseline[lane].valid=0;return 0;
        end
        lane_blocker_qualified[lane]=1;lane_blocker_qualified_sample[lane]=sample_seq;
        flow=rt.last_completed_load_flow[idx];count=rt.load_flow_completed[idx];
        previous=lane_progress_baseline[lane].blocker;
        previous.sample_seq=0;blocker.sample_seq=0;
        same=lane_progress_baseline[lane].valid &&
            data.vector_same_issue_item(lane_progress_baseline[lane].held,held) &&
            lane_progress_baseline[lane].uid==uid && lane_progress_baseline[lane].epoch==rt.dynamic_epoch &&
            previous==blocker;
        progress=same && count>lane_progress_baseline[lane].completed && !flow.allocation && !flow.external_miss &&
            flow.slot==blocker.slot && flow.generation==blocker.generation &&
            flow.allocation_sample==blocker.allocation_sample && flow.rob_flag==blocker.rob_flag &&
            flow.rob_value==blocker.rob_value && flow.uop_idx==idx && flow.pdest==blocker.pdest &&
            flow.observation_version==blocker.raw_version &&
            flow.sample_seq>lane_progress_baseline[lane].event_sample && flow.sample_seq<=sample_seq;
        if(same && lane_local_request_progress(lane,idx,sample_seq,rt,held_rt)) progress=1;
        // 不匹配来源也消耗观测增量；不能等它以后换成匹配来源再领取旧计数。
        if(!same) lane_progress_baseline[lane].established_sample=sample_seq;
        lane_progress_baseline[lane].valid=1;lane_progress_baseline[lane].held=held;
        lane_progress_baseline[lane].uid=uid;lane_progress_baseline[lane].epoch=rt.dynamic_epoch;
        lane_progress_baseline[lane].blocker=blocker;lane_progress_baseline[lane].completed=count;
        lane_progress_baseline[lane].event_sample=flow.sample_seq;
        if(progress) begin
            lane_blocker_renewals[lane]++;
            `uvm_info("VEC_LANE_PROGRESS",$sformatf("lane=%0d held_uid=%0d held_uop=%0d blocker_uid=%0d blocker_uop=%0d slot=%0d generation=%0d count=%0d flow_sample=%0d observed_sample=%0d",
                lane,held.uid,held.vuopIdx,uid,idx,blocker.slot,blocker.generation,count,flow.sample_seq,sample_seq),UVM_HIGH)
        end
        return progress;
    endfunction

    // 抽象职责：兄弟DATA已异常但当前held成员仍合法发送时，解释原local WAIT的宏级异常例外。
    // 固定一个lane/成员的只读查询，不授予外部响应资格、不清龄、不取消其它DATA。
    function bit lane_held_sibling_fault_can_wait(input int unsigned lane);
        memblock_vec_issue_item_t held;
        memblock_vector_runtime rt;
        status_transaction status;
        main_control_transaction tr;
        int unsigned idx;
        if(lane>=2 || !occupied[lane] || item_by_lane[lane].kind!=MEMBLOCK_VEC_ISSUE_DATA) return 0;
        held=item_by_lane[lane];
        if(!data.is_valid_uid(held.uid) || !data.vec_runtime_table.exists(held.uid)) return 0;
        rt=data.vec_runtime_table[held.uid];
        if(rt==null) return 0;
        idx=held.vuopIdx;
        if(idx>=rt.data_uop_num || idx>=rt.uop.size()) return 0;
        if(!data.vector_runtime_is_live(held.uid) || dispatch_lane_canceled(lane)) return 0;
        status=data.get_status(held.uid);tr=data.get_main_transaction(held.uid);
        if(rt.uid!=held.uid || held.dynamic_epoch!=rt.dynamic_epoch ||
           status.dynamic_epoch!=held.dynamic_epoch || rt.is_store || rt.is_ordered || rt.is_fof ||
           tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD || rt.fault_count==0 ||
           !status.fault || !status.exception_pending || rt.replay_pending_count!=0 ||
           status.rob_commit || status.terminal_done || status.replay_pending ||
           data.is_global_stop_prepare_requested() || data.is_global_stop_requested() ||
           data.issue_blocked_by_global_flush() || data.vector_protected_rob.num()!=0 ||
           data.vector_protected_sq.num()!=0 || data.redirect_deleted_owner_window_active) return 0;
        if(!rt.uop[idx].range_confirmed || !rt.uop[idx].initial_routed || !rt.uop[idx].issue_pending ||
           rt.uop[idx].issue_accepted || rt.uop[idx].terminal || rt.uop[idx].written_back ||
           rt.uop[idx].fault || rt.uop[idx].canceled || rt.uop[idx].replay_pending ||
           !rt.uop[idx].send_reserved || !rt.uop[idx].send_lane_valid || rt.uop[idx].send_lane!=lane ||
           rt.uop[idx].replay_seq!=held.replay_seq) return 0;
        return data.vector_can_issue(held.uid,held.dynamic_epoch,idx);
    endfunction

    // 抽象职责：证明当前同lane的ordered元素只受真实QUEUED响应阻塞，允许保持ready年龄。
    // 复用刚完成的严格身份核验，仅用每DATA索引读一个依赖；不扫描、不完成DATA或释放资源。
    extern virtual function void report_lane_timeout(input int unsigned failing_lane,
        input longint unsigned sample_seq);
    extern virtual function bit dispatch_lane_blocker_external_wait(input int unsigned lane,
        input longint unsigned sample_seq);

    // 抽象职责：只证明最老有序load当前head成员在等待精确外部响应；不依赖lane已消费资格。
    // 只读解释已释放异常前缀；只供宏WAIT，不扩展lane资格。
    extern function bit ordered_fault_prefix_head(input memblock_vector_runtime rt,
        output int unsigned head_idx);
    extern function bit ordered_oldest_external_wait_expected(
        input bit use_lq_owner=0,input bit allow_pre_a=0);
    extern function bit ordered_dependency_pre_a_wait(input memblock_vector_runtime rt,
        input int unsigned idx,input string key,input longint unsigned sample_seq);
    // 部分入队只登记本拍诊断；驱动后用完整值型快照证明，不改变原入队和发送。
    extern function bit ordered_partial_diagnostic_candidate();
    extern function bit ordered_pre_a_diagnostic_candidate();
    extern function bit ordered_partial_sample_settled(input longint unsigned sample_seq,
        output memblock_sync_pkg::dispatch_raw_cancel_snapshot_t ctrl_snapshot,
        output memblock_sync_pkg::dispatch_lsq_source_offer_t source_offer);
    extern function bit ordered_partial_oldest_external_wait_expected(input longint unsigned sample_seq,
        input memblock_sync_pkg::dispatch_raw_cancel_snapshot_t ctrl_snapshot,
        input memblock_sync_pkg::dispatch_lsq_source_offer_t source_offer);
    // 公共16项容量证人只读核验；ordered/FOF容量证明共用。
    extern function bit capacity_external_witness_ready(
        input bit [47:0] rejected_paddr,
        input longint unsigned raw_version,observation_sample,sample_seq);
    extern function bit scalar_head_capacity_external_wait(
        input memblock_global_merge_normal_ctx_t ctx,input longint unsigned sample_seq);
    // 只覆盖唯一FOF当前DATA的完整外部等待证明；merge/WB/TAIL沿原诊断。
    extern function bit fof_oldest_external_wait_expected(input bit use_lq_owner=0);
    extern function bit fof_head_pre_a_wait(input memblock_global_merge_normal_ctx_t ctx,
        input longint unsigned sample_seq);
    // 只覆盖唯一FOF当前DATA的未获MSHR容量等待；不改变原QUEUED外部依赖路径。
    extern function bit fof_capacity_external_wait(input memblock_vector_runtime rt,
        input int unsigned idx,input longint unsigned sample_seq);
    // 只覆盖普通load的真实LQ队头外部等待，以及由其造成的Merge阈值反压。
    extern function bit ordered_mab_part_queued(input memblock_vector_runtime rt,input int unsigned idx,
        input int unsigned lane,input longint unsigned sample_seq,input bit macro_wait=0);
    extern function bit lane_ordered_mab_external_wait(input int unsigned lane,input longint unsigned sample_seq);
    // 仅同代ordered当前元素的容量外部等待；不授予执行进展或修改任何响应。
    extern function bit lane_capacity_external_wait(input int unsigned lane,input longint unsigned sample_seq,
        input memblock_vector_runtime rt,input int unsigned idx,input bit require_lane_blocker=1,
        input bit allow_tail_phase=0);
    // 仅严格宏/物理头调用的末有效元素完整凭据证明；不修改执行或响应状态。
    extern function bit ordered_tail_capacity_target(input memblock_vector_runtime rt,input int unsigned idx,
        input memblock_sync_pkg::vector_capacity_reject_t rejected,input longint unsigned sample_seq);
    // local消失前领取同目标尚未消费的真实FLOW，随后原调用者撤valid。
    extern function bit lane_local_handoff_progress(input int unsigned lane,input longint unsigned sample_seq);
    extern function bit ordered_mab_oldest_external_wait_expected();
    extern function bit normal_wait_target_uid(input bit use_lq_owner,output memblock_uid_t uid);
    extern function bit normal_capacity_external_wait(input memblock_vector_runtime rt,
        input int unsigned idx,input longint unsigned sample_seq,input bit mixed=0);
    extern function bit normal_lq_head_external_wait_expected(input bit use_lq_owner=0,input bit pre_a_only=0,input bit mixed=0);
    // 全成员已真实fire且账本完整，仅当前真实head的剩余MISS需要精确QUEUED。
    extern function bit normal_head_member_external_wait_expected(input bit use_lq_owner=0);
    // 普通head全部普通访问及唯一MAB共同等待；不改变ordered或标量路径。
    extern function bit normal_mab_part_queued(input memblock_vector_runtime rt,input int unsigned idx,
        input longint unsigned sample_seq);
    extern function bit normal_head_mab_external_wait_expected(input bit use_lq_owner=0);
    // 普通逐元素load的缺项必须全部为cross16，当前真实head MAB严格等待同代响应。
    extern function bit normal_mab_wait_request_valid(input memblock_vector_runtime rt,
        input int unsigned idx,element,inside_idx,input bit [63:0] address,
        input int unsigned width,input longint unsigned sample_seq);
    extern function bit normal_head_serial_mab_external_wait_expected(input bit use_lq_owner=0,input bit allow_sibling=0);
    bit ordered_wait_reported[2][2];
    longint unsigned ordered_wait_last_alloc[2][2];
    extern function bit lane_ordered_single_pre_a(input int unsigned lane,
        input longint unsigned sample_seq,input memblock_vector_runtime rt,input bit stop2);
    extern function bit lane_global_merge_external_wait(input int unsigned lane,
        input longint unsigned sample_seq,input bit use_internal_ordered=0);
    extern function bit decode_global_merge_normal_context(input int unsigned lane,
        input longint unsigned sample_seq,output memblock_global_merge_normal_ctx_t ctx);
    extern function bit lane_global_merge_forward_store_wait(input int unsigned lane,
        input longint unsigned sample_seq);
    extern function bit forward_store_mshr_external_ready(
        input memblock_sync_pkg::vector_forward_store_wait_t fw,input longint unsigned sample_seq,
        output bit [15:0][4:0] mshr_ranks,output int unsigned max_rank);
    extern function bit sq_ptr_is_after(input memblock_sq_key_t a,input memblock_sq_key_t b);
    extern function bit forward_store_baseline_matches(input int unsigned lane,
        input memblock_global_merge_normal_ctx_t ctx,
        input memblock_sync_pkg::vector_forward_store_wait_t fw,input int unsigned head_epoch);
    extern function void establish_forward_store_baseline(input int unsigned lane,
        input memblock_global_merge_normal_ctx_t ctx,
        input memblock_sync_pkg::vector_forward_store_wait_t fw,input int unsigned head_epoch,
        input bit [15:0][4:0] mshr_ranks,input int unsigned max_rank,input bit max_rank_valid,
        input longint unsigned sample_seq);
    extern function void clear_forward_store_baseline(input int unsigned lane);
    extern function bit ordered_dependency_queued(input memblock_vector_runtime rt,
        input int unsigned idx,input string key,input longint unsigned sample_seq,input bit read_only=0);
    int unsigned ordered_macro_wait_holds;
    // 仅打印当前最老宏和FOF owner，不修改状态、资格或随机上下文。
    extern function void dump_macro_wait_evidence(input string reason);
    extern function void dump_one_macro_wait_evidence(input memblock_uid_t uid,input string reason);

    virtual function bit dispatch_lane_canceled(input int unsigned lane);
        memblock_vec_issue_item_t item;
        if (lane>=2 || !occupied[lane]) return 0;
        item=item_by_lane[lane];
        if (!data.vec_runtime_table.exists(item.uid) ||
            data.vec_runtime_table[item.uid].dynamic_epoch != item.dynamic_epoch) return 1;
        // 向量按原始执行flush范围判断覆盖；SQ特殊flush-after不缩小driver取消范围。
        if (data.active_redirect.valid && rob_order_util::vector_need_flush(
            data.vec_runtime_table[item.uid].rob_key,data.active_redirect)) return 1;
        return !data.vector_runtime_is_live(item.uid);
    endfunction
    // 中文注释：仅此持续发送item持有两路身份；占用到真实接收或取消才释放。
    // driver每拍先回调结算，再补空槽，避免跨线程watcher与新旧请求复用发生竞态。
    memblock_vector_issue_scheduler scheduler;
    int unsigned idle_count, warn_cycles;
    // 只推迟到原send_pkt之后的同时间片结算，不能跨物理sample或重复结算。
    bit scalar_diagnostic_pending;
    longint unsigned scalar_diagnostic_sample;
    time scalar_diagnostic_time;
    realtime scalar_diagnostic_realtime;
    int unsigned scalar_diagnostic_holds,scalar_diagnostic_max_age,scalar_diagnostic_wait_rounds;
    // 仅向量部分入队诊断：sample回调登记，原驱动后同一物理采样结算并清除。
    // 不与scalar共用pending，保持原标量诊断实现；holds只统计证明成功，不能充当进展。
    bit partial_diagnostic_pending;
    longint unsigned partial_diagnostic_sample;
    time partial_diagnostic_time;
    realtime partial_diagnostic_realtime;
    int unsigned partial_diagnostic_holds,partial_diagnostic_wait_rounds;
    // 中文注释：未接受请求让位时冻结的下一发送身份；查询设置、同步refill消费。
    // 两lane去重；交接内无时间推进，意外失效报错，不能随机回退以重置等待预算。
    bit [1:0] yield_target_valid;
    memblock_vec_issue_item_t yield_target_by_lane[2];

    virtual function bit dispatch_lane_yield(input int unsigned lane);
        memblock_vec_issue_item_t target;
        if (lane>=2 || !occupied[lane] || yield_target_valid[lane] || scheduler==null ||
            item_by_lane[lane].kind==MEMBLOCK_VEC_ISSUE_TAIL) return 0;
        if (!scheduler.find_older_eligible(item_by_lane[lane],lane,
            yield_target_valid[1-lane],yield_target_by_lane[1-lane],target)) return 0;
        yield_target_by_lane[lane]=target;
        yield_target_valid[lane]=1;
        return 1;
    endfunction

    // 抽象职责：仅组装已经获得保留的本lane，保持另一lane及真实接受历史不动。
    function void install_lane_item(input memblock_vec_issue_item_t item,input int unsigned lane);
        if (occupied[lane]) `uvm_fatal("VEC_ISSUE", "refill attempted to overwrite a pending lane")
        item_by_lane[lane]=item; occupied[lane]=1;
        memblock_vector_issue_payload::build(this,data.get_main_transaction(item.uid),
            data.vec_runtime_table[item.uid],item.vuopIdx,lane,item.kind==MEMBLOCK_VEC_ISSUE_TAIL);
        data.install_vector_driver_pending_lane(lane,item);
        item_rob_key_by_lane[lane]=data.vector_driver_pending_owner[lane].rob_key;
        if (occupied[1-lane])
            `uvm_info("VEC_ISSUE_REFILL", $sformatf("lane=%0d uid=%0d uop=%0d other_lane=%0d pending_uid=%0d pending_uop=%0d",
                lane,item.uid,item.vuopIdx,1-lane,item_by_lane[1-lane].uid,
                item_by_lane[1-lane].vuopIdx),UVM_HIGH)
    endfunction

    // 中文注释：只观测最老未终态宏，不把其它UID的背景活动当作本发送流的进展。
    // 每次sample完成时更新；首次观测、runtime缺失或epoch改变只重建基线，不延长超时。
    bit oldest_progress_baseline_valid, oldest_progress_runtime_valid;
    memblock_uid_t oldest_progress_uid;
    int unsigned oldest_progress_epoch, oldest_progress_results, oldest_progress_released, oldest_progress_flows;

    // 抽象职责：识别最老宏真实结果/资源释放或终态前缀的推进；只读既有状态，不制造完成。
    // 高频路径仅一次按UID查runtime及固定字段比较，不扫描主表或候选池。
    function bit observe_oldest_macro_progress();
        memblock_uid_t uid;
        memblock_vector_runtime rt;
        bit has_progress, runtime_valid;
        int unsigned epoch, results, released, flows;
        uid=data.dispatch_progress.terminal_done_uid;
        has_progress=oldest_progress_baseline_valid && uid>oldest_progress_uid;
        runtime_valid=data.vec_runtime_table.exists(uid) && data.vec_runtime_table[uid]!=null;
        epoch=0; results=0; released=0; flows=0;
        if (runtime_valid) begin
            rt=data.vec_runtime_table[uid];
            epoch=rt.dynamic_epoch;
            results=rt.written_back_count+rt.fault_count;
            released=rt.released_count; flows=rt.completed_load_flow_count;
            if (oldest_progress_baseline_valid && oldest_progress_runtime_valid &&
                uid==oldest_progress_uid && epoch==oldest_progress_epoch &&
                (results>oldest_progress_results || released>oldest_progress_released ||
                 flows>oldest_progress_flows))
                has_progress=1;
        end
        // 每拍换基线，避免正常issue/队列空时保存的旧增量被后续重复算作进展。
        oldest_progress_baseline_valid=1;
        oldest_progress_runtime_valid=runtime_valid;
        oldest_progress_uid=uid; oldest_progress_epoch=epoch;
        oldest_progress_results=results; oldest_progress_released=released; oldest_progress_flows=flows;
        return has_progress;
    endfunction

    virtual function bit dispatch_refill_active();
        return !data.is_global_stop_requested();
    endfunction

    // 中文注释：宏内部A诊断只存当前身份基线、已结算sample及本拍原决定。
    // 不写执行状态；新身份只建基线，同物理sample发布完成后最多结算一次。
    bit internal_progress_baseline_valid,internal_diagnostic_pending;
    bit ordered_pre_a_pending;
    memblock_uid_t ordered_pre_a_pending_uid;
    int unsigned ordered_pre_a_pending_epoch;
    longint unsigned ordered_pre_a_pending_sample;
    time ordered_pre_a_pending_time;
    realtime ordered_pre_a_pending_realtime;
    memblock_uid_t internal_progress_uid,internal_pending_uid;
    int unsigned internal_progress_epoch,internal_pending_epoch;
    longint unsigned internal_progress_settled_sample,internal_pending_sample;
    // 同身份首次资格建立水位固定；不能用逐拍settled水位丢掉晚发布的首次MSHR。
    longint unsigned internal_progress_established_sample;
    time internal_pending_time;
    realtime internal_pending_realtime;
    typedef enum bit [1:0] { INTERNAL_AGE_CLEAR,INTERNAL_AGE_HOLD,INTERNAL_AGE_INCREMENT } internal_age_action_e;
    internal_age_action_e internal_pending_action;

    // 抽象职责：只为最老完整普通load开放内部阶段进展诊断，旧标量/ordered/FOF路径不变。
    function bit oldest_internal_a_candidate();
        memblock_uid_t uid;
        memblock_vector_runtime rt;
        status_transaction status;
        uid=data.dispatch_progress.terminal_done_uid;
        if(!data.vector_runtime_is_live(uid) || data.is_global_stop_prepare_requested() ||
           data.is_global_stop_requested() || data.flush_in_progress || data.active_redirect.valid ||
           data.has_pending_redirect_drive() || data.vector_protected_rob.num()!=0 ||
           data.vector_protected_sq.num()!=0 || data.redirect_deleted_owner_window_active) return 0;
        rt=data.vec_runtime_table[uid];status=data.get_status(uid);
        // 只有所有DATA真实接受完毕才有本方案的完整依赖合同，未发成员沿原计龄路径。
        // 固定最多8项初筛，避免不具备资格的宏仅因observer未发布而进入延后结算。
        if(rt.data_uop_num==0 || rt.data_uop_num>8) return 0;
        for(int unsigned i=0;i<rt.data_uop_num;i++)
            if(rt.uop[i].fire_count==0 || rt.uop[i].issue_pending || rt.uop[i].send_reserved) return 0;
        return !rt.is_store && !rt.is_ordered && !rt.is_fof && !rt.canceled &&
            rt.data_uop_num>0 && rt.data_uop_num<=8 && rt.initial_route_done &&
            rt.enqueued_count==rt.data_uop_num && rt.routed_count==rt.data_uop_num &&
            rt.fault_count==0 && rt.replay_pending_count==0 && status.active &&
            !status.rob_commit && !status.terminal_done && !status.redirect_pending &&
            !status.flushed && !status.issue_killed && !status.exception_pending &&
            !status.fault && !status.replay_pending &&
            data.get_main_transaction(uid).op_class==MEMBLOCK_OP_CLASS_V_LOAD;
    endfunction
    function bit internal_a_sample_published(input longint unsigned sample_seq);
        return memblock_sync_pkg::peek_current_dut_global_sample()==sample_seq &&
            memblock_sync_pkg::normal_wait_freeze_current() &&
            memblock_sync_pkg::vector_lane_capture_current(sample_seq) &&
            memblock_sync_pkg::vector_external_capture_sample==sample_seq;
    endfunction
    // 抽象职责：只读核验唯一MAB逻辑元素的持久身份，为普通预算补一项缺口。
    // has_miss/pending是瞬态阶段；内部接受当拍可撤下，必须依靠首请求/MISS及当前完整资源身份。
    function bit oldest_macro_mab_dependency(input memblock_vector_runtime rt,
        input longint unsigned sample_seq,output int unsigned idx,output string logical_key);
        memblock_sync_pkg::vector_mab_observation_t mab;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation;
        memblock_vec_load_allocation_binding_t binding;
        memblock_sync_pkg::vector_merge_validity_t merge;
        memblock_sync_pkg::vector_mshr_validity_t mshr;
        main_control_transaction tr;
        idx=0;logical_key="";
        if(rt==null || rt.data_uop_num==0 || rt.data_uop_num>8 ||
           rt.uop.size()<rt.data_uop_num || rt.load_flow_allocation.size()<rt.data_uop_num ||
           rt.load_flow_budget.size()<rt.data_uop_num || rt.load_flow_budget_valid.size()<rt.data_uop_num ||
           rt.external_key_count.size()<rt.data_uop_num) return 0;
        mab=memblock_sync_pkg::vector_mab;
        if(!mab.valid || mab.poisoned || !mab.request_seen || !mab.owner.valid ||
           mab.owner.uop_idx>=rt.data_uop_num || mab.owner.slot>=16 || mab.mshr_id>=16) return 0;
        idx=mab.owner.uop_idx;tr=data.get_main_transaction(rt.uid);
        if(tr==null || tr.vec_table==null || tr.vec_table.uop.size()<=idx ||
           mab.owner.incarnation==0 || mab.part_generation==0 || mab.cur_ptr>1 || mab.request_mask==0 ||
           mab.sample_seq!=sample_seq || mab.sample_seq!=memblock_sync_pkg::vector_external_capture_sample ||
           mab.owner.raw_version!=memblock_sync_pkg::vector_flow_observation_version ||
           mab.owner.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
           mab.owner.rob_flag!=rt.rob_key.flag || mab.owner.rob_value!=rt.rob_key.value ||
           mab.owner.pdest!=tr.vec_table.uop[idx].pdest ||
           rt.uop[idx].fire_count==0 || rt.uop[idx].written_back || rt.uop[idx].terminal ||
           rt.uop[idx].fault || rt.uop[idx].canceled || rt.uop[idx].replay_pending ||
           rt.uop[idx].issue_pending || rt.uop[idx].send_reserved || !rt.load_flow_budget_valid[idx] ||
           rt.load_flow_budget[idx]==0 || rt.load_flow_budget[idx]>31 ||
           rt.external_key_count[idx]+1!=rt.load_flow_budget[idx]) return 0;
        binding=rt.load_flow_allocation[idx];allocation=binding.allocation;
        merge=memblock_sync_pkg::vector_merge_validity[mab.owner.slot];
        if(!binding.valid || binding.uid!=rt.uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
           !allocation.allocation || allocation.invalid_observation || allocation.invalid_allocation ||
           allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
           allocation.uop_idx!=idx || allocation.pdest!=mab.owner.pdest || allocation.slot!=mab.owner.slot ||
           allocation.generation!=mab.owner.merge_generation || allocation.allocation_sample!=mab.owner.allocation_sample ||
           allocation.observation_version!=mab.owner.raw_version ||
           allocation.sample_flush_epoch<rt.activation_flush_epoch ||
           allocation.allocation_sample<rt.uop[idx].last_fire_sample_seq || allocation.allocation_sample>sample_seq ||
           memblock_sync_pkg::vector_diag_merge_revoked[mab.owner.slot] || !merge.valid ||
           merge.rob_flag!=mab.owner.rob_flag || merge.rob_value!=mab.owner.rob_value ||
           merge.uop_idx!=idx || merge.pdest!=mab.owner.pdest || merge.generation!=mab.owner.merge_generation ||
           merge.allocation_sample!=mab.owner.allocation_sample || mab.first_request_sample==0 ||
           mab.first_request_sample<allocation.allocation_sample || mab.first_miss_sample<mab.first_request_sample ||
           mab.first_miss_sample>mab.miss_sample || mab.miss_sample>sample_seq ||
           mab.first_request_sample>mab.request_sample || mab.request_sample>sample_seq ||
           mab.request_fullva!=mab.owner.fullva) return 0;
        mshr=memblock_sync_pkg::vector_mshr_validity[mab.mshr_id];
        if(!mshr.valid || memblock_sync_pkg::vector_diag_mshr_revoked[mab.mshr_id] ||
           mshr.generation!=mab.mshr_generation || mshr.allocation_sample!=mab.mshr_allocation_sample ||
           mshr.allocation_sample>mab.first_miss_sample || mshr.line_addr[47:6]!=mab.miss_paddr[47:6]) return 0;
        logical_key=$sformatf("%0d:%0h:%0h",idx,mab.owner.elem_idx,mab.owner.elem_inside);
        return 1;
    endfunction
    // 抽象职责：完整核验当前宏真实访问集合后，原子消费同一内部握手涉及的逻辑键一次。
    function bit oldest_macro_internal_a_progress(input longint unsigned previous_sample);
        memblock_uid_t uid;
        memblock_vector_runtime rt;
        main_control_transaction tr;
        memblock_vec_load_allocation_binding_t binding;
        memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,miss,request;
        memblock_sync_pkg::vector_merge_validity_t merge;
        memblock_sync_pkg::vector_mshr_validity_t mshr;
        memblock_sync_pkg::vector_external_a_t receipt,selected,mab_receipt;
        memblock_sync_pkg::vector_mab_observation_t mab;
        memblock_vector_external_dependency_t dependency;
        int unsigned idx,mab_idx,parsed_idx,keys_seen[8],completed_seen[8];
        bit [63:0] key_vaddr;
        bit [7:0] key_elem,key_inside;
        bit [15:0] key_mask;
        bit [3:0] key_offset;
        longint unsigned sample_seq;
        string request_key,mab_key;
        bit found,has_mab,mab_new,mark_mab;
        uid=data.dispatch_progress.terminal_done_uid;sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        if(!oldest_internal_a_candidate() || !internal_a_sample_published(sample_seq) ||
           memblock_sync_pkg::vector_latest_internal_a_sample<=previous_sample ||
           memblock_sync_pkg::vector_latest_internal_a_sample>sample_seq ||
           sample_seq-memblock_sync_pkg::vector_latest_internal_a_sample>1) return 0;
        rt=data.vec_runtime_table[uid];tr=data.get_main_transaction(uid);selected='0;found=0;
        if(rt.uop.size()<rt.data_uop_num || rt.load_flow_allocation.size()<rt.data_uop_num ||
           rt.load_flow_budget.size()<rt.data_uop_num || rt.load_flow_budget_valid.size()<rt.data_uop_num ||
           rt.load_flow_completed.size()<rt.data_uop_num || rt.external_key_count.size()<rt.data_uop_num ||
           rt.external_completed_count.size()<rt.data_uop_num || rt.external_diagnostic_invalid.size()<rt.data_uop_num ||
           tr==null || tr.vec_table==null || tr.vec_table.uop.size()<rt.data_uop_num) return 0;
        has_mab=oldest_macro_mab_dependency(rt,sample_seq,mab_idx,mab_key);
        mab=memblock_sync_pkg::vector_mab;mab_new=0;mark_mab=0;mab_receipt='0;
        if(rt.mab_internal_a_consumed.num()>31*rt.data_uop_num) return 0;
        for(int unsigned i=0;i<8;i++) begin keys_seen[i]=0;completed_seen[i]=0;end
        if(rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
        for(int unsigned i=0;i<rt.data_uop_num;i++) begin
            if(!rt.uop[i].range_confirmed || !rt.uop[i].initial_routed || rt.uop[i].fire_count==0 ||
               rt.uop[i].issue_pending || rt.uop[i].send_reserved || rt.uop[i].fault ||
               rt.uop[i].canceled || rt.uop[i].replay_pending) return 0;
            if(rt.uop[i].written_back) begin if(!rt.uop[i].success) return 0;continue;end
            if(rt.uop[i].terminal || !rt.load_flow_budget_valid[i] ||
               rt.load_flow_budget[i]>31 || rt.external_diagnostic_invalid[i] ||
               rt.external_key_count[i]+((has_mab && i==mab_idx) ? 1 : 0)!=rt.load_flow_budget[i] ||
               rt.external_completed_count[i]!=rt.load_flow_completed[i] ||
               rt.load_flow_completed[i]>rt.load_flow_budget[i]) return 0;
            binding=rt.load_flow_allocation[i];allocation=binding.allocation;
            if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
               !allocation.allocation || allocation.slot>=16 || allocation.uop_idx!=i ||
               allocation.rob_flag!=rt.rob_key.flag || allocation.rob_value!=rt.rob_key.value ||
               allocation.pdest!=tr.vec_table.uop[i].pdest ||
               allocation.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
               allocation.allocation_sample<rt.uop[i].last_fire_sample_seq ||
               allocation.allocation_sample>sample_seq || memblock_sync_pkg::vector_diag_merge_revoked[allocation.slot]) return 0;
            merge=memblock_sync_pkg::vector_merge_validity[allocation.slot];
            if(!merge.valid || merge.rob_flag!=allocation.rob_flag || merge.rob_value!=allocation.rob_value ||
               merge.uop_idx!=i || merge.pdest!=allocation.pdest || merge.generation!=allocation.generation ||
               merge.allocation_sample!=allocation.allocation_sample) return 0;
        end
        foreach(rt.external_dependencies[key]) begin
            if(key.len()<3 || key.getc(0)<8'h30 || key.getc(0)>8'h37 || key.getc(1)!=8'h3a) return 0;
            idx=key.getc(0)-8'h30;if(idx>=rt.data_uop_num) return 0;
            if(has_mab) begin
                if(key.len()<11 || key.len()>32 ||
                   $sscanf(key,"%d:%h:%h:%h:%h:%h",parsed_idx,key_vaddr,key_elem,key_inside,key_mask,key_offset)!=6 ||
                   parsed_idx!=idx || key!=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,key_vaddr,key_elem,key_inside,key_mask,key_offset) ||
                   (idx==mab_idx && key_elem==mab.owner.elem_idx && key_inside==mab.owner.elem_inside)) return 0;
            end
            dependency=rt.external_dependencies[key];keys_seen[idx]++;
            if(dependency.completed) begin completed_seen[idx]++;continue;end
            if(rt.uop[idx].written_back) continue;
            miss=dependency.miss;allocation=rt.load_flow_allocation[idx].allocation;
            if(!dependency.has_miss || !miss.external_miss || !miss.handled_by_mshr ||
               miss.invalid_observation || miss.invalid_allocation || miss.allocation || miss.request_receipt ||
               miss.uop_idx!=idx || miss.slot!=allocation.slot || miss.generation!=allocation.generation ||
               miss.allocation_sample!=allocation.allocation_sample || miss.rob_flag!=allocation.rob_flag ||
               miss.rob_value!=allocation.rob_value || miss.pdest!=allocation.pdest ||
               miss.observation_version!=allocation.observation_version ||
               miss.sample_flush_epoch!=allocation.sample_flush_epoch || miss.sample_flush_epoch<rt.activation_flush_epoch ||
               miss.request_sample<=miss.allocation_sample || miss.request_sample>=miss.sample_seq ||
               miss.sample_seq>sample_seq || miss.mshr_id>=16 || memblock_sync_pkg::vector_diag_mshr_revoked[miss.mshr_id]) return 0;
            request_key=rt.load_request_key(miss);
            if(!rt.load_request_receipts.exists(request_key)) return 0;
            request=rt.load_request_receipts[request_key];
            if(!request.request_receipt || request.invalid_observation || request.allocation || request.external_miss ||
               request.observation_version!=miss.observation_version || request.slot!=miss.slot ||
               request.generation!=miss.generation || request.allocation_sample!=miss.allocation_sample ||
               request.rob_flag!=miss.rob_flag || request.rob_value!=miss.rob_value || request.uop_idx!=idx ||
               request.pdest!=miss.pdest || request.sample_flush_epoch!=miss.sample_flush_epoch ||
               request.sample_seq!=miss.request_sample || request.vaddr!=miss.vaddr ||
               request.elem_idx!=miss.elem_idx || request.elem_inside!=miss.elem_inside ||
               request.mask!=miss.mask || request.reg_offset!=miss.reg_offset || request.aligned_type!=miss.aligned_type) return 0;
            mshr=memblock_sync_pkg::vector_mshr_validity[miss.mshr_id];
            if(!mshr.valid || mshr.generation!=miss.mshr_generation ||
               mshr.allocation_sample!=miss.mshr_allocation_sample || mshr.allocation_sample>miss.sample_seq ||
               mshr.line_addr[47:6]!=miss.miss_paddr[47:6]) return 0;
            receipt=memblock_sync_pkg::vector_internal_a[miss.mshr_id];
            if(dependency.internal_a_progress_consumed || !receipt.valid) continue;
            if(receipt.source!=miss.mshr_id || receipt.line_addr!=mshr.line_addr ||
               receipt.mshr_generation!=mshr.generation || receipt.mshr_allocation_sample!=mshr.allocation_sample ||
               receipt.raw_version!=miss.observation_version || receipt.accept_sample<=previous_sample ||
               receipt.accept_sample>sample_seq || sample_seq-receipt.accept_sample>1) continue;
            // 同一个新握手的共享键须全部满足先MISS后接受，不能先选一个键、再跳过坏键而批量消费。
            // 其它MSHR尚无新receipt仍走上方continue，不被误当作此物理事件的身份错误。
            if(receipt.accept_sample<=miss.sample_seq) return 0;
            if(!found) begin selected=receipt;found=1;end
        end
        for(int unsigned i=0;i<rt.data_uop_num;i++)
            if(!rt.uop[i].written_back && (keys_seen[i]!=rt.external_key_count[i] ||
               completed_seen[i]!=rt.external_completed_count[i])) return 0;
        if(has_mab && !rt.mab_internal_a_consumed.exists(mab_key)) begin
            mshr=memblock_sync_pkg::vector_mshr_validity[mab.mshr_id];
            mab_receipt=memblock_sync_pkg::vector_internal_a[mab.mshr_id];
            if(mab_receipt.valid && mab_receipt.source==mab.mshr_id &&
               mab_receipt.line_addr==mshr.line_addr && mab_receipt.mshr_generation==mshr.generation &&
               mab_receipt.mshr_allocation_sample==mshr.allocation_sample &&
               mab_receipt.raw_version==mab.owner.raw_version && mab_receipt.accept_sample>previous_sample &&
               mab_receipt.accept_sample>mab.first_miss_sample && mab_receipt.accept_sample<=sample_seq &&
               sample_seq-mab_receipt.accept_sample<=1) begin
                mab_new=1;if(!found) begin selected=mab_receipt;found=1;end
            end
        end
        if(!found) return 0;
        mark_mab=mab_new && mab_receipt==selected;
        // 全集验证与容量预检全部完成后才提交，失败不能留下普通或MAB半消费。
        if(mark_mab && rt.mab_internal_a_consumed.num()>=31*rt.data_uop_num) return 0;
        foreach(rt.external_dependencies[key]) begin
            dependency=rt.external_dependencies[key];
            if(dependency.completed || !dependency.has_miss) continue;
            miss=dependency.miss;
            if(miss.mshr_id==selected.source && miss.mshr_generation==selected.mshr_generation &&
               miss.mshr_allocation_sample==selected.mshr_allocation_sample &&
               miss.miss_paddr[47:6]==selected.line_addr[47:6]) begin
                dependency.internal_a_progress_consumed=1;rt.external_dependencies[key]=dependency;
            end
        end
        if(mark_mab) begin
            rt.mab_internal_a_consumed[mab_key]=1;
            `uvm_info("VEC_MAB_INTERNAL_A_PROGRESS",$sformatf("uid=%0d epoch=%0d key=%s source=%0d generation=%0d accept_sample=%0d observed_sample=%0d",uid,rt.dynamic_epoch,mab_key,selected.source,selected.mshr_generation,selected.accept_sample,sample_seq),UVM_HIGH)
        end
        `uvm_info("VEC_INTERNAL_A_PROGRESS",$sformatf("uid=%0d epoch=%0d source=%0d generation=%0d accept_sample=%0d observed_sample=%0d",uid,rt.dynamic_epoch,selected.source,selected.mshr_generation,selected.accept_sample,sample_seq),UVM_HIGH)
        return 1;
    endfunction
    // 抽象职责：只给当前最老普通load的正式首次MSHR阶段一次宏进展；不产生WAIT或执行事实。
    // 固定最多8×31键；坏键只跳过，所有当前合格新键同次消费，不能拆成多拍续龄。
    function bit oldest_macro_first_mshr_progress();
        memblock_vector_runtime rt;
        main_control_transaction tr;
        status_transaction status;
        memblock_vector_external_dependency_t dep;
        memblock_sync_pkg::dispatch_raw_vec_flow_t alloc,miss,receipt;
        memblock_sync_pkg::vector_merge_validity_t merge;
        memblock_sync_pkg::vector_mshr_validity_t mshr;
        memblock_vec_load_allocation_binding_t binding;
        memblock_uid_t uid;
        longint unsigned established,sample_seq;
        int unsigned idx;
        string request_key,logical_key;
        bit found;
        uid=data.dispatch_progress.terminal_done_uid;
        sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        if(!data.is_valid_uid(uid) || !data.vec_runtime_table.exists(uid) ||
           data.vec_runtime_table[uid]==null || uid>=data.main_table_by_uid.size() ||
           uid>=data.status_by_uid.size()) return 0;
        rt=data.vec_runtime_table[uid];tr=data.main_table_by_uid[uid];status=data.status_by_uid[uid];
        if(tr==null || status==null || tr.vec_table==null ||
           rt.data_uop_num==0 || rt.data_uop_num>8 || rt.uop.size()<rt.data_uop_num ||
           tr.vec_table.uop.size()<rt.data_uop_num || rt.load_flow_allocation.size()<rt.data_uop_num ||
           rt.load_flow_budget.size()<rt.data_uop_num || rt.load_flow_budget_valid.size()<rt.data_uop_num ||
           rt.load_flow_completed.size()<rt.data_uop_num || rt.external_key_count.size()<rt.data_uop_num ||
           rt.external_completed_count.size()<rt.data_uop_num ||
           rt.external_diagnostic_invalid.size()<rt.data_uop_num ||
           rt.external_dependencies.num()>31*rt.data_uop_num) return 0;
        // candidate会索引uop，故必须在全部长度检查之后调用。
        if(!oldest_internal_a_candidate() || !internal_a_sample_published(sample_seq) ||
           !internal_progress_baseline_valid || internal_progress_uid!=uid ||
           internal_progress_epoch!=rt.dynamic_epoch || status.dynamic_epoch!=rt.dynamic_epoch ||
           sample_seq<=internal_progress_established_sample ||
           data.vector_external_provider==null || !data.vector_external_provider.healthy(sample_seq)) return 0;
        established=internal_progress_established_sample;found=0;
        foreach(rt.external_dependencies[key]) begin
            dep=rt.external_dependencies[key];miss=dep.miss;idx=miss.uop_idx;
            if(dep.completed || !dep.has_miss || dep.macro_mshr_progress_consumed ||
               idx>=rt.data_uop_num || miss.from_mab) continue;
            alloc=rt.load_flow_allocation[idx].allocation;
            binding=rt.load_flow_allocation[idx];
            if(!binding.valid || binding.uid!=uid || binding.dynamic_epoch!=rt.dynamic_epoch ||
               !alloc.allocation || alloc.request_receipt || alloc.external_miss ||
               alloc.invalid_observation || alloc.invalid_allocation || alloc.slot>=16 ||
               alloc.rob_flag!=rt.rob_key.flag || alloc.rob_value!=rt.rob_key.value || alloc.uop_idx!=idx ||
               alloc.pdest!=tr.vec_table.uop[idx].pdest ||
               alloc.sample_flush_epoch!=rt.activation_flush_epoch ||
               alloc.observation_version!=memblock_sync_pkg::vector_flow_observation_version ||
               alloc.allocation_sample<rt.uop[idx].last_fire_sample_seq || alloc.allocation_sample>sample_seq ||
               !rt.uop[idx].range_confirmed || !rt.uop[idx].initial_routed || rt.uop[idx].fire_count==0 ||
               rt.uop[idx].issue_pending || rt.uop[idx].send_reserved || rt.uop[idx].written_back ||
               rt.uop[idx].terminal || rt.uop[idx].fault || rt.uop[idx].replay_pending || rt.uop[idx].canceled ||
               !rt.load_flow_budget_valid[idx] || rt.load_flow_budget[idx]==0 || rt.load_flow_budget[idx]>31 ||
               alloc.flow_budget!=rt.load_flow_budget[idx] || rt.external_diagnostic_invalid[idx] ||
               rt.load_flow_completed[idx]>=rt.load_flow_budget[idx] ||
               rt.external_completed_count[idx]!=rt.load_flow_completed[idx] ||
               rt.external_completed_count[idx]>=rt.external_key_count[idx] ||
               rt.external_key_count[idx]>rt.load_flow_budget[idx]) continue;
            if(dep.first_wait_sample==0 || dep.first_wait_sample!=miss.sample_seq ||
               dep.first_wait_sample<=established || dep.first_wait_sample>sample_seq ||
               !miss.external_miss || !miss.handled_by_mshr || miss.allocation || miss.request_receipt ||
               miss.invalid_observation || miss.invalid_allocation || miss.mshr_id>=16 ||
               miss.rob_flag!=alloc.rob_flag || miss.rob_value!=alloc.rob_value || miss.uop_idx!=idx ||
               miss.pdest!=alloc.pdest || miss.slot!=alloc.slot || miss.generation!=alloc.generation ||
               miss.allocation_sample!=alloc.allocation_sample ||
               miss.sample_flush_epoch!=alloc.sample_flush_epoch || miss.observation_version!=alloc.observation_version ||
               miss.request_sample<=alloc.allocation_sample || miss.request_sample>=miss.sample_seq) continue;
            logical_key=$sformatf("%0d:%0h:%0h:%0h:%0h:%0h",idx,miss.vaddr,miss.elem_idx,
                miss.elem_inside,miss.mask,miss.reg_offset);
            if(logical_key!=key) continue;
            request_key=rt.load_request_key(miss);
            if(!rt.load_request_receipts.exists(request_key)) continue;
            receipt=rt.load_request_receipts[request_key];
            if(!receipt.request_receipt || receipt.allocation || receipt.external_miss ||
               receipt.invalid_observation || receipt.invalid_allocation || receipt.from_mab ||
               receipt.observation_version!=miss.observation_version || receipt.slot!=miss.slot ||
               receipt.generation!=miss.generation || receipt.allocation_sample!=miss.allocation_sample ||
               receipt.rob_flag!=miss.rob_flag || receipt.rob_value!=miss.rob_value || receipt.uop_idx!=idx ||
               receipt.pdest!=miss.pdest || receipt.sample_flush_epoch!=miss.sample_flush_epoch ||
               receipt.sample_seq!=miss.request_sample || receipt.vaddr!=miss.vaddr ||
               receipt.elem_idx!=miss.elem_idx || receipt.elem_inside!=miss.elem_inside || receipt.mask!=miss.mask ||
               receipt.reg_offset!=miss.reg_offset || receipt.aligned_type!=miss.aligned_type) continue;
            merge=memblock_sync_pkg::vector_merge_validity[alloc.slot];
            mshr=memblock_sync_pkg::vector_mshr_validity[miss.mshr_id];
            if(!merge.valid || memblock_sync_pkg::vector_diag_merge_revoked[alloc.slot] ||
               merge.rob_flag!=alloc.rob_flag || merge.rob_value!=alloc.rob_value ||
               merge.uop_idx!=idx || merge.pdest!=alloc.pdest || merge.generation!=alloc.generation ||
               merge.allocation_sample!=alloc.allocation_sample || !mshr.valid ||
               memblock_sync_pkg::vector_diag_mshr_revoked[miss.mshr_id] ||
               mshr.generation!=miss.mshr_generation || mshr.allocation_sample!=miss.mshr_allocation_sample ||
               mshr.allocation_sample>miss.sample_seq || mshr.line_addr[47:6]!=miss.miss_paddr[47:6]) continue;
            // 只写宏独立额度；lane与内部A额度保留，重复MISS和物理换代不会恢复本位。
            dep.macro_mshr_progress_consumed=1;rt.external_dependencies[key]=dep;found=1;
            `uvm_info("VEC_MACRO_MSHR_PROGRESS",$sformatf("uid=%0d epoch=%0d member=%0d key=%s mshr=%0d generation=%0d first_sample=%0d established_sample=%0d observed_sample=%0d",
                uid,rt.dynamic_epoch,idx,key,miss.mshr_id,miss.mshr_generation,
                dep.first_wait_sample,established,sample_seq),UVM_HIGH)
        end
        return found;
    endfunction
    function void settle_internal_a_age(input internal_age_action_e action,input bit progress);
        if(progress || action==INTERNAL_AGE_CLEAR) idle_count=0;
        else if(action==INTERNAL_AGE_INCREMENT) account_vector_idle_sample();
    endfunction
    function void account_vector_idle_sample();
        idle_count++;
        if(warn_cycles!=0 && idle_count%warn_cycles==0) begin
            dump_macro_wait_evidence("before_idle_error");
            `uvm_error("VEC_ISSUE", $sformatf("vector issue and oldest macro made no progress for %0d samples; queued=%0d",
                                           idle_count,data.vector_issue_queue_size()))
        end
    endfunction
    // 抽象职责：原驱动已完成后在同物理sample等待三个只读producer完成，再结算一次原年龄。
    virtual task dispatch_finish_sample_diagnostic();
        bit settled;
        memblock_vector_pre_a_root_t pre_a_root;
        memblock_sync_pkg::dispatch_raw_cancel_snapshot_t partial_ctrl;
        memblock_sync_pkg::dispatch_lsq_source_offer_t partial_source;
        process diagnostic_process;
        string diagnostic_randstate;
        bit trace_partial;
        if(ordered_pre_a_pending) begin
            settled=0;pre_a_root='0;
            for(int unsigned delta=0;delta<32;delta++) begin
                if($time!=ordered_pre_a_pending_time || $realtime!=ordered_pre_a_pending_realtime ||
                   memblock_sync_pkg::peek_current_dut_global_sample()!=ordered_pre_a_pending_sample)
                    `uvm_fatal("VEC_ORDERED_PRE_A","pre-A settlement crossed physical sample")
                if(memblock_sync_pkg::vector_pre_a_hardware.sample_seq==ordered_pre_a_pending_sample &&
                   data.vector_external_provider!=null &&
                   data.vector_external_provider.read_pre_a_root(pre_a_root) && pre_a_root.complete &&
                   pre_a_root.sample_seq==ordered_pre_a_pending_sample) begin settled=1;break;end
                uvm_wait_for_nba_region();#0;
            end
            if($time!=ordered_pre_a_pending_time || $realtime!=ordered_pre_a_pending_realtime ||
               memblock_sync_pkg::peek_current_dut_global_sample()!=ordered_pre_a_pending_sample)
                `uvm_fatal("VEC_ORDERED_PRE_A","pre-A settlement advanced physical time")
            settled=memblock_sync_pkg::vector_pre_a_hardware.sample_seq==ordered_pre_a_pending_sample &&
                data.vector_external_provider!=null &&
                data.vector_external_provider.read_pre_a_root(pre_a_root) && pre_a_root.complete &&
                pre_a_root.sample_seq==ordered_pre_a_pending_sample;
            if(settled && data.dispatch_progress.terminal_done_uid==ordered_pre_a_pending_uid &&
               data.vector_runtime_is_live(ordered_pre_a_pending_uid) &&
               data.vec_runtime_table[ordered_pre_a_pending_uid].dynamic_epoch==ordered_pre_a_pending_epoch &&
               ordered_oldest_external_wait_expected(0,1)) begin end
            else account_vector_idle_sample();
            ordered_pre_a_pending=0;return;
        end
        if(internal_diagnostic_pending) begin
            bit progress,mshr_progress;
            settled=0;progress=0;mshr_progress=0;
            for(int unsigned delta=0;delta<32;delta++) begin
                if($time!=internal_pending_time || $realtime!=internal_pending_realtime ||
                   memblock_sync_pkg::peek_current_dut_global_sample()!=internal_pending_sample)
                    `uvm_fatal("VEC_INTERNAL_A_DIAGNOSTIC","internal progress settlement crossed physical sample")
                if(internal_a_sample_published(internal_pending_sample)) begin settled=1;break;end
                uvm_wait_for_nba_region();#0;
            end
            if($time!=internal_pending_time || $realtime!=internal_pending_realtime ||
               memblock_sync_pkg::peek_current_dut_global_sample()!=internal_pending_sample)
                `uvm_fatal("VEC_INTERNAL_A_DIAGNOSTIC","internal progress settlement advanced physical time")
            settled=internal_a_sample_published(internal_pending_sample);
            if(settled && data.dispatch_progress.terminal_done_uid==internal_pending_uid &&
               data.vector_runtime_is_live(internal_pending_uid) &&
               data.vec_runtime_table[internal_pending_uid].dynamic_epoch==internal_pending_epoch) begin
                progress=oldest_macro_internal_a_progress(internal_progress_settled_sample);
                mshr_progress=oldest_macro_first_mshr_progress();
            end
            settle_internal_a_age(internal_pending_action,progress || mshr_progress);
            internal_progress_settled_sample=internal_pending_sample;internal_diagnostic_pending=0;
            return;
        end
        if(partial_diagnostic_pending) begin
            // 仅显式DEBUG取证首60us；get_randstate只读，不抽随机数或restore。
            trace_partial=partial_diagnostic_sample<=12000 &&
                uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_RNG_EVIDENCE");
            if(trace_partial) begin
                diagnostic_process=process::self();diagnostic_randstate=diagnostic_process.get_randstate();
                `uvm_info("VEC_PARTIAL_RNG_EVIDENCE",$sformatf("FINISH_BEGIN sample=%0d uid=%0d randstate=%s",
                    partial_diagnostic_sample,data.dispatch_progress.terminal_done_uid,diagnostic_randstate),UVM_DEBUG)
            end
            if(scalar_diagnostic_pending)
                `uvm_fatal("VEC_PARTIAL_DIAGNOSTIC", "partial and scalar diagnostics overlap")
            settled=0;partial_diagnostic_wait_rounds=0;
            for(int unsigned delta=0;delta<32;delta++) begin
                if($time!=partial_diagnostic_time || $realtime!=partial_diagnostic_realtime ||
                   memblock_sync_pkg::peek_current_dut_global_sample()!=partial_diagnostic_sample)
                    `uvm_fatal("VEC_PARTIAL_DIAGNOSTIC", "partial settlement crossed physical sample after original drive")
                if(ordered_partial_sample_settled(partial_diagnostic_sample,partial_ctrl,partial_source)) begin
                    settled=1;break;
                end
                partial_diagnostic_wait_rounds++;
                uvm_wait_for_nba_region();
                #0; // 仅等本边沿producer发布，不等未来negedge或下个sample。
            end
            if($time!=partial_diagnostic_time || $realtime!=partial_diagnostic_realtime ||
               memblock_sync_pkg::peek_current_dut_global_sample()!=partial_diagnostic_sample)
                `uvm_fatal("VEC_PARTIAL_DIAGNOSTIC", "partial settlement advanced physical time")
            // 第32轮发布也要复查；完整账本证明最多执行一次，缺失仍按原规则加龄。
            settled=ordered_partial_sample_settled(partial_diagnostic_sample,partial_ctrl,partial_source);
            // 仅记录原查询结果和值型副本；零副本可能来自提前拒绝，不代表FIFO实际内容。
            if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE")) begin
                `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("FINISH_INPUT sample=%0d uid=%0d settled=%0b rounds=%0d age=%0d holds=%0d ctrl=%p source=%p previous_valid=%0b previous=%p ctrl_q=%0d offer_q=%0d provider_sample=%0d capture=%0b/%0d freeze=%0b",
                    partial_diagnostic_sample,data.dispatch_progress.terminal_done_uid,settled,
                    partial_diagnostic_wait_rounds,idle_count,partial_diagnostic_holds,partial_ctrl,partial_source,
                    data.latest_ctrl_sample_valid,data.latest_ctrl_sample_snapshot,
                    memblock_sync_pkg::raw_cancel_snapshot_q.size(),memblock_sync_pkg::lsq_source_offer_q.size(),
                    data.vector_external_provider==null ? 0 : data.vector_external_provider.published_sample(),
                    memblock_sync_pkg::vector_external_capture_valid,memblock_sync_pkg::vector_external_capture_sample,
                    memblock_sync_pkg::normal_wait_freeze_current()),UVM_DEBUG)
                if(scheduler!=null && scheduler.lsq!=null)
                    `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("FINISH_SHADOW sample=%0d shadow_sample=%0d baseline=%0b can_accept=%0b redirects=%0b/%0b/%0b iqhold=%0b source_valid=%0b source_target=%0d credit=%0d/%0d free=%0d/%0d Dvalid=%p Rvalid=%p Qvalid=%p Quid=%p Qload=%p Qstore=%p Qatomic=%p conserve=%p enq=%p shadow_enq=%p sq_enq=%p shadow_sq_enq=%p",
                        partial_diagnostic_sample,scheduler.lsq.shadow_last_sample_seq,scheduler.lsq.shadow_baseline_valid,
                        scheduler.lsq.shadow_can_accept,scheduler.lsq.shadow_t1_redirect,scheduler.lsq.shadow_t2_redirect,
                        scheduler.lsq.shadow_t3_update,scheduler.lsq.shadow_iq_recompute_hold,
                        scheduler.lsq.shadow_source_offer_valid,scheduler.lsq.shadow_source_target_sample_seq,
                        scheduler.lsq.shadow_lq_credit,scheduler.lsq.shadow_sq_credit,scheduler.lsq.lq_free_count,
                        scheduler.lsq.sq_free_count,scheduler.lsq.shadow_d_valid,scheduler.lsq.shadow_r_valid,
                        scheduler.lsq.shadow_q_valid,scheduler.lsq.shadow_q_uid,scheduler.lsq.shadow_q_is_load,
                        scheduler.lsq.shadow_q_is_store,scheduler.lsq.shadow_q_is_atomic,scheduler.lsq.shadow_conserve_flow_total,
                        scheduler.lsq.lq_enq_ptr,scheduler.lsq.shadow_lq_enq_ptr,
                        scheduler.lsq.sq_enq_ptr,scheduler.lsq.shadow_sq_enq_ptr),UVM_DEBUG)
            end
            if(settled && ordered_partial_oldest_external_wait_expected(
                partial_diagnostic_sample,partial_ctrl,partial_source)) partial_diagnostic_holds++;
            else account_vector_idle_sample();
            if(uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_PROOF_EVIDENCE"))
                `uvm_info("VEC_PARTIAL_PROOF_EVIDENCE",$sformatf("FINISH_RESULT sample=%0d uid=%0d age=%0d holds=%0d",
                    partial_diagnostic_sample,data.dispatch_progress.terminal_done_uid,idle_count,
                    partial_diagnostic_holds),UVM_DEBUG)
            if(trace_partial)
                `uvm_info("VEC_PARTIAL_RNG_EVIDENCE",$sformatf("FINISH_END sample=%0d uid=%0d settled=%0b rounds=%0d age=%0d same_randstate=%0b randstate=%s",
                    partial_diagnostic_sample,data.dispatch_progress.terminal_done_uid,settled,
                    partial_diagnostic_wait_rounds,idle_count,
                    diagnostic_randstate==diagnostic_process.get_randstate(),diagnostic_process.get_randstate()),UVM_DEBUG)
            partial_diagnostic_pending=0;
            return;
        end
        if(!scalar_diagnostic_pending) return;
        settled=0;scalar_diagnostic_wait_rounds=0;
        for(int unsigned delta=0;delta<32;delta++) begin
            if($time!=scalar_diagnostic_time || $realtime!=scalar_diagnostic_realtime ||
               memblock_sync_pkg::peek_current_dut_global_sample()!=scalar_diagnostic_sample)
                `uvm_fatal("VEC_MAB_DIAGNOSTIC", "diagnostic settlement crossed physical sample after original drive")
            if(data.vector_scalar_diagnostic_sample_settled(scalar_diagnostic_sample)) begin settled=1;break;end
            scalar_diagnostic_wait_rounds++;
            uvm_wait_for_nba_region();
            #0; // NBA已跨过，再让同轮发布者完成当前Active工作，不推进物理时间。
        end
        if($time!=scalar_diagnostic_time || $realtime!=scalar_diagnostic_realtime ||
           memblock_sync_pkg::peek_current_dut_global_sample()!=scalar_diagnostic_sample)
            `uvm_fatal("VEC_MAB_DIAGNOSTIC", "diagnostic settlement advanced physical time")
        // 第32轮NBA刚发布的水位也有效；未发布则UNKNOWN，本sample照原规则加龄。
        settled=data.vector_scalar_diagnostic_sample_settled(scalar_diagnostic_sample);
        if(settled && (data.consume_vector_scalar_mab_external_wait_sample(scalar_diagnostic_sample) ||
                      data.consume_vector_scalar_replay_external_wait_sample(scalar_diagnostic_sample)))
            scalar_diagnostic_holds++;
        else account_vector_idle_sample();
        if(idle_count>scalar_diagnostic_max_age) scalar_diagnostic_max_age=idle_count;
        scalar_diagnostic_pending=0;
    endtask

    virtual function void dispatch_sample_complete();
        bit has_fire, has_oldest_progress,internal_candidate,internal_progress,mshr_progress;
        longint unsigned internal_sample;
        memblock_uid_t internal_uid;
        internal_age_action_e internal_action;
        if(scalar_diagnostic_pending || partial_diagnostic_pending || internal_diagnostic_pending || ordered_pre_a_pending)
            `uvm_fatal("VEC_MAB_DIAGNOSTIC", "previous sample diagnostic was not settled after drive")
        has_fire=(memblock_dispatch_fired_mask!=0);
        for(int unsigned lane=0;lane<2;lane++) begin
            memblock_vec_update_result_e result;
            bit has_pending_mask;
            bit has_pending_owner;
            bit is_fixture_only;
            has_pending_mask=data.vector_driver_pending_mask[lane];
            has_pending_owner=data.vector_driver_pending_owner[lane].valid;
            is_fixture_only=has_pending_owner &&
                data.vector_driver_pending_owner[lane].fixture_only;
            if (has_pending_mask != has_pending_owner)
                `uvm_fatal("VEC_ISSUE",
                           $sformatf("pending lane=%0d mask/owner mismatch mask=%0b owner=%0b",
                                     lane,has_pending_mask,has_pending_owner))
            if (!occupied[lane]) begin
                if (has_pending_mask && !is_fixture_only)
                    `uvm_fatal("VEC_ISSUE",
                               $sformatf("real pending lane=%0d has no occupied driver item",lane))
                continue;
            end
            if (has_pending_mask && is_fixture_only)
                `uvm_fatal("VEC_ISSUE",
                           $sformatf("fixture-only pending lane=%0d reached production completion",lane))
            if (memblock_dispatch_fired_mask[lane]) begin
                result=data.mark_vector_issue_fire(item_by_lane[lane],lane,
                                                   memblock_dispatch_fire_sample[lane]);
                if (result==MEMBLOCK_VEC_INVALID)
                    `uvm_fatal("VEC_ISSUE", "real vector fire has invalid frozen state")
            end else if (memblock_dispatch_canceled_mask[lane]) begin
                data.release_vector_send_reservation(item_by_lane[lane]);
                data.vector_delete_issue_item(item_by_lane[lane]);
            end else if (memblock_dispatch_yielded_mask[lane]) begin
                data.release_vector_send_reservation(item_by_lane[lane]);
                `uvm_info("VEC_ISSUE_YIELD",$sformatf("lane=%0d held_uid=%0d held_uop=%0d target_uid=%0d target_uop=%0d no_fire=1",
                    lane,item_by_lane[lane].uid,item_by_lane[lane].vuopIdx,
                    yield_target_by_lane[lane].uid,yield_target_by_lane[lane].vuopIdx),UVM_HIGH)
                // 原候选保留；软件让位不是DUT replay，不增加版本和接受次数。
            end else continue;
            if (has_pending_mask)
                data.clear_vector_driver_pending_lane(lane,item_by_lane[lane],
                                                      item_rob_key_by_lane[lane]);
            item_rob_key_by_lane[lane]='{default:'0};
            occupied[lane]=0;
            memblock_dispatch_fired_mask[lane]=0;
            memblock_dispatch_canceled_mask[lane]=0;
            memblock_dispatch_yielded_mask[lane]=0;
            memblock_dispatch_fire_sample[lane]=0;
        end
        internal_sample=memblock_sync_pkg::peek_current_dut_global_sample();
        internal_uid=data.dispatch_progress.terminal_done_uid;
        internal_candidate=oldest_internal_a_candidate();internal_progress=0;
        if(!internal_candidate) internal_progress_baseline_valid=0;
        else if(!internal_progress_baseline_valid || internal_progress_uid!=internal_uid ||
                internal_progress_epoch!=data.vec_runtime_table[internal_uid].dynamic_epoch) begin
            internal_progress_baseline_valid=1;internal_progress_uid=internal_uid;
            internal_progress_epoch=data.vec_runtime_table[internal_uid].dynamic_epoch;
            internal_progress_settled_sample=internal_sample;
            internal_progress_established_sample=internal_sample;
        end
        has_oldest_progress=observe_oldest_macro_progress();
        internal_action=INTERNAL_AGE_HOLD;
        if (has_fire || has_oldest_progress || data.vector_issue_queue_size()==0) internal_action=INTERNAL_AGE_CLEAR;
        else if(ordered_partial_diagnostic_candidate()) begin
            partial_diagnostic_pending=1;
            partial_diagnostic_sample=memblock_sync_pkg::peek_current_dut_global_sample();
            partial_diagnostic_time=$time;partial_diagnostic_realtime=$realtime;
            if(partial_diagnostic_sample<=12000 &&
               uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_RNG_EVIDENCE"))
                `uvm_info("VEC_PARTIAL_RNG_EVIDENCE",$sformatf("CANDIDATE sample=%0d uid=%0d enqueued=%0d routed=%0d",
                    partial_diagnostic_sample,data.dispatch_progress.terminal_done_uid,
                    data.vec_runtime_table[data.dispatch_progress.terminal_done_uid].enqueued_count,
                    data.vec_runtime_table[data.dispatch_progress.terminal_done_uid].routed_count),UVM_DEBUG)
        end
        // 精确外部依赖只保持原年龄；绑定、排期及其它source活动都不清零。
        // 全局原绝对timeout仍兜底，DRIVEN/UNKNOWN立即回到原本地6000检查。
        else if(data.vector_scalar_diagnostic_candidate()) begin
            scalar_diagnostic_pending=1;
            scalar_diagnostic_sample=memblock_sync_pkg::peek_current_dut_global_sample();
            scalar_diagnostic_time=$time;scalar_diagnostic_realtime=$realtime;
        end
        else if(ordered_oldest_external_wait_expected()) begin end
        else if(ordered_mab_oldest_external_wait_expected()) begin end
        else if(fof_oldest_external_wait_expected()) begin end
        else if(normal_lq_head_external_wait_expected()) begin end
        else if(normal_head_member_external_wait_expected()) begin end
        else if(normal_head_mab_external_wait_expected()) begin end
        else if(normal_head_serial_mab_external_wait_expected()) begin end
        // 仅宏诊断显式读取同宏兄弟MAB反压证据；lane与默认旧证明不扩大许可。
        else if(normal_head_serial_mab_external_wait_expected(0,1)) begin end
        else if(data.vector_oldest_external_wait_expected()) begin end
        else internal_action=INTERNAL_AGE_INCREMENT;
        if(internal_action==INTERNAL_AGE_INCREMENT && !scalar_diagnostic_pending &&
           !partial_diagnostic_pending && !internal_diagnostic_pending &&
           ordered_pre_a_diagnostic_candidate()) begin
            ordered_pre_a_pending=1;ordered_pre_a_pending_uid=internal_uid;
            ordered_pre_a_pending_epoch=data.vec_runtime_table[internal_uid].dynamic_epoch;
            ordered_pre_a_pending_sample=internal_sample;
            ordered_pre_a_pending_time=$time;ordered_pre_a_pending_realtime=$realtime;
        end
        if(internal_candidate && !scalar_diagnostic_pending && !partial_diagnostic_pending &&
           !ordered_pre_a_pending) begin
            if(internal_a_sample_published(internal_sample)) begin
                internal_progress=oldest_macro_internal_a_progress(internal_progress_settled_sample);
                mshr_progress=oldest_macro_first_mshr_progress();
                settle_internal_a_age(internal_action,internal_progress || mshr_progress);
                internal_progress_settled_sample=internal_sample;
            end else begin
                internal_diagnostic_pending=1;internal_pending_sample=internal_sample;
                internal_pending_uid=internal_uid;internal_pending_epoch=internal_progress_epoch;
                internal_pending_time=$time;internal_pending_realtime=$realtime;internal_pending_action=internal_action;
            end
        end else if(!scalar_diagnostic_pending && !partial_diagnostic_pending && !ordered_pre_a_pending)
            settle_internal_a_age(internal_action,0);
        if(memblock_sync_pkg::peek_current_dut_global_sample()%1000==0)
            dump_macro_wait_evidence("periodic");
    endfunction

    virtual function void dispatch_refill();
        memblock_vec_issue_item_t items[$];
        int unsigned lanes[$];
        process refill_process;
        string refill_randstate;
        bit trace_refill;
        // 查找→结算→保留均在driver同sample同步函数链中，不允许时间推进。
        // 目标意外失效是交接合同错误，不能随机回退、重置旧请求预算后假装成功。
        for(int unsigned lane=0;lane<2;lane++) begin
            if (!yield_target_valid[lane]) continue;
            if (!dispatch_refill_active() || !scheduler.admission_open() || occupied[lane] ||
                !scheduler.eligible(yield_target_by_lane[lane],lane)) begin
                `uvm_fatal("VEC_ISSUE_YIELD_HANDOFF", "frozen older target invalidated during synchronous handoff")
                return;
            end
            if (!data.reserve_vector_issue(yield_target_by_lane[lane],lane,
                                           scheduler.lsq.lq_deq_ptr,1)) begin
                `uvm_fatal("VEC_ISSUE_YIELD_HANDOFF", "older target reservation failed during synchronous handoff")
                return;
            end
            install_lane_item(yield_target_by_lane[lane],lane);
            yield_target_valid[lane]=0;
        end
        if (!dispatch_refill_active()) return;
        trace_refill=memblock_sync_pkg::peek_current_dut_global_sample()<=12000 &&
            uvm_report_enabled(UVM_DEBUG,UVM_INFO,"VEC_PARTIAL_RNG_EVIDENCE");
        if(trace_refill) begin
            refill_process=process::self();refill_randstate=refill_process.get_randstate();
            `uvm_info("VEC_PARTIAL_RNG_EVIDENCE",$sformatf("REFILL_BEGIN sample=%0d pending=%0b ordered=%p unordered=%p randstate=%s",
                memblock_sync_pkg::peek_current_dut_global_sample(),data.vector_driver_pending_mask,
                data.vector_ordered_issue_q,data.vector_unordered_issue_q,refill_randstate),UVM_DEBUG)
        end
        scheduler.select_batch(items,lanes);
        if(trace_refill)
            `uvm_info("VEC_PARTIAL_RNG_EVIDENCE",$sformatf("REFILL_END sample=%0d items=%p lanes=%p randstate=%s",
                memblock_sync_pkg::peek_current_dut_global_sample(),items,lanes,refill_process.get_randstate()),UVM_DEBUG)
        foreach(items[i]) install_lane_item(items[i],lanes[i]);
    endfunction
endclass

// 抽象职责：启动向量持续发送item；选择和状态结算通过派生transaction同步回调。
// 两路可独立补充，不接管WB、反馈、commit或恢复；agent不直接读取公共状态表。
class memblock_vector_issue_dispatch_base_sequence extends vecissue_agent_agent_default_sequence;
    `uvm_object_utils(memblock_vector_issue_dispatch_base_sequence)
    function new(string name="memblock_vector_issue_dispatch_base_sequence"); super.new(name); endfunction

    virtual task body();
        common_data_transaction data;
        memblock_vector_dispatch_xaction tr;
        seq_csr_common::init();
        if (!seq_csr_common::get_dispatch_issue_seq_en()) return;
        data=common_data_transaction::get();
        while(!data.main_table_ready && !data.is_global_stop_requested()) #10ns;
        if (data.is_global_stop_requested()) return;
        tr=memblock_vector_dispatch_xaction::type_id::create("vector_dispatch_stream");
        memblock_vector_issue_payload::clear(tr);
        tr.memblock_dispatch_wait_ready=1;
        tr.memblock_dispatch_ready_timeout=seq_csr_common::get_vec_dispatch_ready_timeout();
        tr.scheduler=memblock_vector_issue_scheduler::type_id::create("vector_issue_scheduler");
        // 中文注释：向量采用独立阈值；不再与标量/LSQ告警周期共用配置。
        tr.warn_cycles=seq_csr_common::get_vec_issue_no_progress_error_cycles();
        `uvm_info("VEC_WATCHDOG_CONFIG",$sformatf("vector_error_cycles=%0d shared_warn_cycles=%0d vector_ready_timeout=%0d shared_ready_timeout=%0d",
            tr.warn_cycles,seq_csr_common::get_active_seq_no_progress_warn_cycles(),
            tr.memblock_dispatch_ready_timeout,seq_csr_common::get_dispatch_ready_timeout()),UVM_NONE)
        // 等sequencer grant后再选择；此后身份由driver每拍采样回调结算。
        start_item(tr);
        tr.dispatch_refill();
        finish_item(tr);
        `uvm_info("VEC_MAB_DIAGNOSTIC",$sformatf("scalar MAB held samples=%0d max_scalar_idle=%0d consumed=%0d",
            tr.scalar_diagnostic_holds,tr.scalar_diagnostic_max_age,data.scalar_mab_consumed_count),UVM_LOW)
        if (tr.occupied!=0 || data.vector_driver_pending_mask!=0 ||
            data.vector_driver_pending_owner[0].valid ||
            data.vector_driver_pending_owner[1].valid)
            `uvm_fatal("VEC_ISSUE", "vector stream returned with unaccounted requests")
    endtask
endclass
`endif
