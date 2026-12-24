`ifndef TC_VECTOR_LIFECYCLE_KNOWN_STA0_NO_RM__SV
`define TC_VECTOR_LIFECYCLE_KNOWN_STA0_NO_RM__SV

// 无RM回归的显式工厂替身：不订阅输入、不启动服务、不执行RM结束审计。
// 不修改生产RM，也不消费/伪造任何RM材料；正式框架检查仍由原生命周期flow执行。
class memblock_vector_regression_no_rm extends memblock_vector_rm;
    `uvm_component_utils(memblock_vector_regression_no_rm)
    function new(string name, uvm_component parent); super.new(name, parent); endfunction
    virtual function void build_phase(uvm_phase phase); endfunction
    virtual task main_phase(uvm_phase phase); endtask
    virtual function void check_phase(uvm_phase phase); endfunction
endclass

// 只在用户显式选择本入口时关闭向量RM；父类继续隔离标量RM并保留原STA0已知bug排除。
class tc_vector_lifecycle_known_sta0_no_rm extends tc_vector_lifecycle_known_sta0_exclusion;
    `uvm_component_utils(tc_vector_lifecycle_known_sta0_no_rm)
    function new(string name = "tc_vector_lifecycle_known_sta0_no_rm", uvm_component parent = null);
        super.new(name, parent);
    endfunction
    virtual function void build_phase(uvm_phase phase);
        uvm_factory::get().set_type_override_by_type(
            memblock_vector_rm::get_type(), memblock_vector_regression_no_rm::get_type());
        super.build_phase(phase);
    endfunction
    // 启动前核对实际拓扑，防止把生产RM误启或错误factory覆盖当作无RM回归。
    virtual function void start_of_simulation_phase(uvm_phase phase);
        super.start_of_simulation_phase(phase);
        if (env.vector_rm == null || env.vector_rm.get_type_name() != "memblock_vector_regression_no_rm" ||
            env.rm == null || env.rm.get_type_name() != "memblock_vector_port_rm")
            `uvm_fatal("NO_RM_TOPOLOGY", "explicit no-RM regression topology was not installed")
        `uvm_info("NO_RM_TOPOLOGY", "scalar_compare=NOT_RUN vector_compare=NOT_RUN; framework lifecycle/protocol/timeout checks retained; known STA0 exclusion retained", UVM_NONE)
    endfunction
endclass

// 仅诊断test使用：原hook各调用一次，返回值原样交回driver；只在失败窗口每500拍复制证据。
class memblock_vector_regression_trace_xaction extends memblock_vector_dispatch_xaction;
    `uvm_object_utils(memblock_vector_regression_trace_xaction)
    function new(string name = "memblock_vector_regression_trace_xaction"); super.new(name); endfunction
    // 仅本诊断对象的日志前态；每次complete覆盖，不参与任何调度或等待许可。
    bit scalar_trace_active,scalar_trace_monitor_tried,scalar_trace_raw_seen;
    longint unsigned scalar_trace_sample;
    memblock_uid_t scalar_trace_uid,scalar_trace_baseline_uid;
    int unsigned scalar_trace_pre_age,scalar_trace_post_age,scalar_trace_pre_holds;
    int unsigned scalar_trace_queue,scalar_trace_epoch;
    bit scalar_trace_identity_valid;
    bit [1:0] scalar_trace_fire;
    bit scalar_trace_baseline_valid,scalar_trace_baseline_runtime;
    vector_merge_observer_pkg::vector_merge_observer_monitor scalar_trace_monitor;
    vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_mab_sample_t scalar_trace_last_raw;
    // 抽象职责：仅复制原complete前态；不启用时早退只发生在本helper内。
    function void capture_scalar_trace_before();
        longint unsigned sample_seq;
        scalar_trace_active=0;
        if(!uvm_report_enabled(UVM_HIGH,UVM_INFO,"P4_SCALAR_AGE") || data==null) return;
        sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        if(sample_seq<3340000 || sample_seq>3380000 || data.dispatch_progress.terminal_done_uid!=2900) return;
        scalar_trace_active=1;scalar_trace_sample=sample_seq;
        scalar_trace_uid=data.dispatch_progress.terminal_done_uid;
        scalar_trace_identity_valid=scalar_trace_uid<data.status_by_uid.size();
        if(scalar_trace_identity_valid)
            scalar_trace_identity_valid=data.status_by_uid[scalar_trace_uid]!=null;
        if(scalar_trace_identity_valid)
            scalar_trace_epoch=data.status_by_uid[scalar_trace_uid].dynamic_epoch;
        scalar_trace_pre_age=idle_count;scalar_trace_pre_holds=scalar_diagnostic_holds;
        scalar_trace_fire=memblock_dispatch_fired_mask;
        scalar_trace_queue=data.vector_issue_queue_size();
        scalar_trace_baseline_valid=oldest_progress_baseline_valid;
        scalar_trace_baseline_runtime=oldest_progress_runtime_valid;
        scalar_trace_baseline_uid=oldest_progress_uid;
    endfunction
    // 抽象职责：原finish结算后输出三相年龄和四态实物；所有新增写入仅用于日志。
    function void emit_scalar_trace(input int unsigned finish_pre_age,finish_pre_holds,
        input bit finish_pending);
        longint unsigned sample_seq;
        status_transaction status;
        memblock_later_split_tlb_record later;
        uvm_component found;
        vector_merge_observer_pkg::vector_merge_observer_monitor::scalar_mab_sample_t raw;
        bit changed,have_raw,read_ok;
        memblock_vector_external_response_t response;
        if(!scalar_trace_active) return;
        sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        if(sample_seq!=scalar_trace_sample || !scalar_trace_identity_valid || scalar_trace_uid>=data.status_by_uid.size() ||
           data.status_by_uid[scalar_trace_uid]==null) begin
            `uvm_info("P4_SCALAR_MISSING","sample/status changed across original hooks",UVM_HIGH)
            return;
        end
        status=data.status_by_uid[scalar_trace_uid];
        // 同sample交接只记年龄；不同UID/epoch不得拼接成同一执行的实物证据。
        if(data.dispatch_progress.terminal_done_uid!=scalar_trace_uid ||
           status.dynamic_epoch!=scalar_trace_epoch) begin
            `uvm_info("P4_SCALAR_HANDOFF",$sformatf("sample=%0d saved_uid=%0d saved_epoch=%0d current_uid=%0d saved_uid_current_epoch=%0d age=%0d/%0d/%0d/%0d holds=%0d/%0d/%0d",
                sample_seq,scalar_trace_uid,scalar_trace_epoch,data.dispatch_progress.terminal_done_uid,
                status.dynamic_epoch,scalar_trace_pre_age,scalar_trace_post_age,finish_pre_age,idle_count,
                scalar_trace_pre_holds,finish_pre_holds,scalar_diagnostic_holds),UVM_HIGH)
            `uvm_info("P4_SCALAR_MISSING","identity changed across original hooks; raw/later/pool association suppressed",UVM_HIGH)
            return;
        end
        `uvm_info("P4_SCALAR_AGE",$sformatf("sample=%0d uid=%0d current_uid=%0d epoch=%0d age=%0d/%0d/%0d/%0d holds=%0d/%0d/%0d pending_before_finish=%0b rounds=%0d fire=%0b queue_before=%0d baseline=%0b/%0b/%0d capture=%0b/%0d provider_sample=%0d split_sample=%0d mab_sample=%0d wb=%0b deq=%0b mapped=%0b lq=%0b/%0d head=%0b/%0d terminal=%0b ctrl=%p direct_action=UNKNOWN",
            sample_seq,scalar_trace_uid,data.dispatch_progress.terminal_done_uid,status.dynamic_epoch,
            scalar_trace_pre_age,scalar_trace_post_age,finish_pre_age,idle_count,
            scalar_trace_pre_holds,finish_pre_holds,scalar_diagnostic_holds,finish_pending,
            scalar_diagnostic_wait_rounds,scalar_trace_fire,scalar_trace_queue,scalar_trace_baseline_valid,
            scalar_trace_baseline_runtime,scalar_trace_baseline_uid,
            memblock_sync_pkg::vector_external_capture_valid,memblock_sync_pkg::vector_external_capture_sample,
            data.vector_external_provider==null?0:data.vector_external_provider.published_sample(),
            data.split_observed_sample_seq,memblock_sync_pkg::vector_scalar_mab.sample_seq,
            status.writeback,status.lsq_deq,status.active_lq_mapped,status.lqIdx_flag,status.lqIdx_value,
            memblock_sync_pkg::vector_scalar_lq_head_flag,memblock_sync_pkg::vector_scalar_lq_head_value,
            status.terminal_done,data.latest_ctrl_sample_snapshot),UVM_HIGH)
        if(!scalar_trace_monitor_tried) begin
            scalar_trace_monitor_tried=1;
            found=uvm_top.find("uvm_test_top.env.u_vector_merge_observer.mon");
            if(!$cast(scalar_trace_monitor,found)) scalar_trace_monitor=null;
        end
        have_raw=scalar_trace_monitor!=null;
        if(have_raw) have_raw=scalar_trace_monitor.vif!=null;
        if(!have_raw) begin
            `uvm_info("P4_SCALAR_MISSING","existing observer/vif unavailable; no substitute created",UVM_HIGH)
            return;
        end
        raw.mab_req_valid=scalar_trace_monitor.vif.mon_cb.mab_req_valid;
        raw.mab_isvec=scalar_trace_monitor.vif.mon_cb.mab_isvec;
        raw.mab_rob_flag=scalar_trace_monitor.vif.mon_cb.mab_rob_flag;
        raw.mab_cur_ptr=scalar_trace_monitor.vif.mon_cb.mab_cur_ptr;
        raw.mab_uncache=scalar_trace_monitor.vif.mon_cb.mab_uncache;
        raw.mab_exception=scalar_trace_monitor.vif.mon_cb.mab_exception;
        raw.mab_rob_value=scalar_trace_monitor.vif.mon_cb.mab_rob_value;
        raw.mab_state=scalar_trace_monitor.vif.mon_cb.mab_state;
        raw.mab_original_vaddr=scalar_trace_monitor.vif.mon_cb.mab_original_vaddr;
        raw.mab_response_vaddr=scalar_trace_monitor.vif.mon_cb.mab_response_vaddr;
        raw.mab_response_valid=scalar_trace_monitor.vif.mon_cb.mab_response_valid;
        raw.mab_response_rob_flag=scalar_trace_monitor.vif.mon_cb.mab_response_rob_flag;
        raw.mab_response_nc=scalar_trace_monitor.vif.mon_cb.mab_response_nc;
        raw.mab_response_mmio=scalar_trace_monitor.vif.mon_cb.mab_response_mmio;
        raw.mab_wakeup=scalar_trace_monitor.vif.mon_cb.mab_wakeup;
        raw.mab_response_rob_value=scalar_trace_monitor.vif.mon_cb.mab_response_rob_value;
        raw.mab_causes=scalar_trace_monitor.vif.mon_cb.mab_causes;
        raw.mab_exceptions=scalar_trace_monitor.vif.mon_cb.mab_exceptions;
        raw.mab_trigger=scalar_trace_monitor.vif.mon_cb.mab_trigger;
        raw.mab_handled=scalar_trace_monitor.vif.mon_cb.mab_handled;
        raw.mab_mshr=scalar_trace_monitor.vif.mon_cb.mab_mshr;
        raw.mab_paddr=scalar_trace_monitor.vif.mon_cb.mab_paddr;
        changed=!scalar_trace_raw_seen || raw!==scalar_trace_last_raw;
        if(changed || sample_seq%500==0 ||
           (scalar_trace_monitor.vif.mon_cb.vmab_request_valid===1'b1 &&
            scalar_trace_monitor.vif.mon_cb.vmab_request_ready===1'b1)) begin
            `uvm_info("P4_SCALAR_RAW",$sformatf("sample=%0d uid=%0d raw=%p request=%b/%b rob=%b/%h va=%h fullva=%h request_wakeup=UNAVAILABLE response_selected_wakeup=%b context=%p",
                sample_seq,scalar_trace_uid,raw,scalar_trace_monitor.vif.mon_cb.vmab_request_valid,
                scalar_trace_monitor.vif.mon_cb.vmab_request_ready,
                scalar_trace_monitor.vif.mon_cb.vmab_request_rob_flag,
                scalar_trace_monitor.vif.mon_cb.vmab_request_rob_value,
                scalar_trace_monitor.vif.mon_cb.vmab_request_vaddr,
                scalar_trace_monitor.vif.mon_cb.vmab_request_fullva,
                scalar_trace_monitor.vif.mon_cb.vmab_response_wakeup_selected,status.first_split_access),UVM_HIGH)
            later=null;
            if(data.later_split_tlb_record_by_uid.exists(scalar_trace_uid))
                later=data.later_split_tlb_record_by_uid[scalar_trace_uid];
            if(later!=null)
                `uvm_info("P4_SCALAR_LATER",$sformatf("sample=%0d uid=%0d owner_uid=%0d epoch=%0d rob=%p va=%h vpn=%h s2=%0d state=%0d hit=%0b split=%0d lu1=%0d ptw=%0d l2=%0d token=%0d response=%0d generation=%0d mab_response=%0d/%h/%0b/%0b/%0b",
                    sample_seq,scalar_trace_uid,later.uid,later.dynamic_epoch,later.rob_key,later.split_vaddr,
                    later.split_vpn,later.s2xlate,later.state,later.issue_hit,later.split_fire_sample_seq,
                    later.lu1_request_sample_seq,later.lu1_ptw_sample_seq,later.l2_request_sample_seq,
                    later.response_token,later.response_sample_seq,later.entry_generation,
                    later.mabuf_response_sample_seq,later.mabuf_response_vaddr,later.mabuf_response_nc,
                    later.mabuf_response_mmio,later.mabuf_response_need_replay),UVM_HIGH)
            else `uvm_info("P4_SCALAR_LATER",$sformatf("sample=%0d uid=%0d exists_nonnull=0",sample_seq,scalar_trace_uid),UVM_HIGH)
        end
        // 固定16项池快照没有请求归属结论；必须另核实际handled响应才能关联。
        if(sample_seq%500==0 || raw.mab_response_valid===1'b1) begin
            for(int unsigned source=0;source<16;source++) begin
                response='0;read_ok=0;
                if(data.vector_external_provider!=null)
                    read_ok=data.vector_external_provider.read_source(source,response);
                `uvm_info("P4_SCALAR_POOL",$sformatf("sample=%0d uid=%0d source=%0d ownership=UNPROVEN mshr=%p internal_a=%p external_a=%p read=%0b response=%p",
                    sample_seq,scalar_trace_uid,source,memblock_sync_pkg::vector_mshr_validity[source],
                    memblock_sync_pkg::vector_internal_a[source],memblock_sync_pkg::vector_external_a[source],
                    read_ok,response),UVM_HIGH)
            end
        end
        scalar_trace_raw_seen=1;scalar_trace_last_raw=raw;
    endfunction
    // 两个phase各自保存日志去重基线；首次或变化时更新，仅控制打印。
    // 不写执行状态/诊断资格，0为原sample后，1为原finish后。
    bit mab_trace_seen[2],mab_trace_pending[2],mab_trace_action_valid[2];
    internal_age_action_e mab_trace_action[2];
    memblock_sync_pkg::vector_external_a_t mab_trace_receipt[2];
    longint unsigned mab_trace_last_output[2];
    function void trace_mab_age(input bit phase,input int unsigned old_age,
        input bit context_pending,input memblock_uid_t context_uid,
        input int unsigned context_epoch,input longint unsigned context_sample,
        input internal_age_action_e scheduled_action);
        longint unsigned sample_seq;
        memblock_vector_runtime rt;
        memblock_sync_pkg::vector_external_a_t receipt;
        bit action_valid,changed;
        sample_seq=memblock_sync_pkg::peek_current_dut_global_sample();
        if(sample_seq<1049400 || sample_seq>1056500 ||
           data.dispatch_progress.terminal_done_uid!=1002 ||
           !data.vec_runtime_table.exists(1002) || data.vec_runtime_table[1002]==null) return;
        rt=data.vec_runtime_table[1002];
        if(rt.dynamic_epoch!=2) return;
        receipt=memblock_sync_pkg::vector_internal_a[3];
        action_valid=context_pending && context_uid==1002 && context_epoch==2 && context_sample==sample_seq;
        changed=!mab_trace_seen[phase] || receipt!=mab_trace_receipt[phase] ||
            context_pending!=mab_trace_pending[phase] || action_valid!=mab_trace_action_valid[phase] ||
            (action_valid && scheduled_action!=mab_trace_action[phase]);
        if(mab_trace_last_output[phase]!=sample_seq &&
           (changed || sample_seq%500==0 || (old_age>0 && idle_count==0))) begin
            `uvm_info("P4_MAB_AGE",$sformatf("phase=%0d sample=%0d uid=1002 epoch=2 age=%0d/%0d baseline=%0b/%0d/%0d settled=%0d context_pending=%0b context=%0d/%0d/%0d scheduled_action_valid=%0b scheduled_action=%0d direct_action_known=0 post_pending=%0b latest_a=%0d published=%0b/%0d lane_capture=%0b mshr3=%p internal_a3=%p external_a3=%p mab=%p",
                phase,sample_seq,old_age,idle_count,internal_progress_baseline_valid,
                internal_progress_uid,internal_progress_epoch,internal_progress_settled_sample,
                context_pending,context_uid,context_epoch,context_sample,action_valid,scheduled_action,
                internal_diagnostic_pending,memblock_sync_pkg::vector_latest_internal_a_sample,
                memblock_sync_pkg::vector_external_capture_valid,memblock_sync_pkg::vector_external_capture_sample,
                memblock_sync_pkg::vector_lane_capture_current(sample_seq),
                memblock_sync_pkg::vector_mshr_validity[3],receipt,memblock_sync_pkg::vector_external_a[3],
                memblock_sync_pkg::vector_mab),UVM_HIGH)
            if(data.main_table_by_uid.size()>1002 && data.main_table_by_uid[1002]!=null &&
               data.main_table_by_uid[1002].vec_table!=null && rt.uop.size()>0 &&
               rt.load_flow_allocation.size()>0 && rt.load_flow_budget.size()>0 &&
               rt.external_key_count.size()>0) begin
                `uvm_info("P4_MAB_STATIC",$sformatf("phase=%0d sample=%0d base=%h static=%p data0=%p allocation0=%p budget0=%0d keys0=%0d",
                    phase,sample_seq,data.main_table_by_uid[1002].src_0,
                    data.main_table_by_uid[1002].vec_table.static_cfg,rt.uop[0],rt.load_flow_allocation[0],
                    rt.load_flow_budget[0],rt.external_key_count[0]),UVM_HIGH)
            end else begin
                `uvm_info("P4_MAB_STATIC","missing layout evidence",UVM_HIGH)
            end
            mab_trace_last_output[phase]=sample_seq;
        end
        mab_trace_seen[phase]=1;mab_trace_receipt[phase]=receipt;
        mab_trace_action_valid[phase]=action_valid;mab_trace_action[phase]=scheduled_action;
        mab_trace_pending[phase]=context_pending;
    endfunction
    // 原hook各执行一次；不另调progress/WAIT，不新添时间控制或随机调用。
    virtual function void dispatch_sample_complete();
        int unsigned old_age;
        capture_scalar_trace_before();
        old_age=idle_count;
        super.dispatch_sample_complete();
        if(scalar_trace_active) scalar_trace_post_age=idle_count;
        trace_mab_age(0,old_age,internal_diagnostic_pending,internal_pending_uid,
            internal_pending_epoch,internal_pending_sample,internal_pending_action);
    endfunction
    // 仅目标失败窗口补齐实际资源账本；所有map读取先exists，不重新求WAIT。
    bit partial_trace_active;
    function void trace_partial_capacity(input memblock_uid_t uid,
        input int unsigned epoch,input longint unsigned sample_seq);
        memblock_vector_runtime rt;
        memblock_lq_map_key_t key;
        bit scalar_exists,vector_exists,deleted_exists;
        if(sample_seq%1000!=0 && idle_count!=5999 && idle_count!=6000) return;
        if(data==null || data.dispatch_progress.terminal_done_uid!=uid ||
           memblock_sync_pkg::peek_current_dut_global_sample()!=sample_seq ||
           !data.vec_runtime_table.exists(uid) || data.vec_runtime_table[uid]==null ||
           scheduler==null || scheduler.lsq==null) begin
            `uvm_info("P4_PARTIAL_MISSING","context/runtime/lsq changed before read-only snapshot",UVM_HIGH)
            return;
        end
        rt=data.vec_runtime_table[uid];
        if(rt.dynamic_epoch!=epoch || rt.data_uop_num==0 || rt.data_uop_num>8 ||
           rt.enqueued_count==0 || rt.enqueued_count>=rt.data_uop_num ||
           rt.range_size==0 || rt.range_size>MEMBLOCK_DUT_MAX_LS_ELEM ||
           rt.uop.size()!=rt.data_uop_num || rt.load_flow_allocation.size()!=rt.data_uop_num ||
           rt.load_flow_budget.size()!=rt.data_uop_num || rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
           rt.load_flow_completed.size()!=rt.data_uop_num || rt.external_key_count.size()!=rt.data_uop_num ||
           rt.external_completed_count.size()!=rt.data_uop_num || rt.external_diagnostic_invalid.size()!=rt.data_uop_num ||
           rt.last_handled_miss_key.size()!=rt.data_uop_num || rt.last_completed_load_flow.size()!=rt.data_uop_num ||
           scheduler.lsq.lq_enq_ptr.value>=MEMBLOCK_LQ_SIZE || scheduler.lsq.lq_deq_ptr.value>=MEMBLOCK_LQ_SIZE) begin
            `uvm_info("P4_PARTIAL_MISSING",$sformatf("sample=%0d uid=%0d epoch/shape/array/pointer bounds invalid",sample_seq,uid),UVM_HIGH)
            return;
        end
        `uvm_info("P4_PARTIAL_CONTEXT",$sformatf("sample=%0d uid=%0d epoch=%0d saved_pending=1 age=%0d holds=%0d rounds=%0d outstanding=%0d completed_flow=%0d completed_keys=%0d dependencies=%0d prefix=%0d data=%0d range=%0d free=%0d credit=%0d shadow_sample=%0d capture_valid=%0b capture_sample=%0d scalar_owners=%0d vector_owners=%0d deleted_owners=%0d enq=%p deq=%p",
            sample_seq,uid,epoch,idle_count,partial_diagnostic_holds,partial_diagnostic_wait_rounds,
            rt.outstanding_count,rt.completed_load_flow_count,rt.completed_load_flow_keys.num(),
            rt.external_dependencies.num(),rt.enqueued_count,rt.data_uop_num,rt.range_size,
            scheduler.lsq.lq_free_count,scheduler.lsq.shadow_lq_credit,scheduler.lsq.shadow_last_sample_seq,
            memblock_sync_pkg::vector_external_capture_valid,memblock_sync_pkg::vector_external_capture_sample,
            data.uid_by_lq.num(),data.vec_range_owner_by_lq.num(),data.redirect_deleted_lq_owner_by_key.num(),
            scheduler.lsq.lq_enq_ptr,scheduler.lsq.lq_deq_ptr),UVM_HIGH)
        for(int unsigned i=0;i<rt.data_uop_num;i++)
            `uvm_info("P4_PARTIAL_DATA",$sformatf("sample=%0d uid=%0d idx=%0d uop=%p allocation=%p budget_valid=%0b budget=%0d completed=%0d keys=%0d external_completed=%0d invalid=%0b last_miss_key=%s last_completed_sample=%0d",
                sample_seq,uid,i,rt.uop[i],rt.load_flow_allocation[i],rt.load_flow_budget_valid[i],
                rt.load_flow_budget[i],rt.load_flow_completed[i],rt.external_key_count[i],
                rt.external_completed_count[i],rt.external_diagnostic_invalid[i],rt.last_handled_miss_key[i],
                rt.last_completed_load_flow[i].sample_seq),UVM_HIGH)
        if(data.vec_range_owner_by_lq.num()>MEMBLOCK_LQ_SIZE) begin
            `uvm_info("P4_PARTIAL_MISSING","owner map exceeds physical bound; no traversal",UVM_HIGH)
            return;
        end
        foreach(data.vec_range_owner_by_lq[k])
            `uvm_info("P4_PARTIAL_OWNER",$sformatf("sample=%0d uid=%0d key=%0h owner=%p",sample_seq,uid,k,
                data.vec_range_owner_by_lq[k]),UVM_HIGH)
        for(int unsigned offset=0;offset<rt.range_size;offset++) begin
            key=rob_order_util::lq_to_map_key(scheduler.lsq.advance_lq_key(scheduler.lsq.lq_enq_ptr,offset));
            scalar_exists=data.uid_by_lq.exists(key);
            vector_exists=data.vec_range_owner_by_lq.exists(key);
            deleted_exists=data.redirect_deleted_lq_owner_by_key.exists(key);
            `uvm_info("P4_PARTIAL_NEXT",$sformatf("sample=%0d uid=%0d offset=%0d key=%0h scalar=%0b vector=%0b deleted=%0b",
                sample_seq,uid,offset,key,scalar_exists,vector_exists,deleted_exists),UVM_HIGH)
        end
    endfunction
    virtual task dispatch_finish_sample_diagnostic();
        int unsigned old_age,context_epoch;
        bit context_pending;
        memblock_uid_t context_uid;
        longint unsigned context_sample;
        internal_age_action_e scheduled_action;
        uvm_report_object partial_reporter;
        uvm_report_handler partial_handler;
        uvm_id_verbosities_array partial_pool;
        string partial_id="VEC_PARTIAL_PROOF_EVIDENCE";
        bit partial_context,temporary_enabled,old_container_exists,old_id_exists,restore_ok;
        int unsigned partial_epoch;
        int old_value,old_effective;
        memblock_uid_t partial_uid;
        longint unsigned partial_sample;
        int unsigned scalar_finish_age,scalar_finish_holds;
        bit scalar_finish_pending;
        scalar_finish_age=idle_count;scalar_finish_holds=scalar_diagnostic_holds;
        scalar_finish_pending=scalar_diagnostic_pending;
        old_age=idle_count;context_pending=internal_diagnostic_pending;
        context_uid=internal_pending_uid;context_epoch=internal_pending_epoch;
        context_sample=internal_pending_sample;scheduled_action=internal_pending_action;
        // 保存pending上下文；父类会清pending，不能据此跳过恢复。
        partial_context=0;temporary_enabled=0;
        partial_sample=partial_diagnostic_sample;
        partial_uid=data.dispatch_progress.terminal_done_uid;
        if(partial_diagnostic_pending && partial_uid==1555 &&
           partial_sample>=1649400 && partial_sample<=1655500 &&
           data.vec_runtime_table.exists(partial_uid) && data.vec_runtime_table[partial_uid]!=null) begin
            partial_epoch=data.vec_runtime_table[partial_uid].dynamic_epoch;
            partial_context=partial_epoch==0;
        end
        if(partial_context) begin
            partial_reporter=uvm_get_report_object();
            if(!partial_trace_active && get_sequencer()!=null && partial_reporter==get_sequencer() &&
               partial_reporter.get_full_name()=="uvm_test_top.env.u_vecissue_agent_agent.sqr") begin
                partial_handler=partial_reporter.get_report_handler();
                if(partial_handler!=null) begin
                    old_effective=partial_reporter.get_report_verbosity_level(UVM_INFO,partial_id);
                    old_container_exists=partial_handler.severity_id_verbosities.exists(UVM_INFO);
                    if(old_container_exists) partial_pool=partial_handler.severity_id_verbosities[UVM_INFO];
                    if(!old_container_exists || partial_pool!=null) begin
                        old_id_exists=0;
                        if(old_container_exists) old_id_exists=partial_pool.exists(partial_id);
                        if(old_id_exists) old_value=partial_pool.get(partial_id);
                        partial_reporter.set_report_severity_id_verbosity(UVM_INFO,partial_id,UVM_DEBUG);
                        partial_pool=partial_handler.severity_id_verbosities[UVM_INFO];
                        partial_trace_active=1;temporary_enabled=1;
                        `uvm_info("P4_PARTIAL_REPORT_CONFIG",$sformatf("OPEN sample=%0d uid=%0d reporter=%s container_existed=%0b id_existed=%0b effective_before=%0d effective_now=%0d",
                            partial_sample,partial_uid,partial_reporter.get_full_name(),old_container_exists,old_id_exists,
                            old_effective,partial_reporter.get_report_verbosity_level(UVM_INFO,partial_id)),UVM_HIGH)
                    end
                end
            end
            if(!temporary_enabled)
                `uvm_info("P4_PARTIAL_MISSING","reporter/handler/pool/reentry prevented temporary diagnostic",UVM_HIGH)
        end
        // 原hook只执行一次；它含NBA/#0，reporter共享区间不是原子区间。
        super.dispatch_finish_sample_diagnostic();
        if(temporary_enabled) begin
            restore_ok=uvm_get_report_object()==partial_reporter &&
                partial_reporter.get_report_handler()==partial_handler;
            if(restore_ok) restore_ok=partial_handler.severity_id_verbosities.exists(UVM_INFO);
            if(restore_ok) restore_ok=partial_handler.severity_id_verbosities[UVM_INFO]==partial_pool;
            if(restore_ok) restore_ok=partial_pool.exists(partial_id);
            if(restore_ok) restore_ok=partial_pool.get(partial_id)==UVM_DEBUG;
            if(restore_ok) begin
                if(old_id_exists) partial_pool.add(partial_id,old_value);
                else partial_pool.delete(partial_id);
                if(!old_container_exists && partial_pool.num()==0)
                    partial_handler.severity_id_verbosities.delete(UVM_INFO);
                `uvm_info("P4_PARTIAL_REPORT_CONFIG",$sformatf("CLOSE sample=%0d uid=%0d restored=1 container_exists=%0b id_exists=%0b effective=%0d effective_before=%0d",
                    partial_sample,partial_uid,partial_handler.severity_id_verbosities.exists(UVM_INFO),
                    partial_pool.exists(partial_id),partial_reporter.get_report_verbosity_level(UVM_INFO,partial_id),old_effective),UVM_HIGH)
            end else
                `uvm_info("P4_PARTIAL_MISSING","report configuration changed externally; not overwriting",UVM_HIGH)
            partial_trace_active=0;
        end
        trace_mab_age(1,old_age,context_pending,context_uid,context_epoch,context_sample,scheduled_action);
        if(partial_context) trace_partial_capacity(partial_uid,partial_epoch,partial_sample);
        emit_scalar_trace(scalar_finish_age,scalar_finish_holds,scalar_finish_pending);
    endtask
    // UID3180专用只读诊断：实例初值为空；只在固定失败窗口设置，生命周期随本对象结束。
    // 路径可见缓存不参与功能判断；三份前态只控制打印，不能提供WAIT或进展许可。
    bit element_hdl_initialized,element_monitor_tried,element_target_present;
    bit element_seen[3],element_visible[3][85];
    longint unsigned element_last_sample;
    string element_names[85],element_paths[3][85],element_last_snapshot[3];
    int unsigned element_widths[85];
    int element_group_valid[85];
    vector_merge_observer_pkg::vector_merge_observer_monitor element_monitor;

    // 抽象职责：缓存固定硬件路径可见性；缺失不调用read，避免诊断本身制造DPI错误。
    function void init_element_hdl();
        int unsigned visible_count;
        if(element_hdl_initialized) return;
        element_names[0]="io_vecldin_valid"; element_widths[0]=1; element_group_valid[0]=-1;
        element_names[1]="io_vecldin_ready"; element_widths[1]=1; element_group_valid[1]=-1;
        element_names[2]="io_vecldin_bits_uop_robIdx_flag"; element_widths[2]=1; element_group_valid[2]=0;
        element_names[3]="io_vecldin_bits_uop_robIdx_value"; element_widths[3]=8; element_group_valid[3]=0;
        element_names[4]="io_vecldin_bits_uop_pdest"; element_widths[4]=8; element_group_valid[4]=0;
        element_names[5]="io_vecldin_bits_elemIdx"; element_widths[5]=8; element_group_valid[5]=0;
        element_names[6]="io_vecldin_bits_elemIdxInsideVd"; element_widths[6]=8; element_group_valid[6]=0;
        element_names[7]="io_vecldin_bits_mBIndex"; element_widths[7]=4; element_group_valid[7]=0;
        element_names[8]="io_vecldin_bits_vaddr"; element_widths[8]=64; element_group_valid[8]=0;
        element_names[9]="s0_valid"; element_widths[9]=1; element_group_valid[9]=-1;
        element_names[10]="s0_fire"; element_widths[10]=1; element_group_valid[10]=-1;
        element_names[11]="s1_valid"; element_widths[11]=1; element_group_valid[11]=-1;
        element_names[12]="s1_fire"; element_widths[12]=1; element_group_valid[12]=-1;
        element_names[13]="s1_in_r_uop_robIdx_flag"; element_widths[13]=1; element_group_valid[13]=11;
        element_names[14]="s1_in_r_uop_robIdx_value"; element_widths[14]=8; element_group_valid[14]=11;
        element_names[15]="s1_in_r_uop_pdest"; element_widths[15]=8; element_group_valid[15]=11;
        element_names[16]="s1_in_r_isvec"; element_widths[16]=1; element_group_valid[16]=11;
        element_names[17]="s1_in_r_elemIdx"; element_widths[17]=8; element_group_valid[17]=11;
        element_names[18]="s1_in_r_elemIdxInsideVd"; element_widths[18]=8; element_group_valid[18]=11;
        element_names[19]="s1_in_r_mbIndex"; element_widths[19]=4; element_group_valid[19]=11;
        element_names[20]="s1_in_r_vaddr"; element_widths[20]=50; element_group_valid[20]=11;
        element_names[21]="s1_tlb_miss"; element_widths[21]=1; element_group_valid[21]=11;
        element_names[22]="s2_valid"; element_widths[22]=1; element_group_valid[22]=-1;
        element_names[23]="s2_fire"; element_widths[23]=1; element_group_valid[23]=-1;
        element_names[24]="s2_in_r_uop_robIdx_flag"; element_widths[24]=1; element_group_valid[24]=22;
        element_names[25]="s2_in_r_uop_robIdx_value"; element_widths[25]=8; element_group_valid[25]=22;
        element_names[26]="s2_in_r_uop_pdest"; element_widths[26]=8; element_group_valid[26]=22;
        element_names[27]="s2_in_r_isvec"; element_widths[27]=1; element_group_valid[27]=22;
        element_names[28]="s2_in_r_elemIdx"; element_widths[28]=8; element_group_valid[28]=22;
        element_names[29]="s2_in_r_elemIdxInsideVd"; element_widths[29]=8; element_group_valid[29]=22;
        element_names[30]="s2_in_r_mbIndex"; element_widths[30]=4; element_group_valid[30]=22;
        element_names[31]="s2_in_r_vaddr"; element_widths[31]=50; element_group_valid[31]=22;
        element_names[32]="s2_in_r_tlbMiss"; element_widths[32]=1; element_group_valid[32]=22;
        element_names[33]="s3_valid_last_REG"; element_widths[33]=1; element_group_valid[33]=-1;
        element_names[34]="s3_in_uop_robIdx_flag"; element_widths[34]=1; element_group_valid[34]=33;
        element_names[35]="s3_in_uop_robIdx_value"; element_widths[35]=8; element_group_valid[35]=33;
        element_names[36]="s3_in_uop_pdest"; element_widths[36]=8; element_group_valid[36]=33;
        element_names[37]="s3_in_isvec"; element_widths[37]=1; element_group_valid[37]=33;
        element_names[38]="s3_in_elemIdx"; element_widths[38]=8; element_group_valid[38]=33;
        element_names[39]="s3_in_elemIdxInsideVd"; element_widths[39]=8; element_group_valid[39]=33;
        element_names[40]="s3_in_mbIndex"; element_widths[40]=4; element_group_valid[40]=33;
        element_names[41]="s3_in_vaddr"; element_widths[41]=50; element_group_valid[41]=33;
        element_names[42]="s3_fast_rep"; element_widths[42]=1; element_group_valid[42]=33;
        element_names[43]="io_fast_rep_out_valid"; element_widths[43]=1; element_group_valid[43]=-1;
        element_names[44]="io_replay_valid"; element_widths[44]=1; element_group_valid[44]=-1;
        element_names[45]="io_vecldout_valid"; element_widths[45]=1; element_group_valid[45]=-1;
        element_names[46]="io_lsq_ldin_valid"; element_widths[46]=1; element_group_valid[46]=-1;
        element_names[47]="io_tlb_req_valid"; element_widths[47]=1; element_group_valid[47]=-1;
        element_names[48]="io_tlb_req_bits_vaddr"; element_widths[48]=50; element_group_valid[48]=47;
        element_names[49]="io_tlb_resp_valid"; element_widths[49]=1; element_group_valid[49]=-1;
        element_names[50]="io_tlb_resp_bits_miss"; element_widths[50]=1; element_group_valid[50]=49;
        element_names[51]="io_tlb_resp_bits_fastMiss"; element_widths[51]=1; element_group_valid[51]=49;
        element_names[52]="io_lsq_ldin_bits_rep_info_cause_0"; element_widths[52]=1; element_group_valid[52]=46;
        element_names[53]="io_lsq_ldin_bits_rep_info_cause_1"; element_widths[53]=1; element_group_valid[53]=46;
        element_names[54]="io_lsq_ldin_bits_rep_info_cause_2"; element_widths[54]=1; element_group_valid[54]=46;
        element_names[55]="io_lsq_ldin_bits_rep_info_cause_3"; element_widths[55]=1; element_group_valid[55]=46;
        element_names[56]="io_lsq_ldin_bits_rep_info_cause_4"; element_widths[56]=1; element_group_valid[56]=46;
        element_names[57]="io_lsq_ldin_bits_rep_info_cause_5"; element_widths[57]=1; element_group_valid[57]=46;
        element_names[58]="io_lsq_ldin_bits_rep_info_cause_6"; element_widths[58]=1; element_group_valid[58]=46;
        element_names[59]="io_lsq_ldin_bits_rep_info_cause_7"; element_widths[59]=1; element_group_valid[59]=46;
        element_names[60]="io_lsq_ldin_bits_rep_info_cause_8"; element_widths[60]=1; element_group_valid[60]=46;
        element_names[61]="io_lsq_ldin_bits_rep_info_cause_9"; element_widths[61]=1; element_group_valid[61]=46;
        element_names[62]="io_lsq_ldin_bits_rep_info_cause_10"; element_widths[62]=1; element_group_valid[62]=46;
        element_names[63]="io_replay_ready"; element_widths[63]=1; element_group_valid[63]=-1;
        element_names[64]="io_replay_bits_isvec"; element_widths[64]=1; element_group_valid[64]=44;
        element_names[65]="io_replay_bits_uop_robIdx_flag"; element_widths[65]=1; element_group_valid[65]=44;
        element_names[66]="io_replay_bits_uop_robIdx_value"; element_widths[66]=8; element_group_valid[66]=44;
        element_names[67]="io_replay_bits_uop_pdest"; element_widths[67]=8; element_group_valid[67]=44;
        element_names[68]="io_replay_bits_elemIdx"; element_widths[68]=8; element_group_valid[68]=44;
        element_names[69]="io_replay_bits_elemIdxInsideVd"; element_widths[69]=8; element_group_valid[69]=44;
        element_names[70]="io_replay_bits_mbIndex"; element_widths[70]=4; element_group_valid[70]=44;
        element_names[71]="io_replay_bits_vaddr"; element_widths[71]=50; element_group_valid[71]=44;
        element_names[72]="io_fast_rep_in_valid"; element_widths[72]=1; element_group_valid[72]=-1;
        element_names[73]="io_fast_rep_in_bits_isvec"; element_widths[73]=1; element_group_valid[73]=72;
        element_names[74]="io_fast_rep_in_bits_uop_robIdx_flag"; element_widths[74]=1; element_group_valid[74]=72;
        element_names[75]="io_fast_rep_in_bits_uop_robIdx_value"; element_widths[75]=8; element_group_valid[75]=72;
        element_names[76]="io_fast_rep_in_bits_uop_pdest"; element_widths[76]=8; element_group_valid[76]=72;
        element_names[77]="io_fast_rep_in_bits_elemIdx"; element_widths[77]=8; element_group_valid[77]=72;
        element_names[78]="io_fast_rep_in_bits_elemIdxInsideVd"; element_widths[78]=8; element_group_valid[78]=72;
        element_names[79]="io_fast_rep_in_bits_mbIndex"; element_widths[79]=4; element_group_valid[79]=72;
        element_names[80]="io_fast_rep_in_bits_vaddr"; element_widths[80]=50; element_group_valid[80]=72;
        element_names[81]="io_tlb_req_bits_debug_robIdx_flag"; element_widths[81]=1; element_group_valid[81]=47;
        element_names[82]="io_tlb_req_bits_debug_robIdx_value"; element_widths[82]=8; element_group_valid[82]=47;
        element_names[83]="io_tlb_req_bits_kill"; element_widths[83]=1; element_group_valid[83]=47;
        element_names[84]="io_tlb_req_kill"; element_widths[84]=1; element_group_valid[84]=-1;
        for(int unsigned unit=0;unit<3;unit++) begin
            visible_count=0;
            for(int unsigned field=0;field<85;field++) begin
                element_paths[unit][field]=$sformatf("top_tb.U_MEMBLOCK.inner_LoadUnit_%0d.%s",unit,element_names[field]);
                element_visible[unit][field]=uvm_hdl_check_path(element_paths[unit][field]);
                if(element_visible[unit][field]) visible_count++;
                else `uvm_info("P4_ELEMENT_VISIBILITY",$sformatf("READ_MISSING unit=%0d field=%0d path=%s",unit,field,element_paths[unit][field]),UVM_NONE)
            end
            `uvm_info("P4_ELEMENT_VISIBILITY",$sformatf("unit=%0d visible=%0d total=85 fast_rep_in_ready=UNAVAILABLE",unit,visible_count),UVM_NONE)
        end
        element_hdl_initialized=1;
    endfunction

    // 抽象职责：读取已预检字段，保留真实位宽内X/Z；意外DPI错误保持原等级。
    function bit read_element_hdl(input int unsigned unit,field,output logic [63:0] value);
        uvm_hdl_data_t wide_value;
        value='x;
        if(unit>=3 || field>=85) return 0;
        if(!element_visible[unit][field]) return 0;
        if(!uvm_hdl_read(element_paths[unit][field],wide_value)) return 0;
        value=wide_value[63:0];
        for(int unsigned i=element_widths[field];i<64;i++) value[i]=0;
        return 1;
    endfunction

    // 抽象职责：复制三路执行流水；事件标志仅保留重复日志，不影响任何功能状态。
    function void capture_element_live(output string snapshot,output bit event_seen);
        logic [63:0] value[85];
        bit ok[85];
        int group_idx;
        snapshot="";event_seen=0;
        for(int unsigned unit=0;unit<3;unit++) begin
            for(int unsigned field=0;field<85;field++) ok[field]=read_element_hdl(unit,field,value[field]);
            event_seen |= (ok[0] && ok[1] && value[0]===64'd1 && value[1]===64'd1) ||
                (ok[44] && ok[63] && value[44]===64'd1 && value[63]===64'd1) ||
                (ok[10] && value[10]===64'd1) || (ok[12] && value[12]===64'd1) ||
                (ok[23] && value[23]===64'd1) || (ok[72] && value[72]===64'd1) ||
                (ok[43] && value[43]===64'd1) || (ok[45] && value[45]===64'd1) ||
                (ok[46] && value[46]===64'd1);
            snapshot={snapshot,$sformatf(" unit=%0d{",unit)};
            for(int unsigned field=0;field<85;field++) begin
                group_idx=element_group_valid[field];
                if(group_idx>=0 && ok[group_idx] && value[group_idx]===64'd0 && ok[field])
                    value[field]=0; // payload_valid=0时显示归零，缺失位仍独立保留。
                if(ok[field]) snapshot={snapshot,$sformatf(" %s=%h",element_names[field],value[field])};
                else snapshot={snapshot,$sformatf(" %s=READ_MISSING",element_names[field])};
            end
            snapshot={snapshot," } payload_rule=valid0_payload0_validXZ_preserved"};
        end
    endfunction

    // 抽象职责：复制已有observer的前沿采样；不读取队列，不发布capture，不查找sequencer。
    function void capture_element_mon(output string snapshot,output bit event_seen);
        uvm_component found;
        snapshot="MISSING_OBSERVER";event_seen=0;
        if(!element_monitor_tried) begin
            element_monitor_tried=1;
            found=uvm_top.find("uvm_test_top.env.u_vector_merge_observer.mon");
            if(!$cast(element_monitor,found)) element_monitor=null;
        end
        if(element_monitor==null) return;
        if(element_monitor.vif==null) return;
        snapshot="";
        for(int unsigned lane=0;lane<2;lane++) begin
            snapshot={snapshot,$sformatf(" request%0d=%b/%b",lane,
                element_monitor.vif.mon_cb.request_valid[lane],element_monitor.vif.mon_cb.request_ready[lane])};
            if(element_monitor.vif.mon_cb.request_valid[lane]!==1'b0)
                snapshot={snapshot,$sformatf("{rob=%b/%h pdest=%h elem=%h inside=%h slot=%h va=%h mask=%h offset=%h}",
                    element_monitor.vif.mon_cb.request_rob_flag[lane],element_monitor.vif.mon_cb.request_rob_value[lane],
                    element_monitor.vif.mon_cb.request_pdest[lane],element_monitor.vif.mon_cb.request_elem[lane],
                    element_monitor.vif.mon_cb.request_inside[lane],element_monitor.vif.mon_cb.request_slot[lane],
                    element_monitor.vif.mon_cb.request_vaddr[lane],element_monitor.vif.mon_cb.request_mask[lane],
                    element_monitor.vif.mon_cb.request_offset[lane])};
            event_seen |= element_monitor.vif.mon_cb.request_valid[lane]===1'b1 &&
                element_monitor.vif.mon_cb.request_ready[lane]===1'b1;
        end
        for(int unsigned port_id=0;port_id<3;port_id++) begin
            snapshot={snapshot,$sformatf(" miss%0d=%b",port_id,element_monitor.vif.mon_cb.miss_valid[port_id])};
            if(element_monitor.vif.mon_cb.miss_valid[port_id]!==1'b0)
                snapshot={snapshot,$sformatf("{isvec=%b rob=%b/%h elem=%h inside=%h slot=%h va=%h mask=%h offset=%h handled=%b mshr=%h cause=%b}",
                    element_monitor.vif.mon_cb.miss_isvec[port_id],element_monitor.vif.mon_cb.miss_rob_flag[port_id],
                    element_monitor.vif.mon_cb.miss_rob_value[port_id],element_monitor.vif.mon_cb.miss_elem[port_id],
                    element_monitor.vif.mon_cb.miss_inside[port_id],element_monitor.vif.mon_cb.miss_slot[port_id],
                    element_monitor.vif.mon_cb.miss_vaddr[port_id],element_monitor.vif.mon_cb.miss_mask[port_id],
                    element_monitor.vif.mon_cb.miss_offset[port_id],element_monitor.vif.mon_cb.miss_handled[port_id],
                    element_monitor.vif.mon_cb.miss_mshr[port_id],element_monitor.vif.mon_cb.miss_cause[port_id])};
            snapshot={snapshot,$sformatf(" flow%0d=%b",port_id,element_monitor.vif.mon_cb.flow_valid[port_id])};
            if(element_monitor.vif.mon_cb.flow_valid[port_id]!==1'b0)
                snapshot={snapshot,$sformatf("{slot=%h elem=%h inside=%h va=%h mask=%h offset=%h aligned=%h from_mab=%b}",
                    element_monitor.vif.mon_cb.flow_slot[port_id],element_monitor.vif.mon_cb.flow_elem[port_id],
                    element_monitor.vif.mon_cb.flow_inside[port_id],element_monitor.vif.mon_cb.flow_vaddr[port_id],
                    element_monitor.vif.mon_cb.flow_mask[port_id],element_monitor.vif.mon_cb.flow_reg_offset[port_id],
                    element_monitor.vif.mon_cb.flow_aligned[port_id],element_monitor.vif.mon_cb.flow_from_mab[port_id])};
            event_seen |= element_monitor.vif.mon_cb.miss_valid[port_id]===1'b1 ||
                element_monitor.vif.mon_cb.flow_valid[port_id]===1'b1;
        end
    endfunction

    // 抽象职责：复制一个目标runtime的有界DATA0账本；不调用可写getter或等待判据。
    function void capture_element_runtime(input memblock_vector_runtime rt,output string snapshot);
        snapshot="MISSING_RUNTIME_SHAPE";
        if(rt==null) return;
        if(rt.data_uop_num==0 || rt.data_uop_num>8 || rt.uid!=3180 || rt.dynamic_epoch!=0 ||
           rt.rob_key.flag!=1 || rt.rob_key.value!=140) return;
        if(rt.uop.size()!=rt.data_uop_num || rt.load_flow_allocation.size()!=rt.data_uop_num ||
           rt.load_flow_budget.size()!=rt.data_uop_num || rt.load_flow_budget_valid.size()!=rt.data_uop_num ||
           rt.load_flow_completed.size()!=rt.data_uop_num || rt.load_request_receipt_count.size()!=rt.data_uop_num ||
           rt.external_key_count.size()!=rt.data_uop_num || rt.external_completed_count.size()!=rt.data_uop_num ||
           rt.external_diagnostic_invalid.size()!=rt.data_uop_num || rt.last_handled_miss_key.size()!=rt.data_uop_num) return;
        if(rt.load_request_receipts.num()>31*rt.data_uop_num || rt.external_dependencies.num()>31*rt.data_uop_num) return;
        for(int unsigned i=0;i<rt.data_uop_num;i++)
            if(rt.load_request_receipt_count[i]>31 || rt.external_key_count[i]>31 || rt.external_completed_count[i]>31) return;
        snapshot=$sformatf("uid=%0d epoch=%0d rob=%p uop0=%p allocation0=%p budget=%0b/%0d completed=%0d receipts=%0d keys=%0d external_completed=%0d invalid=%0b last_miss_key=%s",
            rt.uid,rt.dynamic_epoch,rt.rob_key,rt.uop[0],rt.load_flow_allocation[0],rt.load_flow_budget_valid[0],
            rt.load_flow_budget[0],rt.load_flow_completed[0],rt.load_request_receipt_count[0],rt.external_key_count[0],
            rt.external_completed_count[0],rt.external_diagnostic_invalid[0],rt.last_handled_miss_key[0]);
        foreach(rt.load_request_receipts[key])
            if(rt.load_request_receipts.exists(key)) begin
                if(rt.load_request_receipts[key].uop_idx==0)
                    snapshot={snapshot,$sformatf(" receipt[%s]=%p",key,rt.load_request_receipts[key])};
            end
        foreach(rt.external_dependencies[key])
            if(rt.external_dependencies.exists(key)) begin
                if(key.len()>=2 && key.substr(0,1)=="0:")
                    snapshot={snapshot,$sformatf(" dependency[%s]=%p",key,rt.external_dependencies[key])};
            end
    endfunction

    // 抽象职责：只在目标窗口输出三个互不混淆的来源；任何早退不影响原父hook。
    function void trace_element_pipeline(input longint unsigned sample_seq);
        memblock_vector_runtime rt;
        string snapshots[3],metadata;
        bit live_event,mon_event,boundary,identity_valid;
        if(sample_seq<3665000 || sample_seq>3675500 || sample_seq==element_last_sample) return;
        element_last_sample=sample_seq;
        boundary=sample_seq==3665000 || sample_seq==3675500 || sample_seq%500==0;
        identity_valid=0;
        if(data!=null) begin
            if(data.status_by_uid.size()>3180 && data.vec_runtime_table.exists(3180)) begin
                if(data.status_by_uid[3180]!=null && data.vec_runtime_table[3180]!=null) begin
                    rt=data.vec_runtime_table[3180];
                    identity_valid=data.status_by_uid[3180].dynamic_epoch==0 && rt.uid==3180 &&
                        rt.dynamic_epoch==0 && rt.rob_key.flag==1 && rt.rob_key.value==140;
                end
            end
        end
        if(!identity_valid) begin
            if(element_target_present || boundary)
                `uvm_info("P4_ELEMENT_MISSING",$sformatf("driver_sample=%0d time=%0t region=RUNTIME_SHARED raw_edge_sample=UNKNOWN uid=3180 identity_valid=0",sample_seq,$time),UVM_NONE)
            element_target_present=0;
            return;
        end
        boundary |= !element_target_present;
        init_element_hdl();
        capture_element_live(snapshots[0],live_event);
        capture_element_mon(snapshots[1],mon_event);
        capture_element_runtime(rt,snapshots[2]);
        metadata=$sformatf("driver_sample=%0d time=%0t raw_edge_sample=UNKNOWN published_capture=%0b/%0d provider_sample=%0d runtime_version=%0d execution_version=%0d",
            sample_seq,$time,memblock_sync_pkg::vector_external_capture_valid,
            memblock_sync_pkg::vector_external_capture_sample,
            data.vector_external_provider==null?0:data.vector_external_provider.published_sample(),
            rt.external_diagnostic_version,rt.external_execution_version);
        for(int unsigned part=0;part<3;part++) begin
            if(boundary || !element_seen[part] || snapshots[part]!=element_last_snapshot[part] ||
               (part==0 && live_event) || (part==1 && mon_event))
                `uvm_info("P4_ELEMENT_CHAIN",$sformatf("%s region=%s %s",metadata,
                    part==0?"LIVE_POST_ANCHOR":(part==1?"MON_CB_PRE_EDGE":"RUNTIME_SHARED"),snapshots[part]),UVM_NONE)
            element_seen[part]=1;element_last_snapshot[part]=snapshots[part];
        end
        element_target_present=1;
    endfunction

    // 只读资源补证私有缓存：首个目标窗口初始化，随诊断对象结束；不提供WAIT或进展。
    bit resource_initialized,resource_target_present,resource_seen[21],resource_visible[21][46];
    bit resource_event[21][46],resource_provider_seen[16];
    longint unsigned resource_last_sample;
    string resource_names[21][46],resource_paths[21][46],resource_labels[21];
    string resource_last_snapshot[21],resource_provider_last[16];
    int unsigned resource_widths[21][46],resource_count[21];
    int resource_valid_index[21][46];

    // 抽象职责：一次性缓存固定666条硬件路径，缺失只输出INFO，不调用read。
    function void init_resource_hdl();
        int unsigned count;
        if(resource_initialized) return;
        resource_count[0]=23;
        resource_names[0][0]="s2_valid"; resource_widths[0][0]=1; resource_valid_index[0][0]=-1; resource_event[0][0]=1;
        resource_names[0][1]="s2_valid_dup"; resource_widths[0][1]=1; resource_valid_index[0][1]=-1; resource_event[0][1]=0;
        resource_names[0][2]="s2_req_cmd"; resource_widths[0][2]=5; resource_valid_index[0][2]=0; resource_event[0][2]=0;
        resource_names[0][3]="s2_req_instrtype"; resource_widths[0][3]=4; resource_valid_index[0][3]=0; resource_event[0][3]=0;
        resource_names[0][4]="s2_paddr"; resource_widths[0][4]=48; resource_valid_index[0][4]=0; resource_event[0][4]=0;
        resource_names[0][5]="s2_vaddr"; resource_widths[0][5]=50; resource_valid_index[0][5]=0; resource_event[0][5]=0;
        resource_names[0][6]="s2_real_way_en"; resource_widths[0][6]=4; resource_valid_index[0][6]=-1; resource_event[0][6]=0;
        resource_names[0][7]="s2_tag_errors"; resource_widths[0][7]=4; resource_valid_index[0][7]=-1; resource_event[0][7]=0;
        resource_names[0][8]="s2_grow_perm_btot"; resource_widths[0][8]=1; resource_valid_index[0][8]=-1; resource_event[0][8]=0;
        resource_names[0][9]="s2_btot_occupy_fail"; resource_widths[0][9]=1; resource_valid_index[0][9]=-1; resource_event[0][9]=0;
        resource_names[0][10]="s2_miss_req_valid_dup"; resource_widths[0][10]=1; resource_valid_index[0][10]=-1; resource_event[0][10]=0;
        resource_names[0][11]="s2_nack_no_mshr"; resource_widths[0][11]=1; resource_valid_index[0][11]=-1; resource_event[0][11]=0;
        resource_names[0][12]="io_miss_req_ready"; resource_widths[0][12]=1; resource_valid_index[0][12]=-1; resource_event[0][12]=0;
        resource_names[0][13]="io_miss_req_bits_cancel_0"; resource_widths[0][13]=1; resource_valid_index[0][13]=-1; resource_event[0][13]=0;
        resource_names[0][14]="io_lsu_s2_kill"; resource_widths[0][14]=1; resource_valid_index[0][14]=-1; resource_event[0][14]=0;
        resource_names[0][15]="io_wbq_block_miss_req"; resource_widths[0][15]=1; resource_valid_index[0][15]=-1; resource_event[0][15]=0;
        resource_names[0][16]="io_occupy_fail"; resource_widths[0][16]=1; resource_valid_index[0][16]=-1; resource_event[0][16]=0;
        resource_names[0][17]="io_lsu_s2_mq_nack"; resource_widths[0][17]=1; resource_valid_index[0][17]=-1; resource_event[0][17]=0;
        resource_names[0][18]="real_miss"; resource_widths[0][18]=1; resource_valid_index[0][18]=-1; resource_event[0][18]=0;
        resource_names[0][19]="io_miss_resp_handled"; resource_widths[0][19]=1; resource_valid_index[0][19]=-1; resource_event[0][19]=0;
        resource_names[0][20]="io_miss_req_valid"; resource_widths[0][20]=1; resource_valid_index[0][20]=-1; resource_event[0][20]=0;
        resource_names[0][21]="io_miss_req_bits_addr"; resource_widths[0][21]=48; resource_valid_index[0][21]=-1; resource_event[0][21]=0;
        resource_names[0][22]="io_miss_req_bits_vaddr"; resource_widths[0][22]=50; resource_valid_index[0][22]=-1; resource_event[0][22]=0;
        resource_count[3]=23;
        resource_names[3][0]="io_in_0_ready"; resource_widths[3][0]=1; resource_valid_index[3][0]=-1; resource_event[3][0]=0;
        resource_names[3][1]="io_in_0_valid"; resource_widths[3][1]=1; resource_valid_index[3][1]=-1; resource_event[3][1]=1;
        resource_names[3][2]="io_in_0_bits_source"; resource_widths[3][2]=4; resource_valid_index[3][2]=-1; resource_event[3][2]=0;
        resource_names[3][3]="io_in_0_bits_addr"; resource_widths[3][3]=48; resource_valid_index[3][3]=-1; resource_event[3][3]=0;
        resource_names[3][4]="io_in_0_bits_vaddr"; resource_widths[3][4]=50; resource_valid_index[3][4]=-1; resource_event[3][4]=0;
        resource_names[3][5]="io_queryMQ_0_ready"; resource_widths[3][5]=1; resource_valid_index[3][5]=-1; resource_event[3][5]=0;
        resource_names[3][6]="io_in_1_ready"; resource_widths[3][6]=1; resource_valid_index[3][6]=-1; resource_event[3][6]=0;
        resource_names[3][7]="io_in_1_valid"; resource_widths[3][7]=1; resource_valid_index[3][7]=-1; resource_event[3][7]=1;
        resource_names[3][8]="io_in_1_bits_source"; resource_widths[3][8]=4; resource_valid_index[3][8]=-1; resource_event[3][8]=0;
        resource_names[3][9]="io_in_1_bits_addr"; resource_widths[3][9]=48; resource_valid_index[3][9]=-1; resource_event[3][9]=0;
        resource_names[3][10]="io_in_1_bits_vaddr"; resource_widths[3][10]=50; resource_valid_index[3][10]=-1; resource_event[3][10]=0;
        resource_names[3][11]="io_queryMQ_1_ready"; resource_widths[3][11]=1; resource_valid_index[3][11]=-1; resource_event[3][11]=0;
        resource_names[3][12]="io_in_2_ready"; resource_widths[3][12]=1; resource_valid_index[3][12]=-1; resource_event[3][12]=0;
        resource_names[3][13]="io_in_2_valid"; resource_widths[3][13]=1; resource_valid_index[3][13]=-1; resource_event[3][13]=1;
        resource_names[3][14]="io_in_2_bits_source"; resource_widths[3][14]=4; resource_valid_index[3][14]=-1; resource_event[3][14]=0;
        resource_names[3][15]="io_in_2_bits_addr"; resource_widths[3][15]=48; resource_valid_index[3][15]=-1; resource_event[3][15]=0;
        resource_names[3][16]="io_in_2_bits_vaddr"; resource_widths[3][16]=50; resource_valid_index[3][16]=-1; resource_event[3][16]=0;
        resource_names[3][17]="io_queryMQ_2_ready"; resource_widths[3][17]=1; resource_valid_index[3][17]=-1; resource_event[3][17]=0;
        resource_names[3][18]="io_in_3_ready"; resource_widths[3][18]=1; resource_valid_index[3][18]=-1; resource_event[3][18]=0;
        resource_names[3][19]="io_in_3_bits_source"; resource_widths[3][19]=4; resource_valid_index[3][19]=-1; resource_event[3][19]=0;
        resource_names[3][20]="io_in_3_bits_addr"; resource_widths[3][20]=48; resource_valid_index[3][20]=-1; resource_event[3][20]=0;
        resource_names[3][21]="io_in_3_bits_vaddr"; resource_widths[3][21]=50; resource_valid_index[3][21]=-1; resource_event[3][21]=0;
        resource_names[3][22]="io_queryMQ_3_ready"; resource_widths[3][22]=1; resource_valid_index[3][22]=-1; resource_event[3][22]=0;
        resource_count[4]=46;
        resource_names[4][0]="io_req_valid"; resource_widths[4][0]=1; resource_valid_index[4][0]=-1; resource_event[4][0]=1;
        resource_names[4][1]="io_req_bits_source"; resource_widths[4][1]=4; resource_valid_index[4][1]=-1; resource_event[4][1]=0;
        resource_names[4][2]="io_req_bits_addr"; resource_widths[4][2]=48; resource_valid_index[4][2]=-1; resource_event[4][2]=0;
        resource_names[4][3]="io_req_bits_vaddr"; resource_widths[4][3]=50; resource_valid_index[4][3]=-1; resource_event[4][3]=0;
        resource_names[4][4]="io_req_bits_cancel"; resource_widths[4][4]=1; resource_valid_index[4][4]=-1; resource_event[4][4]=0;
        resource_names[4][5]="io_resp_id"; resource_widths[4][5]=4; resource_valid_index[4][5]=-1; resource_event[4][5]=0;
        resource_names[4][6]="io_resp_handled"; resource_widths[4][6]=1; resource_valid_index[4][6]=-1; resource_event[4][6]=0;
        resource_names[4][7]="miss_req_pipe_reg_alloc"; resource_widths[4][7]=1; resource_valid_index[4][7]=-1; resource_event[4][7]=0;
        resource_names[4][8]="miss_req_pipe_reg_merge"; resource_widths[4][8]=1; resource_valid_index[4][8]=-1; resource_event[4][8]=0;
        resource_names[4][9]="miss_req_pipe_reg_cancel"; resource_widths[4][9]=1; resource_valid_index[4][9]=-1; resource_event[4][9]=0;
        resource_names[4][10]="miss_req_pipe_reg_req_source"; resource_widths[4][10]=4; resource_valid_index[4][10]=-1; resource_event[4][10]=0;
        resource_names[4][11]="miss_req_pipe_reg_req_addr"; resource_widths[4][11]=48; resource_valid_index[4][11]=-1; resource_event[4][11]=0;
        resource_names[4][12]="miss_req_pipe_reg_req_vaddr"; resource_widths[4][12]=50; resource_valid_index[4][12]=-1; resource_event[4][12]=0;
        resource_names[4][13]="io_mem_acquire_ready"; resource_widths[4][13]=1; resource_valid_index[4][13]=-1; resource_event[4][13]=0;
        resource_names[4][14]="io_mem_acquire_valid"; resource_widths[4][14]=1; resource_valid_index[4][14]=-1; resource_event[4][14]=1;
        resource_names[4][15]="io_mem_acquire_bits_source"; resource_widths[4][15]=6; resource_valid_index[4][15]=-1; resource_event[4][15]=0;
        resource_names[4][16]="io_mem_acquire_bits_address"; resource_widths[4][16]=48; resource_valid_index[4][16]=-1; resource_event[4][16]=0;
        resource_names[4][17]="io_mem_grant_ready"; resource_widths[4][17]=1; resource_valid_index[4][17]=-1; resource_event[4][17]=0;
        resource_names[4][18]="io_mem_grant_valid"; resource_widths[4][18]=1; resource_valid_index[4][18]=-1; resource_event[4][18]=1;
        resource_names[4][19]="io_mem_grant_bits_source"; resource_widths[4][19]=6; resource_valid_index[4][19]=-1; resource_event[4][19]=0;
        resource_names[4][20]="io_mem_grant_bits_sink"; resource_widths[4][20]=10; resource_valid_index[4][20]=-1; resource_event[4][20]=0;
        resource_names[4][21]="io_mem_grant_bits_opcode"; resource_widths[4][21]=4; resource_valid_index[4][21]=-1; resource_event[4][21]=0;
        resource_names[4][22]="io_mem_grant_bits_denied"; resource_widths[4][22]=1; resource_valid_index[4][22]=-1; resource_event[4][22]=0;
        resource_names[4][23]="io_mem_grant_bits_corrupt"; resource_widths[4][23]=1; resource_valid_index[4][23]=-1; resource_event[4][23]=0;
        resource_names[4][24]="io_mem_finish_ready"; resource_widths[4][24]=1; resource_valid_index[4][24]=-1; resource_event[4][24]=0;
        resource_names[4][25]="io_mem_finish_valid"; resource_widths[4][25]=1; resource_valid_index[4][25]=-1; resource_event[4][25]=1;
        resource_names[4][26]="io_mem_finish_bits_sink"; resource_widths[4][26]=10; resource_valid_index[4][26]=-1; resource_event[4][26]=0;
        resource_names[4][27]="io_main_pipe_req_valid"; resource_widths[4][27]=1; resource_valid_index[4][27]=-1; resource_event[4][27]=1;
        resource_names[4][28]="io_main_pipe_req_ready"; resource_widths[4][28]=1; resource_valid_index[4][28]=-1; resource_event[4][28]=0;
        resource_names[4][29]="io_main_pipe_req_bits_miss_id"; resource_widths[4][29]=4; resource_valid_index[4][29]=-1; resource_event[4][29]=0;
        resource_names[4][30]="io_queryMQ_0_req_bits_source"; resource_widths[4][30]=4; resource_valid_index[4][30]=-1; resource_event[4][30]=0;
        resource_names[4][31]="io_queryMQ_0_req_bits_addr"; resource_widths[4][31]=48; resource_valid_index[4][31]=-1; resource_event[4][31]=0;
        resource_names[4][32]="io_queryMQ_0_req_bits_vaddr"; resource_widths[4][32]=50; resource_valid_index[4][32]=-1; resource_event[4][32]=0;
        resource_names[4][33]="io_queryMQ_0_ready"; resource_widths[4][33]=1; resource_valid_index[4][33]=-1; resource_event[4][33]=0;
        resource_names[4][34]="io_queryMQ_1_req_bits_source"; resource_widths[4][34]=4; resource_valid_index[4][34]=-1; resource_event[4][34]=0;
        resource_names[4][35]="io_queryMQ_1_req_bits_addr"; resource_widths[4][35]=48; resource_valid_index[4][35]=-1; resource_event[4][35]=0;
        resource_names[4][36]="io_queryMQ_1_req_bits_vaddr"; resource_widths[4][36]=50; resource_valid_index[4][36]=-1; resource_event[4][36]=0;
        resource_names[4][37]="io_queryMQ_1_ready"; resource_widths[4][37]=1; resource_valid_index[4][37]=-1; resource_event[4][37]=0;
        resource_names[4][38]="io_queryMQ_2_req_bits_source"; resource_widths[4][38]=4; resource_valid_index[4][38]=-1; resource_event[4][38]=0;
        resource_names[4][39]="io_queryMQ_2_req_bits_addr"; resource_widths[4][39]=48; resource_valid_index[4][39]=-1; resource_event[4][39]=0;
        resource_names[4][40]="io_queryMQ_2_req_bits_vaddr"; resource_widths[4][40]=50; resource_valid_index[4][40]=-1; resource_event[4][40]=0;
        resource_names[4][41]="io_queryMQ_2_ready"; resource_widths[4][41]=1; resource_valid_index[4][41]=-1; resource_event[4][41]=0;
        resource_names[4][42]="io_queryMQ_3_req_bits_source"; resource_widths[4][42]=4; resource_valid_index[4][42]=-1; resource_event[4][42]=0;
        resource_names[4][43]="io_queryMQ_3_req_bits_addr"; resource_widths[4][43]=48; resource_valid_index[4][43]=-1; resource_event[4][43]=0;
        resource_names[4][44]="io_queryMQ_3_req_bits_vaddr"; resource_widths[4][44]=50; resource_valid_index[4][44]=-1; resource_event[4][44]=0;
        resource_names[4][45]="io_queryMQ_3_ready"; resource_widths[4][45]=1; resource_valid_index[4][45]=-1; resource_event[4][45]=0;
        resource_count[5]=33;
        resource_names[5][0]="req_valid"; resource_widths[5][0]=1; resource_valid_index[5][0]=-1; resource_event[5][0]=0;
        resource_names[5][1]="req_source"; resource_widths[5][1]=4; resource_valid_index[5][1]=0; resource_event[5][1]=0;
        resource_names[5][2]="req_cmd"; resource_widths[5][2]=5; resource_valid_index[5][2]=0; resource_event[5][2]=0;
        resource_names[5][3]="req_addr"; resource_widths[5][3]=48; resource_valid_index[5][3]=0; resource_event[5][3]=0;
        resource_names[5][4]="req_vaddr"; resource_widths[5][4]=50; resource_valid_index[5][4]=0; resource_event[5][4]=0;
        resource_names[5][5]="req_isBtoT"; resource_widths[5][5]=1; resource_valid_index[5][5]=0; resource_event[5][5]=0;
        resource_names[5][6]="s_acquire"; resource_widths[5][6]=1; resource_valid_index[5][6]=-1; resource_event[5][6]=0;
        resource_names[5][7]="s_grantack"; resource_widths[5][7]=1; resource_valid_index[5][7]=-1; resource_event[5][7]=0;
        resource_names[5][8]="s_mainpipe_req"; resource_widths[5][8]=1; resource_valid_index[5][8]=-1; resource_event[5][8]=0;
        resource_names[5][9]="w_grantfirst"; resource_widths[5][9]=1; resource_valid_index[5][9]=-1; resource_event[5][9]=0;
        resource_names[5][10]="w_grantlast"; resource_widths[5][10]=1; resource_valid_index[5][10]=-1; resource_event[5][10]=0;
        resource_names[5][11]="w_mainpipe_resp"; resource_widths[5][11]=1; resource_valid_index[5][11]=-1; resource_event[5][11]=0;
        resource_names[5][12]="w_refill_resp"; resource_widths[5][12]=1; resource_valid_index[5][12]=-1; resource_event[5][12]=0;
        resource_names[5][13]="w_l2hint"; resource_widths[5][13]=1; resource_valid_index[5][13]=-1; resource_event[5][13]=0;
        resource_names[5][14]="no_pending"; resource_widths[5][14]=1; resource_valid_index[5][14]=-1; resource_event[5][14]=0;
        resource_names[5][15]="io_main_pipe_replay"; resource_widths[5][15]=1; resource_valid_index[5][15]=-1; resource_event[5][15]=1;
        resource_names[5][16]="io_main_pipe_resp"; resource_widths[5][16]=1; resource_valid_index[5][16]=-1; resource_event[5][16]=1;
        resource_names[5][17]="io_main_pipe_refill_resp"; resource_widths[5][17]=1; resource_valid_index[5][17]=-1; resource_event[5][17]=1;
        resource_names[5][18]="io_mem_acquire_ready"; resource_widths[5][18]=1; resource_valid_index[5][18]=-1; resource_event[5][18]=0;
        resource_names[5][19]="io_mem_acquire_valid"; resource_widths[5][19]=1; resource_valid_index[5][19]=-1; resource_event[5][19]=0;
        resource_names[5][20]="io_mem_grant_valid"; resource_widths[5][20]=1; resource_valid_index[5][20]=-1; resource_event[5][20]=1;
        resource_names[5][21]="io_queryME_0_primary_ready"; resource_widths[5][21]=1; resource_valid_index[5][21]=-1; resource_event[5][21]=0;
        resource_names[5][22]="io_queryME_0_secondary_ready"; resource_widths[5][22]=1; resource_valid_index[5][22]=-1; resource_event[5][22]=0;
        resource_names[5][23]="io_queryME_0_secondary_reject"; resource_widths[5][23]=1; resource_valid_index[5][23]=-1; resource_event[5][23]=0;
        resource_names[5][24]="io_queryME_1_primary_ready"; resource_widths[5][24]=1; resource_valid_index[5][24]=-1; resource_event[5][24]=0;
        resource_names[5][25]="io_queryME_1_secondary_ready"; resource_widths[5][25]=1; resource_valid_index[5][25]=-1; resource_event[5][25]=0;
        resource_names[5][26]="io_queryME_1_secondary_reject"; resource_widths[5][26]=1; resource_valid_index[5][26]=-1; resource_event[5][26]=0;
        resource_names[5][27]="io_queryME_2_primary_ready"; resource_widths[5][27]=1; resource_valid_index[5][27]=-1; resource_event[5][27]=0;
        resource_names[5][28]="io_queryME_2_secondary_ready"; resource_widths[5][28]=1; resource_valid_index[5][28]=-1; resource_event[5][28]=0;
        resource_names[5][29]="io_queryME_2_secondary_reject"; resource_widths[5][29]=1; resource_valid_index[5][29]=-1; resource_event[5][29]=0;
        resource_names[5][30]="io_queryME_3_primary_ready"; resource_widths[5][30]=1; resource_valid_index[5][30]=-1; resource_event[5][30]=0;
        resource_names[5][31]="io_queryME_3_secondary_ready"; resource_widths[5][31]=1; resource_valid_index[5][31]=-1; resource_event[5][31]=0;
        resource_names[5][32]="io_queryME_3_secondary_reject"; resource_widths[5][32]=1; resource_valid_index[5][32]=-1; resource_event[5][32]=0;
        resource_labels[0]="LOADPIPE0";
        for(int unsigned field=0;field<resource_count[0];field++)
            resource_paths[0][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.ldu_0.",resource_names[0][field]};
        resource_labels[1]="LOADPIPE1";
        resource_count[1]=resource_count[0];
        for(int unsigned field=0;field<resource_count[1];field++) begin
            resource_names[1][field]=resource_names[0][field];
            resource_widths[1][field]=resource_widths[0][field];
            resource_valid_index[1][field]=resource_valid_index[0][field];
            resource_event[1][field]=resource_event[0][field];
        end
        for(int unsigned field=0;field<resource_count[1];field++)
            resource_paths[1][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.ldu_1.",resource_names[1][field]};
        resource_labels[2]="LOADPIPE2";
        resource_count[2]=resource_count[0];
        for(int unsigned field=0;field<resource_count[2];field++) begin
            resource_names[2][field]=resource_names[0][field];
            resource_widths[2][field]=resource_widths[0][field];
            resource_valid_index[2][field]=resource_valid_index[0][field];
            resource_event[2][field]=resource_event[0][field];
        end
        for(int unsigned field=0;field<resource_count[2];field++)
            resource_paths[2][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.ldu_2.",resource_names[2][field]};
        resource_labels[3]="MISS_READY";
        for(int unsigned field=0;field<resource_count[3];field++)
            resource_paths[3][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missReadyGen.",resource_names[3][field]};
        resource_labels[4]="MISS_QUEUE";
        for(int unsigned field=0;field<resource_count[4];field++)
            resource_paths[4][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.",resource_names[4][field]};
        resource_labels[5]="ENTRY0";
        for(int unsigned field=0;field<resource_count[5];field++)
            resource_paths[5][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_0.",resource_names[5][field]};
        resource_labels[6]="ENTRY1";
        resource_count[6]=resource_count[5];
        for(int unsigned field=0;field<resource_count[6];field++) begin
            resource_names[6][field]=resource_names[5][field];
            resource_widths[6][field]=resource_widths[5][field];
            resource_valid_index[6][field]=resource_valid_index[5][field];
            resource_event[6][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[6];field++)
            resource_paths[6][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_1.",resource_names[6][field]};
        resource_labels[7]="ENTRY2";
        resource_count[7]=resource_count[5];
        for(int unsigned field=0;field<resource_count[7];field++) begin
            resource_names[7][field]=resource_names[5][field];
            resource_widths[7][field]=resource_widths[5][field];
            resource_valid_index[7][field]=resource_valid_index[5][field];
            resource_event[7][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[7];field++)
            resource_paths[7][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_2.",resource_names[7][field]};
        resource_labels[8]="ENTRY3";
        resource_count[8]=resource_count[5];
        for(int unsigned field=0;field<resource_count[8];field++) begin
            resource_names[8][field]=resource_names[5][field];
            resource_widths[8][field]=resource_widths[5][field];
            resource_valid_index[8][field]=resource_valid_index[5][field];
            resource_event[8][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[8];field++)
            resource_paths[8][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_3.",resource_names[8][field]};
        resource_labels[9]="ENTRY4";
        resource_count[9]=resource_count[5];
        for(int unsigned field=0;field<resource_count[9];field++) begin
            resource_names[9][field]=resource_names[5][field];
            resource_widths[9][field]=resource_widths[5][field];
            resource_valid_index[9][field]=resource_valid_index[5][field];
            resource_event[9][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[9];field++)
            resource_paths[9][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_4.",resource_names[9][field]};
        resource_labels[10]="ENTRY5";
        resource_count[10]=resource_count[5];
        for(int unsigned field=0;field<resource_count[10];field++) begin
            resource_names[10][field]=resource_names[5][field];
            resource_widths[10][field]=resource_widths[5][field];
            resource_valid_index[10][field]=resource_valid_index[5][field];
            resource_event[10][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[10];field++)
            resource_paths[10][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_5.",resource_names[10][field]};
        resource_labels[11]="ENTRY6";
        resource_count[11]=resource_count[5];
        for(int unsigned field=0;field<resource_count[11];field++) begin
            resource_names[11][field]=resource_names[5][field];
            resource_widths[11][field]=resource_widths[5][field];
            resource_valid_index[11][field]=resource_valid_index[5][field];
            resource_event[11][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[11];field++)
            resource_paths[11][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_6.",resource_names[11][field]};
        resource_labels[12]="ENTRY7";
        resource_count[12]=resource_count[5];
        for(int unsigned field=0;field<resource_count[12];field++) begin
            resource_names[12][field]=resource_names[5][field];
            resource_widths[12][field]=resource_widths[5][field];
            resource_valid_index[12][field]=resource_valid_index[5][field];
            resource_event[12][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[12];field++)
            resource_paths[12][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_7.",resource_names[12][field]};
        resource_labels[13]="ENTRY8";
        resource_count[13]=resource_count[5];
        for(int unsigned field=0;field<resource_count[13];field++) begin
            resource_names[13][field]=resource_names[5][field];
            resource_widths[13][field]=resource_widths[5][field];
            resource_valid_index[13][field]=resource_valid_index[5][field];
            resource_event[13][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[13];field++)
            resource_paths[13][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_8.",resource_names[13][field]};
        resource_labels[14]="ENTRY9";
        resource_count[14]=resource_count[5];
        for(int unsigned field=0;field<resource_count[14];field++) begin
            resource_names[14][field]=resource_names[5][field];
            resource_widths[14][field]=resource_widths[5][field];
            resource_valid_index[14][field]=resource_valid_index[5][field];
            resource_event[14][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[14];field++)
            resource_paths[14][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_9.",resource_names[14][field]};
        resource_labels[15]="ENTRY10";
        resource_count[15]=resource_count[5];
        for(int unsigned field=0;field<resource_count[15];field++) begin
            resource_names[15][field]=resource_names[5][field];
            resource_widths[15][field]=resource_widths[5][field];
            resource_valid_index[15][field]=resource_valid_index[5][field];
            resource_event[15][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[15];field++)
            resource_paths[15][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_10.",resource_names[15][field]};
        resource_labels[16]="ENTRY11";
        resource_count[16]=resource_count[5];
        for(int unsigned field=0;field<resource_count[16];field++) begin
            resource_names[16][field]=resource_names[5][field];
            resource_widths[16][field]=resource_widths[5][field];
            resource_valid_index[16][field]=resource_valid_index[5][field];
            resource_event[16][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[16];field++)
            resource_paths[16][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_11.",resource_names[16][field]};
        resource_labels[17]="ENTRY12";
        resource_count[17]=resource_count[5];
        for(int unsigned field=0;field<resource_count[17];field++) begin
            resource_names[17][field]=resource_names[5][field];
            resource_widths[17][field]=resource_widths[5][field];
            resource_valid_index[17][field]=resource_valid_index[5][field];
            resource_event[17][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[17];field++)
            resource_paths[17][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_12.",resource_names[17][field]};
        resource_labels[18]="ENTRY13";
        resource_count[18]=resource_count[5];
        for(int unsigned field=0;field<resource_count[18];field++) begin
            resource_names[18][field]=resource_names[5][field];
            resource_widths[18][field]=resource_widths[5][field];
            resource_valid_index[18][field]=resource_valid_index[5][field];
            resource_event[18][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[18];field++)
            resource_paths[18][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_13.",resource_names[18][field]};
        resource_labels[19]="ENTRY14";
        resource_count[19]=resource_count[5];
        for(int unsigned field=0;field<resource_count[19];field++) begin
            resource_names[19][field]=resource_names[5][field];
            resource_widths[19][field]=resource_widths[5][field];
            resource_valid_index[19][field]=resource_valid_index[5][field];
            resource_event[19][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[19];field++)
            resource_paths[19][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_14.",resource_names[19][field]};
        resource_labels[20]="ENTRY15";
        resource_count[20]=resource_count[5];
        for(int unsigned field=0;field<resource_count[20];field++) begin
            resource_names[20][field]=resource_names[5][field];
            resource_widths[20][field]=resource_widths[5][field];
            resource_valid_index[20][field]=resource_valid_index[5][field];
            resource_event[20][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[20];field++)
            resource_paths[20][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_15.",resource_names[20][field]};
        for(int unsigned group=0;group<21;group++) begin
            count=0;
            for(int unsigned field=0;field<resource_count[group];field++) begin
                resource_visible[group][field]=uvm_hdl_check_path(resource_paths[group][field]);
                if(resource_visible[group][field]) count++;
                else `uvm_info("P4_RESOURCE_VISIBILITY",$sformatf("group=%s field=%s path=%s READ_MISSING",resource_labels[group],resource_names[group][field],resource_paths[group][field]),UVM_NONE)
            end
            `uvm_info("P4_RESOURCE_VISIBILITY",$sformatf("group=%s visible=%0d expected=%0d",resource_labels[group],count,resource_count[group]),UVM_NONE)
        end
        resource_initialized=1;
    endfunction

    // 抽象职责：只读预检成功字段；输出成功位及声明宽内四态值，保留真实DPI错误。
    function bit read_resource_hdl(input int unsigned group,field,output logic [63:0] value);
        uvm_hdl_data_t wide;
        value='x;
        if(group>=21 || field>=46) return 0;
        if(field>=resource_count[group] || !resource_visible[group][field]) return 0;
        if(!uvm_hdl_read(resource_paths[group][field],wide)) return 0;
        value=wide[63:0];
        for(int unsigned bit_idx=resource_widths[group][field];bit_idx<64;bit_idx++) value[bit_idx]=0;
        return 1;
    endfunction

    // 抽象职责：输出拒绝分支和有限资源原始值；归属待离线联合，日志基线不参与功能。
    function void trace_resource_reject(input longint unsigned sample_seq);
        memblock_vector_runtime rt;
        logic [63:0] values[46];
        bit ok[46],identity_valid,boundary,event_seen,read_ok,healthy;
        memblock_vector_external_response_t response;
        string snapshot,metadata,region;
        int valid_index;
        if(sample_seq<3665000 || sample_seq>3675500 || sample_seq==resource_last_sample) return;
        resource_last_sample=sample_seq;
        boundary=sample_seq==3665000 || sample_seq==3675500 || sample_seq%500==0;
        identity_valid=0;
        if(data!=null) begin
            if(data.status_by_uid.size()>3180 && data.vec_runtime_table.exists(3180)) begin
                if(data.status_by_uid[3180]!=null && data.vec_runtime_table[3180]!=null) begin
                    rt=data.vec_runtime_table[3180];
                    identity_valid=data.status_by_uid[3180].dynamic_epoch==0 && rt.uid==3180 &&
                        rt.dynamic_epoch==0 && rt.rob_key.flag==1 && rt.rob_key.value==140;
                end
            end
        end
        if(!identity_valid) begin
            if(resource_target_present || boundary)
                `uvm_info("P4_RESOURCE_MISSING",$sformatf("driver_sample=%0d time=%0t raw_edge_sample=UNKNOWN target_context=3180/e0 identity_valid=0 capture=%0b/%0d",sample_seq,$time,memblock_sync_pkg::vector_external_capture_valid,memblock_sync_pkg::vector_external_capture_sample),UVM_NONE)
            resource_target_present=0;
            return;
        end
        boundary |= !resource_target_present;
        init_resource_hdl();
        metadata=$sformatf("driver_sample=%0d time=%0t raw_edge_sample=UNKNOWN target_context=3180/e0 owner=UNPROVEN published_capture=%0b/%0d provider_sample=%0d runtime_version=%0d execution_version=%0d",
            sample_seq,$time,memblock_sync_pkg::vector_external_capture_valid,
            memblock_sync_pkg::vector_external_capture_sample,
            data.vector_external_provider==null?0:data.vector_external_provider.published_sample(),
            rt.external_diagnostic_version,rt.external_execution_version);
        for(int unsigned group=0;group<21;group++) begin
            event_seen=0;snapshot="";
            for(int unsigned field=0;field<resource_count[group];field++) begin
                ok[field]=read_resource_hdl(group,field,values[field]);
                event_seen |= ok[field] && resource_event[group][field] && values[field]===64'd1;
            end
            // 先完成同组全部读取，再做有效位判断；缺失/XZ从不当作valid0。
            for(int unsigned field=0;field<resource_count[group];field++) begin
                valid_index=resource_valid_index[group][field];
                if(valid_index>=0 && ok[valid_index] && values[valid_index]===64'd0 && ok[field])
                    values[field]=0;
                if(ok[field]) snapshot={snapshot,$sformatf(" %s=%h",resource_names[group][field],values[field])};
                else snapshot={snapshot,$sformatf(" %s=READ_MISSING",resource_names[group][field])};
            end
            region=group<3?"RESOURCE_LOADPIPE":(group==3?"RESOURCE_READY_ARB":(group==4?"RESOURCE_MISS_QUEUE":"RESOURCE_ENTRY"));
            if(boundary || !resource_seen[group] || snapshot!=resource_last_snapshot[group] || event_seen)
                `uvm_info("P4_RESOURCE_CHAIN",$sformatf("%s region=%s group=%s payload_rule=valid0_identity0_validXZ_preserved %s",metadata,region,resource_labels[group],snapshot),UVM_NONE)
            resource_seen[group]=1;resource_last_snapshot[group]=snapshot;
        end
        // 固定16-source已发布状态独立去重；read0默认record不是有效资源，不能借token。
        for(int unsigned source=0;source<16;source++) begin
            response='0;read_ok=0;healthy=0;
            if(data.vector_external_provider!=null) begin
                read_ok=data.vector_external_provider.read_source(source,response);
                healthy=data.vector_external_provider.healthy(sample_seq);
            end
            snapshot=$sformatf("source=%0d provider_present=%0b healthy=%0b read_ok=%0b provider_version=%0d mshr=%p internal_a=%p external_a=%p response=%p",
                source,data.vector_external_provider!=null,healthy,read_ok,
                data.vector_external_provider==null?0:data.vector_external_provider.version(),
                memblock_sync_pkg::vector_mshr_validity[source],memblock_sync_pkg::vector_internal_a[source],
                memblock_sync_pkg::vector_external_a[source],response);
            if(boundary || !resource_provider_seen[source] || snapshot!=resource_provider_last[source])
                `uvm_info("P4_RESOURCE_CHAIN",$sformatf("%s region=RESOURCE_PROVIDER %s",metadata,snapshot),UVM_NONE)
            resource_provider_seen[source]=1;resource_provider_last[source]=snapshot;
        end
        resource_target_present=1;
    endfunction

    virtual function bit dispatch_lane_blocker_progress(input int unsigned lane,
        input bit pending, input longint unsigned sample_seq);
        bit result;
        if(lane==0) begin
            trace_element_pipeline(sample_seq);
            trace_resource_reject(sample_seq);
        end
        result = super.dispatch_lane_blocker_progress(lane, pending, sample_seq);
        if (lane < 2 && pending && occupied[lane] && sample_seq >= 136000 && sample_seq % 500 == 0) begin
            `uvm_info("P4_LANE_TRACE", $sformatf("sample=%0d lane=%0d item=%p progress=%0b freeze_current=%0b capture_current=%0b pressure=%p local=%p global_baseline=%p local_baseline=%p",
                sample_seq, lane, item_by_lane[lane], result,
                memblock_sync_pkg::normal_wait_freeze_current(),
                memblock_sync_pkg::vector_lane_capture_current(sample_seq),
                memblock_sync_pkg::vector_lane_merge_pressure[lane],
                memblock_sync_pkg::vector_lane_blocker[lane],
                lane_global_progress_baseline[lane], lane_progress_baseline[lane]), UVM_HIGH)
            dump_one_macro_wait_evidence(item_by_lane[lane].uid, "p4_held_lane");
        end
        return result;
    endfunction
    virtual function bit dispatch_lane_blocker_external_wait(input int unsigned lane,
        input longint unsigned sample_seq);
        bit result;
        result = super.dispatch_lane_blocker_external_wait(lane, sample_seq);
        if (lane < 2 && occupied[lane] && sample_seq >= 136000 && sample_seq % 500 == 0)
            `uvm_info("P4_LANE_TRACE", $sformatf("sample=%0d lane=%0d external_wait=%0b", sample_seq, lane, result), UVM_HIGH)
        return result;
    endfunction
endclass

class tc_vector_lifecycle_known_sta0_no_rm_trace extends tc_vector_lifecycle_known_sta0_no_rm;
    `uvm_component_utils(tc_vector_lifecycle_known_sta0_no_rm_trace)
    function new(string name = "tc_vector_lifecycle_known_sta0_no_rm_trace", uvm_component parent = null);
        super.new(name, parent);
    endfunction
    virtual function void build_phase(uvm_phase phase);
        uvm_factory::get().set_type_override_by_type(memblock_vector_dispatch_xaction::get_type(),
            memblock_vector_regression_trace_xaction::get_type());
        super.build_phase(phase);
    endfunction
endclass
`endif
