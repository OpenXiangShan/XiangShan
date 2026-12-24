`ifndef MEMBLOCK_MISS_PRESSURE_RESPONDER_TRACE__SV
`define MEMBLOCK_MISS_PRESSURE_RESPONDER_TRACE__SV
// 抽象职责：显式短用例在生产scheduler之后读取准入依据，不改变响应、随机或驱动。
class memblock_miss_pressure_responder_trace extends dcache_mem__access_base_sequence;
    `uvm_object_utils(memblock_miss_pressure_responder_trace)
    // 中文注释：只用于日志去重；首次窗口设置，离开窗口不参与任何生产状态。
    local string trace_previous;
    local bit trace_seen;
    function new(string name="memblock_miss_pressure_responder_trace");super.new(name);endfunction
    virtual function void dump_vector_partial_response_evidence(
        input common_data_transaction data,input longint unsigned sample_seq,
        input int unsigned visible_count,input bit blocked);
        string snapshot;
        bit [15:0] reserved,used;
        bit [47:0] line;
        dcache_response_record_t pending;
        dcache_cached_line_record_t line_record;
        super.dump_vector_partial_response_evidence(data,sample_seq,visible_count,blocked);
        if(sample_seq<113000 || sample_seq>119500 || dcache_vif==null || data==null) return;
        foreach(reserved[i]) begin
            reserved[i]=grant_sink_reserved[i];
            used[i]=is_grant_sink_in_use(10'(i));
        end
        snapshot=$sformatf("queue=%0d visible=%0d count=%0d capacity=%0b sink_free=%0b reserved=%0h used=%0h timer=%0b due=%0d currentD=%0b blocked=%0b ack=%0d probe=%0d probe_hold=%0b c_owner=%0d c_resv=%0b cbo=%0b cbo_resv=%0b defer_resv=%0d flush=%0d a_next=%0b c_next=%0b stop=%0b prestop=%0b",
            dcache_rsp_q.size(),visible_count,get_dcache_response_count(),has_dcache_response_capacity(),
            has_free_grant_sink(),reserved,used,dcache_rsp_timer_active,dcache_rsp_timer_due_cycle,
            current_d_valid,blocked,grant_ack_wait_q.size(),probe_record_q.size(),probe_b_hold_valid,
            c_assembly_owner,c_assembly_response_reserved,cbo_context_valid,cbo_response_reserved,
            deferred_response_reservation_count,l2_flush_state,a_accept_armed,c_accept_armed,
            data.is_global_stop_requested(),pre_stop_a_snapshot_valid);
        // 中文注释：drv_cb是本responder采样域；last_cycle是上一item，a_next是后续arm，三者明确区分。
        snapshot={snapshot,$sformatf(" Av=%0b Asrc=%0d Aaddr=%0h Aop=%0d Cv=%0b Ev=%0b Esink=%0d Dr=%0b last_valid=%0b",
            dcache_vif.drv_cb.auto_inner_dcache_client_out_a_valid,
            dcache_vif.drv_cb.auto_inner_dcache_client_out_a_bits_source,
            dcache_vif.drv_cb.auto_inner_dcache_client_out_a_bits_address,
            dcache_vif.drv_cb.auto_inner_dcache_client_out_a_bits_opcode,
            dcache_vif.drv_cb.auto_inner_dcache_client_out_c_valid,
            dcache_vif.drv_cb.auto_inner_dcache_client_out_e_valid,
            dcache_vif.drv_cb.auto_inner_dcache_client_out_e_bits_sink,
            dcache_vif.drv_cb.auto_inner_dcache_client_out_d_ready,last_cycle_valid)};
        if(last_cycle_valid && last_cycle_xact!=null)
            snapshot={snapshot,$sformatf(" last_Ar=%0b last_Dv=%0b last_Dsrc=%0d last_Dsink=%0d last_Er=%0b",
                last_cycle_xact.auto_inner_dcache_client_out_a_ready,
                last_cycle_xact.auto_inner_dcache_client_out_d_valid,
                last_cycle_xact.auto_inner_dcache_client_out_d_bits_source,
                last_cycle_xact.auto_inner_dcache_client_out_d_bits_sink,
                last_cycle_xact.auto_inner_dcache_client_out_e_ready)};
        for(int i=0;i<=dcache_rsp_q.size();i++) begin
            if(i==dcache_rsp_q.size()) begin
                if(!current_d_valid) continue;
                pending=current_d_record;
            end else pending=dcache_rsp_q[i];
            snapshot={snapshot,$sformatf(" |R cur=%0b i=%0d src=%0d token=%0d line=%0h kind=%0d sink=%0d eligible=%0d beat=%0d/%0d",
                i==dcache_rsp_q.size(),i,pending.source,pending.response_token,pending.line_addr,
                pending.kind,pending.sink,pending.eligible_cycle,pending.beat_idx,pending.beat_count)};
        end
        foreach(grant_ack_wait_q[i])
            snapshot={snapshot,$sformatf(" |ACK i=%0d src_token=%0d line=%0h sink=%0d",i,
                grant_ack_wait_q[i].response_token,grant_ack_wait_q[i].line_addr,grant_ack_wait_q[i].sink)};
        foreach(probe_record_q[i])
            snapshot={snapshot,$sformatf(" |P i=%0d token=%0d line=%0h owner=%0d state=%0d",i,
                probe_record_q[i].history_token,probe_record_q[i].line_addr,probe_record_q[i].owner,probe_record_q[i].state)};
        // 中文注释：仅精确lookup当前有效A的line；不扫描历史map、不创建transaction。
        if(dcache_vif.drv_cb.auto_inner_dcache_client_out_a_valid===1'b1) begin
            line=line_addr64(dcache_vif.drv_cb.auto_inner_dcache_client_out_a_bits_address);
            if(cached_line_by_addr.exists(line)) begin
                line_record=cached_line_by_addr[line];
                snapshot={snapshot,$sformatf(" |LINE present=1 line=%0h lifecycle=%0d deferred=%0b alias_valid=%0b alias=%0d deferred_resv=%0b",
                    line,line_record.lifecycle_state,line_record.deferred_acquire_valid,
                    line_record.alias_valid,line_record.active_alias,line_record.deferred_response_reserved)};
            end else snapshot={snapshot,$sformatf(" |LINE present=0 line=%0h",line)};
        end
        if(!trace_seen || snapshot!=trace_previous || sample_seq%500==0) begin
            `uvm_info("SHORT_RESPONDER",$sformatf("sample=%0d service=%0d phase=POST_SCHEDULER %s",sample_seq,service_cycle,snapshot),UVM_NONE)
            trace_previous=snapshot;trace_seen=1;
        end
    endfunction
endclass
`endif
