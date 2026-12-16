`ifndef MEMBLOCK_DCACHE_GRANT_FORWARD_LINE_VSEQ_SV
`define MEMBLOCK_DCACHE_GRANT_FORWARD_LINE_VSEQ_SV

class memblock_dcache_grant_forward_line_responder extends dcache_mem__access_base_sequence;
    `uvm_object_utils(memblock_dcache_grant_forward_line_responder)

    int unsigned hint_gap = 4;
    local longint unsigned first_d_cycle;

    function new(string name = "memblock_dcache_grant_forward_line_responder");
        super.new(name);
    endfunction

    // 父类认领真实响应并建立 Hint；仅延后本次选中记录的首拍。
    virtual function void service_dcache_response_scheduler(
        input longint unsigned current_cycle,
        input int unsigned visible_count
    );
        bit was_current;
        int previous_hints;
        was_current = current_d_valid;
        previous_hints = dcache_hint_q.size();
        super.service_dcache_response_scheduler(current_cycle, visible_count);
        if (!was_current && current_d_valid) begin
            first_d_cycle = current_cycle;
            if (current_d_record.kind == DCACHE_PENDING_D_GRANT_DATA &&
                dcache_hint_q.size() > previous_hints)
                first_d_cycle += hint_gap;
        end
    endfunction

    // 数据一旦推出，所有后续拍及背压处理沿用父类。
    virtual function void build_current_d_xaction(inout dcache_agent_agent_xaction cycle_xact);
        if (service_cycle >= first_d_cycle)
            super.build_current_d_xaction(cycle_xact);
    endfunction
endclass

class memblock_dcache_grant_forward_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_dcache_grant_forward_line_vseq)

    function new(string name = "memblock_dcache_grant_forward_line_vseq");
        super.new(name);
    endfunction

    protected virtual task start_dcache_responder();
        memblock_dcache_grant_forward_line_responder rsp;
        int unsigned hint_gap;
        if (p_sequencer == null || p_sequencer.dcache_sqr == null)
            `uvm_fatal(get_type_name(), "S02 requires the real DCache sequencer")
        hint_gap = 4;
        void'($value$plusargs("MEMBLOCK_S02_HINT_GAP=%d", hint_gap));
        if (hint_gap > 8)
            `uvm_fatal(get_type_name(), "MEMBLOCK_S02_HINT_GAP must be 0..8")
        `uvm_create_on(rsp, p_sequencer.dcache_sqr)
        rsp.hint_gap = hint_gap;
        rsp.start(p_sequencer.dcache_sqr, this);
    endtask
endclass

`endif
