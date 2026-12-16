`ifndef MEMBLOCK_LQ_CANCEL_LINE_VSEQ_SV
`define MEMBLOCK_LQ_CANCEL_LINE_VSEQ_SV

// 复现后端在途入队：redirect 经过 MemBlock 寄存后，与下一拍进入的年轻 LD 相遇。
class memblock_lq_cancel_line_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_lq_cancel_line_vseq)

    function new(string name = "memblock_lq_cancel_line_vseq");
        super.new(name);
    endfunction

    virtual task body();
        redirect_agent_agent_xaction redirect;
        lsqenq_agent_agent_xaction load;
        virtual lintsissue_agent_agent_interface clock_vif;
        uvm_hdl_data_t count;
        bit canceled;
        require_virtual_sqr();
        require_agent_sqr("redirect", p_sequencer.redirect_sqr);
        require_agent_sqr("lsqenq", p_sequencer.lsqenq_sqr);
        if (!uvm_config_db#(virtual lintsissue_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_lintsissue_agent_agent", "vif", clock_vif))
            `uvm_fatal(get_type_name(), "cannot get issue clock")
        repeat (32) @(negedge clock_vif.clk);
        `uvm_create_on(redirect, p_sequencer.redirect_sqr)
        redirect.io_redirect_valid = 1;
        redirect.io_redirect_bits_robIdx_value = 0;
        redirect.io_redirect_bits_level = 0;
        redirect.pre_pkt_gap = 0;
        redirect.post_pkt_gap = 0;
        `uvm_create_on(load, p_sequencer.lsqenq_sqr)
        load.pre_pkt_gap = 0;
        load.post_pkt_gap = 0;
        load.memblock_dispatch_flush_epoch = memblock_sync_pkg::dispatch_flush_epoch;
        load.io_ooo_to_mem_enqLsq_needAlloc_0 = 1;
        load.io_ooo_to_mem_enqLsq_req_0_valid = 1;
        load.io_ooo_to_mem_enqLsq_req_0_bits_fuType = 35'h8000;
        load.io_ooo_to_mem_enqLsq_req_0_bits_fuOpType = MEMBLOCK_LSUOP_LD;
        load.io_ooo_to_mem_enqLsq_req_0_bits_robIdx_value = 1;
        load.io_ooo_to_mem_enqLsq_req_0_bits_numLsElem = 1;
        load.io_ooo_to_mem_enqLsq_req_0_bits_lastUop = 1;
        `uvm_send(redirect)
        @(negedge clock_vif.clk);
        `uvm_send(load)
        if (!load.memblock_dispatch_request_launched)
            `uvm_fatal(get_type_name(), "in-flight LD was not launched")
        repeat (12) begin
            @(negedge clock_vif.clk);
            if (!uvm_hdl_read("top_tb.io_mem_to_ooo_lqCancelCnt", count))
                `uvm_fatal(get_type_name(), "cannot sample LQ cancel count")
            if (count[6:0] === 1)
                canceled = 1;
            else if (count[6:0] !== 0)
                `uvm_error("LQ_CANCEL", "unexpected cancel count")
        end
        if (!canceled)
            `uvm_error("LQ_CANCEL", "missing cancellation for one younger LD")
        else
            `uvm_info("LQ_CANCEL", "observed one younger LD canceled", UVM_LOW)
    endtask
endclass
`endif
