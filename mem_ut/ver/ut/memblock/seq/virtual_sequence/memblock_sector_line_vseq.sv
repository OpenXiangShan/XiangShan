`ifndef MEMBLOCK_SECTOR_LINE_VSEQ_SV
`define MEMBLOCK_SECTOR_LINE_VSEQ_SV

class memblock_sector_line_vseq extends memblock_l2_query_line_vseq;
    `uvm_object_utils(memblock_sector_line_vseq)

    function new(string name = "memblock_sector_line_vseq");
        super.new(name);
    endfunction

    virtual task body();
        memblock_l2tlb_base_sequence::type_id::set_type_override(memblock_sector_line_responder::get_type());
        super.body();
    endtask

    // 第三次查询 A 应因两路命中进入重试，第四次应返回原物理地址。
    protected virtual task run_queries();
        if (!uvm_config_db#(virtual lintsissue_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_lintsissue_agent_agent", "vif", clock_vif))
            `uvm_fatal(get_type_name(), "cannot get issue clock")
        wait_for_explicit_l2tlb_start_barrier();
        repeat (48) @(negedge clock_vif.clk);
        drive_query("bits_cmd", 0);
        drive_query("bits_kill", 0);
        drive_query("bits_no_translate", 0);
        drive_query("bits_fromHwPrefetch", 1);
        for (int i = 0; i < 4; i++) begin
            bit [47:0] addr;
            uvm_hdl_data_t valid, miss, pa;
            addr = i == 1 ? 48'h8001_1040 : 48'h8001_0040;
            drive_query("bits_vaddr", addr);
            drive_query("valid", 1);
            @(negedge clock_vif.clk);
            drive_query("valid", 0);
            valid = read_response("valid");
            miss = read_response("bits_miss");
            pa = read_response("bits_paddr_0");
            if (valid[0] !== 1 || miss[0] !== (i < 3))
                `uvm_error("SECTOR_QUERY", $sformatf("step=%0d addr=%h valid=%b miss=%b", i, addr, valid[0], miss[0]))
            if (i == 3 && pa[47:0] !== addr)
                `uvm_error("SECTOR_QUERY", "unexpected retry address")
            repeat (96) @(negedge clock_vif.clk);
        end
        drive_query("bits_fromHwPrefetch", 0);
        drive_query("bits_vaddr", 0);
    endtask

    virtual task start_main_dispatch_sequence();
        memblock_sector_line_main_sequence main_seq;
        fork
            begin
                `uvm_do_on(main_seq, p_sequencer)
            end
            run_queries();
        join
    endtask
endclass

`endif
