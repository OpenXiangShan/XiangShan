`ifndef MEMBLOCK_L2_QUERY_LINE_VSEQ_SV
`define MEMBLOCK_L2_QUERY_LINE_VSEQ_SV

class memblock_l2_query_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_l2_query_line_vseq)

    // 仅访问 dut_inst 中本来由初值持有的 L2 查询输入和对应顶层输出。
    localparam string PORT = "top_tb.io_l2_tlb_req_";
    protected virtual lintsissue_agent_agent_interface clock_vif;

    function new(string name = "memblock_l2_query_line_vseq");
        super.new(name);
    endfunction

    protected function void drive_query(string field, uvm_hdl_data_t value);
        if (!uvm_hdl_deposit({PORT, "req_", field}, value))
            `uvm_fatal(get_type_name(), $sformatf("cannot drive L2 query field %s", field))
    endfunction

    protected function uvm_hdl_data_t read_response(string field);
        uvm_hdl_data_t value;
        if (!uvm_hdl_read({PORT, "resp_", field}, value))
            `uvm_fatal(get_type_name(), $sformatf("cannot read L2 response field %s", field))
        return value;
    endfunction

    // 每个下降沿准备下一笔，跨一个上升沿后检查对应响应。四页分属不同的八页扇区。
    local task query_pages(bit expect_miss);
        for (int unsigned i = 0; i < 4; i++) begin
            bit [47:0] addr;
            uvm_hdl_data_t value;
            addr = 48'h8000_8040 + 48'(i) * 48'h9000;
            drive_query("bits_vaddr", addr);
            drive_query("valid", 1);
            @(negedge clock_vif.clk);
            drive_query("valid", 0);
            value = read_response("valid");
            if (value[0] !== 1'b1)
                `uvm_fatal(get_type_name(), $sformatf("missing L2 response VA=%h", addr))
            value = read_response("bits_miss");
            if (value[0] !== expect_miss)
                `uvm_fatal(get_type_name(), $sformatf("VA=%h miss=%b expected=%b", addr, value[0], expect_miss))
            if (!expect_miss) begin
                // 窗口内 VPN 对 64 取模得到同偏移 PA，按实际字段位宽做四态比较。
                value = read_response("bits_paddr_0");
                if (value[47:0] !== addr)
                    `uvm_fatal(get_type_name(), $sformatf("VA=%h PA=%h", addr, value[47:0]))
                value = read_response("bits_pbmt_0");
                if (value[1:0] !== 2'b00)
                    `uvm_fatal(get_type_name(), "unexpected L2 PBMT")
                check_no_fault("bits_excp_0_pf_ld");
                check_no_fault("bits_excp_0_gpf_ld");
                check_no_fault("bits_excp_0_af_ld");
            end
            `uvm_info("L2_QUERY_LINE", $sformatf("VA=%h miss=%b PASS", addr, expect_miss), UVM_LOW)
            // 替换状态在回填后一拍更新，固定延迟下让相邻回填间留出一拍。
            if (expect_miss && i < 3)
                @(negedge clock_vif.clk);
        end
    endtask

    local function void check_no_fault(string field);
        uvm_hdl_data_t value;
        value = read_response(field);
        if (value[0] !== 1'b0)
            `uvm_fatal(get_type_name(), $sformatf("unexpected L2 fault %s", field))
    endfunction

    // 等待公共 Sv39 镜像就绪。两轮查询均由顶层时钟调度，回填通过真实 PTW 完成。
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
        query_pages(1);
        repeat (256) @(negedge clock_vif.clk);
        query_pages(0);
        drive_query("bits_fromHwPrefetch", 0);
        drive_query("bits_vaddr", 0);
    endtask

    virtual task start_main_dispatch_sequence();
        memblock_l2_query_line_main_sequence main_seq;
        fork
            begin
                `uvm_do_on(main_seq, p_sequencer)
            end
            run_queries();
        join
    endtask
endclass

`endif
