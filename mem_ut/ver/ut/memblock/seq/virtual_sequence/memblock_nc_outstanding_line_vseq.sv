`ifndef MEMBLOCK_NC_OUTSTANDING_LINE_VSEQ_SV
`define MEMBLOCK_NC_OUTSTANDING_LINE_VSEQ_SV

class memblock_nc_outstanding_line_csr_sequence extends memblock_mmu_sv39_csr_sequence;
    `uvm_object_utils(memblock_nc_outstanding_line_csr_sequence)

    function new(string name = "memblock_nc_outstanding_line_csr_sequence");
        super.new(name);
    endfunction

    // 抽象职责：保留静态 Sv39 配置，在同一个顶层 CSR 事务内打开 NC 多在途。
    virtual function void configure_static_sv39_xaction(
        input bit [43:0] root_ppn,
        input int unsigned item_index,
        output csr_ctrl_agent_agent_xaction tr
    );
        super.configure_static_sv39_xaction(root_ppn, item_index, tr);
        if (!tr.io_ooo_to_mem_tlbCsr_mPBMTE)
            `uvm_fatal(get_type_name(), "NC outstanding test requires static Sv39 mPBMTE=1")
        tr.io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable = 1'b1;
    endfunction
endclass

class memblock_nc_outstanding_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_nc_outstanding_line_vseq)

    function new(string name = "memblock_nc_outstanding_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：在原 CSR agent 上选择唯一静态 CSR producer。
    virtual task start_static_csr_sequence();
        memblock_nc_outstanding_line_csr_sequence csr_seq;
        `uvm_do_on(csr_seq, p_sequencer.csr_ctrl_sqr)
    endtask
endclass

`endif
