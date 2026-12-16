`ifndef MEMBLOCK_LOAD_MISALIGN_FLUSH_LINE_VSEQ_SV
`define MEMBLOCK_LOAD_MISALIGN_FLUSH_LINE_VSEQ_SV

class memblock_load_misalign_flush_line_dcache_rsp extends dcache_mem__access_base_sequence;
    `uvm_object_utils(memblock_load_misalign_flush_line_dcache_rsp)

    function new(string name = "memblock_load_misalign_flush_line_dcache_rsp");
        super.new(name);
    endfunction

    // 抽象职责：为本场景的冷缓存读留出真实 redirect 时间，父类负责全部握手与账目。
    virtual function int unsigned sample_dcache_response_delay();
        return 96;
    endfunction
endclass

class memblock_load_misalign_flush_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_load_misalign_flush_line_vseq)

    function new(string name = "memblock_load_misalign_flush_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：通过原 DCache sequencer 启动场景专用慢应答对端。
    protected virtual task start_dcache_responder();
        memblock_load_misalign_flush_line_dcache_rsp rsp;
        if (p_sequencer == null || p_sequencer.dcache_sqr == null)
            `uvm_fatal(get_type_name(), "DCache sequencer not connected")
        `uvm_do_on(rsp, p_sequencer.dcache_sqr)
    endtask

    // 抽象职责：启动本场景唯一主表序列；其余 issue / commit / redirect worker 保持原样。
    virtual task start_main_dispatch_sequence();
        memblock_load_misalign_flush_line_main_sequence scenario;
        int delay_value;
        if (p_sequencer == null || !uses_static_mmu_sv39_csr())
            `uvm_fatal(get_type_name(), "load misalign flush requires static Sv39 and the real sequencer")
        `uvm_create_on(scenario, p_sequencer)
        if ($value$plusargs("S06_FAULT_ISSUE_DELAY=%d", delay_value)) begin
            if (delay_value < 8 || delay_value > 90)
                `uvm_fatal(get_type_name(), "S06_FAULT_ISSUE_DELAY must be within [8:90]")
            scenario.fault_issue_delay = delay_value;
        end
        `uvm_send(scenario)
    endtask
endclass
`endif
