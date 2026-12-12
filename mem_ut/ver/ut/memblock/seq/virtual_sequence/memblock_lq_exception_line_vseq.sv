`ifndef MEMBLOCK_LQ_EXCEPTION_LINE_VSEQ_SV
`define MEMBLOCK_LQ_EXCEPTION_LINE_VSEQ_SV

class memblock_lq_exception_line_uncache_sequence extends sbuffer_mem_access_base_sequence;
    `uvm_object_utils(memblock_lq_exception_line_uncache_sequence)

    function new(string name = "memblock_lq_exception_line_uncache_sequence");
        super.new(name);
    endfunction

    // 抽象职责：固定真实 D 响应的等待时间，保留原响应建立和握手检查。
    virtual function int unsigned sample_uncache_response_delay();
        `uvm_info("LQ_EXCEPTION_OVERLAP", "Uncache response delay=32", UVM_LOW)
        return 32;
    endfunction
endclass : memblock_lq_exception_line_uncache_sequence

class memblock_lq_exception_empty_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_lq_exception_empty_line_vseq)

    function new(string name = "memblock_lq_exception_empty_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：选择首笔 NC 应答到达时没有驻留异常的主表版本。
    protected virtual function memblock_lq_exception_line_mode_e scenario_mode();
        return LQ_EXCEPTION_EMPTY;
    endfunction

    // 抽象职责：给本场景装配固定延时 responder，复用原真实总线与后端的生命周期。
    virtual task body();
        uvm_factory factory;
        factory = uvm_factory::get();
        factory.set_inst_override_by_type(sbuffer_mem_access_base_sequence::get_type(),
            memblock_lq_exception_line_uncache_sequence::get_type(),
            {get_full_name(), ".sbuffer_seq"});
        super.body();
    endtask

    // 抽象职责：在父类虚拟 sequencer 上启动本场景的唯一主表生产者。
    virtual task start_main_dispatch_sequence();
        memblock_lq_exception_line_main_sequence lq_exception_seq;

        if (!uses_static_mmu_sv39_csr() ||
            !seq_csr_common::get_l2tlb_seq_en() ||
            !seq_csr_common::get_mmu_sv39_m_pbmte_en() ||
            seq_csr_common::get_uncache_denied_wt() != 100 ||
            seq_csr_common::get_load_pip_num_limit() != 1) begin
            `uvm_fatal(get_type_name(), "LQ exception Line requires static Sv39/PBMTE, L2TLB, denied=100 and one scalar LDA")
        end
        `uvm_create_on(lq_exception_seq, p_sequencer)
        lq_exception_seq.scenario_mode = scenario_mode();
        `uvm_send(lq_exception_seq)
    endtask
endclass : memblock_lq_exception_empty_line_vseq

class memblock_lq_exception_keep_line_vseq extends memblock_lq_exception_empty_line_vseq;
    `uvm_object_utils(memblock_lq_exception_keep_line_vseq)

    function new(string name = "memblock_lq_exception_keep_line_vseq");
        super.new(name);
    endfunction

    protected virtual function memblock_lq_exception_line_mode_e scenario_mode();
        return LQ_EXCEPTION_KEEP;
    endfunction
endclass : memblock_lq_exception_keep_line_vseq

class memblock_lq_exception_replace_line_vseq extends memblock_lq_exception_empty_line_vseq;
    `uvm_object_utils(memblock_lq_exception_replace_line_vseq)

    function new(string name = "memblock_lq_exception_replace_line_vseq");
        super.new(name);
    endfunction

    protected virtual function memblock_lq_exception_line_mode_e scenario_mode();
        return LQ_EXCEPTION_REPLACE;
    endfunction
endclass : memblock_lq_exception_replace_line_vseq

`endif
