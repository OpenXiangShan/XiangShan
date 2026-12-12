`ifndef MEMBLOCK_SQ_EXCEPTION_LINE_VSEQ_SV
`define MEMBLOCK_SQ_EXCEPTION_LINE_VSEQ_SV

class memblock_sq_exception_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_sq_exception_line_vseq)

    function new(string name = "memblock_sq_exception_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：校验专项使用原静态翻译环境和真实总线错误应答。
    protected function void check_sq_exception_cfg();
        if (!uses_static_mmu_sv39_csr() ||
            !seq_csr_common::get_l2tlb_seq_en() ||
            !seq_csr_common::get_mmu_sv39_m_pbmte_en() ||
            seq_csr_common::get_uncache_denied_wt() != 100) begin
            `uvm_fatal(get_type_name(), "SQ exception Line scenario requires static Sv39/PBMTE, L2TLB and denied=100")
        end
    endfunction

    // 抽象职责：为现有真实访存流程选择本场景的唯一主表生产者。
    virtual task start_main_dispatch_sequence();
        memblock_sq_exception_line_main_sequence sq_exception_seq;

        check_sq_exception_cfg();
        `uvm_do_on(sq_exception_seq, p_sequencer)
    endtask
endclass : memblock_sq_exception_line_vseq

class memblock_sq_exception_overlap_uncache_sequence extends sbuffer_mem_access_base_sequence;
    `uvm_object_utils(memblock_sq_exception_overlap_uncache_sequence)

    function new(string name = "memblock_sq_exception_overlap_uncache_sequence");
        super.new(name);
    endfunction

    // 抽象职责：固定本专项真实 D 响应的等待拍数，继续使用原 A/D 握手与记账。
    virtual function int unsigned sample_uncache_response_delay();
        `uvm_info("SQ_EXCEPTION_OVERLAP", "Uncache response delay=32", UVM_LOW)
        return 32;
    endfunction
endclass : memblock_sq_exception_overlap_uncache_sequence

class memblock_sq_exception_overlap_line_vseq extends memblock_sq_exception_line_vseq;
    `uvm_object_utils(memblock_sq_exception_overlap_line_vseq)

    function new(string name = "memblock_sq_exception_overlap_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：仅为本次场景挂接定时 responder，保留父类的三路服务编排和退出路径。
    virtual task body();
        uvm_factory factory;
        factory = uvm_factory::get();
        factory.set_inst_override_by_type(sbuffer_mem_access_base_sequence::get_type(),
            memblock_sq_exception_overlap_uncache_sequence::get_type(),
            {get_full_name(), ".sbuffer_seq"});
        super.body();
    endtask

    // 抽象职责：启动构造同拍候选的主表，避免同时运行原双 Store 入口。
    virtual task start_main_dispatch_sequence();
        memblock_sq_exception_overlap_line_main_sequence sq_exception_seq;

        check_sq_exception_cfg();
        `uvm_do_on(sq_exception_seq, p_sequencer)
    endtask
endclass : memblock_sq_exception_overlap_line_vseq

`endif
