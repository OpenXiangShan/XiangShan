`ifndef MEMBLOCK_DCACHECTRL_LINE_VSEQ_SV
`define MEMBLOCK_DCACHECTRL_LINE_VSEQ_SV
`ifdef MEMBLOCK_RM_DCACHECTRL_EN

class memblock_dcachectrl_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_dcachectrl_line_vseq)

    function new(string name="memblock_dcachectrl_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：使用原静态 Sv39 响应及真实调度，切换到设备寄存器主表。
    virtual task start_main_dispatch_sequence();
        memblock_dcachectrl_line_main_sequence ctrl_seq;
        if (!uses_static_mmu_sv39_csr() || !seq_csr_common::get_l2tlb_seq_en())
            `uvm_fatal(get_type_name(),"DCacheCtrl requires static Sv39 and the existing L2TLB responder")
        `uvm_do_on(ctrl_seq,p_sequencer)
    endtask
endclass
`endif
`endif
