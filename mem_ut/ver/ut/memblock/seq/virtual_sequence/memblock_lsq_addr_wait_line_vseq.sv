`ifndef MEMBLOCK_LSQ_ADDR_WAIT_LINE_VSEQ_SV
`define MEMBLOCK_LSQ_ADDR_WAIT_LINE_VSEQ_SV

// 保留父类 responder 和真实接口所有者，只换专项主表与结束排空请求。
class memblock_lsq_addr_wait_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_lsq_addr_wait_line_vseq)

    function new(string name = "memblock_lsq_addr_wait_line_vseq");
        super.new(name);
    endfunction

    virtual task start_main_dispatch_sequence();
        memblock_lsq_addr_wait_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

class memblock_lsq_data_wait_line_vseq extends memblock_lsq_addr_wait_line_vseq;
    `uvm_object_utils(memblock_lsq_data_wait_line_vseq)

    function new(string name = "memblock_lsq_data_wait_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：保留真实发射与 responder，仅切换为地址先到、数据后到的固定主表。
    virtual task start_main_dispatch_sequence();
        memblock_lsq_data_wait_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass
`endif
