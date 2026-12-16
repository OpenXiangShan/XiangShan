`ifndef MEMBLOCK_PREFETCH_LATE_LINE_VSEQ_SV
`define MEMBLOCK_PREFETCH_LATE_LINE_VSEQ_SV

// 复用同一 GrantData 延迟和公共发射、回收、终态检查。
class memblock_prefetch_late_line_vseq extends memblock_dcache_store_merge_line_vseq;
    `uvm_object_utils(memblock_prefetch_late_line_vseq)

    function new(string name = "memblock_prefetch_late_line_vseq");
        super.new(name);
    endfunction

    virtual task start_main_dispatch_sequence();
        memblock_prefetch_late_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

`endif
