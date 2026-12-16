`ifndef MEMBLOCK_PREFETCH_WINDOW_LINE_VSEQ_SV
`define MEMBLOCK_PREFETCH_WINDOW_LINE_VSEQ_SV

// 沿用 D3 的 GrantData 延迟，延长需求读在 MSHR 中的驻留时间。
class memblock_prefetch_window_line_vseq extends memblock_dcache_store_merge_line_vseq;
    `uvm_object_utils(memblock_prefetch_window_line_vseq)

    function new(string name = "memblock_prefetch_window_line_vseq");
        super.new(name);
    endfunction

    virtual task start_main_dispatch_sequence();
        memblock_prefetch_window_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

`endif
