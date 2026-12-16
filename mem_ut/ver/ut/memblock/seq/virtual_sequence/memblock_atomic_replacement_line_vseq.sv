`ifndef MEMBLOCK_ATOMIC_REPLACEMENT_LINE_VSEQ_SV
`define MEMBLOCK_ATOMIC_REPLACEMENT_LINE_VSEQ_SV

class memblock_atomic_replacement_line_vseq extends memblock_dcache_release_queue_line_vseq;
    `uvm_object_utils(memblock_atomic_replacement_line_vseq)

    function new(string name = "memblock_atomic_replacement_line_vseq");
        super.new(name);
    endfunction

    virtual task start_main_dispatch_sequence();
        memblock_atomic_replacement_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

class memblock_lr_replacement_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_lr_replacement_line_vseq)

    function new(string name = "memblock_lr_replacement_line_vseq");
        super.new(name);
    endfunction

    virtual task start_main_dispatch_sequence();
        memblock_lr_replacement_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

`endif
