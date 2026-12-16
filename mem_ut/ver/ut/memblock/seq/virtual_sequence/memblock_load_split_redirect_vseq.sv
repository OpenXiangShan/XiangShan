`ifndef MEMBLOCK_LOAD_SPLIT_REDIRECT_VSEQ_SV
`define MEMBLOCK_LOAD_SPLIT_REDIRECT_VSEQ_SV

class memblock_load_split_redirect_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_load_split_redirect_vseq)

    function new(string name = "memblock_load_split_redirect_vseq");
        super.new(name);
    endfunction

    virtual task start_main_dispatch_sequence();
        memblock_load_split_redirect_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

`endif
