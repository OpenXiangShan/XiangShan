`ifndef MEMBLOCK_DCACHE_STORE_MERGE_LINE_VSEQ_SV
`define MEMBLOCK_DCACHE_STORE_MERGE_LINE_VSEQ_SV

class memblock_dcache_store_merge_responder extends dcache_mem__access_base_sequence;
    `uvm_object_utils(memblock_dcache_store_merge_responder)

    function new(string name = "memblock_dcache_store_merge_responder");
        super.new(name);
    endfunction

    // 让先发的独立冷行在目标请求到来时仍占用 MSHR，响应归属由父类维护。
    virtual function void enqueue_dcache_response(input dcache_response_record_t response_record);
        if (response_record.kind == DCACHE_PENDING_D_GRANT_DATA)
            response_record.eligible_cycle += 64;
        super.enqueue_dcache_response(response_record);
    endfunction
endclass

class memblock_dcache_store_merge_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_dcache_store_merge_line_vseq)

    function new(string name = "memblock_dcache_store_merge_line_vseq");
        super.new(name);
    endfunction

    protected virtual task start_dcache_responder();
        memblock_dcache_store_merge_responder rsp;
        `uvm_do_on(rsp, p_sequencer.dcache_sqr)
    endtask

    virtual task start_main_dispatch_sequence();
        memblock_dcache_store_merge_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

`endif
