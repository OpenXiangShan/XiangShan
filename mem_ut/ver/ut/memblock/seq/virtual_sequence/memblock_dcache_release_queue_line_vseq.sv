`ifndef MEMBLOCK_DCACHE_RELEASE_QUEUE_LINE_VSEQ_SV
`define MEMBLOCK_DCACHE_RELEASE_QUEUE_LINE_VSEQ_SV

class memblock_dcache_release_queue_line_responder extends dcache_mem__access_base_sequence;
    `uvm_object_utils(memblock_dcache_release_queue_line_responder)

    localparam int unsigned RELEASE_ACK_DELAY = 512;

    function new(string name = "memblock_dcache_release_queue_line_responder");
        super.new(name);
    endfunction

    // 抽象职责：只延后完整 C 事务的确认；预约、容量、source 和实际 D 握手仍由公共对端维护。
    virtual function void enqueue_dcache_response(input dcache_response_record_t response_record);
        if (response_record.kind == DCACHE_PENDING_D_RELEASE_ACK)
            response_record.eligible_cycle += RELEASE_ACK_DELAY;
        super.enqueue_dcache_response(response_record);
    endfunction
endclass

class memblock_dcache_release_queue_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_dcache_release_queue_line_vseq)

    function new(string name = "memblock_dcache_release_queue_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：在原 DCache sequencer 启动专项对端，其余真实接口 producer 不变。
    protected virtual task start_dcache_responder();
        memblock_dcache_release_queue_line_responder dcache_seq;
        `uvm_do_on(dcache_seq, p_sequencer.dcache_sqr)
    endtask

    // 抽象职责：选择固定地址主表，保留提交、检查和结束流程。
    virtual task start_main_dispatch_sequence();
        memblock_dcache_release_queue_line_main_sequence main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask
endclass

`endif
