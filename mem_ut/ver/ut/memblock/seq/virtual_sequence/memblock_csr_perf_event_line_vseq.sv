`ifndef MEMBLOCK_CSR_PERF_EVENT_LINE_VSEQ_SV
`define MEMBLOCK_CSR_PERF_EVENT_LINE_VSEQ_SV

class memblock_csr_perf_event_line_sequence extends memblock_mmu_sv39_csr_sequence;
    `uvm_object_utils(memblock_csr_perf_event_line_sequence)
    localparam int unsigned FIRST_PERF_ITEM = 2;
    localparam int unsigned PERF_CSR_COUNT = 24;

    function new(string name = "memblock_csr_perf_event_line_sequence");
        super.new(name);
    endfunction

    // 抽象职责：用真实 CSR agent 分两轮写 mhpmevent3–26。
    // 保留前两笔 PMP 写，只占用后续 Bare 等待槽；进入 Sv39 后继续父类持有基线。
    virtual function void configure_static_sv39_xaction(
        input bit [43:0] root_ppn,
        input int unsigned item_index,
        output csr_ctrl_agent_agent_xaction tr
    );
        int unsigned offset;
        super.configure_static_sv39_xaction(root_ppn, item_index, tr);
        if (item_index < FIRST_PERF_ITEM ||
            item_index >= FIRST_PERF_ITEM + 2 * PERF_CSR_COUNT)
            return;

        if (tr.io_ooo_to_mem_tlbCsr_satp_mode != 0 ||
            tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_valid)
            `uvm_fatal(get_type_name(), "performance-event writes require idle CSR slots before Sv39 issue")

        offset = item_index - FIRST_PERF_ITEM;
        tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_valid = 1'b1;
        tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr =
            12'h323 + 12'(offset % PERF_CSR_COUNT);
        // 事件索引和组合运算保持 0；第一轮写 OF/INH，第二轮清零。
        tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data =
            offset < PERF_CSR_COUNT ? 64'hfc00_0000_0000_0000 : 64'h0;
    endfunction
endclass

class memblock_csr_perf_event_line_vseq extends memblock_lsq_addr_wait_line_vseq;
    `uvm_object_utils(memblock_csr_perf_event_line_vseq)

    function new(string name = "memblock_csr_perf_event_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：只替换静态 CSR producer；保留两笔真实访存及其收尾检查。
    virtual task start_static_csr_sequence();
        memblock_csr_perf_event_line_sequence csr_seq;

        `uvm_do_on(csr_seq, p_sequencer.csr_ctrl_sqr)
    endtask
endclass

`endif
