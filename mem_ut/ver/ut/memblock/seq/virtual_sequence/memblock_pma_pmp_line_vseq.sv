`ifndef MEMBLOCK_PMA_PMP_LINE_VSEQ_SV
`define MEMBLOCK_PMA_PMP_LINE_VSEQ_SV

class memblock_pma_pmp_line_csr_sequence extends memblock_mmu_sv39_csr_sequence;
    `uvm_object_utils(memblock_pma_pmp_line_csr_sequence)

    localparam int unsigned ENTRY_COUNT = 32;
    localparam int unsigned CFG_GROUP_COUNT = ENTRY_COUNT / 8;
    localparam bit [63:0] NAPOT_RWX_CFG = 64'h1f1f_1f1f_1f1f_1f1f;

    typedef struct packed {
        bit [11:0] addr;
        bit [63:0] data;
    } csr_write_t;

    // 中文注释：一次启动的暂写和恢复清单。首笔 CSR 事务构造前从复位配置建立，
    // 之后只按父类的 item_index 读取；全部生效前，issue 仍受 Bare 门控。
    local csr_write_t setup_writes[$];

    function new(string name = "memblock_pma_pmp_line_csr_sequence");
        super.new(name);
    endfunction

    // 抽象职责：从 V2 复位表只读复制配置，建立两表的定向写入和恢复清单。
    local function void build_pma_pmp_program();
        pma_pmp_entry_t entry;
        bit [63:0] restored_addr[ENTRY_COUNT];
        bit [63:0] restored_cfg[CFG_GROUP_COUNT];
        bit [63:0] scratch_base;
        bit [11:0] addr_base;
        bit [11:0] cfg_base;
        bit is_pma;

        setup_writes.delete();
        if (data.pma_pmp_model == null || !data.pma_pmp_model.is_ready()) begin
            `uvm_fatal(get_type_name(), "PMA/PMP reset profile is not ready before the first CSR write")
        end

        for (int unsigned table_idx = 0; table_idx < 2; table_idx++) begin
            is_pma = (table_idx != 0);
            addr_base = is_pma ? 12'h7c8 : 12'h3b0;
            cfg_base = is_pma ? 12'h7c0 : 12'h3a0;
            scratch_base = is_pma ? 64'h0000_0000_8200_0000 : 64'h0000_0000_8100_0000;

            foreach (restored_addr[i]) begin
                if (!data.pma_pmp_model.read_entry(is_pma, i, entry) || entry.lock) begin
                    `uvm_fatal(get_type_name(), $sformatf(
                        "expected an unlocked V2 reset entry before CSR programming: pma=%0b index=%0d",
                        is_pma, i))
                end
                restored_addr[i] = {18'b0, entry.addr_raw};
                restored_cfg[i/8][(i%8)*8 +: 8] =
                    {entry.lock, entry.c, entry.atomic, entry.a, entry.x, entry.w, entry.r};

                // 4 KiB NAPOT 编码，地址字段单位为 4 字节，最低 9 位为 1。
                setup_writes.push_back('{addr: addr_base + 12'(i),
                    data: ((scratch_base + 64'(i)*4096) >> 2) | 64'h1ff});
            end
            foreach (restored_cfg[g]) begin
                setup_writes.push_back('{addr: cfg_base + 12'(2*g), data: NAPOT_RWX_CFG});
            end

            // 先恢复配置，再恢复地址，以最终的 A 模式重新计算每项掩码。
            foreach (restored_cfg[g]) begin
                setup_writes.push_back('{addr: cfg_base + 12'(2*g), data: restored_cfg[g]});
            end
            foreach (restored_addr[i]) begin
                setup_writes.push_back('{addr: addr_base + 12'(i), data: restored_addr[i]});
            end
        end
    endfunction

    // 抽象职责：复用静态 CSR 事务格式，先写完并恢复两表，再交回原 Sv39 启动流程。
    virtual function void configure_static_sv39_xaction(
        input bit [43:0] root_ppn,
        input int unsigned item_index,
        output csr_ctrl_agent_agent_xaction tr
    );
        int unsigned setup_count;

        if (item_index == 0) begin
            build_pma_pmp_program();
        end
        setup_count = $unsigned(setup_writes.size());
        if (item_index >= setup_count) begin
            super.configure_static_sv39_xaction(root_ppn, item_index - setup_count, tr);
            return;
        end

        // 父类正常的事务模板仍负责填入其它 CSR；专项只增加分发写并保持 Bare。
        super.configure_static_sv39_xaction(root_ppn, item_index, tr);
        tr.io_ooo_to_mem_tlbCsr_satp_mode = 4'd0;
        tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_valid = 1'b1;
        tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr = setup_writes[item_index].addr;
        tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data = setup_writes[item_index].data;
    endfunction
endclass : memblock_pma_pmp_line_csr_sequence

class memblock_pma_pmp_line_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_pma_pmp_line_vseq)

    function new(string name = "memblock_pma_pmp_line_vseq");
        super.new(name);
    endfunction

    // 抽象职责：确认专项可复用静态 CSR 及翻译、权限检查链路。
    virtual function void require_real_smoke_sqr();
        super.require_real_smoke_sqr();
        if (!uses_static_mmu_sv39_csr() ||
            !seq_csr_common::get_l2tlb_seq_en() ||
            !seq_csr_common::get_pma_pmp_model_en()) begin
            `uvm_fatal(get_type_name(), "PMA/PMP Line scenario requires static Sv39, L2TLB and PMA/PMP RM")
        end
    endfunction

    // 抽象职责：在原 CSR agent 上启动唯一的专项 CSR 生产者。
    virtual task start_static_csr_sequence();
        memblock_pma_pmp_line_csr_sequence csr_seq;
        `uvm_do_on(csr_seq, p_sequencer.csr_ctrl_sqr)
    endtask
endclass : memblock_pma_pmp_line_vseq

`endif
