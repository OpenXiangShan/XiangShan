# MemBlock V2 PMP/PMA 表项暂写与恢复实现审查

## 1. 术语与抽象功能说明

PMP/PMA 指物理内存保护与属性表；CSR 是顶层分发的控制寄存器事务；Bare 是不做分页的启动状态；Sv39 是正式访存使用的分页模式；Line 是 URG 统计的语句执行项目。

关联 [已完成方案](../../plan/do/memblock_pma_pmp_line_plan_20261212.md)。

## 2. 修改前后

原流程只启动普通静态 Sv39 和启动 PMP0。新入口在放行前实现 144 笔专项写入与恢复，业务阶段交回原流程。

### `build_pma_pmp_program()`

抽象功能描述：仅构造当前用例的暂写和恢复清单。

```systemverilog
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
```

中文伪代码：只读复制两套各 32 条的初始地址和配置；临时对每组写 4 KiB NAPOT 地址和配置，之后按原配置、原地址恢复。清单首笔时重建；发现未初始化或初值 locked 终止。

### `configure_static_sv39_xaction()`

抽象功能描述：为当前序号提供合法的顶层静态 CSR 事务。

```systemverilog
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
```

中文伪代码：清单内用原事务格式、保留 Bare，覆盖分发写地址与值；超出清单后减掉前缀长度委托父类。

### `require_real_smoke_sqr()`

抽象功能描述：校验系统服务满足专项所需条件。

```systemverilog
    virtual function void require_real_smoke_sqr();
        super.require_real_smoke_sqr();
        if (!uses_static_mmu_sv39_csr() ||
            !seq_csr_common::get_l2tlb_seq_en() ||
            !seq_csr_common::get_pma_pmp_model_en()) begin
            `uvm_fatal(get_type_name(), "PMA/PMP Line scenario requires static Sv39, L2TLB and PMA/PMP RM")
        end
    endfunction
```

中文伪代码：继承原检查，要求静态 Sv39、L2TLB 和 PMA/PMP 模型启用。

### `start_static_csr_sequence()`

抽象功能描述：在原 CSR agent 启动唯一专项事务源。

```systemverilog
    virtual task start_static_csr_sequence();
        memblock_pma_pmp_line_csr_sequence csr_seq;
        `uvm_do_on(csr_seq, p_sequencer.csr_ctrl_sqr)
    endtask
```

中文伪代码：以原 sequencer 和 UVM 宏启动专项子类。

## 3. 接入和检查

`seq_pkg.sv` 加入专项类，`seq.f` 同步登记；`basicTest` 增加静态 CSR 和 L2TLB 所有权谓词，避免专项和默认事务源并行写入。RM 及总线 agent 原样复用。

专项 311/312 与默认/real-smoke 313/314 共 4/4 PASS；URG 确认目标 +97，剩 0。证据：~/.tmp/atomic_sta1_coverage/pma_pmp_line.rHw6Iw/results/results.tsv，urg_pma.llpIVi。此覆盖不外推为 32 条均被业务访存匹配。

## 4. 与 plan 不一致的实现

实现边界与专项 plan 一致。

## 5. Plan 未说明但实现补充的细节

均与计划保持一致。
