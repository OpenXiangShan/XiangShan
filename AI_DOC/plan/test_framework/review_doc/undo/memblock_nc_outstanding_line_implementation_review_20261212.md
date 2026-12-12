# MemBlock V2 NC 多在途与同类访问合并实现审查

## 1. 术语与抽象功能说明

NC 是 PBMT=1 的非缓存访问；mPBMTE 是启用页表内存类型的开关；多在途是多笔真实 A 已接纳、等待配对 D 的请求；Line 是 URG 统计的语句执行项目。

关联 [已完成方案](../../plan/do/memblock_nc_outstanding_line_plan_20261212.md)。

## 2. 修改前后

原静态 CSR 将多在途关闭。专项覆写同一份 CSR 事务的多在途位，在页面和权限检查照常执行的情况下，让原 Uncache responder 承担多请求。

### `configure_static_sv39_xaction()`

抽象功能描述：生成启用多在途的真实静态 CSR 事务。

```systemverilog
    virtual function void configure_static_sv39_xaction(
        input bit [43:0] root_ppn,
        input int unsigned item_index,
        output csr_ctrl_agent_agent_xaction tr
    );
        super.configure_static_sv39_xaction(root_ppn, item_index, tr);
        if (!tr.io_ooo_to_mem_tlbCsr_mPBMTE)
            `uvm_fatal(get_type_name(), "NC outstanding test requires static Sv39 mPBMTE=1")
        tr.io_ooo_to_mem_csrCtrl_uncache_write_outstanding_enable = 1'b1;
    endfunction
```

中文伪代码：先由父类写完整 CSR，确认 mPBMTE 置位后覆盖多在途位；不改普通场景。

### `start_static_csr_sequence()`

抽象功能描述：在原 CSR agent 启动唯一专项事务源。

```systemverilog
    virtual task start_static_csr_sequence();
        memblock_nc_outstanding_line_csr_sequence csr_seq;
        `uvm_do_on(csr_seq, p_sequencer.csr_ctrl_sqr)
    endtask
```

中文伪代码：以原 sequencer 和 UVM 宏启动专项子类。

## 3. 接入和检查

`seq_pkg.sv` 加入专项类，`seq.f` 同步登记；`basicTest` 增加静态 CSR 和 L2TLB 所有权谓词，避免专项和默认事务源并行写入。RM 及总线 agent 原样复用。

307–309 及 320–323 共 7/7 PASS；source=15 和实际高槽占用得到观察。U1 新增 187、U2/U3 各新增 30，均闭合。证据：~/.tmp/atomic_sta1_coverage/nc_slots.bAsAKy/results/results.tsv、lsq_middle_nc.lptxcT/results/results.tsv，urg_middle.FeW7jo。

## 4. 与 plan 不一致的实现

实现边界与专项 plan 一致。

## 5. Plan 未说明但实现补充的细节

均与计划保持一致。
