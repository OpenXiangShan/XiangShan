`ifndef MEMBLOCK_WAVE_LEARNING_VSEQ__SV
`define MEMBLOCK_WAVE_LEARNING_VSEQ__SV

// 教学场景的唯一CSR producer：合法Bare/M访问消除冷TLB导致的IQ重发；
// 不预填TLB、不强制ready，也不改变cache/LSQ/写回电路。
class memblock_wave_learning_csr_sequence extends memblock_mmu_sv39_csr_sequence;
    `uvm_object_utils(memblock_wave_learning_csr_sequence)
    function new(string name="memblock_wave_learning_csr_sequence"); super.new(name); endfunction
    virtual function void configure_static_sv39_xaction(input bit [43:0] root_ppn,
        input int unsigned item_index, output csr_ctrl_agent_agent_xaction tr);
        super.configure_static_sv39_xaction(root_ppn,item_index,tr);
        tr.io_ooo_to_mem_tlbCsr_satp_mode=0;
        tr.io_ooo_to_mem_tlbCsr_priv_imode=3;
        tr.io_ooo_to_mem_tlbCsr_priv_dmode=3;
        tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_valid=0;
        tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_addr=0;
        tr.io_ooo_to_mem_csrCtrl_distribute_csr_w_bits_data=0;
    endfunction
endclass

class memblock_wave_learning_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_wave_learning_vseq)
    function new(string name="memblock_wave_learning_vseq"); super.new(name); endfunction
    virtual task start_main_dispatch_sequence();
        memblock_wave_learning_main_sequence seq;
        seq=memblock_wave_learning_main_sequence::type_id::create("learning_main");
        seq.start(p_sequencer);
    endtask
    // 仅替换父场景的Sv39启动屏障；实际CSR仍由driver和monitor传递。
    // 额外八个启动时钟仅用于CSR传播，不用于四条指令间的阶段切换。
    virtual task wait_for_explicit_l2tlb_start_barrier();
        common_data_transaction data;
        virtual lintsissue_agent_agent_interface vif;
        data=common_data_transaction::get();
        wait(data.main_table_ready);
        if(!uvm_config_db#(virtual lintsissue_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_lintsissue_agent_agent*","vif",vif))
            `uvm_fatal("WAVE_LEARN","missing startup clock")
        // 首份CSR mirror由真实monitor发布，不把reset软件初值当作已驱动。
        wait(data.mmu_csr_state.update_seq!=0 && data.mmu_csr_state.satp_mode==0 &&
             data.mmu_csr_state.priv_dmode==3 && data.mmu_csr_state.priv_imode==3);
        repeat(8) @(negedge vif.clk);
    endtask
    virtual task body();
        super.body();
        for(int uid=0;uid<4;uid++) memblock_wave_learning_plan::audit_completion(uid);
        `uvm_info("WAVE_LEARN_PASS","four stages completed: scalar LD -> vector VLE32(m4,4 DATA) -> scalar SD -> vector VSE32(m4,4 DATA); no exception/replay; RM=NOT_RUN",UVM_LOW)
    endtask
endclass
`endif
