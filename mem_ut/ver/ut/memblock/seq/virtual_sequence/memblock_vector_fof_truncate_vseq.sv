`ifndef MEMBLOCK_VECTOR_FOF_TRUNCATE_VSEQ__SV
`define MEMBLOCK_VECTOR_FOF_TRUNCATE_VSEQ__SV
// 跨页FOF：第2个元素进入预设PF页，真实DATA/汇总/tail完成后检查最终VL=2。
class memblock_vector_fof_truncate_vseq extends memblock_vector_writeback_smoke_vseq;
    `uvm_object_utils(memblock_vector_fof_truncate_vseq)
    function new(string name="memblock_vector_fof_truncate_vseq");super.new(name);endfunction
    virtual function void customize_generated_main();
        foreach(data.main_table_by_uid[uid]) begin
            main_control_transaction tr;
            tr=data.get_main_transaction(uid);
            if(tr.op_class!=MEMBLOCK_OP_CLASS_V_LOAD ||
               tr.vec_table.static_cfg.v_form!=MEMBLOCK_VEC_FORM_FOF ||
               tr.vec_table.static_cfg.veew!=2 || tr.vec_table.static_cfg.vsew!=2 ||
               tr.vec_table.static_cfg.vlmul!=1)
                `uvm_fatal("VEC_FOF_DIRECTED","directed truncation needs FOF e32,m2 preset")
            tr.src_0=((seq_csr_common::get_main_vaddr_base()+64'h8000)&~64'hfff)-8;
            tr.imm=0;tr.vec_table.static_cfg.vl=6;
            tr.vec_table.static_cfg.vm=1;tr.vec_table.static_cfg.src_mask='1;
            tr.vec_table.base_aligned=0;
            tr.vec_table.derive_vector_layout();
            memblock_vector_static_builder::build_uops(tr,seq_csr_common::get_vector_gen_cfg());
        end
    endfunction
    virtual task prepare_execution();
        memblock_tlb_lookup_key_t key;
        memblock_tlb_entry entry;
        bit [37:0] fault_vpn;
        super.prepare_execution();
        fault_vpn=38'((data.get_main_transaction(0).src_0+8)>>12);
        key=data.make_tlb_key_by_req(fault_vpn,0);
        if(data.has_tlb_entry(key)) `uvm_fatal("VEC_FOF_DIRECTED","PF page already has an active translation")
        // 输入执行前构造既有L2TLB数据模型的真实PF响应；不force DUT、不伪造执行结果。
        entry=data.build_tlb_entry_for_key(key);
        if(entry.s1_level!=0 || entry.s1_pte_n || entry.s2_stage_active)
            `uvm_fatal("VEC_FOF_DIRECTED","directed PF requires 4KB S1-only preset")
        entry.fault_raw_s1_pf=1;entry.fault_effective_s1_pf=1;
        entry.fault_stage_selected=memblock_tlb_entry::MEMBLOCK_TLB_FAULT_STAGE_S1;
        data.insert_tlb_entry(key,entry);
        if(!data.register_tlb_range_index(key,entry))
            `uvm_fatal("VEC_FOF_DIRECTED","directed PF registration failed")
        `uvm_info("VEC_FOF_DIRECTED",$sformatf("base=0x%0h vl=6 e32 fault_vpn=0x%0h expected final VL=2",data.get_main_transaction(0).src_0,fault_vpn),UVM_LOW)
    endtask
    virtual task finish_execution();
        foreach(data.vec_runtime_table[uid])
            if(data.vec_runtime_table[uid].fault_count!=0 ||
               !data.vec_runtime_table[uid].fof_tail_written_back || data.vec_runtime_table[uid].fof_final_vl!=2)
                `uvm_fatal("VEC_FOF_DIRECTED","nonzero element fault did not produce real tail VL=2")
        if(pf_count==0) `uvm_fatal("VEC_FOF_DIRECTED","directed PF did not reach real translation port")
        super.finish_execution();
    endtask
endclass
`endif
