`ifndef MEMBLOCK_TLB_REPLAY_STAGE_MAIN_SEQUENCE_SV
`define MEMBLOCK_TLB_REPLAY_STAGE_MAIN_SEQUENCE_SV

class memblock_tlb_replay_stage_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_tlb_replay_stage_main_sequence)

    function new(string name = "memblock_tlb_replay_stage_main_sequence");
        super.new(name);
    endfunction

    // 同页交错普通 LD 与 HLV.D，使不同翻译阶段的请求共享真实 PTW 回包窗口。
    virtual function void randomize_main_transaction(
        input main_control_transaction tr, input memblock_uid_t uid,
        input memblock_rob_key_t rob_key);
        super.randomize_main_transaction(tr, uid, rob_key);
        if (tr.op_class != MEMBLOCK_OP_CLASS_INT_LOAD || seq_csr_common::get_boundary_profile_gen_en())
            `uvm_fatal(get_type_name(), "TLB stage replay requires integer loads without boundary generation")
        tr.src_0 = seq_csr_common::get_main_vaddr_base() + (64'(uid[5:0]) << 6);
        tr.imm = 0;
        apply_op_class_template(tr, uid[0] ? MEMBLOCK_LSUOP_HLVD : MEMBLOCK_LSUOP_LD);
        tr.update_vaddr();
        validate_main_table_entry(tr, $sformatf("TLB stage replay uid=%0d", uid));
    endfunction
endclass

`endif
