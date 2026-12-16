`ifndef MEMBLOCK_GPA_REDIRECT_MAIN_SEQUENCE_SV
`define MEMBLOCK_GPA_REDIRECT_MAIN_SEQUENCE_SV

class memblock_gpa_redirect_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_gpa_redirect_main_sequence)

    function new(string name = "memblock_gpa_redirect_main_sequence");
        super.new(name);
    endfunction

    // 用同页的多笔对齐 LD 触发正常 GPF 异常冲刷，保留公共主表的 CSR 和入队控制。
    virtual function void randomize_main_transaction(
        input main_control_transaction tr, input memblock_uid_t uid,
        input memblock_rob_key_t rob_key);
        super.randomize_main_transaction(tr, uid, rob_key);
        if (tr.op_class != MEMBLOCK_OP_CLASS_INT_LOAD || seq_csr_common::get_boundary_profile_gen_en())
            `uvm_fatal(get_type_name(), "GPA redirect requires integer loads without boundary generation")
        tr.src_0 = seq_csr_common::get_main_vaddr_base() + (64'(uid[5:0]) << 6);
        tr.imm = 0;
        apply_op_class_template(tr, MEMBLOCK_LSUOP_LD);
        tr.update_vaddr();
        validate_main_table_entry(tr, $sformatf("GPA redirect uid=%0d", uid));
    endfunction
endclass

`endif
