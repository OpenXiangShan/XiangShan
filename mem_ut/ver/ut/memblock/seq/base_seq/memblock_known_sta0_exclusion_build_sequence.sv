`ifndef MEMBLOCK_KNOWN_STA0_EXCLUSION_BUILD_SEQUENCE__SV
`define MEMBLOCK_KNOWN_STA0_EXCLUSION_BUILD_SEQUENCE__SV
// 用户于2026-11-26允许暂跳过既有STA0/MAB trigger缺陷。
// 仅独立压力test安装本类型；公共标量builder、checker和RTL保持原样。
class memblock_known_sta0_exclusion_build_sequence extends
    memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_known_sta0_exclusion_build_sequence)

    // 中文注释：记录本次建表重定位的候选次数，由build_main_table清零、
    // exclude_known_sta0_store递增；同UID可能在初建和复用两个阶段计数，非完成宏数。
    int unsigned relocated_candidates;

    function new(string name="memblock_known_sta0_exclusion_build_sequence");
        super.new(name);
        relocated_candidates = 0;
    endfunction

    // 抽象职责：发布主表前仅规避已授权暂缓的普通scalar STORE跨16B输入。
    // 不改变非目标transaction，不清除异常、不注入事件，也不修改任何checker。
    function void exclude_known_sta0_store(input main_control_transaction tr,
                                            input string stage_name);
        int unsigned size_bytes;
        bit [63:0] old_vaddr;
        bit [63:0] alignment_mask;
        if (tr.op_class != MEMBLOCK_OP_CLASS_STORE) return;
        size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
        if (!(size_bytes inside {1,2,4,8}))
            `uvm_fatal("KNOWN_STA0_EXCLUSION", "ordinary scalar store has unsupported width")
        tr.update_vaddr();
        if ((int'(tr.vaddr[3:0]) + size_bytes) <= 16) return;
        old_vaddr = tr.vaddr;
        alignment_mask = size_bytes - 1;
        tr.src_0 = old_vaddr & ~alignment_mask;
        tr.imm = 0;
        tr.update_vaddr();
        if (tr.addr_reuse_record.success) begin
            tr.addr_reuse_record.success = 0;
            tr.addr_reuse_record.reason = "known_sta0_rtl_exclusion_relocated";
        end
        if (seq_csr_common::get_boundary_profile_gen_en())
            sync_boundary_profile_after_addr_reuse(tr, "known STA0 RTL exclusion");
        validate_main_table_entry(tr, "known STA0 RTL exclusion");
        relocated_candidates++;
        `uvm_info("KNOWN_STA0_SCENARIO_EXCLUDED",
            $sformatf("uid=%0d stage=%s old_va=0x%0h new_va=0x%0h bytes=%0d RTL_UNFIXED",
                      tr.uid, stage_name, old_vaddr, tr.vaddr, size_bytes), UVM_LOW)
    endfunction

    virtual function void randomize_main_transaction(input main_control_transaction tr,
        input memblock_uid_t uid, input memblock_rob_key_t rob_key);
        super.randomize_main_transaction(tr,uid,rob_key);
        exclude_known_sta0_store(tr,"initial");
    endfunction

    virtual function void apply_addr_reuse_window(input main_control_transaction tr,
        input memblock_uid_t cur_uid, ref memblock_uid_t recent_load_uid_q[$],
        ref memblock_uid_t recent_store_uid_q[$]);
        super.apply_addr_reuse_window(tr,cur_uid,recent_load_uid_q,recent_store_uid_q);
        exclude_known_sta0_store(tr,"after_reuse");
    endfunction

    // 抽象职责：确认独立入口的地址窗口和检查策略，建表后只扫描一次审计排除范围。
    // 后续真实发射、反馈、ROB提交和资源排空继续使用正式父类流程。
    virtual task build_main_table();
        int unsigned scalar_stores;
        int unsigned vector_macros;
        main_control_transaction tr;
        relocated_candidates = 0;
        scalar_stores = 0;
        vector_macros = 0;
        if (seq_csr_common::get_use_manual_main_table() ||
            (seq_csr_common::get_main_vaddr_base() & 64'hf) != 0 ||
            (seq_csr_common::get_main_vaddr_range() & 64'hf) != 0)
            `uvm_fatal("KNOWN_STA0_EXCLUSION", "requires auto main table and 16B-aligned VA window")
        if (!seq_csr_common::get_trigger_check_en())
            `uvm_fatal("KNOWN_STA0_EXCLUSION", "strict trigger checks must remain enabled")
        super.build_main_table();
        foreach (data.main_table_by_uid[uid]) begin
            tr = data.get_main_transaction(uid);
            if (tr.op_class == MEMBLOCK_OP_CLASS_STORE) begin
                scalar_stores++;
                if ((int'(tr.vaddr[3:0]) + derive_size_bytes(tr.op_class,tr.fuOpType)) > 16)
                    `uvm_fatal("KNOWN_STA0_EXCLUSION", $sformatf("final scalar STORE still crosses16B uid=%0d",uid))
            end
            if (is_vector_ls_main_tr(tr)) vector_macros++;
        end
        `uvm_info("KNOWN_STA0_EXCLUSION_AUDIT",
            $sformatf("macros=%0d scalar_stores=%0d vector_macros=%0d relocated_candidates=%0d final_scalar_store_cross16=0 trigger_check=1 RTL_UNFIXED RM_NOT_RUN",
                      data.main_trans_num,scalar_stores,vector_macros,relocated_candidates),UVM_LOW)
    endtask
endclass
`endif
