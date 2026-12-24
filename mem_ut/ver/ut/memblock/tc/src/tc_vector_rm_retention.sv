`ifndef TC_VECTOR_RM_RETENTION__SV
`define TC_VECTOR_RM_RETENTION__SV

// 复用正常完整建表的真实生命周期场景，只验证留存，不生成参考期望或比较PASS。
class memblock_vector_rm_retention_vseq extends memblock_dispatch_real_smoke_vseq;
    `uvm_object_utils(memblock_vector_rm_retention_vseq)
    function new(string name = "memblock_vector_rm_retention_vseq"); super.new(name); endfunction

    // 抽象职责：真实DUT完成后验证副本脱离源对象仍有效，再显式消费，避免未消费审计被绕过。
    virtual task body();
        memblock_vector_rm rm;
        memblock_vector_rm::task_view_t item;
        memblock_rm_readonly_api::vector_retained_view_t view;
        common_data_transaction data;
        super.body();
        data = common_data_transaction::get();
        if (!$cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")))
            `uvm_fatal("VEC_RM_RETENTION_TEST", "production vector RM missing")
        for (memblock_uid_t uid = 0; uid < data.main_trans_num; uid++) begin
            if (!rm.read_task(uid, item) || !item.terminal || !rm.read_retained(item.instance, view))
                `uvm_fatal("VEC_RM_RETENTION_TEST", $sformatf("missing terminal snapshot uid=%0d", uid))
            if (!view.valid || !view.success || view.fault || view.canceled ||
                !view.context_input.valid || view.uops.size() != 4 || view.written_back_count != 4 ||
                view.released_count != 4 * view.static_input.lsq_flow_reservation ||
                data.vec_runtime_table.exists(uid) ||
                data.vector_access_context_by_instance.exists({uid, item.instance.dynamic_epoch}) ||
                data.get_status(uid).pass)
                `uvm_fatal("VEC_RM_RETENTION_TEST", $sformatf("invalid retained input/final facts uid=%0d", uid))
            foreach (view.uops[i]) begin
                if (!view.uops[i].written_back || view.uops[i].fire_count == 0)
                    `uvm_fatal("VEC_RM_RETENTION_TEST", "real DATA fire/WB facts missing")
            end
            if (!rm.release_retained(item.instance))
                `uvm_fatal("VEC_RM_RETENTION_TEST", "exact-instance release failed")
        end
        if (!rm.audit_input_completion())
            `uvm_fatal("VEC_RM_RETENTION_TEST", "input lifecycle audit failed")
        `uvm_info("VEC_RM_RETENTION_PASS", "real vector snapshots consumed; architecture prediction/check NOT_RUN", UVM_LOW)
    endtask
endclass

// 仅本test覆盖生命周期vseq，原入口及标量RM保持原样。
class tc_vector_rm_retention extends tc_vector_lifecycle;
    `uvm_component_utils(tc_vector_rm_retention)
    function new(string name = "tc_vector_rm_retention", uvm_component parent = null); super.new(name, parent); endfunction
    virtual function void build_phase(uvm_phase phase);
        uvm_factory::get().set_type_override_by_type(memblock_dispatch_real_smoke_vseq::get_type(),
            memblock_vector_rm_retention_vseq::get_type());
        super.build_phase(phase);
    endfunction
endclass
`endif
