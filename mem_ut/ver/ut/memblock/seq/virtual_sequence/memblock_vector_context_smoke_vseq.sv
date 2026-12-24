`ifndef MEMBLOCK_VECTOR_CONTEXT_SMOKE_VSEQ__SV
`define MEMBLOCK_VECTOR_CONTEXT_SMOKE_VSEQ__SV
// 中文注释：只捕获专项主动查询不存在VPN时预期的一次只读错误，其它错误不降级。
class memblock_vector_context_miss_catcher extends uvm_report_catcher;
    int unsigned remaining=1;
    function new(string name="context_miss_catcher"); super.new(name); endfunction
    virtual function action_e catch();
        if (remaining==1 && get_id()=="RM_READONLY_API" && get_severity()==UVM_ERROR &&
            uvm_is_match("tlb_entry_exact_or_range query miss:*vpn=0x90000*",get_message())) begin
            remaining=0; return CAUGHT;
        end
        return THROW;
    endfunction
endclass
// 抽象职责：软件专项验证第七章实例共享、任意VPN只读查询、权限快照及历史隔离。
// 人工调用请求侧建表仅用于单元验证，不代表DUT真实翻译请求或执行闭环。
class memblock_vector_context_smoke_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_context_smoke_vseq)
    function new(string name="memblock_vector_context_smoke_vseq"); super.new(name); endfunction
    virtual task body();
        soft_test_vector_issue_sequence fixture;
        common_data_transaction data;
        memblock_vector_issue_scheduler scheduler;
        main_control_transaction tr;
        memblock_vec_issue_item_t items[$];
        int unsigned lanes[$];
        mmu_csr_runtime_state snapshot, returned;
        memblock_tlb_entry entry, repeated;
        memblock_tlb_lookup_key_t request_key, anchor;
        memblock_tlb_lookup_result_e lookup;
        memblock_rm_readonly_api ro;
        memblock_rm_readonly_api::tlb_request_context_view_t view;
        pma_pmp_uid_context_t permission;
        pma_pmp_eval_t access_result;
        bit active, created;
        bit [1:0] context_s2xlate;
        int unsigned entries_before;
        memblock_vector_context_miss_catcher miss_catcher;
        seq_csr_common::init();
        fixture=soft_test_vector_issue_sequence::type_id::create("context_fixture");
        fixture.catcher=new();
        fixture.ensure_dispatch_runtime_helpers();
        data=common_data_transaction::get(); data.reset_all_tables(4);
        tr=fixture.install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,8);
        // 仅软件fixture准备CSR，不驱动DUT；两个DATA应共享首发版本。
        data.mmu_csr_state.satp_mode=8; data.mmu_csr_state.satp_asid=7;
        data.mmu_csr_state.satp_ppn=seq_csr_common::get_paddr_base()>>12;
        data.mmu_csr_state.priv_dmode=0;
        data.mmu_csr_state.update_seq=1;
        if (seq_csr_common::get_pma_pmp_model_en()) begin
            data.pma_pmp_model.apply_csr_write(12'h3b0,64'h24000000,1);
            data.pma_pmp_model.apply_csr_write(12'h3a0,64'h0f,2);
        end
        fixture.route_members(0);
        scheduler=memblock_vector_issue_scheduler::type_id::create("context_scheduler");
        scheduler.select_batch(items,lanes);
        fixture.require(items.size()==2,"expected two DATA candidates");
        fixture.accept_item(items[0],lanes[0],10);
        fixture.accept_item(items[1],lanes[1],11);
        fixture.require(data.vector_access_context_by_instance.num()==1 &&
            data.uid_tlb_record_by_uid.num()==0 && data.tlb_entry_by_key.num()==0,
            "context captured twice or prebuilt a page/scalar WAITING record");
        fixture.require(data.read_vector_access_context(0,0,snapshot,context_s2xlate,permission,active),
            "missing first-fire context");
        if (seq_csr_common::get_pma_pmp_model_en()) begin
            fixture.require(permission.valid && permission.dynamic_epoch==0,"missing permission snapshot");
            fixture.require(data.evaluate_vector_access_for_epoch(0,0,1,48'h80001000,4,
                PMA_PMP_CMD_WRITE,access_result) && !access_result.st_fault,"normal region rejected store");
            // 改写live权限后旧实例仍用旧代数，新实例稍后应看到拒绝。
            data.pma_pmp_model.apply_csr_write(12'h3a0,64'h09,12);
            fixture.require(data.evaluate_vector_access_for_epoch(0,0,1,48'h80001000,4,
                PMA_PMP_CMD_WRITE,access_result) && !access_result.st_fault,"live permission overwrote old snapshot");
        end
        ro=memblock_rm_readonly_api::get();
        foreach(tr.vec_table.uop[i]) begin
            fixture.require(ro.read_tlb_request_context_for_rm(0,52'h80000+i,view,0) &&
                view.satp_asid==7 && view.request_key.vpn==52'h80000+i,
                "arbitrary VPN query did not use macro context");
        end
        // 请求侧公共入口的单元调用，验证跨页建表、同页复用和已有注错参数。
        for (int i=0;i<3;i++) begin
            fixture.require(data.get_or_create_l2tlb_entry_by_req_with_snapshot(38'h80000+i,
                snapshot.expected_s2xlate(0),snapshot,0,0,request_key,anchor,lookup,entry,created) && created,
                "request-side miss did not create mapping");
            fixture.require(data.get_or_create_l2tlb_entry_by_req_with_snapshot(38'h80000+i,
                snapshot.expected_s2xlate(0),snapshot,0,0,request_key,anchor,lookup,repeated,created) &&
                !created && repeated==entry,"same-page request rebuilt mapping");
            fixture.require(ro.resolve_tlb_entry_key_for_rm(0,52'h80000+i,view,0),
                "readonly cross-page resolution failed");
            if (seq_csr_common::get_l2tlb_fault_1_wt(1,0)==100)
                fixture.require(entry.fault_effective_s1_pf,"configured PF injection was lost");
            if (seq_csr_common::get_l2tlb_fault_1_wt(1,1)==100)
                fixture.require(entry.fault_effective_s1_af,"configured AF injection was lost");
            if (seq_csr_common::get_l2tlb_pte_1_wt(1,1)==0)
                fixture.require(!entry.s1_pte_w,"configured write denial was lost");
        end
        entries_before=data.tlb_entry_by_key.num();
        miss_catcher=new(); uvm_report_cb::add(null,miss_catcher);
        fixture.require(!ro.resolve_tlb_entry_key_for_rm(0,52'h90000,view,0) &&
            data.tlb_entry_by_key.num()==entries_before,"RM query created missing mapping");
        uvm_report_cb::delete(null,miss_catcher);
        fixture.require(miss_catcher.remaining==0,"missing readonly mapping was not reported");
        // 返回的是副本，调用方修改不能污染后续查询。
        snapshot.satp_asid=99;
        fixture.require(ro.read_tlb_request_context_for_rm(0,52'h80000,view,0) && view.satp_asid==7,
            "caller mutated stored context");
        data.close_vector_access_context(0,0);
        data.get_status(0).dynamic_epoch=1; // 仅fixture模拟公共恢复已更新epoch。
        data.vec_runtime_table[0].dynamic_epoch=1;
        data.mmu_csr_state.satp_asid=8; data.mmu_csr_state.update_seq=2;
        data.register_vector_access_on_issue(0,1,20);
        fixture.require(ro.read_tlb_request_context_for_rm(0,52'h80000,view,0) && view.satp_asid==7,
            "old context overwritten by new epoch");
        fixture.require(ro.read_tlb_request_context_for_rm(0,52'h80000,view,1) && view.satp_asid==8,
            "new epoch reused old context");
        if (seq_csr_common::get_pma_pmp_model_en()) begin
            fixture.require(data.evaluate_vector_access_for_epoch(0,1,1,48'h80001000,4,
                PMA_PMP_CMD_WRITE,access_result) && access_result.st_fault,"new instance ignored PMP write denial");
            fixture.require(data.read_pma_pmp_uid_context_for_epoch(0,0,permission) && permission.dynamic_epoch==0,
                "old permission context lost after reissue");
        end
        fixture.require(!data.release_vector_access_context(0,1),"released active context");
        data.reset_all_tables(4);
        fixture.require(data.vector_access_context_by_instance.num()==0,"reset leaked context history");
        `uvm_info("VEC_CONTEXT_PASS",$sformatf("checks=%0d: shared snapshot, 3 VPNs, reuse, injection, readonly miss, epoch isolation; software only",fixture.checks),UVM_LOW)
    endtask
endclass
`endif
