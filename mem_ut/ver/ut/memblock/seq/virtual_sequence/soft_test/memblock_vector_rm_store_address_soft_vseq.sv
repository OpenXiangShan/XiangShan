`ifndef MEMBLOCK_VECTOR_RM_STORE_ADDRESS_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_STORE_ADDRESS_SOFT_VSEQ__SV

// 仅本软件负例保留至终审；生产粘性保护不复位，非预期报告不捕获。
class soft_vector_store_address_residual_catcher extends uvm_report_catcher;
    int unsigned count;
    bit explicit_audit;
    bit final_armed;
    function new(); super.new("store_address_residual_catcher"); endfunction
    virtual function action_e catch();
        uvm_phase check_phase;
        if (get_severity() != UVM_ERROR || get_id() != "VEC_RM_RESIDUAL" ||
            get_message() != "unfinished vector inputs: reset=0 loss=1 retained=0 discovered=0/0; RM=NOT_RUN") return THROW;
        if (count == 0 && explicit_audit) begin count++; return CAUGHT; end
        check_phase = uvm_domain::get_common_domain().find(uvm_check_phase::get());
        if (count == 1 && final_armed && check_phase != null &&
            check_phase.get_state() == UVM_PHASE_EXECUTING) begin
            count++;
            `uvm_info("VEC_RM_STORE_ADDRESS_FINAL_AUDIT_PASS", "count=2; explicit and check_phase sticky-loss rejection PASS", UVM_NONE)
            return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 人工页项/权限输入经正式提交入口进入生产向量RM；本专项不计真实RTL覆盖。
class memblock_vector_rm_store_address_soft_vseq extends memblock_vector_rm_commit_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_store_address_soft_vseq)
    function new(string name = "memblock_vector_rm_store_address_soft_vseq"); super.new(name); endfunction

    // 发布确定的4KB参考页；页项来自测试输入，不读取DUT PA或异常。
    function memblock_tlb_entry publish_page(input bit [51:0] vpn, input bit guest,
        input bit [35:0] ppn);
        memblock_tlb_entry page;
        memblock_tlb_lookup_key_t key;
        key = data.mmu_csr_state.make_lookup_key(vpn, guest ? 2 : 0);
        page = new("store_address_page");
        page.lookup_key = key;
        page.s2xlate = guest ? 2 : 0;
        if (guest) begin
            page.s2_stage_active = 1;
            page.s2_translation_mode_at_build = 8;
            page.s2_tag = vpn[37:0];
            page.s2_entry_ppn_raw = ppn;
            page.s2_pte_r = 1; page.s2_pte_w = 1; page.s2_pte_x = 1;
            page.s2_pte_u = 1; page.s2_pte_a = 1; page.s2_pte_d = 1;
        end else begin
            page.s1_stage_active = 1;
            page.s1_translation_mode_at_build = 8;
            page.s1_tag = vpn[37:3]; page.s1_addr_low = vpn[2:0];
            page.s1_valididx[vpn[2:0]] = 1; page.s1_pteidx[vpn[2:0]] = 1;
            page.s1_entry_ppn_raw = ppn[35:3]; page.s1_ppn_low[vpn[2:0]] = ppn[2:0];
            page.s1_pte_v = 1; page.s1_pte_r = 1; page.s1_pte_w = 1;
            page.s1_pte_a = 1; page.s1_pte_d = 1;
        end
        page.entry_generation = data.allocate_tlb_entry_generation();
        page.payload_phase = memblock_tlb_entry::MEMBLOCK_TLB_PAYLOAD_FINALIZED;
        data.publish_live_tlb_entry(key, page, data.mmu_csr_state);
        return page;
    endfunction

    virtual task body();
        main_control_transaction tr;
        memblock_tlb_entry first_page, second_page;
        memblock_commit_observer saved_observer;
        soft_vector_rm_commit_sink sink;
        memblock_vector_rm::task_view_t item;
        memblock_vector_rm::address_candidate_t candidate, copy_candidate;
        memblock_vector_rm::address_byte_t byte_result;
        memblock_rm_readonly_api::vector_retained_view_t retained;
        soft_test_vector_rm_input_catcher catcher;
        soft_vector_store_address_residual_catcher residual;
        memblock_vector_rm::progress_view_t progress;
        int order[18] = '{0,1,2,3,4,5,6,7,8,9,10,11,12,13,15,16,17,14};
        string names[18] = '{"s1_writable", "s1_read_only", "s1_accessed_clear", "s1_dirty_clear",
            "supervisor_user_sum_off", "supervisor_user_sum_on", "mxr_not_write_permission",
            "g_stage_write_denied", "g_stage_dirty_clear", "pmp_read_allowed_write_denied",
            "pmp_frozen_generation", "cross_page_discontiguous", "cross_page_second_fault",
            "fault_then_missing_suffix", "missing_required_mapping", "all_mask_off",
            "pbmt_nc", "pbmt_io"};
        bit guest, cross_page, expected_fault, missing_input, expected_active;
        bit [23:0] expected_exception;
        bit [63:0] expected_pa, expected_va;
        int unsigned evaluated, missing, fault_bytes;
        string error_message;
        require_virtual_sqr();
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        seq_csr_common::init();
        require(seq_csr_common::get_pma_pmp_model_en(), "Store address fixture requires enabled permission model");
        data = common_data_transaction::get(); api = memblock_rm_readonly_api::get();
        fixture = soft_test_vector_static_sequence::type_id::create("store_address_static");
        issue_fixture = soft_test_vector_issue_sequence::type_id::create("store_address_issue");
        issue_fixture.ensure_dispatch_runtime_helpers();
        issue_fixture.scheduler = memblock_vector_issue_scheduler::type_id::create("store_address_scheduler");
        ctrl = lsq_ctrl_model::get();
        saved_observer = data.commit_observer;
        sink = new(); data.bind_commit_observer(sink);
        foreach (order[step]) begin
            int scenario = order[step];
            data.reset_all_tables(1); ctrl.reset();
            guest = scenario inside {7, 8};
            cross_page = scenario inside {11, 12, 13};
            missing_input = scenario == 14;
            tr = install_vector(0, 1, MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED);
            tr.src_0 = cross_page ? 64'h80001fff : 64'h80001000;
            tr.vec_table.static_cfg.vl = cross_page ? 2 : 1;
            tr.vec_table.static_cfg.stride = 4;
            tr.vec_table.static_cfg.vm = scenario != 15;
            tr.vec_table.static_cfg.src_mask = 0;
            tr.update_vaddr();
            data.mmu_csr_state.priv_dmode = 1;
            data.mmu_csr_state.priv_virt = guest;
            data.mmu_csr_state.satp_mode = guest ? 0 : 8;
            data.mmu_csr_state.vsatp_mode = 0;
            data.mmu_csr_state.hgatp_mode = guest ? 8 : 0;
            data.mmu_csr_state.priv_sum = scenario == 5;
            data.mmu_csr_state.priv_mxr = scenario == 6;
            data.mmu_csr_state.m_pbmt_en = 1;
            // PMP TOR覆盖物理域，读允许；两项定向配置故意禁止写。
            data.pma_pmp_model.apply_csr_write(12'h3b0, 64'h3fffffffffff, 1);
            data.pma_pmp_model.apply_csr_write(12'h3a0, scenario inside {9,10} ? 64'h09 : 64'h0b, 2);
            if (!missing_input && scenario != 15) begin
                first_page = publish_page(tr.src_0[63:12], guest, 36'h80001);
                case (scenario)
                    1: first_page.s1_pte_w = 0;
                    2: first_page.s1_pte_a = 0;
                    3: first_page.s1_pte_d = 0;
                    4,5: first_page.s1_pte_u = 1;
                    6: begin first_page.s1_pte_r = 0; first_page.s1_pte_w = 0; first_page.s1_pte_x = 1; end
                    7: first_page.s2_pte_w = 0;
                    8: first_page.s2_pte_d = 0;
                    13: first_page.s1_pte_w = 0;
                    16: first_page.s1_entry_pbmt = 1;
                    17: first_page.s1_entry_pbmt = 2;
                endcase
                if (cross_page && scenario != 13) begin
                    second_page = publish_page((tr.src_0 + 4096) >> 12, 0, 36'h90003);
                    if (scenario == 12) second_page.s1_pte_w = 0;
                end
            end
            data.check_main_table_complete();
            require(data.activate_vector_uid(0), "Store address activation failed");
            fire_vector(0, 1000 + scenario * 10);
            if (scenario == 10)
                data.pma_pmp_model.apply_csr_write(12'h3a0, 64'h0b, 2000);
            complete_data(0); // actual人为正常；expected必须仍由独立材料检出fault。
            data.get_status(0).rob_commit = 1;
            if (missing_input) begin
                error_message = "uid=0 required reference mapping missing position=0 byte=0 VA=0x80001000";
                catcher = new("VEC_RM_ADDRESS", error_message);
                uvm_report_cb::add(null, catcher);
            end
            data.publish_commit_event(0, MEMBLOCK_COMMIT_NORMAL);
            if (missing_input) begin
                uvm_report_cb::delete(null, catcher);
                require(catcher.caught_count == 1 && rm.read_task(0, item) &&
                    item.address_state == memblock_vector_rm::VECTOR_ADDRESS_ERROR &&
                    !rm.read_address_candidate(item.instance, candidate), "missing input fabricated PF or READY");
                // 最后一个负例保留粘性失败；换表不得把材料丢失洗成PASS。
                data.reset_all_tables(1); ctrl.reset();
                progress = rm.read_progress();
                require(progress.error_count == 0 && progress.plan_error_count == 0 &&
                    progress.context_error_count == 0 && progress.address_error_count == 0 &&
                    progress.lifecycle_error_count == 0 && progress.retained_count == 0 &&
                    progress.plan_pending_count == 0 && progress.next_uid == 0 && progress.main_count == 0 &&
                    !rm.read_task(0, item), "negative-case reset left unexpected task/error state");
                residual = new();
                uvm_report_cb::add(rm, residual);
                residual.explicit_audit = 1;
                require(!rm.audit_input_completion() && residual.count == 1, "missing input lost its sticky audit failure");
                residual.explicit_audit = 0;
                residual.final_armed = 1;
                `uvm_info("VEC_RM_STORE_ADDRESS_CASE", $sformatf("case=%s PASS; expected input error", names[scenario]), UVM_NONE)
                continue;
            end
            require(rm.read_task(0, item) && item.committed &&
                item.address_state == memblock_vector_rm::VECTOR_ADDRESS_READY &&
                rm.read_address_candidate(item.instance, candidate), "Store candidate missing");
            require(candidate.instance == item.instance && candidate.commit_sample == item.commit_sample &&
                !candidate.fault_commit, "Store address identity or actual/expected separation failed");
            // fixture固定LMUL=2、EEW=32；几何与VA从测试输入独立生成，不由候选反推。
            require(tr.vec_table.static_cfg.vlmul == 1 && tr.vec_table.static_cfg.veew == 2 &&
                tr.vec_table.static_cfg.vsew == 2 &&
                candidate.positions.size() == 2 * MEMBLOCK_DUT_VLEN / 32,
                "Store candidate lost fixture positions");
            evaluated = 0; missing = 0; fault_bytes = 0;
            foreach (candidate.positions[i]) begin
                expected_active = scenario != 15 && i < (cross_page ? 2 : 1);
                require(!candidate.positions[i].skipped_after_fault &&
                    candidate.positions[i].position_idx == i && candidate.positions[i].width_bytes == 4 &&
                    candidate.positions[i].needs_memory == expected_active &&
                    candidate.positions[i].bytes_by_offset.size() == (expected_active ? 4 : 0),
                    "Store suffix was mistaken for no-write or activity changed");
                foreach (candidate.positions[i].bytes_by_offset[b]) begin
                    byte_result = candidate.positions[i].bytes_by_offset[b];
                    expected_va = tr.src_0 + 64'(i * 4 + b);
                    require(byte_result.vaddr == expected_va && byte_result.effective_vaddr == expected_va,
                        "Store byte VA differs from fixture base/stride/offset");
                    expected_exception = 0;
                    if (scenario inside {1,2,3,4,6} ||
                        (scenario == 12 && expected_va[63:12] != tr.src_0[63:12]) ||
                        (scenario == 13 && expected_va[63:12] == tr.src_0[63:12])) expected_exception[15] = 1;
                    if (scenario inside {7,8}) expected_exception[23] = 1;
                    if (scenario inside {9,10,16,17}) expected_exception[7] = 1;
                    if (scenario == 13 && expected_va[63:12] != tr.src_0[63:12]) begin
                        require(byte_result.reference_missing && !byte_result.evaluated &&
                            !byte_result.pa_valid && byte_result.exception_vec == 0, "missing suffix fabricated a result");
                        missing++;
                        continue;
                    end
                    require(byte_result.evaluated && !byte_result.reference_missing &&
                        byte_result.exception_vec == expected_exception, "Store local exception differs from directed oracle");
                    // 页权限失败无PA；物理写拒绝仍有翻译所得PA，不能把两者混淆。
                    require(byte_result.pa_valid == !(|expected_exception[23:15]), "Store PA validity mismatch");
                    if (byte_result.pa_valid) begin
                        expected_pa = {16'b0, (cross_page && expected_va[63:12] != tr.src_0[63:12] ?
                            36'h90003 : 36'h80001), expected_va[11:0]};
                        require(byte_result.paddr == expected_pa &&
                            byte_result.permission_base <= expected_pa &&
                            byte_result.permission_base + byte_result.permission_size > expected_pa &&
                            byte_result.permission_base[47:12] == expected_pa[47:12], "Store PA or permission fragment incorrect");
                    end
                    evaluated++;
                    if (expected_exception != 0) fault_bytes++;
                end
            end
            expected_fault = !(scenario inside {0,5,11,15});
            require(candidate.has_local_fault == expected_fault && candidate.evaluated_bytes == evaluated &&
                candidate.missing_suffix_bytes == missing && (fault_bytes != 0) == expected_fault,
                "Store address coverage/fault counters incorrect");
            require(scenario != 13 || missing == 7, "missing Store suffix byte count incorrect");
            require(evaluated + missing == (scenario == 15 ? 0 : cross_page ? 8 : 4),
                "Store candidate omitted fixture access bytes or queried mask-off memory");
            copy_candidate = candidate;
            if (evaluated != 0) copy_candidate.positions[0].bytes_by_offset[0].paddr = '1;
            require(rm.read_address_candidate(item.instance, copy_candidate) &&
                (evaluated == 0 || copy_candidate.positions[0].bytes_by_offset[0].paddr ==
                    candidate.positions[0].bytes_by_offset[0].paddr), "address query exposed writable storage");
            release_fixture_ranges(0); data.try_retire_vector_uid(0);
            require(rm.read_retained(item.instance, retained) && rm.release_retained(item.instance) &&
                !rm.read_address_candidate(item.instance, copy_candidate) && rm.audit_input_completion(),
                "Store address lifecycle did not release cleanly");
            `uvm_info("VEC_RM_STORE_ADDRESS_CASE", $sformatf("case=%s evaluated=%0d missing=%0d fault_bytes=%0d PASS; software_only=1",
                names[scenario], evaluated, missing, fault_bytes), UVM_NONE)
        end
        data.bind_commit_observer(saved_observer);
        `uvm_info("VEC_RM_STORE_ADDRESS_PASS", $sformatf("cases=18 checks=%0d PASS; Store_effect/compare=NOT_RUN", checks), UVM_NONE)
    endtask
endclass
`endif
