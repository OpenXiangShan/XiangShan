`ifndef MEMBLOCK_VECTOR_RM_MEMORY_SOFT_VSEQ_SV
`define MEMBLOCK_VECTOR_RM_MEMORY_SOFT_VSEQ_SV

// 仅负例精确捕获预期残留；生产粘性失败不清除，其它报告继续抛出。
class soft_vector_memory_residual_catcher extends uvm_report_catcher;
    int unsigned count;
    bit explicit_audit, final_armed;
    function new(); super.new("memory_residual_catcher"); endfunction
    virtual function action_e catch();
        uvm_phase phase;
        if (get_severity() != UVM_ERROR || get_id() != "VEC_RM_RESIDUAL" ||
            get_message() != "unfinished vector inputs: reset=0 loss=1 retained=1 discovered=1/1; RM=NOT_RUN") return THROW;
        if (count == 0 && explicit_audit) begin count++; return CAUGHT; end
        phase = uvm_domain::get_common_domain().find(uvm_check_phase::get());
        if (count == 1 && final_armed && phase != null && phase.get_state() == UVM_PHASE_EXECUTING) begin
            count++;
            `uvm_info("VEC_RM_MEMORY_NEGATIVE_FINAL_PASS", "explicit/check_phase sticky rejection count=2 PASS", UVM_NONE)
            return CAUGHT;
        end
        return THROW;
    endfunction
endclass

// 软件专项只验算法/生命周期；复用人工页项helper，不冒充真实RTL执行覆盖。
class memblock_vector_rm_memory_soft_vseq extends memblock_vector_rm_store_address_soft_vseq;
    `uvm_object_utils(memblock_vector_rm_memory_soft_vseq)
    function new(string name = "memblock_vector_rm_memory_soft_vseq"); super.new(name); endfunction

    function void check_sparse_memory();
        vector_reference_memory memory;
        vector_reference_memory::written_byte_t producer;
        byte unsigned value;
        bit from_store;
        bit [47:0] pa;
        longint unsigned queries;
        memory = new();
        mem_access_base_sequence::initialize_shared_memory_state(0, 0, 0);
        memory.synchronize(mem_access_base_sequence::shared_mem_generation);
        pa = 48'h800003ff;
        require(!memory.read_byte(pa, value, from_store, producer), "missing backing fabricated zero");
        mem_access_base_sequence::ensure_main_line(pa[47:10]);
        mem_access_base_sequence::main_mem[pa[47:10]][pa[9:0]*8 +: 8] = 0;
        require(memory.read_byte(pa, value, from_store, producer) && value == 0 && !from_store,
            "valid zero initial byte was lost");
        queries = memory.backing_queries;
        require(memory.read_byte(pa-1, value, from_store, producer) && memory.backing_queries == queries,
            "cached backing generated a repeated software query");
        memory.write_byte(pa, 8'haa, 1, 0, 0);
        require(memory.read_byte(pa, value, from_store, producer) && from_store && value == 8'haa && producer.uid == 0,
            "older Store did not override backing");
        memory.write_byte(pa, 8'hbb, 1, 1, 6);
        require(memory.read_byte(pa, value, from_store, producer) && value == 8'hbb && producer.uid == 1 &&
            producer.table_generation == 1 && producer.position == 6,
            "later overlapping element did not override one PA byte");
        memory.synchronize(mem_access_base_sequence::shared_mem_generation);
        require(memory.read_byte(pa, value, from_store, producer) && value == 8'hbb, "same memory lifetime cleared Store effects");
        memory.write_byte(pa, 8'hcc, 2, 0, 3);
        require(memory.read_byte(pa, value, from_store, producer) && value == 8'hcc &&
            producer.table_generation == 2 && producer.uid == 0 && producer.position == 3,
            "new table UID reused an old producer identity or lost its write");
        require(!memory.read_byte(pa+1, value, from_store, producer), "cross-1024B lookup borrowed earlier block");
        mem_access_base_sequence::ensure_main_line((pa+1) >> 10);
        require(memory.read_byte(pa+1, value, from_store, producer) && !from_store, "cross-block backing unavailable");
        memory.write_byte(48'hffff_ffff_ffff, 8'hc3, 2, 2, 0);
        require(memory.read_byte(48'hffff_ffff_ffff, value, from_store, producer) && value == 8'hc3,
            "high physical address was truncated");
        mem_access_base_sequence::initialize_shared_memory_state(0, 0, 0);
        memory.synchronize(mem_access_base_sequence::shared_mem_generation);
        require(memory.written_count() == 0 && !memory.read_byte(pa, value, from_store, producer),
            "rebuilt physical memory reused old Store/cache data");
        `uvm_info("VEC_RM_MEMORY_SOFT_CASE", "sparse backing/zero/overlap/cache/block/lifetime/high-PA PASS", UVM_NONE)
    endfunction

    virtual task body();
        main_control_transaction tr;
        memblock_commit_observer saved_observer;
        soft_vector_rm_commit_sink sink;
        memblock_vector_rm::task_view_t item;
        memblock_vector_rm::memory_candidate_t candidate, old_candidate;
        memblock_rm_readonly_api::vector_instance_view_t old_instance;
        memblock_vector_rm::memory_progress_t before_p, after_p;
        memblock_vec_runtime_event_t ev;
        bit [63:0] expected;
        int unsigned valid_count;
        memblock_tlb_entry second_page;
        soft_test_vector_rm_input_catcher catcher;
        soft_vector_memory_residual_catcher residual;
        require_virtual_sqr();
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "production vector RM missing");
        seq_csr_common::init();
        require(!seq_csr_common::get_pma_pmp_model_en(), "memory software fixture requires permission model disabled");
        data = common_data_transaction::get(); api = memblock_rm_readonly_api::get();
        fixture = soft_test_vector_static_sequence::type_id::create("memory_static");
        issue_fixture = soft_test_vector_issue_sequence::type_id::create("memory_issue");
        issue_fixture.ensure_dispatch_runtime_helpers();
        issue_fixture.scheduler = memblock_vector_issue_scheduler::type_id::create("memory_scheduler");
        ctrl = lsq_ctrl_model::get();
        check_sparse_memory();
        saved_observer = data.commit_observer; sink = new(); data.bind_commit_observer(sink);
        rm.enable_memory_stage();
        for (int scenario = 0; scenario < 5; scenario++) begin
            data.reset_all_tables(1); ctrl.reset();
            tr = install_vector(0, 1, MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED);
            tr.src_0 = 64'h80001000;
            tr.vec_table.static_cfg.stride = scenario == 0 ? 0 : scenario == 1 ? 1 : 4;
            tr.vec_table.static_cfg.vl = scenario == 4 ? 0 : 8;
            tr.vec_table.static_cfg.vm = scenario != 2;
            tr.vec_table.static_cfg.src_mask = 0;
            tr.update_vaddr();
            foreach (tr.vec_table.uop[u])
                for (int b = 0; b < MEMBLOCK_DUT_VLEN/8; b++) tr.vec_table.uop[u].src2[b*8 +: 8] = 8'(u*32+b+1);
            data.mmu_csr_state.priv_dmode = 3; data.mmu_csr_state.priv_virt = 0; data.mmu_csr_state.satp_mode = 0;
            data.check_main_table_complete();
            require(data.activate_vector_uid(0), "memory software activation failed");
            fire_vector(0, 300 + scenario*20);
            complete_data(0);
            data.get_status(0).rob_commit = 1;
            data.publish_commit_event(0, MEMBLOCK_COMMIT_NORMAL);
            release_fixture_ranges(0); data.try_retire_vector_uid(0);
            rm.service_tasks();
            require(rm.read_task(0, item) && rm.read_memory_candidate(item.instance, candidate),
                "normal Store reference effects not ready");
            valid_count = 0;
            foreach (candidate.positions[i]) foreach (candidate.positions[i].bytes_by_offset[b]) begin
                require(candidate.positions[i].bytes_by_offset[b].valid, "normal Store effect byte lost");
                expected = tr.vec_table.uop[item.access_plan.positions[i].source_data_uop].src2 >>
                    (8*((i*4) % (MEMBLOCK_DUT_VLEN/8)));
                require(candidate.positions[i].bytes_by_offset[b].value == expected[b*8 +: 8] &&
                    candidate.positions[i].bytes_by_offset[b].paddr == tr.src_0 + 64'(i*tr.vec_table.static_cfg.stride+b),
                    "Store effect input byte or PA mismatch");
                valid_count++;
            end
            require(candidate.write_bytes == valid_count && valid_count == (scenario inside {2,4} ? 0 : 32),
                "mask/VL=0/normal Store effect count mismatch");
            before_p = rm.read_memory_progress(); rm.service_tasks(); after_p = rm.read_memory_progress();
            require(before_p == after_p && before_p.next_uid == 0, "ready UID advanced without a consumer");
            old_instance = item.instance;
            require(rm.release_retained(item.instance) && !rm.read_memory_candidate(old_instance, old_candidate),
                "explicit consumption did not invalidate candidate");
            rm.service_tasks(); require(rm.audit_input_completion(), "Store memory software residual");
            `uvm_info("VEC_RM_MEMORY_SOFT_CASE", $sformatf("Store scenario=%0d bytes=%0d PASS", scenario, valid_count), UVM_NONE)
        end
        // 独立页权限确定element2异常；实际vstart只作核对，不参与预期裁剪。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0, 1, MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED);
        tr.src_0 = 64'h80001ff8;
        tr.vec_table.static_cfg.stride = 4; tr.vec_table.static_cfg.vl = 4;
        tr.update_vaddr();
        data.mmu_csr_state.priv_dmode = 1; data.mmu_csr_state.priv_virt = 0;
        data.mmu_csr_state.satp_mode = 8;
        void'(publish_page(52'h80001, 0, 36'h80001));
        second_page = publish_page(52'h80002, 0, 36'h90003);
        second_page.s1_pte_w = 0;
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "fault prefix activation failed");
        fire_vector(0, 500); complete_data(1);
        data.vec_runtime_table[0].uop[0].wb_snapshot.valid = 1;
        data.vec_runtime_table[0].uop[0].wb_snapshot.vstart = 2;
        data.get_status(0).rob_commit = 1;
        data.publish_commit_event(0, MEMBLOCK_COMMIT_FAULT);
        ev = '{kind:MEMBLOCK_VEC_CANCEL, uid:0, dynamic_epoch:data.vec_runtime_table[0].dynamic_epoch, default:'0};
        require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "fault prefix cancel failed");
        release_fixture_ranges(0); data.try_retire_vector_uid(0);
        rm.service_tasks();
        require(rm.read_task(0, item) && rm.read_memory_candidate(item.instance, candidate) &&
            candidate.fault && candidate.fault_position == 2 && candidate.expected_exception == 24'h008000 &&
            candidate.write_bytes == 8, "faulting Store did not retain exactly two legal elements");
        foreach (candidate.positions[i]) foreach (candidate.positions[i].bytes_by_offset[b])
            require(candidate.positions[i].bytes_by_offset[b].valid == (i < 2),
                "Store fault prefix/suffix activity mismatch");
        require(rm.release_retained(item.instance) && rm.audit_input_completion(), "fault prefix residual");
        `uvm_info("VEC_RM_MEMORY_SOFT_CASE", "fault prefix elements=2 bytes=8 PASS", UVM_NONE)

        // 故意让实际异常与Bare参考输入冲突；必须拒绝候选，且保留失败到最终审计。
        data.reset_all_tables(1); ctrl.reset();
        tr = install_vector(0, 1, MEMBLOCK_VEC_FORM_NORMAL, MEMBLOCK_VEC_MODE_STRIDED);
        tr.src_0 = 64'h80001000; tr.vec_table.static_cfg.stride = 4; tr.update_vaddr();
        data.mmu_csr_state.priv_dmode = 3; data.mmu_csr_state.priv_virt = 0;
        data.mmu_csr_state.satp_mode = 0;
        data.check_main_table_complete();
        require(data.activate_vector_uid(0), "negative Store activation failed");
        fire_vector(0, 520); complete_data(1);
        data.vec_runtime_table[0].uop[0].wb_snapshot.valid = 1;
        data.vec_runtime_table[0].uop[0].wb_snapshot.vstart = 2;
        data.get_status(0).rob_commit = 1;
        data.publish_commit_event(0, MEMBLOCK_COMMIT_FAULT);
        ev = '{kind:MEMBLOCK_VEC_CANCEL, uid:0, dynamic_epoch:data.vec_runtime_table[0].dynamic_epoch, default:'0};
        require(data.apply_vector_runtime_event(ev) == MEMBLOCK_VEC_APPLIED, "negative boundary cancel failed");
        catcher = new("VEC_RM_MEMORY", "uid=0 Store boundary mismatch expected fault=0 element=0 exception=000000 actual fault=1 element=2 exception=008000");
        uvm_report_cb::add(rm, catcher);
        release_fixture_ranges(0); data.try_retire_vector_uid(0); rm.service_tasks();
        uvm_report_cb::delete(rm, catcher);
        before_p = rm.read_memory_progress();
        require(catcher.caught_count == 1 && rm.read_task(0, item) &&
            !rm.read_memory_candidate(item.instance, candidate) && before_p.errors == 1 &&
            before_p.ready == 0 && before_p.next_uid == 0,
            "wrong actual vstart/fault was accepted or advanced the ordered cursor");
        residual = new(); uvm_report_cb::add(rm, residual);
        residual.explicit_audit = 1;
        require(!rm.audit_input_completion(), "boundary failure lost sticky residual");
        residual.explicit_audit = 0; residual.final_armed = 1;
        require(residual.count == 1, "explicit negative residual was not caught exactly once");
        `uvm_info("VEC_RM_MEMORY_SOFT_CASE", "wrong actual boundary rejected; final audit pending PASS", UVM_NONE)
        data.bind_commit_observer(saved_observer);
        `uvm_info("VEC_RM_MEMORY_SOFT_PASS", $sformatf("checks=%0d software only; RTL coverage NOT_RUN", checks), UVM_NONE)
    endtask
endclass
`endif
