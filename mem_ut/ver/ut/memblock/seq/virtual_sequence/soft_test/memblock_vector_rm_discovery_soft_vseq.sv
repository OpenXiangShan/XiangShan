`ifndef MEMBLOCK_VECTOR_RM_DISCOVERY_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_DISCOVERY_SOFT_VSEQ__SV

// 抽象职责：直接检查env中真实向量RM的自动任务发现；仅人工建表，不驱动DUT。
// 本类在tc_pkg中包含，因为seq_pkg编译时env组件类型尚未定义，不能反向import。
class memblock_vector_rm_discovery_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_rm_discovery_soft_vseq)
    memblock_vector_rm rm;
    common_data_transaction data;
    soft_test_vector_static_sequence fixture;
    int unsigned checks;

    function new(string name = "memblock_vector_rm_discovery_soft_vseq");
        super.new(name);
    endfunction

    function void require(input bit condition, input string message);
        checks++;
        if (!condition) `uvm_fatal("VEC_RM_DISCOVERY_TEST", message)
    endfunction

    function main_control_transaction add_vector(
        input memblock_uid_t uid,
        input bit store = 0,
        input memblock_vec_form_e form = MEMBLOCK_VEC_FORM_NORMAL,
        input memblock_vec_mode_e mode = MEMBLOCK_VEC_MODE_UNIT_STRIDE
    );
        main_control_transaction tr;
        tr = fixture.directed_vector(uid, form, mode,
            form == MEMBLOCK_VEC_FORM_MASK_LOAD ? 0 : 2,
            form == MEMBLOCK_VEC_FORM_MASK_LOAD ? 0 : 2,
            1, 6, seq_csr_common::get_main_vaddr_base() + 4096 + uid * 128, -8);
        memblock_vector_static_builder::set_direction(tr, !store);
        data.set_main_transaction(uid, tr);
        void'(data.alloc_uid());
        return tr;
    endfunction

    function void add_scalar(input memblock_uid_t uid);
        main_control_transaction tr;
        tr = main_control_transaction::type_id::create("scalar_fixture");
        tr.uid = uid;
        tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        fixture.apply_op_class_template(tr, MEMBLOCK_LSUOP_LD);
        tr.src_0 = seq_csr_common::get_main_vaddr_base() + 8192;
        tr.update_vaddr();
        data.set_main_transaction(uid, tr);
        void'(data.alloc_uid());
    endfunction

    // 真实后台线程的有界等待；不调用service_tasks，避免测试自己代替自动发现。
    task wait_for_discovery(input int unsigned count, input int unsigned ready);
        memblock_vector_rm::progress_view_t progress;
        repeat (12) begin
            #1ns;
            progress = rm.read_progress();
            if (progress.next_uid == count && progress.ready_count == ready) return;
        end
        `uvm_fatal("VEC_RM_DISCOVERY_TEST", "automatic discovery did not reach expected progress")
    endtask

    virtual task body();
        memblock_vector_rm::progress_view_t progress, before_progress;
        memblock_vector_rm::task_view_t item, again;
        memblock_rm_readonly_api::status_view_t status;
        memblock_rm_readonly_api::vector_catalog_view_t catalog;
        memblock_rm_readonly_api api;
        soft_test_vector_rm_input_catcher catcher;
        main_control_transaction tr;
        common_data_transaction saved_owner;
        uvm_component scalar_rm;
        memblock_uid_t uid;
        longint unsigned old_generation;
        require_virtual_sqr();
        scalar_rm = uvm_top.find("uvm_test_top.env.rm");
        require(scalar_rm != null, "env.rm not found");
        require(scalar_rm.get_type_name() == "memblock_rm_static_fixture",
                "use soft_test_tc_vector_rm_discovery: artificial tables must not enter the scalar production checker");
        require($cast(rm, uvm_top.find("uvm_test_top.env.vector_rm")), "real env.vector_rm not found");
        seq_csr_common::init();
        data = common_data_transaction::get();
        fixture = soft_test_vector_static_sequence::type_id::create("fixture");
        api = memblock_rm_readonly_api::get();

        // 仅同步探测缺owner，不让后台线程在人工换owner窗口运行。
        saved_owner = common_data_transaction::m_inst;
        common_data_transaction::m_inst = null;
        require(!api.try_read_vector_catalog_for_rm(catalog) && catalog == '0 &&
                common_data_transaction::m_inst == null, "catalog query lazily created a missing owner");
        common_data_transaction::m_inst = saved_owner;

        // 发布前后台不得看到半成品；两个不同主表可在相邻轮询间完成重建。
        data.reset_all_tables(15);
        #2ns;
        progress = rm.read_progress();
        require(progress.next_uid == 0 && progress.task_count == 0, "unpublished table was discovered");
        uid = 0;
        add_scalar(uid++);
        for (int store = 0; store <= 1; store++) begin
            for (int form = int'(MEMBLOCK_VEC_FORM_NORMAL); form <= int'(MEMBLOCK_VEC_FORM_FOF); form++) begin
                if (store && form inside {int'(MEMBLOCK_VEC_FORM_MASK_LOAD), int'(MEMBLOCK_VEC_FORM_FOF)}) continue;
                for (int mode = 0; mode < 4; mode++) begin
                    if (form != int'(MEMBLOCK_VEC_FORM_NORMAL) && mode != 0) continue;
                    tr = add_vector(uid++, store, memblock_vec_form_e'(form), memblock_vec_mode_e'(mode));
                end
            end
            add_scalar(uid++);
        end
        require(uid == 15, "matrix fixture count mismatch");
        data.check_main_table_complete();
        wait_for_discovery(15, 12);
        progress = rm.read_progress();
        require(progress.task_count == 12 && progress.load_count == 7 && progress.store_count == 5 &&
                progress.scalar_count == 3 && progress.pending_count == 0 && progress.error_count == 0,
                "matrix direction/count mismatch");
        old_generation = progress.table_generation;
        for (uid = 0; uid < 15; uid++) begin
            tr = data.main_table_by_uid[uid];
            if (tr.op_class == MEMBLOCK_OP_CLASS_INT_LOAD) begin
                require(!rm.read_task(uid, item) && item.static_input.data_uops.size() == 0,
                        "scalar UID created a vector task or left stale output");
                continue;
            end
            require(rm.read_task(uid, item), $sformatf("missing vector task uid=%0d", uid));
            require(item.uid == uid && item.table_generation == old_generation &&
                    item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_READY &&
                    item.static_input.cfg === tr.vec_table.static_cfg &&
                    item.static_input.base_addr == tr.src_0 &&
                    item.static_input.data_uops.size() == tr.vec_table.uop.size() &&
                    (item.kind == memblock_vector_rm::VECTOR_TASK_STORE) ==
                    (tr.op_class == MEMBLOCK_OP_CLASS_V_STORE), "task identity/input mismatch");
            require(api.read_status_for_rm(uid, status) && !status.enq && !status.writeback && !status.terminal_done,
                    "discovery waited for or changed DUT lifecycle");
            require(!data.vec_runtime_table.exists(uid), "discovery created vector runtime");
            foreach (item.static_input.data_uops[i])
                require(item.static_input.data_uops[i] === tr.vec_table.uop[i], "task DATA copy mismatch");
            // 只修改查询副本，不能污染RM内部任务或主表。
            item.static_input.base_addr = 0;
            item.static_input.cfg.src_mask = 0;
            item.static_input.data_uops[0].src2 = '1;
            require(rm.read_task(uid, again) && again.static_input.base_addr == tr.src_0 &&
                    again.static_input.cfg === tr.vec_table.static_cfg &&
                    again.static_input.data_uops[0] === tr.vec_table.uop[0], "task query exposed mutable storage");
            `uvm_info("VEC_RM_DISCOVERY_TEST", $sformatf("matrix PASS uid=%0d form=%0d mode=%0d store=%0d",
                      uid, tr.vec_table.static_cfg.v_form, tr.vec_table.static_cfg.v_mode,
                      tr.op_class == MEMBLOCK_OP_CLASS_V_STORE), UVM_LOW)
        end
        before_progress = rm.read_progress();
        #3ns;
        progress = rm.read_progress();
        require(progress === before_progress, "unchanged table created duplicate tasks");

        // 同大小、同UID且没有等待轮询的重建，必须被代次识别而不是误用旧任务。
        data.reset_all_tables(15);
        for (uid = 0; uid < 15; uid++) tr = add_vector(uid, 1);
        data.check_main_table_complete();
        wait_for_discovery(15, 15);
        progress = rm.read_progress();
        require(progress.table_generation > old_generation && progress.load_count == 0 &&
                progress.store_count == 15 && progress.scalar_count == 0 && rm.read_task(1, item) &&
                item.kind == memblock_vector_rm::VECTOR_TASK_STORE, "same-size rebuilt table reused old tasks");

        // 超过单次64项预算：显式同步服务验证游标边界，不把整表扫描混入每拍路径。
        data.reset_all_tables(132);
        for (uid = 0; uid < 132; uid++) tr = add_vector(uid);
        data.check_main_table_complete();
        rm.service_tasks();
        progress = rm.read_progress();
        require(progress.next_uid == 64 && progress.ready_count == 64 && !rm.read_task(64, item),
                "first bounded service exceeded 64 items");
        rm.service_tasks();
        progress = rm.read_progress();
        require(progress.next_uid == 128 && progress.ready_count == 128, "second service did not advance cursor");
        wait_for_discovery(132, 132);
        require(rm.read_task(131, item) && item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_READY,
                "later UID did not advance independently of unfinished UID0");

        // 坏静态输入留ERROR；后续UID仍建好，不重试同一个坏输入刷屏。
        data.reset_all_tables(3);
        tr = add_vector(0);
        tr.vec_table = null;
        tr = add_vector(1);
        tr = add_vector(2, 1);
        data.check_main_table_complete();
        catcher = new("VEC_RM_INPUT", "published vector table is missing uid=0");
        uvm_report_cb::add(null, catcher);
        rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        require(catcher.caught_count == 1 && rm.read_task(0, item) &&
                item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_ERROR &&
                item.input_reason == "published vector table is missing uid=0", "bad input was not retained as ERROR");
        progress = rm.read_progress();
        require(progress.next_uid == 3 && progress.task_count == 3 && progress.ready_count == 2 &&
                progress.error_count == 1 && progress.pending_count == 0 && rm.read_task(2, item),
                "bad input blocked later tasks");
        before_progress = progress;
        #2ns;
        progress = rm.read_progress();
        require(progress === before_progress, "ERROR input retried unexpectedly");

        // 主表身份损坏在分类前报错，不能被当成标量静默跳过。
        data.reset_all_tables(2);
        tr = add_vector(0);
        tr.uid = 1;
        tr = add_vector(1);
        data.check_main_table_complete();
        catcher = new("VEC_RM_DISCOVERY", "main entry identity mismatch uid=0 entry_uid=1");
        uvm_report_cb::add(null, catcher);
        rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        progress = rm.read_progress();
        require(catcher.caught_count == 1 && progress.next_uid == 2 && progress.error_count == 1 &&
                progress.task_count == 1 && progress.ready_count == 1 && !rm.read_task(0, item) && rm.read_task(1, item),
                "identity error was skipped or blocked later task");

        // 主表发布后的空项是输入错误，不是尚未就绪；后续UID仍可发现。
        data.reset_all_tables(2);
        tr = add_vector(0);
        tr = add_vector(1);
        data.check_main_table_complete();
        data.main_table_by_uid[0] = null;
        catcher = new("RM_READONLY_API", "main_transaction query miss: uid=0 has no table entry");
        uvm_report_cb::add(null, catcher);
        rm.service_tasks();
        uvm_report_cb::delete(null, catcher);
        progress = rm.read_progress();
        require(catcher.caught_count == 1 && progress.next_uid == 2 && progress.error_count == 1 &&
                progress.ready_count == 1 && !rm.read_task(0, item) && rm.read_task(1, item),
                "published missing main entry was retried or blocked later task");

        // 缩小并保持未发布：旧任务立即消除；全标量发布不创建向量任务。
        data.reset_all_tables(1);
        #2ns;
        progress = rm.read_progress();
        require(progress.task_count == 0 && progress.next_uid == 0 && !rm.read_task(1, item),
                "unpublished rebuild retained stale tasks");
        add_scalar(0);
        data.check_main_table_complete();
        wait_for_discovery(1, 0);
        progress = rm.read_progress();
        require(progress.scalar_count == 1 && progress.task_count == 0 && progress.error_count == 0,
                "scalar-only table created vector work");
        require(api.try_read_vector_catalog_for_rm(catalog) && catalog.published &&
                catalog.main_count == 1 && catalog.generation == progress.table_generation,
                "catalog does not match published table");
        `uvm_info("VEC_RM_DISCOVERY_TEST", $sformatf("discovery checks=%0d PASS; prediction/checking NOT_RUN", checks), UVM_LOW)
    endtask
endclass

`endif
