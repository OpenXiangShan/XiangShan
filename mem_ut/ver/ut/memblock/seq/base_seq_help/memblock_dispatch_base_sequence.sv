//=========================================================
//File name    : memblock_dispatch_base_sequence.sv
//Author       : OpenAI_Codex
//Module name  : memblock_dispatch_base_sequence
//Discribution : dispatch framework base sequence entry
//Date         : 2026-05-18
//=========================================================
`ifndef MEMBLOCK_DISPATCH_BASE_SEQUENCE__SV
`define MEMBLOCK_DISPATCH_BASE_SEQUENCE__SV

class memblock_dispatch_base_sequence extends uvm_sequence;

    // 中文注释：AUTO 建表期的 CSR/SFence 预约状态。next_uid 只在 [0,N) 有效；
    // 越过 N 的候选直接丢弃，绝不挤占末尾 check_store 保留位。
    typedef struct {
        bit               enabled;
        bit               target_valid;
        longint unsigned  next_uid;
    } memblock_control_reservation_plan_t;

    typedef struct {
        bit               valid;
        memblock_uid_t    lr_uid;
        memblock_uid_t    sc_uid;
        bit [8:0]         sc_fuOpType;
        bit               same_addr;
        bit [63:0]        lr_src_0;
        bit [63:0]        lr_imm;
        bit               lr_expect_misaligned;
        int unsigned      lr_alignment_bytes;
        int unsigned      selected_dist;
    } memblock_lr_sc_reservation_t;

    // 中文注释：一个 CAS 成功前置组的冻结描述。规划时整体写入，成员构造只读；
    // origin/low 是当拍替换的 UID，high 仅 Q 有效，owner 是未来 CAS，距离从最后
    // Store 起算。四份数据按 compare/new low/high 排列，不依赖未来 UID 的派生。
    typedef struct packed {
        bit valid;
        memblock_uid_t origin_uid;
        memblock_uid_t store_low_uid;
        bit store_high_valid;
        memblock_uid_t store_high_uid;
        memblock_uid_t cas_uid;
        bit [8:0] cas_fuOpType;
        bit [63:0] address;
        bit [63:0] compare_low;
        bit [63:0] compare_high;
        bit [63:0] new_low;
        bit [63:0] new_high;
        int unsigned selected_distance;
    } memblock_cas_prefill_group_t;

    common_data_transaction data;
    lsq_ctrl_model          lsq_ctrl;
    issue_queue_scheduler   issue_sched;
    issue_field_assigner    field_assigner;
    writeback_status_handler writeback_handler;
    dispatch_monitor_batch_handler monitor_batch_handler;
    exception_redirect_replay_handler exception_handler;
    lsq_commit_handler monitor_commit_handler;
    memblock_control_barrier_service control_barrier_service;
    dispatch_monitor_event_adapter monitor_adapter;
    // 中文注释：主 dispatch sequence 的公共运行期 helper 初始化完成标记。
    // 写入：pre_body() 或 build_main_table() 首次进入时。
    // 作用：child sequence 经 uvm_do_on 启动时不会执行 pre_body()，因此建表入口必须
    // 自行保证 helper 已构造且 LSQ runtime 已复位；同一 sequence 内不得重复复位。
    bit dispatch_runtime_helpers_initialized;
    main_control_transaction manual_main_table_by_rob[int unsigned];
    memblock_lr_sc_reservation_t sc_reservation_by_uid[memblock_uid_t];
    // 中文注释：只保存尚未生成的 Q 高 Store / CAS owner，消费时精确删除；low
    // Store 直接替换当前位置。每次建表清空，地址保护只扫描仍 pending 的 owner。
    memblock_cas_prefill_group_t cas_prefill_store_high_by_uid[memblock_uid_t];
    memblock_cas_prefill_group_t cas_prefill_owner_by_uid[memblock_uid_t];
    // 中文注释：正式提交后保留完整组供建表后审计，消费成员不删除；下一次建表清空。
    memblock_cas_prefill_group_t cas_prefill_group_audit_q[$];
    memblock_boundary_profile_candidate_t boundary_profile_cache[$];
    bit boundary_candidate_cache_built;

    `uvm_object_utils(memblock_dispatch_base_sequence)

    extern function new(string name = "memblock_dispatch_base_sequence");
    extern virtual task pre_body();
    extern virtual task body();
    extern virtual task post_body();
    extern virtual task ensure_dispatch_runtime_helpers();
    extern virtual task build_main_table();
    // 中文注释：static_only=1 仅建第三章主表，不初始化 status 或发布 runtime ready。
    // 默认 0 完全保留原标量调用；向量尚未实现运行期，必须显式使用静态入口。
    extern virtual task build_random_main_table(input int unsigned main_trans_num_i,
                                               input bit static_only = 1'b0);
    extern virtual task build_control_auto_main_table(input int unsigned normal_main_trans_num);
    extern virtual task import_manual_main_table();
    extern virtual task route_all_issue_queues();
    extern virtual function void collect_csr_runtime_events();
    extern virtual function void collect_runtime_context_events();
    extern virtual task collect_monitor_event_batch();
    extern virtual task exception_redirect_replay_task();
    extern virtual function void clear_manual_main_table();
    extern virtual function void set_manual_main_transaction(input int unsigned rob_key,
                                                             input main_control_transaction tr);
    extern virtual function void randomize_main_transaction(input main_control_transaction tr,
                                                            input memblock_uid_t uid,
                                                            input memblock_rob_key_t rob_key);
    extern virtual function bit is_lr_fuoptype(input bit [8:0] fuOpType);
    extern virtual function bit is_cas_fuoptype(input bit [8:0] fuOpType);
    extern virtual function int unsigned randomize_cas_prefill_distance();
    extern virtual function bit uid_reserved_for_companion(
        input memblock_uid_t uid, input bit control0_valid, input memblock_uid_t control0,
        input bit control1_valid, input memblock_uid_t control1,
        input int unsigned check_store_uid);
    extern virtual function bit find_next_free_companion_uid(
        input longint unsigned start_uid, input int unsigned table_limit,
        input bit control0_valid, input memblock_uid_t control0,
        input bit control1_valid, input memblock_uid_t control1,
        output memblock_uid_t selected_uid);
    extern virtual function bit try_plan_cas_prefill(
        input main_control_transaction original_cas, input int unsigned table_limit,
        input bit control0_valid, input memblock_uid_t control0,
        input bit control1_valid, input memblock_uid_t control1,
        output main_control_transaction replacement_store);
    extern virtual function main_control_transaction make_cas_prefill_store_transaction(
        input memblock_cas_prefill_group_t group, input bit high_half,
        input memblock_rob_key_t rob_key);
    extern virtual function main_control_transaction make_reserved_cas_transaction(
        input memblock_cas_prefill_group_t group, input memblock_rob_key_t rob_key);
    extern virtual function main_control_transaction consume_cas_prefill_reservation(
        input memblock_uid_t uid, input memblock_rob_key_t rob_key, input bit high_half);
    extern virtual function bit cas_prefill_write_overlaps(
        input main_control_transaction tr, input memblock_cas_prefill_group_t group);
    extern virtual function bit overlaps_pending_cas_prefill(input main_control_transaction tr);
    extern virtual function bit cas_prefill_address_conflicts(input memblock_cas_prefill_group_t group);
    extern virtual function void avoid_pending_cas_prefill_write_overlap(input main_control_transaction tr);
    extern virtual function void check_all_cas_prefill_groups(input int unsigned table_limit);
    extern virtual function int unsigned randomize_lr_sc_distance();
    extern virtual function void try_reserve_paired_sc(
        input main_control_transaction lr_tr,
        input int unsigned table_limit,
        input bit reserved_uid0_valid,
        input memblock_uid_t reserved_uid0,
        input bit reserved_uid1_valid,
        input memblock_uid_t reserved_uid1);
    extern virtual function main_control_transaction make_paired_sc_transaction(
        input memblock_lr_sc_reservation_t reservation,
        input memblock_rob_key_t rob_key);
    extern virtual function void reschedule_control_reservation(
        ref memblock_control_reservation_plan_t plan,
        input longint unsigned base_uid,
        input int min_interval,
        input int max_interval,
        input int unsigned normal_main_trans_num);
    extern virtual function main_control_transaction make_control_main_transaction(
        input string tr_name,
        input memblock_uid_t uid,
        input memblock_op_class_e op_class,
        input memblock_rob_key_t rob_key);
    extern virtual function void validate_control_main_table_entry(
        input main_control_transaction tr,
        input string caller);
    extern virtual function void check_main_table_control_policy(
        input string caller);
    extern virtual function void check_control_auto_main_table_structure(
        input int unsigned normal_main_trans_num,
        input string caller);
    extern virtual function memblock_op_class_e select_op_class_by_weight();
    extern virtual function void apply_minimal_op_template(input main_control_transaction tr);
    extern virtual function void apply_legal_addr_template(input main_control_transaction tr);
    extern virtual function void apply_amo_address_policy(input main_control_transaction tr);
    extern virtual function void build_boundary_candidate_cache();
    extern virtual function void generate_boundary_op_from_cache(input main_control_transaction tr);
    extern virtual function void apply_op_class_template(input main_control_transaction tr,
                                                         input bit [8:0] fuOpType);
    extern virtual function void apply_boundary_addr_template(input main_control_transaction tr,
                                                              input memblock_boundary_profile_e profile,
                                                              input int unsigned size_bytes);
    extern virtual function void check_boundary_full_vaddr_span(input main_control_transaction tr,
                                                                 input int unsigned size_bytes,
                                                                 input string caller);
    extern virtual function bit [63:0] gen_final_vaddr_by_profile(input memblock_boundary_profile_e profile,
                                                                   input int unsigned size_bytes,
                                                                   input memblock_op_class_e op_class);
    extern virtual function void check_boundary_profile(input main_control_transaction tr,
                                                        input string caller);
    extern virtual function memblock_boundary_profile_e classify_boundary_profile(input bit [63:0] vaddr,
                                                                                  input int unsigned size_bytes);
    extern virtual function bit boundary_profile_supported_for_op(input memblock_op_class_e op_class,
                                                                  input memblock_boundary_profile_e profile);
    extern virtual function bit boundary_profile_supported_for_fuop(input memblock_op_class_e op_class,
                                                                    input bit [8:0] fuOpType,
                                                                    input memblock_boundary_profile_e profile,
                                                                    input int unsigned size_bytes);
    extern virtual function void enumerate_boundary_profiles(ref memblock_boundary_profile_e profiles[$]);
    extern virtual function void enumerate_op_classes(ref memblock_op_class_e op_classes[$]);
    extern virtual function void enumerate_fuoptypes(input memblock_op_class_e op_class,
                                                     ref bit [8:0] fuops[$]);
    extern virtual function bit fuop_belongs_to_op_class(input memblock_op_class_e op_class,
                                                         input bit [8:0] fuOpType);
    extern virtual function int unsigned get_op_class_weight(input memblock_op_class_e op_class);
    extern virtual function int unsigned get_fuop_weight(input memblock_op_class_e op_class,
                                                         input bit [8:0] fuOpType);
    extern virtual function bit [8:0] pick_fuop_by_weight(input memblock_op_class_e op_class,
                                                          input string caller);
    extern virtual function bit [8:0] default_fuop_by_op_profile(input memblock_op_class_e op_class,
                                                                 input memblock_boundary_profile_e profile);
    extern virtual function bit [8:0] default_fuop_by_op_class_and_size(input memblock_op_class_e op_class,
                                                                        input int unsigned size_bytes);
    extern virtual function bit [8:0] choose_fuop_by_op_class_and_size(input memblock_op_class_e op_class,
                                                                       input int unsigned size_bytes,
                                                                       input string caller);
    extern virtual function int unsigned derive_size_bytes(input memblock_op_class_e op_class,
                                                           input bit [8:0] fuOpType);
    extern virtual function int weighted_pick_index(input int unsigned weights[$]);
    extern virtual function bit is_sv39_positive_canonical(input bit [63:0] vaddr);
    extern virtual function bit [63:0] random64();
    extern virtual function bit [63:0] random_aligned_vaddr(
        input bit [63:0] align_bytes,
        input bit [63:0] tail_offset);
    extern virtual function bit [63:0] random_negative_imm12();
    extern virtual function string boundary_profile_name(input memblock_boundary_profile_e profile);
    extern virtual function string op_class_name(input memblock_op_class_e op_class);
    extern virtual function bit [8:0] random_load_fuoptype();
    extern virtual function void normalize_guest_memory_address(input main_control_transaction tr, input bit [63:0] target_va);
    extern virtual function bit [8:0] random_store_fuoptype();
    extern virtual function bit [8:0] random_prefetch_fuoptype();
    extern virtual function bit [8:0] random_cbo_fuoptype();
    extern virtual function bit [8:0] random_amo_fuoptype();
    extern virtual function memblock_rob_key_t choose_rob_start_key();
    extern virtual function int unsigned choose_addr_ref_window();
    extern virtual function memblock_addr_reuse_kind_e select_addr_reuse_kind();
    extern virtual function void prune_recent_uid_q(ref memblock_uid_t uid_q[$],
                                                    input memblock_uid_t cur_uid,
                                                    input int unsigned addr_ref_window);
    extern virtual function bit random_pick_recent_uid(ref memblock_uid_t uid_q[$],
                                                       output memblock_uid_t ref_uid,
                                                       input bit delete_after_pick);
    extern virtual function void set_transaction_ls_kind(input main_control_transaction tr,
                                                         input bit make_load);
    extern virtual function void fixup_after_addr_reuse(input main_control_transaction tr,
                                                        input main_control_transaction ref_tr,
                                                        input bit copy_addr,
                                                        input string caller);
    extern virtual function void ensure_reused_addr_span(input main_control_transaction tr,
                                                         input main_control_transaction ref_tr,
                                                         input string caller);
    extern virtual function void apply_addr_reuse_window(input main_control_transaction tr,
                                                         input memblock_uid_t cur_uid,
                                                         ref memblock_uid_t recent_load_uid_q[$],
                                                         ref memblock_uid_t recent_store_uid_q[$]);
    extern virtual function bit try_mixed_addr_reuse(
        input main_control_transaction tr, input memblock_uid_t cur_uid,
        ref memblock_uid_t recent_load_uid_q[$], ref memblock_uid_t recent_store_uid_q[$]);
    extern virtual function void apply_mixed_addr_reuse(
        input main_control_transaction tr, input main_control_transaction ref_tr,
        input memblock_addr_reuse_kind_e kind, output bit success);
    extern virtual function void sync_boundary_profile_after_addr_reuse(input main_control_transaction tr,
                                                                        input string caller);
    extern virtual function void push_recent_uid(input main_control_transaction tr,
                                                 input memblock_uid_t uid,
                                                 ref memblock_uid_t recent_load_uid_q[$],
                                                 ref memblock_uid_t recent_store_uid_q[$]);
    extern virtual function int unsigned randomize_send_pri_value(input bit is_std);
    extern virtual function int unsigned randomize_delay_value();
    extern virtual function bit rand_percent_hit(input int unsigned percent);
    extern virtual function int unsigned rand_weighted2(input int unsigned w0,
                                                        input int unsigned w1);
    extern virtual function int unsigned rand_weighted3(input int unsigned w0,
                                                        input int unsigned w1,
                                                        input int unsigned w2);
    extern virtual function int unsigned rand_weighted4(input int unsigned w0,
                                                        input int unsigned w1,
                                                        input int unsigned w2,
                                                        input int unsigned w3);
    extern virtual function int unsigned rand_weighted5(input int unsigned w0,
                                                        input int unsigned w1,
                                                        input int unsigned w2,
                                                        input int unsigned w3,
                                                        input int unsigned w4);
    extern virtual function int unsigned rand_weighted6(input int unsigned w0,
                                                        input int unsigned w1,
                                                        input int unsigned w2,
                                                        input int unsigned w3,
                                                        input int unsigned w4,
                                                        input int unsigned w5);
    extern virtual function bit is_load_main_tr(input main_control_transaction tr);
    extern virtual function bit is_store_main_tr(input main_control_transaction tr);
    extern virtual function bit is_vector_ls_main_tr(input main_control_transaction tr);
    extern virtual function bit is_load_fuoptype(input bit [8:0] fuOpType);
    extern virtual function bit is_store_fuoptype(input bit [8:0] fuOpType);
    extern virtual function bit is_prefetch_fuoptype(input bit [8:0] fuOpType);
    extern virtual function bit is_amo_fuoptype(input bit [8:0] fuOpType);
    extern virtual function memblock_op_behavior_t derive_op_behavior(input main_control_transaction tr);
    // 中文注释：显式 status_only 仅允许第四章初始化空壳，不开放真实向量 dispatch。
    extern virtual function void init_status_for_main_table(input bit vector_status_only = 1'b0);
    extern virtual function void validate_main_table_entry(input main_control_transaction tr,
                                                           input string caller);

endclass:memblock_dispatch_base_sequence

function memblock_dispatch_base_sequence::new(string name = "memblock_dispatch_base_sequence");
    super.new(name);
    boundary_candidate_cache_built = 1'b0;
    dispatch_runtime_helpers_initialized = 1'b0;
    sc_reservation_by_uid.delete();
endfunction:new

task memblock_dispatch_base_sequence::pre_body();
    super.pre_body();
    ensure_dispatch_runtime_helpers();
endtask:pre_body

// 抽象职责：为主 dispatch flow 构造一次共享数据、handler、adapter 与 control service，
// 并复位本轮 LSQ runtime。该函数可由 pre_body() 或建表入口调用，保证 uvm_do_on
// 启动的 child sequence 不依赖不会执行的 pre_body()；它不建表、不分配 UID。
task memblock_dispatch_base_sequence::ensure_dispatch_runtime_helpers();
    if (dispatch_runtime_helpers_initialized) begin
        return;
    end
    seq_csr_common::init();
    data = common_data_transaction::get();
    if (lsq_ctrl == null) begin
        lsq_ctrl = lsq_ctrl_model::get();
    end
    lsq_ctrl.reset();
    if (issue_sched == null) begin
        issue_sched = issue_queue_scheduler::type_id::create("issue_sched");
    end
    if (field_assigner == null) begin
        field_assigner = issue_field_assigner::type_id::create("field_assigner");
    end
    if (writeback_handler == null) begin
        writeback_handler = writeback_status_handler::type_id::create("writeback_handler");
    end
    if (monitor_batch_handler == null) begin
        monitor_batch_handler = dispatch_monitor_batch_handler::type_id::create("monitor_batch_handler");
        monitor_batch_handler.bind_writeback_handler(writeback_handler);
    end
    if (exception_handler == null) begin
        exception_handler = exception_redirect_replay_handler::type_id::create("exception_handler");
    end
    if (monitor_commit_handler == null) begin
        monitor_commit_handler = lsq_commit_handler::get();
        monitor_commit_handler.bind_lsq_ctrl(lsq_ctrl);
    end
    if (control_barrier_service == null) begin
        control_barrier_service = memblock_control_barrier_service::type_id::create(
            "control_barrier_service");
    end
    if (monitor_adapter == null) begin
        monitor_adapter = dispatch_monitor_event_adapter::type_id::create("monitor_adapter");
        monitor_adapter.bind_commit_handler(monitor_commit_handler);
    end
    if (memblock_sync_pkg::l2tlb_dispatch_active()) begin
        memblock_sync_pkg::register_l2tlb_adapter_service(get_full_name());
    end
    dispatch_runtime_helpers_initialized = 1'b1;
endtask:ensure_dispatch_runtime_helpers

task memblock_dispatch_base_sequence::body();
    `uvm_info(get_type_name(), "Task1 skeleton only; dispatch framework flow is not enabled yet.", UVM_LOW)
endtask:body

task memblock_dispatch_base_sequence::post_body();
    if (memblock_sync_pkg::l2tlb_adapter_service_active &&
        memblock_sync_pkg::l2tlb_adapter_service_owner_name == get_full_name()) begin
        memblock_sync_pkg::unregister_l2tlb_adapter_service(get_full_name());
    end
    super.post_body();
endtask:post_body

task memblock_dispatch_base_sequence::build_main_table();
    memblock_sync_pkg::memblock_control_worker_topology_mode_e topology_mode;

    ensure_dispatch_runtime_helpers();

    topology_mode = memblock_sync_pkg::get_control_worker_topology_mode();
    case (topology_mode)
        memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED: begin
            // 中文注释：DISABLED 保持旧 generic random/manual plus 语义；控制分类在建表后
            // 统一拒绝，避免没有 worker 的表项进入运行期。
            if (seq_csr_common::get_use_manual_main_table()) begin
                import_manual_main_table();
            end else begin
                build_random_main_table(seq_csr_common::get_main_trans_num());
            end
            check_main_table_control_policy("build_main_table.DISABLED");
        end
        memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_AUTO_MAIN_TABLE: begin
            if (seq_csr_common::get_use_manual_main_table()) begin
                `uvm_fatal(get_type_name(),
                           "AUTO_MAIN_TABLE requires MEMBLOCK_USE_MANUAL_MAIN_TABLE=0")
            end
            build_control_auto_main_table(seq_csr_common::get_main_trans_num());
        end
        memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_MAIN_TABLE,
        memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_CONTROL_TABLE: begin
            `uvm_fatal(get_type_name(),
                       $sformatf("generic build_main_table is incompatible with control topology mode=%0d",
                                 topology_mode))
        end
        default: begin
            `uvm_fatal(get_type_name(),
                       $sformatf("unsupported frozen control topology mode=%0d", topology_mode))
        end
    endcase
    if (memblock_sync_pkg::uses_control_barrier_topology()) begin
        control_barrier_service.initialize_control_runtime_bootstrap();
    end
endtask:build_main_table

task memblock_dispatch_base_sequence::build_random_main_table(input int unsigned main_trans_num_i,
                                                            input bit static_only = 1'b0);
    memblock_rob_key_t rob_key;
    memblock_uid_t recent_load_uid_q[$];
    memblock_uid_t recent_store_uid_q[$];
    int unsigned addr_ref_window;

    if (data == null) begin
        data = common_data_transaction::get();
    end
    data.reset_all_tables(main_trans_num_i);
    sc_reservation_by_uid.delete();
    cas_prefill_store_high_by_uid.delete();
    cas_prefill_owner_by_uid.delete();
    cas_prefill_group_audit_q.delete();
    rob_key = choose_rob_start_key();
    addr_ref_window = choose_addr_ref_window();
    // 中文注释：向量启用时，标量 boundary 候选由首次标量构造按需建立；
    // 纯向量配置不应因标量类别全零而提前构建一个必然为空的标量缓存。
    if (seq_csr_common::get_boundary_profile_gen_en() && !seq_csr_common::vector_generation_enabled()) begin
        build_boundary_candidate_cache();
    end else begin
        boundary_candidate_cache_built = 1'b0;
        boundary_profile_cache.delete();
    end

    for (int unsigned idx = 0; idx < main_trans_num_i; idx++) begin
        memblock_uid_t uid;
        main_control_transaction tr;
        main_control_transaction replacement_store;

        uid = data.alloc_uid();
        void'(uid_reserved_for_companion(uid, 0, 0, 0, 0, main_trans_num_i));
        // 前缀与后继通过真实的主表事务拉开距离，保留原有 ROB 和 LSQ 校验。
        if (seq_csr_common::get_common_segment_gap() != 0 &&
            (uid < 2 || uid == seq_csr_common::get_common_segment_gap())) begin
            tr = main_control_transaction::type_id::create($sformatf("common_anchor_%0d", uid));
            tr.uid = uid;
            tr.op_class = uid == 1 ? MEMBLOCK_OP_CLASS_INT_LOAD : MEMBLOCK_OP_CLASS_STORE;
            apply_op_class_template(tr, uid == 1 ? MEMBLOCK_LSUOP_LD : MEMBLOCK_LSUOP_SD);
            tr.robIdx_flag = rob_key.flag;
            tr.robIdx_value = rob_key.value;
            tr.src_0 = seq_csr_common::get_main_vaddr_base();
            tr.imm = 0;
            tr.update_vaddr();
            if (uid != 1) begin
                tr.std_data_override_valid[0] = 1;
                tr.std_data_override[0] = uid == 0 ? 64'h0102030405060708 : 64'h1112131415161718;
            end
            tr.send_pri = randomize_send_pri_value(1'b0);
            tr.send_pri_std = randomize_send_pri_value(1'b1);
            tr.delay = randomize_delay_value();
            if (memblock_sync_pkg::common_enabled)
                memblock_sync_pkg::common_emit($sformatf("ANCHOR %0d %0d %0d %0d %0h",
                    uid, rob_key.flag, rob_key.value, tr.op_class, tr.src_0));
        end else if (cas_prefill_store_high_by_uid.exists(uid)) begin
            tr = consume_cas_prefill_reservation(uid, rob_key, 1'b1);
        end else if (cas_prefill_owner_by_uid.exists(uid)) begin
            tr = consume_cas_prefill_reservation(uid, rob_key, 1'b0);
        end else if (sc_reservation_by_uid.exists(uid)) begin
            tr = make_paired_sc_transaction(sc_reservation_by_uid[uid], rob_key);
            sc_reservation_by_uid.delete(uid);
            avoid_pending_cas_prefill_write_overlap(tr);
        end else begin
            tr = main_control_transaction::type_id::create($sformatf("main_uid_%0d", uid));
            randomize_main_transaction(tr, uid, rob_key);
            prune_recent_uid_q(recent_load_uid_q, uid, addr_ref_window);
            prune_recent_uid_q(recent_store_uid_q, uid, addr_ref_window);
            apply_addr_reuse_window(tr, uid, recent_load_uid_q, recent_store_uid_q);
            if (is_vector_ls_main_tr(tr)) validate_main_table_entry(tr,"final vector main entry");
            if (seq_csr_common::get_boundary_profile_gen_en() && !is_vector_ls_main_tr(tr)) begin
                sync_boundary_profile_after_addr_reuse(tr,
                    $sformatf("random uid=%0d boundary after addr reuse", uid));
            end
            avoid_pending_cas_prefill_write_overlap(tr);
            if (try_plan_cas_prefill(tr, main_trans_num_i, 0, 0, 0, 0, replacement_store))
                tr = replacement_store;
        end
        validate_main_table_entry(tr, $sformatf("final random uid=%0d", uid));
        data.set_main_transaction(uid, tr);
        if (tr.op_class == MEMBLOCK_OP_CLASS_AMO && is_lr_fuoptype(tr.fuOpType)) begin
            try_reserve_paired_sc(tr, main_trans_num_i,
                                  1'b0, 0, 1'b0, 0);
        end
        push_recent_uid(tr, uid, recent_load_uid_q, recent_store_uid_q);
        rob_key = rob_order_util::rob_advance(rob_key, 1);
    end

    if (!static_only) begin
        init_status_for_main_table();
        data.check_main_table_complete();
    end
    check_all_cas_prefill_groups(main_trans_num_i);
endtask:build_random_main_table

// 抽象职责：AUTO 模式只构造固定 N+1 主表。UID [0,N) 保持原随机访存构造，
// 但可被 CSR/SFence 预约替换；UID N 无条件为 check_store，且所有 UID 使用连续 ROB key。
task memblock_dispatch_base_sequence::build_control_auto_main_table(
    input int unsigned normal_main_trans_num
);
    memblock_control_reservation_plan_t csr_plan;
    memblock_control_reservation_plan_t sfence_plan;
    memblock_rob_key_t rob_key;
    memblock_uid_t recent_load_uid_q[$];
    memblock_uid_t recent_store_uid_q[$];
    int unsigned addr_ref_window;
    int unsigned total_main_trans_num;

    if (normal_main_trans_num == 0) begin
        `uvm_fatal(get_type_name(), "AUTO control main table requires MEMBLOCK_MAIN_TRANS_NUM>0")
    end
    total_main_trans_num = normal_main_trans_num + 1;
    if (total_main_trans_num <= normal_main_trans_num) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("AUTO control main table length overflow N=%0d", normal_main_trans_num))
    end
    if (data == null) begin
        data = common_data_transaction::get();
    end

    data.reset_all_tables(total_main_trans_num);
    sc_reservation_by_uid.delete();
    cas_prefill_store_high_by_uid.delete();
    cas_prefill_owner_by_uid.delete();
    cas_prefill_group_audit_q.delete();
    csr_plan = '{default:'0};
    sfence_plan = '{default:'0};
    csr_plan.enabled = seq_csr_common::get_csr_control_enable();
    sfence_plan.enabled = seq_csr_common::get_sfence_control_enable();
    if (csr_plan.enabled) begin
        reschedule_control_reservation(csr_plan,
                                       0,
                                       seq_csr_common::get_csr_control_min_interval(),
                                       seq_csr_common::get_csr_control_max_interval(),
                                       normal_main_trans_num);
    end
    if (sfence_plan.enabled) begin
        reschedule_control_reservation(sfence_plan,
                                       0,
                                       seq_csr_common::get_sfence_control_min_interval(),
                                       seq_csr_common::get_sfence_control_max_interval(),
                                       normal_main_trans_num);
    end

    rob_key = choose_rob_start_key();
    addr_ref_window = choose_addr_ref_window();
    if (seq_csr_common::get_boundary_profile_gen_en()) begin
        build_boundary_candidate_cache();
    end else begin
        boundary_candidate_cache_built = 1'b0;
        boundary_profile_cache.delete();
    end

    for (int unsigned idx = 0; idx < normal_main_trans_num; idx++) begin
        memblock_uid_t uid;
        main_control_transaction tr;
        bit csr_hit;
        bit sfence_hit;
        main_control_transaction replacement_store;

        uid = data.alloc_uid();
        csr_hit = csr_plan.target_valid && csr_plan.next_uid == uid;
        sfence_hit = sfence_plan.target_valid && sfence_plan.next_uid == uid;
        void'(uid_reserved_for_companion(uid,
            csr_plan.target_valid, memblock_uid_t'(csr_plan.next_uid),
            sfence_plan.target_valid, memblock_uid_t'(sfence_plan.next_uid), normal_main_trans_num));
        if (csr_hit) begin
            tr = make_control_main_transaction($sformatf("csr_control_uid_%0d", uid),
                                               uid,
                                               MEMBLOCK_OP_CLASS_CSR_CONTROL,
                                               rob_key);
            // 中文注释：同位命中时 CSR 优先；SFence 的本次目标视为已消费并以相同
            // base UID 重新预约，不能遗留到下一 slot。
            reschedule_control_reservation(csr_plan,
                                           uid,
                                           seq_csr_common::get_csr_control_min_interval(),
                                           seq_csr_common::get_csr_control_max_interval(),
                                           normal_main_trans_num);
            if (sfence_hit) begin
                reschedule_control_reservation(sfence_plan,
                                               uid,
                                               seq_csr_common::get_sfence_control_min_interval(),
                                               seq_csr_common::get_sfence_control_max_interval(),
                                               normal_main_trans_num);
            end
        end else if (sfence_hit) begin
            tr = make_control_main_transaction($sformatf("sfence_control_uid_%0d", uid),
                                               uid,
                                               MEMBLOCK_OP_CLASS_SFENCE_CONTROL,
                                               rob_key);
            reschedule_control_reservation(sfence_plan,
                                           uid,
                                           seq_csr_common::get_sfence_control_min_interval(),
                                           seq_csr_common::get_sfence_control_max_interval(),
                                           normal_main_trans_num);
        end else if (cas_prefill_store_high_by_uid.exists(uid)) begin
            tr = consume_cas_prefill_reservation(uid, rob_key, 1'b1);
        end else if (cas_prefill_owner_by_uid.exists(uid)) begin
            tr = consume_cas_prefill_reservation(uid, rob_key, 1'b0);
        end else if (sc_reservation_by_uid.exists(uid)) begin
            tr = make_paired_sc_transaction(sc_reservation_by_uid[uid], rob_key);
            sc_reservation_by_uid.delete(uid);
            avoid_pending_cas_prefill_write_overlap(tr);
        end else begin
            tr = main_control_transaction::type_id::create($sformatf("main_uid_%0d", uid));
            randomize_main_transaction(tr, uid, rob_key);
            prune_recent_uid_q(recent_load_uid_q, uid, addr_ref_window);
            prune_recent_uid_q(recent_store_uid_q, uid, addr_ref_window);
            apply_addr_reuse_window(tr, uid, recent_load_uid_q, recent_store_uid_q);
            if (seq_csr_common::get_boundary_profile_gen_en()) begin
                sync_boundary_profile_after_addr_reuse(
                    tr, $sformatf("AUTO control uid=%0d boundary after addr reuse", uid));
            end
            avoid_pending_cas_prefill_write_overlap(tr);
            if (try_plan_cas_prefill(tr, normal_main_trans_num,
                    csr_plan.target_valid, memblock_uid_t'(csr_plan.next_uid),
                    sfence_plan.target_valid, memblock_uid_t'(sfence_plan.next_uid), replacement_store))
                tr = replacement_store;
        end
        if (is_control_op_class(tr.op_class)) validate_control_main_table_entry(tr, "final AUTO control");
        else validate_main_table_entry(tr, $sformatf("final AUTO uid=%0d", uid));
        push_recent_uid(tr, uid, recent_load_uid_q, recent_store_uid_q);
        data.set_main_transaction(uid, tr);
        if (tr.op_class == MEMBLOCK_OP_CLASS_AMO && is_lr_fuoptype(tr.fuOpType)) begin
            try_reserve_paired_sc(
                tr, normal_main_trans_num,
                csr_plan.target_valid, memblock_uid_t'(csr_plan.next_uid),
                sfence_plan.target_valid, memblock_uid_t'(sfence_plan.next_uid));
        end
        rob_key = rob_order_util::rob_advance(rob_key, 1);
    end

    begin
        memblock_uid_t check_store_uid;
        main_control_transaction check_store_tr;

        check_store_uid = data.alloc_uid();
        if (check_store_uid != normal_main_trans_num) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("AUTO check_store UID mismatch expected=%0d actual=%0d",
                                 normal_main_trans_num, check_store_uid))
        end
        check_store_tr = make_control_main_transaction(
            $sformatf("check_store_uid_%0d", check_store_uid),
            check_store_uid,
            MEMBLOCK_OP_CLASS_CHECK_STORE,
            rob_key);
        data.set_main_transaction(check_store_uid, check_store_tr);
    end

    init_status_for_main_table();
    data.check_main_table_complete();
    check_all_cas_prefill_groups(normal_main_trans_num);
    check_main_table_control_policy("build_control_auto_main_table");
    check_control_auto_main_table_structure(normal_main_trans_num,
                                            "build_control_auto_main_table");
endtask:build_control_auto_main_table

task memblock_dispatch_base_sequence::import_manual_main_table();
    int unsigned manual_num;
    int unsigned rob_keys[$];

    if (data == null) begin
        data = common_data_transaction::get();
    end
    manual_num = manual_main_table_by_rob.num();
    if (manual_num == 0) begin
        `uvm_fatal(get_type_name(), "manual main table mode requires at least one configured entry")
    end

    data.reset_all_tables(manual_num);
    sc_reservation_by_uid.delete();
    cas_prefill_store_high_by_uid.delete();
    cas_prefill_owner_by_uid.delete();
    cas_prefill_group_audit_q.delete();
    foreach (manual_main_table_by_rob[rob_key]) begin
        rob_keys.push_back(rob_key);
    end
    rob_keys.sort();
    foreach (rob_keys[idx]) begin
        int unsigned rob_key;
        memblock_uid_t uid;
        main_control_transaction tr;

        rob_key = rob_keys[idx];
        tr = manual_main_table_by_rob[rob_key];
        if (tr == null) begin
            `uvm_fatal(get_type_name(), $sformatf("manual main table rob_key=%0d got null transaction", rob_key))
        end
        uid = data.alloc_uid();
        tr.uid = uid;
        tr.post_manual_config(1'b1);
        validate_main_table_entry(tr, $sformatf("manual rob_key=%0d", rob_key));
        data.set_main_transaction(uid, tr);
    end

    init_status_for_main_table();
    data.check_main_table_complete();
endtask:import_manual_main_table

task memblock_dispatch_base_sequence::route_all_issue_queues();
    if (issue_sched == null) begin
        issue_sched = issue_queue_scheduler::type_id::create("issue_sched");
    end
    issue_sched.route_all_ready_uids();
endtask:route_all_issue_queues

function void memblock_dispatch_base_sequence::collect_csr_runtime_events();
    if (monitor_adapter == null) begin
        monitor_adapter = dispatch_monitor_event_adapter::type_id::create("monitor_adapter");
    end
    if (monitor_commit_handler != null) begin
        monitor_adapter.bind_commit_handler(monitor_commit_handler);
    end
    monitor_adapter.drain_csr_events();
endfunction:collect_csr_runtime_events

function void memblock_dispatch_base_sequence::collect_runtime_context_events();
    if (monitor_adapter == null) begin
        monitor_adapter = dispatch_monitor_event_adapter::type_id::create("monitor_adapter");
    end
    if (monitor_commit_handler != null) begin
        monitor_adapter.bind_commit_handler(monitor_commit_handler);
    end
    if (memblock_sync_pkg::reset_backend_done !== 1'b1) begin
        monitor_adapter.reset_l2tlb_sfence_state();
        return;
    end
    if (memblock_sync_pkg::l2tlb_reset_active()) begin
        // Runtime reset remains active until each direct writer has acked.
        // Adapter reset is serviced on this negedge even after rst_n rises.
        monitor_adapter.reset_l2tlb_sfence_state();
        return;
    end
    // 中文注释：此 helper 只同步 CSR runtime。raw fence 必须由主 dispatch
    // service 在本 sample 唯一调用 adapter 的 service_l2tlb_sfence_events()。
    monitor_adapter.drain_csr_events();
    data.service_csr_pmp_pma_write_observations();
endfunction:collect_runtime_context_events

task memblock_dispatch_base_sequence::collect_monitor_event_batch();
    memblock_wb_event_t events[$];
    memblock_sync_pkg::dispatch_raw_ctrl_t deferred_ctrl[$];
    longint unsigned sample_cycle;
    bit sample_cycle_valid;

    sample_cycle = 0;
    sample_cycle_valid = 1'b0;

    if (writeback_handler == null) begin
        writeback_handler = writeback_status_handler::type_id::create("writeback_handler");
    end
    if (monitor_batch_handler == null) begin
        monitor_batch_handler = dispatch_monitor_batch_handler::type_id::create("monitor_batch_handler");
    end
    monitor_batch_handler.bind_writeback_handler(writeback_handler);
    if (monitor_commit_handler == null) begin
        monitor_commit_handler = lsq_commit_handler::get();
        if (lsq_ctrl != null) begin
            monitor_commit_handler.bind_lsq_ctrl(lsq_ctrl);
        end
    end
    if (monitor_adapter == null) begin
        monitor_adapter = dispatch_monitor_event_adapter::type_id::create("monitor_adapter");
    end
    monitor_adapter.bind_commit_handler(monitor_commit_handler);
    // 中文注释：同一 service cycle 内的 int writeback、IQ feedback 和 memoryViolation
    // 必须先形成同一个 semantic batch，再由 dispatch_monitor_batch_handler 做 redirect-first 仲裁。
    monitor_adapter.collect_writeback_events_batch(events, sample_cycle, sample_cycle_valid);
    monitor_adapter.collect_ctrl_redirect_events_batch(events,
                                                       deferred_ctrl,
                                                       sample_cycle,
                                                       sample_cycle_valid);
    monitor_batch_handler.process_monitor_event_batch(events);
    if (memblock_sync_pkg::backend_cycle_mode)
        memblock_backend_cycle_scheduler::get().service_backend_cycle_samples();
    // 中文注释：semantic batch 已完成 redirect-first/feedback 处理后，才释放本拍
    // ctrl/deq 对应的 LQ/SQ mapping；失败的队首 raw 保留到后续 service tick 重试。
    monitor_adapter.apply_deferred_ctrl_updates_batch(deferred_ctrl);
    // STD late tombstone 只保存短时 redirect 前流水线残留的身份；每个 service
    // sample 清理有限关联表，避免 ROB wrap 后旧 key 长期遮蔽新实例。
    data.service_std_late_raw_tombstones();
endtask:collect_monitor_event_batch

task memblock_dispatch_base_sequence::exception_redirect_replay_task();
    if (exception_handler == null) begin
        exception_handler = exception_redirect_replay_handler::type_id::create("exception_handler");
    end
    exception_handler.process_pending_events();
endtask:exception_redirect_replay_task

function void memblock_dispatch_base_sequence::clear_manual_main_table();
    manual_main_table_by_rob.delete();
endfunction:clear_manual_main_table

function void memblock_dispatch_base_sequence::set_manual_main_transaction(input int unsigned rob_key,
                                                                           input main_control_transaction tr);
    if (tr == null) begin
        `uvm_fatal(get_type_name(), $sformatf("set_manual_main_transaction rob_key=%0d got null transaction", rob_key))
    end
    manual_main_table_by_rob[rob_key] = tr;
endfunction:set_manual_main_transaction

function void memblock_dispatch_base_sequence::randomize_main_transaction(input main_control_transaction tr,
                                                                          input memblock_uid_t uid,
                                                                          input memblock_rob_key_t rob_key);
    if (tr == null) begin
        `uvm_fatal(get_type_name(), "randomize_main_transaction got null transaction")
    end
    if (!tr.randomize()) begin
        `uvm_fatal(get_type_name(), $sformatf("main transaction randomize failed uid=%0d", uid))
    end

    tr.uid          = uid;
    tr.robIdx_flag  = rob_key.flag;
    tr.robIdx_value = rob_key.value;
    tr.lqIdx_flag   = 1'b0;
    tr.lqIdx_value  = '0;
    tr.sqIdx_flag   = 1'b0;
    tr.sqIdx_value  = '0;
    tr.numLsElem    = memblock_num_ls_elem_t'(1);
    tr.imm          = main_control_transaction::sign_extend_imm12(tr.imm);
    tr.tlbAF        = 1'b0;
    tr.tlbPF        = 1'b0;
    tr.tlbGPF       = 1'b0;
    tr.PBMT         = '0;
    tr.pmaAF        = 1'b0;
    tr.corrupt      = 1'b0;
    tr.denied       = 1'b0;
    tr.op_class = MEMBLOCK_OP_CLASS_UNKNOWN;
    if (seq_csr_common::vector_generation_enabled()) tr.op_class = select_op_class_by_weight();
    if (tr.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE}) begin
        memblock_vector_static_builder::build(tr);
    end else if (seq_csr_common::get_boundary_profile_gen_en()) begin
        if (!boundary_candidate_cache_built) begin
            build_boundary_candidate_cache();
        end
        generate_boundary_op_from_cache(tr);
        apply_boundary_addr_template(tr, tr.boundary_profile, tr.boundary_size_bytes);
        check_boundary_profile(tr, $sformatf("random uid=%0d boundary", uid));
    end else begin
        if (!seq_csr_common::vector_generation_enabled()) tr.op_class = select_op_class_by_weight();
        apply_minimal_op_template(tr);
        apply_legal_addr_template(tr);
    end
    tr.send_pri     = randomize_send_pri_value(1'b0);
    tr.send_pri_std = randomize_send_pri_value(1'b1);
    if (tr.op_class == MEMBLOCK_OP_CLASS_AMO) begin
        apply_amo_address_policy(tr);
        tr.send_pri = 100;
        tr.send_pri_std = 100;
    end
    tr.delay        = randomize_delay_value();
    tr.update_vaddr();
    validate_main_table_entry(tr, $sformatf("random uid=%0d", uid));
endfunction:randomize_main_transaction

function bit memblock_dispatch_base_sequence::is_cas_fuoptype(input bit [8:0] fuOpType);
    return fuOpType inside {MEMBLOCK_LSUOP_AMOCAS_W, MEMBLOCK_LSUOP_AMOCAS_D, MEMBLOCK_LSUOP_AMOCAS_Q};
endfunction:is_cas_fuoptype

// 抽象职责：统一报告未来 UID 的占用情况；CSR/SFence 彼此同 target 以外的重复预约
// 都属于建表错误，必须在生成之前暴露，不能依靠生成分支优先级吞掉另一成员。
function bit memblock_dispatch_base_sequence::uid_reserved_for_companion(
    input memblock_uid_t uid, input bit control0_valid, input memblock_uid_t control0,
    input bit control1_valid, input memblock_uid_t control1,
    input int unsigned check_store_uid);
    int unsigned companion_count;
    bit control_hit;
    companion_count = int'(sc_reservation_by_uid.exists(uid)) +
                      int'(cas_prefill_store_high_by_uid.exists(uid)) +
                      int'(cas_prefill_owner_by_uid.exists(uid));
    control_hit = (control0_valid && uid == control0) || (control1_valid && uid == control1);
    if (companion_count > 1 || (companion_count != 0 && (control_hit || uid >= check_store_uid)))
        `uvm_fatal("CAS_PREFILL", $sformatf("overlapping companion/control reservation uid=%0d", uid))
    return companion_count != 0 || control_hit || uid >= check_store_uid;
endfunction:uid_reserved_for_companion

// 抽象职责：从唯一初始候选向前找空位；上界在普通和 AUTO 模式都固定为 N。
function bit memblock_dispatch_base_sequence::find_next_free_companion_uid(
    input longint unsigned start_uid, input int unsigned table_limit,
    input bit control0_valid, input memblock_uid_t control0,
    input bit control1_valid, input memblock_uid_t control1,
    output memblock_uid_t selected_uid);
    selected_uid = 0;
    for (longint unsigned candidate = start_uid; candidate < table_limit; candidate++) begin
        if (!uid_reserved_for_companion(memblock_uid_t'(candidate), control0_valid, control0,
                                         control1_valid, control1, table_limit)) begin
            selected_uid = memblock_uid_t'(candidate);
            return 1'b1;
        end
    end
    return 1'b0;
endfunction:find_next_free_companion_uid

function int unsigned memblock_dispatch_base_sequence::randomize_cas_prefill_distance();
    longint unsigned total, pick, acc;
    int bucket;
    total = 0;
    for (int i = 0; i < 3; i++) total += 64'(seq_csr_common::get_amo_cas_prefill_dist_weight(i));
    if (total == 0) `uvm_fatal("CAS_PREFILL", "zero CAS prefill distance weight total")
    pick = {$urandom(), $urandom()} % total;
    acc = 0;
    bucket = -1;
    for (int i = 0; i < 3; i++) begin
        acc += 64'(seq_csr_common::get_amo_cas_prefill_dist_weight(i));
        if (pick < acc) begin bucket = i; break; end
    end
    case (bucket)
        0: return $urandom_range(5, 1);
        1: return $urandom_range(10, 6);
        2: return $urandom_range(30, 11);
        default: `uvm_fatal("CAS_PREFILL", "invalid CAS prefill distance bucket")
    endcase
    return 1;
endfunction:randomize_cas_prefill_distance

// 抽象职责：判断一条可能写内存的激励是否覆盖组的 compare 字节范围。普通 Store、
// SC、写型 AMO/CAS 按实际宽度，CBO.ZERO 按整条 cache line；Load/LR 不写内存。
function bit memblock_dispatch_base_sequence::cas_prefill_write_overlaps(
    input main_control_transaction tr, input memblock_cas_prefill_group_t group);
    bit [63:0] first_byte, last_byte, protected_last;
    int unsigned size_bytes;
    if (tr == null || !group.valid) return 1'b0;
    if (!(tr.op_class == MEMBLOCK_OP_CLASS_STORE ||
          (tr.op_class == MEMBLOCK_OP_CLASS_AMO && !is_lr_fuoptype(tr.fuOpType)) ||
          (tr.op_class == MEMBLOCK_OP_CLASS_CBO && tr.fuOpType == MEMBLOCK_LSUOP_CBO_ZERO))) return 1'b0;
    size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
    first_byte = tr.vaddr;
    if (tr.op_class == MEMBLOCK_OP_CLASS_CBO) begin
        size_bytes = 64;
        first_byte &= ~64'd63;
    end
    last_byte = first_byte + size_bytes - 1;
    protected_last = group.address + derive_size_bytes(MEMBLOCK_OP_CLASS_AMO, group.cas_fuOpType) - 1;
    return first_byte <= protected_last && group.address <= last_byte;
endfunction:cas_prefill_write_overlaps

function bit memblock_dispatch_base_sequence::overlaps_pending_cas_prefill(input main_control_transaction tr);
    foreach (cas_prefill_owner_by_uid[owner_uid]) begin
        if (tr.uid < owner_uid && cas_prefill_write_overlaps(tr, cas_prefill_owner_by_uid[owner_uid]))
            return 1'b1;
    end
    return 1'b0;
endfunction:overlaps_pending_cas_prefill

// 抽象职责：规划新组时同时避开旧组和已经承诺同地址的未来 SC，保留 LR/SC 语义。
function bit memblock_dispatch_base_sequence::cas_prefill_address_conflicts(
    input memblock_cas_prefill_group_t group);
    main_control_transaction probe;
    probe = main_control_transaction::type_id::create("cas_prefill_overlap_probe");
    probe.uid = group.origin_uid;
    probe.op_class = MEMBLOCK_OP_CLASS_AMO;
    probe.fuOpType = group.cas_fuOpType;
    probe.vaddr = group.address;
    if (overlaps_pending_cas_prefill(probe)) return 1'b1;
    foreach (sc_reservation_by_uid[sc_uid]) begin
        memblock_lr_sc_reservation_t reservation;
        reservation = sc_reservation_by_uid[sc_uid];
        if (reservation.same_addr && sc_uid > group.origin_uid && sc_uid < group.cas_uid) begin
            probe.fuOpType = reservation.sc_fuOpType;
            probe.vaddr = reservation.lr_src_0 + main_control_transaction::sign_extend_imm12(reservation.lr_imm);
            if (cas_prefill_write_overlaps(probe, group)) return 1'b1;
        end
    end
    return 1'b0;
endfunction:cas_prefill_address_conflicts

// 抽象职责：地址复用之后修复随机写地址，保持 opcode、数据、优先级和非对齐意图。
// 只遍历 pending owner，不扫描已完成的审计历史；随机重试后按对齐步长确定性找空位。
function void memblock_dispatch_base_sequence::avoid_pending_cas_prefill_write_overlap(
    input main_control_transaction tr);
    bit [63:0] base, upper, address;
    int unsigned size_bytes, alignment, offset;
    if (!overlaps_pending_cas_prefill(tr)) return;
    size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
    alignment = (tr.op_class == MEMBLOCK_OP_CLASS_CBO) ? 64 : size_bytes;
    offset = (tr.op_class == MEMBLOCK_OP_CLASS_AMO && tr.amo_expect_misaligned) ?
             int'(tr.vaddr % alignment) : 0;
    base = seq_csr_common::get_main_vaddr_base();
    upper = base + seq_csr_common::get_main_vaddr_range() - 1;
    for (int attempt = 0; attempt < 16; attempt++) begin
        apply_legal_addr_template(tr);
        tr.src_0 += offset;
        tr.update_vaddr();
        if (tr.vaddr + size_bytes - 1 <= upper && !overlaps_pending_cas_prefill(tr)) begin
            if (seq_csr_common::get_boundary_profile_gen_en())
                sync_boundary_profile_after_addr_reuse(tr, "CAS protection random relocation");
            return;
        end
    end
    address = ((base + alignment - 1) & ~(64'(alignment - 1))) + offset;
    while (address <= upper && size_bytes - 1 <= upper - address) begin
        tr.src_0 = address;
        tr.imm = 0;
        tr.update_vaddr();
        if (!overlaps_pending_cas_prefill(tr)) begin
            if (seq_csr_common::get_boundary_profile_gen_en())
                sync_boundary_profile_after_addr_reuse(tr, "CAS protection deterministic relocation");
            return;
        end
        address += alignment;
    end
    `uvm_fatal("CAS_PREFILL", $sformatf("no unprotected write address for uid=%0d", tr.uid))
endfunction:avoid_pending_cas_prefill_write_overlap

// 抽象职责：使用显式冻结值构造普通 LSQ Store，绝不复制 CAS 的 non-LSQ 行为字段。
function main_control_transaction memblock_dispatch_base_sequence::make_cas_prefill_store_transaction(
    input memblock_cas_prefill_group_t group, input bit high_half, input memblock_rob_key_t rob_key);
    main_control_transaction tr;
    if (!group.valid || (high_half && !group.store_high_valid))
        `uvm_fatal("CAS_PREFILL", "invalid prefill Store role")
    tr = main_control_transaction::type_id::create("cas_prefill_store");
    tr.uid = high_half ? group.store_high_uid : group.store_low_uid;
    tr.op_class = MEMBLOCK_OP_CLASS_STORE;
    apply_op_class_template(tr, group.cas_fuOpType == MEMBLOCK_LSUOP_AMOCAS_W ?
                               MEMBLOCK_LSUOP_SW : MEMBLOCK_LSUOP_SD);
    tr.robIdx_flag = rob_key.flag;
    tr.robIdx_value = rob_key.value;
    tr.src_0 = group.address + (high_half ? 8 : 0);
    tr.imm = 0;
    tr.update_vaddr();
    tr.std_data_override_valid[0] = 1'b1;
    tr.std_data_override[0] = high_half ? group.compare_high : group.compare_low;
    tr.send_pri = randomize_send_pri_value(1'b0);
    tr.send_pri_std = randomize_send_pri_value(1'b1);
    tr.delay = randomize_delay_value();
    validate_main_table_entry(tr, "make_cas_prefill_store_transaction");
    return tr;
endfunction:make_cas_prefill_store_transaction

function main_control_transaction memblock_dispatch_base_sequence::make_reserved_cas_transaction(
    input memblock_cas_prefill_group_t group, input memblock_rob_key_t rob_key);
    main_control_transaction tr;
    if (!group.valid || !is_cas_fuoptype(group.cas_fuOpType))
        `uvm_fatal("CAS_PREFILL", "invalid CAS owner descriptor")
    tr = main_control_transaction::type_id::create("cas_prefill_owner");
    tr.uid = group.cas_uid;
    tr.op_class = MEMBLOCK_OP_CLASS_AMO;
    apply_op_class_template(tr, group.cas_fuOpType);
    tr.robIdx_flag = rob_key.flag;
    tr.robIdx_value = rob_key.value;
    tr.src_0 = group.address;
    tr.imm = 0;
    tr.update_vaddr();
    tr.amo_alignment_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
    tr.amo_expect_misaligned = 0;
    tr.send_pri = 100;
    tr.send_pri_std = 100;
    tr.delay = randomize_delay_value();
    for (int slot = 0; slot < (group.store_high_valid ? 4 : 2); slot++)
        tr.std_data_override_valid[slot] = 1'b1;
    tr.std_data_override[0] = group.compare_low;
    tr.std_data_override[1] = group.new_low;
    tr.std_data_override[2] = group.compare_high;
    tr.std_data_override[3] = group.new_high;
    validate_main_table_entry(tr, "make_reserved_cas_transaction");
    return tr;
endfunction:make_reserved_cas_transaction

// 抽象职责：CAS 被抽中时尝试完整组规划；任何容量失败都不改变原事务、预约或审计。
function bit memblock_dispatch_base_sequence::try_plan_cas_prefill(
    input main_control_transaction original_cas, input int unsigned table_limit,
    input bit control0_valid, input memblock_uid_t control0,
    input bit control1_valid, input memblock_uid_t control1,
    output main_control_transaction replacement_store);
    memblock_cas_prefill_group_t group;
    main_control_transaction candidate;
    longint unsigned initial_candidate;
    memblock_uid_t last_store;
    bit [63:0] address, upper;
    int unsigned width;
    replacement_store = null;
    if (original_cas == null || original_cas.op_class != MEMBLOCK_OP_CLASS_AMO ||
        !is_cas_fuoptype(original_cas.fuOpType)) return 1'b0;
    if (seq_csr_common::get_amo_cas_prefill_en_1_wt() == 0) return 1'b0;
    if ($urandom_range(99, 0) >= seq_csr_common::get_amo_cas_prefill_en_1_wt()) return 1'b0;
    group = '0;
    group.valid = 1;
    group.origin_uid = original_cas.uid;
    group.store_low_uid = original_cas.uid;
    group.cas_fuOpType = original_cas.fuOpType;
    group.store_high_valid = group.cas_fuOpType == MEMBLOCK_LSUOP_AMOCAS_Q;
    last_store = group.store_low_uid;
    if (group.store_high_valid) begin
        if (!find_next_free_companion_uid(64'(last_store) + 1, table_limit,
            control0_valid, control0, control1_valid, control1, group.store_high_uid)) return 1'b0;
        last_store = group.store_high_uid;
    end
    group.selected_distance = randomize_cas_prefill_distance();
    initial_candidate = 64'(last_store) + group.selected_distance;
    if (!find_next_free_companion_uid(initial_candidate, table_limit,
        control0_valid, control0, control1_valid, control1, group.cas_uid)) return 1'b0;
    // 临时 CAS 只用于安全选址；不对原 CAS 施加任何修改，失败没有半组副作用。
    candidate = main_control_transaction::type_id::create("cas_prefill_address_candidate");
    candidate.uid = original_cas.uid;
    candidate.op_class = MEMBLOCK_OP_CLASS_AMO;
    apply_op_class_template(candidate, group.cas_fuOpType);
    candidate.amo_alignment_bytes = derive_size_bytes(candidate.op_class, candidate.fuOpType);
    apply_legal_addr_template(candidate);
    avoid_pending_cas_prefill_write_overlap(candidate);
    group.address = candidate.vaddr;
    if (cas_prefill_address_conflicts(group)) begin
        width = derive_size_bytes(candidate.op_class, candidate.fuOpType);
        address = (seq_csr_common::get_main_vaddr_base() + width - 1) & ~(64'(width - 1));
        upper = seq_csr_common::get_main_vaddr_base() + seq_csr_common::get_main_vaddr_range() - 1;
        while (address <= upper && width - 1 <= upper - address) begin
            group.address = address;
            if (!cas_prefill_address_conflicts(group)) break;
            address += width;
        end
        if (address > upper || width - 1 > upper - address) return 1'b0;
    end
    group.compare_low = {$urandom(), $urandom()};
    group.new_low = {$urandom(), $urandom()};
    if (group.cas_fuOpType == MEMBLOCK_LSUOP_AMOCAS_W) begin
        group.compare_low[63:32] = 0;
        group.new_low[63:32] = 0;
    end
    if (group.store_high_valid) begin
        group.compare_high = {$urandom(), $urandom()};
        group.new_high = {$urandom(), $urandom()};
    end
    replacement_store = make_cas_prefill_store_transaction(group, 0, original_cas.get_rob_key());
    // 所有成员位置和构造成功后一次提交；high 与 owner 严格递增，不会互相覆盖。
    if (group.store_high_valid) cas_prefill_store_high_by_uid[group.store_high_uid] = group;
    cas_prefill_owner_by_uid[group.cas_uid] = group;
    cas_prefill_group_audit_q.push_back(group);
    `uvm_info("CAS_PREFILL", $sformatf("origin=%0d high=%0d/%0d distance=%0d initial=%0d final=%0d skipped=%0d address=0x%0h opcode=0x%0h",
        group.origin_uid, group.store_high_valid, group.store_high_uid, group.selected_distance,
        initial_candidate, group.cas_uid, 64'(group.cas_uid)-initial_candidate, group.address, group.cas_fuOpType), UVM_LOW)
    return 1'b1;
endfunction:try_plan_cas_prefill

// 抽象职责：精确消费一个未来成员，先检查 UID、角色和冻结描述，再删除对应预约。
function main_control_transaction memblock_dispatch_base_sequence::consume_cas_prefill_reservation(
    input memblock_uid_t uid, input memblock_rob_key_t rob_key, input bit high_half);
    memblock_cas_prefill_group_t group;
    main_control_transaction tr;
    int left, right, mid;
    bit ledger_match;
    ledger_match = 0;
    if (high_half && cas_prefill_store_high_by_uid.exists(uid)) group = cas_prefill_store_high_by_uid[uid];
    else if (!high_half && cas_prefill_owner_by_uid.exists(uid)) group = cas_prefill_owner_by_uid[uid];
    else `uvm_fatal("CAS_PREFILL", "missing reservation at consumption")
    // ledger 按 origin 单调追加，用二分定位，避免每次消费扫描全部历史组。
    left = 0;
    right = cas_prefill_group_audit_q.size() - 1;
    while (left <= right) begin
        mid = left + (right - left) / 2;
        if (cas_prefill_group_audit_q[mid].origin_uid == group.origin_uid) begin
            ledger_match = cas_prefill_group_audit_q[mid] == group;
            break;
        end
        if (cas_prefill_group_audit_q[mid].origin_uid < group.origin_uid) left = mid + 1;
        else right = mid - 1;
    end
    if (!ledger_match) `uvm_fatal("CAS_PREFILL", "reservation frozen descriptor differs from audit ledger")
    if (high_half) begin
        if (!cas_prefill_store_high_by_uid.exists(uid)) `uvm_fatal("CAS_PREFILL", "missing high Store")
        group = cas_prefill_store_high_by_uid[uid];
        if (!group.valid || !group.store_high_valid || group.store_high_uid != uid ||
            !cas_prefill_owner_by_uid.exists(group.cas_uid) ||
            cas_prefill_owner_by_uid[group.cas_uid] != group)
            `uvm_fatal("CAS_PREFILL", "high Store UID/role/frozen descriptor mismatch")
        tr = make_cas_prefill_store_transaction(group, 1, rob_key);
        cas_prefill_store_high_by_uid.delete(uid);
    end else begin
        if (!cas_prefill_owner_by_uid.exists(uid)) `uvm_fatal("CAS_PREFILL", "missing CAS owner")
        group = cas_prefill_owner_by_uid[uid];
        if (!group.valid || group.cas_uid != uid ||
            (group.store_high_valid && cas_prefill_store_high_by_uid.exists(group.store_high_uid)))
            `uvm_fatal("CAS_PREFILL", "CAS owner UID/role/consumption mismatch")
        tr = make_reserved_cas_transaction(group, rob_key);
        cas_prefill_owner_by_uid.delete(uid);
    end
    if (tr.uid != uid) `uvm_fatal("CAS_PREFILL", "generated companion UID mismatch")
    return tr;
endfunction:consume_cas_prefill_reservation

// 抽象职责：真实 TLB 构造前按持久 ledger 核验完整组和区间内写入；不判断 DUT 结果。
function void memblock_dispatch_base_sequence::check_all_cas_prefill_groups(input int unsigned table_limit);
    if (cas_prefill_store_high_by_uid.num() != 0 || cas_prefill_owner_by_uid.num() != 0 ||
        sc_reservation_by_uid.num() != 0)
        `uvm_fatal("CAS_PREFILL", "unconsumed companion reservations after main table build")
    foreach (cas_prefill_group_audit_q[i]) begin
        memblock_cas_prefill_group_t group;
        main_control_transaction low, high, owner;
        int unsigned width;
        group = cas_prefill_group_audit_q[i];
        if (i > 0 && group.origin_uid <= cas_prefill_group_audit_q[i-1].origin_uid)
            `uvm_fatal("CAS_PREFILL", "audit ledger origins must be strictly increasing")
        width = derive_size_bytes(MEMBLOCK_OP_CLASS_AMO, group.cas_fuOpType);
        if (!group.valid || !is_cas_fuoptype(group.cas_fuOpType) ||
            group.origin_uid != group.store_low_uid || group.store_low_uid >= group.cas_uid ||
            group.cas_uid >= table_limit || group.selected_distance < 1 || group.selected_distance > 30 ||
            group.store_high_valid != (group.cas_fuOpType == MEMBLOCK_LSUOP_AMOCAS_Q) ||
            (group.store_high_valid && !(group.store_low_uid < group.store_high_uid && group.store_high_uid < group.cas_uid)) ||
            group.cas_uid < 64'(group.store_high_valid ? group.store_high_uid : group.store_low_uid) + group.selected_distance ||
            (group.address % width) != 0)
            `uvm_fatal("CAS_PREFILL", "invalid audited group shape/order/boundary")
        low = data.get_main_transaction(group.store_low_uid);
        owner = data.get_main_transaction(group.cas_uid);
        if (low.uid != group.store_low_uid || owner.uid != group.cas_uid ||
            low.op_class != MEMBLOCK_OP_CLASS_STORE || !low.validate_main_transaction() || low.vaddr != group.address ||
            low.fuOpType != (width == 4 ? MEMBLOCK_LSUOP_SW : MEMBLOCK_LSUOP_SD) ||
            !low.std_data_override_valid[0] || low.std_data_override[0] != group.compare_low ||
            owner.op_class != MEMBLOCK_OP_CLASS_AMO || owner.fuOpType != group.cas_fuOpType ||
            owner.vaddr != group.address || !owner.validate_main_transaction() ||
            owner.std_data_override[0] != group.compare_low || owner.std_data_override[1] != group.new_low ||
            !owner.std_data_override_valid[0] || !owner.std_data_override_valid[1] ||
            owner.amo_expect_misaligned || owner.amo_alignment_bytes != width ||
            low.tlbAF || low.tlbPF || low.tlbGPF || low.PBMT != 0 || low.pmaAF || low.denied || low.corrupt ||
            owner.tlbAF || owner.tlbPF || owner.tlbGPF || owner.PBMT != 0 || owner.pmaAF || owner.denied || owner.corrupt)
            `uvm_fatal("CAS_PREFILL", "audited Store/CAS member or frozen data mismatch")
        if (group.store_high_valid) begin
            high = data.get_main_transaction(group.store_high_uid);
            if (high.uid != group.store_high_uid || high.op_class != MEMBLOCK_OP_CLASS_STORE ||
                high.fuOpType != MEMBLOCK_LSUOP_SD || !high.validate_main_transaction() || high.vaddr != group.address + 8 ||
                !high.std_data_override_valid[0] || high.std_data_override[0] != group.compare_high ||
                owner.std_data_override[2] != group.compare_high || owner.std_data_override[3] != group.new_high ||
                high.tlbAF || high.tlbPF || high.tlbGPF || high.PBMT != 0 || high.pmaAF || high.denied || high.corrupt)
                `uvm_fatal("CAS_PREFILL", "audited CAS.Q high member mismatch")
        end
        for (memblock_uid_t uid = group.store_low_uid + 1; uid < group.cas_uid; uid++) begin
            if (group.store_high_valid && uid == group.store_high_uid) continue;
            if (cas_prefill_write_overlaps(data.get_main_transaction(uid), group))
                `uvm_fatal("CAS_PREFILL", $sformatf("intervening write uid=%0d destroys group origin=%0d", uid, group.origin_uid))
        end
    end
endfunction:check_all_cas_prefill_groups

function bit memblock_dispatch_base_sequence::is_lr_fuoptype(input bit [8:0] fuOpType);
    return fuOpType inside {MEMBLOCK_LSUOP_LR_W, MEMBLOCK_LSUOP_LR_D};
endfunction:is_lr_fuoptype

function int unsigned memblock_dispatch_base_sequence::randomize_lr_sc_distance();
    int unsigned weights[$];
    int bucket;

    for (int unsigned idx = 0; idx < 5; idx++) begin
        weights.push_back(seq_csr_common::get_amo_lr_sc_dist_weight(idx));
    end
    bucket = weighted_pick_index(weights);
    case (bucket)
        0: return seq_csr_common::get_amo_lr_sc_dist_fixed_value();
        1: return 0;
        2: return $urandom_range(5, 1);
        3: return $urandom_range(10, 6);
        4: return $urandom_range(100, 11);
        default: begin
            `uvm_fatal(get_type_name(), $sformatf("illegal LR/SC distance bucket=%0d", bucket))
        end
    endcase
    return 0;
endfunction:randomize_lr_sc_distance

function void memblock_dispatch_base_sequence::try_reserve_paired_sc(
    input main_control_transaction lr_tr,
    input int unsigned table_limit,
    input bit reserved_uid0_valid,
    input memblock_uid_t reserved_uid0,
    input bit reserved_uid1_valid,
    input memblock_uid_t reserved_uid1
);
    memblock_lr_sc_reservation_t reservation;
    longint unsigned candidate_uid;
    int unsigned selected_dist;
    memblock_uid_t selected_uid;
    main_control_transaction sc_probe;

    if (lr_tr == null || lr_tr.op_class != MEMBLOCK_OP_CLASS_AMO || !is_lr_fuoptype(lr_tr.fuOpType)) begin
        `uvm_fatal(get_type_name(), "try_reserve_paired_sc requires an LR transaction")
    end
    if ($urandom_range(99, 0) >= seq_csr_common::get_amo_lr_sc_pair_en_1_wt()) begin
        return;
    end

    selected_dist = randomize_lr_sc_distance();
    candidate_uid = 64'(lr_tr.uid) + 64'(selected_dist) + 1;
    if (find_next_free_companion_uid(candidate_uid, table_limit,
        reserved_uid0_valid, reserved_uid0, reserved_uid1_valid, reserved_uid1, selected_uid)) begin
        reservation = '{default:'0};
        reservation.valid = 1'b1;
        reservation.lr_uid = lr_tr.uid;
        reservation.sc_uid = selected_uid;
        reservation.sc_fuOpType = (lr_tr.fuOpType == MEMBLOCK_LSUOP_LR_W) ?
                                  MEMBLOCK_LSUOP_SC_W : MEMBLOCK_LSUOP_SC_D;
        reservation.same_addr = $urandom_range(99, 0) <
                                seq_csr_common::get_amo_lr_sc_same_addr_1_wt();
        reservation.lr_src_0 = lr_tr.src_0;
        reservation.lr_imm = lr_tr.imm;
        reservation.lr_expect_misaligned = lr_tr.amo_expect_misaligned;
        reservation.lr_alignment_bytes = lr_tr.amo_alignment_bytes;
        reservation.selected_dist = selected_dist;
        if (reservation.same_addr) begin
            sc_probe = main_control_transaction::type_id::create("paired_sc_protection_probe");
            sc_probe.uid = reservation.sc_uid;
            sc_probe.op_class = MEMBLOCK_OP_CLASS_AMO;
            sc_probe.fuOpType = reservation.sc_fuOpType;
            sc_probe.vaddr = lr_tr.vaddr;
            // LR 可读取保护范围；若未来同地址 SC 会破坏它，放弃配对而不改变已承诺地址。
            if (overlaps_pending_cas_prefill(sc_probe)) begin
                `uvm_info("LR_SC_PAIR", "skip same-address SC overlapping a pending CAS group", UVM_LOW)
                return;
            end
        end
        sc_reservation_by_uid[reservation.sc_uid] = reservation;
        `uvm_info("LR_SC_PAIR",
                  $sformatf("reserve LR uid=%0d -> SC uid=%0d dist=%0d same_addr=%0d initial=%0d skipped=%0d",
                            reservation.lr_uid, reservation.sc_uid,
                            reservation.selected_dist, reservation.same_addr,
                            candidate_uid, 64'(selected_uid) - candidate_uid),
                  UVM_LOW)
    end else begin
        `uvm_info("LR_SC_PAIR",
                  $sformatf("skip paired SC for LR uid=%0d: no legal future slot after forward scan",
                            lr_tr.uid),
                  UVM_LOW)
    end
endfunction:try_reserve_paired_sc

function main_control_transaction memblock_dispatch_base_sequence::make_paired_sc_transaction(
    input memblock_lr_sc_reservation_t reservation,
    input memblock_rob_key_t rob_key
);
    main_control_transaction tr;

    if (!reservation.valid ||
        !(reservation.sc_fuOpType inside {MEMBLOCK_LSUOP_SC_W, MEMBLOCK_LSUOP_SC_D})) begin
        `uvm_fatal(get_type_name(), "make_paired_sc_transaction got invalid reservation")
    end
    tr = main_control_transaction::type_id::create(
        $sformatf("paired_sc_uid_%0d_from_lr_%0d", reservation.sc_uid, reservation.lr_uid));
    if (tr == null || !tr.randomize()) begin
        `uvm_fatal(get_type_name(), "paired SC transaction randomize failed")
    end

    tr.uid = reservation.sc_uid;
    tr.op_class = MEMBLOCK_OP_CLASS_AMO;
    tr.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_UNKNOWN;
    tr.boundary_size_bytes = 0;
    apply_op_class_template(tr, reservation.sc_fuOpType);
    tr.robIdx_flag = rob_key.flag;
    tr.robIdx_value = rob_key.value;
    tr.lqIdx_flag = 1'b0;
    tr.lqIdx_value = '0;
    tr.sqIdx_flag = 1'b0;
    tr.sqIdx_value = '0;
    tr.tlbAF = 1'b0;
    tr.tlbPF = 1'b0;
    tr.tlbGPF = 1'b0;
    tr.PBMT = '0;
    tr.pmaAF = 1'b0;
    tr.corrupt = 1'b0;
    tr.denied = 1'b0;
    tr.delay = randomize_delay_value();
    tr.send_pri = 100;
    tr.send_pri_std = 100;

    if (reservation.same_addr) begin
        tr.src_0 = reservation.lr_src_0;
        tr.imm = reservation.lr_imm;
        tr.update_vaddr();
        tr.amo_expect_misaligned = reservation.lr_expect_misaligned;
        tr.amo_alignment_bytes = reservation.lr_alignment_bytes;
        if (tr.vaddr != reservation.lr_src_0 +
                        main_control_transaction::sign_extend_imm12(reservation.lr_imm)) begin
            `uvm_fatal(get_type_name(), "paired SC failed to preserve LR address")
        end
    end else begin
        apply_legal_addr_template(tr);
        apply_amo_address_policy(tr);
    end
    if (tr.amo_alignment_bytes != derive_size_bytes(tr.op_class, tr.fuOpType)) begin
        `uvm_fatal(get_type_name(), "paired SC alignment does not match SC width")
    end
    validate_main_table_entry(tr, $sformatf("paired SC uid=%0d", tr.uid));
    return tr;
endfunction:make_paired_sc_transaction

// 抽象职责：从本次命中 UID 重新采样 CSR/SFence 的下一预约目标。目标不在普通区间时
// 立即清为无效，保证永远不会截断、扩表或落入末尾 check_store。
function void memblock_dispatch_base_sequence::reschedule_control_reservation(
    ref memblock_control_reservation_plan_t plan,
    input longint unsigned base_uid,
    input int min_interval,
    input int max_interval,
    input int unsigned normal_main_trans_num
);
    int unsigned interval;
    longint unsigned candidate_uid;
    memblock_uid_t selected_uid;

    plan.target_valid = 1'b0;
    plan.next_uid = 0;
    if (!plan.enabled) begin
        return;
    end
    if (min_interval < 1 || max_interval < min_interval) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("control reservation interval invalid min=%0d max=%0d",
                             min_interval, max_interval))
    end
    interval = $urandom_range(max_interval, min_interval);
    candidate_uid = base_uid + interval;
    if (candidate_uid < base_uid || candidate_uid >= normal_main_trans_num) begin
        return;
    end
    // CSR/SFence 彼此允许同位；这里只跳过 SC/CAS companion，不能命中后删除 SC。
    if (!find_next_free_companion_uid(candidate_uid, normal_main_trans_num,
                                      0, 0, 0, 0, selected_uid)) return;
    plan.next_uid = selected_uid;
    plan.target_valid = 1'b1;
endfunction:reschedule_control_reservation

// 抽象职责：创建一个只携带 UID/ROB 与控制分类的主表条目；不调用普通地址、LSQ、
// fuType/fuOpType 或地址复用逻辑，保证后续 admission 可以在普通 flow 前分流。
function main_control_transaction memblock_dispatch_base_sequence::make_control_main_transaction(
    input string tr_name,
    input memblock_uid_t uid,
    input memblock_op_class_e op_class,
    input memblock_rob_key_t rob_key
);
    main_control_transaction tr;

    if (!is_control_op_class(op_class)) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("make_control_main_transaction got non-control op_class=%0d", op_class))
    end
    tr = main_control_transaction::type_id::create(tr_name);
    if (tr == null) begin
        `uvm_fatal(get_type_name(), $sformatf("failed to create control transaction %0s", tr_name))
    end
    tr.uid = uid;
    tr.op_class = op_class;
    tr.boundary_profile = MEMBLOCK_BOUNDARY_PROFILE_UNKNOWN;
    tr.boundary_size_bytes = 0;
    tr.lsq_flow = MEMBLOCK_LSQ_FLOW_NONE;
    tr.fuType = '0;
    tr.fuOpType = '0;
    tr.src_0 = '0;
    tr.imm = '0;
    tr.vaddr = '0;
    tr.robIdx_flag = rob_key.flag;
    tr.robIdx_value = rob_key.value;
    tr.lqIdx_flag = 1'b0;
    tr.lqIdx_value = '0;
    tr.sqIdx_flag = 1'b0;
    tr.sqIdx_value = '0;
    tr.numLsElem = memblock_num_ls_elem_t'(0);
    tr.tlbAF = 1'b0;
    tr.tlbPF = 1'b0;
    tr.tlbGPF = 1'b0;
    tr.PBMT = '0;
    tr.pmaAF = 1'b0;
    tr.corrupt = 1'b0;
    tr.denied = 1'b0;
    tr.delay = 0;
    tr.send_pri = 0;
    tr.send_pri_std = 0;
    validate_control_main_table_entry(tr, "make_control_main_transaction");
    return tr;
endfunction:make_control_main_transaction

function memblock_op_class_e memblock_dispatch_base_sequence::select_op_class_by_weight();
    int unsigned sel;
    memblock_vector_gen_cfg_t cfg;
    memblock_op_class_e classes[8];
    memblock_vector_static_builder::weight_t weights[$];
    if (seq_csr_common::vector_generation_enabled()) begin
        cfg = seq_csr_common::get_vector_gen_cfg();
        weights = '{seq_csr_common::get_op_class_int_load_wt(),seq_csr_common::get_op_class_fp_load_wt(),
                    seq_csr_common::get_op_class_store_wt(),seq_csr_common::get_op_class_prefetch_wt(),
                    seq_csr_common::get_op_class_amo_wt(),seq_csr_common::get_op_class_cbo_wt(),
                    cfg.op_class_vec_load_wt,cfg.op_class_vec_store_wt};
        classes = '{MEMBLOCK_OP_CLASS_INT_LOAD,MEMBLOCK_OP_CLASS_FP_LOAD,MEMBLOCK_OP_CLASS_STORE,
                    MEMBLOCK_OP_CLASS_PREFETCH,MEMBLOCK_OP_CLASS_AMO,MEMBLOCK_OP_CLASS_CBO,
                    MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE};
        return classes[memblock_vector_static_builder::pick(weights)];
    end

    sel = rand_weighted6(seq_csr_common::get_op_class_int_load_wt(),
                         seq_csr_common::get_op_class_fp_load_wt(),
                         seq_csr_common::get_op_class_store_wt(),
                         seq_csr_common::get_op_class_prefetch_wt(),
                         seq_csr_common::get_op_class_amo_wt(),
                         seq_csr_common::get_op_class_cbo_wt());
    case (sel)
        0: return MEMBLOCK_OP_CLASS_INT_LOAD;
        1: return MEMBLOCK_OP_CLASS_FP_LOAD;
        2: return MEMBLOCK_OP_CLASS_STORE;
        3: return MEMBLOCK_OP_CLASS_PREFETCH;
        4: return MEMBLOCK_OP_CLASS_AMO;
        5: return MEMBLOCK_OP_CLASS_CBO;
        default: begin
            `uvm_fatal(get_type_name(), $sformatf("illegal op_class select=%0d", sel))
        end
    endcase
    return MEMBLOCK_OP_CLASS_UNKNOWN;
endfunction:select_op_class_by_weight

function void memblock_dispatch_base_sequence::apply_minimal_op_template(input main_control_transaction tr);
    if (tr == null) begin
        `uvm_fatal(get_type_name(), "apply_minimal_op_template got null transaction")
    end

    case (tr.op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD,
        MEMBLOCK_OP_CLASS_FP_LOAD: begin
            tr.fuType   = MEMBLOCK_FUTYPE_LDU;
            tr.lsq_flow = MEMBLOCK_LSQ_FLOW_LOAD;
            tr.fuOpType = pick_fuop_by_weight(tr.op_class,"load_template");
            tr.numLsElem = memblock_num_ls_elem_t'(1);
        end
        MEMBLOCK_OP_CLASS_STORE: begin
            tr.fuType   = MEMBLOCK_FUTYPE_STU;
            tr.lsq_flow = MEMBLOCK_LSQ_FLOW_STORE;
            tr.fuOpType = random_store_fuoptype();
            tr.numLsElem = memblock_num_ls_elem_t'(1);
        end
        MEMBLOCK_OP_CLASS_PREFETCH: begin
            tr.fuType   = MEMBLOCK_FUTYPE_LDU;
            tr.lsq_flow = MEMBLOCK_LSQ_FLOW_LOAD;
            tr.fuOpType = random_prefetch_fuoptype();
            tr.numLsElem = memblock_num_ls_elem_t'(1);
        end
        MEMBLOCK_OP_CLASS_CBO: begin
            tr.fuType   = MEMBLOCK_FUTYPE_STU;
            tr.lsq_flow = MEMBLOCK_LSQ_FLOW_CBO;
            tr.fuOpType = random_cbo_fuoptype();
            tr.numLsElem = memblock_num_ls_elem_t'(1);
        end
        MEMBLOCK_OP_CLASS_AMO: begin
            tr.fuType   = MEMBLOCK_FUTYPE_MOU;
            tr.lsq_flow = MEMBLOCK_LSQ_FLOW_ATOMIC;
            tr.fuOpType = random_amo_fuoptype();
            tr.numLsElem = memblock_num_ls_elem_t'(0);
        end
        default: begin
            `uvm_fatal(get_type_name(), $sformatf("unsupported op_class=%0d", tr.op_class))
        end
    endcase
endfunction:apply_minimal_op_template

// 抽象职责：在自动地址模板确定目标VA后，统一满足Guest操作的零立即数合同。
function void memblock_dispatch_base_sequence::normalize_guest_memory_address(
    input main_control_transaction tr, input bit [63:0] target_va);
    if (memblock_op_behavior_util::is_guest_memory(tr.fuType,tr.fuOpType)) begin
        tr.src_0 = target_va;
        tr.imm = 0;
    end
    tr.update_vaddr();
endfunction

function void memblock_dispatch_base_sequence::apply_legal_addr_template(input main_control_transaction tr);
    bit [63:0] base;
    bit [63:0] range;
    bit [63:0] upper;
    bit [63:0] aligned_base;
    bit [63:0] aligned_upper;
    bit [63:0] align_mask;
    bit [63:0] latest_start;
    bit [63:0] slot_count;
    bit [63:0] slot_pick;
    bit [63:0] selected_vaddr;
    bit [63:0] access_end;
    int unsigned size_bytes;

    if (tr == null) begin
        `uvm_fatal(get_type_name(), "apply_legal_addr_template got null transaction")
    end

    base       = seq_csr_common::get_main_vaddr_base();
    range      = seq_csr_common::get_main_vaddr_range();
    upper      = base + range - 1;
    align_mask = 64'd63;
    size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);

    if (size_bytes == 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("apply_legal_addr_template uid=%0d cannot derive access size op_class=%0d fuOpType=0x%0h",
                             tr.uid, tr.op_class, tr.fuOpType))
    end
    if (range < size_bytes) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("main vaddr range=0x%0h is smaller than access size=%0d uid=%0d",
                             range, size_bytes, tr.uid))
    end

    aligned_base = (base + align_mask) & ~align_mask;
    latest_start  = upper - (size_bytes - 1);
    aligned_upper = latest_start & ~align_mask;
    if (aligned_base > aligned_upper) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("main vaddr window has no 64B-aligned slot for uid=%0d base=0x%0h upper=0x%0h size=%0d",
                             tr.uid, base, upper, size_bytes))
    end
    slot_count = ((aligned_upper - aligned_base) >> 6) + 1;

    if (slot_count <= 1) begin
        slot_pick = 64'd0;
    end else begin
        slot_pick = {$urandom(), $urandom()} % slot_count;
    end

    selected_vaddr = aligned_base + (slot_pick << 6);
    access_end = selected_vaddr + size_bytes - 1;
    if (selected_vaddr < base || access_end < selected_vaddr || access_end > upper ||
        (selected_vaddr & align_mask) != 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("main vaddr generation bug uid=%0d selected=0x%0h end=0x%0h window=[0x%0h,0x%0h] size=%0d",
                             tr.uid, selected_vaddr, access_end, base, upper, size_bytes))
    end

    tr.src_0 = selected_vaddr;
    tr.imm   = 64'h0;
    normalize_guest_memory_address(tr, tr.src_0);
    if (tr.vaddr != selected_vaddr) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("main vaddr update mismatch uid=%0d expected=0x%0h actual=0x%0h",
                             tr.uid, selected_vaddr, tr.vaddr))
    end
endfunction:apply_legal_addr_template

function void memblock_dispatch_base_sequence::apply_amo_address_policy(
    input main_control_transaction tr
);
    bit [63:0] base;
    bit [63:0] upper;
    bit [63:0] aligned;
    bit [63:0] address;
    int unsigned alignment;
    int unsigned offset;
    bit make_misaligned;

    if (tr == null || tr.op_class != MEMBLOCK_OP_CLASS_AMO) begin
        `uvm_fatal(get_type_name(), "apply_amo_address_policy requires an AMO transaction")
    end
    alignment = derive_size_bytes(tr.op_class, tr.fuOpType);
    if (!(alignment inside {4, 8, 16})) begin
        `uvm_fatal(get_type_name(), "AMO alignment must be 4, 8, or 16 bytes")
    end
    base = seq_csr_common::get_main_vaddr_base();
    upper = base + seq_csr_common::get_main_vaddr_range() - 1;
    aligned = tr.vaddr & ~(64'(alignment - 1));
    if (aligned < base) begin
        aligned = (base + alignment - 1) & ~(64'(alignment - 1));
    end
    if (aligned + alignment - 1 > upper) begin
        aligned = (upper - alignment + 1) & ~(64'(alignment - 1));
    end
    make_misaligned = $urandom_range(999, 0) <
                      seq_csr_common::get_amo_misalign_permille();
    offset = make_misaligned ? $urandom_range(alignment - 1, 1) : 0;
    address = aligned + offset;
    if (address < base || address + alignment - 1 > upper ||
        (make_misaligned && (address % alignment) == 0) ||
        (!make_misaligned && (address % alignment) != 0)) begin
        `uvm_fatal(get_type_name(), "AMO aligned/misaligned address generation escaped its contract")
    end
    tr.src_0 = address;
    tr.imm = '0;
    tr.update_vaddr();
    tr.amo_expect_misaligned = make_misaligned;
    tr.amo_alignment_bytes = alignment;
endfunction:apply_amo_address_policy

function void memblock_dispatch_base_sequence::build_boundary_candidate_cache();
    memblock_boundary_profile_e profiles[$];
    memblock_op_class_e op_classes[$];
    int unsigned profile_count;

    boundary_profile_cache.delete();
    boundary_candidate_cache_built = 1'b0;
    profile_count = 0;
    if (!seq_csr_common::get_boundary_profile_gen_en()) begin
        return;
    end

    enumerate_boundary_profiles(profiles);
    enumerate_op_classes(op_classes);
    foreach (profiles[pidx]) begin
        memblock_boundary_profile_candidate_t profile_entry;
        int unsigned profile_weight;

        profile_weight = seq_csr_common::get_boundary_profile_weight(profiles[pidx]);
        if (profile_weight == 0) begin
            continue;
        end

        profile_entry.profile = profiles[pidx];
        profile_entry.profile_weight = profile_weight;
        profile_entry.op_cache.delete();

        foreach (op_classes[oidx]) begin
            memblock_boundary_op_candidate_t op_entry;
            bit [8:0] legal_fuops[$];
            int unsigned legal_sizes[$];
            int unsigned positive_weight_count;
            int unsigned op_weight;

            op_weight = get_op_class_weight(op_classes[oidx]);
            if (op_weight == 0) begin
                continue;
            end
            if (!boundary_profile_supported_for_op(op_classes[oidx], profiles[pidx])) begin
                continue;
            end
            if (op_classes[oidx] == MEMBLOCK_OP_CLASS_STORE &&
                profiles[pidx] == MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B &&
                !seq_csr_common::get_store_cross_8b_within_16b_en()) begin
                continue;
            end

            begin
                bit [8:0] fuops[$];
                enumerate_fuoptypes(op_classes[oidx], fuops);
                foreach (fuops[fidx]) begin
                    int unsigned size_bytes;

                    size_bytes = derive_size_bytes(op_classes[oidx], fuops[fidx]);
                    if (boundary_profile_supported_for_fuop(op_classes[oidx], fuops[fidx], profiles[pidx], size_bytes)) begin
                        legal_fuops.push_back(fuops[fidx]);
                        legal_sizes.push_back(size_bytes);
                    end
                end
            end

            if (legal_fuops.size() == 0) begin
                `uvm_fatal(get_type_name(),
                           $sformatf("boundary cache support matrix mismatch: profile=%s op_class=%s has no legal fuOpType",
                                     boundary_profile_name(profiles[pidx]),
                                     op_class_name(op_classes[oidx])))
            end

            op_entry.op_class = op_classes[oidx];
            op_entry.op_class_weight = op_weight;
            op_entry.fuop_cache.delete();
            positive_weight_count = 0;
            foreach (legal_fuops[lidx]) begin
                if (get_fuop_weight(op_classes[oidx], legal_fuops[lidx]) > 0) begin
                    positive_weight_count++;
                end
            end

            if (positive_weight_count > 0) begin
                foreach (legal_fuops[lidx]) begin
                    int unsigned fuop_weight;
                    fuop_weight = get_fuop_weight(op_classes[oidx], legal_fuops[lidx]);
                    if (fuop_weight > 0) begin
                        memblock_boundary_fuop_candidate_t fuop_entry;

                        fuop_entry.fuOpType = legal_fuops[lidx];
                        fuop_entry.size_bytes = legal_sizes[lidx];
                        fuop_entry.cfg_fuop_weight = fuop_weight;
                        fuop_entry.effective_weight = fuop_weight;
                        fuop_entry.use_default = 1'b0;
                        op_entry.fuop_cache.push_back(fuop_entry);
                    end
                end
            end else begin
                bit [8:0] default_fuop;
                int unsigned default_size;
                memblock_boundary_fuop_candidate_t fuop_entry;

                `uvm_error(get_type_name(),
                           $sformatf("boundary cache config error: profile=%s op_class=%s legal fuOpType weights are all zero, use default fuOpType",
                                     boundary_profile_name(profiles[pidx]),
                                     op_class_name(op_classes[oidx])))
                default_fuop = default_fuop_by_op_profile(op_classes[oidx], profiles[pidx]);
                default_size = derive_size_bytes(op_classes[oidx], default_fuop);
                if (!fuop_belongs_to_op_class(op_classes[oidx], default_fuop)) begin
                    `uvm_fatal(get_type_name(),
                               $sformatf("default fuOpType not in op_class enum list: profile=%s op_class=%s fuOpType=0x%0h",
                                         boundary_profile_name(profiles[pidx]),
                                         op_class_name(op_classes[oidx]),
                                         default_fuop))
                end
                if (!boundary_profile_supported_for_fuop(op_classes[oidx], default_fuop, profiles[pidx], default_size)) begin
                    `uvm_fatal(get_type_name(),
                               $sformatf("default fuOpType illegal: profile=%s op_class=%s fuOpType=0x%0h size=%0d",
                                         boundary_profile_name(profiles[pidx]),
                                         op_class_name(op_classes[oidx]),
                                         default_fuop,
                                         default_size))
                end
                fuop_entry.fuOpType = default_fuop;
                fuop_entry.size_bytes = default_size;
                fuop_entry.cfg_fuop_weight = 0;
                fuop_entry.effective_weight = 1;
                fuop_entry.use_default = 1'b1;
                op_entry.fuop_cache.push_back(fuop_entry);
            end

            profile_entry.op_cache.push_back(op_entry);
        end

        if (profile_entry.op_cache.size() == 0) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("boundary profile %s weight is non-zero but no legal op_class/fuOpType candidate exists",
                                 boundary_profile_name(profiles[pidx])))
        end

        boundary_profile_cache.push_back(profile_entry);
        profile_count++;
    end

    if (boundary_profile_cache.size() == 0 || profile_count == 0) begin
        `uvm_fatal(get_type_name(), "MEMBLOCK_BOUNDARY_PROFILE_GEN_EN=1 requires at least one legal boundary_profile candidate")
    end
    boundary_candidate_cache_built = 1'b1;
    `uvm_info(get_type_name(),
              $sformatf("built boundary candidate cache with %0d profile entries", boundary_profile_cache.size()),
              UVM_LOW)
endfunction:build_boundary_candidate_cache

function void memblock_dispatch_base_sequence::generate_boundary_op_from_cache(input main_control_transaction tr);
    int unsigned weights[$];
    int profile_idx;
    int op_idx;
    int fuop_idx;
    memblock_boundary_profile_candidate_t profile_entry;
    memblock_boundary_op_candidate_t op_entry;
    memblock_boundary_fuop_candidate_t fuop_entry;

    if (!seq_csr_common::get_boundary_profile_gen_en()) begin
        `uvm_fatal(get_type_name(), "generate_boundary_op_from_cache called while MEMBLOCK_BOUNDARY_PROFILE_GEN_EN=0")
    end
    if (tr == null) begin
        `uvm_fatal(get_type_name(), "generate_boundary_op_from_cache got null transaction")
    end
    if (!boundary_candidate_cache_built) begin
        `uvm_fatal(get_type_name(), "boundary candidate cache is not built")
    end

    weights.delete();
    foreach (boundary_profile_cache[i]) begin
        weights.push_back(boundary_profile_cache[i].profile_weight);
    end
    profile_idx = weighted_pick_index(weights);
    profile_entry = boundary_profile_cache[profile_idx];
    tr.boundary_profile = profile_entry.profile;

    weights.delete();
    foreach (profile_entry.op_cache[i]) begin
        weights.push_back(profile_entry.op_cache[i].op_class_weight);
    end
    op_idx = weighted_pick_index(weights);
    op_entry = profile_entry.op_cache[op_idx];
    tr.op_class = op_entry.op_class;

    weights.delete();
    foreach (op_entry.fuop_cache[i]) begin
        weights.push_back(op_entry.fuop_cache[i].effective_weight);
    end
    fuop_idx = weighted_pick_index(weights);
    fuop_entry = op_entry.fuop_cache[fuop_idx];
    if (fuop_entry.use_default) begin
        `uvm_info(get_type_name(),
                  $sformatf("uid=%0d uses default boundary fuOpType profile=%s op_class=%s fuOpType=0x%0h",
                            tr.uid,
                            boundary_profile_name(profile_entry.profile),
                            op_class_name(op_entry.op_class),
                            fuop_entry.fuOpType),
                  UVM_MEDIUM)
    end

    apply_op_class_template(tr, fuop_entry.fuOpType);
    tr.boundary_size_bytes = fuop_entry.size_bytes;
endfunction:generate_boundary_op_from_cache

function void memblock_dispatch_base_sequence::apply_op_class_template(input main_control_transaction tr,
                                                                       input bit [8:0] fuOpType);
    if (tr == null) begin
        `uvm_fatal(get_type_name(), "apply_op_class_template got null transaction")
    end

    case (tr.op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD,
        MEMBLOCK_OP_CLASS_FP_LOAD: begin
            tr.fuType    = MEMBLOCK_FUTYPE_LDU;
            tr.lsq_flow  = MEMBLOCK_LSQ_FLOW_LOAD;
            tr.fuOpType  = fuOpType;
            tr.numLsElem = memblock_num_ls_elem_t'(1);
        end
        MEMBLOCK_OP_CLASS_STORE: begin
            tr.fuType    = MEMBLOCK_FUTYPE_STU;
            tr.lsq_flow  = MEMBLOCK_LSQ_FLOW_STORE;
            tr.fuOpType  = fuOpType;
            tr.numLsElem = memblock_num_ls_elem_t'(1);
        end
        MEMBLOCK_OP_CLASS_PREFETCH: begin
            tr.fuType    = MEMBLOCK_FUTYPE_LDU;
            tr.lsq_flow  = MEMBLOCK_LSQ_FLOW_LOAD;
            tr.fuOpType  = fuOpType;
            tr.numLsElem = memblock_num_ls_elem_t'(1);
        end
        MEMBLOCK_OP_CLASS_CBO: begin
            tr.fuType    = MEMBLOCK_FUTYPE_STU;
            tr.lsq_flow  = MEMBLOCK_LSQ_FLOW_CBO;
            tr.fuOpType  = fuOpType;
            tr.numLsElem = memblock_num_ls_elem_t'(1);
        end
        MEMBLOCK_OP_CLASS_AMO: begin
            tr.fuType    = MEMBLOCK_FUTYPE_MOU;
            tr.lsq_flow  = MEMBLOCK_LSQ_FLOW_ATOMIC;
            tr.fuOpType  = fuOpType;
            tr.numLsElem = memblock_num_ls_elem_t'(0);
        end
        default: begin
            `uvm_fatal(get_type_name(), $sformatf("unsupported boundary op_class=%0d", tr.op_class))
        end
    endcase
endfunction:apply_op_class_template

function void memblock_dispatch_base_sequence::apply_boundary_addr_template(input main_control_transaction tr,
                                                                            input memblock_boundary_profile_e profile,
                                                                            input int unsigned size_bytes);
    bit [63:0] final_vaddr;
    bit [63:0] end_vaddr;
    bit [63:0] size_minus_one;
    bit [63:0] imm12;
    bit [63:0] imm_sext;
    bit [63:0] src_0;

    if (!seq_csr_common::get_boundary_profile_gen_en()) begin
        `uvm_fatal(get_type_name(), "apply_boundary_addr_template called while MEMBLOCK_BOUNDARY_PROFILE_GEN_EN=0")
    end
    if (tr == null) begin
        `uvm_fatal(get_type_name(), "apply_boundary_addr_template got null transaction")
    end
    if (size_bytes == 0) begin
        `uvm_fatal(get_type_name(), $sformatf("apply_boundary_addr_template uid=%0d got zero size", tr.uid))
    end

    final_vaddr = gen_final_vaddr_by_profile(profile, size_bytes, tr.op_class);
    size_minus_one = size_bytes - 1;
    end_vaddr = final_vaddr + size_minus_one;
    if (end_vaddr < final_vaddr ||
        !is_sv39_positive_canonical(final_vaddr) ||
        !is_sv39_positive_canonical(end_vaddr)) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("boundary addr template bug uid=%0d profile=%s vaddr=0x%0h end=0x%0h size=%0d",
                             tr.uid, boundary_profile_name(profile), final_vaddr, end_vaddr, size_bytes))
    end

    imm12 = random_negative_imm12();
    imm_sext = main_control_transaction::sign_extend_imm12(imm12);
    src_0 = final_vaddr - imm_sext;
    if (src_0 + imm_sext != final_vaddr) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("boundary imm split bug uid=%0d final=0x%0h src=0x%0h imm=0x%0h",
                             tr.uid, final_vaddr, src_0, imm12))
    end

    tr.src_0 = src_0;
    tr.imm   = imm12;
    normalize_guest_memory_address(tr, final_vaddr);

    if (tr.vaddr != final_vaddr) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("boundary update_vaddr mismatch uid=%0d expect=0x%0h actual=0x%0h",
                             tr.uid, final_vaddr, tr.vaddr))
    end
    check_boundary_full_vaddr_span(tr,
                                   size_bytes,
                                   $sformatf("boundary template uid=%0d profile=%s",
                                             tr.uid, boundary_profile_name(profile)));
    if (classify_boundary_profile(tr.vaddr, size_bytes) != profile) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("boundary classify mismatch uid=%0d target=%s actual=%s vaddr=0x%0h size=%0d",
                             tr.uid,
                             boundary_profile_name(profile),
                             boundary_profile_name(classify_boundary_profile(tr.vaddr, size_bytes)),
                             tr.vaddr,
                             size_bytes))
    end
endfunction:apply_boundary_addr_template

// 中文注释：只验证自动 boundary transaction 的最终 full VA span。该 helper
// 不调用主表全局校验，因此不会改变 manual directed fault 的地址语义。
function void memblock_dispatch_base_sequence::check_boundary_full_vaddr_span(
    input main_control_transaction tr,
    input int unsigned size_bytes,
    input string caller
);
    bit [63:0] main_vaddr_base;
    bit [63:0] main_vaddr_range;
    bit [63:0] main_vaddr_upper;
    bit [63:0] size_minus_one;
    bit [63:0] full_end_vaddr;
    bit [64:0] main_vaddr_limit;

    if (tr == null) begin
        `uvm_fatal(get_type_name(), $sformatf("%s got null transaction", caller))
    end
    if (!seq_csr_common::get_boundary_profile_gen_en()) begin
        `uvm_fatal(get_type_name(), $sformatf("%s called while boundary generation is disabled", caller))
    end
    if (size_bytes == 0) begin
        `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d got zero access size", caller, tr.uid))
    end

    tr.update_vaddr();
    main_vaddr_base = seq_csr_common::get_main_vaddr_base();
    main_vaddr_range = seq_csr_common::get_main_vaddr_range();
    main_vaddr_limit = {1'b0, main_vaddr_base} + {1'b0, main_vaddr_range};
    if (main_vaddr_range == 0 || main_vaddr_limit[64]) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s has invalid MAIN_VADDR window base=0x%0h range=0x%0h",
                             caller, main_vaddr_base, main_vaddr_range))
    end
    main_vaddr_upper = main_vaddr_limit[63:0] - 64'd1;
    size_minus_one = size_bytes - 1;
    full_end_vaddr = tr.vaddr + size_minus_one;
    if (full_end_vaddr < tr.vaddr ||
        tr.vaddr < main_vaddr_base ||
        full_end_vaddr > main_vaddr_upper ||
        !is_sv39_positive_canonical(tr.vaddr) ||
        !is_sv39_positive_canonical(full_end_vaddr)) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s uid=%0d full VA is outside legal Sv39 window vaddr=0x%0h end=0x%0h window=[0x%0h,0x%0h] size=%0d",
                             caller, tr.uid, tr.vaddr, full_end_vaddr,
                             main_vaddr_base, main_vaddr_upper, size_bytes))
    end
endfunction:check_boundary_full_vaddr_span

function bit [63:0] memblock_dispatch_base_sequence::gen_final_vaddr_by_profile(input memblock_boundary_profile_e profile,
                                                                                 input int unsigned size_bytes,
                                                                                 input memblock_op_class_e op_class);
    bit [63:0] anchor;
    bit [63:0] final_offset;
    bit [63:0] tail_offset;
    bit [63:0] final_vaddr;
    int unsigned offset;
    int unsigned k;
    int unsigned bank;
    int unsigned line;

    if (size_bytes == 0) begin
        `uvm_fatal(get_type_name(), "gen_final_vaddr_by_profile got zero size")
    end

    case (profile)
        MEMBLOCK_BOUNDARY_PROFILE_ALIGNED: begin
            bit [63:0] align_bytes;
            align_bytes = (size_bytes >= 64) ? 64 : size_bytes;
            if (align_bytes == 0) begin
                align_bytes = 1;
            end
            anchor = random_aligned_vaddr(align_bytes, size_bytes - 1);
            return anchor;
        end
        MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B: begin
            if (!(size_bytes inside {2, 4})) begin
                `uvm_fatal(get_type_name(), $sformatf("MISALIGN_WITHIN_8B illegal size=%0d", size_bytes))
            end
            if (size_bytes == 2) begin
                case ($urandom_range(2, 0))
                    0: offset = 1;
                    1: offset = 3;
                    default: offset = 5;
                endcase
            end else begin
                offset = $urandom_range(3, 1);
            end
            final_offset = offset;
            tail_offset = final_offset + size_bytes - 1;
            if (tail_offset < final_offset) begin
                `uvm_fatal(get_type_name(), "MISALIGN_WITHIN_8B tail offset overflow")
            end
            anchor = random_aligned_vaddr(64'd8, tail_offset);
            final_vaddr = anchor + final_offset;
            if (final_vaddr < anchor) begin
                `uvm_fatal(get_type_name(), "MISALIGN_WITHIN_8B final VADDR overflow")
            end
            return final_vaddr;
        end
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B: begin
            int unsigned k_min;
            if (!(size_bytes inside {2, 4, 8})) begin
                `uvm_fatal(get_type_name(), $sformatf("CROSS_8B_WITHIN_16B illegal size=%0d", size_bytes))
            end
            k_min = (size_bytes > 8) ? (size_bytes - 8) : 1;
            k = $urandom_range(size_bytes - 1, k_min);
            final_offset = 64'd8 - k;
            tail_offset = final_offset + size_bytes - 1;
            if (tail_offset < final_offset) begin
                `uvm_fatal(get_type_name(), "CROSS_8B_WITHIN_16B tail offset overflow")
            end
            anchor = random_aligned_vaddr(64'd16, tail_offset);
            final_vaddr = anchor + final_offset;
            if (final_vaddr < anchor) begin
                `uvm_fatal(get_type_name(), "CROSS_8B_WITHIN_16B final VADDR overflow")
            end
            return final_vaddr;
        end
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_16B_SAME_LINE: begin
            if (!(size_bytes inside {2, 4, 8})) begin
                `uvm_fatal(get_type_name(), $sformatf("CROSS_16B_SAME_LINE illegal size=%0d", size_bytes))
            end
            bank = $urandom_range(2, 0);
            k = $urandom_range(size_bytes - 1, 1);
            final_offset = bank * 16 + 16 - k;
            tail_offset = final_offset + size_bytes - 1;
            if (tail_offset < final_offset) begin
                `uvm_fatal(get_type_name(), "CROSS_16B_SAME_LINE tail offset overflow")
            end
            anchor = random_aligned_vaddr(64'd64, tail_offset);
            final_vaddr = anchor + final_offset;
            if (final_vaddr < anchor) begin
                `uvm_fatal(get_type_name(), "CROSS_16B_SAME_LINE final VADDR overflow")
            end
            return final_vaddr;
        end
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K: begin
            if (!(size_bytes inside {2, 4, 8})) begin
                `uvm_fatal(get_type_name(), $sformatf("CROSS_CACHELINE_SAME_4K illegal size=%0d", size_bytes))
            end
            line = $urandom_range(62, 0);
            k = $urandom_range(size_bytes - 1, 1);
            final_offset = line * 64 + 64 - k;
            tail_offset = final_offset + size_bytes - 1;
            if (tail_offset < final_offset) begin
                `uvm_fatal(get_type_name(), "CROSS_CACHELINE_SAME_4K tail offset overflow")
            end
            anchor = random_aligned_vaddr(64'd4096, tail_offset);
            final_vaddr = anchor + final_offset;
            if (final_vaddr < anchor) begin
                `uvm_fatal(get_type_name(), "CROSS_CACHELINE_SAME_4K final VADDR overflow")
            end
            return final_vaddr;
        end
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_4K: begin
            if (!(size_bytes inside {2, 4, 8})) begin
                `uvm_fatal(get_type_name(), $sformatf("CROSS_4K illegal size=%0d", size_bytes))
            end
            k = $urandom_range(size_bytes - 1, 1);
            final_offset = 64'd4096 - k;
            tail_offset = final_offset + size_bytes - 1;
            if (tail_offset < final_offset) begin
                `uvm_fatal(get_type_name(), "CROSS_4K tail offset overflow")
            end
            anchor = random_aligned_vaddr(64'd4096, tail_offset);
            final_vaddr = anchor + final_offset;
            if (final_vaddr < anchor) begin
                `uvm_fatal(get_type_name(), "CROSS_4K final VADDR overflow")
            end
            return final_vaddr;
        end
        default: begin
            `uvm_fatal(get_type_name(), $sformatf("unsupported boundary profile=%0d", profile))
        end
    endcase

    return '0;
endfunction:gen_final_vaddr_by_profile

function void memblock_dispatch_base_sequence::check_boundary_profile(input main_control_transaction tr,
                                                                      input string caller);
    memblock_boundary_profile_e actual;

    if (tr == null) begin
        `uvm_fatal(get_type_name(), $sformatf("%s got null transaction", caller))
    end
    if (!seq_csr_common::get_boundary_profile_gen_en()) begin
        return;
    end
    actual = classify_boundary_profile(tr.vaddr, tr.boundary_size_bytes);
    if (actual != tr.boundary_profile) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s uid=%0d boundary_profile mismatch target=%s actual=%s vaddr=0x%0h size=%0d",
                             caller,
                             tr.uid,
                             boundary_profile_name(tr.boundary_profile),
                             boundary_profile_name(actual),
                             tr.vaddr,
                             tr.boundary_size_bytes))
    end
endfunction:check_boundary_profile

function memblock_boundary_profile_e memblock_dispatch_base_sequence::classify_boundary_profile(input bit [63:0] vaddr,
                                                                                                input int unsigned size_bytes);
    bit [63:0] end_vaddr;
    bit [63:0] size_minus_one;

    if (size_bytes == 0) begin
        return MEMBLOCK_BOUNDARY_PROFILE_UNKNOWN;
    end
    size_minus_one = size_bytes - 1;
    end_vaddr = vaddr + size_minus_one;
    if (end_vaddr < vaddr) begin
        return MEMBLOCK_BOUNDARY_PROFILE_UNKNOWN;
    end
    if ((vaddr >> 12) != (end_vaddr >> 12)) begin
        return MEMBLOCK_BOUNDARY_PROFILE_CROSS_4K;
    end
    if ((vaddr >> 6) != (end_vaddr >> 6)) begin
        return MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K;
    end
    // Accesses wider than 8B naturally span one or more 8B chunks even when
    // aligned. Classify naturally aligned wide accesses before the smaller
    // sub-boundary checks; otherwise (for example) AMOCAS.Q's 16B aligned
    // operand is incorrectly reported as CROSS_8B_WITHIN_16B. Page/cacheline
    // crossings remain higher-priority profiles above.
    if (size_bytes > 8 && (vaddr % size_bytes) == 0) begin
        return MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
    end
    if ((vaddr >> 4) != (end_vaddr >> 4)) begin
        return MEMBLOCK_BOUNDARY_PROFILE_CROSS_16B_SAME_LINE;
    end
    if ((vaddr >> 3) != (end_vaddr >> 3)) begin
        return MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B;
    end
    if ((vaddr % size_bytes) == 0) begin
        return MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
    end
    return MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B;
endfunction:classify_boundary_profile

function bit memblock_dispatch_base_sequence::boundary_profile_supported_for_op(input memblock_op_class_e op_class,
                                                                                input memblock_boundary_profile_e profile);
    case (op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD,
        MEMBLOCK_OP_CLASS_FP_LOAD,
        MEMBLOCK_OP_CLASS_STORE: begin
            return profile == MEMBLOCK_BOUNDARY_PROFILE_ALIGNED ||
                   profile == MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B ||
                   profile == MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B ||
                   profile == MEMBLOCK_BOUNDARY_PROFILE_CROSS_16B_SAME_LINE ||
                   profile == MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K ||
                   profile == MEMBLOCK_BOUNDARY_PROFILE_CROSS_4K;
        end
        MEMBLOCK_OP_CLASS_PREFETCH,
        MEMBLOCK_OP_CLASS_CBO,
        MEMBLOCK_OP_CLASS_AMO: begin
            return profile == MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
        end
        default: begin
            return 1'b0;
        end
    endcase
endfunction:boundary_profile_supported_for_op

function bit memblock_dispatch_base_sequence::boundary_profile_supported_for_fuop(input memblock_op_class_e op_class,
                                                                                  input bit [8:0] fuOpType,
                                                                                  input memblock_boundary_profile_e profile,
                                                                                  input int unsigned size_bytes);
    if (!boundary_profile_supported_for_op(op_class, profile) || size_bytes == 0) begin
        return 1'b0;
    end

    case (profile)
        MEMBLOCK_BOUNDARY_PROFILE_ALIGNED: begin
            return 1'b1;
        end
        MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B: begin
            return size_bytes == 2 || size_bytes == 4;
        end
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B,
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_16B_SAME_LINE,
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K,
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_4K: begin
            return size_bytes == 2 || size_bytes == 4 || size_bytes == 8;
        end
        default: begin
            return 1'b0;
        end
    endcase
endfunction:boundary_profile_supported_for_fuop

function void memblock_dispatch_base_sequence::enumerate_boundary_profiles(ref memblock_boundary_profile_e profiles[$]);
    profiles.delete();
    profiles.push_back(MEMBLOCK_BOUNDARY_PROFILE_ALIGNED);
    profiles.push_back(MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B);
    profiles.push_back(MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B);
    profiles.push_back(MEMBLOCK_BOUNDARY_PROFILE_CROSS_16B_SAME_LINE);
    profiles.push_back(MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K);
    profiles.push_back(MEMBLOCK_BOUNDARY_PROFILE_CROSS_4K);
endfunction:enumerate_boundary_profiles

function void memblock_dispatch_base_sequence::enumerate_op_classes(ref memblock_op_class_e op_classes[$]);
    op_classes.delete();
    op_classes.push_back(MEMBLOCK_OP_CLASS_INT_LOAD);
    op_classes.push_back(MEMBLOCK_OP_CLASS_FP_LOAD);
    op_classes.push_back(MEMBLOCK_OP_CLASS_STORE);
    op_classes.push_back(MEMBLOCK_OP_CLASS_PREFETCH);
    op_classes.push_back(MEMBLOCK_OP_CLASS_AMO);
    op_classes.push_back(MEMBLOCK_OP_CLASS_CBO);
endfunction:enumerate_op_classes

function void memblock_dispatch_base_sequence::enumerate_fuoptypes(input memblock_op_class_e op_class,
                                                                   ref bit [8:0] fuops[$]);
    fuops.delete();
    case (op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD,
        MEMBLOCK_OP_CLASS_FP_LOAD: begin
            fuops.push_back(MEMBLOCK_LSUOP_LB);
            fuops.push_back(MEMBLOCK_LSUOP_LH);
            fuops.push_back(MEMBLOCK_LSUOP_LW);
            fuops.push_back(MEMBLOCK_LSUOP_LD);
            fuops.push_back(MEMBLOCK_LSUOP_LBU);
            fuops.push_back(MEMBLOCK_LSUOP_LHU);
            fuops.push_back(MEMBLOCK_LSUOP_LWU);
            if (op_class == MEMBLOCK_OP_CLASS_INT_LOAD) begin
                fuops.push_back(MEMBLOCK_LSUOP_HLVB);
                fuops.push_back(MEMBLOCK_LSUOP_HLVH);
                fuops.push_back(MEMBLOCK_LSUOP_HLVW);
                fuops.push_back(MEMBLOCK_LSUOP_HLVD);
                fuops.push_back(MEMBLOCK_LSUOP_HLVBU);
                fuops.push_back(MEMBLOCK_LSUOP_HLVHU);
                fuops.push_back(MEMBLOCK_LSUOP_HLVWU);
                fuops.push_back(MEMBLOCK_LSUOP_HLVXHU);
                fuops.push_back(MEMBLOCK_LSUOP_HLVXWU);
            end
        end
        MEMBLOCK_OP_CLASS_STORE: begin
            fuops.push_back(MEMBLOCK_LSUOP_SB);
            fuops.push_back(MEMBLOCK_LSUOP_SH);
            fuops.push_back(MEMBLOCK_LSUOP_SW);
            fuops.push_back(MEMBLOCK_LSUOP_SD);
            fuops.push_back(MEMBLOCK_LSUOP_HSVB);
            fuops.push_back(MEMBLOCK_LSUOP_HSVH);
            fuops.push_back(MEMBLOCK_LSUOP_HSVW);
            fuops.push_back(MEMBLOCK_LSUOP_HSVD);

        end
        MEMBLOCK_OP_CLASS_PREFETCH: begin
            fuops.push_back(MEMBLOCK_LSUOP_PREFETCH_I);
            fuops.push_back(MEMBLOCK_LSUOP_PREFETCH_R);
            fuops.push_back(MEMBLOCK_LSUOP_PREFETCH_W);
        end
        MEMBLOCK_OP_CLASS_CBO: begin
            fuops.push_back(MEMBLOCK_LSUOP_CBO_ZERO);
            fuops.push_back(MEMBLOCK_LSUOP_CBO_CLEAN);
            fuops.push_back(MEMBLOCK_LSUOP_CBO_FLUSH);
            fuops.push_back(MEMBLOCK_LSUOP_CBO_INVAL);
        end
        MEMBLOCK_OP_CLASS_AMO: begin
            fuops.push_back(MEMBLOCK_LSUOP_LR_W);
            fuops.push_back(MEMBLOCK_LSUOP_SC_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOSWAP_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOADD_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOXOR_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOAND_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOOR_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOMIN_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOMAX_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOMINU_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOMAXU_W);
            fuops.push_back(MEMBLOCK_LSUOP_LR_D);
            fuops.push_back(MEMBLOCK_LSUOP_SC_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOSWAP_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOADD_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOXOR_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOAND_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOOR_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOMIN_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOMAX_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOMINU_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOMAXU_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOCAS_W);
            fuops.push_back(MEMBLOCK_LSUOP_AMOCAS_D);
            fuops.push_back(MEMBLOCK_LSUOP_AMOCAS_Q);
        end
        default: begin
        end
    endcase
endfunction:enumerate_fuoptypes

function bit memblock_dispatch_base_sequence::fuop_belongs_to_op_class(input memblock_op_class_e op_class,
                                                                       input bit [8:0] fuOpType);
    bit [8:0] fuops[$];

    enumerate_fuoptypes(op_class, fuops);
    foreach (fuops[i]) begin
        if (fuops[i] == fuOpType) begin
            return 1'b1;
        end
    end
    return 1'b0;
endfunction:fuop_belongs_to_op_class

function int unsigned memblock_dispatch_base_sequence::get_op_class_weight(input memblock_op_class_e op_class);
    case (op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD: return seq_csr_common::get_op_class_int_load_wt();
        MEMBLOCK_OP_CLASS_FP_LOAD:  return seq_csr_common::get_op_class_fp_load_wt();
        MEMBLOCK_OP_CLASS_STORE:    return seq_csr_common::get_op_class_store_wt();
        MEMBLOCK_OP_CLASS_PREFETCH: return seq_csr_common::get_op_class_prefetch_wt();
        MEMBLOCK_OP_CLASS_AMO:      return seq_csr_common::get_op_class_amo_wt();
        MEMBLOCK_OP_CLASS_CBO:      return seq_csr_common::get_op_class_cbo_wt();
        default:                    return 0;
    endcase
endfunction:get_op_class_weight

function int unsigned memblock_dispatch_base_sequence::get_fuop_weight(input memblock_op_class_e op_class,
                                                                       input bit [8:0] fuOpType);
    return seq_csr_common::get_fuop_weight(op_class, fuOpType);
endfunction:get_fuop_weight

function bit [8:0] memblock_dispatch_base_sequence::pick_fuop_by_weight(input memblock_op_class_e op_class,
                                                                        input string caller);
    bit [8:0] fuops[$];
    bit [8:0] legal_fuops[$];
    int unsigned weights[$];
    int idx;

    enumerate_fuoptypes(op_class, fuops);
    foreach (fuops[i]) begin
        int unsigned weight;

        weight = get_fuop_weight(op_class, fuops[i]);
        if (weight != 0) begin
            legal_fuops.push_back(fuops[i]);
            weights.push_back(weight);
        end
    end

    if (legal_fuops.size() == 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s op_class=%s has no fuOpType with non-zero weight",
                             caller, op_class_name(op_class)))
    end

    idx = weighted_pick_index(weights);
    return legal_fuops[idx];
endfunction:pick_fuop_by_weight

function bit [8:0] memblock_dispatch_base_sequence::default_fuop_by_op_profile(input memblock_op_class_e op_class,
                                                                               input memblock_boundary_profile_e profile);
    case (op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD,
        MEMBLOCK_OP_CLASS_FP_LOAD: begin
            if (profile == MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B) begin
                return MEMBLOCK_LSUOP_LW;
            end
            return MEMBLOCK_LSUOP_LD;
        end
        MEMBLOCK_OP_CLASS_STORE: begin
            if (profile == MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B) begin
                return MEMBLOCK_LSUOP_SW;
            end
            return MEMBLOCK_LSUOP_SD;
        end
        MEMBLOCK_OP_CLASS_PREFETCH: return MEMBLOCK_LSUOP_PREFETCH_R;
        MEMBLOCK_OP_CLASS_CBO:      return MEMBLOCK_LSUOP_CBO_CLEAN;
        MEMBLOCK_OP_CLASS_AMO:      return MEMBLOCK_LSUOP_AMOADD_D;
        default: begin
            `uvm_fatal(get_type_name(), $sformatf("no default fuOpType for op_class=%0d profile=%0d", op_class, profile))
        end
    endcase
    return '0;
endfunction:default_fuop_by_op_profile

function bit [8:0] memblock_dispatch_base_sequence::default_fuop_by_op_class_and_size(input memblock_op_class_e op_class,
                                                                                      input int unsigned size_bytes);
    case (op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD,
        MEMBLOCK_OP_CLASS_FP_LOAD: begin
            case (size_bytes)
                1: return MEMBLOCK_LSUOP_LB;
                2: return MEMBLOCK_LSUOP_LH;
                4: return MEMBLOCK_LSUOP_LW;
                8: return MEMBLOCK_LSUOP_LD;
                default: begin
                    `uvm_fatal(get_type_name(), $sformatf("no default load fuOpType for size=%0d", size_bytes))
                end
            endcase
        end
        MEMBLOCK_OP_CLASS_STORE: begin
            case (size_bytes)
                1: return MEMBLOCK_LSUOP_SB;
                2: return MEMBLOCK_LSUOP_SH;
                4: return MEMBLOCK_LSUOP_SW;
                8: return MEMBLOCK_LSUOP_SD;
                default: begin
                    `uvm_fatal(get_type_name(), $sformatf("no default store fuOpType for size=%0d", size_bytes))
                end
            endcase
        end
        MEMBLOCK_OP_CLASS_PREFETCH: begin
            if (size_bytes == 64) begin
                return MEMBLOCK_LSUOP_PREFETCH_R;
            end
        end
        MEMBLOCK_OP_CLASS_CBO: begin
            if (size_bytes == 64) begin
                return MEMBLOCK_LSUOP_CBO_CLEAN;
            end
        end
        MEMBLOCK_OP_CLASS_AMO: begin
            case (size_bytes)
                4: return MEMBLOCK_LSUOP_AMOADD_W;
                8: return MEMBLOCK_LSUOP_AMOADD_D;
                default: begin
                    `uvm_fatal(get_type_name(), $sformatf("no default AMO fuOpType for size=%0d", size_bytes))
                end
            endcase
        end
        default: begin
        end
    endcase
    `uvm_fatal(get_type_name(), $sformatf("no default fuOpType for op_class=%s size=%0d",
                                          op_class_name(op_class), size_bytes))
    return '0;
endfunction:default_fuop_by_op_class_and_size

function bit [8:0] memblock_dispatch_base_sequence::choose_fuop_by_op_class_and_size(input memblock_op_class_e op_class,
                                                                                     input int unsigned size_bytes,
                                                                                     input string caller);
    bit [8:0] fuops[$];
    bit [8:0] legal_fuops[$];
    int unsigned weights[$];
    int unsigned legal_count;
    bit [8:0] default_fuop;
    int idx;

    enumerate_fuoptypes(op_class, fuops);
    legal_count = 0;
    foreach (fuops[i]) begin
        if (derive_size_bytes(op_class, fuops[i]) == size_bytes) begin
            int unsigned weight;

            legal_count++;
            weight = get_fuop_weight(op_class, fuops[i]);
            if (weight != 0) begin
                legal_fuops.push_back(fuops[i]);
                weights.push_back(weight);
            end
        end
    end

    if (legal_count == 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s op_class=%s has no legal fuOpType with size=%0d",
                             caller, op_class_name(op_class), size_bytes))
    end

    if (legal_fuops.size() == 0) begin
        `uvm_error(get_type_name(),
                   $sformatf("%s op_class=%s size=%0d legal fuOpType weights are all zero, use default fuOpType",
                             caller, op_class_name(op_class), size_bytes))
        default_fuop = default_fuop_by_op_class_and_size(op_class, size_bytes);
        if (!fuop_belongs_to_op_class(op_class, default_fuop) ||
            derive_size_bytes(op_class, default_fuop) != size_bytes) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%s default fuOpType illegal op_class=%s fuOpType=0x%0h size=%0d",
                                 caller, op_class_name(op_class), default_fuop, size_bytes))
        end
        return default_fuop;
    end

    idx = weighted_pick_index(weights);
    return legal_fuops[idx];
endfunction:choose_fuop_by_op_class_and_size

function int unsigned memblock_dispatch_base_sequence::derive_size_bytes(input memblock_op_class_e op_class,
                                                                         input bit [8:0] fuOpType);
    if (op_class == MEMBLOCK_OP_CLASS_INT_LOAD &&
        memblock_op_behavior_util::is_guest_read(MEMBLOCK_FUTYPE_LDU,fuOpType))
        return 1 << fuOpType[1:0];
    if (op_class == MEMBLOCK_OP_CLASS_STORE &&
        memblock_op_behavior_util::is_guest_write(MEMBLOCK_FUTYPE_STU,fuOpType))
        return 1 << fuOpType[1:0];
    case (op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD,
        MEMBLOCK_OP_CLASS_FP_LOAD: begin
            case (fuOpType)
                MEMBLOCK_LSUOP_LB,
                MEMBLOCK_LSUOP_LBU: return 1;
                MEMBLOCK_LSUOP_LH,
                MEMBLOCK_LSUOP_LHU: return 2;
                MEMBLOCK_LSUOP_LW,
                MEMBLOCK_LSUOP_LWU: return 4;
                MEMBLOCK_LSUOP_LD:  return 8;
                default:            return 0;
            endcase
        end
        MEMBLOCK_OP_CLASS_STORE: begin
            case (fuOpType)
                MEMBLOCK_LSUOP_SB: return 1;
                MEMBLOCK_LSUOP_SH: return 2;
                MEMBLOCK_LSUOP_SW: return 4;
                MEMBLOCK_LSUOP_SD: return 8;
                default:           return 0;
            endcase
        end
        MEMBLOCK_OP_CLASS_PREFETCH,
        MEMBLOCK_OP_CLASS_CBO: begin
            return 64;
        end
        MEMBLOCK_OP_CLASS_AMO: begin
            if (fuOpType == MEMBLOCK_LSUOP_AMOCAS_Q) begin
                return 16;
            end
            if (fuOpType[1:0] == 2'b10) begin
                return 4;
            end
            return 8;
        end
        default: begin
            return 0;
        end
    endcase
endfunction:derive_size_bytes

function int memblock_dispatch_base_sequence::weighted_pick_index(input int unsigned weights[$]);
    longint unsigned total;
    longint unsigned pick;
    longint unsigned threshold;
    longint unsigned acc;

    total = 0;
    foreach (weights[i]) begin
        total += weights[i];
    end
    if (total == 0) begin
        `uvm_fatal(get_type_name(), "weighted_pick_index got total weight zero")
    end
    threshold = (64'd0-total) % total;
    do pick = {$urandom(),$urandom()}; while (pick < threshold);
    pick = pick % total;
    acc = 0;
    foreach (weights[i]) begin
        acc += weights[i];
        if (pick < acc) begin
            return i;
        end
    end
    `uvm_fatal(get_type_name(), "weighted_pick_index reached unreachable state")
    return -1;
endfunction:weighted_pick_index

function bit memblock_dispatch_base_sequence::is_sv39_positive_canonical(input bit [63:0] vaddr);
    return vaddr[63:38] == '0;
endfunction:is_sv39_positive_canonical

function bit [63:0] memblock_dispatch_base_sequence::random64();
    return {$urandom(), $urandom()};
endfunction:random64

function bit [63:0] memblock_dispatch_base_sequence::random_aligned_vaddr(
    input bit [63:0] align_bytes,
    input bit [63:0] tail_offset
);
    bit [63:0] main_vaddr_base;
    bit [63:0] main_vaddr_range;
    bit [63:0] main_vaddr_upper;
    bit [63:0] align_mask;
    bit [63:0] latest_anchor;
    bit [63:0] aligned_first;
    bit [63:0] aligned_last;
    bit [63:0] slot_count;
    bit [63:0] slot_pick;
    bit [63:0] candidate;
    bit [64:0] main_vaddr_limit;
    bit [64:0] wide_aligned_first;
    bit [64:0] wide_slot_count;
    bit [64:0] wide_candidate;
    bit [64:0] wide_access_end;
    bit [129:0] slot_product;

    if (align_bytes == 0) begin
        `uvm_fatal(get_type_name(), "random_aligned_vaddr got zero alignment")
    end
    align_mask = align_bytes - 64'd1;
    if ((align_bytes & align_mask) != 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("random_aligned_vaddr align=0x%0h is not a power of two", align_bytes))
    end

    // 中文注释：anchor 与完整访问尾部必须同时受 MAIN_VADDR 窗口约束。65-bit
    // 加法及 130-bit 槽乘法只用于发现地址运算截断，不进入 transaction 或 DUT 接口。
    main_vaddr_base = seq_csr_common::get_main_vaddr_base();
    main_vaddr_range = seq_csr_common::get_main_vaddr_range();
    main_vaddr_limit = {1'b0, main_vaddr_base} + {1'b0, main_vaddr_range};
    if (main_vaddr_range == 0 || main_vaddr_limit[64]) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("random_aligned_vaddr invalid MAIN_VADDR window base=0x%0h range=0x%0h",
                             main_vaddr_base, main_vaddr_range))
    end
    main_vaddr_upper = main_vaddr_limit[63:0] - 64'd1;
    if (main_vaddr_range <= tail_offset) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("random_aligned_vaddr cannot fit tail=0x%0h in MAIN_VADDR window [0x%0h,0x%0h]",
                             tail_offset, main_vaddr_base, main_vaddr_upper))
    end
    latest_anchor = main_vaddr_upper - tail_offset;
    wide_aligned_first = {1'b0, main_vaddr_base} + {1'b0, align_mask};
    if (wide_aligned_first[64]) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("random_aligned_vaddr alignment overflows base=0x%0h align=0x%0h",
                             main_vaddr_base, align_bytes))
    end
    aligned_first = wide_aligned_first[63:0] & ~align_mask;
    aligned_last = latest_anchor & ~align_mask;
    if (aligned_first < main_vaddr_base || aligned_first > aligned_last ||
        aligned_last > latest_anchor) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("random_aligned_vaddr has no legal slot window=[0x%0h,0x%0h] align=0x%0h tail=0x%0h",
                             main_vaddr_base, main_vaddr_upper, align_bytes, tail_offset))
    end

    wide_slot_count = (({1'b0, aligned_last} - {1'b0, aligned_first}) /
                       {1'b0, align_bytes}) + 65'd1;
    if (wide_slot_count[64] || wide_slot_count == 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("random_aligned_vaddr invalid slot count align=0x%0h first=0x%0h last=0x%0h",
                             align_bytes, aligned_first, aligned_last))
    end
    slot_count = wide_slot_count[63:0];
    slot_pick = random64() % slot_count;

    // Explicitly widen both operands: SV multiplication otherwise may retain the
    // operand width and make the following overflow check ineffective.
    slot_product = {66'd0, slot_pick} * {66'd0, align_bytes};
    if (slot_product[129:64] != '0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("random_aligned_vaddr slot multiplication overflows pick=0x%0h align=0x%0h",
                             slot_pick, align_bytes))
    end
    wide_candidate = {1'b0, aligned_first} + slot_product[64:0];
    candidate = wide_candidate[63:0];
    wide_access_end = {1'b0, candidate} + {1'b0, tail_offset};
    if (wide_candidate[64] || candidate < aligned_first || candidate > aligned_last ||
        wide_access_end[64] || wide_access_end[63:0] > main_vaddr_upper) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("random_aligned_vaddr selected invalid anchor=0x%0h tail=0x%0h window=[0x%0h,0x%0h]",
                             candidate, tail_offset, main_vaddr_base, main_vaddr_upper))
    end
    return candidate;
endfunction:random_aligned_vaddr

function bit [63:0] memblock_dispatch_base_sequence::random_negative_imm12();
    bit [11:0] imm12;

    imm12 = $urandom_range(12'hfff, 12'h800);
    return {52'h0, imm12};
endfunction:random_negative_imm12

function string memblock_dispatch_base_sequence::boundary_profile_name(input memblock_boundary_profile_e profile);
    case (profile)
        MEMBLOCK_BOUNDARY_PROFILE_ALIGNED:                 return "ALIGNED";
        MEMBLOCK_BOUNDARY_PROFILE_MISALIGN_WITHIN_8B:      return "MISALIGN_WITHIN_8B";
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B:     return "CROSS_8B_WITHIN_16B";
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_16B_SAME_LINE:     return "CROSS_16B_SAME_LINE";
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_CACHELINE_SAME_4K: return "CROSS_CACHELINE_SAME_4K";
        MEMBLOCK_BOUNDARY_PROFILE_CROSS_4K:                return "CROSS_4K";
        default:                                           return "UNKNOWN";
    endcase
endfunction:boundary_profile_name

function string memblock_dispatch_base_sequence::op_class_name(input memblock_op_class_e op_class);
    case (op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD: return "INT_LOAD";
        MEMBLOCK_OP_CLASS_FP_LOAD:  return "FP_LOAD";
        MEMBLOCK_OP_CLASS_STORE:    return "STORE";
        MEMBLOCK_OP_CLASS_PREFETCH: return "PREFETCH";
        MEMBLOCK_OP_CLASS_AMO:      return "AMO";
        MEMBLOCK_OP_CLASS_CBO:      return "CBO";
        default:                    return "UNKNOWN";
    endcase
endfunction:op_class_name


function bit [8:0] memblock_dispatch_base_sequence::random_load_fuoptype();
    return pick_fuop_by_weight(MEMBLOCK_OP_CLASS_INT_LOAD, "random_load_fuoptype");
endfunction:random_load_fuoptype

function bit [8:0] memblock_dispatch_base_sequence::random_store_fuoptype();
    return pick_fuop_by_weight(MEMBLOCK_OP_CLASS_STORE, "random_store_fuoptype");
endfunction:random_store_fuoptype

function bit [8:0] memblock_dispatch_base_sequence::random_prefetch_fuoptype();
    return pick_fuop_by_weight(MEMBLOCK_OP_CLASS_PREFETCH, "random_prefetch_fuoptype");
endfunction:random_prefetch_fuoptype

function bit [8:0] memblock_dispatch_base_sequence::random_cbo_fuoptype();
    return pick_fuop_by_weight(MEMBLOCK_OP_CLASS_CBO, "random_cbo_fuoptype");
endfunction:random_cbo_fuoptype

function bit [8:0] memblock_dispatch_base_sequence::random_amo_fuoptype();
    return pick_fuop_by_weight(MEMBLOCK_OP_CLASS_AMO, "random_amo_fuoptype");
endfunction:random_amo_fuoptype

function memblock_rob_key_t memblock_dispatch_base_sequence::choose_rob_start_key();
    memblock_rob_key_t key;
    int unsigned sel;
    int unsigned mid_lo;
    int unsigned mid_hi;
    int unsigned near_lo;

    key.flag = 1'b0;
    if (seq_csr_common::get_rob_start_fixed_en()) begin
        key.value = seq_csr_common::get_rob_start_fixed_value();
        return key;
    end

    sel = rand_weighted3(seq_csr_common::get_rob_start_zero_wt(),
                         seq_csr_common::get_rob_start_mid_wt(),
                         seq_csr_common::get_rob_start_near_wrap_wt());
    case (sel)
        0: key.value = '0;
        1: begin
            mid_lo = MEMBLOCK_ROB_SIZE / 4;
            mid_hi = (MEMBLOCK_ROB_SIZE * 3) / 4;
            if (mid_hi <= mid_lo) begin
                key.value = mid_lo;
            end else begin
                key.value = $urandom_range(mid_hi, mid_lo);
            end
        end
        default: begin
            near_lo = (MEMBLOCK_ROB_SIZE > 8) ? (MEMBLOCK_ROB_SIZE - 8) : 0;
            key.value = $urandom_range(MEMBLOCK_ROB_SIZE - 1, near_lo);
        end
    endcase
    return key;
endfunction:choose_rob_start_key

function int unsigned memblock_dispatch_base_sequence::choose_addr_ref_window();
    int unsigned fixed_window;
    int unsigned max_window;
    int unsigned sel;
    int unsigned lo;
    int unsigned hi;

    fixed_window = seq_csr_common::get_addr_ref_window_fixed();
    max_window = seq_csr_common::get_addr_ref_window_max();
    if (fixed_window > 0) begin
        return fixed_window;
    end

    sel = rand_weighted3(seq_csr_common::get_addr_ref_window_small_weight(),
                         seq_csr_common::get_addr_ref_window_medium_weight(),
                         seq_csr_common::get_addr_ref_window_large_weight());
    case (sel)
        0: begin
            lo = 1;
            hi = max_window / 4;
        end
        1: begin
            lo = max_window / 4;
            hi = max_window / 2;
        end
        default: begin
            lo = max_window / 2;
            hi = max_window;
        end
    endcase

    if (lo < 1) begin
        lo = 1;
    end
    if (hi < lo) begin
        hi = lo;
    end
    if (hi > max_window) begin
        hi = max_window;
    end
    return $urandom_range(hi, lo);
endfunction:choose_addr_ref_window

function memblock_addr_reuse_kind_e memblock_dispatch_base_sequence::select_addr_reuse_kind();
    int unsigned sel;

    sel = rand_weighted4(seq_csr_common::get_addr_reuse_load_after_store_wt(),
                         seq_csr_common::get_addr_reuse_load_after_load_wt(),
                         seq_csr_common::get_addr_reuse_store_after_load_wt(),
                         seq_csr_common::get_addr_reuse_store_after_store_wt());
    case (sel)
        0: return MEMBLOCK_ADDR_REUSE_LOAD_AFTER_STORE;
        1: return MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD;
        2: return MEMBLOCK_ADDR_REUSE_STORE_AFTER_LOAD;
        default: return MEMBLOCK_ADDR_REUSE_STORE_AFTER_STORE;
    endcase
endfunction:select_addr_reuse_kind

function void memblock_dispatch_base_sequence::prune_recent_uid_q(ref memblock_uid_t uid_q[$],
                                                                  input memblock_uid_t cur_uid,
                                                                  input int unsigned addr_ref_window);
    while (uid_q.size() > 0) begin
        if ((cur_uid - uid_q[0]) > addr_ref_window) begin
            uid_q.pop_front();
        end else begin
            break;
        end
    end
endfunction:prune_recent_uid_q

function bit memblock_dispatch_base_sequence::random_pick_recent_uid(ref memblock_uid_t uid_q[$],
                                                                     output memblock_uid_t ref_uid,
                                                                     input bit delete_after_pick);
    int unsigned idx;

    ref_uid = '0;
    if (uid_q.size() == 0) begin
        return 1'b0;
    end
    idx = $urandom_range(uid_q.size() - 1, 0);
    ref_uid = uid_q[idx];
    // 中文注释：旧向量的有效元素可能配对失败，延迟到成功后消费；旧标量行为不变。
    if (delete_after_pick && (!seq_csr_common::vector_generation_enabled() ||
                              !is_vector_ls_main_tr(data.get_main_transaction(ref_uid)))) begin
        uid_q.delete(idx);
    end
    return 1'b1;
endfunction:random_pick_recent_uid

function void memblock_dispatch_base_sequence::set_transaction_ls_kind(input main_control_transaction tr,
                                                                       input bit make_load);
    bit [63:0] target_va;
    if (tr == null) begin
        `uvm_fatal(get_type_name(), "set_transaction_ls_kind got null transaction")
    end

    tr.update_vaddr();
    target_va = tr.vaddr;
    if (make_load) begin
        tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
    end else begin
        tr.op_class = MEMBLOCK_OP_CLASS_STORE;
    end
    apply_minimal_op_template(tr);
    normalize_guest_memory_address(tr, target_va);
endfunction:set_transaction_ls_kind

function void memblock_dispatch_base_sequence::ensure_reused_addr_span(input main_control_transaction tr,
                                                                        input main_control_transaction ref_tr,
                                                                        input string caller);
    bit [63:0] base;
    bit [63:0] upper;
    bit [63:0] access_end;
    bit [63:0] ref_end;
    bit [8:0] fitted_fuOpType;
    bit [63:0] range;
    int unsigned size_bytes;
    int unsigned ref_size_bytes;

    if (tr == null) begin
        `uvm_fatal(get_type_name(), $sformatf("%s got null transaction", caller))
    end
    if (seq_csr_common::get_boundary_profile_gen_en()) begin
        bit [63:0] boundary_base;
        bit [63:0] boundary_range;
        bit [63:0] boundary_upper;
        bit [63:0] boundary_end;
        bit [63:0] ref_boundary_end;
        bit [64:0] boundary_limit;
        bit [8:0] boundary_fitted_fuOpType;
        int unsigned boundary_size_bytes;
        int unsigned ref_boundary_size_bytes;

        boundary_base = seq_csr_common::get_main_vaddr_base();
        boundary_range = seq_csr_common::get_main_vaddr_range();
        boundary_limit = {1'b0, boundary_base} + {1'b0, boundary_range};
        if (boundary_range == 0 || boundary_limit[64]) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%s has invalid boundary MAIN_VADDR window base=0x%0h range=0x%0h",
                                 caller, boundary_base, boundary_range))
        end
        boundary_upper = boundary_limit[63:0] - 64'd1;
        tr.update_vaddr();
        boundary_size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
        if (boundary_size_bytes == 0) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%s uid=%0d cannot derive boundary reused access size op_class=%s fuOpType=0x%0h",
                                 caller, tr.uid, op_class_name(tr.op_class), tr.fuOpType))
        end
        boundary_end = tr.vaddr + boundary_size_bytes - 1;
        if (boundary_end >= tr.vaddr && tr.vaddr >= boundary_base &&
            boundary_end <= boundary_upper &&
            is_sv39_positive_canonical(tr.vaddr) &&
            is_sv39_positive_canonical(boundary_end)) begin
            return;
        end
        if (ref_tr == null) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%s uid=%0d boundary reused span is invalid without a reference",
                                 caller, tr.uid))
        end

        ref_tr.update_vaddr();
        ref_boundary_size_bytes = derive_size_bytes(ref_tr.op_class, ref_tr.fuOpType);
        if (ref_boundary_size_bytes == 0) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%s ref uid=%0d has invalid boundary access size",
                                 caller, ref_tr.uid))
        end
        ref_boundary_end = ref_tr.vaddr + ref_boundary_size_bytes - 1;
        if (ref_boundary_end < ref_tr.vaddr || ref_tr.vaddr < boundary_base ||
            ref_boundary_end > boundary_upper ||
            !is_sv39_positive_canonical(ref_tr.vaddr) ||
            !is_sv39_positive_canonical(ref_boundary_end)) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%s ref uid=%0d boundary span is invalid vaddr=0x%0h end=0x%0h",
                                 caller, ref_tr.uid, ref_tr.vaddr, ref_boundary_end))
        end

        // 中文注释：复制地址关系保留；仅把不兼容的当前访问收敛到 reference size。
        boundary_fitted_fuOpType = default_fuop_by_op_class_and_size(tr.op_class,
                                                                       ref_boundary_size_bytes);
        apply_op_class_template(tr, boundary_fitted_fuOpType);
        boundary_size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
        check_boundary_full_vaddr_span(tr, boundary_size_bytes, caller);
        `uvm_info(get_type_name(),
                  $sformatf("%s uid=%0d fitted boundary reused access to ref_size=%0d",
                            caller, tr.uid, ref_boundary_size_bytes),
                  UVM_HIGH)
        return;
    end

    base  = seq_csr_common::get_main_vaddr_base();
    range = seq_csr_common::get_main_vaddr_range();
    upper = base + range - 1;
    tr.update_vaddr();
    size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
    if (size_bytes == 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s uid=%0d cannot derive final access size op_class=%s fuOpType=0x%0h",
                             caller, tr.uid, op_class_name(tr.op_class), tr.fuOpType))
    end
    access_end = tr.vaddr + size_bytes - 1;
    if (tr.vaddr >= base && access_end >= tr.vaddr && access_end <= upper) begin
        return;
    end

    if (ref_tr == null) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s uid=%0d final address span is outside MAIN_VADDR and has no reference",
                             caller, tr.uid))
    end
    ref_tr.update_vaddr();
    ref_size_bytes = derive_size_bytes(ref_tr.op_class, ref_tr.fuOpType);
    if (ref_size_bytes == 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s ref uid=%0d has invalid access size", caller, ref_tr.uid))
    end
    ref_end = ref_tr.vaddr + ref_size_bytes - 1;
    if (ref_tr.vaddr < base || ref_end < ref_tr.vaddr || ref_end > upper) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s ref uid=%0d address span is outside MAIN_VADDR",
                             caller, ref_tr.uid))
    end

    // A copied reference address remains authoritative; only shrink an incompatible
    // randomly selected scalar access to a legal opcode with the reference size.
    fitted_fuOpType = default_fuop_by_op_class_and_size(tr.op_class, ref_size_bytes);
    apply_op_class_template(tr, fitted_fuOpType);
    tr.update_vaddr();
    size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
    access_end = tr.vaddr + size_bytes - 1;
    if (tr.vaddr < base || access_end < tr.vaddr || access_end > upper) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s uid=%0d could not fit reused address span vaddr=0x%0h size=%0d",
                             caller, tr.uid, tr.vaddr, size_bytes))
    end
    `uvm_info(get_type_name(),
              $sformatf("%s uid=%0d fitted reused access to ref_size=%0d", caller, tr.uid, ref_size_bytes),
              UVM_HIGH)
endfunction:ensure_reused_addr_span

function void memblock_dispatch_base_sequence::fixup_after_addr_reuse(input main_control_transaction tr,
                                                                      input main_control_transaction ref_tr,
                                                                      input bit copy_addr,
                                                                      input string caller);
    if (tr == null) begin
        `uvm_fatal(get_type_name(), $sformatf("%s got null transaction", caller))
    end
    if (copy_addr) begin
        if (ref_tr == null) begin
            `uvm_fatal(get_type_name(), $sformatf("%s got null reference transaction", caller))
        end
        tr.src_0 = ref_tr.src_0;
        tr.imm   = ref_tr.imm;
        ref_tr.update_vaddr();
        normalize_guest_memory_address(tr, ref_tr.vaddr);
    end
    tr.update_vaddr();
    if (copy_addr) begin
        ensure_reused_addr_span(tr, ref_tr, caller);
    end
    validate_main_table_entry(tr, caller);
endfunction:fixup_after_addr_reuse

function void memblock_dispatch_base_sequence::apply_addr_reuse_window(input main_control_transaction tr,
                                                                       input memblock_uid_t cur_uid,
                                                                       ref memblock_uid_t recent_load_uid_q[$],
                                                                       ref memblock_uid_t recent_store_uid_q[$]);
    memblock_addr_reuse_kind_e kind;
    memblock_op_class_e target_op_class;
    memblock_op_class_e fallback_op_class;
    memblock_uid_t ref_uid;
    main_control_transaction ref_tr;
    string caller_prefix;
    string reuse_caller;
    string fallback_caller;
    bit got_ref;
    bit delete_after_pick;
    bit keep_ref_size;

    if (seq_csr_common::vector_generation_enabled() &&
        try_mixed_addr_reuse(tr,cur_uid,recent_load_uid_q,recent_store_uid_q)) return;
    case (tr.op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD,
        MEMBLOCK_OP_CLASS_FP_LOAD,
        MEMBLOCK_OP_CLASS_STORE,
        MEMBLOCK_OP_CLASS_PREFETCH: begin
        end
        default: return;
    endcase

    if (rand_weighted2(seq_csr_common::get_addr_reuse_en_1_wt(),
                       seq_csr_common::get_addr_reuse_en_0_wt()) != 0) begin
        return;
    end

    kind = select_addr_reuse_kind();
    case (kind)
        MEMBLOCK_ADDR_REUSE_LOAD_AFTER_STORE: begin
            target_op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            fallback_op_class = MEMBLOCK_OP_CLASS_STORE;
            caller_prefix = "load_after_store";
            delete_after_pick = 1'b0;
            got_ref = random_pick_recent_uid(recent_store_uid_q, ref_uid, delete_after_pick);
        end
        MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD: begin
            target_op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            fallback_op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            caller_prefix = "load_after_load";
            delete_after_pick = 1'b1;
            got_ref = random_pick_recent_uid(recent_load_uid_q, ref_uid, delete_after_pick);
        end
        MEMBLOCK_ADDR_REUSE_STORE_AFTER_LOAD: begin
            target_op_class = MEMBLOCK_OP_CLASS_STORE;
            fallback_op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
            caller_prefix = "store_after_load";
            delete_after_pick = 1'b0;
            got_ref = random_pick_recent_uid(recent_load_uid_q, ref_uid, delete_after_pick);
        end
        MEMBLOCK_ADDR_REUSE_STORE_AFTER_STORE: begin
            target_op_class = MEMBLOCK_OP_CLASS_STORE;
            fallback_op_class = MEMBLOCK_OP_CLASS_STORE;
            caller_prefix = "store_after_store";
            delete_after_pick = 1'b1;
            got_ref = random_pick_recent_uid(recent_store_uid_q, ref_uid, delete_after_pick);
        end
        default: begin
            `uvm_fatal(get_type_name(), $sformatf("unsupported addr reuse kind=%0d", kind))
        end
    endcase

    if (!got_ref) begin
        int unsigned fallback_size_bytes;
        memblock_boundary_profile_e fallback_profile;

        fallback_caller = $sformatf("%s fallback uid=%0d", caller_prefix, cur_uid);
        tr.op_class = fallback_op_class;
        apply_minimal_op_template(tr);
        if (seq_csr_common::get_boundary_profile_gen_en()) begin
            fallback_size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
            if (fallback_size_bytes == 0) begin
                `uvm_fatal(get_type_name(),
                           $sformatf("%s cannot derive boundary fallback size op_class=%s fuOpType=0x%0h",
                                     fallback_caller, op_class_name(tr.op_class), tr.fuOpType))
            end
            fallback_profile = tr.boundary_profile;
            if (!boundary_profile_supported_for_fuop(tr.op_class,
                                                     tr.fuOpType,
                                                     fallback_profile,
                                                     fallback_size_bytes) ||
                (tr.op_class == MEMBLOCK_OP_CLASS_STORE &&
                 fallback_profile == MEMBLOCK_BOUNDARY_PROFILE_CROSS_8B_WITHIN_16B &&
                 !seq_csr_common::get_store_cross_8b_within_16b_en())) begin
                // 中文注释：无 reference fallback 会把初始 load 改成 store；此处必须复用
                // candidate cache 的 STORE x CROSS_8B gate，避免绕过 testcase 禁用约束。
                fallback_profile = MEMBLOCK_BOUNDARY_PROFILE_ALIGNED;
            end
            tr.boundary_profile = fallback_profile;
            tr.boundary_size_bytes = fallback_size_bytes;
            apply_boundary_addr_template(tr, fallback_profile, fallback_size_bytes);
            check_boundary_profile(tr, fallback_caller);
            validate_main_table_entry(tr, fallback_caller);
        end else begin
            // No address relationship exists without a reference; regenerate a legal
            // address after the fallback operation type has been selected.
            apply_legal_addr_template(tr);
            validate_main_table_entry(tr, fallback_caller);
        end
        return;
    end

    ref_tr = data.get_main_transaction(ref_uid);
    reuse_caller = $sformatf("%s uid=%0d ref_uid=%0d", caller_prefix, cur_uid, ref_uid);
    if (is_vector_ls_main_tr(ref_tr)) begin
        bit mixed_success;
        apply_mixed_addr_reuse(tr,ref_tr,kind,mixed_success);
        if (mixed_success && delete_after_pick) begin
            if (kind == MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD) begin
                foreach (recent_load_uid_q[i]) if (recent_load_uid_q[i] == ref_uid) begin
                    recent_load_uid_q.delete(i); break;
                end
            end else begin
                foreach (recent_store_uid_q[i]) if (recent_store_uid_q[i] == ref_uid) begin
                    recent_store_uid_q.delete(i); break;
                end
            end
        end
        return;
    end
    keep_ref_size = rand_weighted2(seq_csr_common::get_addr_reuse_keep_ref_size_en_1_wt(),
                                   seq_csr_common::get_addr_reuse_keep_ref_size_en_0_wt()) == 0;

    if (!keep_ref_size || ref_tr.op_class == MEMBLOCK_OP_CLASS_PREFETCH) begin
        tr.op_class = target_op_class;
        apply_minimal_op_template(tr);
        fixup_after_addr_reuse(tr, ref_tr, 1'b1, reuse_caller);
        return;
    end

    begin
        int unsigned ref_size;
        bit [8:0] target_fuOpType;

        ref_size = derive_size_bytes(ref_tr.op_class, ref_tr.fuOpType);
        if (ref_size == 0) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%s ref uid=%0d has invalid size op_class=%s fuOpType=0x%0h",
                                 reuse_caller, ref_uid, op_class_name(ref_tr.op_class), ref_tr.fuOpType))
        end
        target_fuOpType = choose_fuop_by_op_class_and_size(target_op_class, ref_size, reuse_caller);
        tr.op_class = target_op_class;
        apply_op_class_template(tr, target_fuOpType);
        fixup_after_addr_reuse(tr, ref_tr, 1'b1, reuse_caller);
    end
endfunction:apply_addr_reuse_window

function void memblock_dispatch_base_sequence::sync_boundary_profile_after_addr_reuse(input main_control_transaction tr,
                                                                                      input string caller);
    int unsigned size_bytes;
    memblock_boundary_profile_e actual_profile;

    if (tr == null) begin
        `uvm_fatal(get_type_name(), $sformatf("%s got null transaction", caller))
    end
    if (!seq_csr_common::get_boundary_profile_gen_en()) begin
        return;
    end

    size_bytes = derive_size_bytes(tr.op_class, tr.fuOpType);
    if (size_bytes == 0) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s uid=%0d cannot derive boundary size op_class=%s fuOpType=0x%0h",
                             caller, tr.uid, op_class_name(tr.op_class), tr.fuOpType))
    end

    tr.update_vaddr();
    check_boundary_full_vaddr_span(tr, size_bytes, caller);
    actual_profile = classify_boundary_profile(tr.vaddr, size_bytes);
    if (actual_profile == MEMBLOCK_BOUNDARY_PROFILE_UNKNOWN) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%s uid=%0d cannot classify final boundary profile vaddr=0x%0h size=%0d",
                             caller, tr.uid, tr.vaddr, size_bytes))
    end

    tr.boundary_size_bytes = size_bytes;
    tr.boundary_profile = actual_profile;
    validate_main_table_entry(tr, caller);
endfunction:sync_boundary_profile_after_addr_reuse

function void memblock_dispatch_base_sequence::push_recent_uid(input main_control_transaction tr,
                                                               input memblock_uid_t uid,
                                                               ref memblock_uid_t recent_load_uid_q[$],
                                                               ref memblock_uid_t recent_store_uid_q[$]);
    if (is_load_main_tr(tr) || tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD) begin
        recent_load_uid_q.push_back(uid);
    end else if (is_store_main_tr(tr) || tr.op_class == MEMBLOCK_OP_CLASS_V_STORE) begin
        recent_store_uid_q.push_back(uid);
    end
endfunction:push_recent_uid

function int unsigned memblock_dispatch_base_sequence::randomize_send_pri_value(input bit is_std);
    int unsigned sel;

    if (!seq_csr_common::get_send_pri_mode_en()) begin
        if (is_std) begin
            return seq_csr_common::get_send_pri_std_default();
        end
        return seq_csr_common::get_send_pri_default();
    end

    if (is_std) begin
        sel = rand_weighted3(seq_csr_common::get_send_pri_std_low_wt(),
                             seq_csr_common::get_send_pri_std_mid_wt(),
                             seq_csr_common::get_send_pri_std_high_wt());
    end else begin
        sel = rand_weighted3(seq_csr_common::get_send_pri_low_wt(),
                             seq_csr_common::get_send_pri_mid_wt(),
                             seq_csr_common::get_send_pri_high_wt());
    end

    case (sel)
        0: return $urandom_range(33, 0);
        1: return $urandom_range(66, 34);
        default: return $urandom_range(100, 67);
    endcase
endfunction:randomize_send_pri_value

function int unsigned memblock_dispatch_base_sequence::randomize_delay_value();
    int unsigned sel;

    sel = rand_weighted3(seq_csr_common::get_delay_0_wt(),
                         seq_csr_common::get_delay_1_20_wt(),
                         seq_csr_common::get_delay_21_50_wt());
    case (sel)
        0: return 0;
        1: return $urandom_range(20, 1);
        default: return $urandom_range(50, 21);
    endcase
endfunction:randomize_delay_value

function bit memblock_dispatch_base_sequence::rand_percent_hit(input int unsigned percent);
    if (percent == 0) begin
        return 1'b0;
    end
    if (percent >= 100) begin
        return 1'b1;
    end
    return $urandom_range(99, 0) < percent;
endfunction:rand_percent_hit

function int unsigned memblock_dispatch_base_sequence::rand_weighted2(input int unsigned w0,
                                                                      input int unsigned w1);
    int unsigned total;
    int unsigned pick;

    total = w0 + w1;
    if (total == 0) begin
        `uvm_fatal(get_type_name(), "rand_weighted2 got all zero weights")
    end
    pick = $urandom_range(total - 1, 0);
    if (pick < w0) begin
        return 0;
    end
    return 1;
endfunction:rand_weighted2

function int unsigned memblock_dispatch_base_sequence::rand_weighted3(input int unsigned w0,
                                                                      input int unsigned w1,
                                                                      input int unsigned w2);
    int unsigned total;
    int unsigned pick;

    total = w0 + w1 + w2;
    if (total == 0) begin
        `uvm_fatal(get_type_name(), "rand_weighted3 got all zero weights")
    end
    pick = $urandom_range(total - 1, 0);
    if (pick < w0) begin
        return 0;
    end
    if (pick < (w0 + w1)) begin
        return 1;
    end
    return 2;
endfunction:rand_weighted3

function int unsigned memblock_dispatch_base_sequence::rand_weighted4(input int unsigned w0,
                                                                      input int unsigned w1,
                                                                      input int unsigned w2,
                                                                      input int unsigned w3);
    int unsigned total;
    int unsigned pick;
    int unsigned acc;

    total = w0 + w1 + w2 + w3;
    if (total == 0) begin
        `uvm_fatal(get_type_name(), "rand_weighted4 got all zero weights")
    end
    pick = $urandom_range(total - 1, 0);
    acc = w0;
    if (pick < acc) begin
        return 0;
    end
    acc += w1;
    if (pick < acc) begin
        return 1;
    end
    acc += w2;
    if (pick < acc) begin
        return 2;
    end
    return 3;
endfunction:rand_weighted4

function int unsigned memblock_dispatch_base_sequence::rand_weighted5(input int unsigned w0,
                                                                      input int unsigned w1,
                                                                      input int unsigned w2,
                                                                      input int unsigned w3,
                                                                      input int unsigned w4);
    int unsigned total;
    int unsigned pick;
    int unsigned acc;

    total = w0 + w1 + w2 + w3 + w4;
    if (total == 0) begin
        `uvm_fatal(get_type_name(), "rand_weighted5 got all zero weights")
    end
    pick = $urandom_range(total - 1, 0);
    acc = w0;
    if (pick < acc) begin
        return 0;
    end
    acc += w1;
    if (pick < acc) begin
        return 1;
    end
    acc += w2;
    if (pick < acc) begin
        return 2;
    end
    acc += w3;
    if (pick < acc) begin
        return 3;
    end
    return 4;
endfunction:rand_weighted5

function int unsigned memblock_dispatch_base_sequence::rand_weighted6(input int unsigned w0,
                                                                      input int unsigned w1,
                                                                      input int unsigned w2,
                                                                      input int unsigned w3,
                                                                      input int unsigned w4,
                                                                      input int unsigned w5);
    int unsigned total;
    int unsigned pick;
    int unsigned acc;

    total = w0 + w1 + w2 + w3 + w4 + w5;
    if (total == 0) begin
        `uvm_fatal(get_type_name(), "rand_weighted6 got all zero weights")
    end
    pick = $urandom_range(total - 1, 0);
    acc = w0;
    if (pick < acc) begin
        return 0;
    end
    acc += w1;
    if (pick < acc) begin
        return 1;
    end
    acc += w2;
    if (pick < acc) begin
        return 2;
    end
    acc += w3;
    if (pick < acc) begin
        return 3;
    end
    acc += w4;
    if (pick < acc) begin
        return 4;
    end
    return 5;
endfunction:rand_weighted6

function bit memblock_dispatch_base_sequence::is_load_main_tr(input main_control_transaction tr);
    if (tr == null) begin
        return 1'b0;
    end
    return tr.op_class == MEMBLOCK_OP_CLASS_INT_LOAD ||
           tr.op_class == MEMBLOCK_OP_CLASS_FP_LOAD  ||
           tr.op_class == MEMBLOCK_OP_CLASS_PREFETCH;
endfunction:is_load_main_tr

function bit memblock_dispatch_base_sequence::is_store_main_tr(input main_control_transaction tr);
    if (tr == null) begin
        return 1'b0;
    end
    return tr.op_class == MEMBLOCK_OP_CLASS_STORE;
endfunction:is_store_main_tr

function bit memblock_dispatch_base_sequence::is_vector_ls_main_tr(input main_control_transaction tr);
    if (tr == null) begin
        return 1'b0;
    end
    return tr.fuType == MEMBLOCK_FUTYPE_VLDU    ||
           tr.fuType == MEMBLOCK_FUTYPE_VSTU    ||
           tr.fuType == MEMBLOCK_FUTYPE_VSEGLDU ||
           tr.fuType == MEMBLOCK_FUTYPE_VSEGSTU;
endfunction:is_vector_ls_main_tr

function bit memblock_dispatch_base_sequence::is_load_fuoptype(input bit [8:0] fuOpType);
    return lsq_ctrl_model::is_load_fuoptype(fuOpType);
endfunction:is_load_fuoptype

function bit memblock_dispatch_base_sequence::is_store_fuoptype(input bit [8:0] fuOpType);
    return lsq_ctrl_model::is_store_fuoptype(fuOpType);
endfunction:is_store_fuoptype

function bit memblock_dispatch_base_sequence::is_prefetch_fuoptype(input bit [8:0] fuOpType);
    return lsq_ctrl_model::is_prefetch_fuoptype(fuOpType);
endfunction:is_prefetch_fuoptype

function bit memblock_dispatch_base_sequence::is_amo_fuoptype(input bit [8:0] fuOpType);
    return lsq_ctrl_model::is_amo_fuoptype(fuOpType);
endfunction:is_amo_fuoptype

function memblock_op_behavior_t memblock_dispatch_base_sequence::derive_op_behavior(input main_control_transaction tr);
    return lsq_ctrl_model::derive_op_behavior(tr);
endfunction:derive_op_behavior

function void memblock_dispatch_base_sequence::init_status_for_main_table(input bit vector_status_only = 1'b0);
    if (data == null || data.main_trans_num == 0) begin
        `uvm_fatal(get_type_name(), "init_status_for_main_table called before main table build")
    end
    if (vector_status_only && data.main_table_ready)
        `uvm_fatal("VEC_STATIC_ONLY", "status-only initialization requires an unpublished main table")
    for (int unsigned uid = 0; uid < data.main_trans_num; uid++) begin
        status_transaction status;
        main_control_transaction tr;

        tr = data.get_main_transaction(uid);
        if (is_vector_ls_main_tr(tr)) begin
            // 向量仅建立自身运行期空壳，ROB/LSQ仍由真实admission激活；标量分支不变。
            status = data.init_vector_status_for_uid(uid);
        end else begin
            status = data.init_status_for_uid(uid);
        end
        if (is_control_op_class(tr.op_class)) begin
            // 中文注释：状态表在建表期保存静态控制种类和同一 ROB key；运行期状态仍保持
            // NONE，直到 control admission 建立 WAIT_OLDER_ROB_COMMIT 屏障。
            status.control_kind = control_kind_from_op_class(tr.op_class);
            status.control_state = MEMBLOCK_CONTROL_STATE_NONE;
        end
    end
endfunction:init_status_for_main_table

function void memblock_dispatch_base_sequence::validate_main_table_entry(input main_control_transaction tr,
                                                                         input string caller);
    memblock_op_behavior_t behavior;

    if (tr == null) begin
        `uvm_fatal(get_type_name(), $sformatf("%s got null transaction", caller))
    end
    if (is_control_op_class(tr.op_class)) begin
        validate_control_main_table_entry(tr, caller);
        return;
    end
    if (tr.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE}) begin
        if (tr.vec_table == null)
            `uvm_fatal("VEC_MAIN", $sformatf("%s missing vector table uid=%0d",caller,tr.uid))
        if (tr.robIdx_value >= MEMBLOCK_ROB_SIZE || tr.imm != 0 || tr.vaddr != tr.src_0 ||
            !tr.validate_main_transaction() ||
            tr.numLsElem != tr.vec_table.layout.data_uop_numLsElem ||
            tr.fuOpType != memblock_vector_static_builder::opcode(tr) ||
            tr.fuType != (tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD ? MEMBLOCK_FUTYPE_VLDU : MEMBLOCK_FUTYPE_VSTU) ||
            tr.lsq_flow != (tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD ? MEMBLOCK_LSQ_FLOW_LOAD : MEMBLOCK_LSQ_FLOW_STORE) ||
            !tr.vec_table.check_structure(tr.op_class == MEMBLOCK_OP_CLASS_V_LOAD,tr.uid) ||
            !tr.vec_table.check_base(tr.src_0,seq_csr_common::get_main_vaddr_base(),
                seq_csr_common::get_main_vaddr_base()+seq_csr_common::get_main_vaddr_range()-1))
            `uvm_fatal("VEC_MAIN", $sformatf("%s invalid vector static entry uid=%0d",caller,tr.uid))
        return;
    end
    if (!tr.validate_main_transaction()) begin
        `uvm_fatal(get_type_name(), $sformatf("%s got invalid derived fields uid=%0d", caller, tr.uid))
    end
    if (tr.robIdx_value >= MEMBLOCK_ROB_SIZE) begin
        `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d robIdx_value=%0d exceeds ROB size=%0d",
                                              caller, tr.uid, tr.robIdx_value, MEMBLOCK_ROB_SIZE))
    end
    if (is_vector_ls_main_tr(tr)) begin
        `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d vector LS is not supported in Task5", caller, tr.uid))
    end
    if (memblock_op_behavior_util::is_guest_memory(tr.fuType,tr.fuOpType) &&
        (tr.imm != 0 || tr.op_class == MEMBLOCK_OP_CLASS_FP_LOAD)) begin
        `uvm_fatal(get_type_name(), "Guest memory requires integer route and imm=0")
    end
    behavior = derive_op_behavior(tr);
    if (tr.numLsElem != behavior.num_ls_elem) begin
        `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d numLsElem=%0d expected=%0d",
                                              caller, tr.uid, tr.numLsElem, behavior.num_ls_elem))
    end

    case (tr.op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD,
        MEMBLOCK_OP_CLASS_FP_LOAD: begin
            if (tr.fuType != MEMBLOCK_FUTYPE_LDU ||
                tr.lsq_flow != MEMBLOCK_LSQ_FLOW_LOAD ||
                !is_load_fuoptype(tr.fuOpType)) begin
                `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d has illegal load template", caller, tr.uid))
            end
        end
        MEMBLOCK_OP_CLASS_STORE: begin
            if (tr.fuType != MEMBLOCK_FUTYPE_STU ||
                tr.lsq_flow != MEMBLOCK_LSQ_FLOW_STORE ||
                !is_store_fuoptype(tr.fuOpType)) begin
                `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d has illegal store template", caller, tr.uid))
            end
        end
        MEMBLOCK_OP_CLASS_CBO: begin
            if (tr.fuType != MEMBLOCK_FUTYPE_STU ||
                tr.lsq_flow != MEMBLOCK_LSQ_FLOW_CBO ||
                !lsq_ctrl_model::is_cbo_fuoptype(tr.fuOpType) ||
                behavior.kind != MEMBLOCK_OP_BEHAVIOR_CBO ||
                !behavior.is_cbo || behavior.is_atomic ||
                behavior.need_alloc != 2'b10 ||
                behavior.uses_lq || !behavior.uses_sq ||
                behavior.route_load || !behavior.route_sta || !behavior.route_std ||
                !behavior.commit_is_store ||
                behavior.num_ls_elem != memblock_num_ls_elem_t'(1)) begin
                `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d has illegal CBO template", caller, tr.uid))
            end
        end
        MEMBLOCK_OP_CLASS_PREFETCH: begin
            if (tr.fuType != MEMBLOCK_FUTYPE_LDU ||
                tr.lsq_flow != MEMBLOCK_LSQ_FLOW_LOAD ||
                !is_prefetch_fuoptype(tr.fuOpType)) begin
                `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d has illegal prefetch template", caller, tr.uid))
            end
        end
        MEMBLOCK_OP_CLASS_AMO: begin
            if (tr.fuType != MEMBLOCK_FUTYPE_MOU ||
                tr.lsq_flow != MEMBLOCK_LSQ_FLOW_ATOMIC ||
                !is_amo_fuoptype(tr.fuOpType)) begin
                `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d has illegal AMO template", caller, tr.uid))
            end
        end
        default: begin
            `uvm_fatal(get_type_name(), $sformatf("%s uid=%0d has unsupported op_class=%0d",
                                                  caller, tr.uid, tr.op_class))
        end
    endcase
endfunction:validate_main_table_entry

// 抽象职责：只校验控制主表条目的静态中性结构。它不推导普通访存 behavior，也不检查
// 地址、边界或 LSQ 语义，避免未来控制扩展意外触发普通 fuType/LSQ 约束。
function void memblock_dispatch_base_sequence::validate_control_main_table_entry(
    input main_control_transaction tr,
    input string caller
);
    if (tr == null || !is_control_op_class(tr.op_class)) begin
        `uvm_fatal(get_type_name(), $sformatf("%0s got invalid control transaction", caller))
    end
    if (!tr.validate_main_transaction()) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%0s control uid=%0d has inconsistent neutral address fields",
                             caller, tr.uid))
    end
    if (tr.robIdx_value >= MEMBLOCK_ROB_SIZE) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%0s control uid=%0d ROB value=%0d exceeds size=%0d",
                             caller, tr.uid, tr.robIdx_value, MEMBLOCK_ROB_SIZE))
    end
    if (tr.lsq_flow != MEMBLOCK_LSQ_FLOW_NONE || tr.numLsElem != 0 ||
        tr.lqIdx_flag || tr.lqIdx_value != '0 || tr.sqIdx_flag || tr.sqIdx_value != '0 ||
        tr.fuType != '0 || tr.fuOpType != '0 || tr.src_0 != '0 || tr.imm != '0 || tr.vaddr != '0 ||
        tr.boundary_profile != MEMBLOCK_BOUNDARY_PROFILE_UNKNOWN ||
        tr.boundary_size_bytes != 0 || tr.delay != 0 || tr.send_pri != 0 || tr.send_pri_std != 0 ||
        tr.tlbAF || tr.tlbPF || tr.tlbGPF || tr.PBMT != '0 || tr.pmaAF || tr.corrupt || tr.denied) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%0s control uid=%0d must not carry ordinary LSQ/address payload",
                             caller, tr.uid))
    end
endfunction:validate_control_main_table_entry

// 抽象职责：根据已经冻结的 topology 检查已完成主表是否允许控制分类；该 helper 不改变表、
// UID 或 ROB，只在 builder 返回边界 fail-fast，避免错误拓扑把控制项送入 legacy runtime。
function void memblock_dispatch_base_sequence::check_main_table_control_policy(
    input string caller
);
    memblock_sync_pkg::memblock_control_worker_topology_mode_e topology_mode;
    int unsigned control_count;

    if (data == null || !data.main_table_ready) begin
        `uvm_fatal(get_type_name(), $sformatf("%0s requires a completed main table", caller))
    end
    topology_mode = memblock_sync_pkg::get_control_worker_topology_mode();
    control_count = 0;
    for (int unsigned uid = 0; uid < data.main_trans_num; uid++) begin
        if (is_control_op_class(data.get_main_transaction(uid).op_class)) begin
            control_count++;
        end
    end
    case (topology_mode)
        memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_DISABLED,
        memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_MAIN_TABLE: begin
            if (control_count != 0) begin
                `uvm_fatal(get_type_name(),
                           $sformatf("%0s topology mode=%0d forbids control op_class count=%0d",
                                     caller, topology_mode, control_count))
            end
        end
        memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_AUTO_MAIN_TABLE: begin
            if (control_count == 0) begin
                `uvm_fatal(get_type_name(),
                           $sformatf("%0s AUTO topology built no control entries", caller))
            end
        end
        memblock_sync_pkg::MEMBLOCK_CONTROL_TOPOLOGY_MANUAL_CONTROL_TABLE: begin
            if (control_count == 0) begin
                `uvm_fatal(get_type_name(),
                           $sformatf("%0s MANUAL_CONTROL topology requires at least one control entry", caller))
            end
        end
        default: begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%0s got unsupported topology mode=%0d", caller, topology_mode))
        end
    endcase
endfunction:check_main_table_control_policy

// 抽象职责：验证 AUTO 的固定长度/位置/ROB 连续性约束。它在建表完成时只线性扫描一次，
// 不属于运行期 service，不会引入 per-cycle 全表遍历。
function void memblock_dispatch_base_sequence::check_control_auto_main_table_structure(
    input int unsigned normal_main_trans_num,
    input string caller
);
    memblock_rob_key_t expected_rob_key;

    if (data.main_trans_num != normal_main_trans_num + 1) begin
        `uvm_fatal(get_type_name(),
                   $sformatf("%0s AUTO main table length=%0d expected=%0d",
                             caller, data.main_trans_num, normal_main_trans_num + 1))
    end
    expected_rob_key = data.get_main_transaction(0).get_rob_key();
    for (int unsigned uid = 0; uid < data.main_trans_num; uid++) begin
        main_control_transaction tr;
        memblock_rob_key_t actual_rob_key;

        tr = data.get_main_transaction(uid);
        actual_rob_key = tr.get_rob_key();
        if (actual_rob_key.flag != expected_rob_key.flag ||
            actual_rob_key.value != expected_rob_key.value) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%0s uid=%0d ROB is not continuous expected=%0d:%0d actual=%0d:%0d",
                                 caller, uid, expected_rob_key.flag, expected_rob_key.value,
                                 tr.robIdx_flag, tr.robIdx_value))
        end
        if (uid < normal_main_trans_num) begin
            if (tr.op_class == MEMBLOCK_OP_CLASS_CHECK_STORE) begin
                `uvm_fatal(get_type_name(),
                           $sformatf("%0s check_store illegally reserved uid=%0d before last slot",
                                     caller, uid))
            end
        end else if (tr.op_class != MEMBLOCK_OP_CLASS_CHECK_STORE) begin
            `uvm_fatal(get_type_name(),
                       $sformatf("%0s final uid=%0d must be check_store op_class=%0d",
                                 caller, uid, tr.op_class))
        end
        expected_rob_key = rob_order_util::rob_advance(expected_rob_key, 1);
    end
endfunction:check_control_auto_main_table_structure

`include "memblock_vector_addr_reuse.svh"

`endif
