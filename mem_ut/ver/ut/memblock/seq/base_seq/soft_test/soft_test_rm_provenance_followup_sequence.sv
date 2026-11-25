//=========================================================
//File name    : soft_test_rm_provenance_followup_sequence.sv
//Module name  : soft_test_rm_provenance_followup_sequence
//Discribution : software-only RM UID-TLB and L2 D-error provenance checks
//=========================================================
`ifndef SOFT_TEST_RM_PROVENANCE_FOLLOWUP_SEQUENCE__SV
`define SOFT_TEST_RM_PROVENANCE_FOLLOWUP_SEQUENCE__SV

class memblock_uncache_owner_expected_fatal_catcher extends uvm_report_catcher;
    int unsigned caught_count;
    string expected_message_pattern;

    function new(
        string name = "memblock_uncache_owner_expected_fatal_catcher",
        string message_pattern = "*Uncache source*"
    );
        super.new(name);
        caught_count = 0;
        expected_message_pattern = message_pattern;
    endfunction:new

    virtual function action_e catch();
        if (get_severity() == UVM_FATAL &&
            uvm_pkg::uvm_is_match(expected_message_pattern, get_message())) begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction:catch
endclass:memblock_uncache_owner_expected_fatal_catcher

class memblock_rm_readonly_expected_error_catcher extends uvm_report_catcher;
    int unsigned caught_count;
    string expected_message_pattern;

    function new(
        string name = "memblock_rm_readonly_expected_error_catcher",
        string message_pattern = "*query miss*");
        super.new(name);
        caught_count = 0;
        expected_message_pattern = message_pattern;
    endfunction:new

    virtual function action_e catch();
        if (get_severity() == UVM_ERROR && get_id() == "RM_READONLY_API" &&
            uvm_pkg::uvm_is_match(expected_message_pattern, get_message())) begin
            caught_count++;
            return CAUGHT;
        end
        return THROW;
    endfunction:catch
endclass:memblock_rm_readonly_expected_error_catcher

class soft_test_rm_provenance_followup_sequence extends memblock_dispatch_base_sequence;

    `uvm_object_utils(soft_test_rm_provenance_followup_sequence)

    extern function new(string name = "soft_test_rm_provenance_followup_sequence");
    extern virtual task body();
    extern virtual function void expect_true(input bit condition,
                                             input string message);
    extern function bit reserve_l2_test_error(input bit [47:0] line_addr,
        input longint unsigned sample, input bit [9:0] source, input bit candidate_valid,
        input bit candidate_denied, input bit candidate_corrupt, output bit denied,
        output bit corrupt, output bit needs_candidate, output longint unsigned token);
    extern function void publish_l2_test_error(input bit [47:0] line_addr,
        input bit denied, input bit corrupt, input longint unsigned sample,
        input bit [9:0] source, input longint unsigned token);
    // 抽象职责：软件专项显式发布人工CSR，使用与monitor相同的公共入口，不给生产查询加fallback。
    function void publish_test_csr(mmu_csr_runtime_state csr);
        memblock_sync_pkg::dispatch_raw_csr_t raw;
        int unsigned seq;
        raw=memblock_sync_pkg::make_empty_raw_csr();raw.valid=1;
        raw.satp_mode=csr.satp_mode;
        raw.satp_asid=csr.satp_asid;
        raw.satp_ppn=csr.satp_ppn;
        raw.vsatp_mode=csr.vsatp_mode;
        raw.vsatp_asid=csr.vsatp_asid;
        raw.vsatp_ppn=csr.vsatp_ppn;
        raw.hgatp_mode=csr.hgatp_mode;
        raw.hgatp_vmid=csr.hgatp_vmid;
        raw.hgatp_ppn=csr.hgatp_ppn;
        raw.priv_virt=csr.priv_virt;
        raw.priv_spvp=csr.priv_spvp;
        raw.pmm_mseccfg=csr.pmm_mseccfg;
        raw.pmm_menvcfg=csr.pmm_menvcfg;
        raw.pmm_henvcfg=csr.pmm_henvcfg;
        raw.pmm_hstatus=csr.pmm_hstatus;
        raw.pmm_senvcfg=csr.pmm_senvcfg;
        raw.priv_imode=csr.priv_imode;
        raw.priv_dmode=csr.priv_dmode;
        raw.priv_mxr=csr.priv_mxr;
        raw.priv_sum=csr.priv_sum;
        raw.priv_vmxr=csr.priv_vmxr;
        raw.priv_vsum=csr.priv_vsum;
        raw.m_pbmt_en=csr.m_pbmt_en;
        raw.h_pbmt_en=csr.h_pbmt_en;
        raw.hd_misalign_ld_enable=csr.hd_misalign_ld_enable;
        raw.hd_misalign_st_enable=csr.hd_misalign_st_enable;
        raw.priv_debug=csr.priv_debug;
        memblock_sync_pkg::publish_runtime_csr_snapshot(raw,1);
        void'(memblock_sync_pkg::get_latest_runtime_csr_snapshot(raw,seq));
        data.apply_raw_csr_runtime(raw,seq);
    endfunction

    extern virtual task check_uid_tlb_payload_over_live_entry();
    extern virtual task check_l1_hit_issue_snapshot_lifecycle();
    extern virtual task check_l1_hit_overlap_resolution();
    extern virtual task check_l2tlb_waiting_uid_logical_fanout();
    extern virtual task check_l2_d_error_sample_boundaries();
    extern virtual task check_uncache_source_lifecycle();
    extern virtual task check_hs_mapping_fence_trigger_matrix();
    extern virtual task check_hs_mapping_fence_protocol();
    extern virtual task check_first_split_cache_error_provenance();

endclass:soft_test_rm_provenance_followup_sequence

function soft_test_rm_provenance_followup_sequence::new(
    string name = "soft_test_rm_provenance_followup_sequence");
    super.new(name);
endfunction:new

function void soft_test_rm_provenance_followup_sequence::expect_true(
    input bit condition,
    input string message);
    if (!condition) begin
        `uvm_fatal(get_type_name(), message)
    end
endfunction:expect_true

// 仅供软件定向测试构造真实接口相同的冻结上下文，不在公共框架提供 generation=0 兼容路径。
function bit soft_test_rm_provenance_followup_sequence::reserve_l2_test_error(
    input bit [47:0] line_addr, input longint unsigned sample, input bit [9:0] source,
    input bit candidate_valid, input bit candidate_denied, input bit candidate_corrupt,
    output bit denied, output bit corrupt, output bit needs_candidate, output longint unsigned token);
    mem_access_base_sequence::l2_d_error_line_record_t choice;
    mem_access_base_sequence::l2_d_error_state_e candidate;
    token = 0;
    candidate = candidate_denied ? mem_access_base_sequence::L2_D_ERROR_DENIED :
        (candidate_corrupt ? mem_access_base_sequence::L2_D_ERROR_CORRUPT : mem_access_base_sequence::L2_D_ERROR_NONE);
    if (!mem_access_base_sequence::lookup_l2_line_choice(line_addr, sample, source, 2,
            MEMBLOCK_REQ_CPU_LOAD, candidate_valid, candidate, needs_candidate, choice)) return 0;
    if (needs_candidate) return 1;
    denied = choice.state == mem_access_base_sequence::L2_D_ERROR_DENIED;
    corrupt = choice.state != mem_access_base_sequence::L2_D_ERROR_NONE;
    token = mem_access_base_sequence::begin_l2_response_history(line_addr, sample, source,
        0, 2, 6, MEMBLOCK_REQ_CPU_LOAD, 1, denied, corrupt, 0);
    return token != 0;
endfunction:reserve_l2_test_error

function void soft_test_rm_provenance_followup_sequence::publish_l2_test_error(
    input bit [47:0] line_addr, input bit denied, input bit corrupt,
    input longint unsigned sample, input bit [9:0] source, input longint unsigned token);
    bit actual_denied, actual_corrupt, needs_candidate;
    longint unsigned actual_token;
    actual_token = token;
    if (actual_token == 0) begin
        expect_true(reserve_l2_test_error(line_addr, sample-1, source, 1, denied, corrupt,
            actual_denied, actual_corrupt, needs_candidate, actual_token), "test response reservation failed");
    end
    mem_access_base_sequence::publish_l2_response_beat_history(actual_token, 0, sample);
    mem_access_base_sequence::publish_l2_response_beat_history(actual_token, 1, sample);
    mem_access_base_sequence::complete_l2_response_history(actual_token);
endfunction:publish_l2_test_error

task soft_test_rm_provenance_followup_sequence::body();
    seq_csr_common::init();
    data = common_data_transaction::get();
    expect_true(data != null, "common data owner is unavailable");
    check_uid_tlb_payload_over_live_entry();
    check_l1_hit_issue_snapshot_lifecycle();
    check_l1_hit_overlap_resolution();
    check_l2tlb_waiting_uid_logical_fanout();
    check_l2_d_error_sample_boundaries();
    check_uncache_source_lifecycle();
    check_hs_mapping_fence_trigger_matrix();
    check_hs_mapping_fence_protocol();
    check_first_split_cache_error_provenance();
    `uvm_info(get_type_name(),
              "RM provenance follow-up directed checks completed", UVM_LOW)
endtask:body

task soft_test_rm_provenance_followup_sequence::check_hs_mapping_fence_trigger_matrix();
    csr_ctrl_agent_agent_xaction old_level;
    csr_ctrl_agent_agent_xaction target;
    bit [3:0] modes[3] = '{4'd0, 4'd8, 4'd9};
    bit expected;
    int cases_checked;

    old_level = csr_ctrl_agent_agent_xaction::type_id::create("fence_trigger_old");
    target = csr_ctrl_agent_agent_xaction::type_id::create("fence_trigger_target");
    cases_checked = 0;
    foreach (modes[old_idx]) begin
        foreach (modes[new_idx]) begin
            old_level.io_ooo_to_mem_tlbCsr_satp_mode = modes[old_idx];
            old_level.io_ooo_to_mem_tlbCsr_satp_ppn = 44'h80000;
            target.copy(old_level);
            target.io_ooo_to_mem_tlbCsr_satp_mode = modes[new_idx];
            expected = old_idx != new_idx;
            expect_true(memblock_dynamic_csr_change_sequence::hs_mapping_fence_required(
                old_level, target) == expected, "mapping mode fence trigger mismatch");
            target.copy(old_level);
            target.io_ooo_to_mem_tlbCsr_satp_ppn++;
            expect_true(memblock_dynamic_csr_change_sequence::hs_mapping_fence_required(
                old_level, target) == (modes[old_idx] != 0), "root-only fence trigger mismatch");
            target.copy(old_level);
            target.io_ooo_to_mem_tlbCsr_satp_asid++;
            target.io_ooo_to_mem_tlbCsr_priv_mxr = !old_level.io_ooo_to_mem_tlbCsr_priv_mxr;
            expect_true(!memblock_dynamic_csr_change_sequence::hs_mapping_fence_required(
                old_level, target), "ASID/permission-only update triggered mapping fence");
            cases_checked += 3;
        end
    end
    `uvm_info("CSR_MAPPING_FENCE_TRIGGER", $sformatf("cases=%0d PASS", cases_checked), UVM_LOW)
endtask:check_hs_mapping_fence_trigger_matrix

// 中文注释：仅为本Bug的软件协议定向；手工推进sample不代表真实接口验证。
// 真实driver/monitor的C0/C4另由CSR random原规模专项确认。
task soft_test_rm_provenance_followup_sequence::check_hs_mapping_fence_protocol();
    common_data_transaction local_data;
    status_transaction status;
    memblock_control_owner_t owner;
    memblock_control_owner_t wrong_owner;
    memblock_sfence_payload_t payload;
    memblock_sfence_payload_t wrong_payload;
    memblock_control_sfence_observation_t observation;
    memblock_csr_control_action_t csr_action;
    memblock_uncache_owner_expected_fatal_catcher catcher;
    mmu_csr_runtime_state csr;
    memblock_tlb_lookup_key_t key;
    memblock_tlb_lookup_key_t completed_only_key;
    memblock_tlb_entry entry;
    memblock_tlb_entry completed_only_entry;
    longint unsigned reset_epoch;
    longint unsigned saved_event;
    longint unsigned event_seq;
    bit saved_special;

    local_data = new("csr_mapping_protocol_local_data");
    local_data.main_trans_num = 2;
    local_data.main_table_by_uid = new[2];
    local_data.status_by_uid = new[2];
    status = local_data.init_status_for_uid(0);
    status.control_kind = MEMBLOCK_CONTROL_KIND_CSR;
    status.control_state = MEMBLOCK_CONTROL_STATE_CSR_CONFIG_PENDING;
    status.control_action_enqueued = 1'b1;
    owner = '{valid:1'b1, uid:0, dynamic_epoch:0,
              action_generation:1, kind:MEMBLOCK_CONTROL_KIND_CSR};
    status.control_owner = owner;
    local_data.active_control_barrier_valid = 1'b1;
    local_data.active_control_barrier_uid = 0;
    reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
    saved_event = memblock_sync_pkg::last_allocated_l2tlb_event_seq;
    event_seq = saved_event + 1;
    saved_special = memblock_sync_pkg::csr_special_sequence_active;
    memblock_sync_pkg::csr_special_sequence_active = 1'b1;
    payload = '{default:'0};
    payload.valid = 1'b1;
    payload.ignore_addr = 1'b1;
    payload.ignore_id = 1'b1;
    payload.flushPipe = 1'b1;
    payload.target_stage = MEMBLOCK_SFENCE_TARGET_HS_S1;
    wrong_owner = owner;
    wrong_owner.action_generation++;
    catcher = new("mapping_wrong_owner", "*arm owner/state/payload mismatch*");
    uvm_report_cb::add(null, catcher);
    expect_true(!local_data.arm_csr_mapping_fence(wrong_owner, payload),
                "wrong owner armed CSR mapping fence");
    uvm_report_cb::delete(null, catcher);
    expect_true(catcher.caught_count == 1 && !status.control_sfence_c0_armed &&
                !status.control_expected_sfence_valid, "failed arm mutated reservation");
    expect_true(local_data.arm_csr_mapping_fence(owner, payload), "valid CSR arm failed");
    expect_true(local_data.control_barrier_blocks_admission(1), "young admission escaped CSR barrier");

    csr_action = '{default:'0};
    csr_action.owner = owner;
    csr_action.completion_profile = MEMBLOCK_CONTROL_COMPLETION_RUNTIME_CSR_SNAPSHOT;
    csr_action.expected_runtime_csr_valid = 1'b1;
    catcher = new("mapping_early_sendover", "*sendover precedes mapping fence completion*");
    uvm_report_cb::add(null, catcher);
    local_data.mark_csr_control_sendover(csr_action);
    uvm_report_cb::delete(null, catcher);
    expect_true(catcher.caught_count == 1 && status.control_action_enqueued &&
                status.control_state == MEMBLOCK_CONTROL_STATE_CSR_CONFIG_PENDING,
                "early sendover changed CSR state");
    local_data.record_control_sfence_c0_observation(payload, reset_epoch, saved_event, 100);
    expect_true(!local_data.control_sfence_c0_observation.valid, "stale event accepted as C0");
    local_data.record_control_sfence_c0_observation(payload, reset_epoch+1, event_seq, 100);
    expect_true(!local_data.control_sfence_c0_observation.valid, "wrong reset accepted as C0");
    wrong_payload = payload;
    wrong_payload.ignore_id = 1'b0;
    local_data.record_control_sfence_c0_observation(wrong_payload, reset_epoch, event_seq, 100);
    expect_true(!local_data.control_sfence_c0_observation.valid, "wrong payload accepted as C0");

    csr = mmu_csr_runtime_state::type_id::create("csr_mapping_global_csr");
    csr.reset();
    csr.satp_mode = 4'd8;
    csr.satp_asid = 16'h123;
    key = csr.make_lookup_key(52'h87a51, 2'd0);
    entry = local_data.build_tlb_entry_for_key_with_csr(key, csr);
    entry.s1_pte_g = 1'b1;
    local_data.publish_live_tlb_entry(key, entry, csr);
    local_data.record_completed_tlb_response(entry, 0, 99);
    completed_only_key = csr.make_lookup_key(52'h89b71, 2'd0);
    completed_only_entry = local_data.build_tlb_entry_for_key_with_csr(completed_only_key, csr);
    completed_only_entry.s1_pte_g = 1'b1;
    local_data.record_completed_tlb_response(completed_only_entry, 1, 99);
    expect_true(local_data.tlb_entry_by_key.exists(key) && entry.range_index_keys.size() != 0 &&
                entry.parent_occupancy_keys.size() != 0 &&
                local_data.completed_tlb_entry_by_key.exists(key) &&
                local_data.completed_tlb_entry_by_key.exists(completed_only_key),
                "mapping test failed to install indexed live/completed fixtures");
    memblock_sync_pkg::last_allocated_l2tlb_event_seq = event_seq;
    payload.sample_seq = 100;
    payload.reset_epoch = reset_epoch;
    payload.lifecycle_event_seq = event_seq;
    expect_true(local_data.schedule_sfence_invalidate(payload, 100, reset_epoch, event_seq),
                "mapping C0 scheduling failed");
    expect_true(local_data.get_control_sfence_c0_observation(owner, observation),
                "CSR pending did not record C0");
    expect_true(local_data.apply_due_sfence_invalidate(103, reset_epoch) == 0 &&
                local_data.tlb_entry_by_key.exists(key) &&
                local_data.completed_tlb_entry_by_key.exists(key) &&
                local_data.completed_tlb_entry_by_key.exists(completed_only_key) &&
                !local_data.finish_csr_mapping_fence(owner, event_seq, reset_epoch, observation),
                "mapping fence finished or deleted global entry before C4");
    expect_true(local_data.apply_due_sfence_invalidate(104, reset_epoch) == 1 &&
                !local_data.tlb_entry_by_key.exists(key) &&
                !local_data.completed_tlb_entry_by_key.exists(key) &&
                !local_data.completed_tlb_entry_by_key.exists(completed_only_key) &&
                local_data.tlb_anchor_keys_by_range_key.num() == 0 &&
                local_data.tlb_parent_owner_set.num() == 0 &&
                local_data.tlb_parent_occupancy_count.num() == 0 &&
                local_data.completed_tlb_anchor_keys_by_range_key.num() == 0 &&
                local_data.completed_tlb_response_token_by_key.num() == 0 &&
                local_data.completed_tlb_response_sample_by_key.num() == 0,
                "C4 failed to remove global live/completed entry");
    expect_true(!local_data.finish_csr_mapping_fence(wrong_owner, event_seq, reset_epoch, observation) &&
                !local_data.finish_csr_mapping_fence(owner, event_seq+1, reset_epoch, observation) &&
                !local_data.finish_csr_mapping_fence(owner, event_seq, reset_epoch+1, observation) &&
                local_data.control_sfence_effective_observation.valid,
                "wrong owner/event/reset consumed C4 observation");
    expect_true(local_data.finish_csr_mapping_fence(owner, event_seq, reset_epoch, observation) &&
                observation.due_sample_seq == 104 && !status.control_sfence_c0_armed &&
                !status.control_expected_sfence_valid &&
                status.control_expected_sfence == memblock_sfence_payload_t'{default:'0} &&
                status.control_sfence_pre_drive_event_seq == 0 &&
                status.control_sfence_c0_event_seq == 0 &&
                status.control_l2tlb_reset_epoch_at_arm == 0 &&
                !local_data.control_sfence_c0_observation.valid &&
                !local_data.control_sfence_effective_observation.valid &&
                status.control_owner == owner && status.control_kind == MEMBLOCK_CONTROL_KIND_CSR &&
                status.control_audit_creation_count == 0 &&
                status.control_audit_owner_bind_count == 0 &&
                status.control_audit_csr_enqueue_count == 0 &&
                status.control_audit_csr_start_count == 0 &&
                status.control_audit_csr_completion_count == 0 &&
                status.control_audit_sfence_enqueue_count == 0 &&
                status.control_audit_sfence_start_count == 0 &&
                status.control_audit_sfence_completion_count == 0 &&
                status.control_audit_l2_assert_enqueue_count == 0 &&
                status.control_audit_l2_assert_start_count == 0 &&
                status.control_audit_l2_assert_completion_count == 0 &&
                status.control_audit_l2_release_enqueue_count == 0 &&
                status.control_audit_l2_release_start_count == 0 &&
                status.control_audit_l2_release_completion_count == 0 &&
                status.control_audit_terminal_count == 0 &&
                status.control_audit_barrier_release_count == 0,
                "C4 completion did not consume/disarm under original CSR owner");
    expect_true(!local_data.finish_csr_mapping_fence(owner, event_seq, reset_epoch, observation),
                "mapping C4 consumed twice");
    local_data.mark_csr_control_sendover(csr_action);
    expect_true(status.control_state == MEMBLOCK_CONTROL_STATE_CSR_SENDOVER &&
                !status.control_action_enqueued && local_data.control_barrier_blocks_admission(1),
                "post-C4 sendover failed or prematurely released young admission");
    memblock_sync_pkg::last_allocated_l2tlb_event_seq = saved_event;
    memblock_sync_pkg::csr_special_sequence_active = saved_special;
    `uvm_info("CSR_MAPPING_FENCE_PROTOCOL", "global/C0/C4/owner/event/reset/sendover/admission PASS", UVM_LOW)
endtask:check_hs_mapping_fence_protocol

task soft_test_rm_provenance_followup_sequence::check_uid_tlb_payload_over_live_entry();
    localparam memblock_uid_t TEST_UID = 7;
    localparam bit [51:0] TEST_VPN = 52'h0000_0000_8cd69;
    mmu_csr_runtime_state csr;
    memblock_uid_tlb_record record;
    memblock_tlb_entry uid_entry;
    memblock_tlb_entry overwritten_live_entry;
    memblock_rm_readonly_api::tlb_request_context_view_t context_view;
    memblock_rm_readonly_api::tlb_request_context_view_t page_context;
    memblock_rm_readonly_api::tlb_entry_view_t entry_view;
    memblock_rm_readonly_api::tlb_entry_view_t live_view;

    csr = mmu_csr_runtime_state::type_id::create("rm_provenance_csr");
    csr.reset();
    csr.satp_mode = 4'd8;
    csr.satp_asid = 16'h31;
    csr.update_seq = 9;
    record = memblock_uid_tlb_record::type_id::create("rm_provenance_uid_record");
    record.init_context(TEST_UID, TEST_VPN, 2'd0, 1'b0, csr, 10);

    uid_entry = data.build_tlb_entry_for_key_with_csr(record.lookup_key, csr);
    uid_entry.fault_effective_s1_pf = 1'b0;
    uid_entry.fault_effective_s1_af = 1'b0;
    uid_entry.fault_effective_s2_gpf = 1'b0;
    uid_entry.fault_effective_s2_gaf = 1'b0;
    uid_entry.fault_stage_selected =
        memblock_tlb_entry::MEMBLOCK_TLB_FAULT_STAGE_NONE;
    record.copy_entry_fields(uid_entry);
    record.request_derived_valid = 1'b1;
    record.request_s1_resolved_ppn = 44'h12345;
    record.request_gvpn = TEST_VPN;
    record.mark_completed();

    overwritten_live_entry = data.build_tlb_entry_for_key_with_csr(
        record.lookup_key, csr);
    overwritten_live_entry.fault_effective_s1_pf = 1'b0;
    overwritten_live_entry.fault_effective_s1_af = 1'b0;
    overwritten_live_entry.fault_effective_s2_gpf = 1'b0;
    overwritten_live_entry.fault_effective_s2_gaf = 1'b0;
    overwritten_live_entry.fault_effective_s1_pf = 1'b1;
    overwritten_live_entry.fault_stage_selected =
        memblock_tlb_entry::MEMBLOCK_TLB_FAULT_STAGE_S1;

    data.uid_tlb_record_by_uid[TEST_UID] = record;
    data.publish_live_tlb_entry(record.lookup_key, overwritten_live_entry, csr);
    expect_true(memblock_rm_readonly_api::get().read_tlb_entry_for_rm(
                    record.lookup_key, live_view) &&
                live_view.fault_effective_s1_pf,
                "directed setup did not overwrite live canonical entry with PF");
    publish_test_csr(csr);
    expect_true(memblock_rm_readonly_api::get().read_shared_mmu_context_for_rm(0,context_view) &&
                memblock_rm_readonly_api::get().resolve_shared_tlb_entry_for_rm(
                    TEST_VPN, context_view, entry_view,page_context),
                "UID completed TLB payload resolver failed");
    expect_true(entry_view.entry_generation == overwritten_live_entry.entry_generation &&
                entry_view.fault_effective_s1_pf,
                "public resolver incorrectly used the unrelated UID payload");

    data.uid_tlb_record_by_uid.delete(TEST_UID);
    data.delete_live_tlb_entry_by_anchor_key(
        record.lookup_key, "RM completed payload directed cleanup");
endtask:check_uid_tlb_payload_over_live_entry

task soft_test_rm_provenance_followup_sequence::check_l1_hit_issue_snapshot_lifecycle();
    localparam memblock_uid_t TEST_UID = 8;
    localparam bit [51:0] TEST_VPN = 52'h0000_0000_8d34a;
    // The production L2TLB token allocator starts at zero.  Exercise token 0
    // through cache publication, provenance capture, current-live RM query,
    // and invalidation.  The issue snapshot is diagnostic only.
    localparam longint unsigned TEST_TOKEN = 0;
    localparam longint unsigned TEST_SAMPLE = 64'h29;
    mmu_csr_runtime_state csr;
    memblock_tlb_lookup_key_t key;
    memblock_uid_tlb_record record;
    memblock_tlb_entry completed_entry;
    memblock_tlb_entry overwritten_live_entry;
    memblock_rm_readonly_api::tlb_request_context_view_t context_view;
    memblock_rm_readonly_api::tlb_request_context_view_t page_context;
    memblock_rm_readonly_api::tlb_entry_view_t entry_view;
    longint unsigned completed_generation;

    csr = mmu_csr_runtime_state::type_id::create("rm_l1_hit_csr");
    csr.reset();
    csr.satp_mode = 4'd8;
    csr.satp_asid = 16'h52;
    csr.update_seq = 17;
    key = csr.make_lookup_key(TEST_VPN, 2'd0);
    completed_entry = data.build_tlb_entry_for_key_with_csr(key, csr);
    completed_generation = completed_entry.entry_generation;
    data.record_completed_tlb_response(completed_entry, TEST_TOKEN, TEST_SAMPLE);

    record = memblock_uid_tlb_record::type_id::create("rm_l1_hit_uid_record");
    record.init_context(TEST_UID, TEST_VPN, 2'd0, 1'b0, csr, TEST_SAMPLE + 1);
    data.uid_tlb_record_by_uid[TEST_UID] = record;
    expect_true(data.capture_uid_issue_hit_snapshot(record),
                "completed response cache did not produce an issue-hit snapshot");
    expect_true(record.is_waiting() && !record.pte_valid &&
                record.issue_hit_snapshot_valid &&
                record.uid_tlb_first_request_fire_sample_seq == 0 &&
                record.issue_hit_response_token == TEST_TOKEN &&
                record.issue_hit_response_sample_seq == TEST_SAMPLE,
                "issue-hit snapshot provenance/state is invalid");

    overwritten_live_entry = data.build_tlb_entry_for_key_with_csr(key, csr);
    data.publish_live_tlb_entry(key, overwritten_live_entry, csr);
    publish_test_csr(csr);
    expect_true(memblock_rm_readonly_api::get().read_shared_mmu_context_for_rm(0,context_view) &&
                memblock_rm_readonly_api::get().resolve_shared_tlb_entry_for_rm(
                    TEST_VPN, context_view, entry_view,page_context) &&
                entry_view.entry_generation == overwritten_live_entry.entry_generation &&
                entry_view.entry_generation != completed_generation,
                "RM did not use the current live entry while issue provenance was present");

    data.delete_live_tlb_entry_by_anchor_key(
        key, "RM issue-hit non-freeze query miss");
    begin
        memblock_rm_readonly_expected_error_catcher catcher;

        catcher = new("rm_issue_snapshot_no_fallback_catcher",
                      "*tlb_entry_exact_or_range query miss*");
        uvm_report_cb::add(null, catcher);
        expect_true(!memblock_rm_readonly_api::get().resolve_shared_tlb_entry_for_rm(
                        TEST_VPN, context_view, entry_view,page_context),
                    "RM unexpectedly resolved deleted live entry from issue snapshot");
        uvm_report_cb::delete(null, catcher);
        expect_true(catcher.caught_count == 0,
                    "public readonly miss unexpectedly reported an error");
    end

    // Deleting the canonical live entry also retires the same-key completed
    // cache entry.  Republish the sampled response before checking reissue
    // capture; this keeps the lifecycle assertion independent of table cleanup.
    data.record_completed_tlb_response(completed_entry, TEST_TOKEN, TEST_SAMPLE);
    record.mark_request_fire(TEST_SAMPLE + 2);
    expect_true(!record.issue_hit_snapshot_valid &&
                record.uid_tlb_first_request_fire_sample_seq == TEST_SAMPLE + 2,
                "request fire did not invalidate issue-hit fallback");

    record.init_context(TEST_UID, TEST_VPN, 2'd0, 1'b0, csr, TEST_SAMPLE + 3);
    expect_true(data.capture_uid_issue_hit_snapshot(record),
                "reissue did not capture a fresh issue-hit snapshot");
    record.mark_canceled();
    expect_true(!record.issue_hit_snapshot_valid &&
                record.uid_tlb_wait_state ==
                    memblock_uid_tlb_record::MEMBLOCK_UID_TLB_CANCELED,
                "cancel did not invalidate issue-hit fallback");

    data.delete_completed_tlb_entry_by_anchor_key(key, "directed lifecycle cleanup");
    expect_true(!data.completed_tlb_entry_by_key.exists(key),
                "completed-response cache delete left the anchor visible");
    data.uid_tlb_record_by_uid.delete(TEST_UID);
endtask:check_l1_hit_issue_snapshot_lifecycle

task soft_test_rm_provenance_followup_sequence::check_l1_hit_overlap_resolution();
    localparam memblock_uid_t TEST_UID = 9;
    localparam bit [51:0] TEST_VPN = 52'h0000_0000_8cd69;
    localparam longint unsigned SUPER_TOKEN = 5;
    localparam longint unsigned SUPER_SAMPLE = 102;
    localparam longint unsigned EXACT_TOKEN = 0;
    localparam longint unsigned EXACT_SAMPLE = 108;
    localparam longint unsigned ISSUE_SAMPLE = 120;
    mmu_csr_runtime_state csr;
    memblock_tlb_lookup_key_t exact_key;
    memblock_tlb_lookup_key_t super_key;
    memblock_uid_tlb_record record;
    memblock_tlb_entry exact_pf_entry;
    memblock_tlb_entry super_normal_entry;
    memblock_tlb_entry current_live_entry;
    memblock_rm_readonly_api::tlb_request_context_view_t context_view;
    memblock_rm_readonly_api::tlb_request_context_view_t page_context;
    memblock_rm_readonly_api::tlb_entry_view_t entry_view;
    memblock_rm_readonly_expected_error_catcher catcher;

    csr = mmu_csr_runtime_state::type_id::create("rm_overlap_csr");
    csr.reset();
    csr.satp_mode = 4'd8;
    csr.satp_asid = 16'h0;
    csr.update_seq = 23;
    exact_key = csr.make_lookup_key(TEST_VPN, 2'd0);
    super_key = csr.make_lookup_key({TEST_VPN[51:9], 9'b0}, 2'd0);

    super_normal_entry = data.build_tlb_entry_for_key_with_csr(super_key, csr);
    super_normal_entry.s1_level = 2'd1;
    super_normal_entry.s1_pte_n = 1'b0;
    super_normal_entry.fault_raw_s1_pf = 1'b0;
    super_normal_entry.fault_raw_s1_af = 1'b0;
    super_normal_entry.fault_effective_s1_pf = 1'b0;
    super_normal_entry.fault_effective_s1_af = 1'b0;
    super_normal_entry.fault_stage_selected =
        memblock_tlb_entry::MEMBLOCK_TLB_FAULT_STAGE_NONE;
    super_normal_entry.s1_pte_v = 1'b1;
    super_normal_entry.s1_pte_r = 1'b1;
    super_normal_entry.s1_pte_a = 1'b1;
    foreach (super_normal_entry.s1_valididx[idx]) begin
        super_normal_entry.s1_valididx[idx] = 1'b1;
        super_normal_entry.s1_ppn_low[idx] =
            super_normal_entry.s1_ppn_low[super_normal_entry.s1_addr_low];
    end
    super_normal_entry.validate_s1_sector_payload_consistency(
        "RM_OVERLAP_SUPER_SETUP");
    data.record_completed_tlb_response(
        super_normal_entry, SUPER_TOKEN, SUPER_SAMPLE);

    exact_pf_entry = data.build_tlb_entry_for_key_with_csr(exact_key, csr);
    exact_pf_entry.fault_effective_s1_pf = 1'b0;
    exact_pf_entry.fault_effective_s1_af = 1'b0;
    exact_pf_entry.fault_effective_s2_gpf = 1'b0;
    exact_pf_entry.fault_effective_s2_gaf = 1'b0;
    exact_pf_entry.fault_effective_s1_pf = 1'b1;
    exact_pf_entry.fault_stage_selected =
        memblock_tlb_entry::MEMBLOCK_TLB_FAULT_STAGE_S1;
    data.record_completed_tlb_response(
        exact_pf_entry, EXACT_TOKEN, EXACT_SAMPLE);

    record = memblock_uid_tlb_record::type_id::create("rm_overlap_uid_record");
    record.init_context(TEST_UID, TEST_VPN, 2'd0, 1'b0, csr, ISSUE_SAMPLE);
    data.uid_tlb_record_by_uid[TEST_UID] = record;
    expect_true(data.capture_uid_issue_hit_snapshot(record) &&
                record.issue_hit_payload.entry_generation ==
                    exact_pf_entry.entry_generation &&
                record.issue_hit_response_token == EXACT_TOKEN &&
                record.issue_hit_response_sample_seq == EXACT_SAMPLE &&
                record.issue_hit_payload.has_effective_fault(),
                "capture did not preserve the latest issue-visible exact PF");
    current_live_entry = data.build_tlb_entry_for_key_with_csr(exact_key, csr);
    current_live_entry.fault_effective_s1_pf = 1'b0;
    current_live_entry.fault_stage_selected =
        memblock_tlb_entry::MEMBLOCK_TLB_FAULT_STAGE_NONE;
    data.publish_live_tlb_entry(exact_key, current_live_entry, csr);
    publish_test_csr(csr);
    expect_true(memblock_rm_readonly_api::get().read_shared_mmu_context_for_rm(0,context_view) &&
                memblock_rm_readonly_api::get().resolve_shared_tlb_entry_for_rm(
                    TEST_VPN, context_view, entry_view,page_context),
                "RM current-live resolver failed with issue provenance present");
    expect_true(entry_view.entry_generation == current_live_entry.entry_generation &&
                entry_view.entry_generation != exact_pf_entry.entry_generation &&
                !entry_view.fault_effective_s1_pf &&
                !page_context.range_hit &&
                page_context.request_translation_valid,
                "RM used frozen exact PF instead of the current live entry");

    data.delete_live_tlb_entry_by_anchor_key(
        exact_key, "RM overlap non-freeze query miss");
    catcher = new("rm_overlap_snapshot_no_fallback_catcher",
                  "*tlb_entry_exact_or_range query miss*");
    uvm_report_cb::add(null, catcher);
    expect_true(!memblock_rm_readonly_api::get().resolve_shared_tlb_entry_for_rm(
                    TEST_VPN, context_view, entry_view,page_context),
                "RM overlap resolver fell back to issue snapshot after live deletion");
    uvm_report_cb::delete(null, catcher);
    expect_true(catcher.caught_count == 0,
                "public overlap readonly miss unexpectedly reported an error");

    data.delete_completed_tlb_entry_by_anchor_key(
        exact_key, "RM overlap directed cleanup");
    data.delete_completed_tlb_entry_by_anchor_key(
        super_key, "RM overlap directed cleanup");
    data.uid_tlb_record_by_uid.delete(TEST_UID);
endtask:check_l1_hit_overlap_resolution

task soft_test_rm_provenance_followup_sequence::check_l2tlb_waiting_uid_logical_fanout();
    localparam int unsigned TEST_UID_BASE = 0;
    localparam int unsigned TEST_UID_COUNT = MEMBLOCK_DUT_L2TLB_DFILTER_SIZE + 1;
    localparam int unsigned TEST_CANCEL_COUNT = 2;
    localparam bit [51:0] TEST_VPN = 52'h0000_0000_91a2b;
    localparam longint unsigned TEST_SAMPLE = 64'h180;
    mmu_csr_runtime_state csr;
    common_data_transaction::memblock_uid_tlb_wait_shape_key_t shape_key;
    memblock_uid_tlb_record record;
    memblock_tlb_entry entry;
    main_control_transaction saved_main_table_by_uid[];
    status_transaction saved_status_by_uid[];
    int unsigned saved_main_trans_num;
    int unsigned match_count;

    expect_true(TEST_UID_COUNT < MEMBLOCK_ROB_SIZE,
                "logical fanout directed test must remain below the ROB bound");
    saved_main_trans_num = data.main_trans_num;
    saved_main_table_by_uid = data.main_table_by_uid;
    saved_status_by_uid = data.status_by_uid;
    data.main_trans_num = TEST_UID_BASE + TEST_UID_COUNT;
    data.main_table_by_uid = new[data.main_trans_num];
    data.status_by_uid = new[data.main_trans_num];

    csr = mmu_csr_runtime_state::type_id::create("rm_l2tlb_fanout_csr");
    csr.reset();
    csr.satp_mode = 4'd8;
    csr.satp_asid = 16'h6a;
    csr.update_seq = 31;
    shape_key = data.make_uid_tlb_wait_shape_key(TEST_VPN, 2'd0);

    for (int unsigned offset = 0; offset < TEST_UID_COUNT; offset++) begin
        memblock_uid_t uid;

        uid = TEST_UID_BASE + offset;
        data.init_status_for_uid(uid);
        record = memblock_uid_tlb_record::type_id::create(
            $sformatf("rm_l2tlb_fanout_uid_%0d", uid));
        record.init_context(uid, TEST_VPN, 2'd0, 1'b0, csr,
                            TEST_SAMPLE + offset);
        data.uid_tlb_record_by_uid[uid] = record;
        data.add_waiting_uid_to_index(uid, record);
    end

    expect_true(data.uid_waiting_by_vpn_s2xlate.exists(shape_key) &&
                data.uid_waiting_by_vpn_s2xlate[shape_key].size() ==
                    TEST_UID_COUNT,
                "33 same-shape logical WAITING UIDs were not retained");

    for (int unsigned offset = 0; offset < TEST_CANCEL_COUNT; offset++) begin
        memblock_uid_t uid;

        uid = TEST_UID_BASE + offset;
        record = data.uid_tlb_record_by_uid[uid];
        record.mark_canceled();
        data.remove_waiting_uid_from_index(
            uid, record, "check_l2tlb_waiting_uid_logical_fanout cancel");
    end
    expect_true(data.uid_waiting_by_vpn_s2xlate.exists(shape_key) &&
                data.uid_waiting_by_vpn_s2xlate[shape_key].size() ==
                    TEST_UID_COUNT - TEST_CANCEL_COUNT,
                "partial cancel did not shrink the logical WAITING UID bucket");

    entry = data.build_tlb_entry_for_key_with_csr(
        csr.make_lookup_key(TEST_VPN, 2'd0), csr);
    match_count = data.complete_waiting_uid_records_by_response(entry, csr);
    expect_true(match_count == TEST_UID_COUNT - TEST_CANCEL_COUNT,
                $sformatf("same-shape response multicast completed %0d UIDs expected=%0d",
                          match_count, TEST_UID_COUNT - TEST_CANCEL_COUNT));
    expect_true(!data.uid_waiting_by_vpn_s2xlate.exists(shape_key),
                "response multicast left a logical WAITING UID bucket");

    for (int unsigned offset = 0; offset < TEST_UID_COUNT; offset++) begin
        memblock_uid_t uid;

        uid = TEST_UID_BASE + offset;
        record = data.uid_tlb_record_by_uid[uid];
        if (offset < TEST_CANCEL_COUNT) begin
            expect_true(record.uid_tlb_wait_state ==
                            memblock_uid_tlb_record::MEMBLOCK_UID_TLB_CANCELED,
                        $sformatf("canceled fanout UID %0d changed state", uid));
        end else begin
            expect_true(record.uid_tlb_wait_state ==
                            memblock_uid_tlb_record::MEMBLOCK_UID_TLB_COMPLETED,
                        $sformatf("response did not complete fanout UID %0d", uid));
        end
        data.uid_tlb_record_by_uid.delete(uid);
    end
    data.main_trans_num = saved_main_trans_num;
    data.main_table_by_uid = saved_main_table_by_uid;
    data.status_by_uid = saved_status_by_uid;
endtask:check_l2tlb_waiting_uid_logical_fanout

task soft_test_rm_provenance_followup_sequence::check_l2_d_error_sample_boundaries();
    memblock_rm_readonly_api ro;
    memblock_rm_readonly_api::l2_d_error_view_t view;
    bit denied, corrupt, needs_candidate;
    longint unsigned token;
    bit [47:0] line_addr;
    ro = memblock_rm_readonly_api::get();
    line_addr = 48'h0b93a1c0;
    mem_access_base_sequence::reset_l2_line_history();
    expect_true(reserve_l2_test_error(line_addr, 9, 10'h12, 1, 0, 1,
        denied, corrupt, needs_candidate, token), "failed token reservation");
    mem_access_base_sequence::publish_l2_response_beat_history(token, 0, 10);
    expect_true(ro.read_l2_response_for_rm(token, line_addr, 9, 1, view) &&
        !view.consumption_proven, "beat became visible before D.fire sample");
    expect_true(ro.read_l2_response_for_rm(token, line_addr, 10, 1, view) &&
        view.consumption_proven && view.corrupt && !view.denied && !view.full_complete,
        "first beat error was hidden by incomplete response");
    expect_true(ro.read_l2_response_for_rm(token, line_addr, 10, 2, view) &&
        !view.consumption_proven, "untransferred second beat was visible");
    mem_access_base_sequence::publish_l2_response_beat_history(token, 1, 20);
    mem_access_base_sequence::complete_l2_response_history(token);
    expect_true(ro.read_l2_response_for_rm(token, line_addr, 20, 3, view) &&
        view.consumption_proven && view.full_complete, "complete response history lost");
    expect_true(ro.read_l2_d_error_for_rm(line_addr, 20, view) && view.line_seen &&
        !view.consumption_proven && !view.corrupt && !view.denied,
        "PA-only diagnostic was used as error consumption proof");
    line_addr += 64;
    expect_true(reserve_l2_test_error(line_addr, 21, 10'h13, 1, 1, 1,
        denied, corrupt, needs_candidate, token), "failed independent denied reservation");
    publish_l2_test_error(line_addr, denied, corrupt, 22, 10'h13, token);
    expect_true(ro.read_l2_response_for_rm(token, line_addr, 22, 3, view) &&
        view.consumption_proven && view.denied && view.corrupt,
        "independent denied token lost raw response");
endtask:check_l2_d_error_sample_boundaries

task soft_test_rm_provenance_followup_sequence::check_uncache_source_lifecycle();
    sbuffer_mem_access_base_sequence responder;
    memblock_uncache_owner_expected_fatal_catcher catcher;
    memblock_uncache_owner_expected_fatal_catcher lifecycle_catcher;
    longint unsigned accepted_sample;

    responder = sbuffer_mem_access_base_sequence::type_id::create(
        "uncache_source_lifecycle_responder");
    responder.clear_runtime_state();
    // 中文注释：纯软件调用不推进全局sample；不同source同sample可同时持有独立owner。
    accepted_sample = memblock_sync_pkg::peek_current_dut_global_sample();
    responder.note_uncache_source_accept(4'h3, 48'h8000_0100, 10);
    responder.note_uncache_source_accept(4'h7, 48'h8000_0200, 11);
    expect_true(memblock_sync_pkg::sbuffer_uncache_outstanding_mask == 16'h0088 &&
                memblock_sync_pkg::sbuffer_uncache_last_a_sample == accepted_sample,
                "same-sample different-source acceptance lost public lifecycle ownership");
    expect_true(responder.uncache_source_outstanding == 16'h0088,
                "Uncache source ledger did not retain two independent owners");
    responder.note_uncache_source_complete(4'h7, 20);
    expect_true(responder.uncache_source_outstanding == 16'h0008 &&
                responder.uncache_source_a_fire_count[7] == 1 &&
                responder.uncache_source_d_fire_count[7] == 1,
                "out-of-order Uncache D completion released the wrong source");
    responder.note_uncache_source_complete(4'h3, 21);
    expect_true(responder.uncache_source_outstanding == '0 &&
                responder.uncache_source_a_fire_count[3] == 1 &&
                responder.uncache_source_d_fire_count[3] == 1,
                "Uncache source ledger did not close A-to-D ownership");
    responder.clear_runtime_state();
    expect_true(responder.uncache_source_outstanding == '0 &&
                responder.uncache_source_a_fire_count[3] == 0 &&
                responder.uncache_source_d_fire_count[7] == 0,
                "Uncache source ledger reset left stale ownership");

    responder.note_uncache_source_accept(4'h3, 48'h8000_0300, 30);
    catcher = new("uncache_source_reuse_catcher",
                  "*Uncache source reused before D completion source=3*");
    // 中文注释：catch本地fatal后UVM继续原函数，公共镜像也会拒绝同一违规；两层均需精确捕获并断言。
    lifecycle_catcher = new("uncache_source_reuse_lifecycle_catcher",
                            "invalid A accept source=3*");
    uvm_report_cb::add(null, catcher);
    uvm_report_cb::add(null, lifecycle_catcher);
    responder.note_uncache_source_accept(4'h3, 48'h8000_0400, 31);
    uvm_report_cb::delete(null, lifecycle_catcher);
    uvm_report_cb::delete(null, catcher);
    expect_true(catcher.caught_count == 1 && lifecycle_catcher.caught_count == 1,
                "same-source reuse did not trigger both exact local/public owner fatals");

    responder.clear_runtime_state();
    catcher = new("uncache_no_owner_d_catcher",
                  "*Uncache D.fire has no accepted source owner source=5*");
    lifecycle_catcher = new("uncache_no_owner_d_lifecycle_catcher",
                            "invalid D complete source=5*");
    uvm_report_cb::add(null, catcher);
    uvm_report_cb::add(null, lifecycle_catcher);
    responder.note_uncache_source_complete(4'h5, 40);
    uvm_report_cb::delete(null, lifecycle_catcher);
    uvm_report_cb::delete(null, catcher);
    expect_true(catcher.caught_count == 1 && lifecycle_catcher.caught_count == 1,
                "ownerless D did not trigger both exact local/public lifecycle fatals");
    responder.clear_runtime_state();
endtask:check_uncache_source_lifecycle

// 中文注释：仅为首段早停Bug验证结构/错误历史门禁；不替代真实DUT或修改无关软件测试预期。
task soft_test_rm_provenance_followup_sequence::check_first_split_cache_error_provenance();
    main_control_transaction saved_main[];
    status_transaction saved_status[];
    int unsigned saved_count;
    memblock_uid_t saved_owner;
    bit saved_owner_valid;
    longint unsigned saved_frontier;
    longint unsigned saved_frontier_epoch;
    memblock_rob_key_t rob_key;
    memblock_rob_map_key_t map_key;
    status_transaction status;
    memblock_first_split_access_context_t baseline;
    memblock_first_split_access_context_t context_view;
    memblock_rm_readonly_api::l2_d_error_view_t error_view;
    memblock_rm_readonly_api ro;
    mem_access_base_sequence::mem_addr_t line_addr;
    longint unsigned reset_epoch;
    longint unsigned reservation_generation;
    bit pending;
    bit proven;
    bit denied;
    bit corrupt;
    bit needs_candidate;

    ro = memblock_rm_readonly_api::get();
    saved_main = data.main_table_by_uid;
    saved_status = data.status_by_uid;
    saved_count = data.main_trans_num;
    saved_frontier = data.split_observed_sample_seq;
    saved_frontier_epoch = data.split_observed_reset_epoch;
    rob_key = '{flag: 1'b0, value: 8'd73};
    map_key = rob_order_util::rob_to_map_key(rob_key);
    saved_owner_valid = data.uid_by_active_rob.exists(map_key);
    if (saved_owner_valid) saved_owner = data.uid_by_active_rob[map_key];
    data.main_trans_num = 1;
    data.main_table_by_uid = new[1];
    data.status_by_uid = new[1];
    data.main_table_by_uid[0] = main_control_transaction::type_id::create("first_split_main");
    data.main_table_by_uid[0].uid = 0;
    data.main_table_by_uid[0].fuType = MEMBLOCK_FUTYPE_LDU;
    data.main_table_by_uid[0].fuOpType = MEMBLOCK_LSUOP_LH;
    data.main_table_by_uid[0].vaddr = 64'h80001fff;
    data.status_by_uid[0] = status_transaction::type_id::create("first_split_status");
    status = data.status_by_uid[0];
    status.active = 1'b1;
    status.robIdx_flag = rob_key.flag;
    status.robIdx_value = rob_key.value;
    status.dynamic_epoch = 7;
    data.uid_by_active_rob[map_key] = 0;
    reset_epoch = memblock_sync_pkg::get_l2tlb_current_reset_epoch();
    data.split_observed_reset_epoch = reset_epoch;
    data.split_observed_sample_seq = 40;
    line_addr = 48'h80001fc0;

    data.observe_first_split_request_sample(1, rob_key, 64'h80001fff, 10, reset_epoch);
    data.observe_first_split_data_sample(1, rob_key, 64'h80001ffe, 1, 19, reset_epoch);
    expect_true(status.first_split_access.data_sample_seq == 0, "wrong S2 VA changed low attempt");
    data.observe_first_split_data_sample(1, rob_key, 64'h80001fff, 0, 19, reset_epoch);
    data.observe_first_split_data_sample(1, rob_key, 64'h80001fff, 1, 20, reset_epoch);
    data.observe_first_split_data_sample(1, rob_key, 64'h80001fff, 0, 21, reset_epoch);
    expect_true(!status.first_split_access.data_cache_eligible, "new forward S2 retained old cache eligibility");
    data.observe_first_split_data_sample(1, rob_key, 64'h80001fff, 1, 22, reset_epoch);
    data.observe_first_split_response_sample(1, rob_key, 64'h80001fff, 0, 0, 0, 30, reset_epoch);
    data.observe_first_split_data_sample(1, rob_key, 64'h80001fff, 0, 30, reset_epoch);
    baseline = status.first_split_access;
    expect_true(baseline.request_sample_seq == 10 && baseline.data_sample_seq == 22 &&
                baseline.data_cache_eligible && baseline.response_sample_seq == 30,
                "first split event binding or same-sample response/S2 handling failed");
    mem_access_base_sequence::reset_l2_line_history();
    publish_l2_test_error(line_addr, 0, 1, 15, 10'h22, 0);
    expect_true(ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending) && !pending &&
                context_view.data_sample_seq == 22,
                "valid low-segment access context was lost");
    // 每个不匹配条件都必须独立拒绝；不借DUT异常值产生预期。
    for (int idx = 0; idx < 16; idx++) begin
        status.first_split_access = baseline;
        case (idx)
            0: status.first_split_access.valid = 0;
            1: status.first_split_access.uid = 1;
            2: status.first_split_access.dynamic_epoch = 6;
            3: status.first_split_access.rob_key.value++;
            4: status.first_split_access.original_vaddr++;
            5: status.first_split_access.reset_epoch++;
            6: status.first_split_access.data_sample_seq = 0;
            7: status.first_split_access.data_sample_seq = 10;
            8: status.first_split_access.response_sample_seq = 41;
            9: status.first_split_access.response_need_replay = 1;
            10: status.first_split_access.data_cache_eligible = 0;
            11: status.first_split_access.response_nc = 1;
            12: status.first_split_access.response_mmio = 1;
            13: status.first_split_access.later_page_seen = 1;
            14: begin
                status.first_split_access.request_vaddr -= 64;
                status.first_split_access.response_vaddr = status.first_split_access.request_vaddr;
            end
            15: begin
                status.first_split_access.request_vaddr--;
                status.first_split_access.response_vaddr = status.first_split_access.request_vaddr;
            end
        endcase
        proven = ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending);
        expect_true(!proven && !pending, $sformatf("bad first split evidence accepted case=%0d", idx));
    end
    for (int size = 2; size <= 3; size++) begin
        for (int offset = 1; offset < (1 << size); offset++) begin
            bit [63:0] original_va;
            bit [63:0] low_va;
            original_va = 64'h80002000 - (1 << size) + offset;
            if (size == 2) low_va = offset == 1 ? 64'h80001ffc : original_va;
            else begin
                case (offset)
                    1, 2, 3: low_va = 64'h80001ff8;
                    4, 5: low_va = 64'h80001ffc;
                    6: low_va = 64'h80001ffe;
                    7: low_va = 64'h80001fff;
                endcase
            end
            data.main_table_by_uid[0].fuOpType = size == 2 ? MEMBLOCK_LSUOP_LW : MEMBLOCK_LSUOP_LD;
            data.main_table_by_uid[0].vaddr = original_va;
            status.first_split_access = baseline;
            status.first_split_access.original_vaddr = original_va;
            status.first_split_access.request_vaddr = low_va;
            status.first_split_access.response_vaddr = low_va;
            expect_true(ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, original_va,
                            40, context_view, pending), "legal downaligned split rejected");
            status.first_split_access.request_vaddr++;
            status.first_split_access.response_vaddr++;
            expect_true(!ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, original_va,
                            40, context_view, pending), "invalid low geometry accepted");
        end
    end
    data.main_table_by_uid[0].fuOpType = MEMBLOCK_LSUOP_LH;
    data.main_table_by_uid[0].vaddr = 64'h80001fff;
    status.first_split_access = baseline;
    data.split_observed_sample_seq = 39;
    expect_true(!ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending) && pending,
                "lagging consumer was treated as settled");
    status.first_split_access = '{default:'0};
    expect_true(!ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending) && pending,
                "context absence bypassed consumer settling");
    status.first_split_access = baseline;
    data.split_observed_sample_seq = 40;
    expect_true(ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending) && !pending,
                "delayed consumer could not settle later");
    data.split_observed_reset_epoch++;
    expect_true(!ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending) && pending,
                "old reset frontier authorized termination");
    data.split_observed_reset_epoch = reset_epoch;
    mem_access_base_sequence::reset_l2_line_history();
    expect_true(ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending) && !pending,
                "clean history changed valid structural context");
    expect_true(reserve_l2_test_error(
                    line_addr, 12, 10'h23, 1, 0, 1, denied, corrupt, needs_candidate,
                    reservation_generation), "failed to reserve independent error");
    expect_true(ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending), "pending choice changed valid structural context");
    publish_l2_test_error(
        line_addr, denied, corrupt, 25, 10'h23, reservation_generation);
    expect_true(ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending), "later response changed valid structural context");
    mem_access_base_sequence::reset_l2_line_history();
    publish_l2_test_error(line_addr, 1, 1, 15, 10'h24, 0);
    expect_true(ro.try_read_first_split_access_context_for_rm(0, 7, rob_key, 64'h80001fff,
                    40, context_view, pending),
                "L2 error choice changed valid structural context");
    data.observe_first_split_request_sample(1, rob_key, 64'h80002000, 31, reset_epoch);
    data.observe_first_split_request_sample(1, rob_key, 64'h80001fff, 32, reset_epoch);
    expect_true(status.first_split_access.later_page_seen && status.first_split_access.data_sample_seq == 0,
                "low replay erased later-page execution or reused old data sample");
    begin
        memblock_uncache_owner_expected_fatal_catcher first_high_catcher;
        status.first_split_access = '{default:'0};
        first_high_catcher = new("first_high_catcher", "later-page split lacks first-page context");
        uvm_report_cb::add(null, first_high_catcher);
        data.observe_first_split_request_sample(1, rob_key, 64'h80002000, 33, reset_epoch);
        uvm_report_cb::delete(null, first_high_catcher);
        expect_true(first_high_catcher.caught_count == 1 && !status.first_split_access.valid,
                    "ownerless first high-page event was silently forgotten");
    end
    status.reset(0);
    expect_true(!status.first_split_access.valid, "status reset retained low attempt");

    data.main_table_by_uid = saved_main;
    data.status_by_uid = saved_status;
    data.main_trans_num = saved_count;
    data.split_observed_sample_seq = saved_frontier;
    data.split_observed_reset_epoch = saved_frontier_epoch;
    if (saved_owner_valid) data.uid_by_active_rob[map_key] = saved_owner;
    else data.uid_by_active_rob.delete(map_key);
    mem_access_base_sequence::reset_l2_line_history();
    `uvm_info("FIRST_SPLIT_PROVENANCE_DIRECTED", "first split positive and negative gates PASS", UVM_LOW)
endtask:check_first_split_cache_error_provenance

`endif
