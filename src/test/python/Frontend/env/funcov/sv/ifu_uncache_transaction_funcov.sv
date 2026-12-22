module frontend_ifu_uncache_transaction_funcov (
  input logic clock,
  input logic reset,
  input logic flush,
  input logic backend_redirect_requested,
  input logic ftq_backend_redirect,
  input logic ifu_backend_redirect,
  input logic [49:0] backend_target,
  input logic [6:0] backend_restart_ftq,
  input logic backend_accepts,
  input logic backend_decode_ready,
  input logic wfi_safe,
  input logic backend_commit_valid,
  input logic [6:0] backend_commit_ftq,
  input logic backend_first_valid,
  input logic backend_first_fault,
  input logic [54:0] backend_first,
  input logic bpu_redirect_valid,
  input logic [49:0] bpu_redirect_target,
  input logic checker_redirect,
  input logic [49:0] checker_target,
  input logic [6:0] checker_ftq,
  input logic pmp_only_deny_at_s0_accept,
  input logic s0_tail_sram_hit,
  input logic [15:0] s0_tail_sram_halfword,
  input logic s1_tail_ecc_clean,
  input logic [15:0] s1_tail_sram_halfword,
  input logic region_at_s0_valid,
  input logic [46:0] region_half_paddr,
  input logic region_mmio,
  input logic [1:0] region_pbmt,
  input logic [5:0] region_pmp,
  input logic [4:0] region_pma,
  input logic [63:0] protection_generation,
  input logic [65:0] host_translation_context,
  input logic host_translation_active,
  input logic bare_fetch_active,
  input logic translation_fence,
  input logic prefetch_accept,
  input logic prefetch_flush,
  input logic prefetch_translation,
  input logic [49:0] prefetch_pc,
  input logic prefetch_execute_allowed,
  input logic adjacent_resident_present,
  input logic adjacent_resident_executable,
  input logic adjacent_page_protection_allows_execute,
  input logic s0_accept,
  input logic [49:0] s0_pc,
  input logic [6:0] s0_ftq,
  input logic s1_live_nc,
  input logic [46:0] s1_half_paddr,
  input logic s1_flush,
  input logic s1_accept,
  input logic [49:0] s1_pc,
  input logic [6:0] s1_ftq,
  input logic [2:0] s1_nc_fetch_fault,
  input logic s1_saved_half,
  input logic [49:0] s1_saved_half_pc,
  input logic [15:0] s1_saved_half_data,
  input logic s2_valid,
  input logic s2_use_uncache,
  input logic s2_predicted_taken,
  input logic [49:0] s2_pc,
  input logic [46:0] s2_half_paddr,
  input logic [6:0] s2_ftq,
  input logic s2_mmio,
  input logic [1:0] s2_pbmt,
  input logic [2:0] s2_fetch_exception,
  input logic s2_single_block_tail_half,
  input logic [49:0] s2_tail_half_pc,
  input logic [15:0] s2_tail_half_data,
  input logic unit_accept,
  input logic unit_input_valid,
  input logic unit_input_ready,
  input logic unit_busy,
  input logic [1:0] unit_state,
  input logic unit_latched_mmio,
  input logic [1:0] unit_latched_pbmt,
  input logic pipeline_empty,
  input logic backend_empty,
  input logic ibuffer_empty,
  input logic is_first_instr,
  input logic unit_resp,
  input logic [31:0] unit_data,
  input logic [2:0] unit_exception,
  input logic unit_need_resend,
  input logic entry_req_valid,
  input logic entry_req_ready,
  input logic [46:0] entry_half_paddr,
  input logic [1:0] entry_state,
  input logic entry_resending,
  input logic entry_response,
  input logic entry_response_checked,
  input logic entry_d_valid,
  input logic entry_checked_single_beat,
  input logic entry_checked_resend,
  input logic entry_checked_page_half,
  input logic entry_checked_page_fault,
  input logic entry_clean_resend_d,
  input logic entry_owned_a_present,
  input logic entry_owned_a_fire,
  input logic [31:0] entry_response_data,
  input logic entry_response_corrupt,
  input logic entry_response_denied,
  input logic entry_response_need_resend,
  input logic entry_awaiting_owned_beat,
  input logic entry_d_fire,
  input logic entry_d_error,
  input logic a_valid,
  input logic a_ready,
  input logic [1:0] a_user,
  input logic uncache_redirect,
  input logic [1:0] uncache_branch_type,
  input logic [49:0] uncache_pc,
  input logic s0_saved_half,
  input logic saved_half,
  input logic [49:0] saved_half_pc,
  input logic [15:0] saved_half_data,
  input logic [31:0] assembled_data,
  input logic wb_uncache_valid,
  input logic [49:0] wb_pc,
  input logic [49:0] wb_target,
  input logic [6:0] wb_ftq,
  input logic [4:0] wb_offset,
  input logic wb_rvc,
  input logic [1:0] wb_branch_type,
  input logic [1:0] wb_ras_action,
  input logic [49:0] wb_ras_top,
  input logic ftq_applies_ifu_redirect,
  input logic [6:0] ftq_redirect_src,
  input logic [6:0] ftq_redirect_restart,
  input logic fs_is_off,
  input logic uncache_expander_illegal,
  input logic [31:0] uncache_expanded_instruction,
  input logic ibuffer_ready,
  input logic ibuffer_flush,
  input logic [5:0] ibuffer_occupancy,
  input logic [5:0] ibuffer_predicted_enqueues,
  input logic output_valid,
  input logic output_fire,
  input logic [35:0] output_valid_lanes,
  input logic [35:0] output_enqueue_lanes,
  input logic [35:0] output_exception_mask,
  input logic [1:0] output_slot,
  input logic [49:0] s2_aligned_lane_pc,
  input logic [31:0] output_instruction,
  input logic cacheable_lanes_checked,
  input logic cacheable_stitch_checked,
  input logic [6:0] output_ftq,
  input logic [9:0] output_foldpc,
  input logic [4:0] output_offset,
  input logic output_rvc,
  input logic [2:0] output_exception,
  input logic output_exception_cross_page
);

  localparam logic [1:0] UNIT_IDLE = 2'd0, UNIT_WAIT_COMMIT = 2'd1,
    UNIT_SEND = 2'd2, UNIT_WAIT_RESP = 2'd3;
  localparam logic [1:0] ENTRY_IDLE = 2'd0, ENTRY_SEND_A = 2'd1, ENTRY_WAIT_D = 2'd2;
  localparam logic [1:0] PBMT_PMA = 2'd0, PBMT_NC = 2'd1, PBMT_IO = 2'd2;
  localparam logic [5:0] IBUFFER_CAPACITY = 6'd48;

  typedef struct packed {
    logic [49:0] pc;
    logic [6:0] ftq;
    logic mmio;
    logic [1:0] pbmt;
  } owner_t;

  typedef struct packed {
    owner_t owner;
    logic [46:0] half_paddr;
    logic [5:0] pmp;
    logic [4:0] pma;
    logic [63:0] generation;
  } fetch_region_t;

  owner_t ifu_owner;
  owner_t entry_owner;
  owner_t canceled_owner;
  logic ifu_owner_valid;
  logic entry_owner_valid;
  logic entry_canceled;
  logic canceled_wait_d;
  logic canceled_resend;
  logic canceled_ordered_wait_a;
  logic canceled_ordered_a_completed;
  logic preceding_canceled_response;
  logic preceding_canceled_ordered_a_response;
  logic preceding_canceled_resend_response;
  logic preceding_owned_response;
  logic preceding_registered_response;
  logic preceding_registered_nc;
  logic preceding_flushed_entry_response;
  logic preceding_flushed_entry_nc;
  logic preceding_ordered_checker_cancel;
  logic preceding_checked_single_beat;
  logic preceding_checked_resend;
  logic preceding_checked_page_half;
  logic preceding_checked_page_fault;
  logic [31:0] checked_entry_data;
  logic [2:0] checked_entry_exception;
  logic checked_entry_need_resend;
  logic preceding_old_d;
  logic old_d_completed;
  logic old_entry_drained;
  logic old_resend_drained;
  logic recovery_pending;
  logic recovery_wait_a;
  logic recovery_wait_d;
  logic recovery_is_checker;
  logic [49:0] recovery_target;
  logic [9:0] canceled_output_foldpc;
  typedef enum logic [2:0] {NO_SEND_RECOVERY, WAIT_SEND_CLEAR, WAIT_SEND_TARGET_S0,
    WAIT_SEND_TARGET_S1, WAIT_SEND_TARGET_DELIVERY, WAIT_SEND_DRAIN} send_recovery_state_t;
  send_recovery_state_t send_recovery_state;
  logic send_recovery_needs_drain;
  logic [49:0] send_recovery_target;
  logic [6:0] send_recovery_ftq;
  logic [56:0] canceled_send_identity;
  logic mixed_order_request_active;
  logic mixed_order_commit_release;
  logic previous_ordered_request_valid;
  logic previous_ordered_request_mmio;
  logic [56:0] previous_ordered_request_owner;
  logic entry_second_beat;
  logic owned_second_beat_completed;
  logic [46:0] owner_half_paddr;
  logic entry_matches_paddr;
  logic owned_first_a;
  logic waited_for_commit;
  logic ordered_commit_released;
  logic nc_fault_pending;
  logic [59:0] nc_fault_identity;
  logic previous_ibuffer_empty;
  logic preceding_unit_accept;
  logic [1:0] previous_unit_state;
  logic nc_request_active;
  logic preceding_entry_response;
  logic preceding_quiet_unit_idle;
  logic preceding_entry_issue;
  logic preceding_a_accept;
  logic [2:0] preceding_commit_hold;
  logic preceding_first_release;
  logic preceding_empty_release;
  logic preceding_ordered_release;
  logic preceding_commit_cancel;
  logic released_commit_stalled;
  logic nc_serialization_valid;
  logic nc_saw_upstream_blocked;
  logic preceding_nc_serialized;
  logic ibuffer_reservation_active;
  logic send_was_stalled;
  logic [5:0] previous_ibuffer_occupancy;
  int unsigned page_tail_response_without_ibuffer_ready_count;
  logic recovery_resend;
  logic [9:0] recovery_resend_age;
  int unsigned canceled_resend_old_delivery_count;
  int unsigned canceled_resend_second_d_error_count;
  int unsigned canceled_resend_timeout_count;

  logic half_pending;
  logic check_atomic_half_next_cycle;
  logic atomic_half_recorded;
  logic second_page_accepted;
  logic [49:0] half_pc;
  logic [15:0] half_data;
  logic [6:0] half_ftq;
  logic half_ordered;
  logic half_commit_released;
  logic no_commit_for_saved_half;
  logic ordered_second_page_issued;
  logic preceding_page_tail_rvc;
  logic preceding_page_tail_rvc_ordered;
  logic preceding_cross_page_delivery;
  typedef enum logic [2:0] {
    RACE_IDLE, RACE_WAIT_FTQ, RACE_WAIT_S0, RACE_WAIT_TARGET, RACE_TARGET_ACCEPTED
  } checker_race_e;
  checker_race_e checker_race;
  logic [6:0] race_checker_ftq;
  logic [49:0] race_target;
  logic [6:0] race_old_ftq;
  logic [49:0] race_old_pc;
  logic [46:0] race_old_paddr;
  logic race_canceled_at_issue;
  logic [46:0] race_new_paddr;
  typedef enum logic [1:0] {NO_A_STALL, FIRST_A_STALL, REPEATED_A_STALL, INVALID_A_STALL} a_stall_e;
  a_stall_e a_stall_state;
  logic stalled_a_resending;
  owner_t stalled_a_owner;
  logic [46:0] stalled_a_half_paddr;
  int unsigned stalled_a_context_change_count;
  logic canceled_half_pending;
  logic canceled_half_cleared;
  logic canceled_half_ordered;
  logic ordered_a_stall_accepted;
  logic [9:0] canceled_half_foldpc;
  logic [6:0] canceled_half_ftq;
  logic [2:0] seen_second_page_faults;
  logic s1_pmp_only_deny;
  logic s2_pmp_deny_valid;
  logic [56:0] s1_pmp_owner;
  logic [56:0] s2_pmp_owner;
  logic s1_tail_sram_pending;
  logic s1_rvi_half_checked;
  logic [15:0] s1_rvi_halfword;
  logic s2_rvi_half_checked;
  logic [15:0] s2_rvi_halfword;
  typedef enum logic [1:0] {NO_NC_RECOVERY, WAIT_NC_TARGET, WAIT_NC_TARGET_S1, WAIT_NC_TARGET_S2}
    nc_recovery_state_t;
  nc_recovery_state_t nc_recovery;
  logic [49:0] nc_recovery_target;
  logic [6:0] nc_recovery_ftq;
  logic nc_recovery_second_page;
  logic [6:0] nc_recovery_first_ftq;
  logic recovery_cacheable_low_half;
  logic [15:0] recovery_low_half_data;
  logic recovery_successor_accepted;
  logic recovery_successor_matches;
  typedef enum logic [2:0] {NC_NOT_IN_ENTRY, NC_ENTRY_ON_FLUSH, NC_ENTRY_WAIT_A,
    NC_ENTRY_WAIT_RETURN, NC_ENTRY_RESEND, NC_REGISTERED_RESULT} nc_cancel_phase_t;
  nc_cancel_phase_t nc_cancel_phase;
  owner_t nc_canceled_owner;
  logic nc_cancel_active;
  logic nc_check_clear;
  logic nc_ibuffer_flushed;
  logic nc_entry_drained;
  logic nc_target_enqueued;
  logic nc_target_accepted;
  logic [54:0] nc_target_payload;
  logic previous_cacheable_delivery;
  logic previous_nc_delivery;
  logic previous_ordered_delivery;
  typedef enum logic [1:0] {NO_ORDERED_RESTART, WAIT_ORDERED_FTQ, WAIT_ORDERED_S0} ordered_restart_state_t;
  ordered_restart_state_t ordered_restart;
  logic [6:0] ordered_restart_src;
  logic [49:0] ordered_restart_target;
  logic ordered_restart_rvc;
  logic ordered_restart_uses_ras;
  logic previous_uncache_rvc;
  logic [49:0] previous_uncache_target;
  logic [6:0] previous_uncache_successor_ftq;
  logic [46:11] previous_nc_phys_page;
  fetch_region_t region_s1;
  fetch_region_t region_s2;
  fetch_region_t previous_nc_region;
  logic region_s1_valid;
  logic region_s2_valid;
  logic previous_nc_region_valid;

  function automatic logic [9:0] fold_pc(input logic [49:0] halfword_pc);
    return halfword_pc[9:0] ^ halfword_pc[19:10] ^ halfword_pc[29:20] ^
      halfword_pc[39:30] ^ {1'b0, halfword_pc[48:40]};
  endfunction

  typedef enum logic [1:0] {NOT_CFI, BRANCH, JAL, JALR} branch_type_t;

  function automatic branch_type_t decode_branch_type(input logic [31:0] instr);
    if (instr[1:0] != 2'b11) begin
      case ({instr[15:13], instr[1:0]})
        5'b10101: return JAL;
        5'b11001, 5'b11101: return BRANCH;
        5'b10010: return (instr[6:2] == 5'd0 && instr[11:7] != 5'd0) ? JALR : NOT_CFI;
        default: return NOT_CFI;
      endcase
    end
    case (instr[6:0])
      7'h63: return BRANCH;
      7'h6f: return JAL;
      7'h67: return instr[14:12] == 3'd0 ? JALR : NOT_CFI;
      default: return NOT_CFI;
    endcase
  endfunction

  function automatic logic [1:0] decode_ras_action(
    input branch_type_t branch_type, input logic [4:0] rd, input logic [4:0] rs1);
    return {(branch_type inside {JAL, JALR}) && (rd inside {5'd1, 5'd5}),
      branch_type == JALR && (rs1 inside {5'd1, 5'd5}) && rd != rs1};
  endfunction

  function automatic logic [19:0] direct_half_offset(
    input logic [31:0] instr, input branch_type_t branch_type, input logic rvc);
    if (branch_type == JAL) begin
      if (rvc) return 20'($signed({instr[12], instr[8], instr[10:9], instr[6],
        instr[7], instr[2], instr[11], instr[5:3]}));
      return {instr[31], instr[19:12], instr[20], instr[30:21]};
    end
    if (rvc) return 20'($signed({instr[12], instr[6:5], instr[2], instr[11:10], instr[4:3]}));
    return 20'($signed({instr[31], instr[7], instr[30:25], instr[11:8]}));
  endfunction

  wire a_fire = a_valid && a_ready;
  wire entry_accept = entry_req_valid && entry_req_ready;
  wire [35:0] output_lanes = output_valid_lanes & output_enqueue_lanes;
  wire [35:0] aligned_output_lane = 36'b1 << output_slot;
  wire sole_aligned_output = output_valid_lanes == aligned_output_lane &&
    output_enqueue_lanes == aligned_output_lane;
  wire device_ordering = ifu_owner.mmio || ifu_owner.pbmt == PBMT_IO;
  wire nc_ordering = !ifu_owner.mmio && ifu_owner.pbmt == PBMT_NC;
  wire owner_matches_s2 = ifu_owner_valid && s2_valid &&
    ifu_owner.pc == s2_pc && ifu_owner.ftq == s2_ftq;
  wire s2_context_matches_owner = owner_matches_s2 && s2_use_uncache &&
    {s2_half_paddr, s2_mmio, s2_pbmt} == {owner_half_paddr, ifu_owner.mmio, ifu_owner.pbmt};
  wire unit_context_matches_owner = s2_context_matches_owner && s2_fetch_exception == 3'd0 &&
    {entry_half_paddr, unit_latched_mmio, unit_latched_pbmt} ==
    {owner_half_paddr, ifu_owner.mmio, ifu_owner.pbmt};
  wire unit_owner_live = unit_context_matches_owner && !flush && !backend_redirect_requested;
  wire verified_unit_accept = unit_accept && unit_state == UNIT_IDLE && s2_valid && s2_use_uncache &&
    s2_fetch_exception == 3'd0 && !flush && !backend_redirect_requested &&
    !$isunknown({s2_pc, s2_ftq, s2_half_paddr, s2_mmio, s2_pbmt});
  wire entry_matches_ifu = entry_owner_valid && !entry_canceled && owner_matches_s2 && entry_owner == ifu_owner;
  wire entry_owned = entry_matches_ifu && !flush;
  wire checked_response_for_ifu = entry_response && entry_matches_ifu && entry_matches_paddr &&
    owned_first_a && entry_response_checked && unit_state == UNIT_WAIT_RESP && s2_context_matches_owner;
  wire response_owned = checked_response_for_ifu && !flush;
  wire response_canceled = entry_response && entry_owner_valid && (entry_canceled || flush);
  wire late_canceled_d = entry_owner_valid && (entry_canceled || flush) &&
    entry_state == ENTRY_WAIT_D && entry_d_fire;
  wire presents_owned_late_response = preceding_owned_response && unit_resp &&
    unit_state == UNIT_IDLE && s2_context_matches_owner && unit_data == checked_entry_data &&
    unit_exception == checked_entry_exception && unit_need_resend == checked_entry_need_resend;
  wire accepts_owned_late_response = presents_owned_late_response && !flush;
  wire clean_response = accepts_owned_late_response &&
    unit_exception == 3'b0 && !unit_need_resend;
  wire checked_unit_result = accepts_owned_late_response && !backend_redirect_requested &&
    uncache_pc == ifu_owner.pc && !saved_half;
  wire capture_half = checked_unit_result && preceding_checked_page_half && uncache_redirect &&
    unit_need_resend && unit_exception == 3'd0 && (&uncache_pc[10:0]) &&
    !output_valid && !output_fire && !ibuffer_flush && !unit_accept && !entry_req_valid && !a_valid && !checker_redirect &&
    (device_ordering || nc_ordering) && wb_uncache_valid && !wb_rvc && wb_offset == 5'd0 &&
    wb_ftq == ifu_owner.ftq && wb_pc == uncache_pc && wb_target == uncache_pc + 50'd1;
  wire atomic_half_saved = check_atomic_half_next_cycle && !flush && !ibuffer_flush && !backend_redirect_requested &&
    s0_saved_half && s1_saved_half_pc == half_pc && s1_saved_half_data == half_data;
  wire saved_half_matches = half_pending && saved_half && saved_half_pc == half_pc &&
    saved_half_data == half_data && s2_valid && s2_pc == half_pc + 50'd1;
  wire saved_half_next_page = atomic_half_recorded && saved_half_matches && s2_ftq == half_ftq + 7'd1;
  wire second_page_unit_accept = saved_half_next_page && verified_unit_accept && s2_half_paddr[10:0] == '0;
  wire second_page_matches = saved_half_next_page && second_page_accepted && owner_matches_s2 &&
    owner_half_paddr[10:0] == '0;
  wire owned_entry_issue;
  wire second_page_entry_accept = second_page_matches && owned_entry_issue && !ibuffer_flush;
  wire uncache_stitch_delivered = saved_half && s2_use_uncache && accepts_owned_late_response &&
    !backend_redirect_requested && !ibuffer_flush && output_valid && output_fire && sole_aligned_output && !output_rvc &&
    output_exception == 3'd0 && output_offset == 5'd0 && output_ftq == s2_ftq &&
    uncache_pc == saved_half_pc && output_foldpc == fold_pc(saved_half_pc) && !unit_need_resend &&
    unit_exception == 3'd0 && assembled_data == {unit_data[15:0], saved_half_data} &&
    output_instruction == assembled_data && !output_exception_cross_page &&
    wb_uncache_valid && !wb_rvc && wb_ftq == s2_ftq && wb_pc == s2_pc && wb_offset == 5'd0 &&
    s2_pc == saved_half_pc + 50'd1 && wb_target == saved_half_pc + 50'd2;
  wire cross_page_cacheable_delivery = saved_half_next_page && !s2_use_uncache && !flush &&
    !backend_redirect_requested && !ibuffer_flush && cacheable_stitch_checked &&
    output_fire && (|(output_lanes & aligned_output_lane)) &&
    !output_rvc && output_exception == 3'd0 && output_ftq == s2_ftq && output_offset == 5'd0 &&
    s2_aligned_lane_pc == half_pc && output_foldpc == fold_pc(half_pc) && output_instruction[15:0] == half_data;
  wire sole_fetch_fault_lane = !s2_use_uncache && !ibuffer_flush && output_valid && output_fire &&
    output_enqueue_lanes == aligned_output_lane && output_lanes == aligned_output_lane &&
    output_exception_mask == aligned_output_lane &&
    output_ftq == s2_ftq;
  wire canceled_entry_presents_a = entry_owner_valid && entry_canceled && entry_matches_paddr &&
    entry_owned_a_present;
  wire first_page_fault_bypasses_uncache = !unit_input_valid && !unit_accept && !entry_req_valid &&
    !(entry_owner_valid && !entry_canceled && entry_owner.pc == s2_pc && entry_owner.ftq == s2_ftq) &&
    (a_valid === 1'b0 || canceled_entry_presents_a === 1'b1);
  wire cross_page_fault_delivery = saved_half_next_page && !flush && !backend_redirect_requested &&
    !unit_accept && !entry_req_valid && !a_valid && sole_fetch_fault_lane &&
    output_exception_cross_page && s2_aligned_lane_pc == half_pc && output_foldpc == fold_pc(half_pc) &&
    output_offset == 5'd0 && output_exception == s2_fetch_exception &&
    output_exception inside {3'd1, 3'd2, 3'd3};
  wire [2:0] second_page_fault_kind = {
    output_exception == 3'd3, output_exception == 3'd2, output_exception == 3'd1};
  wire s2_pmp_only_deny = s2_pmp_deny_valid && s2_pmp_owner == {s2_pc, s2_ftq};
  // The denied instruction retains the first lane's width and end offset.
  wire first_page_pmp_fault = s2_valid && s2_pmp_only_deny && !flush && !backend_redirect_requested &&
    (s2_mmio || s2_pbmt inside {PBMT_NC, PBMT_IO}) && s2_fetch_exception == 3'd3 &&
    !saved_half && (&s2_pc[10:0]) && first_page_fault_bypasses_uncache &&
    sole_fetch_fault_lane && output_exception == 3'd3 && !output_exception_cross_page &&
    output_offset == (output_rvc ? 5'd0 : 5'd1) &&
    s2_aligned_lane_pc == s2_pc && output_foldpc == fold_pc(s2_pc);
  wire s1_rvi_half_checked_now = s1_tail_sram_pending && s1_tail_ecc_clean &&
    s1_tail_sram_halfword == s1_rvi_halfword;
  wire first_page_pmp_rvi_fault = first_page_pmp_fault && s2_rvi_half_checked &&
    !output_rvc && output_instruction[15:0] == s2_rvi_halfword;
  wire nc_fault_in_s2 = nc_fault_pending && s2_valid && !flush && !backend_redirect_requested &&
    !s2_mmio && s2_pbmt == PBMT_NC &&
    nc_fault_identity == {s2_pc, s2_ftq, s2_fetch_exception} &&
    !s2_use_uncache && !unit_input_valid && !entry_req_valid && !uncache_redirect &&
    !(entry_owner_valid && !entry_canceled && entry_owner.pc == s2_pc && entry_owner.ftq == s2_ftq);
  wire nc_first_page_fetch_fault = nc_fault_in_s2 && !saved_half && sole_fetch_fault_lane &&
    output_exception == s2_fetch_exception && !output_exception_cross_page &&
    output_offset == (output_rvc ? 5'd0 : 5'd1) &&
    s2_aligned_lane_pc == s2_pc && output_foldpc == fold_pc(s2_pc);
  wire nc_itlb_fault_delivery = nc_first_page_fetch_fault && !s2_pmp_only_deny;
  wire nc_pmp_instr_fault_delivery = s2_valid && !s2_mmio && s2_pbmt == PBMT_NC &&
    s2_pmp_only_deny && s2_fetch_exception == 3'd3 && !flush && !backend_redirect_requested &&
    !s2_use_uncache && !saved_half && !uncache_redirect &&
    first_page_fault_bypasses_uncache && sole_fetch_fault_lane &&
    output_exception == 3'd3 && !output_exception_cross_page &&
    output_offset == (output_rvc ? 5'd0 : 5'd1) && s2_aligned_lane_pc == s2_pc &&
    output_foldpc == fold_pc(s2_pc);
  wire [49:0] expected_mmio_fault_pc = saved_half ? saved_half_pc : s2_pc;
  wire mmio_fetch_fault_delivery = s2_valid && s2_mmio && !flush && !backend_redirect_requested &&
    s2_fetch_exception inside {3'd1, 3'd2, 3'd3, 3'd5} &&
    !unit_input_valid && !entry_req_valid && !uncache_redirect && sole_fetch_fault_lane &&
    output_exception == s2_fetch_exception && s2_aligned_lane_pc == expected_mmio_fault_pc &&
    output_foldpc == fold_pc(expected_mmio_fault_pc);

  logic [65:0] previous_host_context;
  logic [63:0] previous_protection_generation;
  logic prefetch_context_live;
  logic s1_permission_context_live;
  logic s2_permission_context_live;
  logic [7:0] prefetch_execute_valid;
  logic [38:0] prefetch_execute_vpn [0:7];
  logic [7:0] prefetch_execute_permitted;

  wire permission_context_unchanged =
    (host_translation_active === 1'b1 || bare_fetch_active === 1'b1) &&
    translation_fence === 1'b0 &&
    !$isunknown({host_translation_context, protection_generation}) &&
    host_translation_context == previous_host_context &&
    protection_generation == previous_protection_generation;
  wire checked_prefetch_translation = host_translation_active === 1'b1 &&
    permission_context_unchanged && prefetch_context_live && !prefetch_flush &&
    prefetch_translation && !$isunknown(prefetch_pc);
  wire [38:0] adjacent_vpn = s2_pc[49:11] + 39'd1;
  wire [49:0] bare_adjacent_half_pc = s2_pc + 50'd1;
  wire adjacent_prefetch_now = checked_prefetch_translation && prefetch_pc[49:11] == adjacent_vpn;
  wire adjacent_resident_execute_allowed = adjacent_resident_executable === 1'b1 &&
    adjacent_page_protection_allows_execute === 1'b1;
  // The same IFU owner carries the MainPipe address checked by PMP at S0.
  wire bare_adjacent_execute_allowed = s2_mmio && s2_pbmt == PBMT_PMA &&
    s2_pc == {3'b000, s2_half_paddr} && bare_adjacent_half_pc[49:47] == 3'b000 &&
    adjacent_page_protection_allows_execute === 1'b1;
  wire adjacent_page_execute_allowed = first_page_pmp_fault &&
    s2_permission_context_live && permission_context_unchanged &&
    (bare_fetch_active === 1'b1 ? bare_adjacent_execute_allowed :
      adjacent_prefetch_now ? prefetch_execute_allowed === 1'b1 :
      adjacent_resident_present !== 1'b0 ? adjacent_resident_execute_allowed :
      (prefetch_execute_valid[adjacent_vpn[2:0]] &&
       prefetch_execute_vpn[adjacent_vpn[2:0]] == adjacent_vpn &&
       prefetch_execute_permitted[adjacent_vpn[2:0]]));

  always_ff @(posedge clock) begin
    previous_host_context <= host_translation_context;
    previous_protection_generation <= protection_generation;
    if (reset || !permission_context_unchanged) begin
      prefetch_context_live <= 1'b0;
      prefetch_execute_valid <= '0;
      s1_permission_context_live <= 1'b0;
      s2_permission_context_live <= 1'b0;
    end else begin
      if (host_translation_active !== 1'b1 || prefetch_flush) prefetch_context_live <= 1'b0;
      else if (prefetch_accept) prefetch_context_live <= 1'b1;
      else if (prefetch_translation) prefetch_context_live <= 1'b0;

      if (checked_prefetch_translation) begin
        prefetch_execute_valid[prefetch_pc[13:11]] <= 1'b1;
        prefetch_execute_vpn[prefetch_pc[13:11]] <= prefetch_pc[49:11];
        prefetch_execute_permitted[prefetch_pc[13:11]] <= prefetch_execute_allowed === 1'b1;
      end

      if (s1_flush) s1_permission_context_live <= 1'b0;
      else if (s0_accept) s1_permission_context_live <= pmp_only_deny_at_s0_accept;
      else if (s1_accept) s1_permission_context_live <= 1'b0;
      if (flush) s2_permission_context_live <= 1'b0;
      else if (s1_accept) s2_permission_context_live <= s1_permission_context_live;
      else if (output_fire) s2_permission_context_live <= 1'b0;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || flush || backend_redirect_requested) begin
      nc_fault_pending <= 1'b0;
    end else if (s1_accept) begin
      nc_fault_pending <= (s1_nc_fetch_fault inside {3'd1, 3'd2, 3'd3, 3'd5}) &&
        !$isunknown({s1_pc, s1_ftq});
      nc_fault_identity <= {s1_pc, s1_ftq, s1_nc_fetch_fault};
    end else if (output_fire || nc_fault_in_s2 !== 1'b1) begin
      nc_fault_pending <= 1'b0;
    end
  end

  wire checked_rvi_delivery = checked_unit_result && s2_use_uncache && !unit_need_resend &&
    !unit_accept && !entry_req_valid && !a_valid && output_fire && output_lanes == aligned_output_lane &&
    output_exception_mask == aligned_output_lane && !output_rvc && output_instruction == checked_entry_data &&
    output_ftq == ifu_owner.ftq && output_foldpc == fold_pc(ifu_owner.pc) && output_offset == 5'd1 &&
    !output_exception_cross_page && output_exception == checked_entry_exception;
  wire first_page_tl_fault_delivery = checked_rvi_delivery && preceding_checked_page_fault &&
    (&ifu_owner.pc[10:0]);
  wire first_page_tl_fault_writes_sequential = first_page_tl_fault_delivery && uncache_redirect &&
    (device_ordering || nc_ordering) && wb_uncache_valid && !wb_rvc && wb_offset == 5'd1 && wb_pc == ifu_owner.pc &&
    wb_ftq == ifu_owner.ftq && wb_target == ifu_owner.pc + 50'd2;
  wire recovered_owner = recovery_pending && old_entry_drained && owner_matches_s2 &&
    ifu_owner.pc == recovery_target && !backend_redirect_requested && owned_first_a &&
    (ifu_owner.ftq != canceled_owner.ftq || ifu_owner.pc != canceled_owner.pc) &&
    accepts_owned_late_response && output_fire && output_lanes == aligned_output_lane &&
    output_ftq == s2_ftq && output_foldpc == fold_pc(ifu_owner.pc);
  wire old_owner_delivers = output_fire && (|output_lanes) && s2_pc == canceled_owner.pc &&
    s2_ftq == canceled_owner.ftq && output_ftq == canceled_owner.ftq &&
    output_foldpc == canceled_output_foldpc;
  wire attributed_entry_a_fire = entry_owned_a_fire && entry_owner_valid && entry_matches_paddr &&
    a_user == {!entry_owner.mmio, entry_owner.pbmt == PBMT_NC};
  wire owned_first_a_fire = attributed_entry_a_fire && !entry_resending && entry_owned;
  wire correct_owned_a = entry_owned_a_present && entry_owned &&
    entry_matches_paddr && unit_owner_live && unit_state == UNIT_WAIT_RESP &&
    a_user == {!ifu_owner.mmio, ifu_owner.pbmt == PBMT_NC};
  wire cancels_ordered_wait_a = ifu_backend_redirect && flush && device_ordering &&
    unit_context_matches_owner && entry_matches_ifu && entry_matches_paddr &&
    unit_state == UNIT_WAIT_RESP && !entry_resending && entry_owned_a_present && !a_ready &&
    a_user == {!ifu_owner.mmio, ifu_owner.pbmt == PBMT_NC};
  wire cancels_ordered_send = ifu_backend_redirect && flush && device_ordering &&
    unit_context_matches_owner && unit_state == UNIT_SEND && !entry_matches_ifu &&
    !output_valid && !output_fire;
  wire ordered_entry_accept_on_flush = cancels_ordered_send && entry_accept && ibuffer_ready &&
    entry_state == ENTRY_IDLE && !a_valid && !entry_resending;
  wire late_canceled_ordered_a = entry_owner_valid && entry_canceled && canceled_ordered_wait_a &&
    entry_matches_paddr && !entry_resending && entry_owned_a_fire;
  wire canceled_ordered_a_drains_without_delivery = preceding_canceled_ordered_a_response && !unit_resp &&
    !(output_fire && s2_pc == entry_owner.pc && s2_ftq == entry_owner.ftq && output_ftq == entry_owner.ftq);
  wire owned_a_stall = correct_owned_a && !a_ready;
  // The validated address and user bits are fixed by the request and resend phase.
  wire same_stalled_a = entry_resending == stalled_a_resending && ifu_owner == stalled_a_owner &&
    owner_half_paddr == stalled_a_half_paddr;
  wire stable_owned_a_stall = owned_a_stall && a_stall_state inside {FIRST_A_STALL, REPEATED_A_STALL} &&
    same_stalled_a;
  wire stable_owned_a_accept = correct_owned_a && a_ready && a_stall_state == REPEATED_A_STALL &&
    same_stalled_a;
  wire ordered_tl_a_stall = device_ordering && owned_a_stall;
  wire ordered_stalled_a_accept = device_ordering && correct_owned_a && entry_owned_a_fire &&
    (a_stall_state inside {FIRST_A_STALL, REPEATED_A_STALL}) && same_stalled_a;
  wire ordered_stalled_entry_response = ordered_a_stall_accepted && device_ordering &&
    response_owned && !backend_redirect_requested;
  wire cancels_page_tail_half = ifu_backend_redirect && second_page_matches && entry_owner_valid &&
    !entry_canceled && entry_owner == ifu_owner && entry_matches_paddr && owned_first_a && entry_state == ENTRY_WAIT_D;
  wire canceled_half_delivers = canceled_half_pending && output_fire &&
    output_foldpc == canceled_half_foldpc && output_ftq == canceled_half_ftq;
  wire canceled_half_is_cleared = !s2_valid && !s0_saved_half &&
    s1_saved_half_pc == '0 && s1_saved_half_data == '0;
  wire canceled_half_drains = canceled_half_pending && canceled_half_cleared &&
    preceding_canceled_response && !unit_resp && !canceled_half_delivers;
  wire ordered_half_flush_drained = canceled_half_drains && canceled_half_ordered;
  wire canceled_resend_released = preceding_canceled_resend_response && !unit_resp &&
    entry_state == ENTRY_IDLE && !entry_resending && !entry_response && !a_valid;
  wire ordered_resend_flush_drained = canceled_resend_released && recovery_pending && recovery_resend &&
    entry_owner == canceled_owner && (canceled_owner.mmio || canceled_owner.pbmt == PBMT_IO) && !old_owner_delivers;
  wire accepted_ordered_wait = preceding_unit_accept && unit_owner_live && device_ordering &&
    unit_state == UNIT_WAIT_COMMIT;
  wire accepted_nc_send = preceding_unit_accept && unit_owner_live && nc_ordering && unit_state == UNIT_SEND;
  wire quiet_unit_idle = unit_state == UNIT_IDLE && !flush && !backend_redirect_requested &&
    !unit_input_valid && !entry_req_valid && !unit_resp;
  wire quiet_commit_wait = unit_owner_live && device_ordering && unit_state == UNIT_WAIT_COMMIT &&
    !entry_req_valid && !a_valid && !unit_accept && !unit_resp;
  wire pipeline_empty_matches = pipeline_empty == (backend_empty && ibuffer_empty && previous_ibuffer_empty);
  wire permits_ordered_release = unit_owner_live && device_ordering && unit_state == UNIT_WAIT_COMMIT &&
    !ibuffer_flush && !entry_req_valid && !unit_accept && !unit_resp &&
    (is_first_instr || pipeline_empty) && pipeline_empty_matches;
  wire [2:0] commit_hold_reason = quiet_commit_wait && !is_first_instr && !pipeline_empty && pipeline_empty_matches ?
    {ibuffer_empty && !previous_ibuffer_empty, !ibuffer_empty, !backend_empty} : 3'b0;
  wire [2:0] commit_hold_verified = quiet_commit_wait ? preceding_commit_hold : 3'b0;
  wire commit_first_release = unit_owner_live && unit_state == UNIT_SEND && preceding_first_release;
  wire commit_empty_release = unit_owner_live && unit_state == UNIT_SEND && preceding_empty_release;
  wire ordered_half_release = second_page_matches && device_ordering &&
    unit_owner_live && unit_state == UNIT_SEND && preceding_ordered_release;
  wire ordered_half_entry_accept = second_page_entry_accept && device_ordering &&
    (ordered_half_release || half_commit_released);
  wire nc_half_entry_accept = second_page_entry_accept && nc_ordering && !waited_for_commit;
  // Commit reports the youngest FTQ pointer in the batch. Older owners may retire.
  wire [6:0] half_commit_distance = backend_commit_ftq - (capture_half ? ifu_owner.ftq : half_ftq);
  wire no_commit_covers_half = backend_commit_valid === 1'b0 ||
    (backend_commit_valid === 1'b1 && !$isunknown(half_commit_distance) && half_commit_distance > 7'd64);
  wire commit_wait_canceled = preceding_commit_cancel && unit_state == UNIT_IDLE &&
    !entry_req_valid && !unit_resp && !output_valid && !output_fire &&
    !(s2_valid && s2_pc == ifu_owner.pc && s2_ftq == ifu_owner.ftq);
  wire cancels_ordered_commit_wait = flush && unit_context_matches_owner && device_ordering &&
    unit_state == UNIT_WAIT_COMMIT && !entry_req_valid && !a_valid && !output_valid && !output_fire;
  wire owned_send_phase = unit_owner_live && (device_ordering || nc_ordering) && unit_state == UNIT_SEND;
  assign owned_entry_issue = owned_send_phase && entry_accept && ibuffer_ready && entry_state == ENTRY_IDLE;
  wire release_stalled_now = commit_empty_release && !ibuffer_ready && !entry_req_valid && !a_valid;
  wire release_stall_completes = released_commit_stalled && owned_entry_issue;
  wire nc_send_before_empty = owned_entry_issue && nc_ordering && !pipeline_empty &&
    (!backend_empty || !ibuffer_empty) && pipeline_empty_matches;
  wire s2_nc_candidate = s2_valid && !s2_mmio && s2_pbmt == PBMT_NC;
  wire nc_request_accept = s2_nc_candidate && s2_use_uncache && unit_accept;
  wire ordered_request_attributes = unit_latched_mmio || unit_latched_pbmt == PBMT_IO;
  wire ordered_commit_wait = ordered_request_attributes && unit_state == UNIT_WAIT_COMMIT;
  wire ordered_send_req = ordered_request_attributes && unit_state == UNIT_SEND;
  wire ordered_wait_resp = ordered_request_attributes && unit_state == UNIT_WAIT_RESP;
  wire nc_send_req = nc_request_active && unit_state == UNIT_SEND;
  wire nc_delivery = nc_request_active && output_fire;
  wire ordered_s2_candidate = s2_valid && (s2_mmio || s2_pbmt == PBMT_IO);
  wire ordered_delivery = ordered_s2_candidate && s2_use_uncache && output_fire;
  wire single_enqueue = !$isunknown(output_enqueue_lanes) && $onehot(output_enqueue_lanes);
  wire mmio_delivery_observed = output_fire && s2_mmio;
  wire ordered_response_canceled = ordered_request_attributes && !mmio_delivery_observed &&
    ((unit_resp && (flush || ftq_backend_redirect)) ||
     (ftq_backend_redirect && unit_state == UNIT_WAIT_RESP));
  wire nc_response_canceled = nc_request_active &&
    ((unit_resp && (flush || ftq_backend_redirect)) ||
     (ftq_backend_redirect && unit_state == UNIT_WAIT_RESP));
  wire mmio_request_canceled = (ordered_commit_wait || ordered_wait_resp) &&
    (flush || ftq_backend_redirect) && !mmio_delivery_observed;
  wire send_req_blocks_entry = unit_state == UNIT_SEND && !ibuffer_ready && !entry_req_valid;
  wire upstream_blocked = unit_busy && !unit_input_ready && !unit_input_valid;
  wire nc_blocks_upstream = unit_owner_live && nc_ordering && unit_state != UNIT_IDLE && upstream_blocked;
  wire waiting_for_owned_entry_response = unit_owner_live && entry_owned && entry_matches_paddr &&
    unit_state == UNIT_WAIT_RESP && upstream_blocked && !entry_req_valid && !unit_resp;
  wire owned_entry_wait = preceding_entry_issue && waiting_for_owned_entry_response && entry_state == ENTRY_SEND_A;
  wire waiting_for_owned_d = waiting_for_owned_entry_response && entry_state == ENTRY_WAIT_D && !a_valid;
  wire [1:0] owned_uncache_wait_d = {device_ordering, nc_ordering} &
    {2{waiting_for_owned_d && owned_first_a && entry_awaiting_owned_beat}};
  wire [1:0] returning_owned_beat = owned_uncache_wait_d & {2{entry_d_fire}};
  wire [3:0] owned_uncache_d_return = entry_clean_resend_d ?
    {returning_owned_beat, 2'b0} : {2'b0, returning_owned_beat};
  wire ordered_d_on_owner_flush = flush && entry_owner_valid && !entry_canceled && entry_matches_paddr &&
    (entry_owner.mmio || entry_owner.pbmt == PBMT_IO) && entry_d_fire;
  wire backend_cancels_ordered_wait_d = ifu_backend_redirect && flush && device_ordering &&
    unit_context_matches_owner && entry_matches_ifu && entry_matches_paddr && unit_state == UNIT_WAIT_RESP &&
    owned_first_a && entry_awaiting_owned_beat && !entry_d_fire && !output_valid && !output_fire;
  wire owned_a_enters_wait_d = preceding_a_accept && waiting_for_owned_d;
  wire ordered_wait_without_d = waiting_for_owned_d && device_ordering && owned_first_a && !entry_d_valid;
  wire send_with_ready = owned_send_phase && ibuffer_ready && entry_req_valid;
  wire send_with_stall = owned_send_phase && !ibuffer_ready && !entry_req_valid;
  wire registered_response_retires = preceding_registered_response && unit_state == UNIT_IDLE && !unit_resp;
  wire nc_response_retires = registered_response_retires && preceding_registered_nc;
  wire [1:0] mmio_registered_response_kind = accepts_owned_late_response && device_ordering ?
    (unit_exception == 3'd3 ? 2'd3 : unit_exception == 3'd5 ? 2'd2 : 2'd1) : 2'd0;
  wire flushed_entry_response = preceding_flushed_entry_response && unit_state == UNIT_IDLE && !unit_resp &&
    !((output_valid || output_fire) && s2_pc == ifu_owner.pc && s2_ftq == ifu_owner.ftq);
  wire flushed_registered_response = flush && presents_owned_late_response && !output_valid && !output_fire;
  wire nc_response_suppressed = (flushed_entry_response && preceding_flushed_entry_nc) ||
    (flushed_registered_response && nc_ordering);
  wire mmio_response_suppressed = (flushed_entry_response && !preceding_flushed_entry_nc) ||
    (flushed_registered_response && device_ordering);
  wire ordered_backend_wb_suppressed = ifu_backend_redirect && flushed_registered_response &&
    device_ordering && ibuffer_ready && !wb_uncache_valid &&
    bpu_redirect_valid && bpu_redirect_target == backend_target;
  wire ordered_checker_cancel = flush && checker_redirect && !ifu_backend_redirect &&
    !backend_redirect_requested && s2_valid && s2_use_uncache &&
    (s2_mmio || s2_pbmt == PBMT_IO) && s2_ftq != checker_ftq &&
    (unit_context_matches_owner || (unit_accept && unit_state == UNIT_IDLE)) &&
    !output_valid && !output_fire && !wb_uncache_valid;
  wire ordered_checker_clears_s2 = preceding_ordered_checker_cancel &&
    !s2_valid && unit_state == UNIT_IDLE && !entry_req_valid && !unit_resp && !output_valid && !output_fire;
  wire owned_result_shape = owned_first_a && waited_for_commit == device_ordering &&
    (!saved_half || second_page_matches);
  wire result_is_rvc = !second_page_matches && assembled_data[1:0] != 2'b11;
  wire [31:0] expected_assembled_data = saved_half ? {unit_data[15:0], saved_half_data} : unit_data;
  wire [49:0] result_pc = saved_half ? saved_half_pc : ifu_owner.pc;
  wire [4:0] result_end_offset = result_is_rvc || saved_half ? 5'd0 : 5'd1;
  wire uncache_result_present = output_valid && s2_use_uncache && clean_response && owned_result_shape &&
    !backend_redirect_requested && !ibuffer_flush &&
    (device_ordering || nc_ordering) && assembled_data == expected_assembled_data &&
    sole_aligned_output && output_exception == 3'd0 && output_ftq == ifu_owner.ftq &&
    !output_exception_cross_page && output_offset == result_end_offset &&
    uncache_pc == result_pc && output_foldpc == fold_pc(result_pc) && output_rvc == result_is_rvc &&
    (result_is_rvc ? (!uncache_expander_illegal && output_instruction == uncache_expanded_instruction) :
      output_instruction == expected_assembled_data);
  wire fault_is_rvc = !saved_half && unit_data[1:0] != 2'b11;
  wire ordered_tl_fault_delivery = device_ordering && accepts_owned_late_response && !backend_redirect_requested &&
    s2_use_uncache && s2_fetch_exception == 3'd0 && owned_first_a && !unit_need_resend &&
    unit_exception inside {3'd3, 3'd5} && assembled_data == expected_assembled_data &&
    output_valid && output_fire && output_lanes == aligned_output_lane && output_exception_mask == aligned_output_lane &&
    output_exception == unit_exception && output_ftq == ifu_owner.ftq && uncache_pc == result_pc &&
    output_foldpc == fold_pc(result_pc) && output_rvc == fault_is_rvc &&
    (fault_is_rvc || output_instruction == expected_assembled_data) &&
    output_offset == (fault_is_rvc || saved_half ? 5'd0 : 5'd1) && output_exception_cross_page == saved_half;
  wire qualified_uncache_delivery = uncache_result_present && output_fire && !saved_half;
  wire reservation_matches_owner = ibuffer_reservation_active && owner_matches_s2 && s2_use_uncache &&
    !flush && !ibuffer_flush && !backend_redirect_requested && ibuffer_occupancy <= previous_ibuffer_occupancy;
  wire mmio_reserved_slot_delivery = reservation_matches_owner && ifu_owner.mmio &&
    (uncache_result_present || ordered_tl_fault_delivery) && ibuffer_ready && output_fire;
  wire nc_reserved_slot_delivery = reservation_matches_owner && nc_ordering &&
    uncache_result_present && ibuffer_ready && output_fire;
  wire response_without_ibuffer_ready = accepts_owned_late_response && s2_use_uncache &&
    !ibuffer_flush && !backend_redirect_requested && !ibuffer_ready;
  wire mmio_response_without_ibuffer_ready = response_without_ibuffer_ready && ifu_owner.mmio;
  wire starts_mixed_order_request = unit_state == UNIT_IDLE && entry_state == ENTRY_IDLE &&
    !entry_req_valid && !a_valid && !entry_response && !unit_resp && !saved_half &&
    s2_valid && s2_use_uncache && s2_fetch_exception == 3'd0 &&
    {s2_mmio, s2_pbmt} inside {{1'b0, PBMT_NC}, {1'b1, PBMT_PMA}};
  wire mixed_order_delivery = mixed_order_request_active && qualified_uncache_delivery && checked_unit_result &&
    entry_state == ENTRY_IDLE && !entry_req_valid && !a_valid &&
    (preceding_checked_single_beat || preceding_checked_resend) &&
    assembled_data == checked_entry_data && !output_exception_cross_page &&
    (!ifu_owner.mmio || mixed_order_commit_release);
  wire mixed_modes_sample = mixed_order_delivery && previous_ordered_request_valid &&
    previous_ordered_request_mmio != ifu_owner.mmio &&
    previous_ordered_request_owner != {ifu_owner.ftq, ifu_owner.pc};
  wire nc_delivery_checked = qualified_uncache_delivery && !device_ordering &&
    ifu_owner.pbmt == PBMT_NC && uncache_pc == s2_pc;
  wire cacheable_delivery_checked = output_fire && s2_valid && !s2_use_uncache &&
    !saved_half && !flush && output_exception == 3'd0 && cacheable_lanes_checked;
  wire [49:0] instruction_pc = second_page_matches ? half_pc : s2_pc;
  wire [49:0] sequential_pc = instruction_pc + (result_is_rvc ? 50'd1 : 50'd2);
  wire sequential_wb = uncache_result_present && output_fire && wb_uncache_valid &&
    wb_pc == s2_pc && wb_ftq == s2_ftq && wb_rvc == result_is_rvc &&
    wb_offset == result_end_offset && wb_target == sequential_pc;
  wire cross_page_delivery = second_page_matches && sequential_wb && preceding_checked_single_beat && uncache_redirect;
  wire ordered_stitch_without_first_half_commit = cross_page_delivery && half_ordered && device_ordering &&
    ordered_second_page_issued && no_commit_for_saved_half && no_commit_covers_half &&
    !ibuffer_flush && !backend_redirect_requested;
  wire ordered_sequential_delivery = sequential_wb && !saved_half && device_ordering;
  wire mmio_backed_sequential_delivery = ordered_sequential_delivery && ifu_owner.mmio;
  wire pma_mmio_delivery_after_commit_release = mmio_backed_sequential_delivery &&
    ifu_owner.pbmt == PBMT_PMA && ordered_commit_released;
  wire nc_sequential_delivery = sequential_wb && nc_delivery_checked;
  wire uncache_successor = s2_valid && !flush && !backend_redirect_requested &&
    s2_pc == previous_uncache_target && s2_ftq == previous_uncache_successor_ftq;
  wire nc_successor = previous_nc_delivery && uncache_successor;
  wire ordered_pair = previous_ordered_delivery && uncache_successor && ordered_sequential_delivery;
  wire nc_pair = nc_successor && nc_sequential_delivery;
  wire ordered_restart_canceled = flush || ibuffer_flush || backend_redirect_requested || checker_redirect;
  wire ordered_restart_ret = wb_ras_action == 2'd1;
  wire [49:0] ordered_restart_expected_pc = ordered_restart_ret ? wb_ras_top : wb_target;
  wire ordered_ftq_restart_matches = bpu_redirect_valid && ftq_applies_ifu_redirect &&
    ftq_redirect_src == ordered_restart_src && ftq_redirect_restart == ordered_restart_src + 7'd1 &&
    bpu_redirect_target == ordered_restart_target;
  wire ordered_successor_fetched = ordered_restart == WAIT_ORDERED_S0 && s0_accept &&
    !ordered_restart_canceled && !bpu_redirect_valid && !wb_uncache_valid &&
    s0_pc == ordered_restart_target && s0_ftq == ordered_restart_src + 7'd1 && !s0_saved_half;
  wire single_beat_rvc = sequential_wb && !saved_half && result_is_rvc && preceding_checked_single_beat;
  wire beat_tail_rvc = single_beat_rvc && (&owner_half_paddr[1:0]);
  wire page_tail_rvc = beat_tail_rvc && (&owner_half_paddr[10:0]) &&
    (&ifu_owner.pc[10:0]) && uncache_redirect;
  wire clean_resend_delivery = sequential_wb && !saved_half && !result_is_rvc && preceding_checked_resend;
  wire owned_resend_start = unit_owner_live && entry_owned && entry_matches_paddr &&
    unit_state == UNIT_WAIT_RESP && entry_clean_resend_d;
  wire owned_resend_a = unit_owner_live && correct_owned_a && entry_resending && entry_owned_a_fire;
  wire cacheable_after_nc = nc_successor && cacheable_delivery_checked &&
    !s2_mmio && s2_pbmt == PBMT_PMA && s2_fetch_exception == 3'd0 && !unit_accept && !entry_req_valid;
  wire ordered_successor = nc_successor && owner_matches_s2 && device_ordering &&
    s2_use_uncache && s2_fetch_exception == 3'd0;
  wire ordered_after_nc = ordered_successor && qualified_uncache_delivery && sequential_wb;
  wire current_region_matches_s2 = region_s2_valid && s2_valid &&
    region_s2.owner == {s2_pc, s2_ftq, s2_mmio, s2_pbmt} &&
    region_s2.half_paddr == s2_half_paddr && s2_fetch_exception == 3'd0;
  wire nc_region_boundary = (cacheable_after_nc || ordered_after_nc) && previous_nc_region_valid &&
    current_region_matches_s2 && previous_nc_region.generation == region_s2.generation &&
    previous_nc_region.half_paddr[46:11] != region_s2.half_paddr[46:11];
  wire [1:0] nc_changed_region = {previous_nc_region.pmp != region_s2.pmp, previous_nc_region.pma != region_s2.pma};
  wire ordered_successor_wait = ordered_successor && unit_state == UNIT_WAIT_COMMIT &&
    !is_first_instr && !entry_req_valid;
  wire nc_serializes_next_request = preceding_nc_serialized && nc_successor && verified_unit_accept &&
    !s2_mmio && s2_pbmt == PBMT_NC && entry_state == ENTRY_IDLE && !a_valid && !entry_response && !unit_resp;
  wire branch_type_t decoded_branch_type = decode_branch_type(assembled_data);
  wire [4:0] decoded_rd = result_is_rvc ?
    {4'd0, decoded_branch_type == JALR && assembled_data[12]} : assembled_data[11:7];
  wire [4:0] decoded_rs1 = result_is_rvc ? assembled_data[11:7] : assembled_data[19:15];
  wire [1:0] decoded_ras_action = decode_ras_action(decoded_branch_type, decoded_rd, decoded_rs1);
  wire cfi_payload_matches = !result_is_rvc ? output_instruction == assembled_data :
    output_instruction[1:0] == 2'b11 && decode_branch_type(output_instruction) == decoded_branch_type &&
    (!(decoded_branch_type inside {BRANCH, JAL}) ||
      direct_half_offset(output_instruction, decoded_branch_type, 1'b0) ==
      direct_half_offset(assembled_data, decoded_branch_type, 1'b1)) &&
    (decoded_branch_type != BRANCH || (output_instruction[24:20] == 5'd0 &&
      output_instruction[19:15] == {2'b01, assembled_data[9:7]} &&
      output_instruction[14:12] == {2'b00, assembled_data[13]})) &&
    (decoded_branch_type != JAL || output_instruction[11:7] == 5'd0) &&
    (decoded_branch_type != JALR || (output_instruction[31:20] == 12'd0 &&
      output_instruction[19:15] == decoded_rs1 && output_instruction[11:7] == decoded_rd));
  wire checked_predecode = sequential_wb && uncache_pc == instruction_pc &&
    wb_branch_type == decoded_branch_type && wb_ras_action == decoded_ras_action &&
    cfi_payload_matches;
  wire ordered_restart_starts = ordered_sequential_delivery && checked_predecode && uncache_redirect &&
    !ordered_restart_canceled && !s0_accept && !bpu_redirect_valid &&
    !$isunknown({wb_ftq, wb_ras_action, ordered_restart_expected_pc, result_is_rvc});
  wire nc_entry_matches = entry_matches_ifu && entry_matches_paddr;
  wire nc_entry_on_flush = entry_accept && entry_state == ENTRY_IDLE && unit_state == UNIT_SEND &&
    s2_context_matches_owner && entry_half_paddr == owner_half_paddr;
  wire backend_cancels_nc = ifu_backend_redirect && flush && !output_valid && !output_fire &&
    s2_valid && s2_use_uncache && !s2_mmio && s2_pbmt == PBMT_NC && s2_fetch_exception == 3'd0 &&
    !wb_uncache_valid &&
    ((unit_state == UNIT_IDLE && !entry_accept && (!unit_resp || presents_owned_late_response)) ||
     (!unit_resp && unit_state == UNIT_SEND && unit_context_matches_owner && (!entry_accept || nc_entry_on_flush)) ||
     (!unit_resp && unit_state == UNIT_WAIT_RESP && nc_entry_matches && !entry_accept)) &&
    !$isunknown({backend_target, backend_restart_ftq, s2_pc, s2_ftq, entry_state, entry_resending});
  wire [49:0] recovery_next_page_pc = nc_recovery_target + 50'd1;
  wire [49:0] nc_fetch_pc = nc_recovery_second_page ? recovery_next_page_pc : nc_recovery_target;
  wire [6:0] recovery_next_ftq = nc_recovery_first_ftq + 7'd1;
  wire recovery_half_owned = recovery_cacheable_low_half || (half_pending &&
    half_pc == nc_recovery_target && half_ftq == nc_recovery_first_ftq && half_data == recovery_low_half_data);
  wire target_fetched = s2_valid && s2_pc == nc_fetch_pc && s2_ftq == nc_recovery_ftq &&
    (!nc_recovery_second_page || (recovery_half_owned && saved_half &&
      saved_half_pc == nc_recovery_target && saved_half_data == recovery_low_half_data));
  wire recovery_starts_uncache_half = !nc_recovery_second_page && target_fetched &&
    capture_half;
  wire recovery_starts_cacheable_half = !nc_recovery_second_page && target_fetched &&
    !s2_use_uncache && !s2_mmio && s2_pbmt == PBMT_PMA && s2_fetch_exception == 3'd0 &&
    !s1_flush && !saved_half && !backend_redirect_requested && (&nc_recovery_target[10:0]) &&
    output_fire && output_lanes == '0 && output_exception == 3'd0 &&
    s2_single_block_tail_half && s2_tail_half_pc == nc_recovery_target && s2_tail_half_data[1:0] == 2'b11;
  wire adjacent_s0_accept = s0_accept && s0_saved_half && s0_pc == recovery_next_page_pc &&
    s0_ftq == nc_recovery_ftq + 7'd1;
  wire cacheable_successor_seen = recovery_successor_accepted || s0_accept;
  wire cacheable_successor_matches = recovery_successor_accepted ? recovery_successor_matches : adjacent_s0_accept;
  wire adjacent_s1_transfer = s1_accept && s1_pc == recovery_next_page_pc &&
    s1_ftq == nc_recovery_ftq + 7'd1 && s1_saved_half &&
    s1_saved_half_pc == nc_recovery_target && s1_saved_half_data == s2_tail_half_data;
  wire cacheable_second_page_delivery = !s2_use_uncache && cacheable_stitch_checked &&
    output_fire && output_exception == 3'd0 && !output_rvc && output_offset == 5'd0 &&
    output_ftq == s2_ftq && output_foldpc == fold_pc(nc_recovery_target) &&
    output_instruction[15:0] == recovery_low_half_data;
  wire nc_plain_delivery = !nc_recovery_second_page &&
    ((cacheable_delivery_checked && s2_aligned_lane_pc == nc_recovery_target) ||
     (qualified_uncache_delivery && uncache_pc == nc_recovery_target));
  wire [3:0] nc_recovered_pages = nc_recovery == WAIT_NC_TARGET_S2 && target_fetched &&
    !flush && !backend_redirect_requested ? {
      nc_recovery_second_page && recovery_cacheable_low_half && cacheable_second_page_delivery,
      nc_recovery_second_page && recovery_cacheable_low_half && uncache_stitch_delivered,
      nc_recovery_second_page && !recovery_cacheable_low_half && cacheable_second_page_delivery,
      nc_recovery_second_page && !recovery_cacheable_low_half && cross_page_delivery
    } : 4'b0;
  wire [54:0] nc_enqueue_payload = {output_ftq, output_foldpc, output_offset, output_rvc, output_instruction};
  wire nc_first_enqueue = !nc_target_enqueued && output_fire && (|output_lanes);
  wire nc_target_enqueue_matches = output_ftq == nc_recovery_ftq && output_exception == 3'd0 &&
    output_foldpc == fold_pc(nc_recovery_target) && !$isunknown(nc_enqueue_payload) &&
    (|(output_lanes & aligned_output_lane)) &&
    ((|nc_recovered_pages) || (nc_recovery == WAIT_NC_TARGET_S2 && target_fetched && nc_plain_delivery));
  wire nc_first_backend = !nc_target_accepted && backend_accepts;
  wire nc_target_backend_matches = nc_target_enqueued && backend_first_valid && !backend_first_fault &&
    backend_first == nc_target_payload;
  // checked_response already requires the matching A/D sequence, including a resend if needed.
  wire nc_old_entry_returns = !nc_entry_drained && preceding_canceled_response &&
    entry_owner == nc_canceled_owner && entry_matches_paddr && entry_state == ENTRY_IDLE &&
    !entry_response && !entry_resending && !a_valid;
  wire nc_cleared_after_flush = !s2_valid && unit_state == UNIT_IDLE && !unit_resp &&
    !entry_req_valid && !output_valid && !output_fire && !wb_uncache_valid && !s0_saved_half;
  wire nc_cancel_invalid = (!nc_target_enqueued && nc_recovery == NO_NC_RECOVERY) ||
    (nc_check_clear && (nc_cleared_after_flush !== 1'b1 ||
      (!nc_ibuffer_flushed && ibuffer_flush !== 1'b1))) ||
    (ibuffer_flush && nc_ibuffer_flushed) ||
    (!nc_entry_drained && (unit_resp !== 1'b0 || wb_uncache_valid !== 1'b0)) ||
    ((nc_first_enqueue || nc_first_backend) && (!nc_ibuffer_flushed || ibuffer_flush)) ||
    (nc_first_enqueue && nc_target_enqueue_matches !== 1'b1) ||
    (nc_first_backend && nc_target_backend_matches !== 1'b1);
  wire nc_target_recovered = nc_cancel_active && !flush && !backend_redirect_requested &&
    nc_cancel_invalid === 1'b0 && (nc_entry_drained || nc_old_entry_returns) &&
    (nc_target_accepted || (nc_first_backend && nc_target_backend_matches));
  typedef enum logic [1:0] {
    UNCACHE_SINGLE_BEAT, UNCACHE_RESEND_BEAT, UNCACHE_NEXT_LINE, UNCACHE_NEXT_PAGE
  } uncache_shape_e;
  wire uncache_shape_e deliver_shape = second_page_matches ? UNCACHE_NEXT_PAGE :
    !owned_second_beat_completed ? UNCACHE_SINGLE_BEAT :
    (&owner_half_paddr[4:0]) ? UNCACHE_NEXT_LINE : UNCACHE_RESEND_BEAT;
  wire canceled_clean_result = flushed_registered_response && owned_result_shape &&
    unit_exception == 3'd0 && !unit_need_resend;
  wire [1:0] result_redirects = {ifu_backend_redirect, checker_redirect};
  wire recovery_redirect = flush && (|result_redirects);
  wire redirect_is_checker = !ifu_backend_redirect;
  wire [49:0] redirect_target = ifu_backend_redirect ? backend_target : checker_target;
  wire entry_accept_during_flush = entry_accept && flush && owner_matches_s2;
  wire ordered_send_cleared = send_recovery_state == WAIT_SEND_CLEAR && !flush &&
    !s2_valid && unit_state == UNIT_IDLE && !unit_resp && !entry_req_valid && !output_valid && !output_fire &&
    (!send_recovery_needs_drain || (entry_state == ENTRY_SEND_A && entry_canceled && entry_owner_valid &&
      entry_matches_paddr && {entry_owner.pc, entry_owner.ftq} == canceled_send_identity));
  wire ordered_send_target_s0 = s0_accept && !s0_saved_half && s0_pc == send_recovery_target &&
    {s0_pc, s0_ftq} != canceled_send_identity;
  wire ordered_send_target_delivered = send_recovery_state == WAIT_SEND_TARGET_DELIVERY &&
    s2_pc == send_recovery_target && s2_ftq == send_recovery_ftq && !ibuffer_flush &&
    (cacheable_delivery_checked || (qualified_uncache_delivery && sequential_wb));
  wire ordered_send_drain_done = old_entry_drained && old_d_completed;
  wire ordered_send_drain_invalid = send_recovery_needs_drain &&
    (!recovery_pending || old_owner_delivers || (preceding_canceled_response && unit_resp));
  wire ordered_send_recovery_done = !flush && !backend_redirect_requested && !ibuffer_flush &&
    !ordered_send_drain_invalid &&
    ((ordered_send_target_delivered && (!send_recovery_needs_drain || ordered_send_drain_done)) ||
     (send_recovery_state == WAIT_SEND_DRAIN && ordered_send_drain_done));
  wire canceled_result_sample = canceled_clean_result && result_redirects != '0 &&
    (nc_ordering || device_ordering) && assembled_data == expected_assembled_data &&
    !$isunknown({result_redirects, device_ordering, deliver_shape, result_is_rvc, s2_predicted_taken});
  wire external_uncache_activity = entry_accept || a_fire || entry_response || unit_resp;
  wire s2_live_nc = s2_valid && s2_use_uncache && !s2_mmio && s2_pbmt == PBMT_NC &&
    s2_fetch_exception == 3'd0;
  wire nc_unit_accept = unit_accept && s2_live_nc;
  wire [6:0] s1_checker_distance = s1_ftq - checker_ftq;
  wire [6:0] s2_checker_distance = s2_ftq - checker_ftq;
  wire checker_cancels_s2_nc = s2_live_nc && flush &&
    (s2_checker_distance inside {[7'd1:7'd63]});
  wire checker_cancels_s1_nc = s1_live_nc && s1_flush &&
    (s1_checker_distance inside {[7'd1:7'd63]});
  wire [49:0] checker_expected_target = wb_ras_action == 2'd1 ? wb_ras_top : checker_target;
  wire [103:0] checker_canceled_nc = checker_cancels_s2_nc ? {s2_ftq, s2_pc, s2_half_paddr} :
    {s1_ftq, s1_pc, s1_half_paddr};
  wire checker_cancels_nc = checker_redirect && !bpu_redirect_valid &&
    // A fresh S2 NC request fires immediately when the unit is idle.
    !unit_busy && (checker_cancels_s2_nc ? nc_unit_accept : (checker_cancels_s1_nc && !unit_accept)) &&
    unit_state == UNIT_IDLE && entry_state == ENTRY_IDLE && !external_uncache_activity &&
    !entry_req_valid && !a_valid && (!checker_cancels_s2_nc || !output_fire) &&
    !$isunknown({checker_ftq, checker_expected_target, checker_canceled_nc});
  wire [6:0] race_restart_ftq = race_checker_ftq + 7'd1;
  wire checker_restarts_ftq = bpu_redirect_valid && ftq_applies_ifu_redirect &&
    ftq_redirect_src == race_checker_ftq && ftq_redirect_restart == race_restart_ftq &&
    bpu_redirect_target == race_target;
  wire checker_old_nc_remains = (s1_live_nc && s1_ftq == race_old_ftq && s1_pc == race_old_pc) ||
    (s2_live_nc && s2_ftq == race_old_ftq && s2_pc == race_old_pc);
  wire checker_new_nc_in_s2 = s2_live_nc && s2_pc == race_target && s2_ftq == race_restart_ftq &&
    !$isunknown(s2_half_paddr) &&
    {s2_ftq, s2_pc, s2_half_paddr} != {race_old_ftq, race_old_pc, race_old_paddr};
  wire checker_new_nc_delivered = qualified_uncache_delivery && checker_new_nc_in_s2 &&
    s2_half_paddr == race_new_paddr;
  wire old_nc_delivery = output_fire && output_ftq == race_old_ftq &&
    output_foldpc == fold_pc(race_old_pc) &&
    !(checker_race == RACE_TARGET_ACCEPTED && checker_new_nc_delivered);
  wire checker_race_recovers = checker_race == RACE_TARGET_ACCEPTED &&
    !backend_redirect_requested && !ifu_backend_redirect && !checker_redirect && !bpu_redirect_valid &&
    !ibuffer_flush && checker_new_nc_delivered;

  always_ff @(posedge clock) begin
    previous_ibuffer_empty <= ibuffer_empty;
    if (reset) begin
      preceding_unit_accept <= 1'b0;
      previous_unit_state <= UNIT_IDLE;
      nc_request_active <= 1'b0;
      preceding_entry_response <= 1'b0;
      preceding_quiet_unit_idle <= 1'b0;
      preceding_entry_issue <= 1'b0;
      preceding_a_accept <= 1'b0;
      preceding_commit_hold <= '0;
      preceding_first_release <= 1'b0;
      preceding_empty_release <= 1'b0;
      preceding_ordered_release <= 1'b0;
      preceding_commit_cancel <= 1'b0;
      released_commit_stalled <= 1'b0;
      nc_serialization_valid <= 1'b0;
      nc_saw_upstream_blocked <= 1'b0;
      preceding_nc_serialized <= 1'b0;
    end else begin
      preceding_unit_accept <= verified_unit_accept;
      previous_unit_state <= unit_state;
      preceding_entry_response <= !flush && unit_state == UNIT_WAIT_RESP && entry_response;
      if (flush) nc_request_active <= 1'b0;
      else if (nc_request_accept) nc_request_active <= 1'b1;
      else if (unit_resp) nc_request_active <= 1'b0;
      preceding_quiet_unit_idle <= quiet_unit_idle;
      preceding_entry_issue <= owned_entry_issue;
      preceding_a_accept <= correct_owned_a && a_ready;
      preceding_commit_hold <= commit_hold_reason;
      preceding_first_release <= quiet_commit_wait && is_first_instr && !pipeline_empty && pipeline_empty_matches;
      preceding_empty_release <= quiet_commit_wait && !is_first_instr && pipeline_empty && pipeline_empty_matches;
      preceding_ordered_release <= permits_ordered_release;
      preceding_commit_cancel <= cancels_ordered_commit_wait;

      if (release_stalled_now) released_commit_stalled <= 1'b1;
      else if (released_commit_stalled &&
               (unit_accept || entry_accept ||
                (owned_send_phase && !a_valid && entry_req_valid == ibuffer_ready) !== 1'b1))
        released_commit_stalled <= 1'b0;

      if (flush || backend_redirect_requested || unit_resp || output_fire) nc_serialization_valid <= 1'b0;
      else if (unit_accept) nc_serialization_valid <= verified_unit_accept && !s2_mmio && s2_pbmt == PBMT_NC;
      else if (nc_blocks_upstream !== 1'b1) nc_serialization_valid <= 1'b0;

      if (unit_accept || flush || backend_redirect_requested) nc_saw_upstream_blocked <= 1'b0;
      else if (nc_blocks_upstream) nc_saw_upstream_blocked <= 1'b1;

      if (flush || backend_redirect_requested || unit_accept) preceding_nc_serialized <= 1'b0;
      else if (output_fire)
        preceding_nc_serialized <= nc_delivery_checked && nc_serialization_valid && nc_saw_upstream_blocked;
    end
  end

  covergroup frontend_ifu_uncache_request_cg with function sample(
    logic ordered_wait, logic nc_send, logic quiet_wait, logic [2:0] hold_reason,
    logic first_release, logic empty_release, logic canceled, logic ordered_ready, logic nc_ready,
    logic send_stalled, logic empty_release_stalled, logic released_stall_progress, logic nc_before_empty, logic nc_busy,
    logic ordered_entry_wait, logic nc_entry_wait, logic ordered_a_wait, logic nc_a_wait,
    logic ordered_no_d, logic a_stall, logic a_stable, logic nc_a_accept, logic nc_serialized);
    option.per_instance = 1;

    accepted_request_cp: coverpoint {ordered_wait, nc_send} {
      bins ordered_request_enters_commit_wait = {2'b10};
      bins nc_request_enters_send_directly = {2'b01};
    }
    commit_hold_cp: coverpoint hold_reason {
      bins backend_busy_keeps_commit_wait = {3'b001, 3'b101};
      bins ibuffer_busy_keeps_commit_wait = {3'b010};
      bins backend_and_ibuffer_busy_keep_commit_wait = {3'b011};
      bins previous_ibuffer_busy_keeps_commit_wait = {3'b100};
    }
    quiet_commit_wait_cp: coverpoint quiet_wait {
      bins commit_wait_suppresses_entry_and_tl_requests = {1'b1};
    }
    commit_release_cp: coverpoint {first_release, empty_release} {
      bins first_instruction_releases_before_pipeline_empty = {2'b10};
      bins nonfirst_instruction_releases_after_pipeline_empty = {2'b01};
    }
    commit_cancel_cp: coverpoint canceled {
      bins flush_clears_waiting_owner_before_entry_issue = {1'b1};
    }
    send_req_cp: coverpoint {ordered_ready, nc_ready, send_stalled} {
      bins ordered_send_asserts_entry_valid_when_ibuffer_ready = {3'b100};
      bins nc_send_asserts_entry_valid_when_ibuffer_ready = {3'b010};
      bins ibuffer_backpressure_suppresses_entry_valid = {3'b001};
    }
    released_but_stalled_cp: coverpoint {empty_release_stalled, released_stall_progress} {
      bins commit_releases_while_ibuffer_backpressure_delays_entry = {2'b10};
      bins ibuffer_ready_after_commit_stall_allows_owned_entry_accept = {2'b01};
    }
    nc_nonempty_issue_cp: coverpoint nc_before_empty {
      bins nc_entry_accepts_with_backend_or_ibuffer_nonempty = {1'b1};
    }
    nc_busy_cp: coverpoint nc_busy {
      bins active_nc_request_blocks_upstream = {1'b1};
    }
    entry_wait_cp: coverpoint {ordered_entry_wait, nc_entry_wait} {
      bins ordered_entry_accept_blocks_upstream_in_wait_resp = {2'b10};
      bins nc_entry_accept_blocks_upstream_in_wait_resp = {2'b01};
    }
    a_to_d_wait_cp: coverpoint {ordered_a_wait, nc_a_wait} {
      bins ordered_tl_a_accept_enters_wait_d = {2'b10};
      bins nc_tl_a_accept_enters_wait_d = {2'b01};
    }
    no_d_cp: coverpoint ordered_no_d {
      bins ordered_entry_remains_in_wait_d_without_grant = {1'b1};
    }
    a_stall_cp: coverpoint a_stall {
      bins owned_tl_a_stalls = {1'b1};
    }
    a_stable_cp: coverpoint a_stable {
      bins same_owner_keeps_address_pc_and_metadata_across_a_stall = {1'b1};
    }
    nc_a_release_cp: coverpoint nc_a_accept {
      bins nc_tl_a_accepts_after_continuous_stable_stall = {1'b1};
    }
    nc_consecutive_cp: coverpoint nc_serialized {
      bins nc_successor_enters_idle_after_previous_blocked_and_delivered = {1'b1};
    }
  endgroup

  frontend_ifu_uncache_request_cg request_cov = new;

  always @(posedge clock) begin
    if (!reset)
      request_cov.sample(accepted_ordered_wait, accepted_nc_send, quiet_commit_wait, commit_hold_verified,
        commit_first_release, commit_empty_release, commit_wait_canceled, send_with_ready && device_ordering,
        send_with_ready && nc_ordering, send_with_stall, release_stalled_now, release_stall_completes,
        nc_send_before_empty, nc_blocks_upstream, owned_entry_wait && device_ordering, owned_entry_wait && nc_ordering,
        owned_a_enters_wait_d && device_ordering, owned_a_enters_wait_d && nc_ordering, ordered_wait_without_d,
        owned_a_stall, stable_owned_a_stall, stable_owned_a_accept && nc_ordering, nc_serializes_next_request);
  end

  // IBuffer backpressure gates SEND before the entry accepts the request.
  // Carry that stall through the registered response of this owner only.
  always_ff @(posedge clock) begin
    if (reset || flush || ibuffer_flush || backend_redirect_requested ||
        unit_accept || unit_resp || !owner_matches_s2)
      send_was_stalled <= 1'b0;
    else if (send_with_stall)
      send_was_stalled <= 1'b1;
  end

  always_ff @(posedge clock) begin
    previous_ibuffer_occupancy <= ibuffer_occupancy;
    if (reset) begin
      ibuffer_reservation_active <= 1'b0;
      page_tail_response_without_ibuffer_ready_count <= '0;
    end else begin
      // IBuffer uses a strict comparison for next cycle's ready.
      if (flush || ibuffer_flush || backend_redirect_requested || unit_accept || unit_resp)
        ibuffer_reservation_active <= 1'b0;
      else if (entry_accept)
        ibuffer_reservation_active <= owner_matches_s2 && unit_state == UNIT_SEND &&
          entry_half_paddr == owner_half_paddr && ibuffer_ready && !output_fire &&
          ibuffer_predicted_enqueues == 6'd1 && ibuffer_occupancy <= IBUFFER_CAPACITY - 6'd2;
      else if (ibuffer_reservation_active &&
               !(reservation_matches_owner && ibuffer_ready && !output_fire && ibuffer_predicted_enqueues == 6'd1))
        ibuffer_reservation_active <= 1'b0;

      if (response_without_ibuffer_ready && unit_need_resend)
        page_tail_response_without_ibuffer_ready_count <= page_tail_response_without_ibuffer_ready_count + 1'b1;
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      nc_recovery <= NO_NC_RECOVERY;
      nc_recovery_second_page <= 1'b0;
      recovery_cacheable_low_half <= 1'b0;
      recovery_successor_accepted <= 1'b0;
      previous_cacheable_delivery <= 1'b0;
      previous_nc_delivery <= 1'b0;
      previous_ordered_delivery <= 1'b0;
      previous_nc_region_valid <= 1'b0;
    end else begin
      if (flush || ibuffer_flush || backend_redirect_requested || capture_half) begin
        previous_cacheable_delivery <= 1'b0;
        previous_nc_delivery <= 1'b0;
        previous_ordered_delivery <= 1'b0;
        previous_nc_region_valid <= 1'b0;
      end else if (output_fire) begin
        previous_cacheable_delivery <= cacheable_delivery_checked;
        previous_nc_delivery <= nc_sequential_delivery;
        previous_ordered_delivery <= ordered_sequential_delivery;
        previous_nc_region_valid <= nc_sequential_delivery && current_region_matches_s2;
        if (nc_sequential_delivery || ordered_sequential_delivery) begin
          previous_uncache_target <= wb_target;
          previous_uncache_successor_ftq <= wb_ftq + 7'd1;
          previous_uncache_rvc <= result_is_rvc;
        end
        if (nc_sequential_delivery) begin
          previous_nc_phys_page <= s2_half_paddr[46:11];
          previous_nc_region <= region_s2;
        end
      end else if (s2_valid && !uncache_successor) begin
        previous_nc_delivery <= 1'b0;
        previous_ordered_delivery <= 1'b0;
        previous_nc_region_valid <= 1'b0;
      end

      if (flush) begin
        nc_recovery <= NO_NC_RECOVERY;
        nc_recovery_second_page <= 1'b0;
        recovery_cacheable_low_half <= 1'b0;
        recovery_successor_accepted <= 1'b0;
        if (backend_cancels_nc) begin
          nc_recovery <= WAIT_NC_TARGET;
          nc_recovery_target <= backend_target;
          nc_recovery_ftq <= backend_restart_ftq;
        end
      end else if (nc_recovery == WAIT_NC_TARGET) begin
        if (s1_flush || output_fire) nc_recovery <= NO_NC_RECOVERY;
        else if (s0_accept) begin
          nc_recovery_ftq <= s0_ftq;
          nc_recovery <= s0_pc == nc_fetch_pc &&
            (nc_recovery_second_page ? (recovery_half_owned && s0_saved_half &&
              s0_ftq == recovery_next_ftq) : (!s0_saved_half && s0_ftq == nc_recovery_ftq)) ?
            WAIT_NC_TARGET_S1 : NO_NC_RECOVERY;
        end
      end else if (nc_recovery == WAIT_NC_TARGET_S1) begin
        if (s1_flush || output_fire) nc_recovery <= NO_NC_RECOVERY;
        else if (s1_accept) begin
          nc_recovery <= s1_pc == nc_fetch_pc && s1_ftq == nc_recovery_ftq &&
            (!nc_recovery_second_page || (recovery_half_owned && s1_saved_half &&
              s1_saved_half_pc == nc_recovery_target && s1_saved_half_data == recovery_low_half_data)) ?
            WAIT_NC_TARGET_S2 : NO_NC_RECOVERY;
          if (!nc_recovery_second_page) begin
            recovery_successor_accepted <= s0_accept;
            recovery_successor_matches <= adjacent_s0_accept;
          end
        end
      end else if (nc_recovery == WAIT_NC_TARGET_S2) begin
        if (recovery_starts_uncache_half) begin
          nc_recovery_second_page <= 1'b1;
          nc_recovery_first_ftq <= nc_recovery_ftq;
          recovery_low_half_data <= unit_data[15:0];
          nc_recovery <= WAIT_NC_TARGET;
        end else if (recovery_starts_cacheable_half) begin
          nc_recovery_second_page <= 1'b1;
          nc_recovery_first_ftq <= nc_recovery_ftq;
          recovery_cacheable_low_half <= 1'b1;
          recovery_low_half_data <= s2_tail_half_data;
          nc_recovery_ftq <= nc_recovery_ftq + 7'd1;
          if (!cacheable_successor_seen && !s1_accept)
            nc_recovery <= WAIT_NC_TARGET;
          else if (cacheable_successor_matches && (!s1_accept ||
              (recovery_successor_accepted && adjacent_s1_transfer)))
            nc_recovery <= s1_accept ? WAIT_NC_TARGET_S2 : WAIT_NC_TARGET_S1;
          else
            nc_recovery <= NO_NC_RECOVERY;
        end else if (target_fetched !== 1'b1 || s1_flush || output_fire || uncache_redirect) begin
          nc_recovery <= NO_NC_RECOVERY;
        end else if (!nc_recovery_second_page && !recovery_successor_accepted && s0_accept) begin
          recovery_successor_accepted <= 1'b1;
          recovery_successor_matches <= adjacent_s0_accept;
        end
      end
    end
  end

  always_ff @(posedge clock) begin
    if (reset || flush || backend_redirect_requested) begin
      nc_cancel_active <= !reset && backend_cancels_nc === 1'b1;
      nc_check_clear <= 1'b1;
      nc_ibuffer_flushed <= ibuffer_flush;
      nc_entry_drained <= !(nc_entry_matches || nc_entry_on_flush);
      nc_target_enqueued <= 1'b0;
      nc_target_accepted <= 1'b0;
      if (backend_cancels_nc) begin
        nc_canceled_owner <= ifu_owner;
        if (unit_resp) nc_cancel_phase <= NC_REGISTERED_RESULT;
        else if (nc_entry_on_flush) nc_cancel_phase <= NC_ENTRY_ON_FLUSH;
        else if (!nc_entry_matches) nc_cancel_phase <= NC_NOT_IN_ENTRY;
        else if (entry_resending) nc_cancel_phase <= NC_ENTRY_RESEND;
        else if (entry_state == ENTRY_SEND_A && !a_fire) nc_cancel_phase <= NC_ENTRY_WAIT_A;
        else nc_cancel_phase <= NC_ENTRY_WAIT_RETURN;
      end
    end else if (nc_cancel_active) begin
      if (nc_cancel_invalid !== 1'b0 || nc_target_recovered) nc_cancel_active <= 1'b0;
      nc_check_clear <= 1'b0;
      if (ibuffer_flush) nc_ibuffer_flushed <= 1'b1;
      if (nc_old_entry_returns) nc_entry_drained <= 1'b1;
      if (nc_first_enqueue && nc_target_enqueue_matches) begin
        nc_target_enqueued <= 1'b1;
        nc_target_payload <= nc_enqueue_payload;
      end
      if (nc_first_backend && nc_target_backend_matches) nc_target_accepted <= 1'b1;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || ordered_restart_canceled) begin
      ordered_restart <= NO_ORDERED_RESTART;
    end else if (ordered_restart_starts) begin
      ordered_restart <= WAIT_ORDERED_FTQ;
      ordered_restart_src <= wb_ftq;
      ordered_restart_target <= ordered_restart_expected_pc;
      ordered_restart_rvc <= result_is_rvc;
      ordered_restart_uses_ras <= ordered_restart_ret && ordered_restart_expected_pc != wb_target;
    end else if (ordered_restart == WAIT_ORDERED_FTQ) begin
      ordered_restart <= ordered_ftq_restart_matches && !s0_accept ? WAIT_ORDERED_S0 : NO_ORDERED_RESTART;
    end else if (s0_accept || bpu_redirect_valid || wb_uncache_valid) begin
      ordered_restart <= NO_ORDERED_RESTART;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || flush || backend_redirect_requested || entry_accept || entry_response)
      ordered_a_stall_accepted <= 1'b0;
    else if (ordered_stalled_a_accept)
      ordered_a_stall_accepted <= 1'b1;
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      s1_pmp_only_deny <= 1'b0;
      s2_pmp_deny_valid <= 1'b0;
      s1_tail_sram_pending <= 1'b0;
      s1_rvi_half_checked <= 1'b0;
      s2_rvi_half_checked <= 1'b0;
      region_s1_valid <= 1'b0;
      region_s2_valid <= 1'b0;
      a_stall_state <= NO_A_STALL;
      stalled_a_context_change_count <= '0;
      canceled_half_pending <= 1'b0;
      canceled_half_cleared <= 1'b0;
      seen_second_page_faults <= '0;
    end else begin
      if (s1_flush) s1_pmp_only_deny <= 1'b0;
      else if (s0_accept) begin
        s1_pmp_only_deny <= pmp_only_deny_at_s0_accept && !$isunknown({s0_pc, s0_ftq});
        s1_pmp_owner <= {s0_pc, s0_ftq};
      end else if (s1_accept) s1_pmp_only_deny <= 1'b0;

      if (flush) s2_pmp_deny_valid <= 1'b0;
      else if (s1_accept) begin
        s2_pmp_deny_valid <= s1_pmp_only_deny && s1_pmp_owner == {s1_pc, s1_ftq};
        s2_pmp_owner <= s1_pmp_owner;
      end else if (output_fire) s2_pmp_deny_valid <= 1'b0;

      // ECC reports the SRAM result on the first IFU S1 edge.
      s1_tail_sram_pending <= !s1_flush && s0_accept && pmp_only_deny_at_s0_accept &&
        s0_tail_sram_hit && !s0_saved_half && (&s0_pc[10:0]) &&
        !$isunknown(s0_tail_sram_halfword) && s0_tail_sram_halfword[1:0] == 2'b11;
      if (s1_flush || s0_accept || s1_accept) s1_rvi_half_checked <= 1'b0;
      else if (s1_rvi_half_checked_now) s1_rvi_half_checked <= 1'b1;
      if (s0_accept) s1_rvi_halfword <= s0_tail_sram_halfword;

      if (flush) s2_rvi_half_checked <= 1'b0;
      else if (s1_accept) begin
        s2_rvi_half_checked <= s1_pmp_only_deny && s1_pmp_owner == {s1_pc, s1_ftq} &&
          (s1_rvi_half_checked || s1_rvi_half_checked_now);
        s2_rvi_halfword <= s1_rvi_halfword;
      end else if (output_fire) s2_rvi_half_checked <= 1'b0;

      if (s1_flush) region_s1_valid <= 1'b0;
      else if (s0_accept) begin
        region_s1_valid <= region_at_s0_valid && !$isunknown({s0_pc, s0_ftq, region_mmio,
          region_pbmt, region_half_paddr, region_pmp, region_pma, protection_generation});
        region_s1 <= {{s0_pc, s0_ftq, region_mmio, region_pbmt}, region_half_paddr,
          region_pmp, region_pma, protection_generation};
      end else if (s1_accept) region_s1_valid <= 1'b0;

      if (flush) region_s2_valid <= 1'b0;
      else if (s1_accept) begin
        region_s2_valid <= region_s1_valid && region_s1.owner.pc == s1_pc && region_s1.owner.ftq == s1_ftq;
        region_s2 <= region_s1;
      end else if (output_fire || capture_half) region_s2_valid <= 1'b0;

      if (flush || backend_redirect_requested || !a_valid || entry_state != ENTRY_SEND_A) begin
        a_stall_state <= NO_A_STALL;
      end else if (a_stall_state == NO_A_STALL) begin
        if (!a_ready) begin
          a_stall_state <= owned_a_stall === 1'b1 ? FIRST_A_STALL : INVALID_A_STALL;
          stalled_a_resending <= entry_resending;
          stalled_a_owner <= ifu_owner;
          stalled_a_half_paddr <= owner_half_paddr;
        end
      end else begin
        if (a_ready) a_stall_state <= NO_A_STALL;
        else if (a_stall_state != INVALID_A_STALL)
          a_stall_state <= stable_owned_a_stall === 1'b1 ? REPEATED_A_STALL : INVALID_A_STALL;
        if (a_stall_state != INVALID_A_STALL && (correct_owned_a && same_stalled_a) !== 1'b1)
          stalled_a_context_change_count <= stalled_a_context_change_count + 1'b1;
      end

      if (cancels_page_tail_half) begin
        canceled_half_pending <= 1'b1;
        canceled_half_cleared <= 1'b0;
        canceled_half_ordered <= half_ordered;
        canceled_half_foldpc <= fold_pc(half_pc);
        canceled_half_ftq <= s2_ftq;
      end else if (canceled_half_pending) begin
        if (!canceled_half_cleared) canceled_half_cleared <= canceled_half_is_cleared;
        if (canceled_half_delivers || preceding_canceled_response || entry_accept ||
            (!canceled_half_cleared && canceled_half_is_cleared !== 1'b1))
          canceled_half_pending <= 1'b0;
      end

      if (cross_page_fault_delivery)
        seen_second_page_faults <= seen_second_page_faults | second_page_fault_kind;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || backend_redirect_requested || ifu_backend_redirect || ibuffer_flush) begin
      checker_race <= RACE_IDLE;
    end else if (checker_cancels_nc) begin
      checker_race <= RACE_WAIT_FTQ;
      race_checker_ftq <= checker_ftq;
      race_target <= checker_expected_target;
      {race_old_ftq, race_old_pc, race_old_paddr} <= checker_canceled_nc;
      race_canceled_at_issue <= checker_cancels_s2_nc;
    end else if (checker_redirect || old_nc_delivery || flush) begin
      checker_race <= RACE_IDLE;
    end else if (checker_race == RACE_WAIT_FTQ) begin
      checker_race <= checker_restarts_ftq && !checker_old_nc_remains && !s0_accept &&
        !unit_accept && !external_uncache_activity && !entry_req_valid && !a_valid &&
        unit_state == UNIT_IDLE && entry_state == ENTRY_IDLE ? RACE_WAIT_S0 : RACE_IDLE;
    end else if (bpu_redirect_valid) begin
      checker_race <= RACE_IDLE;
    end else if (checker_race == RACE_WAIT_S0 || checker_race == RACE_WAIT_TARGET) begin
      if (external_uncache_activity || entry_req_valid || a_valid ||
          unit_state != UNIT_IDLE || entry_state != ENTRY_IDLE) begin
        checker_race <= RACE_IDLE;
      end else if (checker_race == RACE_WAIT_S0) begin
        if (unit_accept) checker_race <= RACE_IDLE;
        else if (s0_accept)
          checker_race <= s0_pc == race_target && s0_ftq == race_restart_ftq ?
            RACE_WAIT_TARGET : RACE_IDLE;
      end else if (unit_accept) begin
        checker_race <= nc_unit_accept && checker_new_nc_in_s2 ? RACE_TARGET_ACCEPTED : RACE_IDLE;
        race_new_paddr <= s2_half_paddr;
      end
    end else if (checker_race == RACE_TARGET_ACCEPTED && (unit_accept || output_fire)) begin
      checker_race <= RACE_IDLE;
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      ifu_owner_valid <= 1'b0;
      entry_owner_valid <= 1'b0;
      entry_canceled <= 1'b0;
      canceled_wait_d <= 1'b0;
      canceled_resend <= 1'b0;
      canceled_ordered_wait_a <= 1'b0;
      canceled_ordered_a_completed <= 1'b0;
      preceding_canceled_response <= 1'b0;
      preceding_canceled_ordered_a_response <= 1'b0;
      preceding_canceled_resend_response <= 1'b0;
      preceding_owned_response <= 1'b0;
      preceding_registered_response <= 1'b0;
      preceding_registered_nc <= 1'b0;
      preceding_flushed_entry_response <= 1'b0;
      preceding_flushed_entry_nc <= 1'b0;
      preceding_ordered_checker_cancel <= 1'b0;
      preceding_checked_single_beat <= 1'b0;
      preceding_checked_resend <= 1'b0;
      preceding_checked_page_half <= 1'b0;
      preceding_checked_page_fault <= 1'b0;
      preceding_old_d <= 1'b0;
      old_d_completed <= 1'b0;
      old_entry_drained <= 1'b0;
      old_resend_drained <= 1'b0;
      recovery_pending <= 1'b0;
      recovery_wait_a <= 1'b0;
      recovery_wait_d <= 1'b0;
      recovery_resend <= 1'b0;
      recovery_resend_age <= '0;
      canceled_resend_old_delivery_count <= '0;
      canceled_resend_second_d_error_count <= '0;
      canceled_resend_timeout_count <= '0;
      mixed_order_request_active <= 1'b0;
      mixed_order_commit_release <= 1'b0;
      previous_ordered_request_valid <= 1'b0;
      entry_second_beat <= 1'b0;
      owned_second_beat_completed <= 1'b0;
      entry_matches_paddr <= 1'b0;
      owned_first_a <= 1'b0;
      waited_for_commit <= 1'b0;
      ordered_commit_released <= 1'b0;
      half_pending <= 1'b0;
      check_atomic_half_next_cycle <= 1'b0;
      atomic_half_recorded <= 1'b0;
      half_commit_released <= 1'b0;
      no_commit_for_saved_half <= 1'b0;
      ordered_second_page_issued <= 1'b0;
      preceding_page_tail_rvc <= 1'b0;
      preceding_cross_page_delivery <= 1'b0;
      second_page_accepted <= 1'b0;
    end else begin
      preceding_owned_response <= response_owned;
      preceding_registered_response <= accepts_owned_late_response;
      preceding_registered_nc <= nc_ordering;
      preceding_flushed_entry_response <= checked_response_for_ifu && flush &&
        (device_ordering || nc_ordering) && !output_valid && !output_fire;
      preceding_flushed_entry_nc <= nc_ordering;
      preceding_ordered_checker_cancel <= ordered_checker_cancel;
      preceding_checked_single_beat <= response_owned && entry_checked_single_beat;
      preceding_checked_resend <= response_owned && entry_checked_resend;
      preceding_checked_page_half <= response_owned && entry_checked_page_half;
      preceding_checked_page_fault <= response_owned && entry_checked_page_fault &&
        !entry_req_valid && !a_valid;
      if (response_owned) begin
        checked_entry_data <= entry_response_data;
        checked_entry_exception <= entry_response_denied ? 3'd3 : entry_response_corrupt ? 3'd5 : 3'd0;
        checked_entry_need_resend <= entry_response_need_resend;
      end
      preceding_canceled_response <= response_canceled && entry_response_checked;
      preceding_canceled_ordered_a_response <= response_canceled && entry_response_checked &&
        canceled_ordered_a_completed;
      preceding_canceled_resend_response <= response_canceled && entry_checked_resend &&
        !entry_response_corrupt && !entry_response_denied;
      preceding_old_d <= late_canceled_d;

      if (flush || (output_fire && owner_matches_s2) || capture_half)
        ifu_owner_valid <= 1'b0;
      else if (unit_accept) begin
        ifu_owner_valid <= !$isunknown({s2_pc, s2_ftq, s2_mmio, s2_pbmt, s2_half_paddr});
        ifu_owner <= {s2_pc, s2_ftq, s2_mmio, s2_pbmt};
        owner_half_paddr <= s2_half_paddr;
      end

      if (entry_accept) begin
        entry_owner_valid <= owner_matches_s2;
        entry_owner <= ifu_owner;
        entry_matches_paddr <= entry_half_paddr == owner_half_paddr &&
          !$isunknown(entry_half_paddr);
        entry_canceled <= flush;
        canceled_wait_d <= 1'b0;
        canceled_resend <= 1'b0;
        canceled_ordered_wait_a <= ordered_entry_accept_on_flush;
        canceled_ordered_a_completed <= 1'b0;
        entry_second_beat <= 1'b0;
      end else if (entry_response) begin
        entry_owner_valid <= 1'b0;
      end else if (flush && entry_owner_valid && !entry_canceled) begin
        entry_canceled <= 1'b1;
        canceled_wait_d <= entry_state == ENTRY_WAIT_D;
        canceled_resend <= entry_resending;
        canceled_ordered_wait_a <= cancels_ordered_wait_a;
      end
      if (late_canceled_ordered_a) canceled_ordered_a_completed <= 1'b1;
      if (entry_owner_valid && entry_resending && entry_d_fire)
        entry_second_beat <= 1'b1;
      if (unit_accept || flush)
        owned_second_beat_completed <= 1'b0;
      else if (response_owned)
        owned_second_beat_completed <= entry_second_beat;

      if (recovery_redirect && ((entry_owner_valid && !entry_canceled) || entry_accept_during_flush)) begin
        recovery_pending <= !(output_fire && (|output_lanes) && s2_pc == ifu_owner.pc &&
          s2_ftq == ifu_owner.ftq && output_ftq == ifu_owner.ftq);
        recovery_wait_a <= cancels_ordered_wait_a || ordered_entry_accept_on_flush;
        recovery_wait_d <= entry_owner_valid && entry_state == ENTRY_WAIT_D && !entry_resending;
        recovery_resend <= entry_owner_valid && entry_resending && !(late_canceled_d && entry_d_error);
        if (entry_resending && late_canceled_d && entry_d_error)
          canceled_resend_second_d_error_count <= canceled_resend_second_d_error_count + 1'b1;
        recovery_resend_age <= '0;
        recovery_is_checker <= redirect_is_checker;
        recovery_target <= redirect_target;
        canceled_owner <= entry_accept_during_flush ? ifu_owner : entry_owner;
        canceled_output_foldpc <= fold_pc(uncache_pc);
        old_entry_drained <= 1'b0;
        old_resend_drained <= 1'b0;
        old_d_completed <= 1'b0;
      end else if ((recovery_redirect &&
                    (redirect_target != recovery_target || redirect_is_checker != recovery_is_checker)) ||
                   recovered_owner) begin
        recovery_pending <= 1'b0;
        recovery_resend <= 1'b0;
      end else begin
        if (preceding_old_d) old_d_completed <= 1'b1;
        if (recovery_wait_a ? canceled_ordered_a_drains_without_delivery :
            (preceding_canceled_response && !unit_resp)) old_entry_drained <= 1'b1;
        if (canceled_resend_released) old_resend_drained <= 1'b1;
        if (recovery_pending && (old_owner_delivers || (preceding_canceled_response && unit_resp)))
          recovery_pending <= 1'b0;
        if (recovery_pending && recovery_resend) begin
          if (old_owner_delivers) begin
            canceled_resend_old_delivery_count <= canceled_resend_old_delivery_count + 1'b1;
            recovery_resend <= 1'b0;
          end else if (late_canceled_d && entry_resending && entry_d_error &&
              entry_owner == canceled_owner) begin
            canceled_resend_second_d_error_count <= canceled_resend_second_d_error_count + 1'b1;
            recovery_resend <= 1'b0;
          end else if (recovery_resend_age == 10'd512) begin
            canceled_resend_timeout_count <= canceled_resend_timeout_count + 1'b1;
            recovery_resend <= 1'b0;
          end else begin
            recovery_resend_age <= recovery_resend_age + 1'b1;
          end
        end
      end

      if (unit_accept || flush || capture_half || (output_fire && owner_matches_s2)) begin
        owned_first_a <= 1'b0;
        waited_for_commit <= 1'b0;
        ordered_commit_released <= 1'b0;
      end else if (owner_matches_s2) begin
        if (owned_first_a_fire) owned_first_a <= 1'b1;
        if (unit_state == UNIT_WAIT_COMMIT) waited_for_commit <= 1'b1;
        if (preceding_ordered_release && owned_send_phase && !ibuffer_flush) ordered_commit_released <= 1'b1;
      end
      if (backend_redirect_requested || ibuffer_flush) ordered_commit_released <= 1'b0;
      if (flush || backend_redirect_requested) begin
        mixed_order_request_active <= 1'b0;
        previous_ordered_request_valid <= 1'b0;
      end else if (unit_accept) begin
        mixed_order_request_active <= starts_mixed_order_request;
        mixed_order_commit_release <= 1'b0;
        if (!starts_mixed_order_request) previous_ordered_request_valid <= 1'b0;
      end else if (mixed_order_request_active) begin
        if (unit_state == UNIT_WAIT_COMMIT && entry_state == ENTRY_IDLE && !entry_req_valid && !a_valid &&
            (pipeline_empty || is_first_instr)) mixed_order_commit_release <= 1'b1;
        if ((entry_accept && unit_state != UNIT_SEND) ||
            (unit_state == UNIT_WAIT_COMMIT && (entry_req_valid || a_valid || entry_state != ENTRY_IDLE)) ||
            unit_resp || capture_half) mixed_order_request_active <= 1'b0;
        if (mixed_order_delivery) begin
          previous_ordered_request_valid <= 1'b1;
          previous_ordered_request_mmio <= ifu_owner.mmio;
          previous_ordered_request_owner <= {ifu_owner.ftq, ifu_owner.pc};
        end
      end

      if (flush || ibuffer_flush) begin
        half_pending <= 1'b0;
        second_page_accepted <= 1'b0;
      end else if (capture_half) begin
        half_pending <= 1'b1;
        second_page_accepted <= 1'b0;
        half_pc <= uncache_pc;
        half_data <= unit_data[15:0];
        half_ftq <= ifu_owner.ftq;
        half_ordered <= device_ordering;
      end else if (half_pending) begin
        if (unit_accept) begin
          second_page_accepted <= second_page_unit_accept;
          half_pending <= second_page_unit_accept;
        end else if (output_fire || (s2_valid && !saved_half_next_page)) begin
          half_pending <= 1'b0;
          second_page_accepted <= 1'b0;
        end
      end
      if (flush || ibuffer_flush || backend_redirect_requested || !second_page_matches || entry_accept || output_fire)
        half_commit_released <= 1'b0;
      else if (ordered_half_release)
        half_commit_released <= 1'b1;
      if (flush || ibuffer_flush || backend_redirect_requested || output_fire) begin
        no_commit_for_saved_half <= 1'b0;
        ordered_second_page_issued <= 1'b0;
      end else if (capture_half) begin
        no_commit_for_saved_half <= device_ordering && no_commit_covers_half;
        ordered_second_page_issued <= 1'b0;
      end else if (half_pending) begin
        if (!no_commit_covers_half) no_commit_for_saved_half <= 1'b0;
        if (ordered_half_entry_accept) ordered_second_page_issued <= 1'b1;
      end
      check_atomic_half_next_cycle <= capture_half;
      if (flush || ibuffer_flush || capture_half) atomic_half_recorded <= 1'b0;
      else if (check_atomic_half_next_cycle) atomic_half_recorded <= atomic_half_saved;
      preceding_page_tail_rvc <= page_tail_rvc;
      if (page_tail_rvc) preceding_page_tail_rvc_ordered <= device_ordering;
      preceding_cross_page_delivery <= cross_page_delivery;
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      send_recovery_state <= NO_SEND_RECOVERY;
      send_recovery_needs_drain <= 1'b0;
    end else if (flush) begin
      send_recovery_state <= NO_SEND_RECOVERY;
      if (cancels_ordered_send && (!entry_accept || ordered_entry_accept_on_flush) &&
          !$isunknown({backend_target, ifu_owner.pc, ifu_owner.ftq})) begin
        send_recovery_state <= WAIT_SEND_CLEAR;
        send_recovery_needs_drain <= ordered_entry_accept_on_flush;
        send_recovery_target <= backend_target;
        canceled_send_identity <= {ifu_owner.pc, ifu_owner.ftq};
      end
    end else if (backend_redirect_requested || ordered_send_drain_invalid) begin
      send_recovery_state <= NO_SEND_RECOVERY;
    end else begin
      case (send_recovery_state)
        WAIT_SEND_CLEAR, WAIT_SEND_TARGET_S0: begin
          if (send_recovery_state == WAIT_SEND_CLEAR && ordered_send_cleared !== 1'b1)
            send_recovery_state <= NO_SEND_RECOVERY;
          else if (s0_accept) begin
            send_recovery_state <= ordered_send_target_s0 ? WAIT_SEND_TARGET_S1 : NO_SEND_RECOVERY;
            send_recovery_ftq <= s0_ftq;
          end else send_recovery_state <= WAIT_SEND_TARGET_S0;
        end
        WAIT_SEND_TARGET_S1: begin
          if (s1_flush || output_fire) send_recovery_state <= NO_SEND_RECOVERY;
          else if (s1_accept)
            send_recovery_state <= s1_pc == send_recovery_target && s1_ftq == send_recovery_ftq ?
              WAIT_SEND_TARGET_DELIVERY : NO_SEND_RECOVERY;
        end
        WAIT_SEND_TARGET_DELIVERY: begin
          if (output_fire)
            send_recovery_state <= ordered_send_target_delivered && send_recovery_needs_drain &&
              !ordered_send_drain_done ? WAIT_SEND_DRAIN : NO_SEND_RECOVERY;
          else if (s2_valid && (s2_pc != send_recovery_target || s2_ftq != send_recovery_ftq))
            send_recovery_state <= NO_SEND_RECOVERY;
        end
        WAIT_SEND_DRAIN: if (ordered_send_recovery_done) send_recovery_state <= NO_SEND_RECOVERY;
        default: begin end
      endcase
    end
  end

  covergroup frontend_mmio_owned_request_cg with function sample(
    bit a_stall, bit a_accepted_after_stall, bit entry_returned_after_stall,
    bit cancels_wait_d, bit cancels_commit_wait, bit resend_drained, bit half_drained,
    bit send_cleared, bit send_recovered, bit send_needs_drain
  );
    option.per_instance = 1;

    tl_a_stall_cp: coverpoint a_stall {
      bins ordered_entry_holds_tl_a_under_backpressure = {1'b1};
    }
    tl_a_after_stall_cp: coverpoint a_accepted_after_stall {
      bins same_ordered_a_payload_accepted_after_stall = {1'b1};
    }
    response_after_stall_cp: coverpoint entry_returned_after_stall {
      bins stalled_ordered_request_reaches_matching_response = {1'b1};
    }
    redirect_while_waiting_d_cp: coverpoint cancels_wait_d {
      bins backend_redirect_cancels_ordered_owner_awaiting_d = {1'b1};
    }
    redirect_in_wait_last_commit_cp: coverpoint cancels_commit_wait {
      bins backend_redirect_cancels_ordered_owner_awaiting_commit = {1'b1};
    }
    resend_flush_clears_state_cp: coverpoint resend_drained {
      bins canceled_ordered_resend_drains_and_releases_entry = {1'b1};
    }
    half_flush_clears_state_cp: coverpoint half_drained {
      bins canceled_ordered_low_half_clears_and_old_second_page_drains = {1'b1};
    }
    canceled_send_cp: coverpoint send_needs_drain iff (send_cleared) {
      bins backend_clears_ordered_send_before_entry_accept = {1'b0};
      bins backend_clears_ordered_send_while_accepted_entry_remains_live = {1'b1};
    }
    canceled_send_recovery_cp: coverpoint send_needs_drain iff (send_recovered) {
      bins target_delivers_after_ordered_send_canceled_before_entry = {1'b0};
      bins target_delivers_and_entry_accepted_on_redirect_drains = {1'b1};
    }
  endgroup

  frontend_mmio_owned_request_cg mmio_request_cov = new;

  always @(posedge clock) begin
    if (!reset)
      mmio_request_cov.sample(ordered_tl_a_stall, ordered_stalled_a_accept, ordered_stalled_entry_response,
        backend_cancels_ordered_wait_d, cancels_ordered_commit_wait && ifu_backend_redirect,
        ordered_resend_flush_drained, ordered_half_flush_drained,
        ordered_send_cleared, ordered_send_recovery_done, send_recovery_needs_drain);
  end

  covergroup frontend_ifu_uncache_owner_cg @(posedge clock);
    option.per_instance = 1;

    nc_request_accept_cp: coverpoint nc_request_accept iff (!reset) {
      bins nc_request_accepted = {1'b1};
    }
    nc_fetch_exception_cp:
      coverpoint ((s2_nc_candidate && s2_fetch_exception != 3'd0) ||
                  (nc_delivery && (output_exception inside {3'd1, 3'd2, 3'd3, 3'd5}))) iff (!reset) {
        bins nc_with_fetch_exception = {1'b1};
      }
    ordered_idle_to_wait_commit_cp:
      coverpoint (previous_unit_state == UNIT_IDLE && ordered_commit_wait) iff (!reset) {
        bins idle_to_wait_last_commit = {1'b1};
      }
    nc_idle_to_send_req_cp:
      coverpoint (previous_unit_state == UNIT_IDLE && nc_send_req) iff (!reset) {
        bins idle_to_send_req = {1'b1};
      }
    first_instruction_wait_to_send_req_cp:
      coverpoint (previous_unit_state == UNIT_WAIT_COMMIT && ordered_send_req && is_first_instr) iff (!reset) {
        bins first_instruction_enters_send_req = {1'b1};
      }
    nonfirst_wait_with_nonempty_pipeline_cp:
      coverpoint (ordered_commit_wait && !is_first_instr && (!backend_empty || !ibuffer_empty)) iff (!reset) {
        bins waits_with_nonempty_backend_or_ibuffer = {1'b1};
      }
    wait_commit_suppresses_entry_request_cp:
      coverpoint (ordered_commit_wait && !entry_req_valid) iff (!reset) {
        bins entry_request_invalid = {1'b1};
      }
    ordered_request_canceled_during_wait_cp:
      coverpoint mmio_request_canceled iff (!reset) {
        bins redirect_or_flush_cancels_waiting_request = {1'b1};
      }
    ordered_send_req_entry_valid_cp:
      coverpoint (ordered_send_req && ibuffer_ready && entry_req_valid) iff (!reset) {
        bins ordered_entry_request_valid = {1'b1};
      }
    send_req_backpressure_cp:
      coverpoint send_req_blocks_entry iff (!reset && (ordered_send_req || nc_send_req)) {
        bins ibuffer_backpressure_suppresses_entry_request = {1'b1};
      }
    ordered_send_to_wait_resp_cp:
      coverpoint (previous_unit_state == UNIT_SEND && ordered_wait_resp && !unit_input_ready) iff (!reset) {
        bins ordered_wait_resp_blocks_new_request = {1'b1};
      }
    ordered_wait_without_response_cp:
      coverpoint (ordered_wait_resp && !entry_response) iff (!reset) {
        bins waiting_without_entry_response = {1'b1};
      }
    nc_send_req_nonempty_backend_or_ibuffer_cp:
      coverpoint (nc_send_req && (!backend_empty || !ibuffer_empty)) iff (!reset) {
        bins nc_send_req_with_nonempty_backend_or_ibuffer = {1'b1};
      }
    nc_busy_blocks_upstream_request_cp:
      coverpoint (nc_request_active && unit_state != UNIT_IDLE && s2_valid && s2_use_uncache &&
                  !unit_input_valid) iff (!reset) {
        bins busy_nc_suppresses_unit_request = {1'b1};
      }
    nc_send_req_entry_valid_cp:
      coverpoint (nc_send_req && ibuffer_ready && entry_req_valid) iff (!reset) {
        bins nc_entry_request_valid = {1'b1};
      }
    nc_send_to_wait_resp_cp:
      coverpoint (previous_unit_state == UNIT_SEND && nc_request_active && unit_state == UNIT_WAIT_RESP &&
                  !unit_input_ready) iff (!reset) {
        bins nc_wait_resp_blocks_new_request = {1'b1};
      }
    ordered_single_enqueue_cp:
      coverpoint (ordered_delivery && single_enqueue) iff (!reset) {
        bins ordered_delivery_enqueues_one_instruction = {1'b1};
      }
    ordered_response_single_enqueue_cp:
      coverpoint (ordered_delivery && single_enqueue && unit_resp) iff (!reset) {
        bins ordered_response_enqueues_one_instruction = {1'b1};
      }
    ordered_response_registered_cp:
      coverpoint (ordered_request_attributes && preceding_entry_response && unit_resp) iff (!reset) {
        bins ordered_entry_response_reaches_unit = {1'b1};
      }
    nc_response_returns_idle_cp:
      coverpoint (nc_request_active && preceding_entry_response && unit_resp && unit_state == UNIT_IDLE) iff (!reset) {
        bins nc_response_registers_as_unit_returns_idle = {1'b1};
      }
    ordered_wait_response_canceled_cp:
      coverpoint ordered_response_canceled iff (!reset) {
        bins redirect_or_flush_cancels_ordered_wait_response = {1'b1};
      }
    nc_wait_response_canceled_cp:
      coverpoint nc_response_canceled iff (!reset) {
        bins redirect_or_flush_cancels_nc_wait_response = {1'b1};
      }
    nc_delivery_while_backend_stalled_cp:
      coverpoint (nc_delivery && !backend_decode_ready) iff (!reset) {
        bins nc_enqueues_while_backend_is_not_ready = {1'b1};
      }
    nc_single_clean_enqueue_cp:
      coverpoint (nc_delivery && unit_exception == 3'd0 && single_enqueue) iff (!reset) {
        bins nc_clean_delivery_enqueues_one_instruction = {1'b1};
      }
    nc_delivered_branch_type_cp: coverpoint uncache_branch_type iff (!reset && nc_delivery) {
      bins nc_delivers_non_cfi = {2'd0};
      bins nc_delivers_conditional_branch = {2'd1};
      bins nc_delivers_direct_or_indirect_jump = {2'd2, 2'd3};
    }
    ordered_cfi_delivery_cp:
      coverpoint uncache_branch_type iff (!reset && ordered_delivery) {
        bins ordered_delivers_control_flow_instruction = {2'd1, 2'd2, 2'd3};
      }
    ordered_request_blocks_wfi_safe_cp:
      coverpoint ((ordered_s2_candidate || (ordered_request_attributes && unit_state != UNIT_IDLE)) &&
                  !wfi_safe) iff (!reset) {
        bins wfi_unsafe_with_ordered_request_pending = {1'b1};
      }
    nc_request_blocks_wfi_safe_cp:
      coverpoint ((s2_nc_candidate || nc_request_active || (unit_busy && unit_state != UNIT_IDLE &&
                  !ordered_request_attributes && unit_latched_pbmt == PBMT_NC)) && !wfi_safe) iff (!reset) {
        bins wfi_unsafe_with_nc_request_pending = {1'b1};
      }
    ordered_page_tail_rvc_response_cp:
      coverpoint (ordered_request_attributes && unit_resp && (&owner_half_paddr[10:0]) &&
                  checked_unit_result && unit_exception == 3'd0 && unit_data[1:0] != 2'b11 &&
                  !unit_need_resend) iff (!reset) {
        bins ordered_page_tail_rvc_without_half_refetch = {1'b1};
      }
    stitched_uncache_rvi_cp: coverpoint half_ordered iff (!reset && cross_page_delivery) {
      bins nc_first_half_stitches_one_rvi = {1'b0};
      bins ordered_first_half_stitches_one_rvi = {1'b1};
    }
    sequential_uncache_width_cp: coverpoint {device_ordering, result_is_rvc}
      iff (!reset && (ordered_pair || nc_pair)) {
        bins nc_next_rvi_at_sequential_pc = {2'b00};
        bins nc_next_rvc_at_sequential_pc = {2'b01};
        bins ordered_next_rvi_at_sequential_pc = {2'b10};
        bins ordered_next_rvc_at_sequential_pc = {2'b11};
      }
    nc_page_tail_pmp_fault_cp:
      coverpoint (nc_pmp_instr_fault_delivery && (&s2_pc[10:0]) && !a_valid) iff (!reset) {
        bins nc_page_tail_pmp_denial_delivers_iaf_without_issue = {1'b1};
      }
    ordered_bus_error_delivery_cp:
      coverpoint unit_exception iff (!reset && ordered_tl_fault_delivery) {
        bins denied_or_corrupt_faults_ordered_instruction = {3'd3, 3'd5};
      }

    nc_predecode_cp: coverpoint {wb_branch_type, wb_ras_action}
      iff (!reset && checked_predecode && !device_ordering && ifu_owner.pbmt == PBMT_NC) {
        bins non_cfi_sequential_writeback = {4'b0000};
        bins conditional_branch_without_ras_action = {4'b0100};
        bins direct_jump_without_ras_action = {4'b1000};
        bins direct_call_pushes_ras = {4'b1010};
        bins indirect_jump_without_ras_action = {4'b1100};
        bins indirect_call_pushes_ras = {4'b1110};
        bins indirect_return_pops_ras = {4'b1101};
        bins indirect_return_and_call_pops_and_pushes_ras = {4'b1111};
    }
    mmio_predecode_cp: coverpoint {wb_branch_type, wb_ras_action}
      iff (!reset && checked_predecode && device_ordering) {
        bins conditional_branch_without_ras_action = {4'b0100};
        bins direct_jump_without_ras_action = {4'b1000};
        bins direct_call_pushes_ras = {4'b1010};
        bins indirect_jump_without_ras_action = {4'b1100};
        bins indirect_call_pushes_ras = {4'b1110};
        bins indirect_return_pops_ras = {4'b1101};
        bins indirect_return_and_call_pops_and_pushes_ras = {4'b1111};
    }
    nc_path_delivery_cp: coverpoint {previous_cacheable_delivery && nc_delivery_checked && sequential_wb,
      cacheable_after_nc, ordered_after_nc}
      iff (!reset && !backend_redirect_requested) {
        bins cacheable_to_nc_delivers_independent_instruction = {3'b100};
        bins nc_to_cacheable_delivers_checked_lanes_at_sequential_pc = {3'b010};
        bins nc_to_mmio_delivers_after_ordered_request = {3'b001};
    }
    nc_attribute_boundary_cp: coverpoint {cacheable_after_nc, ordered_after_nc, s2_mmio}
      iff (!reset && s2_half_paddr[46:11] != previous_nc_phys_page) {
        bins nc_to_cacheable_uses_new_physical_page_attributes = {3'b100};
        bins nc_to_pbmt_io_uses_new_physical_page_attributes = {3'b010};
        bins nc_to_pmp_mmio_uses_new_physical_page_attributes = {3'b011};
    }
    nc_protection_region_cp: coverpoint nc_changed_region iff (!reset && nc_region_boundary) {
      bins successor_retains_pmp_and_pma_regions = {2'b00};
      bins successor_selects_different_pma_region = {2'b01};
      bins successor_selects_different_pmp_region = {2'b10};
      bins successor_selects_different_pmp_and_pma_regions = {2'b11};
    }
    nc_protection_region_path_cp: coverpoint {cacheable_after_nc, ordered_after_nc, s2_mmio}
      iff (!reset && nc_region_boundary && (|nc_changed_region)) {
        bins new_protection_region_delivers_cacheable_successor = {3'b100};
        bins new_protection_region_delivers_pbmt_io_successor = {3'b010};
        bins new_protection_region_delivers_device_backed_successor = {3'b011};
    }
    ordered_after_nc_wait_cp: coverpoint {ordered_successor_wait && (|commit_hold_verified),
      ordered_successor && commit_empty_release}
      iff (!reset) {
        bins mmio_successor_waits_for_backend_and_ibuffer_empty = {2'b10};
        bins mmio_successor_enters_send_after_pipeline_empties = {2'b01};
    }
    nc_backend_recovery_cp: coverpoint nc_cancel_phase iff (!reset && nc_target_recovered) {
      bins target_accepted_after_canceling_nc_before_entry = {NC_NOT_IN_ENTRY};
      bins target_accepted_after_draining_nc_accepted_on_flush = {NC_ENTRY_ON_FLUSH};
      bins target_accepted_after_draining_nc_that_was_waiting_for_a = {NC_ENTRY_WAIT_A};
      bins target_accepted_after_draining_nc_with_a_accepted = {NC_ENTRY_WAIT_RETURN};
      bins target_accepted_after_draining_nc_resend = {NC_ENTRY_RESEND};
      bins target_accepted_after_suppressing_registered_nc_response = {NC_REGISTERED_RESULT};
    }
    nc_backend_page_recovery_cp: coverpoint nc_recovered_pages iff (!reset) {
      bins backend_redirect_stitches_two_uncache_pages = {4'b0001};
      bins backend_redirect_stitches_uncache_low_and_cacheable_high_half = {4'b0010};
      bins backend_redirect_stitches_cacheable_low_and_uncache_high_half = {4'b0100};
      bins backend_redirect_stitches_two_cacheable_pages = {4'b1000};
    }

    owned_user_bits_cp: coverpoint a_user iff (!reset && attributed_entry_a_fire) {
      bins device_backing_non_nc_transmitted = {2'b00};
      bins device_backing_nc_transmitted = {2'b01};
      bins memory_backing_non_nc_transmitted = {2'b10};
      bins memory_backing_nc_transmitted = {2'b11};
    }
    canceled_wait_d_cp: coverpoint
      (late_canceled_d && (canceled_wait_d || flush) && !entry_resending) iff (!reset) {
      bins canceled_first_request_drains_its_own_late_d = {1'b1};
    }
    ordered_wait_a_cancel_cp: coverpoint {cancels_ordered_wait_a, late_canceled_ordered_a,
      canceled_ordered_a_drains_without_delivery} iff (!reset) {
        bins backend_cancels_ifu_owner_while_tl_a_stalls = {3'b100};
        bins old_ordered_tl_a_accepts_after_backend_cancel = {3'b010};
        bins old_ordered_response_drains_without_ifu_delivery = {3'b001};
    }
    ordered_wait_a_recovery_cp: coverpoint
      (recovery_wait_a && recovered_owner && old_d_completed && qualified_uncache_delivery && sequential_wb)
      iff (!reset) {
        bins redirect_target_delivers_after_ordered_tl_a_and_d_drain = {1'b1};
    }
    canceled_resend_cp: coverpoint (late_canceled_d && entry_resending &&
      (canceled_resend || flush)) iff (!reset) {
      bins canceled_internal_resend_still_drains_its_second_beat = {1'b1};
    }
    canceled_entry_cp: coverpoint (preceding_canceled_response && !unit_resp)
      iff (!reset) {
      bins canceled_entry_response_does_not_reach_ifu_unit = {1'b1};
    }
    normal_registered_response_cp: coverpoint registered_response_retires iff (!reset) {
      bins owned_entry_response_registers_once_and_returns_unit_idle = {1'b1};
    }
    nc_still_waiting_for_d_cp:
      coverpoint (owned_uncache_wait_d[0] && !entry_d_valid && !output_valid && !output_fire) iff (!reset) {
        bins nc_issued_beat_waits_without_accepting_another_request = {1'b1};
      }
    // Checker WB cancels the younger NC before an external A/D exchange.
    // Only backend recovery must prove that the canceled entry drained.
    recovery_cp: coverpoint checker_race_recovers
      iff (!reset && (checker_race_recovers || (!recovery_is_checker && recovered_owner && old_d_completed))) {
        bins backend_redirect_recovers_to_new_uncache_owner = {1'b0};
        bins checker_redirect_recovers_to_new_uncache_owner = {1'b1};
      }
    old_wait_d_recovery_cp: coverpoint (recovery_wait_d && !recovery_is_checker && recovered_owner &&
      old_d_completed) iff (!reset) {
      bins backend_redirect_drains_old_first_d_before_new_owner_delivery = {1'b1};
    }
    old_resend_recovery_cp: coverpoint (!recovery_is_checker && recovery_resend &&
        old_resend_drained && old_d_completed && recovered_owner) iff (!reset) {
      bins backend_redirect_drains_old_second_beat_before_new_owner_delivery = {1'b1};
    }
    recovery_from_nc_cp: coverpoint (recovered_owner && !canceled_owner.mmio &&
      canceled_owner.pbmt == PBMT_NC) iff (!reset) {
      bins canceled_nc_owner_is_replaced_by_redirect_target = {1'b1};
    }
    nc_checker_request_race_cp: coverpoint race_canceled_at_issue iff (!reset && checker_race_recovers) {
      bins checker_discards_younger_nc_in_s1_and_recovery_delivers = {1'b0};
      bins checker_flush_wins_over_younger_nc_request_and_recovery_delivers = {1'b1};
    }
    ordered_checker_flush_cp: coverpoint ordered_checker_clears_s2 iff (!reset) {
      bins checker_redirect_clears_younger_ordered_s2_and_unit = {1'b1};
    }
    ordered_backend_redirect_wb_cp: coverpoint ordered_backend_wb_suppressed iff (!reset) {
      bins backend_target_wins_and_ordered_result_cannot_write_back = {1'b1};
    }
    half_redirect_record_cp: coverpoint half_ordered iff (!reset && atomic_half_saved) {
      bins nc_page_tail_redirect_registers_valid_pc_and_low_half = {1'b0};
      bins ordered_page_tail_redirect_registers_valid_pc_and_low_half = {1'b1};
    }
    atomic_saved_half_cp: coverpoint (saved_half_next_page && !second_page_accepted)
      iff (!reset && !flush && !backend_redirect_requested) {
      bins next_page_sees_saved_rvi_pc_and_low_half = {1'b1};
    }
    second_page_request_cp: coverpoint {half_ordered, device_ordering}
      iff (!reset && (nc_half_entry_accept || ordered_half_entry_accept)) {
        bins nc_first_page_then_nc_entry_without_commit_wait = {2'b00};
        bins nc_first_page_then_ordered_entry_after_commit_release = {2'b01};
        bins ordered_first_page_then_nc_entry_without_commit_wait = {2'b10};
        bins ordered_first_page_then_ordered_entry_after_commit_release = {2'b11};
    }
    cross_page_rvi_cp: coverpoint {half_ordered, device_ordering} iff (!reset && cross_page_delivery) {
      bins nc_to_nc_delivers_one_stitched_rvi = {2'b00};
      bins nc_to_ordered_delivers_one_stitched_rvi = {2'b01};
      bins ordered_to_nc_delivers_one_stitched_rvi = {2'b10};
      bins ordered_to_ordered_delivers_one_stitched_rvi = {2'b11};
    }
    ordered_cross_page_no_commit_cp: coverpoint ordered_stitch_without_first_half_commit iff (!reset) {
      bins ordered_second_page_completes_rvi_without_first_half_commit = {1'b1};
    }
    cross_page_half_consumed_cp: coverpoint half_ordered
      iff (!reset && preceding_cross_page_delivery && !s0_saved_half &&
           !flush && !ibuffer_flush && !backend_redirect_requested) {
        bins nc_stitch_clears_saved_half_valid = {1'b0};
        bins ordered_stitch_clears_saved_half_valid = {1'b1};
    }
    cross_page_cacheable_rvi_cp: coverpoint half_ordered iff (!reset && cross_page_cacheable_delivery) {
      bins cacheable_second_page_completes_saved_nc_rvi = {1'b0};
      bins cacheable_second_page_completes_saved_ordered_rvi = {1'b1};
    }
    single_delivery_with_writeback_cp: coverpoint {device_ordering, result_is_rvc}
      iff (!reset && (ordered_sequential_delivery || nc_sequential_delivery)) {
        bins nc_rvi_delivers_alone_and_advances_four_bytes = {2'b00};
        bins nc_rvc_delivers_alone_and_advances_two_bytes = {2'b01};
        bins ordered_rvi_delivers_alone_and_advances_four_bytes = {2'b10};
        bins ordered_rvc_delivers_alone_and_advances_two_bytes = {2'b11};
    }
    sequential_uncache_pair_cp: coverpoint {device_ordering, previous_uncache_rvc, result_is_rvc}
      iff (!reset && (ordered_pair || nc_pair)) {
        bins nc_rvi_then_rvi = {3'b000};
        bins nc_rvi_then_rvc = {3'b001};
        bins nc_rvc_then_rvi = {3'b010};
        bins nc_rvc_then_rvc = {3'b011};
        bins ordered_rvi_then_rvi = {3'b100};
        bins ordered_rvi_then_rvc = {3'b101};
        bins ordered_rvc_then_rvi = {3'b110};
        bins ordered_rvc_then_rvc = {3'b111};
    }
    ordered_sequential_fetch_cp: coverpoint ordered_restart_rvc
      iff (!reset && ordered_successor_fetched && !ordered_restart_uses_ras) {
      bins ordered_rvi_writeback_fetches_four_byte_successor = {1'b0};
      bins ordered_rvc_writeback_fetches_two_byte_successor = {1'b1};
    }
    ordered_return_fetch_cp: coverpoint ordered_restart_rvc
      iff (!reset && ordered_successor_fetched && ordered_restart_uses_ras) {
      bins ordered_rvi_return_fetches_ftq_ras_target = {1'b0};
      bins ordered_rvc_return_fetches_ftq_ras_target = {1'b1};
    }
    beat_tail_rvc_cp: coverpoint device_ordering iff (!reset && beat_tail_rvc) {
      bins nc_beat_tail_rvc_delivers_without_resend = {1'b0};
      bins ordered_beat_tail_rvc_delivers_without_resend = {1'b1};
    }
    ordered_single_beat_rvi_offset_cp: coverpoint owner_half_paddr[1:0]
      iff (!reset && ordered_sequential_delivery && !result_is_rvc && preceding_checked_single_beat) {
        bins rvi_at_byte_zero_delivers_from_one_beat = {2'd0};
        bins rvi_at_byte_two_delivers_from_one_beat = {2'd1};
        bins rvi_at_byte_four_delivers_from_one_beat = {2'd2};
    }
    page_tail_rvc_cp: coverpoint preceding_page_tail_rvc_ordered
      iff (!reset && preceding_page_tail_rvc && !s0_saved_half &&
           !flush && !ibuffer_flush && !backend_redirect_requested) {
        bins nc_page_tail_rvc_advances_without_saving_half = {1'b0};
        bins ordered_page_tail_rvc_advances_without_saving_half = {1'b1};
    }
    beat_resend_start_cp: coverpoint device_ordering iff (!reset && owned_resend_start) {
      bins nc_clean_first_beat_requires_adjacent_beat = {1'b0};
      bins ordered_clean_first_beat_requires_adjacent_beat = {1'b1};
    }
    beat_resend_accept_cp: coverpoint device_ordering iff (!reset && owned_resend_a) {
      bins nc_adjacent_beat_request_accepted = {1'b0};
      bins ordered_adjacent_beat_request_accepted = {1'b1};
    }
    beat_resend_delivery_cp: coverpoint device_ordering iff (!reset && clean_resend_delivery) {
      bins nc_two_beats_deliver_one_full_rvi = {1'b0};
      bins ordered_two_beats_deliver_one_full_rvi = {1'b1};
    }
    ordered_resend_response_cp: coverpoint {entry_response_corrupt, entry_response_denied}
      iff (!reset && response_owned && device_ordering && entry_checked_resend) {
        bins ordered_second_beat_returns_clean = {2'b00};
        bins ordered_second_beat_returns_corrupt = {2'b10};
        bins ordered_second_beat_returns_denied = {2'b11};
    }
    cross_page_fault_cp: coverpoint {half_ordered, output_exception} iff (!reset && cross_page_fault_delivery) {
      bins nc_second_page_pf_keeps_original_rvi_pc = {4'h1};
      bins nc_second_page_gpf_keeps_original_rvi_pc = {4'h2};
      bins nc_second_page_iaf_keeps_original_rvi_pc = {4'h3};
      bins ordered_second_page_pf_keeps_original_rvi_pc = {4'h9};
      bins ordered_second_page_gpf_keeps_original_rvi_pc = {4'ha};
      bins ordered_second_page_iaf_keeps_original_rvi_pc = {4'hb};
    }
    cross_page_fault_matrix_cp: coverpoint (&(seen_second_page_faults | second_page_fault_kind))
      iff (!reset && cross_page_fault_delivery) {
        bins second_page_pf_gpf_and_iaf_all_keep_original_rvi_pc = {1'b1};
    }
    second_page_pmp_fault_cp: coverpoint (cross_page_fault_delivery && s2_pmp_only_deny)
      iff (!reset) {
        bins second_page_pmp_denial_delivers_iaf_at_original_rvi_pc = {1'b1};
    }
    canceled_cross_page_half_cp: coverpoint canceled_half_drains iff (!reset) {
      bins backend_clears_half_and_second_page_response_drains_without_delivery = {1'b1};
    }
    first_page_tl_fault_cp: coverpoint {device_ordering, unit_exception}
      iff (!reset && first_page_tl_fault_delivery && (device_ordering || nc_ordering)) {
        bins nc_page_tail_rvi_denied_delivers_iaf_without_refetch = {4'h3};
        bins nc_page_tail_rvi_corrupt_delivers_hwe_without_refetch = {4'h5};
        bins ordered_page_tail_rvi_denied_delivers_iaf_without_refetch = {4'hb};
        bins ordered_page_tail_rvi_corrupt_delivers_hwe_without_refetch = {4'hd};
    }
    nc_first_page_fetch_fault_cp: coverpoint {(&s2_pc[10:0]), output_exception}
      iff (!reset && nc_first_page_fetch_fault) {
        bins nc_page_fault_delivers_without_bus_request = {4'h1};
        bins nc_guest_page_fault_delivers_without_bus_request = {4'h2, 4'ha};
        bins nc_access_fault_delivers_without_bus_request = {4'h3};
        bins nc_hardware_error_delivers_without_bus_request = {4'h5, 4'hd};
        bins nc_page_tail_page_fault_delivers_without_bus_request = {4'h9};
        bins nc_page_tail_access_fault_delivers_without_bus_request = {4'hb};
    }
    internal_resend_delivery_cp: coverpoint output_exception
      iff (!reset && checked_rvi_delivery && preceding_checked_resend) {
      bins stitched_rvi_delivers_one_instruction = {3'd0};
      bins second_beat_denied_faults_original_rvi = {3'd3};
      bins second_beat_corrupt_faults_original_rvi = {3'd5};
    }
    uncache_fp_rvc_cp: coverpoint fs_is_off
      iff (!reset && accepts_owned_late_response && unit_exception == 3'd0 &&
           !unit_need_resend && output_fire && $onehot(output_lanes) && output_rvc &&
           output_ftq == s2_ftq && uncache_expander_illegal == fs_is_off &&
           {assembled_data[1:0], assembled_data[15:13]} inside {5'h01, 5'h05, 5'h11, 5'h15} &&
           output_exception == (fs_is_off ? 3'd4 : 3'd0)) {
        bins enabled_fs_accepts_uncache_fp_rvc = {1'b0};
        bins disabled_fs_rejects_uncache_fp_rvc = {1'b1};
    }
    discard_saved_half_cp: coverpoint (flush && saved_half_matches &&
      (s2_ftq != half_ftq || second_page_accepted)) iff (!reset) {
      bins redirect_cancels_owned_saved_half_during_second_page = {1'b1};
    }
    first_page_pmp_fault_cp: coverpoint first_page_pmp_fault iff (!reset) {
      bins page_tail_pmp_denial_delivers_iaf_without_uncache_request = {1'b1};
    }
    page_fault_with_canceled_a_cp: coverpoint first_page_pmp_fault
      iff (!reset && a_valid && canceled_entry_presents_a) {
      bins first_page_denial_delivers_while_canceled_entry_presents_a = {1'b1};
    }
    first_page_ordered_rvi_fault_cp: coverpoint (first_page_pmp_rvi_fault && !s2_mmio && s2_pbmt == PBMT_IO)
      iff (!reset && !unit_input_valid) {
      bins pbmt_io_main_memory_denial_keeps_original_rvi_pc = {1'b1};
    }
    first_page_rvi_pmp_fault_cp: coverpoint first_page_pmp_rvi_fault iff (!reset) {
      bins first_page_pmp_denial_keeps_rvi_start_pc_and_bypasses_uncache = {1'b1};
    }
    first_page_nc_permission_cp: coverpoint adjacent_page_execute_allowed
      iff (!reset && !s2_mmio && s2_pbmt == PBMT_NC && !unit_input_valid) {
      bins nc_first_page_denied_while_adjacent_page_is_executable = {1'b1};
    }
    mmio_prefault_cp: coverpoint output_exception iff (!reset && mmio_fetch_fault_delivery) {
      bins mmio_prefault_uses_exception_lane_without_uncache_issue = {3'd1, 3'd2, 3'd3, 3'd5};
    }
    ordered_device_request_cp: coverpoint ifu_owner.pbmt iff (!reset && accepted_ordered_wait && ifu_owner.mmio) {
      bins pbmt_pma_or_io_device_enters_commit_wait = {PBMT_PMA, PBMT_IO};
      bins pbmt_nc_device_still_enters_commit_wait = {PBMT_NC};
    }
    quiet_idle_cp: coverpoint (quiet_unit_idle && preceding_quiet_unit_idle) iff (!reset) {
      bins unit_remains_idle_without_request_or_response = {1'b1};
    }
    mixed_order_modes_cp: coverpoint mixed_modes_sample iff (!reset) {
      bins nc_and_pma_mmio_deliver_distinct_ordered_transactions = {1'b1};
    }
    uncache_ordering_cp: coverpoint device_ordering iff (!reset && uncache_result_present) {
      bins nc_result = {1'b0};
      bins strongly_ordered_result = {1'b1};
    }
    uncache_window_cp: coverpoint deliver_shape iff (!reset && uncache_result_present) {
      bins uncache_single_beat_result = {UNCACHE_SINGLE_BEAT};
      bins uncache_same_line_beat_resend_result = {UNCACHE_RESEND_BEAT};
      bins uncache_next_line_beat_resend_result = {UNCACHE_NEXT_LINE};
      bins uncache_adjacent_page_stitch_result = {UNCACHE_NEXT_PAGE};
    }
    uncache_width_cp: coverpoint output_rvc iff (!reset && uncache_result_present) {
      bins uncache_full_width_instruction = {1'b0};
      bins uncache_compressed_instruction = {1'b1};
    }
    uncache_acceptance_cp: coverpoint send_was_stalled
      iff (!reset && sequential_wb && uncache_pc == instruction_pc) {
      bins uncache_enqueue_accepted_with_sequential_writeback = {1'b0};
      bins uncache_enqueue_after_ibuffer_stalled_send = {1'b1};
    }
    result_prediction_cp: coverpoint s2_predicted_taken iff (!reset && uncache_result_present) {
      bins predicted_taken = {1'b1};
      bins not_predicted_taken = {1'b0};
    }
    uncache_ordering_shape_width_acceptance: cross
      uncache_ordering_cp, uncache_window_cp, uncache_width_cp, result_prediction_cp, uncache_acceptance_cp
      iff (!reset && uncache_result_present) {
        ignore_bins compressed_instruction_needs_no_resend =
          binsof(uncache_width_cp.uncache_compressed_instruction) &&
          !binsof(uncache_window_cp.uncache_single_beat_result);
    }
    canceled_ordering_cp: coverpoint device_ordering iff (!reset && canceled_result_sample) {
      bins canceled_nc_result = {1'b0};
      bins canceled_strongly_ordered_result = {1'b1};
    }
    canceled_shape_cp: coverpoint deliver_shape iff (!reset && canceled_result_sample) {
      bins canceled_single_beat_result = {UNCACHE_SINGLE_BEAT};
      bins canceled_same_line_beat_resend_result = {UNCACHE_RESEND_BEAT};
      bins canceled_next_line_beat_resend_result = {UNCACHE_NEXT_LINE};
      bins canceled_adjacent_page_stitch_result = {UNCACHE_NEXT_PAGE};
    }
    canceled_width_cp: coverpoint result_is_rvc iff (!reset && canceled_result_sample) {
      bins canceled_rvi_result = {1'b0};
      bins canceled_rvc_result = {1'b1};
    }
    // Checker WB can cancel a younger request at issue, before SEND and WAIT_RESP.
    issue_redirect_cp: coverpoint result_redirects
      iff (!reset && flush && unit_accept && unit_state == UNIT_IDLE &&
           s2_valid && s2_use_uncache && s2_fetch_exception == 3'd0 &&
           (s2_checker_distance inside {[7'd1:7'd63]}) && !output_valid && !entry_req_valid) {
      bins checker_redirect_cancels_uncache_issue = {2'b01};
      bins backend_and_checker_redirect_compete_on_uncache_issue = {2'b11};
    }
    canceled_redirect_cp: coverpoint result_redirects iff (!reset && canceled_result_sample) {
      bins backend_redirect_blocks_uncache_result = {2'b10};
    }
    canceled_prediction_cp: coverpoint s2_predicted_taken iff (!reset && canceled_result_sample) {
      bins predicted_taken = {1'b1};
      bins not_predicted_taken = {1'b0};
    }
    uncache_ordering_shape_width_redirect: cross
      canceled_ordering_cp, canceled_shape_cp, canceled_width_cp, canceled_prediction_cp, canceled_redirect_cp {
      ignore_bins compressed_result_is_single_beat =
        binsof(canceled_width_cp.canceled_rvc_result) &&
        !binsof(canceled_shape_cp.canceled_single_beat_result);
    }
  endgroup

  frontend_ifu_uncache_owner_cg owner_cov = new;
endmodule
