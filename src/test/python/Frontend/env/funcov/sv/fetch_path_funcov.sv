module frontend_fetch_path_funcov (
  input logic clock,
  input logic reset,
  input logic backend_redirect,
  input logic redirect_applied,
  input logic [49:0] redirect_pc,
  input logic [6:0] redirect_ftq,
  input logic [6:0] redirect_source_ftq,
  input logic ibuffer_flush,
  input logic fence_valid,
  input logic fence_all_addresses,
  input logic fence_all_asids,
  input logic [15:0] fence_asid,
  input logic [37:0] fence_vpn,
  input logic host_translation_active,
  input logic [65:0] host_translation_context,
  input logic [47:0][125:0] itlb_slots,
  input logic [47:0][5:0] itlb_execute_permissions,
  input logic [49:0] adjacent_permission_pc,
  input logic target_translation_valid,
  input logic [56:0] target_translation_owner,
  input logic [35:0] target_translation_ppn,
  input logic target_walk_request,
  input logic target_prefetch_flushed,
  input logic walk_pipeline_flush,
  input logic filter_enqueue,
  input logic filter_enqueue_stage_one,
  input logic [2:0] filter_enqueue_slot,
  input logic [37:0] filter_enqueue_vpn,
  input logic filter_advance_issue,
  input logic filter_issue,
  input logic [2:0] filter_issue_slot,
  input logic [37:0] filter_issue_vpn,
  input logic external_walk_request,
  input logic [37:0] external_walk_vpn,
  input logic external_walk_stage_one,
  input logic external_walk_response,
  input logic external_walk_no_fault,
  input logic [124:0] external_walk_mapping,
  input logic [7:0] filter_response_slots,
  input logic itlb_refill,
  input logic [5:0] itlb_refill_way,
  input logic [124:0] itlb_refill_mapping,
  input logic target_itlb_read,
  input logic target_itlb_bypass,
  input logic [35:0] target_itlb_ppn,
  input logic [2:0] stage_valid,
  input logic [2:0] stage_cacheable,
  input logic [2:0] stage_nc,
  input logic [2:0][56:0] stage_owner,
  input logic [2:0] stage_second_valid,
  input logic [2:0][6:0] stage_second_ftq,
  input logic [2:0][35:0] stage_ppn,
  input logic [3:0][41:0] main_lines,
  input logic [3:0][7:0] main_vsets,
  input logic [3:0] main_missing_lines,
  input logic main_ifu_fire,
  input logic icache_a_fire,
  input logic [3:0] icache_source,
  input logic [41:0] icache_a_line,
  input logic [1:0] icache_a_alias,
  input logic icache_d_last,
  input logic [3:0] icache_d_source,
  input logic [3:0] demand_waiting_a,
  input logic [3:0][41:0] demand_waiting_lines,
  input logic [3:0][7:0] demand_waiting_vsets,
  input logic demand_alloc,
  input logic [3:0] demand_sources,
  input logic [49:0] demand_pc,
  input logic [6:0] demand_ftq,
  input logic [41:0] demand_line,
  input logic prefetch_s1_to_s2,
  input logic prefetch_s2_done,
  input logic [1:0] prefetch_s1_stream,
  input logic [1:0][56:0] prefetch_s1_owner,
  input logic [1:0][49:5] prefetch_s1_meta_line,
  input logic prefetch_miss_port,
  input logic prefetch_alloc,
  input logic [3:0] prefetch_source,
  input logic [41:0] prefetch_line,
  input logic uncache_a_fire,
  input logic raw_uncache_a_fire,
  input logic uncache_resend_a_fire,
  input logic [44:0] uncache_a_beat,
  input logic uncache_backing_memory,
  input logic uncache_page_nc,
  input logic old_nc_entry_live,
  input logic old_entry_return_checked,
  input logic [56:0] returned_entry_owner,
  input logic unit_response,
  input logic icache_flush,
  input logic ifu_s0_accept,
  input logic [56:0] ifu_s0_owner,
  input logic [41:0] ifu_s0_line,
  input logic ifu_s2_valid,
  input logic [6:0] ifu_s2_ftq,
  input logic [49:0] ifu_s2_pc,
  input logic [41:0] ifu_s2_line,
  input logic ifu_s2_flush,
  input logic ifu_uncache_req_valid,
  input logic checker_redirect,
  input logic ibuffer_enqueues,
  input logic cacheable_delivery,
  input logic nc_delivery,
  input logic device_delivery,
  input logic [54:0] ibuffer_first,
  input logic ibuffer_enqueued_pred_taken,
  input logic backend_accepts,
  input logic backend_commit_valid,
  input logic [6:0] backend_commit_ftq,
  input logic [7:0][6:0] backend_lane_ftq,
  input logic [7:0] backend_accepted_lanes,
  input logic [7:0] backend_fault_lanes,
  input logic backend_first_valid,
  input logic backend_first_fault,
  input logic [54:0] backend_first,
  input logic backend_first_pred_taken,
  input logic redirect_stream_verified,
  input logic cacheable_window_delivered,
  input logic cacheable_prefix_delivered
);
  typedef enum logic [1:0] {NO_PATH, ICACHE_PATH, NC_PATH, DEVICE_PATH} path_e;

  path_e redirected_path;
  path_e target_bus_path;
  logic [15:0] icache_inflight;
  logic [15:0][41:0] icache_inflight_lines;
  logic [15:0][1:0] icache_inflight_aliases;
  logic [49:0] target_pc;
  logic [6:0] target_ftq;
  logic demand_line_valid;
  logic [1:0] prefetch_s2_target_ports;
  logic prefetch_line_valid;
  logic [41:0] target_demand_line;
  logic [41:0] target_prefetch_line;
  logic [3:0] target_demand_sources;
  logic [3:0] target_prefetch_source;
  logic target_prefetch_issued;
  logic [41:0] issued_prefetch_line;
  logic [41:0] target_icache_line;
  logic target_icache_ready_from_main;
  logic [15:0] old_icache_sources;
  logic old_nc_response_pending;
  logic old_response_expected;
  logic [56:0] old_owner;
  logic [5:0][6:0] discarded_ftq;
  logic [5:0] discarded_awaiting_reuse;
  logic observed_discarded_ftq;
  logic discarded_commit_check_clean;
  logic discarded_commit_violation_seen;
  logic [35:0] old_ppn;
  logic source_fenced;
  logic source_in_ifu;
  logic [65:0] previous_translation_context;
  logic [47:0] preceding_fence_slots;
  logic [56:0] pending_fence_owner;
  logic [35:0] pending_fence_ppn;
  logic fence_observed;
  logic [56:0] fenced_owner;
  logic [35:0] fenced_ppn;
  logic target_translation_recorded;
  logic [35:0] recorded_translation_ppn;
  logic target_translation_matches_s0;
  typedef enum logic [3:0] {
    WALK_IDLE, FILTER_QUEUED, REPEATER_QUEUED, EXTERNAL_PENDING,
    WAIT_REPEATER_RESPONSE, WAIT_REFILL, WAIT_ITLB_READ, WAIT_WAY_LOOKUP, WALK_TRANSLATION_USED
  } walk_state_t;
  walk_state_t walk_state;
  logic [2:0] target_filter_slot;
  logic [15:0] external_walks_pending;
  logic external_walk_count_valid;
  localparam int WALK_SLOTS = 8;
  logic [WALK_SLOTS-1:0] external_walk_valid, external_walk_valid_after;
  logic [WALK_SLOTS-1:0][37:0] external_walk_slot_vpn;
  logic external_walk_history_known, external_walk_history_after;
  logic [WALK_SLOTS-1:0] external_pending_response_matches;
  logic external_current_response_match;
  int external_walk_free_slot;
  logic [2:0] target_external_slot;
  logic target_walk_overlapped;
  logic [124:0] target_walk_mapping;
  logic [5:0] target_refill_way;
  logic preceding_target_refill;
  logic ibuffer_flushed;
  logic target_accepted_by_ifu;
  logic target_enqueued;
  logic target_accepted_by_backend;
  logic [54:0] target_first_instruction;
  logic cacheable_window_pending;
  logic cacheable_window_completed;
  logic cacheable_recovery_verified;
  logic cacheable_prefix_pending;
  logic cacheable_prefix_completed;
  typedef enum logic [2:0] {
    NC_BLOCK_IDLE, NC_BLOCK_FIRST_A, NC_BLOCK_NEXT_A, NC_BLOCK_ENQUEUE, NC_BLOCK_BACKEND
  } nc_block_state_t;
  nc_block_state_t nc_block_state;
  logic nc_block_recovery_verified;
  logic nc_block_resend_seen;
  logic [49:0] nc_block_pc;
  logic [6:0] nc_block_ftq;
  logic [42:0] nc_block_phys_base;
  logic [3:0] nc_block_beats;
  logic [4:0] nc_block_enqueued, nc_block_accepted;

  wire nc_a_fire = uncache_a_fire && uncache_backing_memory && uncache_page_nc;
  wire [15:0] icache_pending_after_bus =
    (icache_inflight & ~(icache_d_last ? 16'b1 << icache_d_source : 16'b0)) |
    (icache_a_fire ? 16'b1 << icache_source : 16'b0);
  wire [15:0][41:0] icache_lines_after_bus;
  wire [15:0][1:0] icache_aliases_after_bus;
  for (genvar source = 0; source < 16; ++source) begin : icache_line_by_source
    assign icache_lines_after_bus[source] = icache_a_fire && icache_source == 4'(source) ?
      icache_a_line : icache_inflight_lines[source];
    assign icache_aliases_after_bus[source] = icache_a_fire && icache_source == 4'(source) ?
      icache_a_alias : icache_inflight_aliases[source];
  end
  wire [1:0] oldest_stage = stage_valid[2] ? 2'd2 : stage_valid[1] ? 2'd1 : 2'd0;
  wire [56:0] source_owner = stage_owner[oldest_stage];
  wire [35:0] source_ppn = stage_ppn[oldest_stage];
  wire path_e source_path = stage_valid[oldest_stage] !== 1'b1 || $isunknown(source_owner) ? NO_PATH :
    stage_nc[oldest_stage] ? NC_PATH : stage_cacheable[oldest_stage] ? ICACHE_PATH : NO_PATH;
  wire discarded_cacheable_main = stage_valid[0] && stage_cacheable[0];
  wire [15:0] discarded_issued_sources;
  for (genvar source = 0; source < 16; ++source) begin : discarded_sources
    wire [3:0] uses_source;
    for (genvar line = 0; line < 4; ++line) begin : discarded_lines
      assign uses_source[line] = main_missing_lines[line] && icache_lines_after_bus[source] == main_lines[line] &&
        icache_aliases_after_bus[source] == main_vsets[line][7:6];
    end
    assign discarded_issued_sources[source] = discarded_cacheable_main &&
      icache_pending_after_bus[source] && (|uses_source);
  end
  // ICache redirect flushes prefetch MSHRs. A demand allocation can still issue afterward.
  wire [3:0] discarded_waiting_sources;
  for (genvar source = 0; source < 4; ++source) begin : discarded_waiting_source
    wire [3:0] uses_source;
    for (genvar line = 0; line < 4; ++line) begin : uses_main_line
      assign uses_source[line] = main_missing_lines[line] && demand_waiting_lines[source] == main_lines[line] &&
        demand_waiting_vsets[source] == main_vsets[line];
    end
    assign discarded_waiting_sources[source] = discarded_cacheable_main && demand_waiting_a[source] && (|uses_source);
  end
  wire canceled_nc_entry = source_path == NC_PATH && oldest_stage == 2'd2 && old_nc_entry_live;

  wire cache_to_uncache_pending = redirected_path == ICACHE_PATH;
  wire uncache_to_cache_pending = redirected_path == NC_PATH;
  wire capture_demand = uncache_to_cache_pending && target_bus_path == NO_PATH && demand_alloc &&
    demand_pc == target_pc && demand_ftq == target_ftq && demand_line[5:0] == target_pc[10:5] &&
    !$isunknown({demand_sources, demand_line}) && $onehot(demand_sources);
  wire [1:0] prefetch_s1_target_ports;
  for (genvar port_idx = 0; port_idx < 2; ++port_idx) begin : prefetch_target_by_port
    // Use the selected metadata address. The target's start line may be on either port.
    assign prefetch_s1_target_ports[port_idx] = prefetch_s1_meta_line[port_idx] == target_pc[49:5] &&
      ((prefetch_s1_stream[0] && prefetch_s1_owner[0] == {target_ftq, target_pc}) ||
       (prefetch_s1_stream[1] && prefetch_s1_owner[1] == {target_ftq, target_pc}));
  end
  wire capture_prefetch = uncache_to_cache_pending && target_bus_path == NO_PATH && prefetch_alloc &&
    prefetch_s2_target_ports[prefetch_miss_port] && prefetch_line[5:0] == target_pc[10:5] &&
    prefetch_source >= 4'd4 && !$isunknown({prefetch_source, prefetch_line});
  wire target_s2_matches = ifu_s2_valid && ifu_s2_pc == target_pc &&
    ifu_s2_ftq == target_ftq;
  wire demand_target_fire = icache_source < 4'd4 &&
    (capture_demand && demand_sources[icache_source[1:0]] && demand_line == icache_a_line ||
     demand_line_valid && target_demand_sources[icache_source[1:0]] && target_demand_line == icache_a_line);
  wire prefetch_target_fire = icache_source >= 4'd4 &&
    prefetch_line_valid && target_prefetch_source == icache_source && target_prefetch_line == icache_a_line;
  wire new_icache_a = uncache_to_cache_pending && target_bus_path == NO_PATH &&
    icache_a_fire && !icache_flush && !icache_inflight[icache_source];
  wire target_demand_accept = new_icache_a && demand_target_fire;
  wire target_prefetch_accept = new_icache_a && prefetch_target_fire;
  wire target_s0_accept = ifu_s0_accept && ifu_s0_owner == {target_ftq, target_pc};
  // Confirm the issued physical line when the target with the expected tag reaches IFU.
  wire verified_target_prefetch = uncache_to_cache_pending && target_bus_path == NO_PATH &&
    !target_accepted_by_ifu && target_s0_accept && !icache_flush &&
    ((target_prefetch_issued && issued_prefetch_line == ifu_s0_line) ||
     (target_prefetch_accept && icache_a_line == ifu_s0_line));
  wire target_cacheable_response = uncache_to_cache_pending && target_bus_path == NO_PATH &&
    !target_accepted_by_ifu && target_s0_accept && !icache_flush && main_ifu_fire &&
    stage_valid[0] && stage_cacheable[0] && stage_owner[0] == ifu_s0_owner &&
    main_missing_lines == 4'b0 && main_lines[0] == ifu_s0_line;
  wire uncache_target_fire = cache_to_uncache_pending && target_bus_path == NO_PATH &&
    target_accepted_by_ifu && target_s2_matches && !ifu_s2_flush && uncache_a_fire &&
    uncache_a_beat[44:3] == ifu_s2_line;
  wire device_target_fire = uncache_target_fire && !uncache_backing_memory && !uncache_page_nc;
  wire nc_target_fire = uncache_target_fire && nc_a_fire;
  wire [15:0] old_sources_remaining =
    old_icache_sources & (icache_pending_after_bus | {12'b0, demand_waiting_a});
  wire old_nc_returns = old_nc_response_pending && old_entry_return_checked && returned_entry_owner == old_owner;
  wire recovery_active = redirected_path != NO_PATH && !backend_redirect && !redirect_applied;
  wire translation_context_stable = host_translation_active &&
    !$isunknown(host_translation_context) && host_translation_context == previous_translation_context;
  // An SFENCE reaches ITLB storage independently of the backend redirect path.
  wire track_fence_for_recovery = recovery_active && cache_to_uncache_pending;
  wire [56:0] fence_owner = track_fence_for_recovery ? old_owner : source_owner;
  wire [35:0] fence_owner_ppn = track_fence_for_recovery ? old_ppn : source_ppn;
  wire [15:0] host_asid = host_translation_context[61:46];
  wire fence_owner_valid = track_fence_for_recovery || source_path == ICACHE_PATH;
  wire [47:0] fence_slots;
  wire [47:0] cleared_fence_slots;
  wire [47:0] itlb_read_hits;

  typedef struct packed {
    logic valid;
    logic [1:0] stage;
    logic global_mapping;
    logic [15:0] asid;
    logic [34:0] tag;
    logic [7:0] valid_sectors;
    logic [1:0] level;
    logic napot;
    logic [1:0] pbmt;
    logic [32:0] ppn;
    logic [7:0][2:0] ppn_low;
  } itlb_slot_t;

  function automatic logic covers_vpn(input itlb_slot_t entry, input logic [37:0] vpn);
    int ignored_bits;
    ignored_bits = entry.level != 2'd0 ? 9 * int'(entry.level) : entry.napot ? 4 : 3;
    return ({entry.tag, 3'b0} >> ignored_bits) == (vpn >> ignored_bits) &&
      entry.valid_sectors[vpn[2:0]];
  endfunction

  function automatic itlb_slot_t installed_mapping(input itlb_slot_t response);
    if (response.level != 2'd0 || response.napot) response.valid_sectors = '1;
    return response;
  endfunction

  function automatic logic [35:0] translated_ppn(input itlb_slot_t entry, input logic [37:0] vpn);
    case (entry.level)
      2'd3: return {entry.ppn[32:24], vpn[26:0]};
      2'd2: return {entry.ppn[32:15], vpn[17:0]};
      2'd1: return {entry.ppn[32:6], vpn[8:0]};
      2'd0: return entry.napot ? {entry.ppn[32:1], vpn[3:0]} :
        {entry.ppn, entry.ppn_low[vpn[2:0]]};
      default: return 'x;
    endcase
  endfunction

  logic [47:0] adjacent_itlb_matches;
  logic [35:0] adjacent_resident_ppn;
  logic adjacent_resident_pte_executable;
  wire [37:0] adjacent_permission_vpn = adjacent_permission_pc[48:11];
  wire adjacent_pc_canonical = host_translation_context[65:62] == 4'd8 ?
    adjacent_permission_pc[49:38] == {12{adjacent_permission_pc[37]}} :
    host_translation_context[65:62] == 4'd9 &&
    adjacent_permission_pc[49:47] == {3{adjacent_permission_pc[46]}};

  always_comb begin
    adjacent_resident_ppn = '0;
    adjacent_resident_pte_executable = 1'b0;
    for (int way = 0; way < 48; ++way) begin
      itlb_slot_t entry;
      logic [5:0] exec_perm;
      entry = itlb_slots[way][124:0];
      exec_perm = itlb_execute_permissions[way];
      // Count matching faulted or non-executable entries too, so multiple matches cannot grant permission.
      adjacent_itlb_matches[way] = entry.valid && entry.stage == 2'd0 &&
        (entry.global_mapping || entry.asid == host_asid) && covers_vpn(entry, adjacent_permission_vpn);
      if (adjacent_itlb_matches[way]) begin
        adjacent_resident_ppn = translated_ppn(entry, adjacent_permission_vpn);
        adjacent_resident_pte_executable = exec_perm == {2'b00, 2'b11,
          host_translation_context[1:0] == 2'd0, 1'b1} && entry.pbmt != 2'd3 &&
          (host_translation_context[65:62] == 4'd9 || entry.level != 2'd3);
      end
    end
  end
  wire adjacent_resident_lookup_known = host_translation_active === 1'b1 && adjacent_pc_canonical === 1'b1 &&
    !$isunknown(adjacent_itlb_matches);
  // Only a confirmed miss permits a fallback to the earlier PrefetchPipe result.
  wire adjacent_resident_present = !adjacent_resident_lookup_known || (|adjacent_itlb_matches);
  wire adjacent_resident_executable = adjacent_resident_lookup_known && $onehot(adjacent_itlb_matches) &&
    adjacent_resident_pte_executable === 1'b1 && !$isunknown(adjacent_resident_ppn);

  for (genvar way = 0; way < 48; ++way) begin : fence_slot
    wire itlb_slot_t entry = itlb_slots[way][124:0];
    assign itlb_read_hits[way] = itlb_slots[way][125];
    assign fence_slots[way] = fence_owner_valid && translation_context_stable && fence_valid &&
      entry.valid && entry.stage == 2'd0 && entry.pbmt == 2'd0 &&
      (entry.global_mapping || entry.asid == host_asid) &&
      covers_vpn(entry, fence_owner[48:11]) &&
      translated_ppn(entry, fence_owner[48:11]) == fence_owner_ppn &&
      (fence_all_addresses || covers_vpn(entry, fence_vpn)) &&
      (fence_all_asids || (!entry.global_mapping && fence_asid == entry.asid));
    assign cleared_fence_slots[way] = preceding_fence_slots[way] && (entry.valid === 1'b0);
  end
  wire fence_cleared_owner = translation_context_stable && fence_owner_valid &&
    {pending_fence_owner, pending_fence_ppn} == {fence_owner, fence_owner_ppn} && (|cleared_fence_slots);
  wire redirect_source_fenced = translation_context_stable &&
    (fence_cleared_owner || (fence_observed && {fenced_owner, fenced_ppn} == {source_owner, source_ppn}));
  wire capture_nc_translation = track_fence_for_recovery && (source_fenced || fence_cleared_owner) &&
    !target_accepted_by_ifu && !fence_valid && !icache_flush &&
    translation_context_stable && target_translation_valid &&
    target_translation_owner == {target_ftq, target_pc} && !$isunknown(target_translation_ppn);
  wire s0_matches_nc_translation = target_s0_accept && !fence_valid && !icache_flush &&
    ((target_translation_recorded && recorded_translation_ppn == ifu_s0_line[41:6]) ||
     (capture_nc_translation && target_translation_ppn == ifu_s0_line[41:6]));
  wire [37:0] target_vpn = target_pc[48:11];
  wire walk_owner_current = target_translation_owner == {target_ftq, target_pc};
  wire recovery_failed;
  wire follow_target_walk = track_fence_for_recovery && translation_context_stable &&
    (source_fenced || fence_cleared_owner) && !fence_valid && !icache_flush && !walk_pipeline_flush &&
    !(target_prefetch_flushed && walk_owner_current && walk_state != WALK_TRANSLATION_USED) &&
    !checker_redirect && recovery_failed === 1'b0;
  // PTWFilterEntry allocates directly from the always-ready ITLB request.
  wire target_filter_enqueue = target_walk_request && walk_owner_current && !target_accepted_by_ifu &&
    filter_enqueue && filter_enqueue_stage_one &&
    filter_enqueue_vpn == target_vpn;
  wire target_filter_issue = filter_issue && filter_issue_vpn == target_vpn &&
    filter_issue_slot == target_filter_slot;
  wire target_filter_slot_reused = filter_enqueue && filter_enqueue_slot == target_filter_slot;
  wire itlb_slot_t response_mapping = external_walk_mapping;
  wire itlb_slot_t response_vpn_range = installed_mapping(response_mapping);
  wire external_host_response = external_walk_response && external_walk_no_fault &&
    !$isunknown(response_mapping) && response_mapping.valid && response_mapping.stage == 2'd0;
  wire external_host_request = external_walk_request && external_walk_stage_one && !$isunknown(external_walk_vpn);
  wire [WALK_SLOTS-1:0] observed_pending_walks = external_walks_pending == '0 ? '0 : external_walk_valid;
  wire external_history_current = external_walk_count_valid &&
    (external_walks_pending == '0 ||
     (external_walk_history_known && external_walks_pending == 16'($countones(external_walk_valid))));
  wire external_response_owned = external_history_current &&
    !$isunknown({external_current_response_match, external_pending_response_matches}) &&
    $onehot({external_current_response_match, external_pending_response_matches});
  wire external_response_to_current = external_response_owned && external_current_response_match;
  wire target_external_request = external_host_request && external_walk_vpn == target_vpn &&
    external_walk_history_after && (external_response_to_current || external_walk_free_slot >= 0);
  wire target_external_response = external_host_response &&
    response_mapping.pbmt == 2'd1 && (response_mapping.global_mapping || response_mapping.asid == host_asid) &&
    covers_vpn(response_vpn_range, target_vpn);
  wire matching_target_refill = filter_response_slots[target_filter_slot] && itlb_refill && itlb_refill_way < 6'd48 &&
    itlb_refill_mapping == target_walk_mapping;
  wire itlb_slot_t refill_mapping = target_walk_mapping;
  wire [35:0] refill_ppn = translated_ppn(refill_mapping, target_vpn);
  wire target_way_still_owned = !itlb_refill || itlb_refill_way != target_refill_way;
  wire target_mapping_installed = itlb_slots[target_refill_way][124:0] == installed_mapping(refill_mapping);
  wire target_read_selects_refill = target_itlb_bypass ? preceding_target_refill :
    itlb_read_hits == (48'b1 << target_refill_way);
  wire target_consumes_refill = target_itlb_read && walk_owner_current &&
    target_mapping_installed && target_way_still_owned && target_read_selects_refill && target_itlb_ppn == refill_ppn;
  wire target_way_lookup_uses_refill = capture_nc_translation && target_translation_ppn == refill_ppn;
  wire target_uncache_enqueue = ibuffer_enqueued_pred_taken === 1'b0 &&
    ((target_bus_path == NC_PATH && nc_delivery) || (target_bus_path == DEVICE_PATH && device_delivery));
  wire valid_target_enqueue = target_accepted_by_ifu && target_s2_matches && !ifu_s2_flush &&
    ibuffer_first[54:48] == target_ftq && !$isunknown(ibuffer_first) &&
    ((target_bus_path == ICACHE_PATH && cacheable_delivery && ifu_s2_line == target_icache_line) ||
     target_uncache_enqueue);
  wire valid_target_backend = target_enqueued && backend_first_valid && !backend_first_fault &&
    backend_first == target_first_instruction &&
    (target_bus_path == ICACHE_PATH || backend_first_pred_taken === 1'b0);
  wire first_enqueue = ibuffer_enqueues && !target_enqueued;
  wire first_backend = backend_accepts && !target_accepted_by_backend;
  wire [5:0][6:0] stage_ftq = {
    stage_second_ftq, stage_owner[2][56:50], stage_owner[1][56:50], stage_owner[0][56:50]};
  wire [2:0] cacheable_stages = stage_valid & stage_cacheable;
  wire [5:0] stage_cacheable_owner = {cacheable_stages & stage_second_valid, cacheable_stages};
  logic [5:0] younger_cacheable_owners, discarded_reused;
  logic commit_reports_discarded_ftq, redirect_commit_reports_discarded_ftq;
  always_comb begin
    commit_reports_discarded_ftq = 1'b0;
    redirect_commit_reports_discarded_ftq = 1'b0;
    for (int owner = 0; owner < 6; ++owner) begin
      logic [6:0] distance_from_redirect;
      distance_from_redirect = stage_ftq[owner] - redirect_source_ftq;
      younger_cacheable_owners[owner] = stage_cacheable_owner[owner] === 1'b1 && !$isunknown(distance_from_redirect) &&
        distance_from_redirect inside {[7'd1:7'd63]};
      discarded_reused[owner] = 1'b0;
      for (int lane = 0; lane < 8; ++lane)
        discarded_reused[owner] |= backend_accepted_lanes[lane] === 1'b1 &&
          backend_lane_ftq[lane] === discarded_ftq[owner];
      commit_reports_discarded_ftq |= discarded_awaiting_reuse[owner] &&
        backend_commit_valid === 1'b1 && backend_commit_ftq === discarded_ftq[owner];
      redirect_commit_reports_discarded_ftq |= younger_cacheable_owners[owner] &&
        backend_commit_valid === 1'b1 && backend_commit_ftq === stage_ftq[owner];
    end
  end
  wire commit_endpoint_known = backend_commit_valid === 1'b0 ||
    (backend_commit_valid === 1'b1 && !$isunknown(backend_commit_ftq));
  wire mmio_discarded_commit_violation = target_bus_path == DEVICE_PATH &&
    (discarded_commit_violation_seen || commit_reports_discarded_ftq);
  assign recovery_failed = (old_nc_returns && unit_response !== 1'b0) ||
    (ifu_s0_accept && !target_accepted_by_ifu && ifu_s0_owner !== {target_ftq, target_pc}) ||
    (uncache_to_cache_pending && target_accepted_by_ifu && target_s2_matches && !ifu_s2_flush &&
      ifu_uncache_req_valid !== 1'b0) ||
    (ibuffer_flushed && !ibuffer_flush &&
     ((cache_to_uncache_pending && redirect_stream_verified !== 1'b1) ||
      (first_enqueue && !valid_target_enqueue) || (first_backend && !valid_target_backend))) ||
    mmio_discarded_commit_violation;
  wire verified_recovery = recovery_active && ibuffer_flushed && !ibuffer_flush && !checker_redirect &&
    !recovery_failed && old_sources_remaining == '0 && (!old_nc_response_pending || old_nc_returns) &&
    (target_accepted_by_backend || (first_backend && valid_target_backend));
  wire mmio_recovery_without_discarded_ftq_commit = verified_recovery && target_bus_path == DEVICE_PATH &&
    observed_discarded_ftq && discarded_commit_check_clean && commit_endpoint_known &&
    !commit_reports_discarded_ftq;
  wire first_cacheable_target_enqueue = recovery_active && ibuffer_flushed && !ibuffer_flush &&
    !checker_redirect && recovery_failed === 1'b0 && target_bus_path == ICACHE_PATH &&
    first_enqueue && valid_target_enqueue;
  wire cacheable_recovery_verified_now = verified_recovery && target_bus_path == ICACHE_PATH;
  wire complete_cacheable_recovery = cacheable_window_pending && !backend_redirect && !redirect_applied &&
    !ibuffer_flush && !checker_redirect && (!recovery_active || recovery_failed === 1'b0) &&
    (cacheable_window_completed || cacheable_window_delivered) &&
    (cacheable_recovery_verified || cacheable_recovery_verified_now);
  wire cacheable_prefix_traffic_clean = raw_uncache_a_fire === 1'b0 && ifu_uncache_req_valid === 1'b0;
  wire complete_cacheable_prefix = cacheable_prefix_pending && !backend_redirect && !redirect_applied &&
    !ibuffer_flush && !checker_redirect && (!recovery_active || recovery_failed === 1'b0) &&
    (cacheable_prefix_completed || (cacheable_prefix_delivered && cacheable_prefix_traffic_clean)) &&
    (cacheable_recovery_verified || cacheable_recovery_verified_now);

  // The directed NC stream begins at a 32-byte boundary and covers four 8-byte beats.
  wire nc_block_owner_matches = ifu_s2_valid && !ifu_s2_flush &&
    {ifu_s2_ftq, ifu_s2_pc} == {nc_block_ftq, nc_block_pc};
  wire [44:0] nc_block_expected_beat = {nc_block_phys_base, nc_block_pc[3:2]};
  wire nc_block_first_a = nc_block_state == NC_BLOCK_FIRST_A && raw_uncache_a_fire && nc_target_fire &&
    uncache_a_beat[2:0] == nc_block_pc[4:2];
  wire nc_block_next_a = nc_block_state == NC_BLOCK_NEXT_A && raw_uncache_a_fire &&
    nc_block_owner_matches && nc_a_fire &&
    uncache_a_beat == nc_block_expected_beat && uncache_a_beat[44:3] == ifu_s2_line;
  wire nc_block_resend_a = nc_block_state == NC_BLOCK_ENQUEUE && raw_uncache_a_fire &&
    nc_block_owner_matches && !nc_block_resend_seen &&
    uncache_resend_a_fire && uncache_backing_memory && uncache_page_nc && (&nc_block_pc[1:0]) &&
    nc_block_pc[3:2] != 2'd3 && uncache_a_beat == nc_block_expected_beat + 45'd1;
  wire [4:0] nc_block_instruction_end = {1'b0, nc_block_pc[3:0]} + (ibuffer_first[32] ? 5'd1 : 5'd2);
  wire nc_block_needs_resend = (&nc_block_pc[1:0]) && !ibuffer_first[32];
  wire nc_block_enqueue_matches = nc_block_state == NC_BLOCK_ENQUEUE && nc_block_owner_matches &&
    nc_delivery && ibuffer_first[54:48] == nc_block_ftq && !$isunknown(ibuffer_first) &&
    ibuffer_enqueued_pred_taken === 1'b0 && nc_block_instruction_end <= 5'd16 &&
    nc_block_resend_seen == nc_block_needs_resend;
  wire [4:0] nc_block_unaccepted = nc_block_enqueued - nc_block_accepted;
  wire [7:0] nc_block_prefix_lanes = backend_accepted_lanes &
    8'((9'b1 << (nc_block_unaccepted > 5'd8 ? 5'd8 : nc_block_unaccepted)) - 9'b1);
  wire [4:0] nc_block_accepted_after = nc_block_accepted + 5'($countones(nc_block_prefix_lanes));
  wire nc_block_prefix_clean = (nc_block_prefix_lanes & backend_fault_lanes) === 8'b0;
  wire nc_block_still_collecting = nc_block_state != NC_BLOCK_BACKEND;
  wire nc_block_bad_event = ibuffer_flushed && !ibuffer_flush &&
    (redirect_stream_verified !== 1'b1 || !nc_block_prefix_clean ||
     (nc_block_still_collecting &&
      ((raw_uncache_a_fire !== 1'b0 && (nc_block_first_a || nc_block_next_a || nc_block_resend_a) !== 1'b1) ||
       (ibuffer_enqueues && nc_block_enqueue_matches !== 1'b1))));
  wire nc_block_recovery_verified_now = verified_recovery && target_bus_path == NC_PATH;
  wire complete_nc_block = nc_block_state == NC_BLOCK_BACKEND && !backend_redirect && !redirect_applied &&
    !ibuffer_flush && !checker_redirect && !nc_block_bad_event && (!recovery_active || recovery_failed === 1'b0) &&
    nc_block_accepted_after == nc_block_enqueued && (&nc_block_beats) &&
    (nc_block_recovery_verified || nc_block_recovery_verified_now);

  always_ff @(posedge clock) begin
    if (reset || backend_redirect || redirect_applied) begin
      nc_block_state <= !reset && redirect_applied && source_path == ICACHE_PATH &&
        !$isunknown({redirect_pc, redirect_ftq}) && redirect_pc[3:0] == 4'b0 ? NC_BLOCK_FIRST_A : NC_BLOCK_IDLE;
      nc_block_pc <= redirect_pc;
      nc_block_ftq <= redirect_ftq;
      nc_block_beats <= '0;
      nc_block_enqueued <= '0;
      nc_block_accepted <= '0;
      nc_block_recovery_verified <= 1'b0;
      nc_block_resend_seen <= 1'b0;
    end else if (checker_redirect || (ibuffer_flush && ibuffer_flushed) || complete_nc_block || nc_block_bad_event ||
        (recovery_active && recovery_failed !== 1'b0)) begin
      nc_block_state <= NC_BLOCK_IDLE;
      nc_block_recovery_verified <= 1'b0;
    end else if (nc_block_state != NC_BLOCK_IDLE) begin
      if (nc_block_recovery_verified_now) nc_block_recovery_verified <= 1'b1;
      nc_block_accepted <= nc_block_accepted_after;
      if (nc_block_first_a) nc_block_phys_base <= uncache_a_beat[44:2];
      if (nc_block_first_a || nc_block_next_a) begin
        nc_block_state <= NC_BLOCK_ENQUEUE;
        nc_block_resend_seen <= 1'b0;
      end else if (nc_block_resend_a) nc_block_resend_seen <= 1'b1;
      if (nc_block_first_a || nc_block_next_a || nc_block_resend_a) nc_block_beats[uncache_a_beat[1:0]] <= 1'b1;
      if (ibuffer_enqueues && nc_block_enqueue_matches) begin
        nc_block_enqueued <= nc_block_enqueued + 5'd1;
        nc_block_pc <= nc_block_pc + (ibuffer_first[32] ? 50'd1 : 50'd2);
        nc_block_ftq <= nc_block_ftq + 7'd1;
        nc_block_state <= nc_block_instruction_end == 5'd16 ? NC_BLOCK_BACKEND : NC_BLOCK_NEXT_A;
      end
    end
  end

  // Only entries strictly younger than the redirect's source are wholly discarded.
  // A reused pointer becomes eligible again after verified decode acceptance, not allocation.
  always_ff @(posedge clock) begin
    if (reset || redirect_applied || backend_redirect) begin
      discarded_awaiting_reuse <= '0;
      observed_discarded_ftq <= 1'b0;
      discarded_commit_check_clean <= 1'b0;
      discarded_commit_violation_seen <= 1'b0;
      if (!reset && redirect_applied && source_path == ICACHE_PATH) begin
        discarded_awaiting_reuse <= younger_cacheable_owners;
        observed_discarded_ftq <= |younger_cacheable_owners;
        discarded_commit_check_clean <= commit_endpoint_known && !redirect_commit_reports_discarded_ftq;
        discarded_commit_violation_seen <= redirect_commit_reports_discarded_ftq;
        discarded_ftq <= stage_ftq;
      end
    end else if (recovery_active && cache_to_uncache_pending) begin
      if (!commit_endpoint_known || commit_reports_discarded_ftq)
        discarded_commit_check_clean <= 1'b0;
      if (commit_reports_discarded_ftq) discarded_commit_violation_seen <= 1'b1;
      if (ibuffer_flushed && !ibuffer_flush && redirect_stream_verified === 1'b1)
        discarded_awaiting_reuse <= discarded_awaiting_reuse & ~discarded_reused;
    end
  end

  // A response can cover several request VPNs. Include the current handshake
  // as a candidate, and retain old requests across a fence or redirect.
  always_comb begin
    for (int slot = 0; slot < WALK_SLOTS; ++slot)
      external_pending_response_matches[slot] = external_host_response && observed_pending_walks[slot] &&
        covers_vpn(response_vpn_range, external_walk_slot_vpn[slot]);
    external_current_response_match = external_host_response && external_host_request &&
      covers_vpn(response_vpn_range, external_walk_vpn);
  end

  always_comb begin
    external_walk_valid_after = observed_pending_walks;
    if (external_response_owned)
      external_walk_valid_after &= ~external_pending_response_matches;
    external_walk_free_slot = -1;
    for (int slot = 0; slot < WALK_SLOTS; ++slot)
      if (external_walk_free_slot < 0 && !external_walk_valid_after[slot])
        external_walk_free_slot = slot;
    external_walk_history_after = external_history_current &&
      !$isunknown({external_walk_request, external_walk_response}) &&
      (!external_walk_response || external_response_owned) &&
      (!external_walk_request ||
        (external_host_request && (external_response_to_current || external_walk_free_slot >= 0)));
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      external_walk_valid <= '0;
      external_walk_history_known <= 1'b1;
    end else begin
      external_walk_history_known <= external_walk_history_after;
      external_walk_valid <= external_walk_valid_after;
      if (external_walk_request && external_walk_history_after && !external_response_to_current) begin
        external_walk_valid[external_walk_free_slot] <= 1'b1;
        external_walk_slot_vpn[external_walk_free_slot] <= external_walk_vpn;
      end
    end
  end

  always_ff @(posedge clock) begin
    if (reset || backend_redirect || redirect_applied || ibuffer_flush || checker_redirect ||
        (recovery_active && recovery_failed !== 1'b0) || complete_cacheable_recovery) begin
      cacheable_window_pending <= 1'b0;
      cacheable_window_completed <= 1'b0;
    end else begin
      if (first_cacheable_target_enqueue) cacheable_window_pending <= 1'b1;
      if (cacheable_window_pending && cacheable_window_delivered) cacheable_window_completed <= 1'b1;
    end
  end

  // Keep the recovery result until both the first-window and the eight-instruction observations can use it.
  always_ff @(posedge clock) begin
    if (reset || backend_redirect || redirect_applied || checker_redirect || (ibuffer_flush && ibuffer_flushed) ||
        (recovery_active && recovery_failed !== 1'b0))
      cacheable_recovery_verified <= 1'b0;
    else if (cacheable_recovery_verified_now) cacheable_recovery_verified <= 1'b1;

    if (reset || backend_redirect || redirect_applied) begin
      cacheable_prefix_pending <= !reset && redirect_applied && source_path == NC_PATH && raw_uncache_a_fire === 1'b0;
      cacheable_prefix_completed <= 1'b0;
    end else if (checker_redirect || (ibuffer_flush && ibuffer_flushed) ||
        (recovery_active && recovery_failed !== 1'b0) || complete_cacheable_prefix ||
        (!cacheable_prefix_completed && !cacheable_prefix_traffic_clean)) begin
      cacheable_prefix_pending <= 1'b0;
      cacheable_prefix_completed <= 1'b0;
    end else if (cacheable_prefix_pending && cacheable_prefix_delivered) begin
      cacheable_prefix_completed <= 1'b1;
    end
  end

  // External responses carry VPN and attributes but no request identifier.
  // Preserve pending traffic across fence and redirect to exclude an older response.
  always_ff @(posedge clock) begin
    if (reset) begin
      external_walks_pending <= '0;
      external_walk_count_valid <= 1'b1;
    end else if ($isunknown({external_walk_request, external_walk_response})) begin
      external_walk_count_valid <= 1'b0;
    end else if (external_walk_request && !external_walk_response) begin
      if (&external_walks_pending) external_walk_count_valid <= 1'b0;
      else external_walks_pending <= external_walks_pending + 16'd1;
    end else if (external_walk_response && !external_walk_request) begin
      if (external_walks_pending == '0) external_walk_count_valid <= 1'b0;
      else external_walks_pending <= external_walks_pending - 16'd1;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || follow_target_walk !== 1'b1) begin
      walk_state <= WALK_IDLE;
      preceding_target_refill <= 1'b0;
      target_walk_overlapped <= 1'b0;
    end else begin
      preceding_target_refill <= walk_state == WAIT_REFILL && matching_target_refill;
      case (walk_state)
        WALK_IDLE: if (target_filter_enqueue) begin
          target_filter_slot <= filter_enqueue_slot;
          walk_state <= FILTER_QUEUED;
        end
        FILTER_QUEUED: begin
          if (target_filter_issue) walk_state <= REPEATER_QUEUED;
          else if (target_filter_slot_reused ||
                   (filter_advance_issue && filter_issue_slot == target_filter_slot))
            walk_state <= WALK_IDLE;
        end
        REPEATER_QUEUED: begin
          if (target_filter_slot_reused) walk_state <= WALK_IDLE;
          else if (external_walk_request) begin
            target_walk_overlapped <= external_walks_pending != '0;
            if (target_external_request !== 1'b1) walk_state <= WALK_IDLE;
            else if (!external_response_to_current) begin
              target_external_slot <= 3'(external_walk_free_slot);
              walk_state <= EXTERNAL_PENDING;
            end else if (target_external_response) begin
              target_walk_mapping <= external_walk_mapping;
              walk_state <= WAIT_REPEATER_RESPONSE;
            end else walk_state <= WALK_IDLE;
          end
        end
        EXTERNAL_PENDING: begin
          if (external_walk_request) target_walk_overlapped <= 1'b1;
          if (external_walk_history_after !== 1'b1 || target_filter_slot_reused) walk_state <= WALK_IDLE;
          else if (external_response_owned && external_pending_response_matches[target_external_slot]) begin
            if (target_external_response) begin
              target_walk_mapping <= external_walk_mapping;
              walk_state <= WAIT_REPEATER_RESPONSE;
            end else walk_state <= WALK_IDLE;
          end
        end
        // PTWRepeaterNB and PTWFilter each register the response. Entry match
        // and the ITLB storage write occur together on the second cycle.
        WAIT_REPEATER_RESPONSE: walk_state <= target_filter_slot_reused ? WALK_IDLE : WAIT_REFILL;
        WAIT_REFILL: begin
          if (matching_target_refill) begin
            target_refill_way <= itlb_refill_way;
            walk_state <= WAIT_ITLB_READ;
          end else walk_state <= WALK_IDLE;
        end
        WAIT_ITLB_READ: begin
          if (target_way_still_owned !== 1'b1 || target_mapping_installed !== 1'b1) walk_state <= WALK_IDLE;
          else if (target_consumes_refill)
            walk_state <= target_way_lookup_uses_refill ? WALK_TRANSLATION_USED : WAIT_WAY_LOOKUP;
        end
        WAIT_WAY_LOOKUP: if (capture_nc_translation)
          walk_state <= target_way_lookup_uses_refill ? WALK_TRANSLATION_USED : WALK_IDLE;
        default: ;
      endcase
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      icache_inflight <= '0;
    end else begin
      icache_inflight <= icache_pending_after_bus;
      if (icache_a_fire) begin
        icache_inflight_lines[icache_source] <= icache_a_line;
        icache_inflight_aliases[icache_source] <= icache_a_alias;
      end
    end
  end

  always_ff @(posedge clock) begin
    previous_translation_context <= host_translation_context;
    if (reset || translation_context_stable !== 1'b1) begin
      preceding_fence_slots <= '0;
      fence_observed <= 1'b0;
    end else begin
      preceding_fence_slots <= fence_slots;
      if (|fence_slots) begin
        pending_fence_owner <= fence_owner;
        pending_fence_ppn <= fence_owner_ppn;
      end
      if (redirect_applied || !fence_owner_valid || {fence_owner, fence_owner_ppn} !== {fenced_owner, fenced_ppn})
        fence_observed <= 1'b0;
      if (fence_cleared_owner) begin
        fenced_owner <= fence_owner;
        fenced_ppn <= fence_owner_ppn;
        fence_observed <= !redirect_applied;
      end
    end
  end

  always_ff @(posedge clock) begin
    if (reset || redirect_applied || backend_redirect) begin
      redirected_path <= !reset && redirect_applied && !$isunknown({redirect_pc, redirect_ftq}) ?
        source_path : NO_PATH;
      target_bus_path <= NO_PATH;
      target_icache_ready_from_main <= 1'b0;
      demand_line_valid <= 1'b0;
      prefetch_s2_target_ports <= '0;
      prefetch_line_valid <= 1'b0;
      target_prefetch_issued <= 1'b0;
      ibuffer_flushed <= !reset && redirect_applied && ibuffer_flush;
      target_accepted_by_ifu <= 1'b0;
      target_enqueued <= 1'b0;
      target_accepted_by_backend <= 1'b0;
      target_translation_recorded <= 1'b0;
      target_translation_matches_s0 <= 1'b0;
      old_icache_sources <= !reset && redirect_applied && source_path == ICACHE_PATH ?
        discarded_issued_sources | {12'b0, discarded_waiting_sources} : '0;
      old_nc_response_pending <= !reset && redirect_applied && canceled_nc_entry;
      if (!reset && redirect_applied) begin
        target_pc <= redirect_pc;
        target_ftq <= redirect_ftq;
        old_owner <= source_owner;
        old_ppn <= source_ppn;
        old_response_expected <= canceled_nc_entry || (source_path == ICACHE_PATH && (|discarded_issued_sources));
        source_fenced <= redirect_source_fenced;
        source_in_ifu <= oldest_stage != 2'd0;
      end
    end else if (recovery_active) begin
      if (ibuffer_flush) ibuffer_flushed <= 1'b1;
      if (checker_redirect || recovery_failed !== 1'b0 || verified_recovery)
        redirected_path <= NO_PATH;
      if (!target_accepted_by_ifu && target_s0_accept) begin
        target_accepted_by_ifu <= 1'b1;
        target_translation_matches_s0 <= s0_matches_nc_translation;
      end

      if (translation_context_stable !== 1'b1) begin
        source_fenced <= 1'b0;
        target_translation_recorded <= 1'b0;
        target_translation_matches_s0 <= 1'b0;
      end else begin
        if (fence_cleared_owner) source_fenced <= 1'b1;
        if (fence_valid || icache_flush)
          target_translation_recorded <= 1'b0;
        else if (capture_nc_translation) begin
          target_translation_recorded <= 1'b1;
          recorded_translation_ppn <= target_translation_ppn;
        end
      end

      old_icache_sources <= old_sources_remaining;
      if (icache_a_fire && old_icache_sources[icache_source]) old_response_expected <= 1'b1;
      if (old_nc_returns) old_nc_response_pending <= 1'b0;
      if (target_demand_accept || verified_target_prefetch || target_cacheable_response) begin
        target_bus_path <= ICACHE_PATH;
        target_icache_line <= target_demand_accept ? icache_a_line : ifu_s0_line;
        target_icache_ready_from_main <= target_cacheable_response &&
          !target_demand_accept && !verified_target_prefetch;
      end else if (nc_target_fire) begin
        target_bus_path <= NC_PATH;
      end else if (device_target_fire) begin
        target_bus_path <= DEVICE_PATH;
      end
      if (ibuffer_flushed && !ibuffer_flush && first_enqueue && valid_target_enqueue) begin
        target_enqueued <= 1'b1;
        target_first_instruction <= ibuffer_first;
      end
      if (ibuffer_flushed && !ibuffer_flush && first_backend && valid_target_backend)
        target_accepted_by_backend <= 1'b1;

      if (icache_flush) begin
        demand_line_valid <= 1'b0;
        prefetch_s2_target_ports <= '0;
        prefetch_line_valid <= 1'b0;
        target_prefetch_issued <= 1'b0;
      end else begin
        if (prefetch_s1_to_s2)
          prefetch_s2_target_ports <= prefetch_s1_target_ports;
        else if (prefetch_s2_done)
          prefetch_s2_target_ports <= '0;
        if (target_prefetch_accept) begin
          target_prefetch_issued <= 1'b1;
          issued_prefetch_line <= icache_a_line;
        end
        if (capture_demand) begin
          demand_line_valid <= 1'b1;
          target_demand_line <= demand_line;
          target_demand_sources <= demand_sources;
        end
        if (capture_prefetch) begin
          prefetch_line_valid <= 1'b1;
          target_prefetch_line <= prefetch_line;
          target_prefetch_source <= prefetch_source;
        end else if ((icache_a_fire && icache_source == target_prefetch_source) ||
                     (prefetch_alloc && prefetch_source == target_prefetch_source)) begin
          prefetch_line_valid <= 1'b0;
        end
      end
    end
  end

  covergroup frontend_fetch_path_cg with function sample(
    logic cache_request, logic nc_request, logic device_request, path_e delivered_path,
    logic delivered, logic in_ifu, logic fenced_translation, logic walked, logic walked_with_overlap,
    logic drained_old_response,
    logic cacheable_response_from_main, logic complete_cacheable_window, logic complete_cacheable_first_eight,
    logic complete_nc_target_block, logic mmio_no_discarded_ftq_commit);
    option.per_instance = 1;

    nc_to_icache_redirect_cp: coverpoint cache_request {
      bins redirect_from_pending_nc_issues_target_icache_line = {1'b1};
    }
    icache_to_nc_redirect_cp: coverpoint nc_request {
      bins redirect_from_pending_icache_issues_target_nc_request = {1'b1};
    }
    fenced_nc_request_cp: coverpoint nc_request iff (fenced_translation) {
      bins nc_request_uses_target_translation_after_old_sfence = {1'b1};
    }
    icache_to_device_redirect_cp: coverpoint device_request {
      bins redirect_from_pending_icache_issues_target_device_request = {1'b1};
    }
    verified_redirect_delivery_cp: coverpoint {in_ifu, delivered_path} iff (delivered) {
      bins mainpipe_nc_to_icache_delivers_redirect_target = {{1'b0, ICACHE_PATH}};
      bins mainpipe_cacheable_to_nc_delivers_redirect_target = {{1'b0, NC_PATH}};
      bins mainpipe_cacheable_to_device_delivers_redirect_target = {{1'b0, DEVICE_PATH}};
      bins ifu_nc_to_icache_delivers_redirect_target = {{1'b1, ICACHE_PATH}};
      bins ifu_cacheable_to_nc_delivers_redirect_target = {{1'b1, NC_PATH}};
      bins ifu_cacheable_to_device_delivers_redirect_target = {{1'b1, DEVICE_PATH}};
    }
    fenced_icache_to_nc_cp: coverpoint fenced_translation iff (delivered && delivered_path == NC_PATH) {
      bins old_translation_invalidated_and_nc_target_translation_delivers = {1'b1};
    }
    fenced_icache_to_nc_walk_cp: coverpoint walked
      iff (delivered && delivered_path == NC_PATH && fenced_translation) {
        bins nc_target_uses_refill_from_owned_external_page_walk = {1'b1};
    }
    fenced_nc_overlapping_walk_cp: coverpoint walked_with_overlap
      iff (delivered && delivered_path == NC_PATH && fenced_translation) {
        bins nc_target_uses_uniquely_owned_refill_with_parallel_page_walk = {1'b1};
    }
    old_response_drained_cp: coverpoint delivered_path iff (delivered && drained_old_response) {
      bins nc_response_drains_and_icache_target_delivers = {ICACHE_PATH};
      bins icache_response_drains_and_nc_target_delivers = {NC_PATH};
      bins icache_response_drains_and_device_target_delivers = {DEVICE_PATH};
    }
    nc_to_icache_ready_response_cp: coverpoint cacheable_response_from_main iff (delivered) {
      bins nc_redirect_delivers_target_from_ready_cacheable_response = {1'b1};
    }
    nc_to_icache_window_cp: coverpoint complete_cacheable_window {
      bins nc_redirect_delivers_every_lane_of_first_cacheable_window = {1'b1};
    }
    nc_to_icache_eight_instructions_cp: coverpoint complete_cacheable_first_eight {
      bins nc_redirect_delivers_eight_contiguous_cacheable_instructions_without_uncache_issue = {1'b1};
    }
    icache_to_nc_block_cp: coverpoint complete_nc_target_block {
      bins cacheable_redirect_then_nc_fetches_four_beats_and_delivers_aligned_block = {1'b1};
    }
    mmio_discarded_ftq_commit_cp: coverpoint mmio_no_discarded_ftq_commit {
      bins device_recovery_completes_without_commit_of_unreused_discarded_ftq = {1'b1};
    }
  endgroup

  frontend_fetch_path_cg path_cov = new;

  always @(posedge clock) begin
    if (!reset && ((recovery_active && !checker_redirect && recovery_failed === 1'b0) ||
        complete_cacheable_recovery || complete_cacheable_prefix || complete_nc_block))
      path_cov.sample(target_demand_accept || verified_target_prefetch, nc_target_fire, device_target_fire, target_bus_path,
        verified_recovery, source_in_ifu, translation_context_stable && (source_fenced || fence_cleared_owner) &&
        target_translation_matches_s0, walk_state == WALK_TRANSLATION_USED,
        walk_state == WALK_TRANSLATION_USED && target_walk_overlapped, old_response_expected,
        target_icache_ready_from_main, complete_cacheable_recovery, complete_cacheable_prefix, complete_nc_block,
        mmio_recovery_without_discarded_ftq_commit);
  end
endmodule

module frontend_uncache_path_event_funcov (
  input logic clock,
  input logic reset,
  input logic backend_redirect,
  input logic icache_a_fire,
  input logic uncache_a_fire,
  input logic uncache_is_mmio,
  input logic [1:0] active_pbmt,
  input logic active_pmp_mmio,
  input logic [1:0] uncache_state
);
  localparam logic [1:0] PATH_ICACHE = 2'd0;
  localparam logic [1:0] PATH_UNCACHE = 2'd1;
  localparam logic [1:0] UNCACHE_WAIT_LAST_COMMIT = 2'd1;
  localparam logic [1:0] UNCACHE_SEND_REQ = 2'd2;
  localparam logic [1:0] UNCACHE_WAIT_RESP = 2'd3;
  localparam logic [1:0] PBMT_NC = 2'd1;

  logic [1:0] last_fetch_path;
  logic [1:0] redirected_fetch_path;
  logic redirected_fetch_path_valid;
  logic redirected_fetch_was_nc;
  logic active_uncache_was_nc;
  logic last_uncache_was_nc;

  wire uncache_active_nc = active_pbmt == PBMT_NC && !active_pmp_mmio &&
    (uncache_state == UNCACHE_SEND_REQ || uncache_state == UNCACHE_WAIT_RESP);
  wire uncache_to_icache_clean = icache_a_fire && redirected_fetch_path_valid &&
    redirected_fetch_path == PATH_UNCACHE && redirected_fetch_was_nc;
  wire icache_to_nc_clean = uncache_a_fire && redirected_fetch_path_valid &&
    redirected_fetch_path == PATH_ICACHE && active_uncache_was_nc;
  wire icache_to_mmio_clean = uncache_a_fire && redirected_fetch_path_valid &&
    redirected_fetch_path == PATH_ICACHE && uncache_is_mmio;

  covergroup uncache_path_switch @(posedge clock);
    option.per_instance = 1;

    uncache_to_icache_cp: coverpoint uncache_to_icache_clean {
      bins uncache_to_icache_clean = {1'b1};
    }
    icache_to_nc_cp: coverpoint icache_to_nc_clean {
      bins icache_to_nc_clean = {1'b1};
    }
  endgroup

  covergroup fetch_path_switch @(posedge clock);
    option.per_instance = 1;

    icache_to_mmio_cp: coverpoint icache_to_mmio_clean {
      bins icache_to_mmio_clean = {1'b1};
    }
  endgroup

  uncache_path_switch uncache_path_switch_cov = new;
  fetch_path_switch fetch_path_switch_cov = new;

  always_ff @(posedge clock) begin
    if (reset) begin
      last_fetch_path <= PATH_ICACHE;
      redirected_fetch_path <= PATH_ICACHE;
      redirected_fetch_path_valid <= 1'b0;
      redirected_fetch_was_nc <= 1'b0;
      active_uncache_was_nc <= 1'b0;
      last_uncache_was_nc <= 1'b0;
    end else begin
      if (uncache_active_nc) active_uncache_was_nc <= 1'b1;

      if (icache_a_fire) begin
        last_fetch_path <= PATH_ICACHE;
        if (uncache_to_icache_clean || !redirected_fetch_path_valid ||
            redirected_fetch_path != PATH_ICACHE)
          redirected_fetch_path_valid <= 1'b0;
      end

      if (uncache_a_fire) begin
        last_fetch_path <= PATH_UNCACHE;
        redirected_fetch_path_valid <= 1'b0;
        last_uncache_was_nc <= active_uncache_was_nc;
        active_uncache_was_nc <= 1'b0;
      end

      if (backend_redirect) begin
        redirected_fetch_path <= last_fetch_path;
        redirected_fetch_path_valid <= 1'b1;
        redirected_fetch_was_nc <= last_uncache_was_nc;
      end
    end
  end
endmodule
