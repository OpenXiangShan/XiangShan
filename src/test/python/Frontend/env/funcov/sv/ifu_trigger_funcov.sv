module frontend_ifu_trigger_funcov (
  input logic clock,
  input logic reset,
  input logic s2_valid,
  input logic s2_flush,
  input logic backend_redirect,
  input logic [49:0] redirect_target,
  input logic s0_accept,
  input logic s0_saved_half,
  input logic [49:0] s0_pc,
  input logic [6:0] s0_owner,
  input logic s1_transfer,
  input logic s1_flush,
  input logic [49:0] s1_pc,
  input logic [6:0] s1_owner,
  input logic [49:0] s2_pc,
  input logic [6:0] s2_owner,
  input logic s2_dual,
  input logic [49:0] s2_second_pc,
  input logic [6:0] s2_second_owner,
  input logic [5:0] s2_second_size,
  input logic s2_cacheable,
  input logic uncache_result_verified,
  input logic uncache_result_cancelled,
  input logic s2_saved_half,
  input logic [35:0] uncache_lane,
  input logic [49:0] uncache_instruction_pc,
  input logic to_valid,
  input logic to_ready,
  input logic ibuffer_flush,
  input logic [35:0] valid_lanes,
  input logic [35:0] enqueued_lanes,
  input logic [35:0][49:0] lane_half_pc,
  input logic [35:0][9:0] lane_foldpc,
  input logic [35:0][6:0] lane_ftq,
  input logic [35:0][3:0] lane_result,
  input logic [34:0][3:0] lane_predecode,
  input logic predecode_source_checked,
  input logic trigger_inputs_available,
  input logic trigger_data_zero,
  input logic [35:0][5:0] trigger_predecode,
  input logic [35:0] lane_predecode_rvc,
  input logic [35:0][2:0] trigger_hit,
  input logic [35:0] fourth_trigger_hit,
  input logic [35:0][3:0] trigger_can_fire,
  input logic [3:0] trigger_enable,
  input logic [3:0] requested_enable,
  input logic [3:0][71:0] trigger_config,
  input logic update_valid,
  input logic [1:0] update_slot,
  input logic [71:0] update_config,
  input logic debug_mode,
  input logic can_raise_breakpoint
);

  typedef struct packed {
    logic [1:0] match_type;
    logic select_data;
    logic [3:0] action;
    logic chain;
    logic [63:0] address;
  } trigger_config_t;

  typedef logic [49:0] half_pc_t;
  typedef struct packed {
    logic [3:0][71:0] configs;
    logic [3:0] enables;
    logic breakpoint_permitted;
    logic [42:0] anchor_high_pc;
    logic [3:0] predecode;
    logic trigger_inputs_match;
    logic [3:0] pc_hits;
    logic [3:0] can_fire;
    logic [3:0] action;
  } predecode_sample_t;
  typedef enum logic [1:0] { NO_RECOVERY, WAIT_TARGET_FETCH, WAIT_TARGET_S1, WAIT_TARGET_S2 } recovery_state_t;

  wire trigger_config_t [3:0] config_by_slot = trigger_config;
  logic update_pending;
  logic [1:0] written_slot;
  logic [71:0] written_config;
  logic [3:0][71:0] prior_configs;
  logic [3:0] verified_update;
  logic [3:0] update_hits;
  logic [3:0] update_misses;
  logic [3:0] update_changes_match;
  trigger_config_t [3:0] superseded_config;
  logic [3:0] previous_requested_enable;
  logic have_enable_request;
  logic [3:0] toggle_restored;
  logic [35:0] held_trigger_lanes;
  logic [35:0][49:0] held_pc;
  logic [35:0][6:0] held_ftq;
  recovery_state_t recovery_state;
  half_pc_t recovery_target;
  logic [6:0] recovery_owner;
  logic recovery_saved_half;
  logic old_target_triggered;
  logic old_low_half_triggered;
  predecode_sample_t previous_decode [half_pc_t];

  logic config_update_verified;
  logic [3:0] compares_hit;
  logic [3:0] compares_miss;
  logic [3:0] compares_changed;
  logic [2:0] comparison_hits;
  logic [2:0] comparison_misses;
  logic [2:0] accumulated_hits;
  logic [2:0] accumulated_misses;
  logic select_suppressed;
  logic debug_suppressed;
  logic select_witness;
  logic debug_gate_witness;
  logic breakpoint_selected;
  logic breakpoint_denied;
  logic debug_selected;
  logic debug_has_priority;
  logic breakpoint_witness;
  logic debug_action_witness;
  logic chain_completed;
  logic lane_pc_hit;
  logic [35:0] firing_lanes;
  logic quiet_peers;
  logic partial_chain_suppressed;
  logic clean_peer_delivered;
  logic delivered_actions_match;
  logic held_identity_matches;
  logic old_lane_at_target;
  logic old_lane_at_low_half;
  logic held_cancelled;
  logic trigger_window_cancelled;
  logic ibuffer_accept;
  logic target_recompared;
  logic target_delivered;
  logic uncache_recompared;
  logic [35:0] valid_pc_lanes;
  logic [35:0] consistent_lanes;
  logic [35:0][3:0] raw_matches;
  logic [35:0][3:0] observed_pc_hits;
  logic [35:0] matched_action_lanes;
  logic compare_mismatch;
  logic nonadjacent_pc_compare_mismatch;
  logic second_block_pc_missed_match;
  logic second_block_pc_false_match;
  int unsigned compare_mismatch_cycles;
  int unsigned held_identity_mismatch_cycles;

  wire knows_uncache_output_lane = !s2_cacheable &&
    (uncache_result_verified || uncache_result_cancelled) &&
    $onehot(uncache_lane) && enqueued_lanes == uncache_lane;
  wire compares_owned_dual_window = s2_dual && s2_cacheable && s2_flush === 1'b0 &&
    s2_second_owner == s2_owner + 7'd1 &&
    s2_second_pc[49:11] == s2_pc[49:11] &&
    valid_lanes[0] && lane_ftq[0] == s2_owner &&
    lane_half_pc[0] == s2_pc && lane_foldpc[0] == fold_pc(s2_pc);

  function automatic logic [9:0] fold_pc(input logic [49:0] half_pc);
    return half_pc[9:0] ^ half_pc[19:10] ^ half_pc[29:20] ^
      half_pc[39:30] ^ {1'b0, half_pc[48:40]};
  endfunction

  function automatic logic matches_pc(input half_pc_t half_pc, input trigger_config_t cfg);
    logic [49:0] pc;
    pc = {half_pc[48:0], 1'b0};
    case (cfg.match_type)
      2'd0: return pc == cfg.address[49:0];
      2'd2: return pc >= cfg.address[49:0];
      2'd3: return pc < cfg.address[49:0];
      default: return 1'b0;
    endcase
  endfunction

  // A new value in a slot starts a new interval for its disabled-PC history.
  for (genvar slot = 0; slot < 4; ++slot) begin : enable_history
    bit disabled_pcs [half_pc_t];
    wire config_rewritten = update_pending && written_slot == 2'(slot) &&
      trigger_config[slot] != prior_configs[slot];
    wire enable_applied = have_enable_request &&
      trigger_enable[slot] == previous_requested_enable[slot];

    // History changes only on reset, rewrite or a disabled slot. Recheck
    // the stored PCs when the slot becomes eligible for a hit again.
    wire compare_enabled = !reset && !config_rewritten && enable_applied &&
      !debug_mode && !config_by_slot[slot].select_data && trigger_enable[slot];
    always @(compare_enabled or consistent_lanes or raw_matches or observed_pc_hits or lane_half_pc) begin
      toggle_restored[slot] = 1'b0;
      for (int lane = 0; lane < 36; ++lane) begin
        if (compare_enabled && consistent_lanes[lane] && raw_matches[lane][slot] &&
            observed_pc_hits[lane][slot] &&
            disabled_pcs.exists(lane_half_pc[lane]) != 0) begin
          toggle_restored[slot] = 1'b1;
        end
      end
    end

    always @(posedge clock) begin
      if (reset || config_rewritten) disabled_pcs.delete();
      if (!reset) begin
        for (int lane = 0; lane < 36; ++lane) begin
          if (enable_applied && consistent_lanes[lane] && raw_matches[lane][slot] &&
              !debug_mode && !config_by_slot[slot].select_data && !trigger_enable[slot] &&
              !observed_pc_hits[lane][slot]) begin
            disabled_pcs[lane_half_pc[lane]] = 1'b1;
          end
        end
      end
    end
  end

  always_comb begin
    logic [3:0] address_matches;
    logic [3:0] matching_slots;
    logic [3:0] expected_can_fire;
    logic pc_comparison_enabled;
    logic requests_breakpoint;
    logic requests_debug;
    logic verified_uncache_lane;
    logic outside_anchor_regions;
    logic compares_second_block;
    logic [3:0] expected_action;
    trigger_config_t old_config;
    int match_index;

    config_update_verified = update_pending &&
      trigger_config[written_slot] == written_config &&
      trigger_config[written_slot] != prior_configs[written_slot];
    for (int slot = 0; slot < 4; ++slot) begin
      if (slot != int'(written_slot))
        config_update_verified &= trigger_config[slot] == prior_configs[slot];
    end

    compares_hit = '0;
    compares_miss = '0;
    compares_changed = '0;
    comparison_hits = '0;
    comparison_misses = '0;
    select_suppressed = 1'b0;
    debug_suppressed = 1'b0;
    breakpoint_selected = 1'b0;
    breakpoint_denied = 1'b0;
    debug_selected = 1'b0;
    debug_has_priority = 1'b0;
    chain_completed = 1'b0;
    lane_pc_hit = 1'b0;
    firing_lanes = '0;
    quiet_peers = 1'b1;
    partial_chain_suppressed = 1'b0;
    clean_peer_delivered = 1'b0;
    delivered_actions_match = 1'b1;
    held_identity_matches = |held_trigger_lanes;
    old_lane_at_target = 1'b0;
    old_lane_at_low_half = 1'b0;
    target_recompared = 1'b0;
    uncache_recompared = 1'b0;
    compare_mismatch = 1'b0;
    nonadjacent_pc_compare_mismatch = 1'b0;
    second_block_pc_missed_match = 1'b0;
    second_block_pc_false_match = 1'b0;
    matched_action_lanes = '0;
    valid_pc_lanes = '0;
    consistent_lanes = '0;
    raw_matches = '0;
    observed_pc_hits = '0;
    address_matches = '0;
    matching_slots = '0;
    expected_can_fire = '0;
    pc_comparison_enabled = 1'b0;
    requests_breakpoint = 1'b0;
    requests_debug = 1'b0;
    verified_uncache_lane = 1'b0;
    outside_anchor_regions = 1'b0;
    compares_second_block = 1'b0;
    expected_action = 4'hf;
    old_config = '0;
    match_index = 0;

    for (int lane = 0; lane < 36; ++lane) begin
      if (held_trigger_lanes[lane]) begin
        held_identity_matches &= lane_half_pc[lane] == held_pc[lane] &&
          lane_ftq[lane] == held_ftq[lane] && lane_foldpc[lane] == fold_pc(held_pc[lane]);
        old_lane_at_target |= held_pc[lane] == redirect_target;
        old_lane_at_low_half |= held_pc[lane] == redirect_target - 50'd1;
      end
      verified_uncache_lane = knows_uncache_output_lane && uncache_lane[lane] &&
        lane_half_pc[lane] == uncache_instruction_pc && lane_ftq[lane] == s2_owner;
      valid_pc_lanes[lane] = s2_valid && (valid_lanes[lane] || verified_uncache_lane) &&
        !$isunknown({lane_ftq[lane], lane_half_pc[lane]}) && lane_foldpc[lane] == fold_pc(lane_half_pc[lane]);
      if (valid_pc_lanes[lane]) begin
        requests_breakpoint = 1'b0;
        requests_debug = 1'b0;
        pc_comparison_enabled = 1'b0;
        for (int slot = 0; slot < 4; ++slot) begin
          address_matches[slot] = matches_pc(lane_half_pc[lane], config_by_slot[slot]);
          matching_slots[slot] = address_matches[slot] && trigger_enable[slot] &&
            !config_by_slot[slot].select_data && !debug_mode;
          requests_breakpoint |= trigger_can_fire[lane][slot] && config_by_slot[slot].action == 4'd0;
          requests_debug |= trigger_can_fire[lane][slot] && config_by_slot[slot].action == 4'd1;
        end
        raw_matches[lane] = address_matches;
        observed_pc_hits[lane] = {fourth_trigger_hit[lane], trigger_hit[lane]};
        // Timing is fixed to zero on this generated interface.
        for (int slot = 0; slot < 4; ++slot) begin
          expected_can_fire[slot] = matching_slots[slot] && !config_by_slot[slot].chain;
          if (slot > 0)
            expected_can_fire[slot] &= !config_by_slot[slot - 1].chain || matching_slots[slot - 1];
        end
        expected_action = requests_debug ? 4'h1 :
          (requests_breakpoint && can_raise_breakpoint ? 4'h0 : 4'hf);
        consistent_lanes[lane] = observed_pc_hits[lane] == matching_slots &&
          trigger_can_fire[lane] == expected_can_fire && lane_result[lane] == expected_action;
        matched_action_lanes[lane] = enqueued_lanes[lane] && (s2_cacheable || verified_uncache_lane) &&
          consistent_lanes[lane] &&
          $onehot(trigger_can_fire[lane]) && lane_result[lane] inside {4'h0, 4'h1};
        old_lane_at_target |= matched_action_lanes[lane] && lane_half_pc[lane] == redirect_target;
        old_lane_at_low_half |= matched_action_lanes[lane] && lane_half_pc[lane] == redirect_target - 50'd1;
        if (s2_flush) begin
          valid_pc_lanes[lane] = 1'b0;
          consistent_lanes[lane] = 1'b0;
          continue;
        end
        lane_pc_hit |= |(observed_pc_hits[lane] & matching_slots);
        if (enqueued_lanes[lane]) begin
          firing_lanes[lane] = $onehot(trigger_can_fire[lane]) && lane_result[lane] inside {4'h0, 4'h1};
          quiet_peers &= firing_lanes[lane] || (trigger_can_fire[lane] == '0 && lane_result[lane] == 4'hf);
        end
        compare_mismatch |= observed_pc_hits[lane] != matching_slots;
        outside_anchor_regions = lane_half_pc[lane][48:6] != lane_half_pc[0][48:6] &&
          lane_half_pc[lane][48:6] != lane_half_pc[0][48:6] + 43'd1;
        nonadjacent_pc_compare_mismatch |= observed_pc_hits[lane] != matching_slots && outside_anchor_regions;
        compares_second_block = compares_owned_dual_window && valid_lanes[lane] && outside_anchor_regions &&
          lane_ftq[lane] == s2_second_owner && lane_half_pc[lane] >= s2_second_pc &&
          lane_half_pc[lane] - s2_second_pc < {44'd0, s2_second_size};
        for (int slot = 0; slot < 4; ++slot) begin
          if (trigger_enable[slot] && !config_by_slot[slot].select_data && !debug_mode &&
              config_by_slot[slot].match_type inside {2'd0, 2'd2, 2'd3}) begin
            if (compares_second_block) begin
              second_block_pc_missed_match |= address_matches[slot] === 1'b1 && observed_pc_hits[lane][slot] === 1'b0;
              second_block_pc_false_match |= address_matches[slot] === 1'b0 && observed_pc_hits[lane][slot] === 1'b1;
            end
            pc_comparison_enabled = 1'b1;
            match_index = config_by_slot[slot].match_type == 2'd0 ?
              0 : int'(config_by_slot[slot].match_type) - 1;
            if (consistent_lanes[lane]) begin
              compares_hit[slot] |= observed_pc_hits[lane][slot];
              compares_miss[slot] |= !observed_pc_hits[lane][slot];
              old_config = update_pending && written_slot == 2'(slot) ?
                trigger_config_t'(prior_configs[slot]) : superseded_config[slot];
              compares_changed[slot] |= observed_pc_hits[lane][slot] != matches_pc(lane_half_pc[lane], old_config);
            end
            comparison_hits[match_index] |= raw_matches[lane][slot] && observed_pc_hits[lane][slot];
            comparison_misses[match_index] |= !raw_matches[lane][slot] && !observed_pc_hits[lane][slot];
          end
          if (raw_matches[lane][slot] && trigger_enable[slot] &&
              !observed_pc_hits[lane][slot] && !trigger_can_fire[lane][slot] && lane_result[lane] == 4'hf) begin
            select_suppressed |= config_by_slot[slot].select_data && !debug_mode;
            debug_suppressed |= !config_by_slot[slot].select_data && debug_mode;
          end
          if (slot > 0 && config_by_slot[slot - 1].chain && !config_by_slot[slot].chain &&
              !trigger_can_fire[lane][slot - 1] &&
              observed_pc_hits[lane][slot - 1 +: 2] == matching_slots[slot - 1 +: 2]) begin
            chain_completed |= (&observed_pc_hits[lane][slot - 1 +: 2]) && trigger_can_fire[lane][slot];
            partial_chain_suppressed |= $onehot(observed_pc_hits[lane][slot - 1 +: 2]) &&
              !trigger_can_fire[lane][slot];
          end
        end

        if (consistent_lanes[lane]) begin
          breakpoint_selected |= $onehot(trigger_can_fire[lane]) && requests_breakpoint && can_raise_breakpoint;
          breakpoint_denied |= requests_breakpoint && !requests_debug && !can_raise_breakpoint;
          debug_selected |= $onehot(trigger_can_fire[lane]) && requests_debug;
          debug_has_priority |= requests_debug && requests_breakpoint && can_raise_breakpoint;
        end
        clean_peer_delivered |= enqueued_lanes[lane] && trigger_can_fire[lane] == '0 &&
          lane_result[lane] == 4'hf;
        if (enqueued_lanes[lane]) begin
          delivered_actions_match &= (s2_cacheable || verified_uncache_lane) && consistent_lanes[lane] &&
            ((lane_result[lane] != 4'h0 && lane_result[lane] != 4'h1) || matched_action_lanes[lane]);
          uncache_recompared |= verified_uncache_lane && consistent_lanes[lane] && pc_comparison_enabled;
          target_recompared |= (s2_cacheable || verified_uncache_lane) &&
            consistent_lanes[lane] &&
            lane_half_pc[lane] == recovery_target - {49'd0, recovery_saved_half} &&
            lane_ftq[lane] == recovery_owner && pc_comparison_enabled;
        end
      end else if (enqueued_lanes[lane]) begin
        delivered_actions_match = 1'b0;
      end
    end
    if (s2_valid !== 1'b1 || s2_flush !== 1'b0 || $isunknown(valid_lanes) ||
        (valid_pc_lanes & valid_lanes) !== valid_lanes || compare_mismatch !== 1'b0) begin
      comparison_hits = '0;
      comparison_misses = '0;
    end
  end

  assign held_cancelled = s2_valid && s2_flush && backend_redirect && !to_valid && held_identity_matches;
  assign trigger_window_cancelled = s2_valid && s2_flush && !to_valid &&
    ((|held_trigger_lanes) ? held_identity_matches : (|matched_action_lanes));
  assign ibuffer_accept = (s2_cacheable || uncache_result_verified) &&
    !s2_flush && to_valid && to_ready && !ibuffer_flush;
  assign target_delivered = recovery_state == WAIT_TARGET_S2 && ibuffer_accept &&
    s2_pc == recovery_target && s2_owner == recovery_owner && s2_saved_half == recovery_saved_half &&
    target_recompared && delivered_actions_match;

  always_ff @(posedge clock) begin
    if (reset) begin
      update_pending <= 1'b0;
      verified_update <= '0;
      update_hits <= '0;
      update_misses <= '0;
      update_changes_match <= '0;
      have_enable_request <= 1'b0;
      accumulated_hits <= '0;
      accumulated_misses <= '0;
      select_witness <= 1'b0;
      debug_gate_witness <= 1'b0;
      breakpoint_witness <= 1'b0;
      debug_action_witness <= 1'b0;
      held_trigger_lanes <= '0;
      recovery_state <= NO_RECOVERY;
      compare_mismatch_cycles <= '0;
      held_identity_mismatch_cycles <= '0;
    end else begin
      previous_requested_enable <= requested_enable;
      have_enable_request <= 1'b1;
      update_pending <= update_valid && !$isunknown({update_slot, update_config});
      if (update_valid) begin
        written_slot <= update_slot;
        written_config <= update_config;
        prior_configs <= trigger_config;
      end

      update_hits <= update_hits | (verified_update & compares_hit);
      update_misses <= update_misses | (verified_update & compares_miss);
      update_changes_match <= update_changes_match | (verified_update & compares_changed);
      if (update_pending) begin
        verified_update[written_slot] <= config_update_verified;
        superseded_config[written_slot] <= trigger_config_t'(prior_configs[written_slot]);
        update_hits[written_slot] <= config_update_verified && compares_hit[written_slot];
        update_misses[written_slot] <= config_update_verified && compares_miss[written_slot];
        update_changes_match[written_slot] <= config_update_verified && compares_changed[written_slot];
      end
      accumulated_hits <= accumulated_hits | comparison_hits;
      accumulated_misses <= accumulated_misses | comparison_misses;
      select_witness <= select_witness || select_suppressed;
      debug_gate_witness <= debug_gate_witness || debug_suppressed;
      breakpoint_witness <= breakpoint_witness || breakpoint_selected;
      debug_action_witness <= debug_action_witness || debug_selected;
      if (compare_mismatch) compare_mismatch_cycles <= compare_mismatch_cycles + 1'b1;
      if (s2_flush && backend_redirect && !to_valid && (|held_trigger_lanes) && !held_identity_matches)
        held_identity_mismatch_cycles <= held_identity_mismatch_cycles + 1'b1;

      if (s2_flush || !to_valid || to_ready || ibuffer_flush) begin
        held_trigger_lanes <= '0;
      end else begin
        held_trigger_lanes <= matched_action_lanes;
        held_pc <= lane_half_pc;
        held_ftq <= lane_ftq;
      end

      if (s2_flush) begin
        recovery_state <= NO_RECOVERY;
        if (trigger_window_cancelled && !$isunknown(redirect_target)) begin
          recovery_state <= WAIT_TARGET_FETCH;
          recovery_target <= redirect_target;
          old_target_triggered <= old_lane_at_target;
          old_low_half_triggered <= old_lane_at_low_half;
        end
      end else if (recovery_state == WAIT_TARGET_FETCH && s0_accept) begin
        recovery_owner <= s0_owner;
        recovery_saved_half <= s0_saved_half;
        recovery_state <= s0_pc == recovery_target &&
          !(s0_saved_half ? old_low_half_triggered : old_target_triggered) ? WAIT_TARGET_S1 : NO_RECOVERY;
      end else if (recovery_state == WAIT_TARGET_S1) begin
        if (s1_flush) recovery_state <= NO_RECOVERY;
        else if (s1_transfer) begin
          recovery_state <= (s1_pc == recovery_target && s1_owner == recovery_owner) ?
            WAIT_TARGET_S2 : NO_RECOVERY;
        end
      end else if (recovery_state == WAIT_TARGET_S2 && s2_valid &&
          (s2_pc != recovery_target || s2_owner != recovery_owner || (to_valid && to_ready))) begin
        recovery_state <= NO_RECOVERY;
      end
    end
  end

  covergroup frontend_ifu_trigger_predecode_invariance_cg with function sample(
    bit unchanged, bit matched, bit checked_inputs);
    option.per_instance = 1;

    changed_branch_attribute_cp: coverpoint matched iff (unchanged) {
      bins different_branch_attributes_keep_pc_match_and_action = {1'b1};
      bins different_branch_attributes_keep_pc_miss_and_no_action = {1'b0};
    }
    // Trimmed RTL has no Trigger data or predecode ports to compare.
`ifdef FRONTEND_FUNCOV_KEEP_TRIGGER_INPUTS
    trigger_input_invariance_cp: coverpoint matched iff (unchanged && checked_inputs) {
      bins pc_match_and_action_ignore_changing_pds_with_zero_data = {1'b1};
      bins pc_miss_and_no_action_ignore_changing_pds_with_zero_data = {1'b0};
    }
`endif
  endgroup

  frontend_ifu_trigger_predecode_invariance_cg trigger_predecode_cov = new;

  always @(posedge clock) begin
    predecode_sample_t current;
    predecode_sample_t prior;
    half_pc_t pc;
    logic active_pc_compare;
    logic same_trigger_result;
    logic inputs_match;
    if (reset) begin
      previous_decode.delete();
    end else if (s2_cacheable && predecode_source_checked === 1'b1 && !debug_mode) begin
      active_pc_compare = 1'b0;
      for (int slot = 0; slot < 4; ++slot)
        active_pc_compare |= trigger_enable[slot] && !config_by_slot[slot].select_data &&
          config_by_slot[slot].match_type inside {2'd0, 2'd2, 2'd3};
      for (int lane = 0; lane < 35; ++lane) begin
        // Each lane's comparator also uses lane 0's high PC as its base.
        inputs_match = (trigger_inputs_available && trigger_data_zero && trigger_predecode[35] == 6'b0 &&
          trigger_predecode[lane] == {valid_lanes[lane], lane_predecode_rvc[lane], lane_predecode[lane]}) === 1'b1;
        current = {trigger_config, trigger_enable, can_raise_breakpoint, lane_half_pc[0][48:6],
          lane_predecode[lane], inputs_match, observed_pc_hits[lane], trigger_can_fire[lane], lane_result[lane]};
        if (valid_pc_lanes[lane] && consistent_lanes[lane] && active_pc_compare && !$isunknown(current)) begin
          pc = lane_half_pc[lane];
          if (previous_decode.exists(pc) != 0) begin
            prior = previous_decode[pc];
            if (current.configs == prior.configs && current.enables == prior.enables &&
                current.breakpoint_permitted == prior.breakpoint_permitted &&
                current.anchor_high_pc == prior.anchor_high_pc &&
                current.predecode != prior.predecode) begin
              same_trigger_result = current.pc_hits == prior.pc_hits &&
                current.can_fire == prior.can_fire && current.action == prior.action;
              trigger_predecode_cov.sample(same_trigger_result, |current.pc_hits,
                current.trigger_inputs_match && prior.trigger_inputs_match);
            end
          end
          previous_decode[pc] = current;
        end
      end
    end
  end

  covergroup frontend_ifu_trigger_cg @(posedge clock);
    option.per_instance = 1;

    lane_pc_hit_cp: coverpoint lane_pc_hit iff (!reset) {
      bins enabled_trigger_matches_its_s2_lane_pc = {1'b1};
    }
    selected_lane_cp: coverpoint ($onehot(firing_lanes) && quiet_peers)
      iff (!reset && to_valid && to_ready && !s2_flush && (enqueued_lanes & ~valid_pc_lanes) == '0) {
      bins one_trigger_action_and_clean_peers = {1'b1};
    }
    updated_comparison_cp: coverpoint (|(update_hits & update_misses)) iff (!reset) {
      bins updated_slot_compares_both_hit_and_miss = {1'b1};
    }
    update_storage_cp: coverpoint config_update_verified iff (!reset) {
      bins updated_trigger_slot_changes_without_changing_peers = {1'b1};
    }
    update_application_cp: coverpoint (|(update_hits & update_misses & update_changes_match)) iff (!reset) {
      bins updated_trigger_observes_both_matching_and_nonmatching_pcs = {1'b1};
    }
    enable_toggle_cp: coverpoint (|toggle_restored) iff (!reset) {
      bins same_pc_and_config_match_after_trigger_reenabled = {1'b1};
    }
    equal_match_cp: coverpoint comparison_hits[0] iff (!reset) {
      bins equal_trigger_accepts_equal_pc = {1'b1};
    }
    equal_miss_cp: coverpoint comparison_misses[0] iff (!reset) {
      bins equal_trigger_rejects_different_pc = {1'b1};
    }
    lower_bound_match_cp: coverpoint comparison_hits[1] iff (!reset) {
      bins lower_bound_trigger_accepts_pc_at_or_above_limit = {1'b1};
    }
    lower_bound_miss_cp: coverpoint comparison_misses[1] iff (!reset) {
      bins lower_bound_trigger_rejects_pc_below_limit = {1'b1};
    }
    upper_bound_match_cp: coverpoint comparison_hits[2] iff (!reset) {
      bins upper_bound_trigger_accepts_pc_below_limit = {1'b1};
    }
    upper_bound_miss_cp: coverpoint comparison_misses[2] iff (!reset) {
      bins upper_bound_trigger_rejects_pc_at_or_above_limit = {1'b1};
    }
    compare_modes_cp: coverpoint (&((accumulated_hits | comparison_hits) & (accumulated_misses | comparison_misses)))
      iff (!reset && ((|comparison_hits) || (|comparison_misses))) {
      bins all_three_pc_comparisons_accept_and_reject_addresses = {1'b1};
    }
    select_gate_cp: coverpoint select_suppressed iff (!reset) {
      bins data_select_suppresses_otherwise_matching_pc = {1'b1};
    }
    debug_gate_cp: coverpoint debug_suppressed iff (!reset) {
      bins debug_mode_suppresses_otherwise_matching_pc = {1'b1};
    }
    suppression_modes_cp: coverpoint (select_witness && debug_gate_witness) iff (!reset) {
      bins data_select_and_debug_mode_each_suppress_pc_match = {1'b1};
    }
    action_cp: coverpoint (debug_action_witness && breakpoint_witness) iff (!reset) {
      bins debug_and_permitted_breakpoint_actions_each_selected = {1'b1};
    }
    breakpoint_permission_cp: coverpoint {breakpoint_selected, breakpoint_denied} iff (!reset) {
      bins permitted_breakpoint_action_selected = {2'b10, 2'b11};
      bins denied_breakpoint_without_breakpoint_action = {2'b01, 2'b11};
    }
    action_priority_cp: coverpoint debug_has_priority iff (!reset) {
      bins debug_action_wins_over_permitted_breakpoint_action = {1'b1};
    }
    chain_cp: coverpoint chain_completed iff (!reset) {
      bins adjacent_pc_hits_enable_only_chain_terminal = {1'b1};
    }
    partial_chain_cp: coverpoint partial_chain_suppressed iff (!reset) {
      bins one_pc_hit_leaves_both_chain_slots_inactive = {1'b1};
    }
    nonadjacent_pc_cp: coverpoint nonadjacent_pc_compare_mismatch iff (!reset) {
      bins lane_outside_two_adjacent_pc_regions_disagrees_with_full_pc_compare = {1'b1};
    }
    second_block_pc_missed_match_cp: coverpoint second_block_pc_missed_match iff (!reset) {
      bins distant_second_fetch_block_misses_matching_trigger_pc = {1'b1};
    }
    second_block_pc_false_match_cp: coverpoint second_block_pc_false_match iff (!reset) {
      bins distant_second_fetch_block_matches_wrong_trigger_pc = {1'b1};
    }
    lane_delivery_cp: coverpoint (ibuffer_accept && $onehot(matched_action_lanes) &&
      clean_peer_delivered && delivered_actions_match) iff (!reset) {
      bins selected_trigger_lane_delivered_with_untriggered_peer = {1'b1};
    }
    uncache_lane_delivery_cp: coverpoint {s2_saved_half, (|matched_action_lanes)}
      iff (!reset && !s2_cacheable && ibuffer_accept && uncache_recompared && delivered_actions_match) {
      bins single_uncached_lane_delivers_without_trigger_action = {2'b00};
      bins single_uncached_lane_delivers_its_trigger_action = {2'b01};
      bins stitched_uncached_lane_delivers_without_trigger_action = {2'b10};
      bins stitched_uncached_lane_delivers_its_trigger_action = {2'b11};
    }
    held_flush_cp: coverpoint held_cancelled iff (!reset) {
      bins backend_redirect_cancels_held_trigger_pc_and_ftq_owner = {1'b1};
    }
    matched_flush_cp: coverpoint trigger_window_cancelled iff (!reset) {
      bins matched_trigger_window_cancelled_without_ibuffer_transfer = {1'b1};
    }
    recovered_trigger_cp: coverpoint target_delivered iff (!reset) {
      bins cancelled_trigger_window_followed_by_redirect_target_comparison_and_delivery = {1'b1};
    }
    uncache_recovered_trigger_cp: coverpoint recovery_saved_half iff (!reset && target_delivered && !s2_cacheable) {
      bins redirect_target_uncached_instruction_is_recompared_before_delivery = {1'b0};
      bins redirect_target_uncached_stitch_compares_low_half_pc_before_delivery = {1'b1};
    }
  endgroup

  frontend_ifu_trigger_cg trigger_cov = new;
endmodule
