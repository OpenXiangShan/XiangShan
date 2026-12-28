module frontend_ibuffer_funcov (
  input logic             clock,
  input logic             reset,
  input logic             in_ready,
  input logic             in_valid,
  input logic [35:0]      in_valid_lanes,
  input logic [35:0]      in_enq_enable,
  input logic [35:0]      in_exception_mask,
  input logic [5:0]       queued_exception_index,
  input logic             first_exception_valid,
  input logic             any_bypass_exception,
  input logic [35:0]      in_is_rvc,
  input logic [2:0]       in_exception_type,
  input logic             in_backend_exception,
  input logic             in_exception_cross_page,
  input logic             ibuffer_empty,
  input logic             use_bypass,
  input logic [5:0]       queued_count,
  input logic [1:0]       write_bank,
  input logic             resuming_vtype,
  input logic             flush,
  input logic             backend_can_accept,
  input logic [7:0]       cfvec_valid,
  input logic [3:0][1:0]  lane_pc_halfword_lsb,
  input logic [5:0]       prev_instr_count
);

  logic        stall_last;
  logic [5:0]  predicted_count_last;
  logic        in_fire_last;
  logic [2:0]  backpressure_cycles;
  logic [6:0]  enqueued_since_flush;
  int unsigned exception_mask_checked_count;
  int unsigned exception_mask_outside_enqueue_count;
  int unsigned idle_exception_mask_checked_count;
  int unsigned idle_exception_mask_outside_enqueue_count;
  int unsigned accepted_exception_mask_outside_active_lanes_count;
  int unsigned accepted_enqueue_without_valid_count;
  int unsigned registered_exception_on_inactive_lane_count;
  logic [35:0] last_accepted_invalid_exception_mask;
  logic [35:0] last_accepted_invalid_enqueue_mask;
  logic [5:0] last_registered_inactive_exception_index;
  logic inactive_exception_pending;
  logic [5:0] pending_inactive_exception_index;

  wire in_fire = in_valid && in_ready;

  // DLV-IB-FLOW-027 samples pre-edge supply. Newly accepted instructions
  // cannot fill the registered tail until a later edge. No checker result
  // (numOut, pointer delta or next valid mask) qualifies these bins.
  wire partial_stall = !reset && !flush && !resuming_vtype && !backend_can_accept &&
    !$isunknown({cfvec_valid, queued_count, in_fire}) &&
    (cfvec_valid inside {8'h01, 8'h03, 8'h07, 8'h0f, 8'h1f, 8'h3f, 8'h7f});
  wire [5:0] free_slots = 6'd8 - 6'($unsigned($countones(cfvec_valid)));
  wire queue_empty = queued_count == 0;
  wire queue_can_fill = queued_count >= free_slots;
  wire [35:0] exception_mask_outside_enqueue = in_exception_mask & ~in_enq_enable;
  wire [35:0] active_input_lanes = in_valid_lanes & in_enq_enable;
  wire accepted_masks_known = flush === 1'b0 && in_fire === 1'b1 &&
    !$isunknown({in_valid_lanes, in_enq_enable, in_exception_mask});
  wire [35:0] invalid_accepted_exception_mask = in_exception_mask & ~active_input_lanes;
  wire [35:0] invalid_accepted_enqueue_mask = in_enq_enable & ~in_valid_lanes;
  // The queued path selects from the raw mask even though allocation is gated by enqEnable.
  wire registers_inactive_exception = accepted_masks_known &&
    first_exception_valid === 1'b0 && !$isunknown({queued_exception_index, in_exception_type, use_bypass}) &&
    in_exception_type != 3'd0 && (|(in_exception_mask & in_enq_enable)) &&
    (!use_bypass || any_bypass_exception === 1'b0) &&
    queued_exception_index < 6'd36 && invalid_accepted_exception_mask[queued_exception_index];
  wire [5:0] input_count = $countones(active_input_lanes);
  // Sample stimulus at acceptance. Neither the bypassed exception mask
  // nor the next firstException/cfVec values qualify a boundary hit.
  wire bypass_input = !reset && accepted_masks_known && use_bypass && backend_can_accept &&
    !resuming_vtype && queued_count == 0 && !$isunknown(write_bank) && input_count != 0;
  wire [35:0] selected_exception = in_exception_mask & active_input_lanes;
  wire [35:0] aligned_exception = selected_exception >> write_bank;
  wire exception_boundary = bypass_input && !first_exception_valid && input_count > 6'd8 &&
    in_exception_type != 0 && $onehot(selected_exception) && (|aligned_exception[8:7]);
  wire [35:0] active_rvc = in_is_rvc & active_input_lanes;
  wire [3:0] tail_delivery_count = backend_can_accept && cfvec_valid != '0 ?
    $countones(cfvec_valid) : '0;
  // The leading alignment holes occupy at most lanes 0..2. A queued
  // input need not appear in slot 0 on the next cycle. Sample its PC now.
  wire [1:0] first_lane = active_input_lanes[0] ? 2'd0 :
    active_input_lanes[1] ? 2'd1 : active_input_lanes[2] ? 2'd2 : 2'd3;
  wire [1:0] first_halfword = lane_pc_halfword_lsb[first_lane];
  wire have_pc = accepted_masks_known && (|active_input_lanes[3:0]) &&
    !$isunknown(first_halfword) && !resuming_vtype;
  wire [2:0] queued_input_pc_offset = {
    have_pc && queued_count != 0 && !use_bypass, first_halfword
  };
  wire [2:0] bypass_pc_offset = {have_pc && bypass_input, first_halfword};

  // The count only describes a real offer if the following input is valid.
  // Classify the capacity without qualifying it by the resulting ready bit.
  wire [5:0] space_now = 6'd48 - queued_count;

  always_ff @(posedge clock) begin
    if (reset) begin
      exception_mask_checked_count <= '0;
      exception_mask_outside_enqueue_count <= '0;
      idle_exception_mask_checked_count <= '0;
      idle_exception_mask_outside_enqueue_count <= '0;
      accepted_exception_mask_outside_active_lanes_count <= '0;
      accepted_enqueue_without_valid_count <= '0;
      registered_exception_on_inactive_lane_count <= '0;
      last_accepted_invalid_exception_mask <= '0;
      last_accepted_invalid_enqueue_mask <= '0;
      last_registered_inactive_exception_index <= '0;
      inactive_exception_pending <= 1'b0;
      stall_last <= 1'b0;
      predicted_count_last <= '0;
      in_fire_last <= 1'b0;
      backpressure_cycles <= '0;
      enqueued_since_flush <= '0;
    end else begin
      if (!flush && !$isunknown({in_valid, in_enq_enable, in_exception_mask})) begin
        if (in_valid) begin
          exception_mask_checked_count <= exception_mask_checked_count + 1'b1;
          if (exception_mask_outside_enqueue != '0)
            exception_mask_outside_enqueue_count <= exception_mask_outside_enqueue_count + 1'b1;
        end else begin
          idle_exception_mask_checked_count <= idle_exception_mask_checked_count + 1'b1;
          if (exception_mask_outside_enqueue != '0)
            idle_exception_mask_outside_enqueue_count <= idle_exception_mask_outside_enqueue_count + 1'b1;
        end
      end
      if (accepted_masks_known && invalid_accepted_exception_mask != '0) begin
        accepted_exception_mask_outside_active_lanes_count <= accepted_exception_mask_outside_active_lanes_count + 1'b1;
        last_accepted_invalid_exception_mask <= invalid_accepted_exception_mask;
      end
      if (accepted_masks_known && invalid_accepted_enqueue_mask != '0) begin
        accepted_enqueue_without_valid_count <= accepted_enqueue_without_valid_count + 1'b1;
        last_accepted_invalid_enqueue_mask <= invalid_accepted_enqueue_mask;
      end
      inactive_exception_pending <= registers_inactive_exception;
      if (registers_inactive_exception)
        pending_inactive_exception_index <= queued_exception_index;
      if (inactive_exception_pending && first_exception_valid === 1'b1) begin
        registered_exception_on_inactive_lane_count <= registered_exception_on_inactive_lane_count + 1'b1;
        last_registered_inactive_exception_index <= pending_inactive_exception_index;
      end
      in_fire_last <= in_fire;
      stall_last <= !flush && !resuming_vtype && !backend_can_accept;
      predicted_count_last <= prev_instr_count;

      if (backend_can_accept) begin
        backpressure_cycles <= '0;
      end else if (backpressure_cycles != 3'd7) begin
        backpressure_cycles <= backpressure_cycles + 1'b1;
      end

      if (flush) begin
        enqueued_since_flush <= '0;
      end else if (in_fire) begin
        if (enqueued_since_flush + input_count >= 7'd48)
          enqueued_since_flush <= 7'd48;
        else
          enqueued_since_flush <= enqueued_since_flush + input_count;
      end
    end
  end

  covergroup frontend_ibuffer_funcov_cg @(posedge clock);
    option.per_instance = 1;

    IBUF_rvi_16_delivery_cp: coverpoint (in_fire &&
      backend_can_accept && input_count == 6'd16 && active_rvc == '0) iff (!reset) {
      bins input_16_rvi = {1'b1};
    }
    IBUF_rvc_32_delivery_cp: coverpoint (in_fire &&
      backend_can_accept && input_count == 6'd32 && active_rvc == active_input_lanes) iff (!reset) {
      bins input_32_rvc = {1'b1};
    }
    IBUF_mixed_rvi_rvc_delivery_cp: coverpoint (in_fire &&
      (active_rvc != '0) && (active_rvc != active_input_lanes)) iff (!reset) {
      bins mixed_input = {1'b1};
    }
    IBUF_tail_delivery_cp: coverpoint tail_delivery_count iff (!reset) {
      bins one_to_seven = {[1:7]};
    }
    IBUF_adjacent_input_blocks_cp: coverpoint (in_fire_last && in_fire) iff (!reset) {
      bins consecutive_blocks = {1'b1};
    }

    IBUF_residual_then_enqueue_cp: coverpoint (!ibuffer_empty && in_fire) iff (!reset) {
      bins enqueue_with_residual = {1'b1};
    }
    IBUF_enqueue_dequeue_same_cycle_cp: coverpoint (!ibuffer_empty && backend_can_accept && in_fire) iff (!reset) {
      bins concurrent = {1'b1};
    }
    IBUF_pointer_wrap_traffic_cp: coverpoint (enqueued_since_flush == 7'd48) iff (!reset) {
      bins at_least_one_capacity = {1'b1};
    }
    IBUF_queued_input_pc_offset_cp: coverpoint queued_input_pc_offset iff (!reset) {
      bins offset_0 = {3'b100};
      bins offset_1 = {3'b101};
      bins offset_2 = {3'b110};
      bins offset_3 = {3'b111};
    }

    IBUF_bypass_up_to_8_cp: coverpoint (in_fire && use_bypass &&
      !flush && input_count inside {[1:8]}) iff (!reset) {
      bins up_to_8 = {1'b1};
    }
    IBUF_bypass_over_8_cp: coverpoint (in_fire && use_bypass &&
      !flush && input_count > 6'd8) iff (!reset) {
      bins over_8 = {1'b1};
    }
    IBUF_write_bank_cp: coverpoint write_bank iff (bypass_input) {
      bins bank[] = {[0:3]};
    }
    IBUF_input_size_cp: coverpoint input_count iff (bypass_input) {
      bins short_input = {[1:7]};
      bins full_input = {8};
      bins with_remainder = {[9:32]};
    }
    IBUF_bank_x_size: cross IBUF_write_bank_cp, IBUF_input_size_cp iff (bypass_input);
    IBUF_boundary_bank_cp: coverpoint write_bank iff (exception_boundary) {
      bins bank[] = {[0:3]};
    }
    IBUF_exception_position_cp: coverpoint aligned_exception[8:7] iff (exception_boundary) {
      bins last_bypassed = {2'b01};
      bins first_queued = {2'b10};
    }
    IBUF_bank_x_boundary: cross IBUF_boundary_bank_cp, IBUF_exception_position_cp
      iff (exception_boundary);
    IBUF_pruned_exception_cp: coverpoint (in_exception_type != 0 && in_exception_mask != 0 &&
      (in_exception_mask & in_enq_enable) == 0) iff (!reset && accepted_masks_known &&
      !first_exception_valid && input_count != 0) {
      bins nonempty_disjoint = {1'b1};
    }
    IBUF_bypass_pc_offset_cp: coverpoint bypass_pc_offset iff (!reset) {
      bins offset_0 = {3'b100};
      bins offset_1 = {3'b101};
      bins offset_2 = {3'b110};
      bins offset_3 = {3'b111};
    }

    IBUF_single_cycle_backpressure_cp: coverpoint (backend_can_accept && backpressure_cycles == 3'd1) iff (!reset) {
      bins recovered = {1'b1};
    }
    IBUF_multi_cycle_backpressure_cp: coverpoint (backend_can_accept && backpressure_cycles >= 3'd2) iff (!reset) {
      bins recovered = {1'b1};
    }
    IBUF_backpressure_recovery_multi_delivery_cp: coverpoint (backend_can_accept &&
      backpressure_cycles >= 3'd1 && tail_delivery_count >= 4'd2) iff (!reset) {
      bins backpressure_recovery_multi_delivery = {1'b1};
    }
    IBUF_backpressure_with_cfvec_cp: coverpoint (!backend_can_accept && cfvec_valid != '0) iff (!reset) {
      bins cfvec_present = {1'b1};
    }
    IBUF_partial_stall_supply_cp: coverpoint {queue_empty, queue_can_fill} iff (partial_stall) {
      bins no_queued_instructions = {2'b10};
      bins fewer_than_free_slots = {2'b00};
      bins enough_to_fill = {2'b01};
    }
    IBUF_partial_stall_input_cp: coverpoint in_fire iff (partial_stall) {
      bins without_input = {1'b0};
      bins with_input = {1'b1};
    }
    IBUF_partial_stall_supply_x_input: cross IBUF_partial_stall_supply_cp,
      IBUF_partial_stall_input_cp iff (partial_stall);
    IBUF_stall_capacity_cp: coverpoint
      {space_now > predicted_count_last, space_now == predicted_count_last}
      iff (!reset && stall_last && !flush && !resuming_vtype && in_valid &&
           !$isunknown({queued_count, predicted_count_last})) {
      bins space_gt = {2'b10};
      bins space_eq = {2'b01};
      bins space_lt = {2'b00};
    }
    IBUF_upstream_backpressure_cp: coverpoint (!backend_can_accept && !in_ready) iff (!reset) {
      bins input_ready_low = {1'b1};
    }

    IBUF_flush_nonempty_cp: coverpoint (flush &&
      !ibuffer_empty) iff (!reset) {
      bins buffered_path = {1'b1};
    }
    IBUF_flush_with_ifu_input_cp: coverpoint (flush &&
      in_valid) iff (!reset) {
      bins concurrent = {1'b1};
    }

    IBUF_instruction_page_fault_cp: coverpoint (in_fire &&
      in_exception_type == 3'd1) iff (!reset) {
      bins instruction_page_fault = {1'b1};
    }
    IBUF_instruction_guest_page_fault_cp: coverpoint (in_fire &&
      in_exception_type == 3'd2) iff (!reset) {
      bins instruction_guest_page_fault = {1'b1};
    }
    IBUF_instruction_access_fault_cp: coverpoint (in_fire &&
      in_exception_type == 3'd3) iff (!reset) {
      bins instruction_access_fault = {1'b1};
    }
    IBUF_illegal_instruction_cp: coverpoint (in_exception_type == 3'd4 &&
      (|selected_exception)) iff (!reset && accepted_masks_known) {
      bins illegal_instruction = {1'b1};
    }
    // DLV-IB-FLOW-022 distinguishes direct and queued ownership using
    // the accepted mask in logical instruction order.
    IBUF_illegal_ownership_cp: coverpoint {
      |aligned_exception[7:0], |aligned_exception[35:8], $countones(aligned_exception) > 1
    } iff (bypass_input && in_exception_type == 3'd4 && !first_exception_valid) {
      bins direct_single = {3'b100};
      bins direct_multiple = {3'b101};
      bins queued_single = {3'b010};
      bins queued_multiple = {3'b011};
      bins direct_and_queued = {3'b111};
    }
    IBUF_hardware_error_cp: coverpoint (in_fire &&
      in_exception_type == 3'd5) iff (!reset) {
      bins hardware_error = {1'b1};
    }
    IBUF_backend_exception_cp: coverpoint (in_fire &&
      in_exception_type != 3'd0 && in_backend_exception) iff (!reset) {
      bins backend_exception = {1'b1};
    }
    IBUF_cross_page_exception_cp: coverpoint (in_fire &&
      in_exception_type != 3'd0 && in_exception_cross_page) iff (!reset) {
      bins cross_page_exception = {1'b1};
    }
  endgroup

  frontend_ibuffer_funcov_cg cg = new();
endmodule

// VCS-side coverage for the 34 VType leaves in Frontend_testpoint_v1.0.csv.
module frontend_ibuffer_invalid_taken_fault_funcov (
  input logic clock,
  input logic reset,
  input logic flush,
  input logic backend_can_accept,
  input logic s1_case_accept,
  input logic [49:0] s1_expected_pc,
  input logic s2_flush,
  input logic s2_output_fire,
  input logic s2_case_delivery,
  input logic [49:0] s2_delivered_pc,
  input logic [16:0] delivered_pc_and_ftq,
  input logic [6:0] enqueue_pointer,
  input logic [6:0] fault_write_pointer,
  input logic [6:0] dequeue_pointer,
  input logic [5:0] occupancy,
  input logic head_valid,
  input logic [63:0] head_payload,
  input logic [2:0] s2_exception,
  input logic [10:0] first_exception,
  input logic [7:0] fault_metadata,
  input logic reference_matches,
  input logic [5:0] reference_count,
  input logic [7:0] decode_accepts,
  input logic [7:0][7:0] decode_metadata
);
  localparam logic [5:0] ENTRIES = 6'd48;
  logic tracked_s2;
  logic [49:0] fault_pc;
  logic [63:0] old_head;
  logic [6:0] old_dequeue_pointer;
  logic check_after_enqueue;
  logic [63:0] pre_enqueue_head;
  logic [6:0] pre_enqueue_dequeue_pointer;
  logic [6:0] expected_enqueue_pointer;
  logic [5:0] expected_occupancy;
  logic [10:0] expected_exception;
  logic [7:0] expected_fault_metadata, tracked_fault_metadata;
  logic [5:0] old_prefix_count, old_prefix_remaining;
  logic draining_fault;
  logic older_lanes_clean, matching_fault_accepted;
  wire [3:0] accepted_count = 4'($countones(decode_accepts));

  wire [5:0] pointer_distance = enqueue_pointer[5:0] - dequeue_pointer[5:0] +
    ((enqueue_pointer[6] ^ dequeue_pointer[6]) ? ENTRIES : 6'd0);
  wire queue_held = !flush && !backend_can_accept && head_valid && occupancy != '0 &&
    !$isunknown({enqueue_pointer, dequeue_pointer, occupancy, head_payload}) &&
    enqueue_pointer[5:0] < ENTRIES && dequeue_pointer[5:0] < ENTRIES &&
    occupancy == pointer_distance;
  wire same_old_head = queue_held && head_payload == old_head &&
    dequeue_pointer == old_dequeue_pointer;
  wire [9:0] fault_foldpc = fault_pc[9:0] ^ fault_pc[19:10] ^ fault_pc[29:20] ^
    fault_pc[39:30] ^ {1'b0, fault_pc[48:40]};
  wire checked_fault_enqueue = tracked_s2 && same_old_head && !s2_flush &&
    s2_case_delivery && s2_delivered_pc == fault_pc &&
    delivered_pc_and_ftq[16:7] == fault_foldpc &&
    occupancy < ENTRIES && delivered_pc_and_ftq != head_payload[63:47] &&
    fault_write_pointer == enqueue_pointer && first_exception[10] === 1'b0 &&
    s2_exception inside {3'd1, 3'd3, 3'd5} && !$isunknown(fault_metadata);
  wire registered_fault_preserves_head = check_after_enqueue && queue_held &&
    head_payload == pre_enqueue_head && dequeue_pointer == pre_enqueue_dequeue_pointer &&
    enqueue_pointer == expected_enqueue_pointer && occupancy == expected_occupancy &&
    first_exception === expected_exception;
  wire verified_decode = reference_matches === 1'b1 && !$isunknown(decode_accepts);
  wire fault_delivered_after_old_prefix = draining_fault && verified_decode &&
    older_lanes_clean && matching_fault_accepted;

  always_comb begin
    older_lanes_clean = 1'b1;
    matching_fault_accepted = 1'b0;
    for (int lane = 0; lane < 8; lane++) begin
      if (decode_accepts[lane] && lane < int'(old_prefix_remaining))
        older_lanes_clean &= decode_metadata[lane][4:0] === 5'b0;
      if (decode_accepts[lane] && lane == int'(old_prefix_remaining))
        matching_fault_accepted = decode_metadata[lane] === tracked_fault_metadata;
    end
  end

  always_ff @(posedge clock) begin
    if (reset || flush) begin
      tracked_s2 <= 1'b0;
      check_after_enqueue <= 1'b0;
      draining_fault <= 1'b0;
      old_prefix_count <= '0;
      old_prefix_remaining <= '0;
    end else begin
      if (s2_flush || s2_output_fire || (tracked_s2 && same_old_head !== 1'b1))
        tracked_s2 <= 1'b0;
      if (s1_case_accept && !s2_flush) begin
        tracked_s2 <= queue_held && !$isunknown(s1_expected_pc);
        fault_pc <= s1_expected_pc;
        old_head <= head_payload;
        old_dequeue_pointer <= dequeue_pointer;
      end

      check_after_enqueue <= checked_fault_enqueue;
      if (checked_fault_enqueue) begin
        pre_enqueue_head <= head_payload;
        pre_enqueue_dequeue_pointer <= dequeue_pointer;
        expected_enqueue_pointer <= enqueue_pointer[5:0] == ENTRIES - 6'd1 ?
          {!enqueue_pointer[6], 6'd0} : {enqueue_pointer[6], enqueue_pointer[5:0] + 6'd1};
        expected_occupancy <= occupancy + 6'd1;
        expected_exception <= {1'b1, enqueue_pointer, s2_exception};
        expected_fault_metadata <= fault_metadata;
        old_prefix_count <= reference_matches === 1'b1 && decode_accepts === 8'b0 &&
          !$isunknown(reference_count) ? reference_count : 6'd0;
      end

      if (!verified_decode) draining_fault <= 1'b0;
      else if (draining_fault) begin
        if (!older_lanes_clean || {2'b0, accepted_count} > old_prefix_remaining) draining_fault <= 1'b0;
        else old_prefix_remaining <= old_prefix_remaining - {2'b0, accepted_count};
      end else if (registered_fault_preserves_head && old_prefix_count != 6'd0 &&
          reference_count == old_prefix_count + 6'd1) begin
        draining_fault <= 1'b1;
        old_prefix_remaining <= old_prefix_count;
        tracked_fault_metadata <= expected_fault_metadata;
      end
    end
  end

  covergroup frontend_ibuffer_invalid_taken_fault_cg @(posedge clock);
    option.per_instance = 1;
    preserved_head_cp: coverpoint registered_fault_preserves_head iff (!reset && !flush) {
      bins invalid_taken_fetch_fault_appends_one_entry_and_preserves_held_head = {1'b1};
    }
    delivered_after_prefix_cp: coverpoint fault_delivered_after_old_prefix iff (!reset && !flush) {
      bins held_older_instructions_are_accepted_before_single_fetch_fault = {1'b1};
    }
  endgroup

  frontend_ibuffer_invalid_taken_fault_cg fault_cov = new;
endmodule

// An edge contains the current registered prefix and the transfers at this
// rise. Only the following edge can witness the result of those transfers.
package frontend_vtype_resume_pkg;
  typedef struct packed {
    logic [6:0] owner;
    logic [4:0] offset;
    logic [9:0] foldpc;
    logic rvc;
    logic [31:0] instr;
  } identity_t;

  typedef struct packed {
    identity_t id;
    logic [49:0] half_pc;
    logic [30:0] payload; // both VTypes, exceptions, trigger and prediction
  } lane_t;

  typedef struct packed {
    logic clean, s0_flush_from_bpu, resume, accept, bypass, enqueued;
    logic [5:0] queued;
    logic [3:0] moved;
    logic [7:0] valid, owner_ok, deq_valid;
    lane_t [7:0] lanes;
    identity_t [7:0] deq;
  } beat_t;

  typedef struct packed {
    beat_t prev;
    logic tracking, two_high, stalled_prefix, saw_input, pending;
    logic hold_hit, release_hit;
  } window_t;

  function automatic logic ordered(input lane_t a, b);
    return b.half_pc == a.half_pc + (a.id.rvc ? 50'd1 : 50'd2) &&
      (a.id.owner == b.id.owner ?
        {1'b0, b.id.offset} == {1'b0, a.id.offset} + (b.id.rvc ? 6'd1 : 6'd2) :
        b.id.owner == a.id.owner + 7'd1);
  endfunction

  function automatic window_t advance(input window_t s, input beat_t b);
    window_t n;
    logic stable, retained, sequential, from_queue, blocked, reloaded;
    int old_count, refill_count;
    lane_t tail;
    n = '0;
    if (b.clean !== 1'b1 || b.s0_flush_from_bpu !== 1'b0 ||
        $isunknown({b.resume, b.accept, b.valid}) ||
        (b.valid & (b.valid + 8'd1)) != 0) return n;

    stable = s.prev.valid == b.valid;
    // Backpressure keeps the old prefix and appends deq[0..moved-1] in order.
    old_count = $countones(s.prev.valid);
    refill_count = 8 - old_count;
    if (int'(s.prev.queued) < refill_count) refill_count = int'(s.prev.queued);
    retained = !s.prev.bypass && !$isunknown(s.prev.queued) && int'(s.prev.moved) == refill_count &&
      s.prev.deq_valid == (8'hff >> (8 - refill_count)) &&
      $countones(b.valid) == old_count + refill_count;
    sequential = 1;
    from_queue = b.valid == s.prev.deq_valid;
    tail = '0;
    for (int i = 0; i < 8; i++) begin
      if (s.prev.valid[i]) begin
        if (i > 0) sequential &= ordered(tail, s.prev.lanes[i]);
        tail = s.prev.lanes[i];
        retained &= b.valid[i] && b.lanes[i] == s.prev.lanes[i];
        stable &= b.lanes[i] == s.prev.lanes[i];
      end
      if (b.valid[i]) begin
        if (b.owner_ok[i] !== 1'b1 || $isunknown(b.lanes[i])) return n;
        from_queue &= b.lanes[i].id == s.prev.deq[i];
        if (i >= old_count) retained &= b.lanes[i].id == s.prev.deq[i-old_count];
        if (i > 0) begin
          retained &= ordered(b.lanes[i-1], b.lanes[i]);
          sequential &= ordered(b.lanes[i-1], b.lanes[i]);
        end
      end
    end
    if (|s.prev.valid && |b.valid) sequential &= ordered(tail, b.lanes[0]);

    // A ready pre-edge already consumed its old prefix.
    reloaded = $countones(b.valid) == int'(s.prev.moved) && sequential &&
      (s.prev.bypass || from_queue);
    n.prev = b;
    blocked = b.moved == 0 && b.deq_valid == 0 && !b.bypass;
    // A broken high interval cannot restart until a fresh low is observed.
    if (b.resume && blocked && s.prev.clean) begin
      if (!s.prev.resume && (s.prev.accept ? reloaded : retained)) begin
        n.tracking = 1;
        n.stalled_prefix = !s.prev.accept && b.accept && |s.prev.valid;
        n.saw_input = b.enqueued;
      end else if (s.tracking && stable) begin
        n.tracking = 1;
        n.two_high = 1;
        n.stalled_prefix = s.stalled_prefix && b.accept;
        n.saw_input = s.saw_input || b.enqueued;
      end
    end
    // The second high rise must also have preserved its output. 018 has
    // no queue requirement and does not depend on a successful release.
    n.hold_hit = s.two_high && s.stalled_prefix && stable && (!b.resume || blocked);
    if (!b.resume && s.two_high && s.saw_input && stable && b.accept &&
        !b.bypass && b.queued != 0 && b.moved == (b.queued >= 8 ? 4'd8 : b.queued[3:0]) &&
        b.deq_valid == (8'hff >> (8 - b.moved)))
      n.pending = 1;
    // pending lasts exactly one cycle. An empty held prefix has no tail.
    n.release_hit = s.pending && !b.resume && |b.valid && from_queue && sequential;
    return n;
  endfunction
endpackage

module frontend_vtype_funcov (
  input logic clock, reset,
  input logic decode_can_accept, redirect, resuming_vtype,
  input logic walk_to_arch, walk_valid,
  input logic [8:0] walk_type,
  input logic commit_valid, commit_vsetvl,
  input logic [8:0] commit_type, vsetvl_type,
  input logic [5:0] queued,
  input logic [3:0] dequeued,
  input logic resume_boundary, s0_flush_from_bpu, use_bypass,
  input logic [7:0] deq_valid, cf_rvc,
  input logic [7:0][54:0] deq_id,
  input logic [7:0][6:0] cf_ftq,
  input logic [7:0][4:0] cf_offset,
  input logic [7:0][9:0] cf_foldpc,
  input logic [7:0][22:0] cf_metadata,
  input logic [7:0][7:0] cf_exception,
  input logic [63:0] ftq_pc_valid, ftq_flag,
  input logic [49:0] ftq_half_pc [0:63],
  input logic enq_fire, enq_has_vset, enq_has_instruction,
  input logic [7:0] cf_valid,
  input logic [7:0][31:0] cf_instr,
  input logic [7:0][2:0] cf_fetch_fault
);
  function automatic logic is_vli(input logic [31:0] x);
    return x[31] == 0 && x[14:12] == 3'b111 && x[6:0] == 7'h57;
  endfunction
  function automatic logic is_ivli(input logic [31:0] x);
    return x[31:30] == 2'b11 && x[14:12] == 3'b111 && x[6:0] == 7'h57;
  endfunction
  function automatic logic is_vl(input logic [31:0] x);
    return x[31:25] == 7'b1000000 && x[14:12] == 3'b111 && x[6:0] == 7'h57;
  endfunction
  function automatic logic is_imm(input logic [31:0] x);
    return is_vli(x) || is_ivli(x);
  endfunction
  function automatic logic is_plain(input logic [31:0] x);
    return !is_imm(x) && !is_vl(x);
  endfunction
  function automatic logic reserved(input logic [31:0] x);
    return is_vli(x) ? |x[30:28] : is_ivli(x) && |x[29:28];
  endfunction
  function automatic int vlmax(input logic [5:0] sew_lmul);
    int sew;
    int max_sew;
    begin
      sew = 8 << sew_lmul[5:3];
      if (sew_lmul[5:3] > 3 || sew_lmul[2:0] == 4)
        return 0;
      case (sew_lmul[2:0])
        5: max_sew = 8;
        6: max_sew = 16;
        7: max_sew = 32;
        default: max_sew = 64;
      endcase
      if (sew > max_sew) return 0;
      if (sew_lmul[2:0] <= 3)
        return (128 / sew) << sew_lmul[2:0];
      return 128 / (sew << (8 - sew_lmul[2:0]));
    end
  endfunction
  function automatic logic legal(input logic [31:0] x);
    return is_imm(x) && !reserved(x) && vlmax(x[25:20]) != 0;
  endfunction
  function automatic logic keep_vl(input logic [31:0] x);
    return is_vli(x) && x[11:7] == 0 && x[19:15] == 0;
  endfunction
  function automatic logic ordinary_vset(input logic [31:0] x);
    return legal(x) && !keep_vl(x);
  endfunction

  localparam int F_REDIRECT_WALK_COMMIT = 0;
  localparam int F_REDIRECT_ARCH_WALK_COMMIT = 1;
  localparam int F_COMMIT_WITH_NEW_VSET = 2;
  localparam int F_COMMIT_WALK_EQUAL = 3;
  localparam int F_COMMIT_WALK_DIFFERENT = 4;
  localparam int F_PAYLOAD_WITHOUT_COMMIT = 5;
  localparam int F_VSETVL_COMMIT_EQUAL_RESUMING = 6;
  localparam int F_VSETVL_COMMIT_DIFFERENT_RESUMING = 7;
  localparam int F_VSETVL_COMMIT_DIFFERENT_RUNNING = 8;
  localparam int F_VSETVL_COMMIT_WALK_DIFFERENT = 9;
  localparam int F_VSETVL_COMMIT_WALK_EQUAL = 10;

  logic [7:0] cf_active, cf_vli, cf_ivli, cf_vl, cf_plain;
  logic [7:0] cf_legal, cf_reserved, cf_unsupported, cf_keep_vl;
  logic [7:0] cf_ordinary, cf_fault;
  logic [7:0] before_a, before_plain, before_middle_vset, before_middle_vl;
  logic [7:0] before_imm_vl, before_vl_imm, before_keep_base;
  logic [7:0] before_reserved_vli, before_reserved_ivli;
  logic [7:0] before_unsupported, before_legal_after_illegal, before_bp_vset;
  logic [7:0] before_multiple_vsets, cfg_diff_prev;
  logic [7:0] vlmax_changed, vlmax_nonzero;
  logic [7:0] vlmax_matches_prev, vlmax_matches_first;
  logic same_cycle_vset_update;
  logic quiet;
  logic seen_a, prior_plain, middle_vset, middle_vl;
  logic imm_before_vl, vl_before_imm;
  logic illegal_before, keep_base, vl_seen;
  logic [5:0] first_cfg, prev_cfg;
  logic have_a, have_prior_plain, have_vset_middle, have_vl_middle;
  logic have_prior_vset_update;
  logic have_imm_before_vl, have_vl_before_imm;
  logic have_illegal, have_keep_base, have_vl;
  logic [5:0] cfg_a, cfg_prev;
  logic [8:0] arch_type;
  logic [8:0] last_output_type;
  logic [8:0] last_output_type_next;
  logic [1:0] reserved_followup, reserved_followup_next;
  logic unsupported_followup, unsupported_followup_next;
  logic legal_after_illegal, legal_after_illegal_next;
  logic backpressure_prev;
  logic [1:0] backpressure_count;
  logic backpressure_vset;
  logic backpressure_released, backpressure_output_vset;
  logic redirect_walk_pending, redirect_arch_walk_pending;
  logic redirect_seen, walk_after_arch;
  logic ordinary_queued_after_vl, newpath_vset_enqueued;
  logic walk_recovery_pending, arch_recovery_pending;
  logic [8:0] recovery_type;
  logic [8:0] recovery_old_type;
  logic [10:0] followup_pending;
  logic [8:0] followup_type [0:10];
  logic [8:0] followup_other [0:10];
  logic [1:0] last_vset_kind;
  logic [1:0] last_vset_kind_next;
  logic [1:0] pair_pending_kind;
  logic [2:0] pair_sample;
  logic [8:0] prior_vsetvl_type;
  logic prior_vsetvl_type_valid;

  import frontend_vtype_resume_pkg::*;
  window_t resume_state, resume_next;

  always_comb begin : sample_resume
    beat_t b;
    logic [5:0] idx;
    logic [49:0] pc;
    b = '0;
    b.clean = !reset && !resume_boundary && !redirect && !walk_valid &&
      !walk_to_arch && !commit_valid && !commit_vsetvl;
    b.s0_flush_from_bpu = s0_flush_from_bpu;
    b.resume = resuming_vtype;
    b.accept = decode_can_accept;
    b.bypass = use_bypass;
    b.enqueued = enq_fire && enq_has_instruction;
    b.queued = queued;
    b.moved = dequeued;
    b.valid = cf_valid;
    b.deq_valid = deq_valid;
    b.deq = deq_id;
    // Reuse the IFU enqueue owner's start PC, including its wrap flag.
    for (int i = 0; i < 8; i++) begin
      idx = cf_ftq[i][5:0];
      pc = ftq_half_pc[idx] + {45'd0, cf_offset[i]} - {49'd0, !cf_rvc[i]};
      b.owner_ok[i] = ftq_pc_valid[idx] && ftq_flag[idx] == cf_ftq[i][6] &&
        cf_foldpc[i] == (pc[9:0] ^ pc[19:10] ^ pc[29:20] ^ pc[39:30] ^ {1'b0, pc[48:40]});
      b.lanes[i].id = {cf_ftq[i], cf_offset[i], cf_foldpc[i], cf_rvc[i], cf_instr[i]};
      b.lanes[i].half_pc = pc;
      b.lanes[i].payload = {cf_metadata[i], cf_exception[i]};
    end
    resume_next = advance(resume_state, b);
  end
  always_ff @(posedge clock) resume_state <= resume_next;

  assign quiet = !redirect && !resuming_vtype && !walk_valid &&
    !walk_to_arch && !commit_valid && !commit_vsetvl;

  function automatic logic output_vset_except(
    input logic [8:0] first_type, second_type,
    input logic check_second
  );
    output_vset_except = 1'b0;
    for (int i = 0; i < 8; i++)
      output_vset_except |= cf_active[i] && cf_ordinary[i] &&
        {1'b0, cf_instr[i][27:20]} != first_type &&
        (!check_second || {1'b0, cf_instr[i][27:20]} != second_type);
  endfunction

  function automatic logic followup_completed();
    followup_completed = 1'b0;
    for (int i = 0; i < 11; i++)
      followup_completed |= followup_pending[i] &&
        output_vset_except(followup_type[i], followup_other[i],
          i == F_REDIRECT_WALK_COMMIT || i == F_REDIRECT_ARCH_WALK_COMMIT ||
          i == F_COMMIT_WITH_NEW_VSET || i == F_PAYLOAD_WITHOUT_COMMIT);
  endfunction

  always_comb begin : scan_cfvec
    logic [31:0] x;
    logic bp_vset;
    seen_a = have_a;
    prior_plain = have_prior_plain;
    middle_vset = have_vset_middle;
    middle_vl = have_vl_middle;
    imm_before_vl = have_imm_before_vl;
    vl_before_imm = have_vl_before_imm;
    illegal_before = have_illegal;
    keep_base = have_keep_base;
    vl_seen = have_vl;
    first_cfg = cfg_a;
    prev_cfg = cfg_prev;
    same_cycle_vset_update = 0;
    reserved_followup_next = reserved_followup;
    unsupported_followup_next = unsupported_followup;
    legal_after_illegal_next = legal_after_illegal;
    last_output_type_next = last_output_type;
    last_vset_kind_next = last_vset_kind;
    bp_vset = backpressure_output_vset;

    for (int i = 0; i < 8; i++) begin
      x = cf_instr[i];
      cf_active[i] = quiet && decode_can_accept && cf_valid[i];
      cf_vli[i] = is_vli(x);
      cf_ivli[i] = is_ivli(x);
      cf_vl[i] = is_vl(x);
      cf_plain[i] = is_plain(x);
      cf_legal[i] = legal(x);
      cf_reserved[i] = reserved(x);
      cf_unsupported[i] = is_imm(x) && !reserved(x) && vlmax(x[25:20]) == 0;
      cf_keep_vl[i] = keep_vl(x);
      cf_ordinary[i] = ordinary_vset(x);
      cf_fault[i] = |cf_fetch_fault[i];
      before_a[i] = seen_a;
      before_plain[i] = prior_plain;
      before_middle_vset[i] = middle_vset;
      before_middle_vl[i] = middle_vl;
      before_imm_vl[i] = imm_before_vl;
      before_vl_imm[i] = vl_before_imm;
      before_keep_base[i] = keep_base;
      before_reserved_vli[i] = reserved_followup_next[0];
      before_reserved_ivli[i] = reserved_followup_next[1];
      before_unsupported[i] = unsupported_followup_next;
      before_legal_after_illegal[i] = legal_after_illegal_next;
      before_bp_vset[i] = bp_vset;
      before_multiple_vsets[i] = same_cycle_vset_update;
      cfg_diff_prev[i] = x[25:20] != prev_cfg;
      vlmax_changed[i] = vlmax(prev_cfg) != vlmax(first_cfg);
      vlmax_nonzero[i] = vlmax(x[25:20]) != 0;
      vlmax_matches_prev[i] = vlmax(x[25:20]) == vlmax(prev_cfg);
      vlmax_matches_first[i] = vlmax(x[25:20]) == vlmax(first_cfg);

      if (cf_active[i]) begin
        if (cf_plain[i]) begin
          reserved_followup_next = 0;
          unsupported_followup_next = 0;
          legal_after_illegal_next = 0;
          prior_plain = seen_a;
        end
        if (is_imm(x)) begin
          if (cf_vli[i] && cf_reserved[i] && seen_a)
            reserved_followup_next[0] = 1;
          if (cf_ivli[i] && cf_reserved[i] && seen_a)
            reserved_followup_next[1] = 1;
          if (cf_unsupported[i] && seen_a)
            unsupported_followup_next = 1;
          if (cf_legal[i] && illegal_before)
            legal_after_illegal_next = 1;
          if (cf_ordinary[i]) begin
            if (backpressure_released) bp_vset = 1;
            if (!seen_a) begin
              first_cfg = x[25:20];
              seen_a = 1;
            end else if (cfg_diff_prev[i]) begin
              same_cycle_vset_update = 1;
              middle_vset = prior_plain;
              imm_before_vl = 1;
              keep_base = 1;
            end
            prev_cfg = x[25:20];
            last_output_type_next = {1'b0, x[27:20]};
            last_vset_kind_next = cf_vli[i] ? 2'd1 : 2'd2;
            vl_before_imm = 0;
            illegal_before = 0;
          end else if (cf_reserved[i])
            illegal_before = 1;
        end
        if (cf_vl[i] && seen_a) begin
          vl_before_imm = 1;
          middle_vl = prior_plain;
          vl_seen = 1;
        end
      end
    end
  end

  always_comb begin
    pair_sample = 0;
    if (quiet && followup_pending[F_COMMIT_WITH_NEW_VSET] &&
        output_vset_except(followup_type[F_COMMIT_WITH_NEW_VSET], followup_other[F_COMMIT_WITH_NEW_VSET], 1'b1))
      pair_sample = {1'b0, pair_pending_kind} + 3'd1;
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      have_a <= 0; have_prior_plain <= 0; have_vset_middle <= 0;
      have_prior_vset_update <= 0;
      have_vl_middle <= 0;
      have_imm_before_vl <= 0; have_vl_before_imm <= 0;
      have_illegal <= 0; have_keep_base <= 0; have_vl <= 0;
      cfg_a <= 0; cfg_prev <= 0;
      arch_type <= 9'b100000000;
      last_output_type <= 9'b100000000;
      last_vset_kind <= 0; pair_pending_kind <= 0;
      reserved_followup <= 0;
      unsupported_followup <= 0; legal_after_illegal <= 0;
      backpressure_prev <= 0; backpressure_count <= 0;
      backpressure_vset <= 0; backpressure_released <= 0;
      backpressure_output_vset <= 0;
      redirect_walk_pending <= 0;
      redirect_arch_walk_pending <= 0; redirect_seen <= 0;
      walk_after_arch <= 0;
      ordinary_queued_after_vl <= 0; newpath_vset_enqueued <= 0;
      walk_recovery_pending <= 0; arch_recovery_pending <= 0;
      recovery_type <= 0; recovery_old_type <= 0;
      followup_pending <= 0;
      prior_vsetvl_type <= 0; prior_vsetvl_type_valid <= 0;
    end else begin
      backpressure_prev <= !decode_can_accept;
      if (quiet && backpressure_vset && backpressure_count >= 2 &&
          backpressure_prev && decode_can_accept)
        backpressure_released <= 1;
      if (backpressure_released && quiet && decode_can_accept) begin
        for (int i = 0; i < 8; i++)
          if (cf_valid[i] && ordinary_vset(cf_instr[i]))
            backpressure_output_vset <= 1;
      end
      if (|(cf_active & cf_plain & before_bp_vset) || !quiet) begin
        backpressure_released <= 0;
        backpressure_output_vset <= 0;
      end
      if (quiet && !decode_can_accept && cf_valid == 8'hff) begin
        if (backpressure_count != 3) backpressure_count <= backpressure_count + 1'b1;
        if (enq_fire && enq_has_vset) backpressure_vset <= 1;
      end else if (decode_can_accept || !quiet) begin
        backpressure_count <= 0;
        backpressure_vset <= 0;
      end
      if (commit_vsetvl) begin
        arch_type <= vsetvl_type;
        prior_vsetvl_type_valid <= 0;
      end else if (commit_valid) arch_type <= commit_type;
      if (have_vl && !commit_vsetvl && quiet) begin
        if (prior_vsetvl_type_valid && vsetvl_type != prior_vsetvl_type &&
            prior_vsetvl_type == last_output_type) begin
          followup_pending[F_PAYLOAD_WITHOUT_COMMIT] <= 1;
          followup_type[F_PAYLOAD_WITHOUT_COMMIT] <= vsetvl_type;
          followup_other[F_PAYLOAD_WITHOUT_COMMIT] <= prior_vsetvl_type;
        end
        prior_vsetvl_type <= vsetvl_type;
        prior_vsetvl_type_valid <= 1;
      end

      if (have_vl && enq_fire && enq_has_instruction && !enq_has_vset)
        ordinary_queued_after_vl <= 1;
      if (redirect_seen && resuming_vtype && enq_fire && enq_has_vset)
        newpath_vset_enqueued <= 1;
      if (walk_valid && resuming_vtype && !walk_to_arch && !commit_valid &&
          !commit_vsetvl && have_a && walk_type != last_output_type) begin
        walk_recovery_pending <= 1;
        arch_recovery_pending <= 0;
        recovery_type <= walk_type;
      end
      if (walk_to_arch && resuming_vtype && !walk_valid && !commit_valid &&
          !commit_vsetvl && have_a && arch_type != last_output_type) begin
        arch_recovery_pending <= 1;
        walk_recovery_pending <= 0;
        recovery_type <= arch_type;
        recovery_old_type <= last_output_type;
      end
      if (commit_valid && walk_valid && resuming_vtype && !redirect && !commit_vsetvl &&
          !walk_to_arch && have_a && last_output_type != commit_type &&
          last_output_type != walk_type) begin
        if (commit_type == walk_type) begin
          followup_pending[F_COMMIT_WALK_EQUAL] <= 1;
          followup_type[F_COMMIT_WALK_EQUAL] <= walk_type;
        end else begin
          followup_pending[F_COMMIT_WALK_DIFFERENT] <= 1;
          followup_type[F_COMMIT_WALK_DIFFERENT] <= walk_type;
        end
      end
      if (commit_valid && !commit_vsetvl && !redirect && !resuming_vtype &&
          !walk_valid && !walk_to_arch && last_vset_kind != 0) begin
        for (int i = 0; i < 8; i++) begin
          if (cf_valid[i] && decode_can_accept && ordinary_vset(cf_instr[i]) &&
              commit_type == last_output_type &&
              {1'b0, cf_instr[i][27:20]} != commit_type) begin
            followup_pending[F_COMMIT_WITH_NEW_VSET] <= 1;
            followup_type[F_COMMIT_WITH_NEW_VSET] <= commit_type;
            followup_other[F_COMMIT_WITH_NEW_VSET] <= {1'b0, cf_instr[i][27:20]};
            pair_pending_kind <= {last_vset_kind == 2, is_ivli(cf_instr[i])};
          end
        end
      end
      if (have_vl && commit_vsetvl && commit_valid && !walk_to_arch &&
          commit_type == last_output_type) begin
        if (redirect_walk_pending && newpath_vset_enqueued && !walk_valid &&
            resuming_vtype && commit_type == last_output_type &&
            vsetvl_type != commit_type) begin
          followup_pending[F_REDIRECT_WALK_COMMIT] <= 1;
          followup_type[F_REDIRECT_WALK_COMMIT] <= vsetvl_type;
          followup_other[F_REDIRECT_WALK_COMMIT] <= commit_type;
        end
        if (redirect_arch_walk_pending && newpath_vset_enqueued &&
            !walk_valid && resuming_vtype && commit_type == last_output_type &&
            vsetvl_type != commit_type) begin
          followup_pending[F_REDIRECT_ARCH_WALK_COMMIT] <= 1;
          followup_type[F_REDIRECT_ARCH_WALK_COMMIT] <= vsetvl_type;
          followup_other[F_REDIRECT_ARCH_WALK_COMMIT] <= commit_type;
        end
        if (!walk_valid) begin
          if (resuming_vtype && vsetvl_type == commit_type) begin
            followup_pending[F_VSETVL_COMMIT_EQUAL_RESUMING] <= 1; followup_type[F_VSETVL_COMMIT_EQUAL_RESUMING] <= vsetvl_type;
          end
          if (resuming_vtype && vsetvl_type != commit_type) begin
            followup_pending[F_VSETVL_COMMIT_DIFFERENT_RESUMING] <= 1; followup_type[F_VSETVL_COMMIT_DIFFERENT_RESUMING] <= vsetvl_type;
          end
          if (!resuming_vtype && !redirect && vsetvl_type != commit_type) begin
            followup_pending[F_VSETVL_COMMIT_DIFFERENT_RUNNING] <= 1; followup_type[F_VSETVL_COMMIT_DIFFERENT_RUNNING] <= vsetvl_type;
          end
        end else if (resuming_vtype) begin
          if (vsetvl_type != walk_type && vsetvl_type != commit_type &&
              walk_type != commit_type) begin
            followup_pending[F_VSETVL_COMMIT_WALK_DIFFERENT] <= 1; followup_type[F_VSETVL_COMMIT_WALK_DIFFERENT] <= vsetvl_type;
          end
          if (vsetvl_type == walk_type && vsetvl_type != commit_type) begin
            followup_pending[F_VSETVL_COMMIT_WALK_EQUAL] <= 1; followup_type[F_VSETVL_COMMIT_WALK_EQUAL] <= vsetvl_type;
          end
        end
      end

      if (redirect) begin
        redirect_seen <= 1;
        newpath_vset_enqueued <= 0;
        followup_pending <= 0;
        redirect_walk_pending <= have_vl && walk_valid && !walk_to_arch &&
          !walk_after_arch && walk_type == last_output_type;
        redirect_arch_walk_pending <= have_vl && walk_after_arch && walk_valid &&
          walk_type == last_output_type;
        ordinary_queued_after_vl <= 0;
        prior_vsetvl_type_valid <= 0;
        walk_recovery_pending <= walk_valid && resuming_vtype &&
          !walk_to_arch && !commit_valid && !commit_vsetvl && have_a &&
          walk_type != last_output_type;
        arch_recovery_pending <= walk_to_arch && !walk_valid && resuming_vtype &&
          !commit_valid && !commit_vsetvl && have_a &&
          arch_type != last_output_type;
      end
      if (resuming_vtype && walk_to_arch && !walk_valid) walk_after_arch <= 1;
      if (!resuming_vtype) walk_after_arch <= 0;
      if (commit_vsetvl || (!resuming_vtype && redirect_seen)) begin
        redirect_seen <= 0;
        newpath_vset_enqueued <= 0;
        walk_after_arch <= 0;
        redirect_walk_pending <= 0;
        redirect_arch_walk_pending <= 0;
      end
      if (quiet && decode_can_accept && |cf_valid) begin
        have_a <= seen_a;
        have_prior_vset_update <= have_prior_vset_update || same_cycle_vset_update;
        have_prior_plain <= prior_plain;
        have_vset_middle <= middle_vset;
        have_vl_middle <= middle_vl;
        have_imm_before_vl <= imm_before_vl;
        have_vl_before_imm <= vl_before_imm;
        have_illegal <= illegal_before;
        have_keep_base <= keep_base;
        have_vl <= vl_seen;
        cfg_a <= first_cfg;
        cfg_prev <= prev_cfg;
        last_output_type <= last_output_type_next;
        last_vset_kind <= last_vset_kind_next;
        reserved_followup <= reserved_followup_next;
        unsupported_followup <= unsupported_followup_next;
        legal_after_illegal <= legal_after_illegal_next;
        if ((walk_recovery_pending &&
             output_vset_except(recovery_type, '0, 1'b0)) ||
            (arch_recovery_pending &&
             output_vset_except(recovery_type, recovery_old_type, 1'b1)) ||
            followup_completed()) begin
          walk_recovery_pending <= 0;
          arch_recovery_pending <= 0;
          followup_pending <= 0;
        end
      end
      if (redirect || commit_vsetvl || walk_valid || walk_to_arch) begin
        have_a <= 0; have_prior_plain <= 0; have_vset_middle <= 0;
        have_vl_middle <= 0;
        have_imm_before_vl <= 0; have_vl_before_imm <= 0;
        have_illegal <= 0; have_keep_base <= 0;
        reserved_followup <= 0;
        unsupported_followup <= 0; legal_after_illegal <= 0;
        if (commit_vsetvl) have_vl <= 0;
      end
      if (redirect || commit_vsetvl || walk_valid || walk_to_arch ||
          commit_valid || resuming_vtype)
        have_prior_vset_update <= 0;
    end
  end

  covergroup frontend_vtype_cg @(posedge clock);
    option.per_instance = 1;
    VTYPE_legal_vsetvli_cp:
      coverpoint (|(cf_active & cf_vli & cf_legal & ~cf_keep_vl & before_a))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_legal_vsetivli_cp:
      coverpoint (|(cf_active & cf_ivli & cf_legal & before_a))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_before_commit_cp:
      coverpoint (|(cf_active & cf_vl & before_a))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_plain_imm_plain_cp:
      coverpoint (|(cf_active & cf_plain & before_plain & before_middle_vset))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_plain_vsetvl_plain_cp:
      coverpoint (|(cf_active & cf_plain & before_plain & before_middle_vl))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_multiple_imm_vsets_cp:
      coverpoint (|(cf_active & cf_ordinary & before_multiple_vsets & cfg_diff_prev))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_multiple_imm_vsets_cross_cycle_cp:
      coverpoint (|(cf_active & cf_ordinary & ~before_multiple_vsets &
        {8{have_prior_vset_update}} & cfg_diff_prev))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_imm_then_vsetvl_cp:
      coverpoint (|(cf_active & cf_vl & before_a & before_imm_vl))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_then_imm_cp:
      coverpoint (|(cf_active & cf_ordinary & before_vl_imm))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_full_backpressure_vset_cp:
      coverpoint (|(cf_active & cf_plain & before_bp_vset))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvli_reserved_cp:
      coverpoint (|(cf_active & cf_plain & before_reserved_vli))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetivli_reserved_cp:
      coverpoint (|(cf_active & cf_plain & before_reserved_ivli))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_unsupported_sew_lmul_cp:
      coverpoint (|(cf_active & cf_plain & before_unsupported))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_keep_vl_same_vlmax_cp:
      coverpoint (|(cf_active & cf_keep_vl & cf_legal & before_keep_base & vlmax_changed &
        vlmax_nonzero &
        vlmax_matches_prev))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_keep_vl_changed_vlmax_cp:
      coverpoint (|(cf_active & cf_keep_vl & cf_legal & before_keep_base & vlmax_changed &
        vlmax_nonzero &
        vlmax_matches_first))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_legal_after_illegal_cp:
      coverpoint (|(cf_active & cf_plain & before_legal_after_illegal))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_fetch_fault_vset_cp:
      coverpoint (|(cf_active & cf_legal & cf_fault & before_a))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_resuming_assert_cp:
      coverpoint resume_next.hold_hit iff (!reset) { bins observed = {1'b1}; }
    VTYPE_resuming_release_cp:
      coverpoint resume_next.release_hit iff (!reset) { bins observed = {1'b1}; }
    VTYPE_walk_restore_cp:
      coverpoint (walk_recovery_pending &&
        output_vset_except(recovery_type, '0, 1'b0))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_walk_to_arch_restore_cp:
      coverpoint (arch_recovery_pending &&
        output_vset_except(recovery_type, recovery_old_type, 1'b1))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_commit_with_walk_to_arch_cp:
      coverpoint (walk_to_arch && resuming_vtype && !walk_valid && commit_valid &&
        !commit_vsetvl && arch_type != commit_type &&
        last_output_type != arch_type && last_output_type != commit_type)
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_redirect_without_feedback_cp:
      coverpoint (redirect && vl_seen && !resuming_vtype && !walk_valid &&
        !walk_to_arch && !commit_valid && !commit_vsetvl && queued != 0 &&
        ordinary_queued_after_vl)
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_redirect_walk_commit_cp:
      coverpoint (followup_pending[F_REDIRECT_WALK_COMMIT] &&
        output_vset_except(followup_type[F_REDIRECT_WALK_COMMIT], followup_other[F_REDIRECT_WALK_COMMIT], 1'b1))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_redirect_arch_walk_commit_cp:
      coverpoint (followup_pending[F_REDIRECT_ARCH_WALK_COMMIT] &&
        output_vset_except(followup_type[F_REDIRECT_ARCH_WALK_COMMIT], followup_other[F_REDIRECT_ARCH_WALK_COMMIT], 1'b1))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_commit_with_new_vset_cp:
      coverpoint pair_sample iff (!reset && followup_pending[F_COMMIT_WITH_NEW_VSET] &&
        output_vset_except(followup_type[F_COMMIT_WITH_NEW_VSET], followup_other[F_COMMIT_WITH_NEW_VSET], 1'b1)) {
        bins vli_commit_vli_output = {1};
        bins vli_commit_ivli_output = {2};
        bins ivli_commit_vli_output = {3};
        bins ivli_commit_ivli_output = {4};
      }
    VTYPE_commit_walk_equal_cp:
      coverpoint (followup_pending[F_COMMIT_WALK_EQUAL] &&
        output_vset_except(followup_type[F_COMMIT_WALK_EQUAL], '0, 1'b0))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_commit_walk_different_cp:
      coverpoint (followup_pending[F_COMMIT_WALK_DIFFERENT] &&
        output_vset_except(followup_type[F_COMMIT_WALK_DIFFERENT], '0, 1'b0))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_payload_without_commit_cp:
      coverpoint (followup_pending[F_PAYLOAD_WITHOUT_COMMIT] &&
        output_vset_except(followup_type[F_PAYLOAD_WITHOUT_COMMIT], followup_other[F_PAYLOAD_WITHOUT_COMMIT], 1'b1))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_commit_equal_resuming_cp:
      coverpoint (followup_pending[F_VSETVL_COMMIT_EQUAL_RESUMING] &&
        output_vset_except(followup_type[F_VSETVL_COMMIT_EQUAL_RESUMING], '0, 1'b0))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_commit_different_resuming_cp:
      coverpoint (followup_pending[F_VSETVL_COMMIT_DIFFERENT_RESUMING] &&
        output_vset_except(followup_type[F_VSETVL_COMMIT_DIFFERENT_RESUMING], '0, 1'b0))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_commit_different_running_cp:
      coverpoint (followup_pending[F_VSETVL_COMMIT_DIFFERENT_RUNNING] &&
        output_vset_except(followup_type[F_VSETVL_COMMIT_DIFFERENT_RUNNING], '0, 1'b0))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_commit_walk_different_cp:
      coverpoint (followup_pending[F_VSETVL_COMMIT_WALK_DIFFERENT] &&
        output_vset_except(followup_type[F_VSETVL_COMMIT_WALK_DIFFERENT], '0, 1'b0))
        iff (!reset) { bins observed = {1'b1}; }
    VTYPE_vsetvl_commit_walk_equal_cp:
      coverpoint (followup_pending[F_VSETVL_COMMIT_WALK_EQUAL] &&
        output_vset_except(followup_type[F_VSETVL_COMMIT_WALK_EQUAL], '0, 1'b0))
        iff (!reset) { bins observed = {1'b1}; }
  endgroup
  frontend_vtype_cg cg = new();
endmodule
