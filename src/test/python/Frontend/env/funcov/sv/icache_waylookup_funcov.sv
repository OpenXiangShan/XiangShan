module frontend_icache_waylookup_funcov #(
  parameter int PTR_WIDTH = 6
) (
  input logic clock, reset,
  input logic redirect_flush, bpu_flush, bpu_s2, bpu_s3, fencei, exception_valid,
  input logic [PTR_WIDTH-1:0] exception_ptr,
  input logic [PTR_WIDTH-1:0] occupancy, read_ptr, write_ptr,
  input logic [6:0] tail_ftq_idx,
  input logic write_valid, write_ready, write_two, write_exception,
  input logic read_valid, read_ready, read_two, second_visible,
  input logic refill, refill_corrupt,
  input logic ftq_valid, ftq_pair, second_ftq_crosses, data_read_ready,
  input logic mainpipe_stalled, prefetch_waits_to_write, mixed_write,
  input logic prefetch_pair_has_itlb_fault,
  input logic [1:0][56:0] enqueue_id, dequeue_id,
  input logic [1:0][128:0] enqueue_payload, dequeue_payload,
  input logic [1:0] dequeue_crosses,
  input logic [1:0][58:0] read_fault,
  input logic [58:0] write_fault,
  input logic [35:0] refill_tag,
  input logic [7:0] refill_set,
  input logic [3:0] refill_way,
  input logic [35:0] head_tag,
  input logic [3:0][7:0] entry_set,
  input logic [3:0][3:0] entry_way,
  input logic [31:0] refill_rvc,
  input logic [(2**(PTR_WIDTH-1))-1:0][35:0] tags,
  input logic [(2**(PTR_WIDTH-1))-1:0][7:0] entry_set0, entry_set1,
  input logic [(2**(PTR_WIDTH-1))-1:0][3:0] entry_way0, entry_way1,
  input logic [(2**(PTR_WIDTH-1))-1:0][31:0] entry_rvc0, entry_rvc1,
  input logic [(2**(PTR_WIDTH-1))-1:0] entry_code0, entry_code1
);
  localparam int CAPACITY = 2 ** (PTR_WIDTH - 1);
  wire enqueue = write_valid && write_ready;
  wire dequeue = read_valid && read_ready;
  wire [1:0] enqueued = enqueue ? (write_two ? 2'd2 : 2'd1) : 2'd0;
  wire [1:0] dequeued = dequeue ? (read_two ? 2'd2 : 2'd1) : 2'd0;
  // The first entry exposes its tag. The second entry exposes set and way.
  logic head_update, second_way_match;
  always_comb begin
    head_update = 1'b0;
    second_way_match = 1'b0;
    for (int line = 0; line < 2; line++) begin
      if (refill_set == entry_set[line] &&
          (refill_tag == head_tag || refill_way == entry_way[line]))
        head_update = 1'b1;
      if (refill_set == entry_set[line + 2] && refill_way == entry_way[line + 2])
        second_way_match = 1'b1;
    end
  end

  logic check_movement, check_redirect, check_tail_drop;
  logic [PTR_WIDTH-1:0] expected_read, expected_write;
  logic [1:0] prior_enqueue, prior_dequeue;
  logic prior_exception_write, capacity_stall;
  logic [1:0] prior_stall_width;
  logic stall_full, stall_full_dual_dequeue;
  logic redirect_normal, redirect_pending_exception, redirect_retained_exception, redirect_empty;
  logic check_bpu_resolution, bpu_prior_match, bpu_prior_empty, bpu_prior_exception;
  logic bpu_prior_pending, bpu_expected_exception;
  wire exception_pending = exception_valid &&
    PTR_WIDTH'(exception_ptr - read_ptr) < occupancy;
  logic [CAPACITY-1:0] live_mask, active_update;
  logic [CAPACITY-1:0][3:0] expected_way0, expected_way1;
  logic [CAPACITY-1:0][31:0] expected_rvc0, expected_rvc1;
  logic [CAPACITY-1:0] expected_code0, expected_code1;
  logic [CAPACITY-1:0][35:0] expected_tags;
  logic [CAPACITY-1:0][7:0] expected_set0, expected_set1;
  logic check_refill, refill_matched, refill_evicted, refill_late_entry, refill_was_corrupt;
  logic update_expected_at_first, update_expected_at_second, refill_matches_head;
  logic [1:0] refill_consumer_width;
  logic refill_with_enqueue, refill_with_redirect, refill_with_bpu, refill_bpu_matches;
  logic [CAPACITY-1:0] checked_indices;
  logic correct_metadata;
  wire [PTR_WIDTH-2:0] head_index = read_ptr[PTR_WIDTH-2:0];
  wire [PTR_WIDTH-2:0] second_index = head_index + 1'b1;
  wire [PTR_WIDTH-2:0] tail_index = write_ptr[PTR_WIDTH-2:0];
  wire [PTR_WIDTH-2:0] next_tail_index = tail_index + 1'b1;
  logic [CAPACITY-1:0] original_present, opened_dual, paired_second, started_empty, mixed_owner;
  logic [CAPACITY-1:0] first_after_reset, originally_exceptional;
  logic [56:0] original_identity [CAPACITY];
  logic [128:0] original_payload [CAPACITY];
  logic [58:0] original_exception [CAPACITY];
  logic fresh_reset, waited_on_ifu, waited_on_ftq;
  logic reset_had_exception, reset_had_unread_exception;
  logic reset_exception_present, reset_exception_unread;
  logic reset_observed;
  logic corrupt_at_second, corrupt_at_later;
  logic no_ready_after_refill, saved_refill_corrupt;
  logic blocked_exception, pending_blocked_exception;
  logic [56:0] pending_write_identity;
  wire queue_context = !reset && !redirect_flush && !bpu_flush && !refill;
  wire [1:0] original_read_matches;
  wire head_consumed = queue_context && dequeued != 0 && original_read_matches[0];
  wire pair_consumed = head_consumed && dequeued == 2 && original_read_matches[1];
  logic split_first, split_had_exception;
  logic [PTR_WIDTH-1:0] split_second_ptr;
  wire [PTR_WIDTH-2:0] live_second = second_index;
  wire pending_clean_write = prefetch_waits_to_write && !write_valid && refill &&
    occupancy <= PTR_WIDTH'(CAPACITY-2) && !exception_valid;
  typedef enum logic [1:0] {NO_AFFECTED_LINE, SINGLE_HEAD, CROSS_HEAD, CROSS_TAIL} affected_line_t;
  affected_line_t affected_line, observed_affected_line;
  logic captured_fault_pair;
  logic [PTR_WIDTH-1:0] fault_pair_entry;
  logic [56:0] excluded_second_identity;
  wire certified_fault_without_second_entry = !reset && !redirect_flush && !bpu_flush &&
    !refill && captured_fault_pair && read_valid && occupancy == 1 && exception_pending &&
    exception_ptr == fault_pair_entry && read_ptr == fault_pair_entry &&
    write_ptr == fault_pair_entry + 1'b1 && !write_ready && !second_visible &&
    original_read_matches[0] && dequeue_id[1] == excluded_second_identity;
  always_ff @(posedge clock) begin
    if (reset || redirect_flush || bpu_flush) begin
      captured_fault_pair <= 1'b0;
    end else if (enqueue && write_exception) begin
      captured_fault_pair <= prefetch_pair_has_itlb_fault && !write_two;
      fault_pair_entry <= write_ptr;
      excluded_second_identity <= enqueue_id[1];
    end else if (dequeue && read_ptr == fault_pair_entry) begin
      captured_fault_pair <= 1'b0;
    end
  end

  logic second_miss_fills, second_hit_replaced;
  logic [1:0] changed_line;
  logic previous_selection_wait, observed_line_eviction, second_update_waits_for_read;
  logic [PTR_WIDTH-1:0] updated_read_ptr;
  logic [56:0] updated_second_owner;
  wire selection_wait = !reset && refill && !refill_corrupt && ftq_pair && ftq_valid &&
    read_valid && !second_visible && !dequeue && !data_read_ready &&
    !redirect_flush && !bpu_flush && original_present[second_index] &&
    dequeue_id[1] == original_identity[second_index] &&
    (second_miss_fills || second_hit_replaced);
  wire selection_recovers = second_update_waits_for_read && !reset && !refill &&
    !bpu_flush && !redirect_flush && ftq_valid && dequeue &&
    ((read_two && read_ptr == updated_read_ptr && dequeue_id[1] == updated_second_owner) ||
     (read_ptr == updated_read_ptr + 1'b1 && dequeue_id[0] == updated_second_owner));

  // The tail payload is immaterial for a single-line dequeue.
  for (genvar block = 0; block < 2; block++) begin : g_queue_owner
    wire [PTR_WIDTH-2:0] index = head_index + (PTR_WIDTH-1)'(block);
    // {tag, attribute, line0, line1}. Each line has set, way, RVC and code.
    assign original_read_matches[block] = original_present[index] &&
      original_identity[index] == dequeue_id[block] &&
      original_payload[index][128:45] == dequeue_payload[block][128:45] &&
      (!dequeue_crosses[block] || original_payload[index][44:0] == dequeue_payload[block][44:0]) &&
      (originally_exceptional[index] ? read_fault[block] == original_exception[index] :
       read_fault[block][58:56] == 0);
  end

  always_comb begin
    second_miss_fills = 1'b0;
    second_hit_replaced = 1'b0;
    changed_line = '0;
    affected_line = NO_AFFECTED_LINE;
    if (occupancy >= 2 && active_update[live_second] && !active_update[head_index]) begin
      changed_line[0] = refill_set == entry_set0[live_second];
      changed_line[1] = second_ftq_crosses && refill_set == entry_set1[live_second];
      if ($onehot(changed_line)) begin
        automatic logic [3:0] old_way = changed_line[0] ? entry_way0[live_second] : entry_way1[live_second];
        second_miss_fills = tags[live_second] == refill_tag && old_way == 0 && $onehot(refill_way);
        second_hit_replaced = tags[live_second] != refill_tag && old_way == refill_way && $onehot(old_way);
        affected_line = !second_ftq_crosses ? SINGLE_HEAD : changed_line[0] ? CROSS_HEAD : CROSS_TAIL;
      end
    end
  end

  always_ff @(posedge clock) begin
    if (reset || redirect_flush || bpu_flush) begin
      previous_selection_wait <= 1'b0;
      second_update_waits_for_read <= 1'b0;
    end else begin
      previous_selection_wait <= selection_wait;
      if (selection_wait) begin
        observed_affected_line <= affected_line;
        observed_line_eviction <= second_hit_replaced;
        updated_read_ptr <= read_ptr;
        updated_second_owner <= dequeue_id[1];
      end
      if (previous_selection_wait)
        second_update_waits_for_read <= read_ptr == updated_read_ptr &&
          correct_metadata && second_visible && !refill;
      else if (refill || selection_recovers ||
               (dequeue && read_ptr != updated_read_ptr))
        second_update_waits_for_read <= 1'b0;
    end
  end

  always_ff @(posedge clock) begin
    reset_observed <= reset;
    if (reset && !reset_observed) begin
      reset_had_exception <= exception_valid;
      reset_had_unread_exception <= exception_pending;
    end
    if (!reset && fresh_reset && enqueue) begin
      reset_exception_present <= reset_had_exception;
      reset_exception_unread <= reset_had_unread_exception;
    end
    if (reset || redirect_flush || bpu_flush) begin
      original_present <= '0;
      fresh_reset <= reset;
      split_first <= 1'b0;
      waited_on_ifu <= 1'b0;
      waited_on_ftq <= 1'b0;
      no_ready_after_refill <= 1'b0;
      blocked_exception <= 1'b0;
    end else begin
      if (refill)
        original_present <= original_present & ~(active_update & {CAPACITY{!refill_corrupt}});
      if (dequeue) begin
        original_present[head_index] <= 1'b0;
        if (read_two) original_present[second_index] <= 1'b0;
      end
      if (enqueue) begin
        original_present[tail_index] <= 1'b1;
        original_identity[tail_index] <= enqueue_id[0];
        original_payload[tail_index] <= enqueue_payload[0];
        original_exception[tail_index] <= write_fault;
        originally_exceptional[tail_index] <= write_exception;
        opened_dual[tail_index] <= write_two;
        paired_second[tail_index] <= 1'b0;
        started_empty[tail_index] <= occupancy == 0 && !dequeue;
        mixed_owner[tail_index] <= mixed_write && !write_two;
        first_after_reset[tail_index] <= fresh_reset && occupancy == 0 && !exception_valid &&
          read_ptr == 0 && write_ptr == 0;
        fresh_reset <= 1'b0;
        if (write_two) begin
          original_present[next_tail_index] <= 1'b1;
          original_identity[next_tail_index] <= enqueue_id[1];
          original_payload[next_tail_index] <= enqueue_payload[1];
          originally_exceptional[next_tail_index] <= 1'b0;
          opened_dual[next_tail_index] <= 1'b0;
          paired_second[next_tail_index] <= 1'b1;
          started_empty[next_tail_index] <= 1'b0;
          mixed_owner[next_tail_index] <= 1'b0;
          first_after_reset[next_tail_index] <= 1'b0;
        end
      end
      if (dequeue || refill || !read_valid) begin
        waited_on_ifu <= 1'b0;
        waited_on_ftq <= 1'b0;
      end else begin
        waited_on_ifu <= waited_on_ifu ||
          (mainpipe_stalled && ftq_valid && !read_ready && !exception_valid);
        waited_on_ftq <= waited_on_ftq || (!ftq_valid && !read_ready && !exception_valid &&
          !enqueue);
      end
      if (head_consumed && !read_two && second_visible && paired_second[second_index]) begin
        split_first <= 1'b1;
        split_had_exception <= originally_exceptional[head_index];
        split_second_ptr <= read_ptr + 1'b1;
      end else if (dequeue || refill) begin
        split_first <= 1'b0;
      end
      if (pending_clean_write) begin
        no_ready_after_refill <= 1'b1;
        pending_write_identity <= enqueue_id[0];
        saved_refill_corrupt <= refill_corrupt;
      end else if (enqueue || !prefetch_waits_to_write) begin
        no_ready_after_refill <= 1'b0;
      end
      blocked_exception <= exception_valid && write_valid && !write_ready &&
        occupancy <= PTR_WIDTH'(CAPACITY-2);
      pending_blocked_exception <= exception_pending;
    end
  end
  wire correct_movement = read_ptr == expected_read && write_ptr == expected_write;

  // Classify the old live interval before redirect resets the pointers.
  wire live_entries_wrap = int'(head_index) + int'(occupancy) > CAPACITY;
  logic redirect_normal_check, redirect_normal_recovery;
  logic redirect_old_empty, redirect_old_multiple, redirect_old_dual;
  logic redirect_old_full, redirect_old_wrap;
  wire redirect_normal_drained = occupancy == 0 && read_ptr == 0 && write_ptr == 0 &&
    tail_ftq_idx == 0 && !exception_valid && !read_valid;
  always_ff @(posedge clock) begin
    if (reset || bpu_flush || bpu_s2 || bpu_s3 || fencei || refill) begin
      redirect_normal_check <= 1'b0;
      redirect_normal_recovery <= 1'b0;
    end else begin
      redirect_normal_check <= redirect_flush && !exception_valid && !enqueue && !read_valid;
      if (redirect_flush) begin
        redirect_old_empty <= occupancy == 0;
        redirect_old_multiple <= occupancy > 1;
        redirect_old_dual <= |(live_mask & (opened_dual | paired_second));
        redirect_old_full <= occupancy == PTR_WIDTH'(CAPACITY);
        redirect_old_wrap <= live_entries_wrap;
        redirect_normal_recovery <= 1'b0;
      end else if (redirect_normal_check) begin
        redirect_normal_recovery <= redirect_normal_drained;
      end else if (dequeue) begin
        redirect_normal_recovery <= 1'b0;
      end
    end
  end
  wire new_path_consumed = redirect_normal_recovery && head_consumed &&
    (!read_two || pair_consumed) && !bpu_s2 && !bpu_s3 && !fencei;

  logic cold_entry_matches_refill;
  logic cold_refill_owner_valid;
  logic [56:0] cold_refill_owner;
  always_comb begin
    cold_entry_matches_refill = 1'b0;
    cold_refill_owner_valid = 1'b0;
    cold_refill_owner = '0;
    for (int index = 0; index < CAPACITY; index++) begin
      if (live_mask[index] && tags[index] == refill_tag &&
          entry_set0[index] == refill_set && entry_way0[index] == 0) begin
        cold_refill_owner_valid = !cold_entry_matches_refill && original_present[index];
        cold_entry_matches_refill = 1'b1;
        cold_refill_owner = original_identity[index];
      end
    end
  end
  always_comb begin
    correct_metadata = 1'b1;
    for (int index = 0; index < CAPACITY; index++) begin
      live_mask[index] = PTR_WIDTH'((index - int'(head_index) + CAPACITY) % CAPACITY) < occupancy;
      active_update[index] = live_mask[index] && ((refill_set == entry_set0[index] &&
        (refill_tag == tags[index] || refill_way == entry_way0[index])) ||
        (refill_set == entry_set1[index] &&
        (refill_tag == tags[index] || refill_way == entry_way1[index])));
      if (checked_indices[index])
        correct_metadata &= tags[index] == expected_tags[index] &&
          entry_set0[index] == expected_set0[index] && entry_set1[index] == expected_set1[index] &&
          entry_way0[index] == expected_way0[index] && entry_way1[index] == expected_way1[index] &&
          entry_rvc0[index] == expected_rvc0[index] && entry_rvc1[index] == expected_rvc1[index] &&
          entry_code0[index] == expected_code0[index] && entry_code1[index] == expected_code1[index];
    end
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      check_movement <= 1'b0;
      check_redirect <= 1'b0;
      check_tail_drop <= 1'b0;
      capacity_stall <= 1'b0;
      stall_full <= 1'b0;
      stall_full_dual_dequeue <= 1'b0;
      check_bpu_resolution <= 1'b0;
      check_refill <= 1'b0;
    end else begin
      prior_enqueue <= enqueued;
      prior_dequeue <= dequeued;
      prior_exception_write <= enqueue && write_exception;
      check_movement <= !redirect_flush && !bpu_flush && (enqueue || dequeue);
      check_redirect <= redirect_flush && (occupancy != 0 || exception_valid);
      redirect_normal <= redirect_flush && occupancy > 1 && !exception_valid;
      redirect_pending_exception <= redirect_flush && exception_pending;
      redirect_retained_exception <= redirect_flush && exception_valid && !exception_pending;
      redirect_empty <= redirect_flush && occupancy == 0 && !exception_valid;
      check_tail_drop <= !redirect_flush && bpu_flush && occupancy != 0;
      expected_read <= read_ptr + PTR_WIDTH'(dequeued);
      expected_write <= bpu_flush && occupancy != 0
        ? write_ptr - 1'b1 : write_ptr + PTR_WIDTH'(enqueued);
      check_bpu_resolution <= !redirect_flush && (bpu_s2 || bpu_s3);
      bpu_prior_match <= bpu_s3 && bpu_flush;
      bpu_prior_empty <= occupancy == 0;
      bpu_prior_exception <= exception_valid;
      bpu_prior_pending <= exception_pending;
      bpu_expected_exception <= exception_valid &&
        !(bpu_s3 && bpu_flush && exception_ptr == write_ptr - 1'b1);
      if (redirect_flush || bpu_flush || enqueue || !write_valid) begin
        capacity_stall <= 1'b0;
        stall_full_dual_dequeue <= 1'b0;
      end else if (!write_ready && !exception_valid &&
                   (occupancy == PTR_WIDTH'(CAPACITY) || occupancy == PTR_WIDTH'(CAPACITY - 1))) begin
        capacity_stall <= 1'b1;
        prior_stall_width <= write_two ? 2'd2 : 2'd1;
        if (!capacity_stall)
          stall_full <= occupancy == PTR_WIDTH'(CAPACITY);
        stall_full_dual_dequeue <= occupancy == PTR_WIDTH'(CAPACITY) && dequeued == 2;
      end

      check_refill <= refill && occupancy != 0;
      refill_matched <= 1'b0;
      refill_evicted <= 1'b0;
      refill_was_corrupt <= refill_corrupt;
      refill_consumer_width <= dequeued;
      corrupt_at_second <= occupancy > 1 && active_update[second_index];
      corrupt_at_later <= |(active_update & ~((CAPACITY'(1) << head_index) |
        (CAPACITY'(1) << second_index)));
      refill_matches_head <= active_update[head_index];
      update_expected_at_first <= active_update[head_index];
      update_expected_at_second <= occupancy > 1 && active_update[second_index];
      refill_late_entry <= |(active_update & ~((CAPACITY'(1) << head_index) |
        (CAPACITY'(1) << second_index)));
      refill_with_enqueue <= !redirect_flush && write_valid;
      refill_with_redirect <= redirect_flush;
      refill_with_bpu <= !redirect_flush && bpu_s3;
      refill_bpu_matches <= bpu_flush;
      checked_indices <= live_mask;
      expected_tags <= tags;
      expected_set0 <= entry_set0;
      expected_set1 <= entry_set1;
      expected_way0 <= entry_way0;
      expected_way1 <= entry_way1;
      expected_rvc0 <= entry_rvc0;
      expected_rvc1 <= entry_rvc1;
      expected_code0 <= entry_code0;
      expected_code1 <= entry_code1;
      for (int index = 0; index < CAPACITY; index++) begin
        if (refill && !refill_corrupt && live_mask[index]) begin
          if (refill_set == entry_set0[index]) begin
            if (refill_tag == tags[index]) begin
              refill_matched <= 1'b1;
              expected_way0[index] <= refill_way;
              expected_rvc0[index] <= refill_rvc;
              expected_code0[index] <= ^{refill_tag, refill_rvc};
            end else if (refill_way == entry_way0[index]) begin
              refill_evicted <= 1'b1;
              expected_way0[index] <= '0;
            end
          end
          if (refill_set == entry_set1[index]) begin
            if (refill_tag == tags[index]) begin
              refill_matched <= 1'b1;
              expected_way1[index] <= refill_way;
              expected_rvc1[index] <= refill_rvc;
              expected_code1[index] <= ^{refill_tag, refill_rvc};
            end else if (refill_way == entry_way1[index]) begin
              refill_evicted <= 1'b1;
              expected_way1[index] <= '0;
            end
          end
        end
      end
    end
  end

  covergroup icache_waylookup_queue_cg @(posedge clock);
    option.per_instance = 1;
    consumed_original_record_cp: coverpoint {opened_dual[head_index],
      originally_exceptional[head_index], read_two, dequeue_crosses[0]}
      iff (head_consumed && (!read_two || (pair_consumed && paired_second[second_index]))) {
      bins single_line = {4'b0000};
      bins single_cross_line = {4'b0001};
      wildcard bins dual = {4'b101?};
      wildcard bins exceptional_single = {4'b010?};
      wildcard bins shared_exception_head = {4'b110?};
    }
    split_original_pair_cp: coverpoint split_had_exception iff (
      head_consumed && split_first && read_ptr == split_second_ptr && !read_two &&
      !originally_exceptional[head_index]) {
      bins normal_second_preserved = {0};
      bins exception_not_copied_to_second = {1};
    }
    mixed_flow_queue_cp: coverpoint mixed_owner[head_index] iff (head_consumed && !read_two) {
      bins only_ftq_owner_consumed = {1};
    }
    queue_recovery_cp: coverpoint {started_empty[head_index], waited_on_ifu, waited_on_ftq, read_two}
      iff (head_consumed && (!read_two || pair_consumed)) {
      wildcard bins starts_empty_single = {4'b1??0};
      wildcard bins starts_empty_dual = {4'b1??1};
      wildcard bins ifu_stall_single = {4'b?1?0};
      wildcard bins ifu_stall_dual = {4'b?1?1};
      wildcard bins absent_ftq_single = {4'b??10};
      wildcard bins absent_ftq_dual = {4'b??11};
    }
    refill_blocked_write_recovery_cp: coverpoint {saved_refill_corrupt, write_two}
      iff (!reset && !refill && enqueue && no_ready_after_refill &&
           enqueue_id[0] == pending_write_identity) {
      bins clean_single = {2'b00};
      bins clean_dual = {2'b01};
      bins corrupt_single = {2'b10};
      bins corrupt_dual = {2'b11};
    }
    exception_blocks_write_cp: coverpoint pending_blocked_exception
      iff (!reset && blocked_exception && exception_valid && write_ptr == expected_write) {
      bins record_not_read = {1};
      bins exception_only_remains = {0};
    }
    reset_first_consumption_cp: coverpoint read_two
      iff (head_consumed && first_after_reset[head_index] && (!read_two || pair_consumed)) {
      bins single = {0};
      bins dual = {1};
    }
    reset_exception_recovery_cp: coverpoint reset_exception_unread
      iff (head_consumed && first_after_reset[head_index] &&
           reset_exception_present && !exception_valid && (!read_two || pair_consumed)) {
      bins exception_unread_before_reset = {1};
      bins exception_consumed_before_reset = {0};
    }
    wrap_read_cp: coverpoint read_two iff (head_consumed && (&head_index) && (!read_two || pair_consumed)) {
      bins single = {0};
      bins dual = {1};
    }
    capacity_scenario_cp: coverpoint {stall_full, stall_full_dual_dequeue, prior_stall_width}
      iff (!reset && capacity_stall && enqueue && prior_stall_width == enqueued) {
      bins full_dual_dequeue_then_dual_write = {4'b1110};
      bins one_empty_single_write = {4'b0001};
      bins one_empty_dual_write = {4'b0010};
    }
    enqueue_cp: coverpoint prior_enqueue iff (!reset && check_movement && correct_movement) {
      bins single = {1};
      bins dual = {2};
    }
    dequeue_cp: coverpoint prior_dequeue iff (!reset && check_movement && correct_movement) {
      bins single = {1};
      bins dual = {2};
    }
    exception_record_cp: coverpoint exception_valid
      iff (!reset && check_movement && prior_exception_write) {
      bins recorded = {1};
    }
    capacity_recovery_cp: coverpoint enqueued
      iff (!reset && capacity_stall && enqueue && prior_stall_width == enqueued) {
      bins single = {1};
      bins dual = {2};
    }
  endgroup

  covergroup icache_waylookup_flush_cg @(posedge clock);
    option.per_instance = 1;
    redirect_scenario_cp: coverpoint {redirect_normal, redirect_pending_exception,
      redirect_retained_exception, redirect_empty}
      iff (!reset && occupancy == 0 && !exception_valid && read_ptr == 0 && write_ptr == 0) {
      bins normal_entries = {4'b1000};
      bins unread_exception = {4'b0100};
      bins consumed_exception = {4'b0010};
      bins already_empty = {4'b0001};
    }
    redirect_multi_recovery_cp: coverpoint {redirect_old_full, redirect_old_wrap}
      iff (new_path_consumed && redirect_old_multiple) {
      bins multiple_entries = {2'b00};
      bins wrapped_entries = {2'b01};
      bins full_at_zero = {2'b10};
      bins full_and_wrapped = {2'b11};
    }
    redirect_normal_recovery_cp: coverpoint {redirect_old_empty, redirect_old_multiple, redirect_old_dual}
      iff (new_path_consumed) {
      wildcard bins single_entry = {3'b00?};
      bins multiple_single_writes = {3'b010};
      bins multiple_with_dual_write = {3'b011};
      bins already_empty = {3'b100};
    }
    bpu_resolution_cp: coverpoint {bpu_prior_match, bpu_prior_empty, bpu_prior_exception,
      bpu_prior_pending, exception_valid}
      iff (!reset && check_bpu_resolution && correct_movement &&
           bpu_expected_exception == exception_valid) {
      bins matching_normal_tail = {5'b10000};
      bins preserved_normal_tail = {5'b00000};
      bins matching_empty = {5'b11000};
      bins preserved_empty = {5'b01000};
      bins cleared_pending_exception = {5'b10110};
      bins cleared_consumed_exception[] = {5'b10100, 5'b11100};
      bins preserved_pending_exception = {5'b00111};
      bins preserved_consumed_exception[] = {5'b00101, 5'b01101};
    }
    redirect_clear_cp: coverpoint occupancy iff (!reset && check_redirect && !exception_valid) {
      bins empty = {0};
    }
    bpu_tail_drop_cp: coverpoint prior_dequeue iff (!reset && check_tail_drop && correct_movement) {
      bins no_dequeue = {0};
      bins one_dequeued = {1};
      bins two_dequeued = {2};
    }
    bpu_empty_cp: coverpoint occupancy iff (!reset && bpu_flush && !redirect_flush) {
      bins empty_queue = {0};
    }
  endgroup

  covergroup icache_waylookup_refill_update_cg @(posedge clock);
    option.per_instance = 1;
    metadata_after_response_cp: coverpoint {refill_was_corrupt, refill_matched, refill_evicted,
      refill_matches_head}
      iff (!reset && check_refill && correct_metadata) {
      wildcard bins matched_tag = {4'b01??};
      wildcard bins replaced_way = {4'b001?};
      bins unrelated_clean_return = {4'b0000};
      bins corrupt_matching_head = {4'b1001};
      bins corrupt_unrelated_to_head = {4'b1000};
    }
    update_position_cp: coverpoint {update_expected_at_first, update_expected_at_second,
      refill_late_entry, refill_consumer_width != 0}
      iff (!reset && check_refill && !refill_was_corrupt && correct_metadata) {
      wildcard bins head_only = {4'b100?};
      wildcard bins second_only = {4'b010?};
      wildcard bins after_second = {4'b001?};
    }
    concurrent_response_cp: coverpoint {refill_was_corrupt, refill_with_enqueue,
      refill_with_redirect, refill_with_bpu, refill_bpu_matches}
      iff (!reset && check_refill && correct_metadata) {
      bins clean_redirect = {5'b00100};
      bins corrupt_redirect = {5'b10100};
      wildcard bins clean_with_bpu_match = {5'b0?011};
      wildcard bins corrupt_with_bpu_match = {5'b1?011};
      wildcard bins clean_with_bpu_miss = {5'b0?010};
      wildcard bins corrupt_with_bpu_miss = {5'b1?010};
      bins clean_during_entry_write = {5'b01000};
      bins corrupt_during_entry_write = {5'b11000};
    }
    head_update_cp: coverpoint read_valid
      iff (!reset && !redirect_flush && refill && !refill_corrupt &&
           occupancy != 0 && head_update) {
      bins blocks_head_read = {0};
    }
    second_refill_changes_selection_cp: coverpoint {observed_line_eviction, observed_affected_line}
      iff (selection_recovers || (previous_selection_wait && !reset && !refill &&
        !redirect_flush && !bpu_flush && correct_metadata && read_ptr == updated_read_ptr &&
        second_visible && dequeue && read_two && dequeue_id[1] == updated_second_owner)) {
      bins single_miss_becomes_hit = {{1'b0, SINGLE_HEAD}};
      bins cross_head_miss_becomes_hit = {{1'b0, CROSS_HEAD}};
      bins cross_tail_miss_becomes_hit = {{1'b0, CROSS_TAIL}};
      bins single_hit_replaced = {{1'b1, SINGLE_HEAD}};
      bins cross_head_hit_replaced = {{1'b1, CROSS_HEAD}};
      bins cross_tail_hit_replaced = {{1'b1, CROSS_TAIL}};
    }
    second_update_cp: coverpoint {read_valid, second_visible, dequeue}
      iff (!reset && !redirect_flush && refill && !refill_corrupt &&
           occupancy > 1 && second_way_match && !head_update) {
      bins blocks_dual_only = {3'b101};
      bins blocks_dual_with_head_waiting = {3'b100};
    }
    corrupt_concurrent_consume_cp: coverpoint {refill_matches_head, corrupt_at_second,
      corrupt_at_later, refill_consumer_width}
      iff (!reset && check_refill && refill_was_corrupt && correct_metadata && correct_movement &&
        refill_consumer_width != 0 && !refill_with_redirect && !refill_with_bpu) {
      wildcard bins matching_head = {5'b1????};
      wildcard bins matching_second = {5'b01???};
      wildcard bins matching_later = {5'b001??};
    }
    corrupt_update_cp: coverpoint {read_valid, second_visible}
      iff (!reset && !redirect_flush && refill && refill_corrupt &&
           occupancy != 0 && head_update) {
      bins head_stays_visible[] = {2'b10, 2'b11};
    }
  endgroup

  icache_waylookup_queue_cg queue = new;
  icache_waylookup_flush_cg flush_events = new;
  icache_waylookup_refill_update_cg refill_update = new;
endmodule
