module frontend_icache_waylookup_funcov #(
  parameter int PTR_WIDTH = 6
) (
  input logic clock, reset,
  input logic redirect_flush, bpu_flush, bpu_s2, bpu_s3, fencei, exception_valid,
  input logic [PTR_WIDTH-1:0] exception_ptr,
  input logic [PTR_WIDTH-1:0] occupancy, read_ptr, write_ptr,
  input logic [6:0] tail_ftq_idx, s3_boundary,
  input logic [58:0] exception_context,
  input logic [(2**(PTR_WIDTH-1))-1:0] entry_mmio,
  input logic [(2**(PTR_WIDTH-1))-1:0][1:0] entry_pbmt,
  input logic write_valid, write_ready, write_two, write_exception,
  input logic read_valid, read_ready, read_two, second_visible,
  input logic refill, refill_corrupt, data_refill_write,
  input logic ftq_valid, ftq_pair, second_ftq_crosses, data_read_ready, main_s1_ready,
  input logic main_data_conflict, main_attribute_block, main_bpu_cancels, write_backend_fault,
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
  logic prior_exception_write;
  logic redirect_normal, redirect_empty;
  logic check_bpu_resolution, bpu_prior_match, bpu_prior_empty, bpu_prior_exception;
  logic bpu_prior_pending, bpu_expected_exception;
  wire exception_pending = exception_valid &&
    PTR_WIDTH'(exception_ptr - read_ptr) < occupancy;
  logic [CAPACITY-1:0] live_mask, active_update;
  logic [CAPACITY-1:0][3:0] expected_way0, expected_way1;
  logic [CAPACITY-1:0][31:0] expected_rvc0, expected_rvc1;
  logic [CAPACITY-1:0] expected_code0, expected_code1;
  logic [CAPACITY-1:0][35:0] expected_tags;
  logic [CAPACITY-1:0] expected_mmio;
  logic [CAPACITY-1:0][1:0] expected_pbmt;
  logic [CAPACITY-1:0][7:0] expected_set0, expected_set1;
  logic check_refill, refill_matched, refill_evicted, refill_was_corrupt;
  logic refill_matches_head;
  logic [1:0] refill_consumer_width;
  logic refill_with_enqueue, refill_with_redirect, refill_with_bpu, refill_bpu_matches;
  logic refill_hits_tail, refill_hits_retained, refill_main_cancelled;
  logic [CAPACITY-1:0] checked_indices;
  logic correct_metadata;
  wire [PTR_WIDTH-2:0] head_index = read_ptr[PTR_WIDTH-2:0];
  wire [PTR_WIDTH-2:0] second_index = head_index + 1'b1;
  wire [PTR_WIDTH-2:0] tail_index = write_ptr[PTR_WIDTH-2:0];
  wire [PTR_WIDTH-2:0] last_live_index = tail_index - 1'b1;
  wire [PTR_WIDTH-2:0] next_tail_index = tail_index + 1'b1;
  logic [CAPACITY-1:0] original_present, opened_dual, paired_second, started_empty, mixed_owner;
  logic [CAPACITY-1:0] first_after_reset, originally_exceptional;
  logic [CAPACITY-1:0] original_backend_fault, original_pair_fault;
  logic [56:0] original_identity [CAPACITY];
  logic [128:0] original_payload [CAPACITY];
  logic [58:0] original_exception [CAPACITY];
  logic fresh_reset, waited_on_ifu, waited_on_ftq;
  logic reset_had_exception, reset_had_unread_exception;
  logic reset_exception_present, reset_exception_unread;
  logic reset_observed;
  logic corrupt_at_second, corrupt_at_later;
  logic saved_refill_corrupt, saved_refill_matches, saved_refill_matches_resident;
  logic [PTR_WIDTH-1:0] prior_write_ptr;
  logic bpu_prior_multiple, bpu_exception_at_tail;
  logic redirect_old_exception_at_head, redirect_old_exception_empty;
  logic [2:0] redirect_old_exception_kind;
  // Use the complete circular FTQ pointer. The DUT drop signal is an observation.
  wire tail_in_range = bpu_s3 && (s3_boundary[6] ^ tail_ftq_idx[6] ^
    (s3_boundary[5:0] <= tail_ftq_idx[5:0]));
  wire queue_context = !reset && !redirect_flush && !bpu_flush && !refill;
  wire [1:0] original_read_matches;
  wire head_consumed = queue_context && dequeued != 0 && original_read_matches[0];
  wire pair_consumed = head_consumed && dequeued == 2 && original_read_matches[1];
  wire [3:0][7:0] paired_sets = {dequeue_payload[1][44:37], dequeue_payload[1][92:85],
    dequeue_payload[0][44:37], dequeue_payload[0][92:85]};
  wire [3:0] paired_hits = {(|dequeue_payload[1][36:33]), (|dequeue_payload[1][81:78]),
    (|dequeue_payload[0][36:33]), (|dequeue_payload[0][81:78])};
  logic [2:0] paired_layout;
  logic [1:0] distinct_line_hits;
  always_comb begin
    paired_layout = 0;
    distinct_line_hits = '0;
    if (paired_sets[0] == paired_sets[2]) begin
      paired_layout = 3'd1 + 3'(dequeue_crosses);
      distinct_line_hits = {dequeue_crosses[0] ? paired_hits[1] :
        dequeue_crosses[1] && paired_hits[3], paired_hits[0]};
    end else if (dequeue_crosses == 2'b01 && paired_sets[1] == paired_sets[2]) begin
      paired_layout = 5;
      distinct_line_hits = paired_hits[1:0];
    end else if (dequeue_crosses == 2'b10 && paired_sets[0] == paired_sets[3]) begin
      paired_layout = 6;
      distinct_line_hits = {paired_hits[0], paired_hits[2]};
    end else if (dequeue_crosses == 0 && paired_sets[0][0] != paired_sets[2][0]) begin
      paired_layout = 7;
      distinct_line_hits = {paired_hits[2], paired_hits[0]};
    end
  end
  logic split_first, split_had_exception;
  logic [PTR_WIDTH-1:0] split_second_ptr;
  logic [1:0] split_reason;
  logic [PTR_WIDTH-1:0] split_wait_ptr;
  wire normal_split = head_consumed && !read_two && second_visible && !exception_valid &&
    original_present[second_index];
  wire [PTR_WIDTH-2:0] live_second = second_index;
  wire pending_clean_write = prefetch_waits_to_write && !write_valid && refill &&
    occupancy <= PTR_WIDTH'(CAPACITY-2) && !exception_valid;
  typedef enum logic [1:0] {NO_AFFECTED_LINE, SINGLE_HEAD, CROSS_HEAD, CROSS_TAIL} affected_line_t;
  affected_line_t affected_line, observed_affected_line;
  logic captured_fault_pair;
  logic [PTR_WIDTH-1:0] fault_pair_entry;
  logic [56:0] excluded_second_identity;
  wire fault_pair_is_queue_head = queue_context && captured_fault_pair &&
    read_valid && occupancy == 1 && exception_pending &&
    exception_ptr == fault_pair_entry && read_ptr == fault_pair_entry &&
    write_ptr == fault_pair_entry + 1'b1 && !write_ready && !second_visible;
  wire certified_fault_without_second_entry = fault_pair_is_queue_head &&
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

  // Follow a dual FDIP request from an empty queue through its single dequeue.
  // The second block was dropped before enqueue, so its MainPipe payload is not used.
  logic fault_pair_opened_empty, fault_pair_head_dequeued;
  wire fault_pair_sample_context = queue_context && !bpu_s2 && !bpu_s3 && !fencei;
  wire [PTR_WIDTH-2:0] fault_pair_index = fault_pair_entry[PTR_WIDTH-2:0];
  wire [58:0] fault_pair_exception = original_exception[fault_pair_index];
  wire [6:0] fault_pair_owner = original_identity[fault_pair_index][56:50];
  wire fault_pair_is_intact = fault_pair_is_queue_head && !enqueue &&
    tail_ftq_idx == fault_pair_owner && exception_context == fault_pair_exception;
  always_ff @(posedge clock) begin
    if (!fault_pair_sample_context) begin
      fault_pair_opened_empty <= 1'b0;
    end else if (enqueue) begin
      fault_pair_opened_empty <= prefetch_pair_has_itlb_fault && write_exception &&
        !write_two && !exception_valid && occupancy == 0 && read_ptr == write_ptr && !dequeue;
    end else if (!fault_pair_is_intact || dequeue || (ftq_valid && !read_ready)) begin
      fault_pair_opened_empty <= 1'b0;
    end
    fault_pair_head_dequeued <= fault_pair_sample_context && fault_pair_opened_empty &&
      fault_pair_is_intact && ftq_valid && head_consumed && !read_two;
  end
  wire fault_pair_queue_drained = fault_pair_sample_context && fault_pair_head_dequeued &&
    read_ptr == fault_pair_entry + 1'b1 && write_ptr == read_ptr &&
    occupancy == 0 && !read_valid && !second_visible && !write_ready && exception_valid &&
    tail_ftq_idx == fault_pair_owner && exception_ptr == fault_pair_entry &&
    exception_context == fault_pair_exception;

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
      split_reason <= '0;
      waited_on_ifu <= 1'b0;
      waited_on_ftq <= 1'b0;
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
        original_backend_fault[tail_index] <= write_backend_fault;
        original_pair_fault[tail_index] <= prefetch_pair_has_itlb_fault;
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
      if (normal_split) begin
        split_wait_ptr <= read_ptr + 1'b1;
        split_reason <= !ftq_pair ? 2'd1 :
          (main_data_conflict && !main_attribute_block) ? 2'd2 :
          (!main_data_conflict && main_attribute_block) ? 2'd3 : 2'd0;
      end else if (dequeue || refill) begin
        split_reason <= '0;
      end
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
          entry_mmio[index] == expected_mmio[index] && entry_pbmt[index] == expected_pbmt[index] &&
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
      check_bpu_resolution <= 1'b0;
      check_refill <= 1'b0;
    end else begin
      prior_enqueue <= enqueued;
      prior_dequeue <= dequeued;
      prior_write_ptr <= write_ptr;
      prior_exception_write <= enqueue && write_exception;
      check_movement <= !redirect_flush && !bpu_flush && (enqueue || dequeue);
      check_redirect <= redirect_flush && (occupancy != 0 || exception_valid);
      redirect_normal <= redirect_flush && occupancy > 1 && !exception_valid;
      redirect_empty <= redirect_flush && occupancy == 0 && !exception_valid;
      check_tail_drop <= !redirect_flush && bpu_flush && occupancy != 0;
      expected_read <= redirect_flush ? 0 : read_ptr + PTR_WIDTH'(dequeued);
      expected_write <= redirect_flush ? 0 : tail_in_range && occupancy != 0
        ? write_ptr - 1'b1 : write_ptr + PTR_WIDTH'(enqueued);
      check_bpu_resolution <= !redirect_flush && bpu_s3 && !bpu_s2 && !enqueue && !dequeue && !refill;
      bpu_prior_match <= tail_in_range;
      bpu_prior_empty <= occupancy == 0;
      bpu_prior_exception <= exception_valid;
      bpu_prior_pending <= exception_pending;
      bpu_prior_multiple <= occupancy > 1;
      bpu_exception_at_tail <= exception_ptr == write_ptr - 1'b1;
      bpu_expected_exception <= !redirect_flush && exception_valid &&
        !(tail_in_range && exception_ptr == write_ptr - 1'b1);

      check_refill <= refill && occupancy != 0;
      refill_matched <= 1'b0;
      refill_evicted <= 1'b0;
      refill_was_corrupt <= refill_corrupt;
      refill_consumer_width <= dequeued;
      corrupt_at_second <= occupancy > 1 && active_update[second_index];
      corrupt_at_later <= |(active_update & ~((CAPACITY'(1) << head_index) |
        (CAPACITY'(1) << second_index)));
      refill_matches_head <= active_update[head_index];
      refill_with_enqueue <= !redirect_flush && write_valid;
      refill_with_redirect <= redirect_flush;
      refill_with_bpu <= !redirect_flush && bpu_s3;
      refill_bpu_matches <= !redirect_flush && tail_in_range;
      refill_hits_tail <= active_update[last_live_index];
      refill_hits_retained <= |(active_update & ~(CAPACITY'(1) << last_live_index));
      refill_main_cancelled <= main_bpu_cancels;
      checked_indices <= live_mask;
      expected_tags <= tags;
      expected_mmio <= entry_mmio;
      expected_pbmt <= entry_pbmt;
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

  wire [2:0] tail_relation = tail_ftq_idx == s3_boundary ? 3'd0 :
    tail_ftq_idx[6] != s3_boundary[6] ? (tail_in_range ? 3'd1 : 3'd4) :
    tail_in_range ? 3'd2 : 3'd3;
  logic [2:0] prior_relation;
  logic [6:0] expected_tail;
  logic [58:0] prior_context;
  logic [PTR_WIDTH-1:0] prior_fault_ptr;
  logic control_ok, prior_redirect;
  wire state_ok = !reset && control_ok && correct_movement && correct_metadata &&
    tail_ftq_idx == expected_tail && exception_valid == bpu_expected_exception &&
    (!exception_valid || (exception_ptr == prior_fault_ptr && exception_context == prior_context)) &&
    (!exception_valid || !write_ready);
  wire [CAPACITY-1:0] updating = active_update & {CAPACITY{refill && !refill_corrupt}};
  wire read_gate_ok = read_valid == (!redirect_flush && occupancy != 0 && !updating[head_index]) &&
    second_visible == (occupancy > 1 && !updating[head_index] && !updating[second_index]);
  wire main_dequeue_matches = occupancy != 0 &&
    dequeue_id[0] == original_identity[head_index];
  wire redirect_refill_edge = !reset && redirect_flush && refill && !bpu_s2 && !bpu_s3 &&
    !fencei && !enqueue && !dequeue && !read_valid;
  wire refill_matches_entry = |active_update;
  wire redirect_queue_cleared = state_ok && redirect_normal_drained;
  always_ff @(posedge clock) begin
    prior_relation <= tail_relation;
    prior_fault_ptr <= exception_ptr;
    prior_context <= exception_context;
    prior_redirect <= redirect_flush;
    expected_tail <= redirect_flush ? '0 : enqueue ? enqueue_id[write_two][56:50] : tail_ftq_idx;
    control_ok <= !reset && bpu_flush == tail_in_range && read_gate_ok &&
      (!(redirect_flush || tail_in_range || refill) || !enqueue) &&
      (!redirect_flush || !dequeue) && !(bpu_s2 && bpu_s3);
  end

  // Track blocked writers through the first eligible handshake and verify both
  // physical slots after the edge. Ignore the invalid half of single writes.
  logic waiting_write, checking_write, capacity_case, refill_case, was_full, was_dual;
  logic [1:0][56:0] held_ids;
  logic [1:0][128:0] held_payload;
  logic [PTR_WIDTH-1:0] held_ptr;
  logic [58:0] held_fault;
  logic held_exception;
  wire room = occupancy <= PTR_WIDTH'(CAPACITY-2);
  function automatic logic [128:0] refill_payload(input logic [128:0] payload);
    logic [128:0] result;
    result = payload;
    if (refill && !refill_corrupt) begin
      for (int line = 0; line < 2; line++) begin
        automatic int base = (1-line)*45;
        if (refill_set == payload[base+37 +: 8]) begin
          if (refill_tag == payload[128:93])
            result[base +: 37] = {refill_way,refill_rvc,^{refill_tag,refill_rvc}};
          else if (refill_way == payload[base+33 +: 4])
            result[base+33 +: 4] = '0;
        end
      end
    end
    return result;
  endfunction
  function automatic logic refill_matches_write(input logic [128:0] payload);
    return (refill_set == payload[92:85] &&
      (refill_tag == payload[128:93] || refill_way == payload[81:78])) ||
      (refill_set == payload[44:37] &&
      (refill_tag == payload[128:93] || refill_way == payload[36:33]));
  endfunction
  wire same_write = held_ids[0] == enqueue_id[0] && refill_payload(held_payload[0]) == enqueue_payload[0] &&
    was_dual == write_two && (!was_dual || (held_ids[1] == enqueue_id[1] &&
    refill_payload(held_payload[1]) == enqueue_payload[1])) &&
    held_exception == write_exception && (!held_exception || held_fault == write_fault);
  function automatic logic [128:0] stored(input logic [PTR_WIDTH-2:0] i);
    return {tags[i], entry_mmio[i], entry_pbmt[i], entry_set0[i], entry_way0[i], entry_rvc0[i],
      entry_code0[i], entry_set1[i], entry_way1[i], entry_rvc1[i], entry_code1[i]};
  endfunction
  wire [PTR_WIDTH-2:0] slot = held_ptr[PTR_WIDTH-2:0];
  wire committed = !reset && checking_write && correct_movement && correct_metadata &&
    stored(slot) == held_payload[0] && (!was_dual || stored(slot+1'b1) == held_payload[1]) &&
    (!held_exception || (exception_valid && exception_ptr == held_ptr &&
      exception_context == held_fault)) &&
    !(enqueue && enqueue_id[0] == held_ids[0]);
  logic fault_wait, fault_recover, was_pending, redirect_recover, old_pending;
  logic [56:0] blocked_id;
  wire recovery_read = !reset && !redirect_flush && head_consumed &&
    (!read_two || pair_consumed) && read_fault[0] == 0;
  always_ff @(posedge clock) begin
    if (reset) begin
      waiting_write <= 0;
      checking_write <= 0;
      fault_wait <= 0;
      fault_recover <= 0;
      redirect_recover <= 0;
    end else begin
      checking_write <= 0;
      if (redirect_flush || bpu_flush || fencei) begin
        waiting_write <= 0;
      end else if (!waiting_write) begin
        if ((pending_clean_write && !enqueue) ||
            (write_valid && !write_ready && !exception_valid &&
             (occupancy == PTR_WIDTH'(CAPACITY-1) ||
              (occupancy == PTR_WIDTH'(CAPACITY) && dequeued == 2 && write_two)))) begin
          waiting_write <= 1;
          was_full <= occupancy == PTR_WIDTH'(CAPACITY);
          capacity_case <= !refill;
          refill_case <= refill;
          saved_refill_corrupt <= refill_corrupt;
          saved_refill_matches <= refill_matches_write(enqueue_payload[0]) ||
            (write_two && refill_matches_write(enqueue_payload[1]));
          saved_refill_matches_resident <= |active_update;
          was_dual <= write_two;
          held_ids <= enqueue_id;
          held_payload <= enqueue_payload;
          held_fault <= write_fault;
          held_exception <= write_exception;
          held_ptr <= write_ptr;
        end
      end else if (!correct_movement || !correct_metadata || !same_write || write_ptr != held_ptr ||
          write_ready != (room && !exception_valid) || (refill && (write_valid || !refill_case)) ||
          (!refill && !write_valid)) begin
        waiting_write <= 0;
      end else if (refill) begin
        held_payload[0] <= refill_payload(held_payload[0]);
        held_payload[1] <= refill_payload(held_payload[1]);
      end else if (room && !exception_valid) begin
        waiting_write <= 0;
        checking_write <= enqueue;
      end
      if (redirect_flush) begin
        redirect_recover <= !enqueue && !dequeue && !read_valid && exception_valid &&
          !refill && !bpu_s2 && !bpu_s3 && !fencei && !write_ready;
        old_pending <= exception_pending;
        redirect_old_exception_at_head <= exception_ptr == read_ptr;
        redirect_old_exception_empty <= occupancy == 0;
        redirect_old_exception_kind <= exception_context[58:56];
        fault_recover <= fault_wait && !enqueue && !dequeue && exception_valid && !write_ready &&
          prior_context == exception_context && prior_fault_ptr == exception_ptr;
        fault_wait <= 0;
      end else if (bpu_flush || fencei) begin
        fault_wait <= 0;
        fault_recover <= 0;
        redirect_recover <= 0;
      end else begin
        if (prior_redirect && !redirect_normal_drained || dequeue) redirect_recover <= 0;
        if (!fault_wait && exception_valid && room && write_valid && !write_ready) begin
          fault_wait <= 1;
          was_pending <= exception_pending;
          blocked_id <= enqueue_id[0];
        end else if (fault_wait && (!state_ok || !write_valid || write_ready ||
                     blocked_id != enqueue_id[0])) fault_wait <= 0;
        if (enqueue || (prior_redirect && !redirect_normal_drained)) fault_recover <= 0;
      end
    end
  end

  // A refill witness follows an absolute queue position through dequeue.
  logic bpu_empty_pending, bpu_empty_pass, bpu_empty_matched;
  always_ff @(posedge clock) begin
    if (reset || redirect_flush || fencei) begin
      bpu_empty_pending <= 0;
      bpu_empty_pass <= 0;
    end else begin
      bpu_empty_pending <= bpu_s3 && !bpu_s2 && occupancy == 0 &&
        !exception_valid && !enqueue && !dequeue && !refill;
      if (bpu_empty_pending) begin
        bpu_empty_pass <= state_ok && occupancy == 0 && !exception_valid && !read_valid;
        bpu_empty_matched <= bpu_prior_match;
      end else if (bpu_s3 || dequeue || refill) bpu_empty_pass <= 0;
    end
  end

  logic [CAPACITY-1:0] tracked;
  logic [CAPACITY-1:0][1:0] tracked_read_stall;
  logic [CAPACITY-1:0][2:0] position_kind;
  logic [CAPACITY-1:0] updated_first, updated_multiple, updated_tail;
  logic [CAPACITY-1:0] tracked_head_block;
  logic [CAPACITY-1:0][56:0] tracked_id;
  logic [CAPACITY-1:0][PTR_WIDTH-1:0] tracked_ptr;
  logic [CAPACITY-1:0][128:0] updated_payload;
  typedef enum logic [2:0] {CLEAN_OTHER_SET, CLEAN_WRONG_TAG_WAY, CORRUPT_OTHER_SET,
    CORRUPT_WRONG_TAG_WAY, CORRUPT_MATCH_COLD, CORRUPT_MATCH_HOT, CORRUPT_MATCH_WAY} retention_kind_t;
  retention_kind_t retention_kind [CAPACITY];
  logic [CAPACITY-1:0] retained;
  logic [CAPACITY-1:0][1:0] retention_position;
  logic [CAPACITY-1:0][PTR_WIDTH-1:0] retention_pointer;
  wire [1:0] consumed_update;
  wire [1:0][1:0] consumed_read_stall;
  wire [1:0] consumed_retained;
  wire [CAPACITY-1:0] updates_after_second = updating &
    ~((CAPACITY'(1) << head_index) | (CAPACITY'(1) << second_index));
  wire refill_stalls_pair = data_refill_write && occupancy > 1 && read_valid &&
    !data_read_ready && !dequeue && !exception_valid && !bpu_s2 && !bpu_s3 && !fencei;
  // The clean refill itself can own the single-port DataArray. Check that
  // FTQ and MainPipe could otherwise consume this exact head.
  wire head_blocked_on_update = ftq_valid && main_dequeue_matches && main_s1_ready &&
    (data_read_ready || data_refill_write) && !read_valid && !dequeue &&
    !bpu_s2 && !bpu_s3 && !fencei;
  wire [1:0] read_stall_position = !refill_stalls_pair ? 2'd0 :
    !second_visible && updating == (CAPACITY'(1) << second_index) ? 2'd1 :
    second_visible && updating != 0 && updating == updates_after_second ? 2'd2 : 2'd0;
  for (genvar b = 0; b < 2; b++) begin : g_delivery
    wire [PTR_WIDTH-2:0] idx = head_index + (PTR_WIDTH-1)'(b);
    assign consumed_update[b] = !reset && dequeue && (b == 0 || read_two) &&
      tracked[idx] && read_ptr + PTR_WIDTH'(b) == tracked_ptr[idx] &&
      dequeue_id[b] == tracked_id[idx] && dequeue_payload[b][128:45] == updated_payload[idx][128:45] &&
      (!dequeue_crosses[b] || dequeue_payload[b][44:0] == updated_payload[idx][44:0]) &&
      !redirect_flush && !bpu_flush && !updating[idx] && correct_metadata;
    assign consumed_read_stall[b] = consumed_update[b] && correct_movement && !fencei ?
      tracked_read_stall[idx] : 2'd0;
    assign consumed_retained[b] = head_consumed && (b == 0 || pair_consumed) &&
      retained[idx] && read_ptr + PTR_WIDTH'(b) == retention_pointer[idx] &&
      !exception_valid && correct_metadata && correct_movement;
  end
  always_ff @(posedge clock) begin
    for (int i = 0; i < CAPACITY; i++) begin
      if (reset || redirect_flush || bpu_flush || !live_mask[i] ||
          (dequeue && (i == int'(head_index) || (read_two && i == int'(second_index))))) begin
        tracked[i] <= 0;
        tracked_head_block[i] <= 0;
      end else if (updating[i]) begin
        automatic logic first = entry_set0[i] == refill_set;
        automatic logic [3:0] ways = first ? entry_way0[i] : entry_way1[i];
        automatic logic match_tag = tags[i] == refill_tag;
        automatic logic [128:0] payload = stored((PTR_WIDTH-1)'(i));
        automatic logic head_changes;
        if (first) begin
          payload[81:78] = match_tag ? refill_way : '0;
          if (match_tag) payload[77:46] = refill_rvc;
          if (match_tag) payload[45] = ^{refill_tag,refill_rvc};
        end else begin
          payload[36:33] = match_tag ? refill_way : '0;
          if (match_tag) payload[32:0] = {refill_rvc, ^{refill_tag,refill_rvc}};
        end
        head_changes = i == int'(head_index) && head_blocked_on_update &&
          payload != stored((PTR_WIDTH-1)'(i));
        tracked[i] <= read_gate_ok && $onehot(refill_way) &&
          (head_changes || (original_present[i] &&
            (read_stall_position != 0 || (match_tag ? ways == 0 : ways == refill_way))));
        tracked_read_stall[i] <= read_stall_position;
        tracked_head_block[i] <= head_changes;
        tracked_id[i] <= original_identity[i];
        tracked_ptr[i] <= read_ptr + PTR_WIDTH'((i-int'(head_index)+CAPACITY)%CAPACITY);
        updated_payload[i] <= payload;
        position_kind[i] <= {!match_tag, i == int'(head_index) ? 2'd0 :
          i == int'(second_index) ? 2'd1 : 2'd2};
        updated_first[i] <= first;
        updated_multiple[i] <= !$onehot(active_update);
        updated_tail[i] <= i == int'(last_live_index) && occupancy > 2;
      end else if (!correct_metadata || !correct_movement) tracked[i] <= 0;
      if (fencei || (!updating[i] && read_ptr != tracked_ptr[i]))
        tracked_head_block[i] <= 0;
      if (fencei) tracked_read_stall[i] <= '0;
    end
  end

  // Keep the fault witness through ordered consumption of older normal entries.
  // The exception pointer and the payload include the full queue generation.
  logic checking_fault_isolation, fault_consumed;
  logic [PTR_WIDTH-1:0] isolated_fault_ptr, next_fault_read, fault_write_ptr;
  logic [58:0] isolated_fault_context;
  logic [1:0] isolated_fault_source, isolated_fault_position;
  wire fault_isolation_context = queue_context && !bpu_s2 && !bpu_s3 && !fencei;
  wire fault_intact = checking_fault_isolation && exception_pending && !write_ready &&
    exception_ptr == isolated_fault_ptr && exception_context == isolated_fault_context &&
    write_ptr == fault_write_ptr && read_ptr == next_fault_read;
  wire consumes_isolated_fault = fault_isolation_context && fault_intact && !enqueue &&
    head_consumed && !read_two && read_ptr == isolated_fault_ptr &&
    (!second_visible || read_fault[1][58:56] == 0);
  always_ff @(posedge clock) begin
    fault_consumed <= consumes_isolated_fault;
    if (!fault_isolation_context) begin
      checking_fault_isolation <= 1'b0;
    end else if (enqueue) begin
      checking_fault_isolation <= write_exception && !exception_valid && !write_two &&
        (!dequeue || (head_consumed && (dequeued == 1 || pair_consumed)));
      isolated_fault_ptr <= write_ptr;
      fault_write_ptr <= write_ptr + 1'b1;
      next_fault_read <= read_ptr + PTR_WIDTH'(dequeued);
      isolated_fault_context <= write_fault;
      isolated_fault_source <= write_backend_fault ? 2'd1 : prefetch_pair_has_itlb_fault ? 2'd2 : 2'd0;
      isolated_fault_position <= occupancy == PTR_WIDTH'(dequeued) ? 2'd0 :
        occupancy == PTR_WIDTH'(dequeued) + 1'b1 ? 2'd1 : 2'd2;
    end else if (!fault_intact || consumes_isolated_fault) begin
      checking_fault_isolation <= 1'b0;
    end else if (dequeue) begin
      checking_fault_isolation <= head_consumed &&
        (!read_two || (pair_consumed && read_ptr + 1'b1 != isolated_fault_ptr));
      next_fault_read <= read_ptr + PTR_WIDTH'(dequeued);
    end
  end

  always_ff @(posedge clock) begin
    for (int i = 0; i < CAPACITY; i++) begin
      if (reset || redirect_flush || bpu_flush || fencei || exception_valid ||
          !live_mask[i] || (dequeue && (i == int'(head_index) ||
          (read_two && i == int'(second_index))))) begin
        retained[i] <= 1'b0;
      end else if (refill) begin
        automatic logic set0 = refill_set == entry_set0[i];
        automatic logic set1 = refill_set == entry_set1[i];
        automatic logic same_set = set0 || set1;
        automatic logic same_tag = refill_tag == tags[i];
        automatic logic hit = (set0 && entry_way0[i] != 0) || (set1 && entry_way1[i] != 0);
        retained[i] <= original_present[i] && read_gate_ok &&
          (refill_corrupt || !active_update[i]);
        retention_pointer[i] <= read_ptr + PTR_WIDTH'((i - int'(head_index) + CAPACITY) % CAPACITY);
        retention_position[i] <= i == int'(head_index) ? 2'd0 :
          i == int'(second_index) ? 2'd1 : 2'd2;
        if (refill_corrupt)
          retention_kind[i] <= !same_set ? CORRUPT_OTHER_SET :
            same_tag ? (hit ? CORRUPT_MATCH_HOT : CORRUPT_MATCH_COLD) :
            active_update[i] ? CORRUPT_MATCH_WAY : CORRUPT_WRONG_TAG_WAY;
        else
          retention_kind[i] <= same_set ? CLEAN_WRONG_TAG_WAY : CLEAN_OTHER_SET;
      end else if (!correct_metadata || !correct_movement) begin
        retained[i] <= 1'b0;
      end
    end
  end

  covergroup icache_waylookup_refill_retention_cg
    with function sample(retention_kind_t kind, logic [1:0] position);
    option.per_instance = 1;
    intact_record_cp: coverpoint {kind,position} {
      bins clean_other_set[] = {[0:2]};
      bins clean_wrong_tag_and_way[] = {[4:6]};
      bins corrupt_other_set[] = {[8:10]};
      bins corrupt_wrong_tag_and_way[] = {[12:14]};
      bins corrupt_matching_miss[] = {[16:18]};
      bins corrupt_matching_hit[] = {[20:22]};
      bins corrupt_matching_victim_way[] = {[24:26]};
    }
  endgroup
  icache_waylookup_refill_retention_cg refill_retention = new;
  always @(posedge clock) begin
    if (consumed_retained[0])
      refill_retention.sample(retention_kind[head_index], retention_position[head_index]);
    if (consumed_retained[1])
      refill_retention.sample(retention_kind[second_index], retention_position[second_index]);
  end

  logic [1:0] read_wraps, write_wraps;
  wire checked_read_wrap = head_consumed && (&head_index) && (!read_two || pair_consumed);
  wire checked_write_wrap = queue_context && check_movement && correct_movement &&
    prior_enqueue != 0 && (&prior_write_ptr[PTR_WIDTH-2:0]);
  always_ff @(posedge clock) begin
    if (reset || redirect_flush || bpu_flush || fencei || refill || exception_valid ||
        !correct_movement) begin
      read_wraps <= '0;
      write_wraps <= '0;
    end else begin
      if (checked_read_wrap && read_wraps != 3) read_wraps <= read_wraps + 1'b1;
      if (checked_write_wrap && write_wraps != 3) write_wraps <= write_wraps + 1'b1;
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
    }
    shared_itlb_fault_drops_second_cp: coverpoint {fault_pair_exception[58:56], fault_pair_exception[0]}
      iff (fault_pair_queue_drained) {
      wildcard bins pf = {4'b001?};
      bins target_gpf = {4'b0100};
      bins walk_gpf = {4'b0101};
      wildcard bins af = {4'b011?};
    }
    single_record_contents_cp: coverpoint {
      dequeue_crosses[0], dequeue_payload[0][92], dequeue_payload[0][91:90],
      dequeue_crosses[0] && paired_hits[1], paired_hits[0]}
      iff (head_consumed && !read_two && !opened_dual[head_index] &&
        started_empty[head_index] && occupancy == 1 && !exception_valid) {
      bins single_line[] = {6'd0, 6'd1, 6'd4, 6'd5, 6'd8, 6'd9,
        6'd16, 6'd17, 6'd20, 6'd21, 6'd24, 6'd25};
      bins cross_line[] = {[6'd32:6'd43], [6'd48:6'd59]};
    }
    paired_record_contents_cp: coverpoint {paired_layout, distinct_line_hits}
      iff (pair_consumed && occupancy == 2 && !exception_valid && started_empty[head_index] &&
        opened_dual[head_index] && paired_second[second_index] &&
        dequeue_id[0][49:11] == dequeue_id[1][49:11] &&
        dequeue_payload[0][128:93] == dequeue_payload[1][128:93]) {
      bins same_line_single[] = {[4:5]};
      bins same_line_cross_single[] = {[8:11]};
      bins same_line_single_cross[] = {[12:15]};
      bins same_line_both_cross[] = {[16:19]};
      bins first_tail_shared[] = {[20:23]};
      bins second_tail_shared[] = {[24:27]};
      bins interleave[] = {[28:31]};
    }
    consumed_fault_position_cp: coverpoint {isolated_fault_source, isolated_fault_position}
      iff (!reset && fault_consumed && exception_valid && !write_ready &&
        exception_ptr == isolated_fault_ptr && exception_context == isolated_fault_context &&
        read_ptr == isolated_fault_ptr + 1'b1 && write_ptr == fault_write_ptr && occupancy == 0) {
      bins single_itlb[] = {[0:2]};
      bins backend[] = {[4:6]};
      bins shared_itlb[] = {[8:10]};
    }
    split_original_pair_cp: coverpoint split_had_exception iff (
      head_consumed && split_first && read_ptr == split_second_ptr && !read_two &&
      !originally_exceptional[head_index]) {
      bins normal_second_preserved = {0};
      bins exception_not_copied_to_second = {1};
    }
    split_reason_cp: coverpoint split_reason
      iff (head_consumed && split_reason != 0 && read_ptr == split_wait_ptr &&
        (!read_two || pair_consumed) && correct_movement && !exception_valid) {
      bins only_first_ftq_request = {1};
      bins data_bank_conflict = {2};
      bins uncacheable_attribute = {3};
    }
    single_fault_source_cp: coverpoint {original_backend_fault[head_index],
      read_fault[0][58:56], read_fault[0][0]}
      iff (head_consumed && !read_two && !opened_dual[head_index] &&
        !original_pair_fault[head_index] &&
        originally_exceptional[head_index] && started_empty[head_index] &&
        exception_pending && exception_ptr == read_ptr && !write_ready) {
      wildcard bins itlb_pf = {5'b0001?};
      bins itlb_target_gpf = {5'b00100};
      bins itlb_walk_gpf = {5'b00101};
      wildcard bins itlb_af = {5'b0011?};
      wildcard bins backend_pf = {5'b1001?};
      wildcard bins backend_gpf = {5'b1010?};
      wildcard bins backend_af = {5'b1011?};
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
    refill_blocked_write_recovery_cp: coverpoint {saved_refill_corrupt, was_dual}
      iff (committed && refill_case) {
      bins clean_single = {2'b00};
      bins clean_dual = {2'b01};
      bins corrupt_single = {2'b10};
      bins corrupt_dual = {2'b11};
    }
    refill_write_relation_cp: coverpoint {saved_refill_corrupt, saved_refill_matches, was_dual}
      iff (committed && refill_case && !held_exception) {
      bins clean_unrelated_single = {3'b000};
      bins clean_unrelated_dual = {3'b001};
      bins clean_matching_single = {3'b010};
      bins clean_matching_dual = {3'b011};
      wildcard bins corrupt_single = {3'b1?0};
      wildcard bins corrupt_dual = {3'b1?1};
    }
    refill_resident_relation_cp: coverpoint {saved_refill_corrupt, saved_refill_matches_resident}
      iff (committed && refill_case && !held_exception) {
      bins clean_unrelated = {2'b00};
      bins clean_matches_resident = {2'b01};
      bins corrupt_unrelated = {2'b10};
      bins corrupt_matches_resident = {2'b11};
    }
    exception_blocks_write_cp: coverpoint was_pending
      iff (fault_recover && enqueue && enqueue_id[0] != blocked_id && !exception_valid && !reset) {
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
    wrap_write_cp: coverpoint prior_enqueue
      iff (checked_write_wrap) {
      bins single = {1};
      bins dual = {2};
    }
    reused_slots_read_wrap_cp: coverpoint read_two
      iff (checked_read_wrap && correct_movement && read_wraps >= 1 && write_wraps >= 2) {
      bins single = {0};
      bins dual = {1};
    }
    capacity_scenario_cp: coverpoint {was_full, was_full, was_dual ? 2'd2 : 2'd1}
      iff (committed && capacity_case) {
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
    capacity_recovery_cp: coverpoint (was_dual ? 2'd2 : 2'd1)
      iff (committed && capacity_case) {
      bins single = {1};
      bins dual = {2};
    }
  endgroup

  covergroup icache_waylookup_flush_cg @(posedge clock);
    option.per_instance = 1;
    redirect_scenario_cp: coverpoint {redirect_normal, redirect_recover && old_pending,
      redirect_recover && !old_pending, redirect_empty}
      iff (recovery_read && redirect_recover || !reset && redirect_normal_drained &&
        (redirect_normal || redirect_empty)) {
      bins normal_entries = {4'b1000};
      bins unread_exception = {4'b0100};
      bins consumed_exception = {4'b0010};
      bins already_empty = {4'b0001};
    }
    redirect_unread_fault_cp: coverpoint {redirect_old_exception_at_head, redirect_old_exception_kind}
      iff (recovery_read && redirect_recover && old_pending) {
      bins queued_behind_normal[] = {[1:3]};
      bins queue_head[] = {[9:11]};
    }
    redirect_consumed_empty_fault_cp: coverpoint redirect_old_exception_empty
      iff (recovery_read && redirect_recover && !old_pending) {
      bins empty = {1};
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
    flush_boundary_cp: coverpoint prior_relation iff (state_ok && check_bpu_resolution) {
      bins equal_ptr = {0};
      bins wrap_in_range = {1};
      bins wrap_outside = {4};
      bins younger = {2};
      bins older = {3};
    }
    bpu_resolution_cp: coverpoint {bpu_prior_match, bpu_prior_empty, bpu_prior_exception,
      bpu_prior_pending, exception_valid}
      iff (state_ok && check_bpu_resolution &&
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
    bpu_normal_occupancy_cp: coverpoint {bpu_prior_multiple, prior_relation}
      iff (state_ok && check_bpu_resolution && !bpu_prior_empty && !bpu_prior_exception) {
      bins single_entry[] = {[0:4]};
      bins multiple_entries[] = {[8:12]};
    }
    bpu_exception_tail_cp: coverpoint {bpu_prior_pending, prior_relation}
      iff (state_ok && check_bpu_resolution && bpu_prior_exception && bpu_exception_at_tail &&
        (bpu_prior_empty != bpu_prior_pending)) {
      bins consumed_tail[] = {[0:4]};
      bins unread_tail[] = {[8:12]};
    }
    redirect_clear_cp: coverpoint occupancy iff (!reset && check_redirect && !exception_valid) {
      bins empty = {0};
    }
    bpu_tail_drop_cp: coverpoint prior_dequeue iff (!reset && check_tail_drop && correct_movement) {
      bins no_dequeue = {0};
      bins one_dequeued = {1};
      bins two_dequeued = {2};
    }
    empty_s3_recovery_cp: coverpoint bpu_empty_matched iff (bpu_empty_pass &&
      head_consumed && (!read_two || pair_consumed) && !exception_valid) {
      bins matching = {1};
      bins outside = {0};
    }
    bpu_empty_cp: coverpoint occupancy iff (!reset && bpu_flush && !redirect_flush) {
      bins empty_queue = {0};
    }
  endgroup

  covergroup icache_waylookup_refill_update_cg @(posedge clock);
    option.per_instance = 1;
    delivery_position_cp: coverpoint (consumed_update[0] ? position_kind[head_index] :
        position_kind[second_index]) iff (|consumed_update) {
      bins filled_head = {0};
      bins filled_second = {1};
      bins filled_later = {2};
      bins evicted_head = {4};
      bins evicted_second = {5};
      bins evicted_later = {6};
    }
    later_delivery_position_cp: coverpoint {
      position_kind[consumed_update[0] ? head_index : second_index][2],
      updated_tail[consumed_update[0] ? head_index : second_index]}
      iff ((|consumed_update) &&
        position_kind[consumed_update[0] ? head_index : second_index][1:0] == 2'd2) {
      bins fill_before_tail = {2'b00};
      bins fill_at_tail = {2'b01};
      bins replace_before_tail = {2'b10};
      bins replace_at_tail = {2'b11};
    }
    metadata_after_response_cp: coverpoint (|consumed_update ?
      (position_kind[consumed_update[0] ? head_index : second_index][2] ? 4'b0010 : 4'b0100) :
      {refill_was_corrupt,refill_matched,refill_evicted,refill_matches_head})
      iff ((|consumed_update) || (!reset && check_refill && correct_metadata &&
        (refill_was_corrupt || !(refill_matched || refill_evicted)))) {
      wildcard bins matched_tag = {4'b01??};
      wildcard bins replaced_way = {4'b001?};
      bins unrelated_clean_return = {4'b0000};
      bins corrupt_matching_head = {4'b1001};
      bins corrupt_unrelated_to_head = {4'b1000};
    }
    fill_scope_cp: coverpoint {
      position_kind[consumed_update[0] ? head_index : second_index][1:0],
      updated_first[consumed_update[0] ? head_index : second_index],
      updated_multiple[consumed_update[0] ? head_index : second_index]}
      iff ((|consumed_update) &&
        !position_kind[consumed_update[0] ? head_index : second_index][2]) {
      bins queue_head[] = {[0:3]};
      bins second_candidate[] = {[4:7]};
      bins later_entry[] = {[8:11]};
    }
    replacement_scope_cp: coverpoint {
      position_kind[consumed_update[0] ? head_index : second_index][1:0],
      updated_first[consumed_update[0] ? head_index : second_index],
      updated_multiple[consumed_update[0] ? head_index : second_index]}
      iff ((|consumed_update) &&
        position_kind[consumed_update[0] ? head_index : second_index][2]) {
      bins queue_head[] = {[0:3]};
      bins second_candidate[] = {[4:7]};
      bins later_entry[] = {[8:11]};
    }
    stalled_update_delivery_cp: coverpoint (consumed_read_stall[0] |
      consumed_read_stall[1]) iff (|consumed_read_stall) {
      // Two entries can close witnesses from different refills on one dequeue.
      wildcard bins second_only = {2'b?1};
      wildcard bins after_second = {2'b1?};
    }
    concurrent_response_cp: coverpoint {refill_was_corrupt, refill_with_enqueue,
      refill_with_redirect, refill_with_bpu, refill_bpu_matches}
      iff (state_ok && check_refill && refill_with_bpu) {
      wildcard bins clean_with_bpu_match = {5'b0?011};
      wildcard bins corrupt_with_bpu_match = {5'b1?011};
      wildcard bins clean_with_bpu_miss = {5'b0?010};
      wildcard bins corrupt_with_bpu_miss = {5'b1?010};
      bins clean_during_entry_write = {5'b01000};
      bins corrupt_during_entry_write = {5'b11000};
    }
    refill_matches_cancelled_tail_cp: coverpoint {refill_was_corrupt,
      refill_hits_tail, refill_hits_retained}
      iff (state_ok && check_refill && refill_with_bpu && refill_bpu_matches) {
      bins clean_tail = {3'b010};
      bins clean_retained = {3'b001};
      bins corrupt_tail = {3'b110};
      bins corrupt_retained = {3'b101};
    }
    refill_without_tail_cancel_cp: coverpoint {refill_was_corrupt, refill_main_cancelled}
      iff (state_ok && check_refill && refill_with_bpu && !refill_bpu_matches) {
      bins clean_main_not_cancelled = {2'b00};
      bins clean_main_cancelled = {2'b01};
      bins corrupt_main_not_cancelled = {2'b10};
      bins corrupt_main_cancelled = {2'b11};
    }
    head_update_cp: coverpoint !consumed_update[0]
      iff (consumed_update[0] && tracked_head_block[head_index] && correct_movement &&
        !fencei && position_kind[head_index][1:0] == 0) {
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
    corrupt_later_consume_width_cp: coverpoint {corrupt_at_second, refill_consumer_width}
      iff (!reset && check_refill && refill_was_corrupt && correct_metadata && correct_movement &&
        !refill_matches_head && (corrupt_at_second || corrupt_at_later) &&
        !refill_with_redirect && !refill_with_bpu) {
      bins second_single = {3'b101};
      bins second_dual = {3'b110};
      bins later_single = {3'b001};
      bins later_dual = {3'b010};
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

// Both FTQ and PrefetchPipe suppress their valid outputs during Redirect.
// Observe their candidates before those gates and check the post-edge queue.
module frontend_icache_waylookup_redirect_funcov #(
  parameter int FTQ_INDEX_WIDTH = 6
) (
  input logic clock, reset,
  input logic [FTQ_INDEX_WIDTH:0] bpu_ptr, fetch_ptr, commit_ptr,
  input logic redirect_refill_edge, refill_corrupt, refill_matches_entry,
  input logic main_dequeue_matches, prefetch_enqueue_candidate, redirect_queue_cleared
);
  localparam logic [FTQ_INDEX_WIDTH:0] FTQ_LIMIT = (1 << FTQ_INDEX_WIDTH) - 1;
  wire ftq_has_prediction = bpu_ptr[FTQ_INDEX_WIDTH] ^ fetch_ptr[FTQ_INDEX_WIDTH] ^
    (bpu_ptr[FTQ_INDEX_WIDTH-1:0] > fetch_ptr[FTQ_INDEX_WIDTH-1:0]);
  wire [FTQ_INDEX_WIDTH:0] fetch_distance = fetch_ptr - commit_ptr;
  wire main_candidate = ftq_has_prediction && fetch_distance < FTQ_LIMIT && main_dequeue_matches;
  logic [1:0] redirect_refill_case;
  always_ff @(posedge clock) begin
    redirect_refill_case <= '0;
    if (!reset && redirect_refill_edge) begin
      if (!refill_corrupt && refill_matches_entry && prefetch_enqueue_candidate && main_candidate)
        redirect_refill_case <= 2'd1;
      if (refill_corrupt && (prefetch_enqueue_candidate || main_candidate))
        redirect_refill_case <= 2'd2;
    end
  end
  covergroup icache_waylookup_redirect_refill_cg @(posedge clock);
    option.per_instance = 1;
    redirect_refill_candidates_cp: coverpoint redirect_refill_case
      iff (!reset && redirect_queue_cleared) {
      bins clean_matched_read_and_write = {1};
      bins corrupt_pending_read_or_write = {2};
    }
  endgroup
  icache_waylookup_redirect_refill_cg redirect_refill = new;
endmodule
