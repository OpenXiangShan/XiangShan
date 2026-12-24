module frontend_icache_waylookup_funcov #(
  parameter int PTR_WIDTH = 6
) (
  input logic clock, reset,
  input logic redirect_flush, bpu_flush, exception_valid,
  input logic [PTR_WIDTH-1:0] occupancy, read_ptr, write_ptr,
  input logic write_valid, write_ready, write_two, write_exception,
  input logic read_valid, read_ready, read_two, second_visible,
  input logic refill, refill_corrupt,
  input logic [35:0] refill_tag,
  input logic [7:0] refill_set,
  input logic [3:0] refill_way,
  input logic [35:0] head_tag,
  input logic [3:0][7:0] entry_set,
  input logic [3:0][3:0] entry_way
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
  wire correct_movement = read_ptr == expected_read && write_ptr == expected_write;

  always_ff @(posedge clock) begin
    if (reset) begin
      check_movement <= 1'b0;
      check_redirect <= 1'b0;
      check_tail_drop <= 1'b0;
      capacity_stall <= 1'b0;
    end else begin
      prior_enqueue <= enqueued;
      prior_dequeue <= dequeued;
      prior_exception_write <= enqueue && write_exception;
      check_movement <= !redirect_flush && !bpu_flush && (enqueue || dequeue);
      check_redirect <= redirect_flush && (occupancy != 0 || exception_valid);
      check_tail_drop <= !redirect_flush && bpu_flush && occupancy != 0;
      expected_read <= read_ptr + PTR_WIDTH'(dequeued);
      expected_write <= bpu_flush
        ? write_ptr - 1'b1 : write_ptr + PTR_WIDTH'(enqueued);
      if (redirect_flush || bpu_flush || enqueue || !write_valid) begin
        capacity_stall <= 1'b0;
      end else if (!write_ready && !exception_valid &&
                   (occupancy == PTR_WIDTH'(CAPACITY) || occupancy == PTR_WIDTH'(CAPACITY - 1))) begin
        capacity_stall <= 1'b1;
        prior_stall_width <= write_two ? 2'd2 : 2'd1;
      end
    end
  end

  covergroup icache_waylookup_queue_cg @(posedge clock);
    option.per_instance = 1;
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
    head_update_cp: coverpoint read_valid
      iff (!reset && !redirect_flush && refill && !refill_corrupt &&
           occupancy != 0 && head_update) {
      bins blocks_head_read = {0};
    }
    second_update_cp: coverpoint {read_valid, second_visible, dequeue}
      iff (!reset && !redirect_flush && refill && !refill_corrupt &&
           occupancy > 1 && second_way_match && !head_update) {
      bins blocks_dual_only = {3'b101};
      bins blocks_dual_with_head_waiting = {3'b100};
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
