// Offline elaboration controls for the same transition function as the coverpoints.
// Run with verilator --lint-only --top-module vtype_resume_controls \
//   env/funcov/sv/ibuffer_delivery_funcov.sv tests/sv/vtype_resume_controls.sv
module vtype_resume_controls;
  import frontend_vtype_resume_pkg::*;

  function automatic logic [2:0] exercise(input int test_id);
    beat_t pre, first, second, t, fresh;
    window_t s;
    logic early;
    pre = '0;
    pre.clean = 1;
    pre.valid = 3;
    pre.owner_ok = 3;
    pre.lanes[0].id = {7'd127, 5'd1, 10'h80, 1'b0, 32'h13};
    pre.lanes[0].half_pc = 50'h80;
    pre.lanes[1].id = {7'd127, 5'd2, 10'h82, 1'b1, 32'h13};
    pre.lanes[1].half_pc = 50'h82;
    if (test_id inside {1, 2, 3, 4, 62, 63}) pre.valid = 0;
    first = pre;
    first.resume = 1;
    first.accept = 1;
    first.enqueued = 1;
    second = first;
    second.queued = 2;
    second.enqueued = 0;
    t = second;
    t.resume = 0;
    t.moved = 2;
    t.deq_valid = 3;
    fresh = pre;
    fresh.valid = 3;
    fresh.lanes[0].id = {7'd0, 5'd0, 10'h83, 1'b1, 32'h13};
    fresh.lanes[0].half_pc = 50'h83;
    fresh.lanes[1].id = {7'd0, 5'd2, 10'h84, 1'b0, 32'h13};
    fresh.lanes[1].half_pc = 50'h84;
    case (test_id)
      1: begin // Empty held has no tail even with stale data in the invalid lanes.
        fresh.lanes[0].half_pc += 50'h40;
        fresh.lanes[1].half_pc += 50'h40;
      end
      2: first.moved = 1;
      3: second.bypass = 1;
      4: fresh.lanes[1] = fresh.lanes[0];
      5: first.lanes[7].payload = '1;
      6: second.lanes[0].payload = 1;
      7: t.lanes[1].id.instr = 0;
      8: t.queued = 0;
      9: t.moved = 0;
      10: t.accept = 0;
      11: fresh.valid = 0;
      12: fresh.valid = 5;
      13: fresh = pre;
      14: fresh.lanes[1] = fresh.lanes[0];
      15: fresh.lanes[1].half_pc = 50'h81;
      16: fresh.lanes[0].half_pc += 50'd1;
      17: fresh.lanes[1].id.offset = 4;
      18: fresh.lanes[0].id.owner = 2;
      19: first.clean = 0;
      20: second.clean = 0;
      21: t.clean = 0;
      22: fresh.clean = 0;
      23: first.accept = 0;
      24: second.accept = 0;
      25: pre.clean = 0;
      26: first.enqueued = 0;
      27: fresh.owner_ok = 1;
      28: second.valid = 1;
      29: first.deq_valid = 1;
      30: fresh.valid = 1;
      31: t.deq_valid = 1;
      32: begin pre.accept = 1; pre.valid = 0; pre.moved = 2; pre.bypass = 1; end
      33: begin first.queued = 0; second.queued = 0; t.queued = 0; end
      38: pre.accept = 1; // pre was accepted, no refill, stale prefix reappears
      39: begin first.valid = 5; second.valid = 5; t.valid = 5; end
      40, 41: begin
        second.queued = 15;
        t.queued = 15;
        t.moved = 8;
        t.deq_valid = '1;
        fresh.valid = '1;
        fresh.owner_ok = '1;
        for (int j = 2; j < 8; j++) begin
          fresh.lanes[j] = fresh.lanes[j-1];
          fresh.lanes[j].id.offset += 5'd2;
          fresh.lanes[j].half_pc += 50'd2;
          fresh.lanes[j].id.foldpc += 10'd2;
          t.deq[j] = fresh.lanes[j].id;
        end
        if (test_id == 41) t.deq[7].instr = '0;
      end
      // Original #42 never supplied a native dequeue. It must fail both bins.
      42: begin pre.valid = 1; pre.queued = 1; pre.moved = 1; end
      43, 44, 45, 46, 47, 48, 49, 50, 67, 68: begin
        pre.valid = 1;
        pre.queued = 1;
        pre.moved = 1;
        pre.deq_valid = 1;
        pre.deq[0] = first.lanes[1].id;
        case (test_id)
          43: first.lanes[1].id.instr = 32'h93; // pre.deq[0] remains 0x13
          44: pre.deq_valid = 0; // matching stale payload without valid
          45: pre.deq_valid = 2;
          46: pre.deq[0].owner = 0;
          47: pre.deq[0].foldpc = 0;
          48: pre.bypass = 1;
          49: pre.queued = 0;
          50: begin // The queue agrees with the lane, but there is a gap from the old tail.
            first.lanes[1].half_pc += 50'd1;
            first.lanes[1].id.foldpc += 10'd1;
            first.lanes[1].id.offset += 5'd1;
            pre.deq[0] = first.lanes[1].id;
          end
          67: ; // positive twin of #42 with valid and correct deq[0]
          68: pre.queued = 2; // free space and queue require two entries
          default: ;
        endcase
        second.lanes = first.lanes;
        t.lanes = first.lanes;
      end
      51, 52: begin
        pre.valid = 0;
        pre.queued = 2;
        pre.moved = 2;
        pre.deq_valid = 3;
        pre.deq[0] = first.lanes[0].id;
        pre.deq[1] = first.lanes[1].id;
        if (test_id == 52) pre.deq[1].instr = '0;
      end
      53, 54, 55, 56: begin // Two appended lanes. The second crosses the FTQ wrap.
        pre.valid = 1;
        pre.queued = 2;
        pre.moved = 2;
        pre.deq_valid = 3;
        first.valid = 7;
        first.owner_ok = 7;
        first.lanes[2] = fresh.lanes[0];
        if (test_id == 55) first.lanes[2] = first.lanes[1];
        pre.deq[0] = first.lanes[1].id;
        pre.deq[1] = first.lanes[2].id;
        if (test_id == 54) pre.deq[1].instr = 32'h93;
        if (test_id == 56) begin
          pre.deq[0] = first.lanes[2].id;
          pre.deq[1] = first.lanes[1].id;
        end
        second.valid = first.valid;
        second.owner_ok = first.owner_ok;
        second.lanes = first.lanes;
        t.valid = first.valid;
        t.owner_ok = first.owner_ok;
        t.lanes = first.lanes;
        fresh.lanes[0] = fresh.lanes[1];
        fresh.lanes[1].half_pc += 50'd2;
        fresh.lanes[1].id.foldpc += 10'd2;
        fresh.lanes[1].id.offset += 5'd2;
      end
      57: pre.s0_flush_from_bpu = 1;
      58: first.s0_flush_from_bpu = 1;
      59: second.s0_flush_from_bpu = 1;
      60: t.s0_flush_from_bpu = 1;
      61: fresh.s0_flush_from_bpu = 1;
      62, 63: begin
        second.queued = 1;
        t.queued = 1;
        t.moved = 1;
        t.deq_valid = 1;
        fresh.valid = 1;
        if (test_id == 63) begin
          fresh.lanes[0].id.owner[6] = 1; // t.deq copies the same bad flag below
          fresh.owner_ok[0] = 0;
        end
      end
      64: first.lanes[1].payload[12] = 1; // trigger[3]
      65: second.lanes[1].payload[7] = 1; // backendException
      66: t.lanes[1].payload[6] = 1; // satpFlushFirstFetchFault
      default: ;
    endcase
    t.deq[0] = fresh.lanes[0].id;
    t.deq[1] = fresh.lanes[1].id;
    if (test_id == 34) t.deq[0].instr = '0;
    if (test_id == 35) t.deq[1].owner = 3;
    s = advance('0, pre);
    s = advance(s, first);
    early = s.hold_hit || s.release_hit;
    if (test_id != 36) s = advance(s, second);
    early |= s.hold_hit || s.release_hit;
    s = advance(s, t);
    early |= s.release_hit;
    exercise[2:1] = {early, s.hold_hit};
    if (test_id == 37) s = advance(s, pre); // late output cannot rescue t+1
    exercise[0] = advance(s, fresh).release_hit;
  endfunction

  for (genvar i = 0; i < 69; i++) begin : controls
    localparam logic [2:0] expected =
      i inside {0, 5, 40, 53, 67} ? 3'b011 :
      i inside {1, 23, 24, 32, 51, 62} ? 3'b001 :
      i inside {[8:18], 22, 26, 27, 30, 31, [33:35], 37, 41, 61} ? 3'b010 : 3'b000;
    if (exercise(i) != expected)
      $error("VTYPE control %0d expected %b, got %b", i, expected, exercise(i));
  end
endmodule
