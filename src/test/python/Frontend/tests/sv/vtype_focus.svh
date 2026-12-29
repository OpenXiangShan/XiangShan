// Insert inside frontend_vtype_funcov after the existing classifiers and
// sample_resume. No Frontend port, force, or change to a functional input.
// A single VPI deposit uses {enable, (entry-0x80000000)>>12, filler_count}.
(* keep = "true" *) logic [10:0] focus_command = '0;

typedef struct packed {
  logic ready, active;
  logic [10:0] command;
  logic [6:0] index;         // next fresh 32-bit instruction, A=0, B=17
  logic [7:0] cfg;
  logic [7:0] held;
  lane_t [7:0] prior;
  lane_t tail;
  logic [1:0] pending, result;
} focus_window_t;

function automatic focus_window_t focus_step(
    input focus_window_t s, input logic [10:0] command, input beat_t b);
  focus_window_t n;
  logic b_first;
  logic [6:0] c_index;
  logic [49:0] base_half;
  logic [31:0] x;
  logic [8:0] spec, actual;
  lane_t lane;
  n = '0;
  // Require a sampled zero before every command. A reset or flush under a
  // high command cannot create a fresh edge, even after an aborted sequence.
  if (command === 0) begin
    n.ready = b.valid === 8'd0;
    return n;
  end
  if ($isunknown(command) || !command[10] || (command[4:0] != 0 && !command[4])) return '0;
  if (b.clean !== 1'b1 || b.s0_flush_from_bpu !== 1'b0 || b.resume !== 1'b0 ||
      $isunknown({b.valid, b.accept}) || (b.valid & (b.valid + 8'd1)) != 0) return '0;
  if (s.ready === 1'b1) begin
    n.active = 1;
    n.command = command;
  end else begin
    if (s.command !== command) return '0;
    if (s.result != 0) return s;
    if (s.active !== 1'b1) return '0;
    n = s;
  end

  // Exact directed layout from the recorded program: A, 16 fillers, B,
  // gap fillers, middle NOP, gap fillers, C. Never search the stress tail.
  base_half = 50'h40000000 + {34'd0, command[9:5], 11'd0};
  c_index = 7'd19 + {1'b0, command[4:0], 1'b0};
  b_first = 0;
  if ((n.held & b.valid) != n.held) return '0;
  for (int i = 0; i < 8; i++) begin
    if (b.valid[i]) begin
      lane = b.lanes[i];
      if (b.owner_ok[i] !== 1'b1 || $isunknown(lane)) return '0;
      if (n.held[i]) begin
        // Includes owner, end offset, folded and full PC, both VTypes and data.
        if (lane != n.prior[i]) return '0;
      end else begin
        // After a true accept even the same opcode in the same lane is fresh.
        if (lane.id.rvc || |lane.payload[7:0] ||
            lane.half_pc != base_half + {42'd0, n.index, 1'b0} ||
            (n.index != 0 && !ordered(n.tail, lane))) return '0;
        x = lane.id.instr;
        actual = lane.payload[30:22];
        spec = lane.payload[21:13];
        if (n.index != 0 && spec != {1'b0, n.cfg}) return '0;
        if (n.index == (7'd18 + {2'b0, command[4:0]}) && x != 32'h13) return '0;
        if (n.index == 0 || n.index == 17 || n.index == c_index) begin
          // ordinary_vset calls vlmax only on x[25:20]. Compare all eight
          // configuration bits here, so vta-only, vma-only and ABA are legal.
          if (!ordinary_vset(x) || actual != {1'b0, x[27:20]} ||
              (n.index != 0 && x[27:20] == n.cfg)) return '0;
          n.cfg = x[27:20];
          if (n.index == 17) b_first = 1;
          if (n.index == c_index) begin
            if (b_first != (command[4:0] == 0)) return '0;
            n.pending = b_first ? 2'b01 : 2'b10;
          end
        end else if (!is_plain(x) || actual != spec) return '0;
        n.tail = lane;
        n.index = n.index + 1'b1;
      end
    end
  end
  // The class was fixed at C's first presentation. Only an unbroken,
  // accepted prefix may publish it. An appended C cannot rescue the same-beat case.
  n.held = b.accept ? 8'd0 : b.valid;
  n.prior = b.lanes;
  if (b.accept && n.pending != 0) begin
    n.result = n.pending;
    n.active = 0;
    n.pending = 0;
  end
  return n;
endfunction

// advance() supplies a zero (unclean) prev on reset, IBuffer flush, redirect,
// IFU flush/replay, walk, commit, bad owner/foldpc or a malformed prefix.
focus_window_t focus_state, focus_next;
wire [1:0] focus_result = focus_state.result;
always_comb focus_next = focus_step(focus_state, focus_command, resume_next.prev);
always_ff @(posedge clock) focus_state <= focus_next;
wire [1:0] focus_hit = focus_next.result & ~focus_result;
