
// Static elaboration only. These functions use the production classifiers and
// transition function in frontend_vtype_funcov, with no DUT instance or clock.
function automatic beat_t focus_chunk(input int start, length, gap, test_id);
  beat_t b;
  lane_t lane;
  int pos;
  logic [7:0] a_cfg, b_cfg, c_cfg, cfg, prev;
  int last;
  b = '0;
  b.clean = 1;
  b.accept = 1;
  last = 19 + 2 * gap;
  a_cfg = gap == 0 ? 8'h10 : 8'hd0;
  b_cfg = gap == 0 ? 8'h50 : 8'h49;
  c_cfg = gap == 0 ? 8'hd0 : 8'h9a;
  if (test_id == 4) c_cfg = a_cfg; // ABA
  if (test_id == 5) b_cfg = a_cfg;
  if (test_id == 6) c_cfg = b_cfg;
  if (test_id == 7) c_cfg = 8'h20; // unsupported SEW
  for (int i = 0; i < 8; i++) begin
    if (i < length) begin
      pos = start + i;
      prev = pos <= 17 ? a_cfg : (pos <= last ? b_cfg : c_cfg);
      cfg = pos == 17 ? b_cfg : (pos == last ? c_cfg : prev);
      lane = '0;
      lane.half_pc = 50'h40003800 + (50'(pos) << 1);
      lane.id.owner = 7'd127 + 7'(pos >> 4);
      lane.id.offset = {pos[3:0], 1'b1};
      lane.id.foldpc = lane.half_pc[9:0] ^ lane.half_pc[19:10] ^
        lane.half_pc[29:20] ^ lane.half_pc[39:30];
      lane.id.instr = 32'h13;
      if (pos == 0 || pos == 17 || pos == last)
        lane.id.instr = (pos == 17 ? 32'hc00270d7 : (pos == 0 ? 32'h70d7 : 32'h170d7)) |
          {4'd0, cfg, 20'd0};
      if (test_id == 4 && pos == last) lane.id.instr = 32'h010070d7; // exact A word
      lane.payload = {1'b0, cfg, 1'b0, prev, 13'b0};
      b.lanes[i] = lane;
      b.valid[i] = 1;
      b.owner_ok[i] = 1;
    end
  end
  return b;
endfunction

function automatic logic [2:0] focus_case(input int id);
  focus_window_t s, prior;
  beat_t b, first;
  logic [10:0] cmd;
  logic early;
  int gap;
  gap = id inside {2, 3, 35} ? (id == 35 ? 31 : 16) : 0;
  cmd = {1'b1, 5'd7, gap[4:0]};
  if (id == 8) cmd = 0;
  if (id == 9) cmd[9:5] = 6;
  if (id == 10) cmd[4:0] = 1;
  s = '0;
  early = 0;
  first = focus_chunk(0, 8, gap, id);
  if (id != 11) s = focus_step(s, 0, '0);
  if (id == 47) begin
    // Reused lane, instruction, PC and FTQ identity *after* accept is a
    // fresh replay. It must break this sequential directed stream.
    s = focus_step(s, cmd, first);
  end
  if (id == 48) begin
    first.accept = 0;
    s = focus_step(s, cmd, first);
    first.accept = 1;
  end
  if (id == 49) begin
    first.accept = 0;
    s = focus_step(s, 0, first); // a pre-existing held A cannot start a new window
    first.accept = 1;
  end
  s = focus_step(s, cmd, first);
  // Adjacent accepts have seven identical NOPs in identical lanes, with new PCs.
  s = focus_step(s, cmd, focus_chunk(8, 8, gap, id));
  if (id inside {[50:55]}) begin
    b = focus_chunk(16, 0, gap, id);
    if (id == 50) b.clean = 0;
    if (id == 51) b.resume = 1;
    if (id == 52) b.s0_flush_from_bpu = 1;
    if (id == 53) s = focus_step(s, 0, b);
    if (id == 54) s = focus_step(s, 11'h4f0, b);
    if (id == 55) begin
      b = first;
      b.owner_ok[0] = 0;
    end
    // Include the real r2 advance() filter used at the integration point.
    s = focus_step(s, cmd, advance('0, b).prev);
  end
  if (id inside {12, 13, 14, 15}) begin
    b = focus_chunk(16, 0, gap, id);
    if (id == 12) b.clean = 0; // flush/redirect/walk/commit, or reset
    if (id == 13) b.resume = 1;
    if (id == 14) b.s0_flush_from_bpu = 1;
    s = focus_step(s, id == 15 ? 11'h4e1 : cmd, b);
    // Keeping arm high must not reopen, even for a complete replay.
    s = focus_step(s, cmd, first);
    s = focus_step(s, cmd, focus_chunk(8, 8, gap, id));
  end
  if (gap != 0) begin
    b = focus_chunk(16, 8, gap, id);
    if (id == 3) begin
      b.accept = 0;
      s = focus_step(s, cmd, b);
      b.accept = 1;
    end
    s = focus_step(s, cmd, b);
    for (int pos = 24; pos <= 19 + 2 * gap; pos += 8) begin
      early |= |s.result;
      b = focus_chunk(pos, 8, gap, id);
      s = focus_step(s, cmd, b);
    end
  end else begin
    b = focus_chunk(16, 4, 0, id);
    case (id)
      16: b.lanes[1].payload[13] ^= 1; // wrong spec
      17: b.lanes[2].payload[22] ^= 1; // plain changed state
      18: b.lanes[3].payload[29] ^= 1; // wrong vma
      19: b.lanes[3].id.instr[19:7] = 13'h70; // rs1=rd=0, keep VL
      20: b.lanes[1].id.instr[28] = 1; // reserved
      21: b.lanes[2].id.instr = 32'h803170d7; // vsetvl
      22: b.lanes[1].payload[0] = 1;
      23: b.valid[1] = 0;
      24: b.owner_ok[3] = 0;
      25: b.lanes[3].id.offset += 1;
      26: b.lanes[3].half_pc += 1;
      27: b.lanes[3].id.owner += 2;
      28: b.lanes[1].payload[30] = 1;
      29: begin // B held, then C appended. Same accept, different first beats.
        b.valid = 3;
        b.accept = 0;
        s = focus_step(s, cmd, b);
        b.valid = 15;
        b.accept = 1;
      end
      30: b.lanes[3] = b.lanes[1];
      31: b.lanes[2].id.instr = 32'h93;
      32: b.lanes[7] = '1; // invalid lane is irrelevant
      33: begin b.valid = 31; b.lanes[4] = b.lanes[3]; end
      34: b.lanes[1].id.instr = 32'h13;
      56: begin // Several no-output edges before B and C are legal.
        for (int j = 0; j < 3; j++)
          s = focus_step(s, cmd, focus_chunk(16, 0, 0, id));
      end
      57: begin // Post-C ordinary suffix appears in the same accepted beat.
        b = focus_chunk(16, 8, 0, id);
      end
      58: begin // c1 is held, c2 changes the accepted suffix's trigger.
        b.accept = 0;
        s = focus_step(s, cmd, b);
        b.lanes[3].payload[9] = 1;
        b.accept = 1;
      end
      59: begin // Wrong configuration for the middle instruction's spec.
        b.lanes[2].payload[19] ^= 1;
      end
      default: ;
    endcase
    if (id == 1 || id inside {[36:44]}) begin
      b.accept = 0;
      s = focus_step(s, cmd, b);
      early |= |s.result;
      b.accept = 1;
      case (id)
        36: b.lanes[1].id.owner[6] ^= 1;
        37: b.lanes[1].id.offset ^= 1;
        38: b.lanes[1].id.foldpc ^= 1;
        39: b.lanes[1].id.instr ^= 1;
        40: b.valid = 0;
        41: b.clean = 0;
        42: b.accept = 0;
        43: b.lanes[3].payload[13] ^= 1;
        44: b.lanes[3].half_pc ^= 1;
        default: ;
      endcase
    end
    early |= |s.result;
    s = focus_step(s, cmd, b);
  end
  if (id inside {45, 46}) begin
    // A successful prefix must not be counted twice. Explicit low permits
    // exactly one new command in the same simulation.
    if (s.result != 1) early = 1;
    if (id == 46) s = focus_step(s, 0, '0);
    prior = s;
    s = focus_step(s, cmd, first);
    if (id == 45 && s != prior) early = 1;
    s = focus_step(s, cmd, focus_chunk(8, 8, 0, id));
    prior = s;
    s = focus_step(s, cmd, b);
    return {early, s.result & ~prior.result};
  end
  return {early, s.result};
endfunction

for (genvar fc = 0; fc < 60; fc++) begin : focus_checks
  localparam logic [2:0] expected_focus =
    fc inside {0, 1, 4, 32, 46, 48, 56, 57} ? 3'b001 :
    fc inside {2, 3, 35} ? 3'b010 : 3'b000;
  if (focus_case(fc) != expected_focus)
    $error("focus case %0d expected %b got %b", fc, expected_focus, focus_case(fc));
end
if (vlmax(6'h10) != 4 || vlmax(6'h09) != 16 || vlmax(6'h1a) != 8 ||
    vlmax(6'h20) != 0 || vlmax(6'h04) != 0)
  $error("focus VLMax controls failed");
