module frontend_ifu_cfvec_funcov (
  input logic clock,
  input logic reset,
  input logic flush,
  input logic ifu_flush,
  input logic backend_redirect,
  input logic backend_redirect_taken,
  input logic backend_redirect_flushes_source,
  input logic backend_redirect_has_fetch_fault,
  input logic [6:0] backend_redirect_ftq,
  input logic [4:0] backend_redirect_offset,
  input logic [49:0] backend_redirect_pc,
  input logic [49:0] backend_redirect_target,
  input logic [4:0] backend_redirect_cfi,
  input logic [64:0] ftq_backend_redirect,
  input logic [2:0] resolve_valid,
  input logic [2:0] resolve_mispredict,
  input logic [2:0][114:0] resolve_payload,
  input logic decode_ready,
  input logic [7:0] lane_valid,
  input logic [7:0] lane_rvc,
  input logic [7:0] lane_fault,
  input logic [7:0] lane_iaf_without_illegal,
  input logic [7:0] lane_cross_page,
  input logic [7:0][31:0] lane_instruction,
  input logic [7:0][9:0] lane_foldpc,
  input logic [7:0][6:0] lane_ftq,
  input logic [7:0][4:0] lane_offset,
  input logic ifu_enq_fire,
  input logic ifu_dual_owner_delivery,
  input logic ifu_cacheable,
  input logic ifu_nc,
  input logic ifu_ordered,
  input logic ifu_mmio_backed_sequential_delivery,
  input logic ifu_nc_delivery_while_backend_stalled,
  input logic [47:0] ifu_uncache_delivered_payload,
  input logic [1:0] ifu_uncache_page_tail_delivery,
  input logic        ifu_uncache_a_fire,
  input logic [47:0] ifu_uncache_a_address,
  input logic [49:0] ifu_uncache_output_pc,
  input logic ifu_has_saved_half,
  input logic ifu_uncache_delivery_verified,
  input logic ifu_nc_cfi_checked,
  input logic [49:0] ifu_nc_cfi_pc,
  input logic [4:0] ifu_nc_cfi_offset,
  input logic [42:0] ifu_nc_cfi_payload,
  input logic [3:0] ifu_nc_cfi_attribute,
  input logic [1:0] ifu_page_tail_pmp_fault,
  input logic ifu_first_page_rvi_fault,
  input logic ifu_adjacent_page_execute_allowed,
  input logic [4:0] ifu_page_tail_fault_end_offset,
  input logic [42:0] ifu_page_tail_fault_payload,
  input logic [1:0] ifu_block_valid,
  input logic [1:0][6:0] ifu_block_ftq,
  input logic [1:0][49:0] ifu_block_pc
);

  typedef enum logic [1:0] {OTHER_PATH, CACHEABLE_PATH, NC_PATH, ORDERED_PATH} path_e;

  typedef struct packed {
    logic valid;
    path_e path;
    logic rvc;
    logic [6:0] ftq;
    logic [4:0] offset;
    logic [49:0] half_pc;
    logic [31:0] instruction;
    logic verified_path;
  } entry_t;

  typedef struct packed {
    logic cacheable_to_nc;
    logic cacheable_to_ordered;
    logic nc_to_cacheable;
    logic nc_to_ordered;
  } path_transitions_t;

  typedef struct packed {
    logic epoch;
    logic second_page;
    logic first_page_rvi;
    logic adjacent_page_execute_allowed;
    logic [4:0] end_offset;
    logic [42:0] payload;
  } pending_page_fault_t;

  logic [63:0] ftq_pc_valid;
  logic [63:0] ftq_flag;
  logic [63:0] ftq_dual_first, ftq_dual_second;
  logic [63:0] ftq_verified_path;
  logic [63:0] ftq_mmio_delivery_valid;
  logic [63:0] ftq_nc_stalled_delivery_valid;
  logic [63:0][1:0] ftq_uncache_page_tail_delivery;
  logic [47:0] ftq_uncache_delivered_payload [0:63];
  path_e ftq_path [0:63];
  logic [49:0] ftq_half_pc [0:63];
  entry_t last_accepted;
  entry_t last_path_entry;
  entry_t cacheable_cfi_pending_entry;
  entry_t next_cacheable_cfi_pending_entry;
  logic cacheable_cfi_pending_valid;
  logic next_cacheable_cfi_pending_valid;
  logic cacheable_branch_successor_matches;
  logic cacheable_jal_successor_matches;
  logic last_path_target_valid;
  logic [49:0] last_path_target;
  logic matched_backend_redirect;
  path_transitions_t witnessed_transitions;
  logic page_tail_mmio_rvc_pending;
  logic [49:0] page_tail_mmio_rvc_pc;
  logic [6:0] page_tail_mmio_rvc_ftq;
  logic [63:0] pending_page_fault_valid;
  pending_page_fault_t pending_page_fault [0:63];
  logic [7:0] consumes_page_fault;
  logic [1:0] delivered_page_fault;
  logic delivered_first_page_iaf_with_executable_successor;
  logic delivered_first_page_rvi_iaf;
  logic delivered_first_page_rvi_iaf_with_executable_successor;
  logic [2:0] decode_backpressure_cycles;
  logic cacheable_backend_blocked;
  logic previous_backend_redirect;
  logic cacheable_contiguous_pair;
  entry_t last_observed_cfvec, next_observed_cfvec;
  entry_t last_observed_cacheable, next_observed_cacheable;
  wire observe_cfvec = !reset && !backend_redirect && !previous_backend_redirect;

  always_ff @(posedge clock) begin
    if (reset || flush) begin
      decode_backpressure_cycles <= '0;
    end else begin
      if (decode_ready) decode_backpressure_cycles <= '0;
      else if (decode_backpressure_cycles != 3'd7)
        decode_backpressure_cycles <= decode_backpressure_cycles + 1'b1;
    end
    previous_backend_redirect <= !reset && backend_redirect;
    if (reset) begin
      last_observed_cfvec <= '0;
      last_observed_cacheable <= '0;
      cacheable_backend_blocked <= 1'b0;
    end else if (backend_redirect || previous_backend_redirect) begin
      last_observed_cfvec <= '0;
    end else if (observe_cfvec) begin
      last_observed_cfvec <= next_observed_cfvec;
      last_observed_cacheable <= decode_ready ? next_observed_cacheable : '0;
      if (!decode_ready) cacheable_backend_blocked <= 1'b1;
      else if (cacheable_contiguous_pair) cacheable_backend_blocked <= 1'b0;
    end
  end

  always_comb begin
    consumes_page_fault = '0;
    delivered_page_fault = '0;
    delivered_first_page_iaf_with_executable_successor = 1'b0;
    delivered_first_page_rvi_iaf = 1'b0;
    delivered_first_page_rvi_iaf_with_executable_successor = 1'b0;
    for (int lane = 0; lane < 8; ++lane) begin
      if (decode_ready && lane_valid[lane] &&
          !$isunknown(lane_ftq[lane]) && pending_page_fault_valid[lane_ftq[lane][5:0]] &&
          pending_page_fault[lane_ftq[lane][5:0]].epoch == lane_ftq[lane][6]) begin
        consumes_page_fault[lane] = 1'b1;
        if (lane_iaf_without_illegal[lane] &&
            lane_offset[lane] == pending_page_fault[lane_ftq[lane][5:0]].end_offset &&
            lane_cross_page[lane] == pending_page_fault[lane_ftq[lane][5:0]].second_page &&
            {lane_rvc[lane], lane_foldpc[lane], lane_instruction[lane]} ==
              pending_page_fault[lane_ftq[lane][5:0]].payload) begin
          delivered_page_fault[lane_cross_page[lane]] = 1'b1;
          if (!lane_cross_page[lane]) begin
            delivered_first_page_iaf_with_executable_successor |=
              pending_page_fault[lane_ftq[lane][5:0]].adjacent_page_execute_allowed;
            delivered_first_page_rvi_iaf |= pending_page_fault[lane_ftq[lane][5:0]].first_page_rvi;
            delivered_first_page_rvi_iaf_with_executable_successor |=
              pending_page_fault[lane_ftq[lane][5:0]].first_page_rvi &&
              pending_page_fault[lane_ftq[lane][5:0]].adjacent_page_execute_allowed;
          end
        end
      end
    end
  end

  always_ff @(posedge clock) begin
    if (reset || flush) pending_page_fault_valid <= '0;
    else begin
      for (int lane = 0; lane < 8; ++lane)
        if (consumes_page_fault[lane]) pending_page_fault_valid[lane_ftq[lane][5:0]] <= 1'b0;
      if (ifu_enq_fire) begin
        for (int block = 0; block < 2; ++block)
          if (ifu_block_valid[block] && !$isunknown(ifu_block_ftq[block]))
            pending_page_fault_valid[ifu_block_ftq[block][5:0]] <= 1'b0;
        if (ifu_block_valid[0] && $onehot(ifu_page_tail_pmp_fault) &&
            !$isunknown({ifu_block_ftq[0], ifu_page_tail_pmp_fault, ifu_page_tail_fault_end_offset,
              ifu_page_tail_fault_payload})) begin
          pending_page_fault_valid[ifu_block_ftq[0][5:0]] <= 1'b1;
          pending_page_fault[ifu_block_ftq[0][5:0]] <= {ifu_block_ftq[0][6],
            ifu_page_tail_pmp_fault[1], ifu_first_page_rvi_fault === 1'b1,
            ifu_adjacent_page_execute_allowed === 1'b1, ifu_page_tail_fault_end_offset,
            ifu_page_tail_fault_payload};
        end
      end
    end
  end

  covergroup frontend_ifu_cfvec_page_tail_pmp_cg @(posedge clock);
    option.per_instance = 1;
    first_page_iaf_cp: coverpoint delivered_page_fault[0] iff (!reset && !flush) {
      bins backend_accepts_page_tail_pmp_iaf_without_illegal = {1'b1};
    }
    second_page_iaf_cp: coverpoint delivered_page_fault[1] iff (!reset && !flush) {
      bins backend_accepts_second_page_pmp_iaf_with_cross_page_flag = {1'b1};
    }
    executable_adjacent_page_cp: coverpoint delivered_first_page_iaf_with_executable_successor
      iff (!reset && !flush) {
      bins denied_first_page_delivers_iaf_with_executable_second_page = {1'b1};
    }
    first_page_rvi_iaf_cp: coverpoint delivered_first_page_rvi_iaf iff (!reset && !flush) {
      bins backend_accepts_iaf_for_denied_rvi_start = {1'b1};
    }
    first_page_rvi_with_executable_successor_cp:
      coverpoint delivered_first_page_rvi_iaf_with_executable_successor iff (!reset && !flush) {
        bins denied_rvi_start_delivers_iaf_with_executable_second_page = {1'b1};
      }
  endgroup

  frontend_ifu_cfvec_page_tail_pmp_cg page_tail_fault_cov = new;

  function automatic logic [9:0] fold_half_pc(input logic [49:0] half_pc);
    return half_pc[9:0] ^ half_pc[19:10] ^ half_pc[29:20] ^
      half_pc[39:30] ^ {1'b0, half_pc[48:40]};
  endfunction

  function automatic logic [49:0] branch_half_target(input entry_t entry);
    logic signed [11:0] immediate;
    immediate = {entry.instruction[31], entry.instruction[7],
      entry.instruction[30:25], entry.instruction[11:8]};
    return entry.half_pc + 50'(immediate);
  endfunction

  function automatic logic [49:0] jal_half_target(input entry_t entry);
    logic signed [19:0] immediate;
    immediate = {entry.instruction[31], entry.instruction[19:12],
      entry.instruction[20], entry.instruction[30:21]};
    return entry.half_pc + 50'(immediate);
  endfunction

  function automatic logic [49:0] auipc_jalr_half_target(
    input entry_t auipc_entry, input logic [31:0] jalr_instr);
    return auipc_entry.half_pc + 50'($signed({auipc_entry.instruction[31:12], 11'b0})) +
      50'($signed(jalr_instr[31:20]) >>> 1);
  endfunction

  function automatic logic follows_accepted_lane(
    input entry_t earlier, input logic [49:0] pc, input logic [6:0] ftq);
    return earlier.valid && earlier.half_pc + (earlier.rvc ? 50'd1 : 50'd2) == pc &&
      (ftq == earlier.ftq || ftq == earlier.ftq + 7'd1);
  endfunction

  function automatic logic [64:0] adjacent_constant_operand(
    input entry_t predecessor, input logic [49:0] pc, input logic [6:0] ftq, input logic [4:0] source_register);
    if (source_register == 5'd0) return {1'b1, 64'd0};
    if ((follows_accepted_lane(predecessor, pc, ftq) &&
        predecessor.instruction[11:7] == source_register) !== 1'b1)
      return '0;
    // cfVec carries the expanded instruction for compressed constant producers.
    case (predecessor.instruction[6:0])
      7'h37: return {1'b1, 64'($signed({predecessor.instruction[31:12], 12'b0}))};
      7'h13: if (predecessor.instruction[19:12] == 8'd0)
        return {1'b1, 64'($signed(predecessor.instruction[31:20]))};
      default: ;
    endcase
    return '0;
  endfunction

  function automatic logic [64:0] nearby_constant_operand(
    input entry_t older, input entry_t predecessor, input logic [49:0] pc,
    input logic [6:0] ftq, input logic [4:0] source_register);
    logic [64:0] value;
    logic addi;
    value = adjacent_constant_operand(predecessor, pc, ftq, source_register);
    if (value[64]) return value;
    addi = predecessor.instruction[6:0] == 7'h13 && predecessor.instruction[14:12] == 3'd0;
    if ((follows_accepted_lane(predecessor, pc, ftq) &&
        (predecessor.instruction[6:0] == 7'h37 || addi)) !== 1'b1)
      return '0;
    // LUI and ADDI only modify rd. A constant from the older lane can
    // pass through a write to another register or feed this ADDI.
    if (predecessor.instruction[11:7] != source_register)
      return adjacent_constant_operand(older, predecessor.half_pc, predecessor.ftq, source_register);
    value = adjacent_constant_operand(older, predecessor.half_pc, predecessor.ftq,
      predecessor.instruction[19:15]);
    return {value[64], value[63:0] + 64'($signed(predecessor.instruction[31:20]))};
  endfunction

  function automatic logic [1:0] branch_direction_from_operands(
    input logic [31:0] instruction, input logic [64:0] lhs, input logic [64:0] rhs);
    logic [63:0] a, b;
    if (instruction[6:0] !== 7'h63) return '0;
    if (instruction[19:15] == instruction[24:20]) begin
      // Every valid comparison of a register with itself equals the comparison of two zeroes.
      a = '0;
      b = '0;
    end else if (lhs[64] && rhs[64]) begin
      a = lhs[63:0];
      b = rhs[63:0];
    end else return '0;
    case (instruction[14:12])
      3'd0: return {1'b1, a == b};
      3'd1: return {1'b1, a != b};
      3'd4: return {1'b1, $signed(a) < $signed(b)};
      3'd5: return {1'b1, $signed(a) >= $signed(b)};
      3'd6: return {1'b1, a < b};
      3'd7: return {1'b1, a >= b};
      default: return '0;
    endcase
  endfunction

  typedef struct packed {
    logic [6:0] ftq;
    logic [4:0] offset;
    logic [48:0] pc;
    logic [48:0] target;
    logic taken;
    logic [3:0] attribute;
  } resolve_t;

  typedef struct packed {
    logic epoch;
    logic accepted;
    logic [49:0] pc;
    logic [4:0] offset;
    logic [42:0] payload;
    logic [3:0] attribute;
    logic [1:0] known_branch_direction;
    logic known_indirect_target;
    logic [49:0] indirect_target;
    logic reconstructed_call_link;
  } nc_cfi_t;

  typedef struct packed {
    logic valid;
    logic awaiting_target;
    logic [6:0] ftq;
    logic [4:0] offset;
    logic [49:0] pc;
    logic [49:0] target;
    logic [49:0] link_pc;
    logic [4:0] link_register;
  } nc_direct_call_t;

  typedef struct packed {
    logic [6:0] ftq;
    logic [4:0] offset;
    logic [49:0] pc;
    logic [49:0] target;
    logic taken;
    logic [3:0] attribute;
  } nc_resolved_target_t;

  logic [63:0] pending_nc_cfi_valid;
  nc_cfi_t pending_nc_cfi [0:63];
  logic [63:0] resolved_nc_target_valid;
  nc_resolved_target_t resolved_nc_target [0:63];
  nc_resolved_target_t [2:0] nc_target_by_port;
  resolve_t [2:0] resolutions;
  logic [2:0] consumes_nc_cfi;
  logic [2:0] nc_cfi_resolved;
  logic [2:0] nc_cfi_target_verified;
  logic [2:0] nc_cfi_call_link_verified;
  logic [2:0] nc_cfi_branch_direction_verified;
  entry_t preceding_decode_lane;
  entry_t older_decode_lane;
  nc_direct_call_t nc_direct_call;
  logic previous_nc_call_redirect;
  wire matching_nc_call_redirect = backend_redirect && nc_direct_call.valid &&
    backend_redirect_taken && !backend_redirect_flushes_source && !backend_redirect_has_fetch_fault &&
    backend_redirect_ftq == nc_direct_call.ftq && backend_redirect_offset == nc_direct_call.offset &&
    backend_redirect_pc == nc_direct_call.pc && backend_redirect_target == nc_direct_call.target;
  assign resolutions = resolve_payload;

  always_comb begin
    resolve_t resolution;
    nc_cfi_t candidate;
    entry_t source;
    logic [49:0] expected_target;
    logic matching_redirect;
    consumes_nc_cfi = '0;
    nc_cfi_resolved = '0;
    nc_cfi_target_verified = '0;
    nc_cfi_call_link_verified = '0;
    nc_cfi_branch_direction_verified = '0;
    for (int port = 0; port < 3; ++port) begin
      resolution = resolutions[port];
      candidate = pending_nc_cfi[resolution.ftq[5:0]];
      source = '0;
      source.half_pc = candidate.pc;
      source.rvc = candidate.payload[42];
      source.instruction = candidate.payload[31:0];
      expected_target = candidate.indirect_target;
      case (candidate.attribute[3:2])
        2'd1: expected_target = resolution.taken ? branch_half_target(source) :
          candidate.pc + (source.rvc ? 50'd1 : 50'd2);
        2'd2: expected_target = jal_half_target(source);
        default: ;
      endcase
      nc_target_by_port[port] = {resolution.ftq, resolution.offset, candidate.pc, expected_target,
        resolution.taken, candidate.attribute};
      matching_redirect = backend_redirect && !backend_redirect_flushes_source && !backend_redirect_has_fetch_fault &&
        backend_redirect_ftq == resolution.ftq && backend_redirect_offset == resolution.offset &&
        backend_redirect_pc == candidate.pc &&
        backend_redirect_taken == resolution.taken && backend_redirect_target[48:0] == resolution.target;
      if (!reset && resolve_valid[port] && (!$isunknown(resolution)) &&
          pending_nc_cfi_valid[resolution.ftq[5:0]] && candidate.accepted &&
          candidate.epoch == resolution.ftq[6] && candidate.offset == resolution.offset &&
          candidate.pc[48:0] == resolution.pc && (!flush || matching_redirect)) begin
        consumes_nc_cfi[port] = 1'b1;
        nc_cfi_resolved[port] = candidate.attribute == resolution.attribute &&
          (candidate.attribute[3:2] == 2'd1 ?
            (!candidate.known_branch_direction[1] || candidate.known_branch_direction[0] == resolution.taken) :
            resolution.taken);
        nc_cfi_target_verified[port] = nc_cfi_resolved[port] && expected_target[48:0] == resolution.target &&
          (!backend_redirect || backend_redirect_target == expected_target) &&
          (candidate.attribute[3:2] != 2'd3 || candidate.known_indirect_target);
        nc_cfi_call_link_verified[port] = nc_cfi_target_verified[port] && candidate.reconstructed_call_link;
        nc_cfi_branch_direction_verified[port] = nc_cfi_target_verified[port] &&
          candidate.attribute[3:2] == 2'd1 && candidate.known_branch_direction[1];
      end
    end
  end

  function automatic logic matches_nc_redirect(input nc_resolved_target_t source);
    return backend_redirect_ftq == source.ftq && backend_redirect_offset == source.offset &&
      backend_redirect_pc == source.pc && backend_redirect_target == source.target &&
      backend_redirect_taken == source.taken && backend_redirect_cfi == {1'b1, source.attribute};
  endfunction

  logic verified_nc_redirect;
  always_comb begin
    verified_nc_redirect = 1'b0;
    if (backend_redirect && !backend_redirect_flushes_source && !backend_redirect_has_fetch_fault &&
        !$isunknown(backend_redirect_ftq)) begin
      verified_nc_redirect = resolved_nc_target_valid[backend_redirect_ftq[5:0]] &&
        matches_nc_redirect(resolved_nc_target[backend_redirect_ftq[5:0]]);
      for (int port = 0; port < 3; ++port)
        verified_nc_redirect |= nc_cfi_target_verified[port] && resolve_mispredict[port] &&
          matches_nc_redirect(nc_target_by_port[port]);
    end
  end

  always_ff @(posedge clock) begin
    if (reset || flush) resolved_nc_target_valid <= '0;
    else begin
      for (int port = 0; port < 3; ++port) begin
        if (nc_cfi_target_verified[port] && resolve_mispredict[port]) begin
          resolved_nc_target_valid[resolutions[port].ftq[5:0]] <= 1'b1;
          resolved_nc_target[resolutions[port].ftq[5:0]] <= nc_target_by_port[port];
        end
      end
      if (ifu_enq_fire)
        for (int block = 0; block < 2; ++block)
          if (ifu_block_valid[block] && !$isunknown(ifu_block_ftq[block]))
            resolved_nc_target_valid[ifu_block_ftq[block][5:0]] <= 1'b0;
    end
  end

  typedef enum logic [1:0] {NO_NC_RECOVERY, WAIT_NC_FLUSH, WAIT_NC_TARGET} nc_recovery_state_t;
  nc_recovery_state_t nc_recovery_state;
  logic nc_redirect_applied;
  logic [6:0] nc_recovery_source;
  logic [49:0] nc_recovery_target;
  logic nc_recovery_taken;
  logic [3:0] nc_recovery_attribute;
  wire [6:0] nc_recovery_restart = nc_recovery_source + 7'd1;

  covergroup frontend_ifu_nc_cfi_recovery_cg with function sample(
    logic [3:0] attribute, bit taken, path_e destination);
    option.per_instance = 1;
    branch_recovery_cp: coverpoint taken iff (attribute == 4'b0100) {
      bins branch_redirect_delivers_taken_target = {1'b1};
      bins branch_redirect_delivers_fallthrough = {1'b0};
    }
    jump_recovery_cp: coverpoint attribute iff (attribute[3:2] inside {2'd2, 2'd3}) {
      bins direct_jump_redirect_delivers_target = {4'b1000};
      bins direct_call_redirect_delivers_target = {4'b1010};
      bins indirect_jump_redirect_delivers_target = {4'b1100};
      bins indirect_call_redirect_delivers_target = {4'b1110};
      bins return_redirect_delivers_target = {4'b1101};
      bins return_and_call_redirect_delivers_target = {4'b1111};
    }
    recovery_path_cp: coverpoint destination {
      bins nc_cfi_redirect_recovers_to_cacheable = {CACHEABLE_PATH};
      bins nc_cfi_redirect_recovers_to_nc = {NC_PATH};
      bins nc_cfi_redirect_recovers_to_ordered = {ORDERED_PATH};
    }
  endgroup
  frontend_ifu_nc_cfi_recovery_cg nc_cfi_recovery_cov = new;

  covergroup frontend_ifu_nc_cfi_resolution_cg with function sample(
    logic [3:0] attribute, bit taken, bit target_verified, bit call_link_verified,
    bit branch_direction_verified);
    option.per_instance = 1;
    branch_target_cp: coverpoint taken iff (attribute == 4'b0100 && target_verified) {
      bins branch_resolves_to_encoded_taken_target = {1'b1};
      bins branch_resolves_to_instruction_fallthrough = {1'b0};
    }
    branch_operand_cp: coverpoint taken iff (branch_direction_verified) {
      bins branch_operands_confirm_taken_target = {1'b1};
      bins branch_operands_confirm_not_taken_fallthrough = {1'b0};
    }
    jump_target_cp: coverpoint attribute iff (target_verified) {
      bins direct_jump_resolves_to_encoded_target = {4'b1000};
      bins direct_call_resolves_to_encoded_target = {4'b1010};
      bins indirect_jump_resolves_to_reconstructed_target = {4'b1100};
      bins indirect_call_resolves_to_reconstructed_target = {4'b1110};
      bins return_resolves_to_reconstructed_target = {4'b1101};
      bins return_and_call_resolves_to_reconstructed_target = {4'b1111};
    }
    indirect_feedback_cp: coverpoint attribute iff (attribute[3:2] == 2'd3) {
      bins indirect_jump_returns_matching_resolve_attributes = {4'b1100};
      bins indirect_call_returns_matching_resolve_attributes = {4'b1110};
      bins return_returns_matching_resolve_attributes = {4'b1101};
      bins return_and_call_return_matching_resolve_attributes = {4'b1111};
    }
    return_to_call_link_cp: coverpoint attribute iff (call_link_verified) {
      bins return_resolves_using_verified_call_link = {4'b1101};
      bins return_and_call_resolves_using_verified_call_link = {4'b1111};
    }
  endgroup
  frontend_ifu_nc_cfi_resolution_cg nc_cfi_resolution_cov = new;

  always @(posedge clock) begin : sample_nc_cfi
    entry_t older;
    entry_t predecessor;
    entry_t call_instruction;
    nc_cfi_t candidate;
    nc_direct_call_t call;
    logic [5:0] slot;
    logic [31:0] instruction;
    logic matches_nc_owner;
    logic matches_nc_decode;
    logic [64:0] lhs_operand, rhs_operand;
    logic [63:0] jalr_byte_target;
    for (int port = 0; port < 3; ++port) begin
      if (consumes_nc_cfi[port])
        pending_nc_cfi_valid[resolutions[port].ftq[5:0]] <= 1'b0;
      if (nc_cfi_resolved[port] === 1'b1)
        nc_cfi_resolution_cov.sample(resolutions[port].attribute, resolutions[port].taken,
          nc_cfi_target_verified[port] === 1'b1, nc_cfi_call_link_verified[port] === 1'b1,
          nc_cfi_branch_direction_verified[port] === 1'b1);
    end
    previous_nc_call_redirect <= !reset && matching_nc_call_redirect === 1'b1;
    if (reset || flush) begin
      pending_nc_cfi_valid <= '0;
      preceding_decode_lane <= '0;
      older_decode_lane <= '0;
      if (reset || (backend_redirect && matching_nc_call_redirect !== 1'b1) ||
          (!backend_redirect && !previous_nc_call_redirect))
        nc_direct_call <= '0;
      else nc_direct_call.awaiting_target <= 1'b1;
    end else begin
      older = older_decode_lane;
      predecessor = preceding_decode_lane;
      call = nc_direct_call;
      for (int port = 0; port < 3; ++port)
        if (consumes_nc_cfi[port] && call.valid &&
            resolutions[port].ftq == call.ftq && !nc_cfi_target_verified[port])
          call = '0;
      if (decode_ready) begin
        for (int lane = 0; lane < 8; ++lane) begin
          if (lane_valid[lane] && !$isunknown(lane_ftq[lane])) begin
            slot = lane_ftq[lane][5:0];
            candidate = pending_nc_cfi[slot];
            instruction = lane_instruction[lane];
            lhs_operand = nearby_constant_operand(older, predecessor, candidate.pc, lane_ftq[lane], instruction[19:15]);
            matches_nc_owner = pending_nc_cfi_valid[slot] && !candidate.accepted &&
              candidate.epoch == lane_ftq[lane][6] && candidate.offset == lane_offset[lane];
            matches_nc_decode = matches_nc_owner && !lane_fault[lane] &&
              candidate.payload == {lane_rvc[lane], lane_foldpc[lane], instruction};
            if (matches_nc_owner) begin
              if (matches_nc_decode) begin
                pending_nc_cfi[slot].accepted <= 1'b1;
                if (candidate.attribute[3:2] == 2'd1) begin
                  rhs_operand =
                    nearby_constant_operand(older, predecessor, candidate.pc, lane_ftq[lane], instruction[24:20]);
                  pending_nc_cfi[slot].known_branch_direction <=
                    branch_direction_from_operands(instruction, lhs_operand, rhs_operand);
                end else if (candidate.attribute[3:2] == 2'd3) begin
                  if (lhs_operand[64]) begin
                    jalr_byte_target = lhs_operand[63:0] + 64'($signed(instruction[31:20]));
                    pending_nc_cfi[slot].known_indirect_target <= 1'b1;
                    pending_nc_cfi[slot].indirect_target <= jalr_byte_target[50:1];
                  end else if (follows_accepted_lane(predecessor, candidate.pc, lane_ftq[lane]) &&
                      !predecessor.rvc &&
                      predecessor.instruction[6:0] == 7'h17 &&
                      predecessor.instruction[11:7] == instruction[19:15]) begin
                    pending_nc_cfi[slot].known_indirect_target <= 1'b1;
                    pending_nc_cfi[slot].indirect_target <= auipc_jalr_half_target(predecessor, instruction);
                  end else if (call.valid && call.awaiting_target && candidate.attribute[0] &&
                      candidate.pc == call.target && instruction[19:15] == call.link_register &&
                      lane_ftq[lane] == call.ftq + 7'd1) begin
                    pending_nc_cfi[slot].known_indirect_target <= 1'b1;
                    pending_nc_cfi[slot].indirect_target <= call.link_pc + 50'($signed(instruction[31:20]) >>> 1);
                    pending_nc_cfi[slot].reconstructed_call_link <= 1'b1;
                  end
                end
              end else pending_nc_cfi_valid[slot] <= 1'b0;
            end
            older = predecessor;
            predecessor = '0;
            predecessor.ftq = lane_ftq[lane];
            predecessor.half_pc = ftq_half_pc[slot] + {45'd0, lane_offset[lane]} -
              (lane_rvc[lane] ? 50'd0 : 50'd1);
            predecessor.rvc = lane_rvc[lane];
            predecessor.instruction = instruction;
            predecessor.valid = !lane_fault[lane] && ftq_pc_valid[slot] &&
              lane_ftq[lane][6] == ftq_flag[slot] &&
              !$isunknown({predecessor.half_pc, predecessor.rvc, instruction}) &&
              lane_foldpc[lane] == fold_half_pc(predecessor.half_pc);
            // Any intervening decode acceptance ends the straight-line witness.
            // Only the call's own redirect can re-arm it after speculation.
            call.awaiting_target = 1'b0;
            if (matches_nc_decode && candidate.attribute == 4'b1010 &&
                (instruction[11:7] inside {5'd1, 5'd5})) begin
              call_instruction = '0;
              call_instruction.half_pc = candidate.pc;
              call_instruction.instruction = instruction;
              call = {1'b1, 1'b1, lane_ftq[lane], candidate.offset, candidate.pc,
                jal_half_target(call_instruction), candidate.pc + (lane_rvc[lane] ? 50'd1 : 50'd2),
                instruction[11:7]};
            end
          end else if (lane_valid[lane] !== 1'b0) begin
            older = '0;
            predecessor = '0;
            call.awaiting_target = 1'b0;
          end
        end
        older_decode_lane <= older;
        preceding_decode_lane <= predecessor;
      end
      if (ifu_enq_fire) begin
        for (int block = 0; block < 2; ++block) begin
          if (ifu_block_valid[block] && !$isunknown(ifu_block_ftq[block])) begin
            pending_nc_cfi_valid[ifu_block_ftq[block][5:0]] <= 1'b0;
            if (ifu_block_ftq[block][5:0] == call.ftq[5:0]) call = '0;
          end
        end
        if (ifu_nc_cfi_checked && ifu_block_valid[0] &&
            !$isunknown({ifu_block_ftq[0], ifu_nc_cfi_pc, ifu_nc_cfi_offset,
              ifu_nc_cfi_payload, ifu_nc_cfi_attribute})) begin
          slot = ifu_block_ftq[0][5:0];
          pending_nc_cfi_valid[slot] <= 1'b1;
          pending_nc_cfi[slot] <= {ifu_block_ftq[0][6], 1'b0, ifu_nc_cfi_pc, ifu_nc_cfi_offset,
            ifu_nc_cfi_payload, ifu_nc_cfi_attribute, 2'b0, 1'b0, 50'd0, 1'b0};
        end
      end
      nc_direct_call <= call;
    end
  end

  wire [49:0] last_path_block_pc = last_path_entry.half_pc -
    {45'b0, last_path_entry.offset} + (last_path_entry.rvc ? 50'd0 : 50'd1);
  wire backend_redirect_matches_path = backend_redirect && backend_redirect_taken &&
    !backend_redirect_flushes_source && last_path_entry.valid && last_path_target_valid &&
    backend_redirect_ftq == last_path_entry.ftq && backend_redirect_offset == last_path_entry.offset &&
    (backend_redirect_pc == last_path_entry.half_pc || backend_redirect_pc == last_path_block_pc) &&
    backend_redirect_target == last_path_target;

  covergroup ifu_mmio_page_tail with function sample(bit next_pc_plus_2b);
    option.per_instance = 1;

    next_pc_plus_2b_cp: coverpoint next_pc_plus_2b {
      bins next_pc_plus_2b = {1'b1};
    }
  endgroup

  ifu_mmio_page_tail mmio_page_tail_cov = new;

  covergroup frontend_ifu_cfvec_lane_cg with function sample(
    bit rvc, logic [4:0] block_offset, logic [6:0] opcode, bit opcode_known,
    bit page_tail_mmio_rvc_successor, bit nc_stalled_delivery, logic [1:0] uncache_page_tail_shape);
    option.per_instance = 1;

    instr_start_cp: coverpoint rvc {
      bins rvi_start_delivered = {1'b0};
      bins rvc_start_delivered = {1'b1};
    }
    block_position_cp: coverpoint block_offset {
      bins instruction_at_cacheline_head = {[0:1]};
      bins instruction_at_cacheline_middle = {[2:29]};
      bins instruction_at_cacheline_tail = {[30:31]};
    }
    cfi_kind_cp: coverpoint opcode iff (opcode_known) {
      bins branch_opcode_delivered = {7'h63};
      bins jal_opcode_delivered = {7'h6f};
      bins non_cfi_opcode_delivered = {[7'h00:7'h62], [7'h64:7'h66],
        [7'h68:7'h6e], [7'h70:7'h7f]};
    }
    mmio_page_tail_rvc_progress_cp: coverpoint page_tail_mmio_rvc_successor {
      bins mmio_backed_next_instruction_at_page_tail_pc_plus_two = {1'b1};
    }
    uncache_page_tail_cp: coverpoint uncache_page_tail_shape {
      bins backend_accepts_page_tail_rvc_from_one_uncache_beat = {2'b01};
      bins backend_accepts_page_tail_rvi_after_two_page_uncache_assembly = {2'b10};
    }
    nc_stalled_delivery_cp: coverpoint nc_stalled_delivery {
      bins backend_accepts_nc_instruction_queued_while_decode_stalled = {1'b1};
    }
  endgroup

  covergroup frontend_ifu_cfvec_pair_cg with function sample(
    bit contiguous, bit same_line, bit preceding_rvc, bit current_rvc);
    option.per_instance = 1;

    instruction_step_cp: coverpoint preceding_rvc iff (contiguous) {
      bins rvc_step_two_bytes = {1'b1};
      bins rvi_step_four_bytes_skips_high_halfword = {1'b0};
    }
    mixed_width_contiguity_cp: coverpoint (preceding_rvc != current_rvc)
      iff (contiguous && same_line) {
      bins mixed_width_pair_has_no_gap_or_duplicate = {1'b1};
    }
  endgroup

  covergroup frontend_ifu_cfvec_path_cg with function sample(
    path_e from_path, path_e to_path, bit all_transitions);
    option.per_instance = 1;
    path_transition_cp: coverpoint {from_path, to_path} {
      bins cacheable_to_nc_at_verified_successor = {{CACHEABLE_PATH, NC_PATH}};
      bins cacheable_to_ordered_at_verified_successor = {{CACHEABLE_PATH, ORDERED_PATH}};
      bins nc_to_cacheable_at_verified_successor = {{NC_PATH, CACHEABLE_PATH}};
      bins nc_to_ordered_at_verified_successor = {{NC_PATH, ORDERED_PATH}};
    }
    path_matrix_cp: coverpoint all_transitions {
      bins all_four_verified_path_transitions_complete_between_resets = {1'b1};
    }
  endgroup

  covergroup frontend_ifu_cfvec_batch_cg with function sample(
    bit width_mix, bit two_owners, bit compressed_owner_boundary, bit contiguous_dual_delivery);
    option.per_instance = 1;

    mixed_batch_cp: coverpoint width_mix {
      bins decoded_batch_contains_rvc_and_rvi = {1'b1};
    }
    two_owner_batch_cp: coverpoint two_owners {
      bins decoded_batch_contains_two_ordered_ftq_owners = {1'b1};
    }
    compressed_boundary_cp: coverpoint (two_owners && compressed_owner_boundary) {
      bins rvc_ends_first_owner_before_second_owner = {1'b1};
    }
    mixed_two_owner_batch_cp: coverpoint (two_owners && width_mix && contiguous_dual_delivery) {
      bins contiguous_rvc_and_rvi_delivered_across_two_adjacent_ftq_owners = {1'b1};
    }
  endgroup

  covergroup frontend_ifu_nc_backpressure_batch_cg with function sample(bit recovered_multi_nc_batch);
    option.per_instance = 1;

    recovered_multi_nc_batch_cp: coverpoint recovered_multi_nc_batch {
      bins multiple_ordered_nc_instructions_delivered_after_backpressure = {1'b1};
    }
  endgroup

  frontend_ifu_cfvec_lane_cg lane_cov = new;
  frontend_ifu_cfvec_pair_cg pair_cov = new;
  frontend_ifu_cfvec_path_cg path_cov = new;
  frontend_ifu_cfvec_batch_cg batch_cov = new;
  frontend_ifu_nc_backpressure_batch_cg nc_backpressure_batch_cov = new;

  // Direct SystemVerilog points for the cfVec coverage bins. These conditions use
  // the backend cfVec valid/rvc vectors themselves and intentionally do not
  // add IBuffer acceptance, FTQ reconstruction, or payload-coherence gates.
  covergroup ifu_cfvec_bins_cg @(posedge clock);
    option.per_instance = 1;

    width_cp: coverpoint {|(lane_valid & ~lane_rvc), |(lane_valid & lane_rvc)}
      iff (observe_cfvec) {
        wildcard bins rvi_seen = {2'b1?};
        wildcard bins rvc_seen = {2'b?1};
        bins mixed_rvi_rvc_seen = {2'b11};
      }
  endgroup

  ifu_cfvec_bins_cg cfvec_bins_cov = new;

  logic step_4b;
  logic step_2b;
  logic step_mixed;
  logic rvc_start;
  logic rvi_start;
  logic rvi_high_half_suppressed;
  logic head_seen;
  logic mid_seen;
  logic tail_seen;
  logic non_cfi_seen;
  logic branch_seen;
  logic jal_seen;
  logic rvc_tail_no_resend;
  logic rvi_tail_resend;
  logic rvc_pair;
  logic rvi_pair;
  logic rvc_then_rvi;
  logic rvi_then_rvc;
  logic tail_pending_valid;
  logic tail_next_page_requested;
  logic [47:0] tail_page;

  always_ff @(posedge clock) begin
    if (reset || flush) begin
      tail_pending_valid <= 1'b0;
      tail_next_page_requested <= 1'b0;
      tail_page <= '0;
    end else if (ifu_uncache_a_fire) begin
      if (tail_pending_valid &&
          ifu_uncache_a_address == tail_page + 48'h1000)
        tail_next_page_requested <= 1'b1;
      if (ifu_uncache_a_address[11:0] == 12'hff8) begin
        tail_pending_valid <= 1'b1;
        tail_next_page_requested <= 1'b0;
        tail_page <= ifu_uncache_a_address & ~48'hfff;
      end
    end
  end

  always_comb begin : cfvec_source_conditions
    entry_t current;
    int ftq_slot;
    current = '0;
    ftq_slot = 0;
    next_observed_cfvec = last_observed_cfvec;
    next_observed_cacheable = last_observed_cacheable;
    next_cacheable_cfi_pending_entry = cacheable_cfi_pending_entry;
    next_cacheable_cfi_pending_valid = cacheable_cfi_pending_valid;
    cacheable_branch_successor_matches = 1'b0;
    cacheable_jal_successor_matches = 1'b0;
    step_4b = 1'b0;
    step_2b = 1'b0;
    step_mixed = 1'b0;
    rvc_start = 1'b0;
    rvi_start = 1'b0;
    rvi_high_half_suppressed = 1'b0;
    head_seen = 1'b0;
    mid_seen = 1'b0;
    tail_seen = 1'b0;
    non_cfi_seen = 1'b0;
    branch_seen = 1'b0;
    jal_seen = 1'b0;
    rvc_tail_no_resend = 1'b0;
    rvi_tail_resend = 1'b0;
    rvc_pair = 1'b0;
    rvi_pair = 1'b0;
    rvc_then_rvi = 1'b0;
    rvi_then_rvc = 1'b0;
    cacheable_contiguous_pair = 1'b0;
    for (int lane = 0; lane < 8; ++lane) begin
      if (lane_valid[lane] === 1'b1) begin
        rvc_start |= lane_rvc[lane] === 1'b1;
        rvi_start |= lane_rvc[lane] === 1'b0;
        case (lane_instruction[lane][6:0])
          7'h63: branch_seen = 1'b1;
          7'h6f: jal_seen = 1'b1;
          7'h67: begin end
          default: non_cfi_seen |= !$isunknown(lane_instruction[lane][6:0]);
        endcase
        if (lane_rvc[lane] === 1'b1 && ifu_uncache_delivery_verified &&
            ifu_uncache_output_pc[10:0] == 11'h7ff &&
            tail_pending_valid && !tail_next_page_requested)
          rvc_tail_no_resend = 1'b1;
        if (lane_rvc[lane] === 1'b0 && ifu_uncache_delivery_verified &&
            ifu_uncache_output_pc[10:0] == 11'h7ff &&
            tail_pending_valid && tail_next_page_requested)
          rvi_tail_resend = 1'b1;
        if (!$isunknown({lane_ftq[lane], lane_offset[lane], lane_rvc[lane], lane_foldpc[lane]})) begin
          current.ftq = lane_ftq[lane];
          ftq_slot = int'(current.ftq[5:0]);
          current.rvc = lane_rvc[lane];
          current.half_pc = ftq_half_pc[ftq_slot] + {45'b0, lane_offset[lane]} - {49'd0, !current.rvc};
          current.valid = ftq_pc_valid[ftq_slot] && current.ftq[6] == ftq_flag[ftq_slot] &&
            lane_foldpc[lane] == fold_half_pc(current.half_pc);
          current.instruction = lane_instruction[lane];
          current.path = ftq_path[ftq_slot];
          current.verified_path = ftq_verified_path[ftq_slot] === 1'b1 &&
            lane_fault[lane] === 1'b0 && !$isunknown({current.path, current.instruction});
          // Only consecutive accepted lanes can form a successor pair.
          if (decode_ready && !flush) begin
            if (current.valid && current.verified_path && current.path == CACHEABLE_PATH) begin
              if (next_cacheable_cfi_pending_valid) begin
                if (next_cacheable_cfi_pending_entry.instruction[6:0] == 7'h63)
                  cacheable_branch_successor_matches |=
                    current.half_pc == next_cacheable_cfi_pending_entry.half_pc +
                      (next_cacheable_cfi_pending_entry.rvc ? 50'd1 : 50'd2) ||
                    current.half_pc == branch_half_target(next_cacheable_cfi_pending_entry);
                else if (next_cacheable_cfi_pending_entry.instruction[6:0] == 7'h6f)
                  cacheable_jal_successor_matches |=
                    current.half_pc == jal_half_target(next_cacheable_cfi_pending_entry);
              end
              next_cacheable_cfi_pending_valid = 1'b0;
              if (current.instruction[6:0] inside {7'h63, 7'h6f}) begin
                next_cacheable_cfi_pending_entry = current;
                next_cacheable_cfi_pending_valid = 1'b1;
              end
            end else begin
              next_cacheable_cfi_pending_valid = 1'b0;
            end
          end
          if (current.valid) begin
            if (current.half_pc[4:0] <= 5'd1) head_seen = 1'b1;
            else if (current.half_pc[4:0] <= 5'd29) mid_seen = 1'b1;
            else tail_seen = 1'b1;
            if (next_observed_cfvec.valid && {1'b0, current.half_pc} ==
                {1'b0, next_observed_cfvec.half_pc} + (next_observed_cfvec.rvc ? 51'd1 : 51'd2)) begin
              step_4b |= !next_observed_cfvec.rvc;
              step_2b |= next_observed_cfvec.rvc;
              rvi_high_half_suppressed |= !next_observed_cfvec.rvc;
              step_mixed |= next_observed_cfvec.rvc != current.rvc &&
                next_observed_cfvec.half_pc[49:5] == current.half_pc[49:5];
            end
            if (decode_ready && ftq_verified_path[ftq_slot] && ftq_path[ftq_slot] == CACHEABLE_PATH) begin
              if (next_observed_cacheable.valid && next_observed_cacheable.ftq == current.ftq &&
                  next_observed_cacheable.half_pc[49:5] == current.half_pc[49:5] &&
                  current.half_pc == next_observed_cacheable.half_pc + (next_observed_cacheable.rvc ? 50'd1 : 50'd2)) begin
                cacheable_contiguous_pair = 1'b1;
                rvc_pair |= next_observed_cacheable.rvc && current.rvc;
                rvi_pair |= !next_observed_cacheable.rvc && !current.rvc;
                rvc_then_rvi |= next_observed_cacheable.rvc && !current.rvc;
                rvi_then_rvc |= !next_observed_cacheable.rvc && current.rvc;
              end
              next_observed_cacheable = current;
            end
          end
          next_observed_cfvec = current.valid ? current : '0;
        end else begin
          next_observed_cfvec = '0;
          if (decode_ready) next_cacheable_cfi_pending_valid = 1'b0;
        end
      end
    end
  end

  always_ff @(posedge clock) begin
    if (reset || flush || backend_redirect || previous_backend_redirect) begin
      cacheable_cfi_pending_entry <= '0;
      cacheable_cfi_pending_valid <= 1'b0;
    end else if (observe_cfvec) begin
      cacheable_cfi_pending_entry <= next_cacheable_cfi_pending_entry;
      cacheable_cfi_pending_valid <= next_cacheable_cfi_pending_valid;
    end
  end

  covergroup cacheable_cfi_successor_cg @(posedge clock);
    option.per_instance = 1;
    branch_next_pc_cp: coverpoint cacheable_branch_successor_matches iff (observe_cfvec) {
      bins sequential_pc_or_decoded_branch_target = {1'b1};
    }
    jal_target_cp: coverpoint cacheable_jal_successor_matches iff (observe_cfvec) {
      bins decoded_jal_target_reaches_a_successor = {1'b1};
    }
  endgroup

  cacheable_cfi_successor_cg cacheable_cfi_successor_cov = new;

  covergroup ifu_cfvec_shape_cg @(posedge clock);
    option.per_instance = 1;
    step_cp: coverpoint {step_4b, step_2b, step_mixed}
      iff (observe_cfvec) {
      wildcard bins step_4b_rvi = {3'b1??};
      wildcard bins step_2b_rvc = {3'b?1?};
      wildcard bins mixed_no_gap_no_dup = {3'b??1};
    }
    boundary_cp: coverpoint {rvc_start, rvi_start,
                                    rvi_high_half_suppressed} iff (observe_cfvec) {
      bins rvc_start = {3'b100, 3'b101, 3'b110, 3'b111};
      bins rvi_start = {3'b010, 3'b011, 3'b110, 3'b111};
      bins rvi_high_half_suppressed = {3'b001, 3'b011, 3'b101, 3'b111};
    }
    position_cp: coverpoint {head_seen, mid_seen, tail_seen}
      iff (observe_cfvec) {
      bins head = {3'b100, 3'b110, 3'b101, 3'b111};
      bins mid = {3'b010, 3'b110, 3'b011, 3'b111};
      bins tail = {3'b001, 3'b101, 3'b011, 3'b111};
    }
    cfi_cp: coverpoint {non_cfi_seen, branch_seen, jal_seen}
      iff (observe_cfvec) {
      bins non_cfi = {3'b100, 3'b110, 3'b101, 3'b111};
      bins branch = {3'b010, 3'b110, 3'b011, 3'b111};
      bins jal = {3'b001, 3'b101, 3'b011, 3'b111};
    }
    page_tail_cp: coverpoint {rvc_tail_no_resend, rvi_tail_resend}
      iff (!reset) {
      bins rvc_tail_no_resend_before_delivery = {2'b10};
      bins rvi_tail_resend_next_page = {2'b01};
    }
    backend_recovery_cp: coverpoint
      (cacheable_backend_blocked && cacheable_contiguous_pair) iff (observe_cfvec) {
      bins backend_recovery_multi_instr = {1'b1};
    }
  endgroup

  ifu_cfvec_shape_cg cfvec_shape_cov = new;

  covergroup ifu_cfvec_delivery_cg @(posedge clock);
    option.per_instance = 1;
    rvc_pair_cp: coverpoint rvc_pair iff (observe_cfvec) {
      bins same_cacheline_multi_rvc = {1'b1};
    }
    rvi_pair_cp: coverpoint rvi_pair iff (observe_cfvec) {
      bins same_cacheline_multi_rvi = {1'b1};
    }
    rvc_then_rvi_cp: coverpoint rvc_then_rvi iff (observe_cfvec) {
      bins rvc_then_rvi = {1'b1};
    }
    rvi_then_rvc_cp: coverpoint rvi_then_rvc iff (observe_cfvec) {
      bins rvi_then_rvc = {1'b1};
    }
  endgroup

  ifu_cfvec_delivery_cg cfvec_delivery_cov = new;

  always @(posedge clock) begin : sample_cfvec
    entry_t previous;
    entry_t current;
    entry_t path_previous;
    logic path_target_valid;
    logic [49:0] path_target;
    logic awaiting_jump_target;
    logic path_lane_continues;
    logic path_pc_follows;
    path_transitions_t transitions;
    logic seen_rvc;
    logic seen_rvi;
    logic [6:0] first_ftq;
    logic [6:0] second_ftq;
    logic seen_first;
    logic seen_second;
    logic additional_owner;
    logic incomplete_batch;
    logic compressed_boundary;
    logic batch_pc_contiguous;
    logic batch_pc_ordered;
    logic [5:0] ftq_slot;
    logic [49:0] sequential_pc;
    logic contiguous;
    logic same_line;
    logic page_tail_pending;
    logic page_tail_mmio_rvc_successor;
    logic [49:0] page_tail_pc;
    logic [6:0] page_tail_ftq;
    logic uncache_delivery_matches;
    logic mmio_delivery_matches;
    logic [63:0] mmio_deliveries;
    logic [63:0][1:0] uncache_page_tail_deliveries;
    logic [1:0] uncache_page_tail_shape;
    logic nc_stalled_delivery_matches;
    logic [63:0] nc_stalled_deliveries;
    logic first_nc_recovery_lane;
    logic all_batch_lanes_nc;
    logic [3:0] batch_lane_count;

    matched_backend_redirect <= !reset && backend_redirect_matches_path === 1'b1;
    if (reset) nc_recovery_state <= NO_NC_RECOVERY;
    else if (backend_redirect) begin
      nc_recovery_state <= verified_nc_redirect === 1'b1 ? WAIT_NC_FLUSH : NO_NC_RECOVERY;
      nc_recovery_source <= backend_redirect_ftq;
      nc_recovery_target <= backend_redirect_target;
      nc_recovery_taken <= backend_redirect_taken;
      nc_recovery_attribute <= backend_redirect_cfi[3:0];
      nc_redirect_applied <= ftq_backend_redirect ==
        {1'b1, backend_redirect_ftq, (backend_redirect_ftq + 7'd1), backend_redirect_target};
    end else if (nc_recovery_state == WAIT_NC_FLUSH) begin
      nc_recovery_state <= flush &&
        (nc_redirect_applied || ftq_backend_redirect == {1'b1, nc_recovery_source, nc_recovery_restart,
          nc_recovery_target}) ? WAIT_NC_TARGET : NO_NC_RECOVERY;
    end else if (flush || (nc_recovery_state == WAIT_NC_TARGET && decode_ready && lane_valid !== '0))
      nc_recovery_state <= NO_NC_RECOVERY;

    if (reset || flush) begin
      ftq_pc_valid <= '0;
      ftq_dual_first <= '0;
      ftq_dual_second <= '0;
      last_accepted <= '0;
      page_tail_mmio_rvc_pending <= 1'b0;
      ftq_mmio_delivery_valid <= '0;
      ftq_nc_stalled_delivery_valid <= '0;
      ftq_uncache_page_tail_delivery <= '0;
      // The Frontend registers the backend redirect before flushing IBuffer.
      if (reset || (backend_redirect && backend_redirect_matches_path !== 1'b1) ||
          (!backend_redirect && matched_backend_redirect !== 1'b1)) begin
        last_path_entry <= '0;
        last_path_target_valid <= 1'b0;
      end
      if (reset) witnessed_transitions <= '0;
    end else begin
      mmio_deliveries = ftq_mmio_delivery_valid;
      nc_stalled_deliveries = ftq_nc_stalled_delivery_valid;
      uncache_page_tail_deliveries = ftq_uncache_page_tail_delivery;
      page_tail_pending = page_tail_mmio_rvc_pending && !ifu_flush;
      page_tail_pc = page_tail_mmio_rvc_pc;
      page_tail_ftq = page_tail_mmio_rvc_ftq;

      if (!decode_ready) begin
        last_accepted.valid <= 1'b0;
      end else begin
        previous = last_accepted;
        path_previous = last_path_entry;
        path_target_valid = last_path_target_valid;
        path_target = last_path_target;
        transitions = witnessed_transitions;
        seen_rvc = 1'b0;
        seen_rvi = 1'b0;
        seen_first = 1'b0;
        seen_second = 1'b0;
        additional_owner = 1'b0;
        incomplete_batch = $isunknown(lane_valid);
        compressed_boundary = 1'b0;
        batch_pc_contiguous = 1'b1;
        batch_pc_ordered = 1'b1;
        all_batch_lanes_nc = 1'b1;
        batch_lane_count = '0;
        first_nc_recovery_lane = nc_recovery_state == WAIT_NC_TARGET && !backend_redirect;
        for (int lane = 0; lane < 8; ++lane) begin
          awaiting_jump_target = path_previous.valid && path_target_valid &&
            (path_previous.instruction[6:0] inside {7'h67, 7'h6f});
          if (lane_valid[lane]) begin
            batch_lane_count = batch_lane_count + 1'b1;
            ftq_slot = lane_ftq[lane][5:0];
            current.ftq = lane_ftq[lane];
            current.offset = lane_offset[lane];
            current.path = lane_fault[lane] === 1'b0 ? ftq_path[ftq_slot] : OTHER_PATH;
            current.verified_path = ftq_verified_path[ftq_slot] === 1'b1 &&
              current.path != OTHER_PATH && !$isunknown({current.path, lane_instruction[lane]});
            current.rvc = lane_rvc[lane];
            current.half_pc = ftq_half_pc[ftq_slot] + {45'b0, lane_offset[lane]} -
              (current.rvc ? 50'd0 : 50'd1);
            current.instruction = lane_instruction[lane];
            current.valid = ftq_pc_valid[ftq_slot] &&
              current.ftq[6] == ftq_flag[ftq_slot] &&
              !$isunknown({current.ftq, current.rvc, current.half_pc, lane_foldpc[lane]}) &&
              lane_foldpc[lane] == fold_half_pc(current.half_pc);
            if (current.valid !== 1'b1 || current.verified_path !== 1'b1 ||
                current.path != NC_PATH || lane_fault[lane] !== 1'b0)
              all_batch_lanes_nc = 1'b0;
            if (first_nc_recovery_lane && current.valid &&
                (current.verified_path || (current.path == CACHEABLE_PATH &&
                  ftq_dual_first[ftq_slot] && !$isunknown(current.instruction))) &&
                current.ftq == nc_recovery_restart && current.half_pc == nc_recovery_target)
              nc_cfi_recovery_cov.sample(nc_recovery_attribute, nc_recovery_taken, current.path);
            uncache_delivery_matches = current.valid === 1'b1 && lane_fault[lane] === 1'b0 &&
              ftq_uncache_delivered_payload[ftq_slot] ==
                {current.offset, current.rvc, lane_foldpc[lane], current.instruction};
            mmio_delivery_matches = mmio_deliveries[ftq_slot] && uncache_delivery_matches;
            nc_stalled_delivery_matches = nc_stalled_deliveries[ftq_slot] && uncache_delivery_matches &&
              current.path == NC_PATH;
            uncache_page_tail_shape = (uncache_delivery_matches && (&current.half_pc[10:0])) === 1'b1
              ? uncache_page_tail_deliveries[ftq_slot] : 2'b00;
            if (current.ftq[6] == ftq_flag[ftq_slot]) begin
              mmio_deliveries[ftq_slot] = 1'b0;
              nc_stalled_deliveries[ftq_slot] = 1'b0;
              uncache_page_tail_deliveries[ftq_slot] = '0;
            end
            if (current.valid !== 1'b1) incomplete_batch = 1'b1;
            path_lane_continues = !awaiting_jump_target ||
              (current.valid === 1'b1 && current.half_pc == path_target);
            if (current.valid) begin
              sequential_pc = previous.half_pc + (previous.rvc ? 50'd1 : 50'd2);
              page_tail_mmio_rvc_successor = page_tail_pending &&
                mmio_delivery_matches === 1'b1 &&
                current.half_pc == page_tail_pc + 50'd1;
              lane_cov.sample(current.rvc, current.half_pc[4:0], current.instruction[6:0],
                !lane_fault[lane] && !$isunknown(current.instruction),
                page_tail_mmio_rvc_successor,
                nc_stalled_delivery_matches === 1'b1, uncache_page_tail_shape);
              mmio_page_tail_cov.sample(page_tail_mmio_rvc_successor);
              seen_rvc |= current.rvc;
              seen_rvi |= !current.rvc;
              batch_pc_contiguous &= lane_fault[lane] === 1'b0;
              if (lane != 0) begin
                batch_pc_contiguous &= lane_valid[lane - 1] && previous.valid && current.half_pc == sequential_pc;
                batch_pc_ordered &= lane_valid[lane - 1] && previous.valid &&
                  (previous.ftq == current.ftq ? current.half_pc == sequential_pc :
                    current.half_pc == ftq_half_pc[ftq_slot] ||
                    (!current.rvc && current.half_pc + 50'd1 == ftq_half_pc[ftq_slot]));
              end
              if (!seen_first) begin
                seen_first = 1'b1;
                first_ftq = current.ftq;
              end else if (!seen_second && current.ftq != first_ftq) begin
                seen_second = 1'b1;
                second_ftq = current.ftq;
                compressed_boundary = previous.valid && previous.ftq == first_ftq && previous.rvc;
              end else if (seen_second && current.ftq != second_ftq) begin
                additional_owner = 1'b1;
              end

              if (previous.valid) begin
                contiguous = sequential_pc == current.half_pc;
                same_line = previous.half_pc[49:5] == current.half_pc[49:5];
                pair_cov.sample(contiguous, same_line, previous.rvc, current.rvc);
              end
            end

            // Keep an accepted jump as the source while speculative lanes
            // precede its target or a matching backend redirect.
            if (current.valid && path_lane_continues) begin
              path_pc_follows = current.half_pc ==
                path_previous.half_pc + (path_previous.rvc ? 50'd1 : 50'd2);
              if (path_previous.instruction[6:0] inside {7'h67, 7'h6f}) path_pc_follows = 1'b0;
              if (path_target_valid && current.half_pc == path_target) path_pc_follows = 1'b1;
              if (path_previous.valid && path_previous.verified_path && current.verified_path &&
                  path_previous.ftq != current.ftq && path_pc_follows &&
                  path_previous.path != ORDERED_PATH && path_previous.path != current.path) begin
                case ({path_previous.path, current.path})
                  {CACHEABLE_PATH, NC_PATH}: transitions.cacheable_to_nc = 1'b1;
                  {CACHEABLE_PATH, ORDERED_PATH}: transitions.cacheable_to_ordered = 1'b1;
                  {NC_PATH, CACHEABLE_PATH}: transitions.nc_to_cacheable = 1'b1;
                  {NC_PATH, ORDERED_PATH}: transitions.nc_to_ordered = 1'b1;
                  default: begin end
                endcase
                path_cov.sample(path_previous.path, current.path, &transitions);
              end
              path_target_valid = 1'b0;
              if (current.verified_path) begin
                case (current.instruction[6:0])
                  7'h63: begin
                    path_target_valid = 1'b1;
                    path_target = branch_half_target(current);
                  end
                  7'h6f: begin
                    path_target_valid = 1'b1;
                    path_target = jal_half_target(current);
                  end
                  7'h67: if (path_previous.valid && path_previous.verified_path && path_pc_follows &&
                      path_previous.instruction[6:0] == 7'h17 &&
                      path_previous.instruction[11:7] != 5'd0 &&
                      path_previous.instruction[11:7] == current.instruction[19:15] &&
                      current.instruction[14:12] == 3'b0) begin
                    path_target_valid = 1'b1;
                    path_target = auipc_jalr_half_target(path_previous, current.instruction);
                  end
                  default: begin end
                endcase
              end
            end
            if (path_lane_continues) begin
              path_previous = current.valid === 1'b1 ? current : '0;
              if (!path_previous.valid) path_target_valid = 1'b0;
            end
            page_tail_pending = mmio_delivery_matches === 1'b1 && current.rvc && (&current.half_pc[10:0]);
            if (page_tail_pending) begin
              page_tail_pc = current.half_pc;
              page_tail_ftq = current.ftq;
            end
            previous = current.valid === 1'b1 ? current : '0;
          end else if (lane_valid[lane] !== 1'b0) begin
            previous = '0;
            if (!awaiting_jump_target) begin
              path_previous = '0;
              path_target_valid = 1'b0;
            end
            page_tail_pending = 1'b0;
          end
          if (lane_valid[lane] !== 1'b0) first_nc_recovery_lane = 1'b0;
        end
        last_accepted <= previous;
        last_path_entry <= path_previous;
        last_path_target <= path_target;
        last_path_target_valid <= path_target_valid;
        witnessed_transitions <= transitions;
        if (seen_first && !incomplete_batch) batch_cov.sample(seen_rvc && seen_rvi,
          seen_second && !additional_owner && batch_pc_ordered && second_ftq == first_ftq + 7'd1 &&
            ftq_dual_first[first_ftq[5:0]] && ftq_dual_second[second_ftq[5:0]],
          compressed_boundary, batch_pc_contiguous);
        nc_backpressure_batch_cov.sample(!flush && decode_backpressure_cycles != 3'd0 &&
          batch_lane_count >= 4'd2 && all_batch_lanes_nc && batch_pc_ordered &&
          batch_pc_contiguous && !incomplete_batch);
      end
      if (ifu_enq_fire) begin
        for (int block = 0; block < 2; ++block) begin
          if (ifu_block_valid[block] && !$isunknown({ifu_block_ftq[block], ifu_block_pc[block]})) begin
            ftq_slot = ifu_block_ftq[block][5:0];
            ftq_pc_valid[ftq_slot] <= 1'b1;
            ftq_flag[ftq_slot] <= ifu_block_ftq[block][6];
            ftq_dual_first[ftq_slot] <= block == 0 && ifu_dual_owner_delivery;
            ftq_dual_second[ftq_slot] <= block == 1 && ifu_dual_owner_delivery;
            ftq_verified_path[ftq_slot] <= ifu_block_valid == 2'b01 && !ifu_has_saved_half &&
              (ifu_cacheable || ifu_uncache_delivery_verified);
            mmio_deliveries[ftq_slot] = block == 0 && ifu_block_valid == 2'b01 &&
              ifu_mmio_backed_sequential_delivery === 1'b1 && !$isunknown(ifu_uncache_delivered_payload);
            nc_stalled_deliveries[ftq_slot] = block == 0 && ifu_block_valid == 2'b01 &&
              ifu_nc_delivery_while_backend_stalled === 1'b1 && !$isunknown(ifu_uncache_delivered_payload);
            uncache_page_tail_deliveries[ftq_slot] = block == 0 && ifu_block_valid == 2'b01 &&
              $onehot(ifu_uncache_page_tail_delivery) &&
              !$isunknown({ifu_uncache_delivered_payload, ifu_uncache_page_tail_delivery})
              ? ifu_uncache_page_tail_delivery : 2'b00;
            if (mmio_deliveries[ftq_slot] || nc_stalled_deliveries[ftq_slot] ||
                (|uncache_page_tail_deliveries[ftq_slot]))
              ftq_uncache_delivered_payload[ftq_slot] <= ifu_uncache_delivered_payload;
            if (page_tail_pending && ifu_block_ftq[block][5:0] == page_tail_ftq[5:0])
              page_tail_pending = 1'b0;
            ftq_half_pc[ftq_slot] <= ifu_block_pc[block];
            ftq_path[ftq_slot] <= ifu_cacheable ? CACHEABLE_PATH :
              ifu_nc ? NC_PATH : ifu_ordered ? ORDERED_PATH : OTHER_PATH;
          end
        end
      end
      ftq_mmio_delivery_valid <= mmio_deliveries;
      ftq_nc_stalled_delivery_valid <= nc_stalled_deliveries;
      ftq_uncache_page_tail_delivery <= uncache_page_tail_deliveries;
      page_tail_mmio_rvc_pending <= page_tail_pending && !ifu_flush;
      page_tail_mmio_rvc_pc <= page_tail_pc;
      page_tail_mmio_rvc_ftq <= page_tail_ftq;
    end
  end
endmodule

module frontend_ifu_cacheable_cfi_funcov (
  input logic clock,
  input logic reset,
  input logic ibuffer_flush,
  input logic queue_verified,
  input logic [7:0] decode_accepts,
  input logic [7:0][128:0] decode_receipts,
  input logic ftq_pc_write,
  input logic [5:0] ftq_pc_write_index,
  input logic backend_redirect,
  input logic backend_control_redirect,
  input logic [1:0] backend_branch_type,
  input logic backend_taken,
  input logic [62:0] backend_source,
  input logic [49:0] backend_target,
  input logic checker_redirect,
  input logic checked_jal_correction,
  input logic [62:0] checker_source,
  input logic [49:0] checker_target,
  input logic ftq_redirect,
  input logic ftq_redirect_from_backend,
  input logic [11:0] ftq_redirect_cfi,
  input logic [6:0] ftq_restart,
  input logic [49:0] ftq_target,
  input logic [31:0] fetch_generation,
  input logic ifu_accept,
  input logic [56:0] ifu_owner
);
  typedef enum logic [1:0] {NO_CFI, BRANCH, JAL} cfi_e;
  typedef enum logic [1:0] {NO_REPAIR, BACKEND_BRANCH, BACKEND_JAL, CHECKER_JAL} repair_e;

  typedef struct packed {
    logic [49:0] pc;
    logic [6:0] ftq;
    logic [4:0] offset;
    logic rvc;
  } instruction_id_t;

  typedef struct packed {
    logic [31:0] generation;
    logic cacheable;
    instruction_id_t id;
    logic [31:0] instruction;
    logic predicted_taken;
  } receipt_t;

  typedef struct packed {
    repair_e kind;
    instruction_id_t source;
    logic [49:0] target;
    logic [31:0] generation;
    logic source_accepted;
    logic applied;
    logic flushed;
    logic fetched;
  } repair_t;

  function automatic cfi_e cfi_kind(input receipt_t receipt);
    if (receipt.cacheable !== 1'b1) return NO_CFI;
    case (receipt.instruction[6:0])
      7'h63: return BRANCH;
      7'h6f: return JAL;
      default: return NO_CFI;
    endcase
  endfunction

  function automatic logic [49:0] next_pc(input receipt_t receipt, input logic taken);
    logic signed [11:0] branch_offset;
    logic signed [19:0] jal_offset;
    branch_offset = {receipt.instruction[31], receipt.instruction[7],
      receipt.instruction[30:25], receipt.instruction[11:8]};
    jal_offset = {receipt.instruction[31], receipt.instruction[19:12],
      receipt.instruction[20], receipt.instruction[30:21]};
    return receipt.id.pc + (!taken ? (receipt.id.rvc ? 50'd1 : 50'd2) :
      cfi_kind(receipt) == JAL ? 50'(jal_offset) : 50'(branch_offset));
  endfunction

  function automatic logic is_checker_source(input receipt_t receipt,
      input instruction_id_t source, input logic [49:0] target);
    return cfi_kind(receipt) == JAL && receipt.id == source &&
      receipt.predicted_taken === 1'b0 && next_pc(receipt, 1'b1) == target;
  endfunction

  receipt_t [7:0] receipts;
  assign receipts = decode_receipts;
  logic [63:0][31:0] history_valid;
  receipt_t accepted_cfi[64][32];
  receipt_t last_accepted, preceding_after;
  repair_t repair, repair_after;
  logic [2:0] predicted_successors;
  repair_e completed_repair;

  wire instruction_id_t backend_id = backend_source;
  wire instruction_id_t checker_id = checker_source;
  wire receipt_t backend_receipt = accepted_cfi[backend_id.ftq[5:0]][backend_id.offset];
  wire cfi_e backend_kind = cfi_kind(backend_receipt);
  wire backend_source_matches = backend_control_redirect &&
    !$isunknown({backend_id, backend_target, backend_taken, backend_branch_type}) &&
    (!ftq_pc_write || ftq_pc_write_index != backend_id.ftq[5:0]) &&
    history_valid[backend_id.ftq[5:0]][backend_id.offset] && backend_receipt.id == backend_id &&
    backend_branch_type == backend_kind && (backend_kind == BRANCH || (backend_kind == JAL && backend_taken)) &&
    backend_target == next_pc(backend_receipt, backend_taken);

  always_comb begin : track_direct_successors
    receipt_t previous, current;
    cfi_e previous_kind;
    logic [6:0] target_ftq, distance_from_source;
    logic pending_backend, was_repairing;
    previous = last_accepted;
    current = '0;
    previous_kind = NO_CFI;
    distance_from_source = '0;
    predicted_successors = '0;
    completed_repair = NO_REPAIR;
    repair_after = repair;
    was_repairing = repair.kind != NO_REPAIR || backend_redirect || checker_redirect || ftq_redirect;

    if (backend_redirect) begin
      repair_after = '0;
      if (backend_source_matches === 1'b1)
        repair_after = {backend_kind == BRANCH ? BACKEND_BRANCH : BACKEND_JAL,
          backend_id, backend_target, 32'b0, 1'b1, 3'b000};
    end else if (checker_redirect) begin
      repair_after = '0;
      if (checked_jal_correction === 1'b1 && !$isunknown({checker_id, checker_target}))
        repair_after = {CHECKER_JAL, checker_id, checker_target, 32'b0,
          is_checker_source(last_accepted, checker_id, checker_target) === 1'b1, 3'b000};
    end

    pending_backend = repair_after.kind inside {BACKEND_BRANCH, BACKEND_JAL};
    target_ftq = repair_after.source.ftq + 7'd1;
    if ($isunknown({backend_redirect, checker_redirect, ftq_redirect, ibuffer_flush, ifu_accept}))
      repair_after.kind = NO_REPAIR;
    if (repair_after.kind != NO_REPAIR) begin
      if (ftq_redirect) begin
        if (!repair_after.applied && !$isunknown(fetch_generation) &&
            {ftq_redirect_from_backend, ftq_redirect_cfi, ftq_restart, ftq_target} ===
            {pending_backend, repair_after.source.ftq, repair_after.source.offset, target_ftq, repair_after.target}) begin
          repair_after.applied = 1'b1;
          repair_after.generation = fetch_generation + 32'd1;
        end else repair_after.kind = NO_REPAIR;
      end
      if (ibuffer_flush && !backend_redirect) begin
        if (pending_backend && !repair_after.flushed) repair_after.flushed = 1'b1;
        else repair_after.kind = NO_REPAIR;
      end
      if (repair_after.applied && !repair_after.fetched && ifu_accept) begin
        if (ifu_owner === {target_ftq, repair_after.target}) repair_after.fetched = 1'b1;
        else repair_after.kind = NO_REPAIR;
      end
    end

    if (ibuffer_flush || backend_redirect || queue_verified !== 1'b1) begin
      previous = '0;
      if (!ibuffer_flush && !backend_redirect && queue_verified !== 1'b1) repair_after.kind = NO_REPAIR;
    end else begin
      for (int lane = 0; lane < 8; ++lane) begin
        if (decode_accepts[lane]) begin
          current = receipts[lane];
          previous_kind = cfi_kind(previous);
          if (!was_repairing && current.cacheable && previous_kind != NO_CFI &&
              current.generation == previous.generation &&
              current.id.pc == next_pc(previous, previous.predicted_taken) &&
              (current.id.ftq == previous.id.ftq + 7'd1 ||
               (!previous.predicted_taken && current.id.ftq == previous.id.ftq))) begin
            if (previous_kind == BRANCH) predicted_successors[{1'b0, previous.predicted_taken}] = 1'b1;
            if (previous_kind == JAL && previous.predicted_taken) predicted_successors[2] = 1'b1;
          end

          if (repair_after.kind != NO_REPAIR) begin
            if (repair_after.source_accepted) begin
              if (repair_after.fetched && (!pending_backend || repair_after.flushed) &&
                  current.cacheable && {current.generation, current.id.ftq, current.id.pc} ===
                    {repair_after.generation, target_ftq, repair_after.target})
                completed_repair = repair_after.kind;
              repair_after.kind = NO_REPAIR;
            end else if (is_checker_source(current, repair_after.source, repair_after.target) === 1'b1) begin
              repair_after.source_accepted = 1'b1;
            end else begin
              distance_from_source = current.id.ftq - repair_after.source.ftq;
              if ($isunknown({current.id.ftq, current.id.offset}) ||
                  (distance_from_source inside {[7'd1:7'd64]}) ||
                  (distance_from_source == 7'd0 && current.id.offset >= repair_after.source.offset))
                repair_after.kind = NO_REPAIR;
            end
          end
          if (completed_repair != NO_REPAIR && current.generation !== repair_after.generation)
            completed_repair = NO_REPAIR;
          previous = current;
        end
      end
    end
    preceding_after = ftq_redirect ? '0 : previous;
  end

  always_ff @(posedge clock) begin
    if (reset) begin
      repair <= '0;
      last_accepted <= '0;
    end else begin
      repair <= repair_after;
      last_accepted <= preceding_after;
    end
    if (reset || ibuffer_flush || backend_redirect || queue_verified !== 1'b1) history_valid <= '0;
    else begin
      for (int lane = 0; lane < 8; ++lane) begin
        if (decode_accepts[lane] && cfi_kind(receipts[lane]) != NO_CFI) begin
          accepted_cfi[receipts[lane].id.ftq[5:0]][receipts[lane].id.offset] <= receipts[lane];
          history_valid[receipts[lane].id.ftq[5:0]][receipts[lane].id.offset] <= 1'b1;
        end
      end
      if (ftq_pc_write) history_valid[ftq_pc_write_index] <= '0;
    end
  end

  covergroup frontend_ifu_cacheable_cfi_cg @(posedge clock);
    option.per_instance = 1;
    prediction_cp: coverpoint predicted_successors iff (!reset) {
      wildcard bins branch_fallthrough_follows_not_taken_prediction = {3'b??1};
      wildcard bins branch_target_follows_taken_prediction = {3'b?1?};
      wildcard bins jal_target_follows_taken_prediction = {3'b1??};
    }
    repair_cp: coverpoint completed_repair iff (!reset) {
      bins backend_branch_redirect_fetches_and_delivers_first_target = {BACKEND_BRANCH};
      bins backend_jal_redirect_fetches_and_delivers_first_target = {BACKEND_JAL};
      bins checker_jal_redirect_fetches_and_delivers_first_target = {CHECKER_JAL};
    }
  endgroup

  frontend_ifu_cacheable_cfi_cg direct_cfi_cov = new;
endmodule
