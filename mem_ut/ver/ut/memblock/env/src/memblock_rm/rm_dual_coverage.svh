// 双生产 RM 的被动统计。每张主表最多保留每 UID 一条身份记录。
typedef struct packed {
    int unsigned op_class, epoch;
    memblock_rob_key_t rob;
    bit seen, replayed, uncache_store;
} dual_identity_t;
typedef struct packed {
    int unsigned loads, qualified_loads;
    longint unsigned bytes_seen, distinct_bytes, same_bytes, unknown_bytes;
    memblock_uid_t last_load, last_qualified;
} dual_direction_t;
local dual_identity_t dual_id[memblock_uid_t];
local int unsigned atomic_to_vector_bytes, zero_to_vector_bytes;
local dual_direction_t dual_hits[2]; // 0 向量写标量读，1 标量写向量读
local int unsigned dual_types[string], dual_faults[string];
local int unsigned dual_expected_scalar, dual_expected_vector, dual_checked_scalar, dual_checked_vector;
local int unsigned dual_reentered, dual_replayed, dual_masked;

// 两个 RM 的比较回调顺序独立。按物理字节和 UID 配对，命中首条四指令链后释放候选。
typedef struct packed {
    memblock_uid_t writer, reader;
    int unsigned position, offset;
    byte unsigned original, want, got;
    bit vector_load;
} dual_sample_t;
typedef bit [47:0] dual_pa_t;
local dual_sample_t dual_candidates[dual_pa_t][$];
local bit dual_chain_found;

local function string dual_sample_text(input dual_pa_t pa, input dual_sample_t hit);
    return $sformatf(
        "dir=%s writer=%0d w_epoch=%0d w_rob=%h reader=%0d r_epoch=%0d r_rob=%h pa=%h position=%0d offset=%0d initial=%02h expected=%02h actual=%02h",
        hit.vector_load?"S2V":"V2S",hit.writer,dual_id[hit.writer].epoch,dual_id[hit.writer].rob,
        hit.reader,dual_id[hit.reader].epoch,dual_id[hit.reader].rob,pa,hit.position,hit.offset,
        hit.original,hit.want,hit.got);
endfunction

local function void dual_track_chain(input dual_pa_t pa, input dual_sample_t hit);
    dual_sample_t first_pair, second_pair;
    if (dual_chain_found) return;
    if (!dual_candidates.exists(pa)) dual_candidates[pa]={};
    for (int i=0;i<dual_candidates[pa].size();i++) begin
        if (dual_candidates[pa][i].vector_load==hit.vector_load) continue;
        first_pair=hit.vector_load ? hit : dual_candidates[pa][i];
        second_pair=hit.vector_load ? dual_candidates[pa][i] : hit;
        if (first_pair.reader>=second_pair.writer || first_pair.want==second_pair.want) continue;
        if (first_pair.original!=second_pair.original) begin
            `uvm_error("RM_DUAL_COVERAGE","同一 PA 的初始镜像发生变化")
            return;
        end
        `uvm_info("RM_DUAL_CHAIN",dual_sample_text(pa,first_pair),UVM_NONE)
        `uvm_info("RM_DUAL_CHAIN",dual_sample_text(pa,second_pair),UVM_NONE)
        dual_chain_found=1;
        break;
    end
    if (dual_chain_found) dual_candidates.delete();
    else dual_candidates[pa].push_back(hit);
endfunction

// 统计分母取已发布的主表，分子来自各自正式比较。
function void dual_expect(input int unsigned op_class);
    case (op_class)
        MEMBLOCK_OP_CLASS_INT_LOAD, MEMBLOCK_OP_CLASS_FP_LOAD, MEMBLOCK_OP_CLASS_STORE,
        MEMBLOCK_OP_CLASS_AMO, MEMBLOCK_OP_CLASS_CBO:
            dual_expected_scalar++;
        MEMBLOCK_OP_CLASS_V_LOAD, MEMBLOCK_OP_CLASS_V_STORE: dual_expected_vector++;
        default: return;
    endcase
endfunction

local function void dual_capture_identity(input memblock_commit_event_t ev, input int unsigned op_class);
    if (ev.uid>=observer_main_count || dual_id.exists(ev.uid)) begin
        `uvm_error("RM_DUAL_COVERAGE",$sformatf("duplicate/out-of-range commit uid=%0d",ev.uid))
        return;
    end
    dual_id[ev.uid]='{op_class,ev.dynamic_epoch,ev.rob_key,1'b0,ev.replay_seq!=0,1'b0};
endfunction

function void dual_compared(input memblock_uid_t uid, input int unsigned epoch,
    input memblock_rob_key_t rob, input string op, input bit is_vector, fault, masked);
    if (!dual_id.exists(uid) || dual_id[uid].seen || dual_id[uid].epoch!=epoch ||
        dual_id[uid].rob!=rob || is_vector!=(dual_id[uid].op_class inside
            {MEMBLOCK_OP_CLASS_V_LOAD,MEMBLOCK_OP_CLASS_V_STORE})) begin
        `uvm_error("RM_DUAL_COVERAGE",$sformatf("invalid comparison uid=%0d epoch=%0d ROB=%h",uid,epoch,rob))
        return;
    end
    dual_id[uid].seen=1;
    if (is_vector) dual_checked_vector++;
    else dual_checked_scalar++;
    dual_types[op]++;
    if (fault) dual_faults[op]++;
    if (epoch!=0) dual_reentered++;
    if (dual_id[uid].replayed) dual_replayed++;
    if (masked) dual_masked++;
endfunction

// 只统计已比较的有效内存字节。初始镜像缺失或等值时保留命中数，区分度单列。
function void dual_load_source(input bit vector_load, input memblock_uid_t writer, reader,
    input bit [47:0] pa, input byte unsigned want, got, input int unsigned position, offset);
    memblock_rm_readonly_api::memory_read_view_t backing;
    memblock_rm_readonly_api::mem_line_mask_t mask;
    dual_direction_t counts;
    dual_sample_t hit;
    if (writer>=reader || !dual_id.exists(writer) || !dual_id.exists(reader) ||
        !dual_id[reader].seen || want!=got ||
        (vector_load && dual_id[reader].op_class!=MEMBLOCK_OP_CLASS_V_LOAD) ||
        (!vector_load && !(dual_id[reader].op_class inside
            {MEMBLOCK_OP_CLASS_INT_LOAD,MEMBLOCK_OP_CLASS_FP_LOAD})) ||
        !(dual_id[writer].op_class inside {MEMBLOCK_OP_CLASS_STORE,MEMBLOCK_OP_CLASS_V_STORE,
            MEMBLOCK_OP_CLASS_AMO,MEMBLOCK_OP_CLASS_CBO})) begin
        `uvm_error("RM_DUAL_COVERAGE",$sformatf("invalid producer writer=%0d reader=%0d PA=%h",writer,reader,pa))
        return;
    end
    if (vector_load && dual_id[writer].op_class==MEMBLOCK_OP_CLASS_V_STORE) return;
    if (!vector_load && dual_id[writer].op_class!=MEMBLOCK_OP_CLASS_V_STORE) begin
        `uvm_error("RM_DUAL_COVERAGE","scalar Load vector tag points to a scalar writer")
        return;
    end
    // 专项生产者单独对账，普通 Store 四指令链仍只接受普通读写。
    if (dual_id[writer].op_class inside {MEMBLOCK_OP_CLASS_AMO,MEMBLOCK_OP_CLASS_CBO}) begin
        if (!dual_id[writer].seen)
            `uvm_error("RM_DUAL_COVERAGE","向量 Load 引用了未比较的 AMO/CBO")
        else if (dual_id[writer].op_class==MEMBLOCK_OP_CLASS_AMO) atomic_to_vector_bytes++;
        else zero_to_vector_bytes++;
        return;
    end
    counts=dual_hits[vector_load];
    if (counts.bytes_seen==0 || counts.last_load!=reader) counts.loads++;
    counts.last_load=reader;
    counts.bytes_seen++;
    mask='0;
    mask[0]=1;
    if (!memblock_rm_readonly_api::get().try_read_initialized_backing_for_rm(pa,mask,backing) ||
        !backing.valid || !backing.data_valid || backing.corrupt || !backing.byte_valid[0])
        counts.unknown_bytes++;
    else if (backing.data[7:0]==want) counts.same_bytes++;
    else begin
        if (counts.distinct_bytes==0 || counts.last_qualified!=reader) counts.qualified_loads++;
        counts.last_qualified=reader;
        counts.distinct_bytes++;
        hit='{writer,reader,position,offset,backing.data[7:0],want,got,vector_load};
        if (counts.distinct_bytes==1)
            `uvm_info("RM_DUAL_WITNESS",dual_sample_text(pa,hit),UVM_NONE)
        dual_track_chain(pa,hit);
    end
    dual_hits[vector_load]=counts;
endfunction

local function void dual_scalar_result(input rm_ls_program_item_t item,
    input memblock_rm_readonly_api::main_transaction_view_t main_view);
    string op;
    rm_ls_history_record_t rec;
    memblock_rob_key_t rob;
    rob.flag=item.rob.flag;
    rob.value=item.rob.value;
    if (item.kind==RM_LS_KIND_STORE) begin
        case (main_view.fu_op_type)
            MEMBLOCK_LSUOP_SB: op="sb";
            MEMBLOCK_LSUOP_SH: op="sh";
            MEMBLOCK_LSUOP_SW: op="sw";
            MEMBLOCK_LSUOP_SD: op="sd";
            default: op="other_store";
        endcase
    end else begin
        case (main_view.fu_op_type)
            MEMBLOCK_LSUOP_LB: op="lb";
            MEMBLOCK_LSUOP_LH: op="lh";
            MEMBLOCK_LSUOP_LW: op="lw";
            MEMBLOCK_LSUOP_LD: op="ld";
            MEMBLOCK_LSUOP_LBU: op="lbu";
            MEMBLOCK_LSUOP_LHU: op="lhu";
            MEMBLOCK_LSUOP_LWU: op="lwu";
            default: op="other_load";
        endcase
        if (item.fp_wen) op={"fp_",op};
    end
    dual_compared(item.uid,item.dynamic_epoch,rob,op,0,item.expected_exception!=0,0);
    if (item.kind!=RM_LS_KIND_LOAD || item.expected_exception!=0) return;
    if (ls_model.history.size()==0) begin
        `uvm_error("RM_DUAL_COVERAGE","scalar Load history missing")
        return;
    end
    rec=ls_model.history[$];
    if (rec.uid!=item.uid || rec.rob!=item.rob || !rec.compare_pass) begin
        `uvm_error("RM_DUAL_COVERAGE","scalar Load history mismatch")
        return;
    end
    for (int b=0;b<item.size_bytes;b++) begin
        longint unsigned pa;
        pa=item.pa_by_byte[b];
        if (ls_model.vector_writer_uid.exists(pa))
            dual_load_source(0,ls_model.vector_writer_uid[pa],item.uid,pa[47:0],
                rec.expected_data[b*8+:8],rec.actual_data[b*8+:8],0,b);
    end
endfunction

function void dual_audit(input int unsigned vector_checked);
    if (dual_id.num()!=observer_main_count || dual_checked_scalar!=dual_expected_scalar ||
        dual_checked_vector!=dual_expected_vector || dual_checked_scalar!=scalar_compared ||
        dual_checked_vector!=vector_checked)
        `uvm_error("RM_DUAL_COVERAGE","commit identity or formal comparison count mismatch")
    foreach (dual_types[op])
        `uvm_info("RM_DUAL_TYPE",$sformatf("op=%s compared=%0d fault=%0d",op,
            dual_types[op],dual_faults.exists(op)?dual_faults[op]:0),UVM_NONE)
    foreach (dual_hits[d])
        `uvm_info("RM_DUAL_CROSS",$sformatf(
            "dir=%s loads=%0d bytes=%0d qualified_loads=%0d distinct=%0d same=%0d unknown=%0d",
            d?"S2V":"V2S",dual_hits[d].loads,dual_hits[d].bytes_seen,dual_hits[d].qualified_loads,
            dual_hits[d].distinct_bytes,dual_hits[d].same_bytes,dual_hits[d].unknown_bytes),UVM_NONE)
    `uvm_info("RM_DUAL_AUDIT",$sformatf(
        "scalar=%0d/%0d vector=%0d/%0d commits=%0d reentered=%0d replayed=%0d masked=%0d chain=%0d",
        dual_checked_scalar,dual_expected_scalar,dual_checked_vector,dual_expected_vector,
        dual_id.num(),dual_reentered,dual_replayed,dual_masked,dual_chain_found),UVM_NONE)
endfunction
