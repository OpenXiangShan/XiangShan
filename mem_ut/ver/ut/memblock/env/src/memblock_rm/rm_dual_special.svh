// AMO/CBO 的标量比较产生唯一结果。向量侧按 UID 消费值副本，等待与空写入分开。
typedef struct {
    memblock_commit_event_t ev;
    longint unsigned table_generation, memory_generation;
    int unsigned op_class;
    bit [8:0] op;
    bit ready, fault;
    bit [47:0] base_pa;
    bit [63:0] write_mask;
    bit [127:0] data, old_value, actual_old;
    int unsigned read_size;
} dual_special_effect_t;

local dual_special_effect_t dual_special[memblock_uid_t];
local int unsigned special_registered, special_published, special_consumed;
local int unsigned atomic_writes, atomic_bytes, zero_writes, zero_bytes, zero_partial;
local int unsigned sc_successes, sc_failures, cas_successes, cas_failures;
local int unsigned failed_sc_shadow_bytes, failed_sc_checked_bytes;
local int unsigned vector_to_atomic_bytes;

local function string dual_special_name(input int unsigned op_class, input bit [8:0] op);
    if (op_class==MEMBLOCK_OP_CLASS_AMO) begin
        case (op)
            MEMBLOCK_LSUOP_LR_W: return "lr_w";
            MEMBLOCK_LSUOP_SC_W: return "sc_w";
            MEMBLOCK_LSUOP_AMOSWAP_W: return "amoswap_w";
            MEMBLOCK_LSUOP_AMOADD_W: return "amoadd_w";
            MEMBLOCK_LSUOP_AMOXOR_W: return "amoxor_w";
            MEMBLOCK_LSUOP_AMOAND_W: return "amoand_w";
            MEMBLOCK_LSUOP_AMOOR_W: return "amoor_w";
            MEMBLOCK_LSUOP_AMOMIN_W: return "amomin_w";
            MEMBLOCK_LSUOP_AMOMAX_W: return "amomax_w";
            MEMBLOCK_LSUOP_AMOMINU_W: return "amominu_w";
            MEMBLOCK_LSUOP_AMOMAXU_W: return "amomaxu_w";
            MEMBLOCK_LSUOP_AMOCAS_W: return "amocas_w";
            MEMBLOCK_LSUOP_LR_D: return "lr_d";
            MEMBLOCK_LSUOP_SC_D: return "sc_d";
            MEMBLOCK_LSUOP_AMOSWAP_D: return "amoswap_d";
            MEMBLOCK_LSUOP_AMOADD_D: return "amoadd_d";
            MEMBLOCK_LSUOP_AMOXOR_D: return "amoxor_d";
            MEMBLOCK_LSUOP_AMOAND_D: return "amoand_d";
            MEMBLOCK_LSUOP_AMOOR_D: return "amoor_d";
            MEMBLOCK_LSUOP_AMOMIN_D: return "amomin_d";
            MEMBLOCK_LSUOP_AMOMAX_D: return "amomax_d";
            MEMBLOCK_LSUOP_AMOMINU_D: return "amominu_d";
            MEMBLOCK_LSUOP_AMOMAXU_D: return "amomaxu_d";
            MEMBLOCK_LSUOP_AMOCAS_D: return "amocas_d";
            MEMBLOCK_LSUOP_AMOCAS_Q: return "amocas_q";
            default: return "";
        endcase
    end
    case (op)
        MEMBLOCK_LSUOP_CBO_ZERO: return "cbo_zero";
        MEMBLOCK_LSUOP_CBO_CLEAN: return "cbo_clean";
        MEMBLOCK_LSUOP_CBO_FLUSH: return "cbo_flush";
        MEMBLOCK_LSUOP_CBO_INVAL: return "cbo_inval";
        default: return "";
    endcase
endfunction

local function void register_dual_special(input rm_commit_reference reference);
    memblock_rm_readonly_api::vector_catalog_view_t catalog;
    dual_special_effect_t effect;
    memblock_uid_t uid;
    uid = reference.event_item.uid;
    if (!dual_id.exists(uid) || dual_special.exists(uid) || dual_special.num() >= 256 ||
        !memblock_rm_readonly_api::get().try_read_vector_catalog_for_rm(catalog) || !catalog.published) begin
        `uvm_fatal("RM_DUAL_SPECIAL", $sformatf("提交登记失败 uid=%0d",uid))
        return;
    end
    effect.ev = reference.event_item;
    effect.ev.checkpoint = null;
    effect.table_generation = catalog.generation;
    effect.memory_generation = mem_access_base_sequence::shared_mem_generation;
    effect.op_class = reference.main_view.op_class;
    effect.op = reference.main_view.fu_op_type;
    dual_special[uid] = effect;
    special_registered++;
endfunction

// 正常读改写必须精确对应一条参考写入。SC 的成败由已核验的返回值决定。
local function bit collect_atomic_effect(input rm_ls_program_item_t item,
    input rm_ls_history_record_t rec, input int unsigned first, ref dual_special_effect_t effect);
    rm_ls_store_cache_entry_t stored;
    rm_memory_effect_kind_e source;
    bit writes;
    bit [15:0] mask;
    if (item.atomic_kind != observer_atomic_kind(item.op) ||
        item.size_bytes != observer_atomic_size(item.op) || !(item.size_bytes inside {4,8,16})) return 0;
    if (effect.fault)
        return !item.expected_memory_write && ls_model.expected_store_entry_count()==first;
    effect.base_pa = item.pa_by_byte[0][47:0];
    mask = 16'hffff >> (16-item.size_bytes);
    if ((effect.base_pa & (item.size_bytes-1))!=0 || (item.pa_valid_mask & mask)!=mask) return 0;
    for (int b=0; b<item.size_bytes; b++)
        if (item.pa_by_byte[b]!=64'(effect.base_pa)+b) return 0;
    case (item.atomic_kind)
        RM_ATOMIC_LR: writes = 0;
        RM_ATOMIC_SC: begin
            if (!(rec.actual_data inside {64'd0,64'd1})) return 0;
            writes = rec.actual_data==0;
            source = RM_MEMORY_EFFECT_SC_SUCCESS;
        end
        RM_ATOMIC_CAS: begin
            writes = item.expected_cas_success;
            source = RM_MEMORY_EFFECT_CAS_SUCCESS;
        end
        RM_ATOMIC_AMO: begin
            writes = 1;
            source = RM_MEMORY_EFFECT_AMO;
        end
        default: return 0;
    endcase
    if (item.atomic_kind != RM_ATOMIC_SC) begin
        effect.read_size = item.size_bytes;
        effect.old_value = item.expected_old_value;
        effect.actual_old = {rec.atomic_actual_high,rec.actual_data};
    end
    if (item.expected_memory_write!=writes ||
        ls_model.expected_store_entry_count()!=first+int'(writes)) return 0;
    if (!writes) return 1;
    if (!ls_model.read_expected_store_entry(first,stored) || stored.uid!=item.uid ||
        stored.rob!=item.rob || stored.source_kind!=source || stored.size_bytes!=item.size_bytes ||
        stored.byte_mask!=mask || stored.committed_data!=item.expected_memory_value) return 0;
    for (int b=0; b<item.size_bytes; b++)
        if (stored.pa_by_byte[b]!=item.pa_by_byte[b]) return 0;
    effect.write_mask = mask;
    effect.data = stored.committed_data;
    return 1;
endfunction

// ZERO 按已证明的分段掩码逐段核对。异常响应可以与已生效的段共存。
local function bit collect_cbo_effect(input rm_ls_program_item_t item,
    input int unsigned first, ref dual_special_effect_t effect);
    rm_ls_store_cache_entry_t stored;
    bit [7:0] segments;
    int unsigned idx;
    if (!item.cmo_completion_consumed || !item.cmo_requests_validated ||
        item.cmo_op!=rm_ls_decode_cmo_final_op(item.op)) return 0;
    if (item.cmo_op!=RM_CMO_OP_ZERO || item.cmo_pre_access_exception!=0)
        return !item.cmo_effect_applied && ls_model.expected_store_entry_count()==first;
    if (!item.cmo_effect_applied || !item.pa_valid_mask[0] || item.pa_by_byte[0][63:48]!=0) return 0;
    case (item.cmo_path)
        RM_CMO_PATH_CACHEABLE_ZERO: segments = 8'hff;
        RM_CMO_PATH_UNCACHE_ZERO: segments = item.cmo_segment_write_mask;
        default: return 0;
    endcase
    if (ls_model.expected_store_entry_count()!=first+$countones(segments)) return 0;
    effect.base_pa = {item.pa_by_byte[0][47:6],6'b0};
    idx = first;
    for (int s=0; s<8; s++) begin
        if (!segments[s]) continue;
        if (!ls_model.read_expected_store_entry(idx,stored) || stored.uid!=item.uid ||
            stored.rob!=item.rob || stored.source_kind!=RM_MEMORY_EFFECT_CMO_ZERO ||
            stored.size_bytes!=8 || stored.byte_mask!=16'hff || stored.committed_data!=0) return 0;
        for (int b=0; b<8; b++)
            if (stored.pa_by_byte[b]!=64'(effect.base_pa)+8*s+b) return 0;
        effect.write_mask[s*8+:8] = 8'hff;
        idx++;
    end
    return 1;
endfunction

local function bit publish_dual_special(input rm_ls_program_item_t item, input int unsigned first);
    dual_special_effect_t effect;
    rm_ls_history_record_t rec;
    string op;
    if (!dual_special.exists(item.uid) || ls_model.history.size()==0) return 0;
    effect = dual_special[item.uid];
    rec = ls_model.history[$];
    op = dual_special_name(effect.op_class,item.op);
    if (effect.ready || op=="" || effect.op!=item.op || rec==null || !rec.compare_pass ||
        rec.uid!=item.uid || rec.kind!=item.kind || rec.rob!=item.rob ||
        effect.ev.rob_key.flag!=item.rob.flag || effect.ev.rob_key.value!=item.rob.value ||
        effect.ev.dynamic_epoch!=item.dynamic_epoch ||
        effect.ev.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch() ||
        effect.memory_generation!=mem_access_base_sequence::shared_mem_generation) return 0;
    effect.fault = item.expected_exception!=0;
    if (effect.op_class==MEMBLOCK_OP_CLASS_AMO) begin
        if (item.kind!=RM_LS_KIND_ATOMIC || !collect_atomic_effect(item,rec,first,effect)) return 0;
        if (!effect.fault && item.atomic_kind==RM_ATOMIC_SC) begin
            if (effect.write_mask!=0) sc_successes++;
            else sc_failures++;
        end
        if (!effect.fault && item.atomic_kind==RM_ATOMIC_CAS) begin
            if (effect.write_mask!=0) cas_successes++;
            else cas_failures++;
        end
    end else if (effect.op_class!=MEMBLOCK_OP_CLASS_CBO || item.kind!=RM_LS_KIND_CMO ||
                 !collect_cbo_effect(item,first,effect)) return 0;
    dual_compared(item.uid,item.dynamic_epoch,effect.ev.rob_key,op,0,effect.fault,0);
    effect.ready = 1;
    dual_special[item.uid] = effect;
    special_published++;
    `uvm_info("RM_DUAL_SPECIAL_EFFECT",$sformatf(
        "uid=%0d epoch=%0d op=%s fault=%0d pa=%h read_bytes=%0d write_mask=%h",
        item.uid,item.dynamic_epoch,op,effect.fault,effect.base_pa,effect.read_size,effect.write_mask),UVM_LOW)
    scalar_compared++;
    return 1;
endfunction

function bit read_dual_special(input memblock_commit_event_t ev, input longint unsigned generation,
    input int unsigned op_class, input bit [8:0] op, output dual_special_effect_t effect);
    if (!dual_enabled || !dual_special.exists(ev.uid)) return 0;
    effect = dual_special[ev.uid];
    return effect.op_class==op_class && effect.op==op && effect.ev.uid==ev.uid &&
        effect.ev.dynamic_epoch==ev.dynamic_epoch && effect.ev.rob_key==ev.rob_key &&
        effect.ev.reset_epoch==ev.reset_epoch && effect.ev.commit_sample==ev.commit_sample &&
        effect.ev.replay_seq==ev.replay_seq && effect.ev.kind==ev.kind &&
        effect.table_generation==generation &&
        effect.memory_generation==mem_access_base_sequence::shared_mem_generation;
endfunction

function bit is_dual_vector_writer(input memblock_uid_t uid);
    return dual_id.exists(uid) && dual_id[uid].op_class==MEMBLOCK_OP_CLASS_V_STORE;
endfunction

function void finish_dual_special(input memblock_uid_t uid, input int unsigned vector_sources);
    dual_special_effect_t effect;
    if (!dual_special.exists(uid) || !dual_special[uid].ready) begin
        `uvm_fatal("RM_DUAL_SPECIAL", $sformatf("消费状态错误 uid=%0d",uid))
        return;
    end
    effect = dual_special[uid];
    vector_to_atomic_bytes += vector_sources;
    if (effect.write_mask!=0) begin
        if (effect.op_class==MEMBLOCK_OP_CLASS_AMO) begin
            atomic_writes++;
            atomic_bytes += $countones(effect.write_mask);
        end else begin
            zero_writes++;
            zero_bytes += $countones(effect.write_mask);
            if (effect.write_mask!='1) zero_partial++;
        end
    end
    special_consumed++;
    dual_special.delete(uid);
endfunction

function void audit_dual_special();
    if (special_registered!=special_published || special_published!=special_consumed ||
        dual_special.num()!=0)
        `uvm_error("RM_DUAL_SPECIAL","AMO/CBO 登记、发布和消费计数不一致")
    `uvm_info("RM_DUAL_SPECIAL_SUMMARY",$sformatf(
        "registered=%0d published=%0d consumed=%0d pending=%0d atomic_writes=%0d atomic_bytes=%0d zero_writes=%0d zero_bytes=%0d zero_partial=%0d sc_ok=%0d sc_fail=%0d cas_ok=%0d cas_fail=%0d sc_shadow=%0d sc_checked=%0d v2a=%0d a2v=%0d zero2v=%0d",
        special_registered,special_published,special_consumed,dual_special.num(),
        atomic_writes,atomic_bytes,zero_writes,zero_bytes,zero_partial,sc_successes,sc_failures,
        cas_successes,cas_failures,failed_sc_shadow_bytes,failed_sc_checked_bytes,
        vector_to_atomic_bytes,atomic_to_vector_bytes,zero_to_vector_bytes),UVM_NONE)
endfunction
