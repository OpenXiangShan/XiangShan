// 双 RM 标量 NC/MMIO Store 以正式比较通过的标量参考条目为准。
// 提交时登记身份，按标量游标发布值副本，向量游标按 UID 核对后回收。
typedef struct {
    memblock_commit_event_t ev;
    longint unsigned table_generation, memory_generation;
    bit nc, ready, writes, response_fault, pre_fault, rejected;
    bit [23:0] expected_exception;
    bit [63:0] data;
    bit [47:0] pa[8];
    int unsigned size;
} dual_uncache_effect_t;
local dual_uncache_effect_t dual_uncache[memblock_uid_t];
local int unsigned dual_uncache_registered, dual_uncache_published, dual_uncache_consumed;
local int unsigned dual_nc_loads, dual_mmio_loads, dual_nc_stores, dual_mmio_stores;
local int unsigned dual_nc_bytes, dual_mmio_bytes, dual_mmio_rejected, dual_mmio_written_fault;
local int unsigned dual_uncache_zero, dual_nc_pre_fault, dual_mmio_pre_fault;
local int unsigned dual_nc_load_fault, dual_mmio_load_fault, dual_mmio_load_rsp_fault;
local int unsigned dual_vec_nc_af, dual_vec_mmio_af;

local function void dual_register_uncache(input rm_commit_reference reference);
    memblock_rm_readonly_api::vector_catalog_view_t catalog;
    dual_uncache_effect_t effect;
    memblock_uid_t uid;
    uid=reference.event_item.uid;
    if (!reference.full_valid || reference.full_item==null ||
        reference.full_item.kind!=RM_LS_KIND_STORE || !reference.full_item.uncache_path) return;
    if (reference.main_view.op_class!=MEMBLOCK_OP_CLASS_STORE || !dual_id.exists(uid) ||
        dual_uncache.exists(uid) || dual_uncache.num()>=256 ||
        !memblock_rm_readonly_api::get().try_read_vector_catalog_for_rm(catalog) || !catalog.published) begin
        `uvm_fatal("RM_DUAL_UNCACHE",$sformatf("无法登记标量 Uncache Store uid=%0d",uid))
        return;
    end
    effect.ev=reference.event_item;
    effect.ev.checkpoint=null;
    effect.table_generation=catalog.generation;
    effect.memory_generation=mem_access_base_sequence::shared_mem_generation;
    effect.nc=reference.full_item.uncache_nc_path;
    dual_uncache[uid]=effect;
    dual_id[uid].uncache_store=1;
    dual_uncache_registered++;
endfunction

// 标量核心已按程序序完成本条比较。只读本次追加的参考写入，空效果要求显式证明。
local function void dual_publish_uncache(input rm_ls_program_item_t item, input int unsigned before_count);
    dual_uncache_effect_t effect;
    rm_ls_store_cache_entry_t stored;
    bit write_expected;
    if (item.kind==RM_LS_KIND_LOAD) begin
        if (!item.uncache_path) return;
        if (item.uncache_nc_path) begin
            if (item.expected_exception==0) dual_nc_loads++;
            else dual_nc_load_fault++;
        end else begin
            if (item.expected_exception==0) dual_mmio_loads++;
            else begin
                dual_mmio_load_fault++;
                if (item.expected_uncache_denied || item.expected_uncache_corrupt)
                    dual_mmio_load_rsp_fault++;
            end
        end
        return;
    end
    if (!item.uncache_path && !dual_uncache.exists(item.uid)) return;
    if (!item.uncache_path || !dual_uncache.exists(item.uid) || !dual_id.exists(item.uid) ||
        !dual_id[item.uid].seen) begin
        `uvm_error("RM_DUAL_UNCACHE",$sformatf("标量 Store 路径或比较身份不符 uid=%0d",item.uid))
        return;
    end
    effect=dual_uncache[item.uid];
    if (effect.ready || effect.nc!=item.uncache_nc_path || effect.ev.dynamic_epoch!=item.dynamic_epoch ||
        effect.ev.rob_key.flag!=item.rob.flag || effect.ev.rob_key.value!=item.rob.value ||
        effect.memory_generation!=mem_access_base_sequence::shared_mem_generation ||
        effect.ev.reset_epoch!=memblock_sync_pkg::get_l2tlb_current_reset_epoch()) begin
        `uvm_error("RM_DUAL_UNCACHE",$sformatf("重复发布或失效实例 uid=%0d",item.uid))
        return;
    end
    // NC 按架构提交。同步 MMIO 在后端接受后即使响应异常也保留写入。
    if ((effect.nc && item.uncache_effect_valid) ||
        (!effect.nc && item.uncache_effect_valid!=item.uncache_effect_applied) ||
        (!effect.nc && !item.uncache_effect_valid && item.expected_exception==0)) begin
        `uvm_error("RM_DUAL_UNCACHE",$sformatf("缺少对应路径的写入判定 uid=%0d",item.uid))
        return;
    end
    write_expected=effect.nc ? item.expected_exception==0 :
                   item.uncache_effect_valid && item.uncache_write_accepted;
    if (ls_model.expected_store_entry_count()!=before_count+int'(write_expected)) begin
        `uvm_error("RM_DUAL_UNCACHE",$sformatf("参考写入条数不符 uid=%0d",item.uid))
        return;
    end
    effect.expected_exception=item.expected_exception;
    effect.pre_fault=!item.uncache_effect_valid && item.expected_exception!=0;
    effect.rejected=item.uncache_effect_valid && !item.uncache_write_accepted;
    // 拒绝写仍有完整的已核验请求。仅访问前异常允许缺少后缀地址。
    if (!effect.pre_fault) begin
        if (!(item.size_bytes inside {1,2,4,8}) ||
            item.store_byte_mask!=(16'hffff >> (16-item.size_bytes))) begin
            `uvm_error("RM_DUAL_UNCACHE",$sformatf("请求尺寸或掩码无效 uid=%0d",item.uid))
            return;
        end
        effect.size=item.size_bytes;
        effect.data=item.store_data[63:0];
        for (int b=0;b<effect.size;b++) begin
            if (!item.pa_valid_mask[b] || item.pa_by_byte[b][63:48]!=0) begin
                `uvm_error("RM_DUAL_UNCACHE",$sformatf("请求 PA 无效 uid=%0d byte=%0d",item.uid,b))
                return;
            end
            effect.pa[b]=item.pa_by_byte[b][47:0];
        end
    end
    if (write_expected) begin
        if (!ls_model.read_expected_store_entry(before_count,stored) ||
            stored.uid!=item.uid || stored.rob!=item.rob ||
            stored.source_kind!=RM_MEMORY_EFFECT_STORE || stored.size_bytes!=item.size_bytes ||
            stored.byte_mask!=item.store_byte_mask ||
            stored.committed_data!=item.store_data) begin
            `uvm_error("RM_DUAL_UNCACHE",$sformatf("参考写入内容不符 uid=%0d",item.uid))
            return;
        end
        for (int b=0;b<effect.size;b++) begin
            if (stored.pa_by_byte[b]!=item.pa_by_byte[b]) begin
                `uvm_error("RM_DUAL_UNCACHE",$sformatf("参考 PA 无效 uid=%0d byte=%0d",item.uid,b))
                return;
            end
        end
    end
    effect.ready=1;
    effect.writes=write_expected;
    effect.response_fault=item.uncache_effect_valid && item.expected_exception!=0;
    dual_uncache[item.uid]=effect;
    dual_uncache_published++;
    if (effect.nc) dual_nc_stores++;
    else dual_mmio_stores++;
    if (effect.rejected) dual_mmio_rejected++;
    if (effect.pre_fault && effect.nc) dual_nc_pre_fault++;
    if (effect.pre_fault && !effect.nc) dual_mmio_pre_fault++;
endfunction

function bit read_dual_uncache(input memblock_commit_event_t ev, input longint unsigned generation,
    output bit routed, output dual_uncache_effect_t effect);
    routed=dual_uncache.exists(ev.uid);
    if (!dual_enabled || !dual_id.exists(ev.uid) ||
        dual_id[ev.uid].op_class!=MEMBLOCK_OP_CLASS_STORE) return 0;
    if (dual_id[ev.uid].uncache_store!=routed) return 0;
    if (!routed) return 1;
    effect=dual_uncache[ev.uid];
    return effect.ev.dynamic_epoch==ev.dynamic_epoch && effect.ev.rob_key==ev.rob_key &&
        effect.ev.reset_epoch==ev.reset_epoch && effect.ev.commit_sample==ev.commit_sample &&
        effect.ev.replay_seq==ev.replay_seq && effect.ev.kind==ev.kind &&
        effect.table_generation==generation &&
        effect.memory_generation==mem_access_base_sequence::shared_mem_generation;
endfunction

function void finish_dual_uncache(input memblock_uid_t uid);
    dual_uncache_effect_t effect;
    if (!dual_uncache.exists(uid) || !dual_uncache[uid].ready) begin
        `uvm_fatal("RM_DUAL_UNCACHE",$sformatf("未就绪或重复消费 uid=%0d",uid))
        return;
    end
    effect=dual_uncache[uid];
    if (!effect.writes) dual_uncache_zero++;
    else if (effect.nc) dual_nc_bytes+=effect.size;
    else dual_mmio_bytes+=effect.size;
    if (effect.writes && effect.response_fault) dual_mmio_written_fault++;
    dual_uncache_consumed++;
    dual_uncache.delete(uid);
endfunction

function void record_vector_uncache_af(input bit nc);
    if (nc) dual_vec_nc_af++;
    else dual_vec_mmio_af++;
endfunction

function void audit_dual_uncache();
    if (dual_uncache_registered!=dual_uncache_published ||
        dual_uncache_consumed!=dual_uncache_published || dual_uncache.num()!=0 ||
        dual_uncache_published!=dual_nc_stores+dual_mmio_stores ||
        dual_uncache_zero!=dual_nc_pre_fault+dual_mmio_pre_fault+dual_mmio_rejected)
        `uvm_error("RM_DUAL_UNCACHE","标量 NC/MMIO 写入登记、发布及消费数不一致")
    `uvm_info("RM_DUAL_UNCACHE_SUMMARY",$sformatf(
        "registered=%0d published=%0d consumed=%0d pending=%0d nc_load=%0d mmio_load=%0d nc_store=%0d mmio_store=%0d nc_bytes=%0d mmio_bytes=%0d empty=%0d mmio_rejected=%0d mmio_written_fault=%0d nc_pre_fault=%0d mmio_pre_fault=%0d nc_load_fault=%0d mmio_load_fault=%0d vec_nc_af=%0d vec_mmio_af=%0d mmio_load_rsp_fault=%0d",
        dual_uncache_registered,dual_uncache_published,dual_uncache_consumed,dual_uncache.num(),
        dual_nc_loads,dual_mmio_loads,dual_nc_stores,dual_mmio_stores,dual_nc_bytes,dual_mmio_bytes,
        dual_uncache_zero,dual_mmio_rejected,dual_mmio_written_fault,dual_nc_pre_fault,
        dual_mmio_pre_fault,dual_nc_load_fault,dual_mmio_load_fault,dual_vec_nc_af,dual_vec_mmio_af,dual_mmio_load_rsp_fault),UVM_NONE)
endfunction
