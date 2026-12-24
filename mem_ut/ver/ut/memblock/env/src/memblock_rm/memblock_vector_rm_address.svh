// 包含于memblock_vector_rm类内；只更新RM自有值，不驱动或回写框架。

// 在模拟提交边界固定历史输入并计算；RETIRE只补证据，不再次启动翻译。
function void observe_commit(input longint unsigned generation,
    input memblock_commit_event_t event_item);
    task_view_t item;
    address_candidate_t candidate;
    memblock_rm_readonly_api::vector_instance_view_t instance;
    string reason;
    if (generation < progress.table_generation || reset_blocked) begin
        progress.late_count++;
        return;
    end
    if (generation != progress.table_generation) reset_tasks(generation);
    if (actual_stage_enabled && event_item.kind == MEMBLOCK_COMMIT_CONTROL)
        capture_actual_checkpoint(event_item);
    begin
        memblock_rm_readonly_api::main_transaction_view_t main_input;
        if (!readonly_api.read_main_transaction_for_rm(event_item.uid, main_input)) return;
        if (memory_stage_enabled) capture_memory_commit(generation, event_item);
        if (!(main_input.op_class inside {MEMBLOCK_OP_CLASS_V_LOAD, MEMBLOCK_OP_CLASS_V_STORE})) return;
    end
    if (!ensure_lifecycle_task(event_item.uid)) return;
    item = tasks_by_uid[event_item.uid];
    instance = '{valid:1, table_generation:generation, uid:event_item.uid,
        dynamic_epoch:event_item.dynamic_epoch, rob_key:event_item.rob_key};
    if (item.instance.valid && instance.dynamic_epoch < item.instance.dynamic_epoch) begin
        progress.late_count++;
        return;
    end
    if (item.committed) begin
        if (item.instance != instance || item.reset_epoch != event_item.reset_epoch ||
            item.fault_committed != (event_item.kind == MEMBLOCK_COMMIT_FAULT)) begin
            material_loss = 1;
            progress.lifecycle_error_count++;
            `uvm_error("VEC_RM_COMMIT", "duplicate commit changed its execution identity")
        end
        return;
    end
    if (item.released || item.terminal || (item.instance.valid && item.instance != instance)) begin
        material_loss = 1;
        progress.lifecycle_error_count++;
        `uvm_error("VEC_RM_COMMIT", "commit conflicts with the bound vector instance")
        return;
    end
    if (address_by_uid.num() >= RETAINED_LIMIT) begin
        material_loss = 1;
        progress.lifecycle_error_count++;
        `uvm_error("VEC_RM_COMMIT", "unconsumed address candidate capacity exhausted")
        return;
    end
    item.context_state = readonly_api.read_vector_commit_for_rm(generation, event_item,
        item.context_input, reason);
    if (item.context_state != memblock_rm_readonly_api::VECTOR_DYNAMIC_READY) begin
        material_loss = 1;
        progress.context_error_count++;
        item.context_reason = reason;
        tasks_by_uid[item.uid] = item;
        `uvm_error("VEC_RM_COMMIT", $sformatf("uid=%0d commit input unavailable: %s", item.uid, reason))
        return;
    end
    if (!item.instance.valid) progress.bound_count++;
    item.instance = instance;
    item.context_reason = "frozen input captured at simulated commit";
    item.committed = 1;
    item.fault_committed = event_item.kind == MEMBLOCK_COMMIT_FAULT;
    item.reset_epoch = event_item.reset_epoch;
    item.commit_sample = event_item.commit_sample;
    if (actual_stage_enabled && item.fault_committed)
        capture_actual_exception(instance);
    progress.context_ready_count++;
    progress.commit_count++;
    if (item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_WAIT) begin
        item.input_state = read_static_input(item.uid, item.static_input, item.input_reason);
        if (item.input_state == memblock_rm_readonly_api::VECTOR_INPUT_READY) begin
            progress.ready_count++;
            enqueue_access_plan(item);
        end
    end
    // 只补建尚未准备的静态计划，两种方向各按自身权限语义求值。
    build_static_plan(item);
    if (item.access_plan_state == VECTOR_PLAN_READY && build_address_candidate(item, candidate, reason)) begin
        item.address_state = VECTOR_ADDRESS_READY;
        item.address_reason = "PA/local exceptions captured; data/check NOT_RUN";
        address_by_uid[item.uid] = candidate;
        progress.address_ready_count++;
    end else begin
        item.address_state = VECTOR_ADDRESS_ERROR;
        item.address_reason = reason == "" ? item.access_plan_reason : reason;
        progress.address_error_count++;
        material_loss = 1;
        `uvm_error("VEC_RM_ADDRESS", $sformatf("uid=%0d %s", item.uid, item.address_reason))
    end
    tasks_by_uid[item.uid] = item;
endfunction

// 冻结值转换为公共翻译输入，不读取latest CSR。
local function memblock_rm_readonly_api::tlb_request_context_view_t translation_context(
    input memblock_rm_readonly_api::vector_context_view_t frozen);
    memblock_rm_readonly_api::tlb_request_context_view_t ctx;
    ctx = '0;
    ctx.valid = frozen.valid;
    ctx.uid = frozen.instance.uid;
    ctx.s2xlate = frozen.s2xlate;
    ctx.satp_mode = frozen.csr.satp_mode;
    ctx.satp_asid = frozen.csr.satp_asid;
    ctx.satp_ppn = frozen.csr.satp_ppn;
    ctx.vsatp_mode = frozen.csr.vsatp_mode;
    ctx.vsatp_asid = frozen.csr.vsatp_asid;
    ctx.vsatp_ppn = frozen.csr.vsatp_ppn;
    ctx.hgatp_mode = frozen.csr.hgatp_mode;
    ctx.hgatp_vmid = frozen.csr.hgatp_vmid;
    ctx.hgatp_ppn = frozen.csr.hgatp_ppn;
    ctx.priv_virt = frozen.csr.priv_virt;
    ctx.priv_spvp = frozen.csr.priv_spvp;
    ctx.priv_imode = frozen.csr.priv_imode;
    ctx.priv_dmode = frozen.csr.priv_dmode;
    ctx.priv_mxr = frozen.csr.priv_mxr;
    ctx.priv_sum = frozen.csr.priv_sum;
    ctx.priv_vmxr = frozen.csr.priv_vmxr;
    ctx.priv_vsum = frozen.csr.priv_vsum;
    ctx.pmm_mseccfg = frozen.csr.pmm_mseccfg;
    ctx.pmm_menvcfg = frozen.csr.pmm_menvcfg;
    ctx.pmm_henvcfg = frozen.csr.pmm_henvcfg;
    ctx.pmm_hstatus = frozen.csr.pmm_hstatus;
    ctx.pmm_senvcfg = frozen.csr.pmm_senvcfg;
    ctx.m_pbmt_en = frozen.csr.m_pbmt_en;
    ctx.h_pbmt_en = frozen.csr.h_pbmt_en;
    ctx.hd_misalign_ld_enable = frozen.csr.hd_misalign_ld_enable;
    ctx.hd_misalign_st_enable = frozen.csr.hd_misalign_st_enable;
    ctx.priv_debug = frozen.csr.priv_debug;
    ctx.csr_update_seq = frozen.csr.update_seq;
    return ctx;
endfunction

// 页权限由PTE和冻结特权控制判断；不与物理PMP/PMA权限混用。
local function bit load_page_fault(input memblock_rm_readonly_api::tlb_entry_view_t entry,
    input memblock_rm_readonly_api::tlb_request_context_view_t ctx, input bit stage_one);
    bit r, w, x, u, a, v, mxr, sum, privilege_allowed;
    if (stage_one) begin
        if (!entry.s1_stage_active) return 0;
        r=entry.s1_pte_r; w=entry.s1_pte_w; x=entry.s1_pte_x;
        u=entry.s1_pte_u; a=entry.s1_pte_a; v=entry.s1_pte_v;
        mxr=ctx.priv_mxr || (ctx.s2xlate != 0 && ctx.priv_vmxr);
        sum=ctx.s2xlate == 0 ? ctx.priv_sum : ctx.priv_vsum;
        privilege_allowed=ctx.priv_dmode == 0 ? u : ctx.priv_dmode == 1 ? (!u || sum) : 1;
        if (entry.s2_stage_active && ctx.priv_virt && !entry.fault_effective_s1_pf &&
            !entry.fault_effective_s1_af && (!v || !(r || w || x))) return 0;
        return !v || (w && !r) || !a || !(r || (x && mxr)) || !privilege_allowed;
    end
    if (!entry.s2_stage_active) return 0;
    return !entry.s2_pte_a || !(entry.s2_pte_r || (entry.s2_pte_x && ctx.priv_mxr));
endfunction

// 写权限独立于读权限；这里只读既有页项，不更新A/D，也不借用标量RM实例。
local function bit store_page_fault(input memblock_rm_readonly_api::tlb_entry_view_t entry,
    input memblock_rm_readonly_api::tlb_request_context_view_t ctx, input bit stage_one);
    bit privilege_allowed;
    if (stage_one) begin
        if (!entry.s1_stage_active) return 0;
        privilege_allowed = ctx.priv_dmode == 0 ? entry.s1_pte_u :
            ctx.priv_dmode == 1 ? (!entry.s1_pte_u || (ctx.s2xlate == 0 ? ctx.priv_sum : ctx.priv_vsum)) : 1;
        if (entry.s2_stage_active && ctx.priv_virt && !entry.fault_effective_s1_pf &&
            !entry.fault_effective_s1_af && (!entry.s1_pte_v ||
            !(entry.s1_pte_r || entry.s1_pte_w || entry.s1_pte_x))) return 0;
        return !entry.s1_pte_v || (entry.s1_pte_w && !entry.s1_pte_r) ||
            !entry.s1_pte_w || !entry.s1_pte_a || !entry.s1_pte_d || !privilege_allowed;
    end
    if (!entry.s2_stage_active) return 0;
    return !entry.s2_pte_w || !entry.s2_pte_a || !entry.s2_pte_d;
endfunction

// 只描述权限检查的地址范围，不复制flow调度。跨16B元素两侧可映射到不连续物理页。
local function void load_permission_range(input bit unit_stride, input access_position_t pos,
    input int unsigned byte_offset, input bit [47:0] paddr,
    output bit [47:0] base, output int unsigned size);
    int unsigned low_bytes, part_bytes;
    if (unit_stride) begin
        size = 16;
        base = {paddr[47:4], 4'b0};
    end else if (int'(pos.vaddr[3:0]) + pos.width_bytes <= 16) begin
        size = pos.width_bytes;
        base = paddr - 48'(byte_offset);
    end else begin
        low_bytes = 16 - int'(pos.vaddr[3:0]);
        part_bytes = byte_offset < low_bytes ? low_bytes : pos.width_bytes - low_bytes;
        size = 1;
        while (size < part_bytes) size <<= 1;
        base = paddr & ~(48'(size) - 1);
    end
endfunction

// 每次提交仅建局部页/权限缓存；不逐拍探测，不留环境页表句柄。
local function bit build_address_candidate(input task_view_t item,
    output address_candidate_t candidate, output string reason,
    input bit scalar_context = 0,
    input memblock_rm_readonly_api::tlb_request_context_view_t scalar_frozen = '0);
    memblock_rm_readonly_api::tlb_request_context_view_t frozen, page_ctx;
    memblock_rm_readonly_api::tlb_entry_view_t entry;
    memblock_rm_readonly_api::tlb_entry_view_t entries[bit [51:0]];
    memblock_rm_readonly_api::tlb_request_context_view_t pages[bit [51:0]];
    memblock_rm_readonly_api::pma_pmp_af_view_for_rm_t permission, permissions[bit [52:0]];
    access_position_t pos;
    address_position_t result_pos;
    address_byte_t byte_result;
    address_candidate_t empty_candidate;
    rm_ls_error_e decode_error;
    bit s1, s2, bare, force_pf, force_gpf, af, pf, gpf, stopped;
    bit [1:0] pmm, preaf, prepf, pregpf;
    bit [63:0] effective, report_va, request_va;
    bit [51:0] vpn;
    bit [43:0] ppn;
    bit [52:0] permission_key;
    bit unit_stride, is_store;
    int unsigned af_bit, pf_bit, gpf_bit;
    candidate = empty_candidate;
    reason = "";
    is_store = item.kind == VECTOR_TASK_STORE;
    if (!(item.kind inside {VECTOR_TASK_LOAD, VECTOR_TASK_STORE}) || item.access_plan.kind != item.kind) begin
        reason = "address candidate direction disagrees with the access plan";
        return 0;
    end
    af_bit = is_store ? 7 : 5;
    pf_bit = is_store ? 15 : 13;
    gpf_bit = is_store ? 23 : 21;
    frozen = scalar_context ? scalar_frozen : translation_context(item.context_input);
    if (!rm_ls_decode_translation_path(frozen.s2xlate, 0, frozen.priv_virt, frozen.priv_dmode,
        frozen.satp_mode, frozen.vsatp_mode, frozen.hgatp_mode, s1, s2, bare, decode_error)) begin
        reason = "frozen translation path is inconsistent or unsupported";
        return 0;
    end
    pmm = rm_ls_select_pmm(0, 0, frozen.priv_virt, frozen.priv_spvp,
        frozen.priv_dmode, frozen.priv_imode, frozen.priv_mxr, frozen.priv_vmxr,
        frozen.pmm_mseccfg, frozen.pmm_menvcfg, frozen.pmm_henvcfg,
        frozen.pmm_hstatus, frozen.pmm_senvcfg);
    unit_stride = item.static_input.cfg.v_mode == MEMBLOCK_VEC_MODE_UNIT_STRIDE;
    candidate.instance = item.instance;
    candidate.reset_epoch = item.reset_epoch;
    candidate.commit_sample = item.commit_sample;
    candidate.fault_commit = item.fault_committed; // 只记录通知类型，不参与预期cause推导。
    candidate.positions = new[item.access_plan.positions.size()];
    stopped = 0;
    foreach (item.access_plan.positions[i]) begin
        pos = item.access_plan.positions[i];
        result_pos.position_idx = pos.position_idx;
        result_pos.source_data_uop = pos.source_data_uop;
        result_pos.width_bytes = pos.width_bytes;
        result_pos.needs_memory = pos.needs_memory;
        // Store保留可求值后缀；其覆盖范围不等于后续写入效果范围。
        result_pos.skipped_after_fault = pos.needs_memory && stopped && !is_store;
        result_pos.bytes_by_offset = new[pos.needs_memory && (!stopped || is_store) ? pos.width_bytes : 0];
        foreach (result_pos.bytes_by_offset[b]) begin
            byte_result = '0;
            byte_result.vaddr = pos.vaddr + 64'(b);
            byte_result.evaluated = 1;
            if (!rm_ls_compute_address_precheck(byte_result.vaddr, pmm, frozen.priv_dmode,
                frozen.s2xlate, frozen.priv_virt, 1, 1, frozen.satp_mode, frozen.vsatp_mode,
                frozen.hgatp_mode, 1, effective, report_va, preaf, prepf, pregpf)) begin
                reason = "illegal pointer masking configuration";
                return 0;
            end
            byte_result.effective_vaddr = effective;
            byte_result.exception_vec[af_bit] = |preaf;
            byte_result.exception_vec[pf_bit] = |prepf;
            byte_result.exception_vec[gpf_bit] = |pregpf;
            request_va = {14'b0, effective[49:0]};
            if (byte_result.exception_vec == 0 && !bare) begin
                vpn = request_va[63:12];
                if (!entries.exists(vpn)) begin
                    if (!readonly_api.resolve_shared_tlb_entry_for_rm(vpn, frozen, entry, page_ctx)) begin
                        if (!is_store && !scalar_context && memory_stage_enabled &&
                            b != 0 && effective[11:0] == 12'h000 &&
                            result_pos.bytes_by_offset[b-1].pa_valid &&
                            result_pos.bytes_by_offset[b-1].effective_vaddr + 64'd1 == effective) begin
                            // The data stage must prove a first-split fault before ignoring this gap.
                            candidate.pending_mab_suffix = 1;
                            candidate.pending_position = i;
                            candidate.pending_byte = b;
                            candidate.pending_va = effective;
                            stopped = 1;
                            break;
                        end
                        if (is_store && candidate.has_local_fault) begin
                            // 只豁免独立异常之后的映射缺口；不造PF、不等待或建表。
                            byte_result.evaluated = 0;
                            byte_result.reference_missing = 1;
                            result_pos.bytes_by_offset[b] = byte_result;
                            candidate.missing_suffix_bytes++;
                            continue;
                        end
                        reason = $sformatf("required reference mapping missing position=%0d byte=%0d VA=0x%0h", i, b, effective);
                        return 0;
                    end
                    entries[vpn] = entry;
                    pages[vpn] = page_ctx;
                    candidate.mapped_pages++;
                end
                entry = entries[vpn];
                page_ctx = pages[vpn];
                if (!entry.valid || entry.lookup_key != page_ctx.entry_key ||
                    entry.s1_stage_active != s1 || entry.s2_stage_active != s2 ||
                    (s1 && entry.s1_translation_mode_at_build != (frozen.s2xlate == 0 ? frozen.satp_mode : frozen.vsatp_mode)) ||
                    (s2 && entry.s2_translation_mode_at_build != frozen.hgatp_mode) ||
                    !memblock_rm_readonly_api::eval_pbmt_fault_overlay(entry, page_ctx, s1, s2, force_pf, force_gpf)) begin
                    reason = "reference mapping disagrees with frozen translation context";
                    return 0;
                end
                byte_result.mapping_used = 1;
                byte_result.entry_generation = entry.entry_generation;
                af = entry.pma_af || entry.fault_effective_s1_af || entry.fault_effective_s2_gaf;
                pf = s1 && (entry.fault_effective_s1_pf ||
                    (is_store ? store_page_fault(entry, page_ctx, 1) : load_page_fault(entry, page_ctx, 1)) || force_pf);
                gpf = s2 && (entry.fault_effective_s2_gpf ||
                    (is_store ? store_page_fault(entry, page_ctx, 0) : load_page_fault(entry, page_ctx, 0)) || force_gpf);
                byte_result.exception_vec[af_bit] = af;
                byte_result.exception_vec[pf_bit] = !af && pf;
                byte_result.exception_vec[gpf_bit] = !af && !pf && gpf;
                byte_result.pbmt = s1 && entry.s1_entry_pbmt != 0 ? entry.s1_entry_pbmt :
                    s2 ? entry.s2_entry_pbmt : entry.s1_entry_pbmt;
                if (byte_result.exception_vec == 0) begin
                    if (!page_ctx.request_translation_valid) begin
                        reason = "reference mapping has no valid request-specific PPN";
                        return 0;
                    end
                    ppn = s2 ? page_ctx.request_s2_resolved_ppn : page_ctx.request_s1_resolved_ppn;
                    byte_result.paddr = {16'b0, ppn[35:0], effective[11:0]};
                    byte_result.pa_valid = 1;
                end
            end else if (byte_result.exception_vec == 0) begin
                byte_result.paddr = {16'b0, effective[47:0]};
                byte_result.pa_valid = 1;
            end
            if (byte_result.pa_valid) begin
                load_permission_range(unit_stride, pos, b, byte_result.paddr[47:0],
                    byte_result.permission_base, byte_result.permission_size);
                permission_key = {byte_result.permission_base, 5'(byte_result.permission_size)};
                if (!permissions.exists(permission_key)) begin
                    if (!readonly_api.read_pma_pmp_af_for_rm(item.uid, item.instance.dynamic_epoch, 1,
                        byte_result.permission_base, byte_result.permission_size,
                        is_store ? PMA_PMP_CMD_WRITE : PMA_PMP_CMD_READ, permission) ||
                        !permission.valid || !permission.translation_eligible || !permission.af_decided) begin
                        reason = "frozen permission configuration is unavailable";
                        return 0;
                    end
                    permissions[permission_key] = permission;
                    candidate.permission_queries++;
                end
                permission = permissions[permission_key];
                byte_result.uncache = byte_result.pbmt != 0 ||
                    (!permission.normal_cacheable && !permission.st_access_fault);
                byte_result.exception_vec[af_bit] = is_store ? permission.st_access_fault : permission.ld_access_fault;
                byte_result.uncache_af = !scalar_context && byte_result.uncache && !byte_result.exception_vec[af_bit];
                byte_result.exception_vec[af_bit] |= byte_result.uncache_af;
                // 标量首字节 NC 非对齐产生地址非对齐，IO/PMA MMIO 非对齐产生 AF。
                // 访问前已终止时，后页允许没有映射。写入资格由标量正式比较确定。
                if (scalar_context && byte_result.uncache &&
                    (pos.vaddr & (pos.width_bytes-1))!=0 && !permission.st_access_fault) begin
                    if (b==0) byte_result.exception_vec[byte_result.pbmt==1 ? 6 : 7] = 1;
                    // 首页为普通页，后页 PBMT 覆盖时由整笔非对齐规则决定。
                    else if (byte_result.pbmt!=0 && !candidate.has_local_fault)
                        byte_result.exception_vec[6] = 1;
                end
            end
            result_pos.bytes_by_offset[b] = byte_result;
            candidate.evaluated_bytes++;
            if (byte_result.exception_vec != 0) begin
                candidate.has_local_fault = 1;
                stopped = 1;
                // Load保留原独立参考前缀；Store继续捕获可用后缀，不推断写入效果。
                // 两者均不读取实际异常/vstart/VL来生成期望。
                if (!is_store) break;
            end
        end
        candidate.positions[i] = result_pos;
    end
    candidate.valid = 1;
    return 1;
endfunction

function bit read_address_candidate(input memblock_rm_readonly_api::vector_instance_view_t instance,
    output address_candidate_t candidate);
    address_candidate_t empty_candidate;
    candidate = empty_candidate;
    if (reset_blocked || !instance.valid || !address_by_uid.exists(instance.uid) ||
        address_by_uid[instance.uid].instance != instance ||
        address_by_uid[instance.uid].reset_epoch != memblock_sync_pkg::get_l2tlb_current_reset_epoch()) return 0;
    candidate = address_by_uid[instance.uid];
    return candidate.valid;
endfunction
