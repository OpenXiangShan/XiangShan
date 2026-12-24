function void enable_comparison();
    if (compare_enabled || progress.commit_count != 0)
        `uvm_fatal("VEC_RM_COMPARE", "comparison must be selected once before execution")
    enable_actual_stage();
    compare_enabled = 1;
endfunction

function comparison_progress_t read_comparison_progress();
    return comparison_progress;
endfunction

local function void reset_comparison();
    if (compare_enabled && (compare_checkpoints_remaining != 0 || compare_pending_pa.num() != 0)) begin
        material_loss = 1;
        `uvm_error("VEC_RM_COMPARE", "table replaced before a required checkpoint was consumed")
    end
    compare_scan_done = 0;
    compare_checkpoint_capacity_lost = 0;
    compare_checkpoints_remaining = 0;
    comparison_progress = '0;
    compare_pending_pa.delete();
endfunction

local static function void compare_note(ref comparison_result_t report,
    input bit missing, input string detail);
    if (missing) begin
        if (report.missing++ == 0) report.first_missing = detail;
    end else begin
        if (report.different++ == 0) report.first_difference = detail;
    end
endfunction

local function void prepare_checkpoint_scope();
    memblock_rm_readonly_api::main_transaction_view_t entry;
    if (!compare_enabled || compare_scan_done) return;
    // Cold path, once per published program. Ordinary runs allocate no checkpoint byte set.
    for (memblock_uid_t uid=0; uid<progress.main_count; uid++) begin
        if (!readonly_api.read_main_transaction_for_rm(uid,entry)) continue;
        if (entry.check_store) compare_checkpoints_remaining++;
        if (scalar_peer!=null) scalar_peer.dual_expect(entry.op_class);
    end
    compare_scan_done = 1;
endfunction

local function void track_checkpoint_byte(input compare_pa_t pa);
    if (compare_checkpoints_remaining == 0 || compare_checkpoint_capacity_lost) return;
    if (compare_pending_pa.exists(pa)) return;
    if (compare_pending_pa.num() >= COMPARE_PA_LIMIT) begin
        compare_checkpoint_capacity_lost = 1;
        return;
    end
    compare_pending_pa[pa] = 1;
endfunction

// Control UID is the boundary: older effects have been applied and younger effects have not.
local function bit compare_checkpoint(input memblock_commit_event_t ev);
    longint unsigned sample, read_sample;
    byte unsigned expected, observed;
    int unsigned bad, absent;
    bit valid, corrupt;
    vector_reference_memory::written_byte_t producer;
    memblock_store_checkpoint checkpoint;
    bit from_store;
    if (!actual_checkpoints.exists(ev.uid)) begin
        comparison_progress.checkpoint_incomplete++;
        `uvm_error("VEC_RM_CHECKPOINT", $sformatf("uid=%0d control completed without a retained checkpoint",ev.uid))
        return 1;
    end
    checkpoint=actual_checkpoints[ev.uid];
    sample = checkpoint.boundary_sample;
    if (actual_checkpoint_generation != progress.table_generation ||
        checkpoint.uid != ev.uid || checkpoint.rob_key != ev.rob_key ||
        checkpoint.dynamic_epoch != ev.dynamic_epoch ||
        checkpoint.reset_epoch != ev.reset_epoch || sample == 0 || sample > ev.commit_sample) begin
        comparison_progress.checkpoint_incomplete++;
        `uvm_error("VEC_RM_CHECKPOINT", $sformatf("uid=%0d mismatched checkpoint identity",ev.uid))
        return 1;
    end
    foreach (compare_pending_pa[pa]) begin
        if (!reference_memory.read_byte(pa,expected,from_store,producer) ||
            !from_store || producer.uid >= ev.uid ||
            !read_actual_checkpoint_byte(progress.table_generation,ev.uid,64'(pa),
                read_sample,observed,valid,corrupt)) begin
            if (absent++ == 0)
                `uvm_info("VEC_RM_CHECKPOINT_DETAIL",$sformatf("uid=%0d missing PA=%h sample=%0d",ev.uid,pa,sample),UVM_NONE)
        end else if (!valid || corrupt || observed !== expected) begin
            if (bad++ == 0)
                `uvm_info("VEC_RM_CHECKPOINT_DETAIL",$sformatf("uid=%0d PA=%h expected=%h actual=%h corrupt=%0b sample=%0d",
                    ev.uid,pa,expected,observed,corrupt,sample),UVM_NONE)
        end else comparison_progress.checkpoint_bytes++;
    end
    comparison_progress.checkpoints++;
    if (bad != 0) comparison_progress.checkpoint_failed++;
    if (absent != 0 || compare_checkpoint_capacity_lost) comparison_progress.checkpoint_incomplete++;
    if (bad != 0 || absent != 0 || compare_checkpoint_capacity_lost)
        `uvm_error("VEC_RM_CHECKPOINT",$sformatf("uid=%0d sample=%0d different=%0d missing=%0d capacity_lost=%0b",
            ev.uid,sample,bad,absent,compare_checkpoint_capacity_lost))
    else
        `uvm_info("VEC_RM_CHECKPOINT",$sformatf("uid=%0d sample=%0d checked_bytes=%0d",
            ev.uid,sample,compare_pending_pa.num()),UVM_LOW)
    if (!release_actual_checkpoint(progress.table_generation,ev.uid,sample)) begin
        comparison_progress.checkpoint_incomplete++;
        `uvm_error("VEC_RM_CHECKPOINT","checkpoint changed before release")
    end
    if (compare_checkpoints_remaining != 0) compare_checkpoints_remaining--;
    compare_pending_pa.delete();
    compare_checkpoint_capacity_lost = 0;
    return 1;
endfunction

local static function void compare_load_data(input result_expectation_t expected,
    input actual_result_t actual, ref comparison_result_t report, input bit collect_bytes);
    memblock_sync_pkg::dispatch_raw_vec_wb_t wb, tail;
    load_data_expectation_t want;
    load_position_expectation_t pos;
    int unsigned final_vl;
    bit tail_seen, branch_valid;
    tail = actual.terminal.fof_tail_wb_snapshot;
    tail_seen = tail.valid && actual.terminal.fof_tail_written_back;
    final_vl = expected.initial_vl;
    branch_valid = 1;
    if (expected.is_fof) begin
        if (expected.tail_expected && !tail_seen) begin
            compare_note(report,1,"FOF TAIL evidence is absent");
            branch_valid=0;
        end else if (!expected.tail_expected && (tail.valid || actual.terminal.fof_tail_written_back)) begin
            compare_note(report,0,"trapping FOF unexpectedly wrote TAIL");
            branch_valid=0;
        end else if (tail_seen) begin
            final_vl=tail.vl;
            branch_valid=final_vl>=expected.min_final_vl && final_vl<=expected.max_final_vl;
            if (!branch_valid || !tail.vl_wen || tail.vec_wen || tail.v0_wen || tail.exception_vec!=0 ||
                tail.data !== `MEMBLOCK_DUT_VLEN'(final_vl) || tail.vl != actual.terminal.fof_final_vl)
                compare_note(report,0,$sformatf("FOF TAIL vl=%0d payload=%h allowed=%0d..%0d sample=%0d",
                    final_vl,tail.data,expected.min_final_vl,expected.max_final_vl,tail.sample_seq));
        end
    end else if (tail.valid || actual.terminal.fof_tail_written_back)
        compare_note(report,0,"non-FOF Load wrote a TAIL result");

    foreach (expected.load_data[u]) begin
        want=expected.load_data[u];
        if (u>=actual.terminal.uops.size()) continue;
        wb=actual.terminal.uops[u].wb_snapshot;
        if (!wb.valid) continue;
        if (wb.vec_wen!=want.vec_wen || wb.v0_wen!=want.v0_wen || wb.vl_wen!=want.vl_wen ||
            (wb.exception_vec==0 && wb.vl!=want.wb_vl))
            compare_note(report,0,$sformatf("DATA=%0d WB enables/VL actual=%b%b%b/%0d expected=%b%b%b/%0d",
                u,wb.vec_wen,wb.v0_wen,wb.vl_wen,wb.vl,want.vec_wen,want.v0_wen,want.vl_wen,want.wb_vl));
        if (!wb.vmask_valid) compare_note(report,1,$sformatf("DATA=%0d raw WB mask missing",u));
        if (!branch_valid) continue;
        foreach (expected.load_positions[i]) begin
            bit exact_value, whole_old, whole_ones;
            pos=expected.load_positions[i];
            if (pos.result_reg!=want.result_reg) continue;
            if (pos.fault_region && pos.policy==VECTOR_RESULT_MEMORY) continue;
            if (expected.is_fof && !expected.trap && i>=final_vl && i<expected.initial_vl) continue;
            if (pos.width_bytes==0 || pos.result_byte+pos.width_bytes>RESULT_BYTES) continue;
            if (pos.policy inside {VECTOR_RESULT_KEEP_OLD,VECTOR_RESULT_OLD_OR_ONES,VECTOR_RESULT_NO_UPDATE}) begin
                whole_old=1; whole_ones=1;
                for (int b=0; b<pos.width_bytes; b++) begin
                    whole_old &= wb.data[(pos.result_byte+b)*8+:8] === want.old_data[(pos.result_byte+b)*8+:8];
                    whole_ones &= wb.data[(pos.result_byte+b)*8+:8] === 8'hff;
                end
                if (!whole_old && !(pos.policy==VECTOR_RESULT_OLD_OR_ONES && whole_ones))
                    compare_note(report,0,$sformatf("DATA=%0d element=%0d inactive value actual=%h old=%h policy=%0d",
                        u,i,wb.data,want.old_data,pos.policy));
            end else if (pos.source_valid && pos.source_data==u) begin
                for (int b=0; b<pos.width_bytes; b++) begin
                    int lane;
                    lane=pos.result_byte+b;
                    exact_value=want.fixed_bytes[lane] || want.fof_prefix_bytes[lane];
                    // 只留存本次实际执行精确比较的字节，沿用上方 FOF、异常和掩码筛选。
                    if (collect_bytes && exact_value && pos.policy == VECTOR_RESULT_MEMORY)
                        report.checked_bytes.push_back('{i,b,want.data[lane*8+:8],wb.data[lane*8+:8]});
                    if (exact_value && wb.data[lane*8+:8] !== want.data[lane*8+:8])
                        compare_note(report,0,$sformatf("DATA=%0d element=%0d byte=%0d actual=%h expected=%h sample=%0d",
                            u,i,b,wb.data[lane*8+:8],want.data[lane*8+:8],wb.sample_seq));
                end
            end
        end
        // Full ordinary DATA masks have a stable projection; exception/FOF masks
        // may retain request bits beyond the defined successful prefix.
        if (!expected.local_fault && !expected.is_fof && wb.vmask_valid &&
            wb.vmask !== `MEMBLOCK_DUT_VLEN'(want.wb_element_mask))
            compare_note(report,0,$sformatf("DATA=%0d mask actual=%h expected=%h sample=%0d",
                u,wb.vmask,want.wb_element_mask,wb.sample_seq));
    end
endfunction

local static function void compare_store_writes(input result_expectation_t expected,
    input actual_result_t actual, ref comparison_result_t report);
    compare_store_queue_t want[compare_store_key_t];
    compare_store_key_t key;
    store_byte_expectation_t byte_want;
    actual_path_t ev;
    compare_pa_t pa;
    byte unsigned latest[compare_pa_t];
    if (actual.path_capture_lost) begin
        compare_note(report,1,"Store transfer observation lost; cannot establish a complete write set");
        return;
    end
    foreach (expected.store_bytes[i]) begin
        byte_want=expected.store_bytes[i];
        if (byte_want.policy!=STORE_EXPECT_WRITE) continue;
        if (!byte_want.pa_known || !byte_want.source_valid) begin
            compare_note(report,1,"expected store byte has no PA or source");
            continue;
        end
        key='{source_data:byte_want.source_data,pa:byte_want.pa};
        want[key].push_back(byte_want);
    end
    foreach (actual.events[i]) begin
        ev=actual.events[i];
        if (ev.raw.kind==CMO_PATH_SQ_UNCACHE_REQUEST) begin
            compare_note(report,0,$sformatf("unexpected vector Store uncache request PA=%h",ev.raw.addr));
            continue;
        end
        if (ev.raw.kind!=CMO_PATH_SQ_SBUFFER || ev.raw.qual[1]===1'b0) continue;
        if (ev.raw.qual[1]!==1'b1 || $isunknown({ev.raw.mask,ev.raw.addr}) || !ev.has_data_index) begin
            compare_note(report,1,"indeterminate vector Store transfer");
            continue;
        end
        if (ev.raw.qual[0]!==1'b0 || ev.raw.addr[63:48]!=0) begin
            compare_note(report,0,$sformatf("unexpected vector Store transfer shape PA=%h",ev.raw.addr));
            continue;
        end
        for (int b=0; b<64; b++) if (ev.raw.mask[b]) begin
            // SBuffer selects a 16-byte word with address bits above bit 3.
            pa={ev.raw.addr[47:4],4'b0}+compare_pa_t'(b);
            key='{source_data:ev.data_index,pa:pa};
            if (!want.exists(key) || want[key].size()==0)
                compare_note(report,0,$sformatf("extra Store byte DATA=%0d PA=%h mask=%h sample=%0d",
                    ev.data_index,pa,ev.raw.mask,ev.sample));
            else begin
                byte_want=want[key].pop_front();
                if (ev.raw.data[b*8+:8] !== byte_want.value)
                    compare_note(report,0,$sformatf("Store DATA=%0d element=%0d PA=%h expected=%h actual=%h sample=%0d",
                        ev.data_index,byte_want.position,pa,byte_want.value,ev.raw.data[b*8+:8],ev.sample));
            end
            latest[pa]=ev.raw.data[b*8+:8];
        end
    end
    foreach (want[k]) if (want[k].size()!=0)
        compare_note(report,0,$sformatf("missing Store bytes DATA=%0d PA=%h remaining=%0d",
            k.source_data,k.pa,want[k].size()));
    foreach (expected.store_final[i]) begin
        byte_want=expected.store_final[i];
        if (latest.exists(byte_want.pa) && latest[byte_want.pa] !== byte_want.value)
            compare_note(report,0,$sformatf("wrong same-macro Store winner PA=%h expected=%h actual=%h",
                byte_want.pa,byte_want.value,latest[byte_want.pa]));
    end
endfunction

static function void compare_vector_result(input result_expectation_t expected,
    input actual_result_t actual, output comparison_result_t report, input bit collect_bytes=0);
    memblock_sync_pkg::dispatch_raw_vec_wb_t wb;
    bit found_fault_position;
    string observed_faults;
    report.different=0; report.missing=0; report.address_samples=0; report.precise_fault_unchecked=0;
    report.first_difference=""; report.first_missing="";
    if (!expected.valid || !actual.terminal.valid || actual.terminal.instance!=expected.instance ||
        actual.reset_epoch!=expected.reset_epoch ||
        actual.terminal.uops.size()!=expected.data_count) begin
        compare_note(report,1,"expected and actual instance or DATA membership differ");
        return;
    end
    if (actual.terminal.fault!=expected.trap || (!expected.trap && !actual.terminal.success))
        compare_note(report,0,$sformatf("macro completion expected trap=%0b actual fault=%0b success=%0b",
            expected.trap,actual.terminal.fault,actual.terminal.success));
    foreach (actual.terminal.uops[u]) begin
        wb=actual.terminal.uops[u].wb_snapshot;
        if (!wb.valid) begin
            if (!(expected.trap && actual.terminal.uops[u].canceled))
                compare_note(report,1,$sformatf("DATA=%0d final WB is absent",u));
            continue;
        end
        if (wb.vuop_idx!=u || {wb.rob_flag,wb.rob_value}!=expected.instance.rob_key ||
            wb.pdest!=actual.terminal.static_input.data_uops[u].pdest)
            compare_note(report,0,$sformatf("DATA=%0d WB identity/tag differs sample=%0d",u,wb.sample_seq));
        if (!expected.trap && wb.exception_vec!=0)
            compare_note(report,0,$sformatf("DATA=%0d unexpected exception=%h",u,wb.exception_vec));
        if (expected.trap && wb.exception_vec!=0)
            observed_faults={observed_faults,$sformatf(" DATA=%0d cause=%h vstart=%0d sample=%0d",
                u,wb.exception_vec,wb.vstart,wb.sample_seq)};
        if (expected.trap && (wb.exception_vec & expected.trap_exception)==expected.trap_exception &&
            wb.vstart==expected.expected_vstart) begin
            found_fault_position=1;
        end
    end
    if (expected.trap && actual.terminal.fault && !found_fault_position)
        compare_note(report,0,$sformatf("no DATA reports expected trap=%h vstart=%0d summary=%h actual:%s",
            expected.trap_exception,expected.expected_vstart,actual.terminal.exception_vec,observed_faults));
    // The macro status ORs cause bits. Never treat it as an independently selected cause.
    report.precise_fault_unchecked=expected.trap && (actual.terminal.fault_count>1 ||
        !found_fault_position);
    if (expected.is_store) compare_store_writes(expected,actual,report);
    else compare_load_data(expected,actual,report,collect_bytes);
endfunction

// Only compare an address when a normal, aligned unit-stride S3 observation
// identifies exactly one DATA and one independently translated 16-byte word.
static function void compare_load_address_subset(input task_view_t item,
    input address_candidate_t address, input actual_result_t actual,
    ref comparison_result_t report);
    typedef bit [34:0] observed_key_t;
    compare_pa_t by_va[observed_key_t];
    bit ambiguous[observed_key_t];
    observed_key_t key;
    address_byte_t ref_byte;
    actual_path_t ev;
    if (!address.valid || address.instance!=actual.terminal.instance) return;
    if (actual.terminal.fault || item.access_plan.fof ||
        item.access_plan.mode!=MEMBLOCK_VEC_MODE_UNIT_STRIDE ||
        item.access_plan.form!=MEMBLOCK_VEC_FORM_NORMAL || item.static_input.base_addr[3:0]!=0) return;
    foreach (address.positions[i]) foreach (address.positions[i].bytes_by_offset[b]) begin
        ref_byte=address.positions[i].bytes_by_offset[b];
        if (!ref_byte.evaluated || !ref_byte.pa_valid || ref_byte.exception_vec!=0) continue;
        key={7'(address.positions[i].source_data_uop),ref_byte.effective_vaddr[31:4]};
        if (by_va.exists(key) && by_va[key][47:4]!=ref_byte.paddr[47:4]) ambiguous[key]=1;
        by_va[key]={ref_byte.paddr[47:4],4'b0};
    end
    foreach (actual.events[i]) begin
        ev=actual.events[i];
        if (!ev.has_data_index || !load_pa_sample_is_qualified(ev.raw)) continue;
        key={7'(ev.data_index),ev.raw.aux[31:4]};
        if (!by_va.exists(key) || ambiguous.exists(key)) continue;
        report.address_samples++;
        if ({ev.raw.addr[63:4],4'b0} !== 64'(by_va[key]))
            compare_note(report,0,$sformatf("Load DATA=%0d VA_low=%h PA_word=%h expected=%h sample=%0d",
                ev.data_index,ev.raw.aux,ev.raw.addr[63:4],by_va[key],ev.sample));
    end
endfunction

// 两侧可独立推进。用本宏取数时保存的来源匹配通过比较的字节。
local function void record_dual_comparison(input task_view_t item, const ref comparison_result_t report);
    string op;
    memory_candidate_t candidate;
    memory_byte_t source;
    exact_load_byte_t checked_byte;
    bit masked;
    case (item.access_plan.form)
        MEMBLOCK_VEC_FORM_WHOLE_REGISTER: op="whole";
        MEMBLOCK_VEC_FORM_MASK_LOAD: op="mask";
        MEMBLOCK_VEC_FORM_FOF: op="fof";
        default: case (item.access_plan.mode)
            MEMBLOCK_VEC_MODE_UNIT_STRIDE: op="unit";
            MEMBLOCK_VEC_MODE_STRIDED: op="strided";
            MEMBLOCK_VEC_MODE_INDEXED_ORDERED: op="ordered";
            MEMBLOCK_VEC_MODE_INDEXED_UNORDERED: op="unordered";
            default: op="unknown";
        endcase
    endcase
    masked=0;
    foreach (item.access_plan.positions[i])
        if (item.access_plan.positions[i].kind==VECTOR_POSITION_MASK_OFF) masked=1;
    scalar_peer.dual_compared(item.uid,item.instance.dynamic_epoch,item.instance.rob_key,
        current_result.is_store ? {"vs_",op} : {"vl_",op},1,current_result.trap,masked);
    // 只统计已通过正式比较的首个异常字节，屏蔽元素、页异常和权限 AF 不抵覆盖。
    if (current_result.trap && current_result.trap_exception[current_result.is_store ? 7 : 5]) begin
        address_candidate_t address;
        address_position_t pos;
        if (read_address_candidate(item.instance,address) &&
            current_result.fault_position<address.positions.size()) begin
            pos=address.positions[current_result.fault_position];
            foreach (pos.bytes_by_offset[b]) begin
                if (pos.bytes_by_offset[b].exception_vec==0) continue;
                if (pos.bytes_by_offset[b].uncache_af)
                    scalar_peer.record_vector_uncache_af(pos.bytes_by_offset[b].pbmt==1);
                break;
            end
        end
    end
    if (current_result.is_store || report.checked_bytes.size()==0) return;
    if (!memory_by_uid.exists(item.uid) || memory_by_uid[item.uid].instance!=item.instance) begin
        `uvm_error("RM_DUAL_COVERAGE","向量 Load 缺少同实例取数记录")
        return;
    end
    candidate=memory_by_uid[item.uid];
    foreach (report.checked_bytes[k]) begin
        checked_byte=report.checked_bytes[k];
        if (checked_byte.position>=candidate.positions.size() ||
            checked_byte.offset>=candidate.positions[checked_byte.position].bytes_by_offset.size()) begin
            `uvm_error("RM_DUAL_COVERAGE","向量 Load 比较坐标超界")
            return;
        end
        source=candidate.positions[checked_byte.position].bytes_by_offset[checked_byte.offset];
        if (!source.valid || source.value!=checked_byte.expected_value) begin
            `uvm_error("RM_DUAL_COVERAGE","向量 Load 取数字节和比较字节不一致")
            return;
        end
        if (source.from_store && source.producer_table_generation==item.instance.table_generation)
            scalar_peer.dual_load_source(1,source.producer_uid,item.uid,source.paddr,
                checked_byte.expected_value,checked_byte.actual_value,checked_byte.position,checked_byte.offset);
    end
endfunction

// 仅显式开启时，将独立预期和实际证据按同一动态宏输出。禁止回写激励。
local function void element_evidence(input task_view_t item, input actual_result_t actual);
    address_candidate_t addr_plan;
    address_byte_t rb;
    actual_path_t ev;
    store_byte_expectation_t sb;
    int unsigned limit;
    if (!read_address_candidate(item.instance,addr_plan) || !addr_plan.valid ||
        addr_plan.instance != actual.terminal.instance || actual.path_capture_lost)
        `uvm_fatal("VEC_ELEMENT", "missing address plan or incomplete path")
    limit=current_result.initial_vl;
    if (current_result.is_fof && actual.terminal.fof_tail_written_back)
        limit=actual.terminal.fof_final_vl;
    memblock_sync_pkg::common_emit($sformatf(
        "VX %0d %0d %0h %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d %0d",
        item.uid,item.instance.dynamic_epoch,item.instance.rob_key,current_result.is_store,
        item.access_plan.form,item.access_plan.mode,current_result.initial_vl,limit,
        current_result.local_fault,current_result.fault_position,current_result.trap,
        current_result.min_final_vl,current_result.max_final_vl,item.static_input.cfg.vstart,
        item.static_input.cfg.vm,item.instance.table_generation,item.reset_epoch));
    memblock_sync_pkg::common_emit($sformatf("VI %h %h %0d %0d %0d %0d %0d %0d",
        item.static_input.cfg.src_mask,item.static_input.cfg.stride,item.access_plan.positions[0].width_bytes,
        item.access_plan.lsq_flow_reservation,current_result.data_count,
        actual.terminal.fof_tail_written_back,item.static_input.cfg.nf,item.static_input.cfg.veew));
    foreach (item.static_input.data_uops[u])
        memblock_sync_pkg::common_emit($sformatf("VD %0d %h %h",u,
            item.static_input.data_uops[u].indexedSrc1,item.static_input.data_uops[u].src2));
    foreach (addr_plan.positions[i]) foreach (addr_plan.positions[i].bytes_by_offset[b]) begin
        rb=addr_plan.positions[i].bytes_by_offset[b];
        memblock_sync_pkg::common_emit($sformatf("VR %0d %0d %0d %h %0d %h %h",
            addr_plan.positions[i].position_idx,b,addr_plan.positions[i].source_data_uop,
            rb.effective_vaddr,rb.evaluated && rb.pa_valid,rb.paddr,rb.exception_vec));
    end
    foreach (current_result.store_bytes[j]) begin
        sb=current_result.store_bytes[j];
        if (sb.policy==STORE_EXPECT_WRITE)
            memblock_sync_pkg::common_emit($sformatf("VW %0d %0d %0d %h %h",
                sb.position,sb.byte_offset,sb.source_data,sb.pa,sb.value));
    end
    foreach (actual.events[k]) begin
        ev=actual.events[k];
        if (ev.raw.kind==CMO_PATH_LOAD_S3 && ev.has_data_index && load_pa_sample_is_qualified(ev.raw))
            memblock_sync_pkg::common_emit($sformatf("VL %0d %0d %0d %h %h %h %h %h %h %h %h",
                ev.sample,ev.raw.port_id,ev.data_index,ev.raw.vec_va,ev.raw.addr,ev.raw.mask,
                ev.raw.vec_elem,ev.raw.vec_inside,ev.raw.vec_access,ev.raw.vec_retry,ev.raw.lq));
        if (element_split_return(ev.raw))
            memblock_sync_pkg::common_emit($sformatf("VB %0d %0d %0d %h %h %h %h %h %h %h %h %h",
                ev.sample,ev.raw.port_id,ev.data_index,ev.raw.vec_va,ev.raw.addr,ev.raw.mask,
                ev.raw.vec_elem,ev.raw.vec_inside,ev.raw.vec_access,ev.raw.vec_retry,ev.raw.lq,ev.raw.qual));
        if (ev.raw.kind==CMO_PATH_SQ_SBUFFER && ev.raw.qual[1]===1'b1)
            memblock_sync_pkg::common_emit($sformatf("VS %0d %0d %0d %h %h %h %0d %0d",
                ev.sample,ev.raw.port_id,ev.data_index,ev.raw.addr,ev.raw.mask,ev.raw.data,
                ev.sq_offset,ev.attempt));
    end
    memblock_sync_pkg::common_emit($sformatf("VEND %0d %0d",item.uid,item.instance.dynamic_epoch));
endfunction

local function void service_comparison();
    task_view_t item;
    address_candidate_t address;
    actual_result_t actual;
    comparison_result_t report;
    memblock_uid_t uid;
    uid=memory_progress.next_uid;
    if (!current_result.valid || current_result.instance.uid!=uid ||
        !tasks_by_uid.exists(uid)) return;
    item=tasks_by_uid[uid];
    if (!read_actual_result(item.instance,actual)) return;
    if (actual_sample < actual.terminal.retire_sample) return;
    compare_vector_result(current_result,actual,report,scalar_peer!=null);
    if (memblock_sync_pkg::common_enabled && $test$plusargs("vec_element_trace=1"))
        element_evidence(item,actual);
    comparison_progress.checked++;
    if (current_result.is_store) begin
        comparison_progress.stores++;
        foreach (current_result.store_final[i])
            track_checkpoint_byte(current_result.store_final[i].pa);
    end else begin
        comparison_progress.loads++;
        comparison_progress.load_addr_partial++;
        if (read_address_candidate(item.instance,address))
            compare_load_address_subset(item,address,actual,report);
        comparison_progress.load_addr_checked+=report.address_samples;
    end
    if (current_result.trap) comparison_progress.faults++;
    if (current_result.is_fof) comparison_progress.fof++;
    if (current_result.trap && report.different!=0 &&
        $test$plusargs("vec_rm_error_trace") &&
        read_address_candidate(item.instance,address)) begin
        if (current_result.fault_position < address.positions.size()) begin
            int position;
            position=current_result.fault_position;
            foreach (address.positions[position].bytes_by_offset[b])
                `uvm_info("VEC_RM_FAULT_TRACE",$sformatf("uid=%0d position=%0d DATA=%0d byte=%0d VA=%h cause=%h",
                    uid,position,address.positions[position].source_data_uop,b,
                    address.positions[position].bytes_by_offset[b].effective_vaddr,
                    address.positions[position].bytes_by_offset[b].exception_vec),UVM_NONE)
        end
        foreach (actual.terminal.uops[u])
            `uvm_info("VEC_RM_FAULT_TRACE",$sformatf("uid=%0d DATA=%0d canceled=%0b valid=%0b wb_cause=%h wb_vstart=%0d sample=%0d",
                uid,u,actual.terminal.uops[u].canceled,actual.terminal.uops[u].wb_snapshot.valid,
                actual.terminal.uops[u].wb_snapshot.exception_vec,actual.terminal.uops[u].wb_snapshot.vstart,
                actual.terminal.uops[u].wb_snapshot.sample_seq),UVM_NONE)
    end
    if (report.precise_fault_unchecked) comparison_progress.precise_fault_unchecked++;
    if (report.different != 0 && !current_result.is_store && $test$plusargs("vec_rm_compare_trace")) begin
        `uvm_info("VEC_RM_COMPARE_TRACE", $sformatf(
            "uid=%0d form=%0d mode=%0d vsew=%0d veew=%0d lmul_x8=%0d emul_x8=%0d D=%0d F=%0d VL=%0d",
            uid, item.access_plan.form, item.access_plan.mode,
            item.static_input.cfg.vsew, item.static_input.cfg.veew,
            item.static_input.lmul_x8, item.static_input.emul_x8, current_result.data_count,
            item.access_plan.lsq_flow_reservation, current_result.initial_vl), UVM_NONE)
        foreach (current_result.load_data[u])
            if (u < actual.terminal.uops.size())
                `uvm_info("VEC_RM_COMPARE_TRACE", $sformatf(
                    "uid=%0d DATA=%0d expected_mask=%h actual_mask=%h expected_data=%h actual_data=%h",
                    uid, u, current_result.load_data[u].wb_element_mask, actual.terminal.uops[u].wb_snapshot.vmask,
                    current_result.load_data[u].data, actual.terminal.uops[u].wb_snapshot.data), UVM_NONE)
    end
    if (scalar_peer!=null && report.different==0 && report.missing==0)
        record_dual_comparison(item,report);
    if (report.different!=0) comparison_progress.failed++;
    if (report.missing!=0) comparison_progress.incomplete++;
    if (report.different!=0 || report.missing!=0)
        `uvm_error("VEC_RM_COMPARE",$sformatf("generation=%0d uid=%0d epoch=%0d ROB=%h %s different=%0d missing=%0d first_difference=%s first_missing=%s",
            item.instance.table_generation,uid,item.instance.dynamic_epoch,item.instance.rob_key,
            current_result.is_store?"Store":"Load",report.different,report.missing,
            report.first_difference,report.first_missing))
    compare_releasing=1;
    if (!release_retained(item.instance)) begin
        material_loss=1;
        `uvm_fatal("VEC_RM_COMPARE","checked instance could not be released")
    end
    compare_releasing=0;
endfunction

local function void audit_comparison();
    bit clean;
    clean = !material_loss && !reset_blocked &&
        memory_progress.next_uid==progress.main_count &&
        comparison_progress.checked==progress.load_count+progress.store_count &&
        comparison_progress.failed==0 && comparison_progress.incomplete==0 &&
        comparison_progress.checkpoint_failed==0 && comparison_progress.checkpoint_incomplete==0 &&
        compare_checkpoints_remaining==0 && compare_pending_pa.num()==0;
    if (scalar_peer!=null && scalar_peer.vector_consumed!=comparison_progress.checked) clean=0;
    if (scalar_peer!=null) begin
        scalar_peer.dual_audit(comparison_progress.checked);
        scalar_peer.audit_dual_uncache();
        scalar_peer.audit_dual_special();
    end
    if (!clean)
        `uvm_error("VEC_RM_COMPARE_RESIDUAL",$sformatf("cursor=%0d/%0d checked=%0d failed=%0d incomplete=%0d pending_checkpoints=%0d",
            memory_progress.next_uid,progress.main_count,comparison_progress.checked,
            comparison_progress.failed,comparison_progress.incomplete,compare_checkpoints_remaining))
    `uvm_info("VEC_RM_COMPARE_SUMMARY",$sformatf(
        "result=%s checked=%0d Load=%0d Store=%0d fault=%0d FOF=%0d failed=%0d incomplete=%0d checkpoints=%0d checkpoint_bytes=%0d load_PA_subset=%0d load_PA_full=NOT_RUN ordered_index_order=NOT_RUN ambiguous_trap_selection=%0d",
        clean?"PASS_CONFIGURED_SCOPE":"FAIL",comparison_progress.checked,comparison_progress.loads,
        comparison_progress.stores,comparison_progress.faults,comparison_progress.fof,
        comparison_progress.failed,comparison_progress.incomplete,comparison_progress.checkpoints,
        comparison_progress.checkpoint_bytes,comparison_progress.load_addr_checked,
        comparison_progress.precise_fault_unchecked),UVM_NONE)
endfunction
