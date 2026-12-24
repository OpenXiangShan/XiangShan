`ifndef MEMBLOCK_VECTOR_RM_ACTUAL_DIRECTED_VSEQ_SV
`define MEMBLOCK_VECTOR_RM_ACTUAL_DIRECTED_VSEQ_SV

class memblock_vector_actual_fixture;
    localparam int STORE_PAIR=0, STORE_MASK_OFF=1, FOF_SHORT=2, FOF_TRAP=3,
                   STORE_LOST_SAMPLE=4, LOAD_CROSS_PAGE=5, STORE_VL_ZERO=6,
                   LOAD_VL_ZERO=7, STORE_FAULT_PREFIX=8, LOAD_SPARSE_MASK=9,
                   LOAD_CROSS16_UNALIGNED=10, LOAD_INDEXED_ORDERED=11;
    localparam bit [63:0] STORE_VA = 64'h8000_4000;
    localparam bit [63:0] FAULT_PAGE = 64'h8000_8000;
    static function int scenario();
        int value;
        if (!$value$plusargs("VEC_RM_ACTUAL_CASE=%d",value) || !(value inside {[0:11]}))
            `uvm_fatal("VEC_RM_ACTUAL_DIRECTED", "select VEC_RM_ACTUAL_CASE=0..11")
        return value;
    endfunction
    static function bit is_store_case(input int value);
        return value inside {STORE_PAIR,STORE_MASK_OFF,STORE_LOST_SAMPLE,STORE_VL_ZERO,STORE_FAULT_PREFIX};
    endfunction
endclass

// Drop the older write only from the vector RM's acquisition stream. The
// shared monitor item, DUT transfer, and downstream checkpoint are untouched.
class memblock_vector_rm_actual_drop_fixture extends memblock_vector_rm;
    `uvm_component_utils(memblock_vector_rm_actual_drop_fixture)
    int unsigned dropped_bytes;
    function new(string name,uvm_component parent); super.new(name,parent); endfunction

    virtual function void write_vector_actual(input cmo_path_agent_pkg::cmo_path_agent_xaction batch);
        cmo_path_agent_pkg::cmo_path_agent_xaction filtered;
        cmo_path_agent_dec::cmo_path_probe_t event_item;
        memblock_rm_readonly_api::vector_instance_view_t instance;
        memblock_sq_key_t sq;
        int unsigned data_idx, offset, attempt;
        bit nonvector;
        if (batch == null || batch.reset_active || batch.events.size()==0) begin
            super.write_vector_actual(batch);
            return;
        end
        filtered=new("filtered_actual_path");
        filtered.sample_seq=batch.sample_seq;
        filtered.reset_generation=batch.reset_generation;
        filtered.reset_active=batch.reset_active;
        foreach (batch.events[i]) begin
            event_item=batch.events[i];
            if (event_item.kind == cmo_path_agent_dec::CMO_PATH_SQ_SBUFFER &&
                event_item.qual[1] === 1'b1 &&
                memblock_rm_readonly_api::get().read_vector_sq_effect_owner(event_item.sq,
                    event_item.state[6:0],batch.sample_seq,instance,sq,data_idx,offset,attempt,nonvector) &&
                instance.uid==0) begin
                dropped_bytes+=$countones(event_item.mask);
                mark_actual_path_loss(instance);
                continue;
            end
            filtered.events.push_back(event_item);
        end
        super.write_vector_actual(filtered);
    endfunction
endclass

// The page fault is produced by the real PTW-responder path, not by a synthetic WB.
class memblock_vector_actual_fault_builder extends tlb_map_builder;
    `uvm_object_utils(memblock_vector_actual_fault_builder)
    function new(string name="memblock_vector_actual_fault_builder"); super.new(name); endfunction
    virtual function void fill_faults(input bit [1:0] s2xlate, ref memblock_tlb_entry entry);
        super.fill_faults(s2xlate,entry);
        if (entry.lookup_key.vpn == 38'(memblock_vector_actual_fixture::FAULT_PAGE >> 12)) begin
            entry.fault_raw_s1_pf = 1;
            entry.fault_effective_s1_pf = 1;
            entry.fault_stage_selected = memblock_tlb_entry::MEMBLOCK_TLB_FAULT_STAGE_S1;
        end
    endfunction
endclass

class memblock_vector_actual_directed_main extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_vector_actual_directed_main)
    function new(string name="memblock_vector_actual_directed_main"); super.new(name); endfunction

    function main_control_transaction make_vector(input memblock_uid_t uid, input bit store, enabled,
        input bit [63:0] va, input byte unsigned value, input memblock_vec_form_e form,
        input int unsigned vl, input bit [2:0] vlmul,
        input memblock_vec_mode_e mode=MEMBLOCK_VEC_MODE_UNIT_STRIDE);
        main_control_transaction tr;
        tr = main_control_transaction::type_id::create($sformatf("directed_vector_%0d",uid));
        tr.uid=uid; tr.robIdx_value=MEMBLOCK_ROB_VALUE_W'(uid);
        tr.op_class=store ? MEMBLOCK_OP_CLASS_V_STORE : MEMBLOCK_OP_CLASS_V_LOAD;
        tr.src_0=va; tr.imm=0; tr.update_vaddr();
        tr.vec_table=memblock_vector_table::type_id::create("directed_table");
        tr.vec_table.static_cfg.v_form=form;
        tr.vec_table.static_cfg.v_mode=mode;
        tr.vec_table.static_cfg.vsew=2; tr.vec_table.static_cfg.veew=2;
        tr.vec_table.static_cfg.vlmul=vlmul;
        tr.vec_table.static_cfg.vl=vl;
        tr.vec_table.static_cfg.vm=enabled;
        tr.vec_table.static_cfg.src_mask=enabled ? '1 : '0;
        if (!memblock_vector_table::derive_shape(tr.vec_table.static_cfg,
            tr.vec_table.static_cfg.v_form, tr.vec_table.static_cfg.v_mode, tr.vec_table.layout))
            `uvm_fatal("VEC_RM_ACTUAL_DIRECTED", "directed vector shape is invalid")
        memblock_vector_static_builder::build_uops(tr,seq_csr_common::get_vector_gen_cfg());
        foreach (tr.vec_table.uop[i]) tr.vec_table.uop[i].src2={16{value}};
        return tr;
    endfunction

    // 元素号递增、地址递减，区分元素映射和地址大小。
    function main_control_transaction make_ordered_indexed_load();
        main_control_transaction tr;
        tr=make_vector(0,0,1,memblock_vector_actual_fixture::STORE_VA,8'h33,
            MEMBLOCK_VEC_FORM_NORMAL,8,3'd1,MEMBLOCK_VEC_MODE_INDEXED_ORDERED);
        foreach (tr.vec_table.uop[u]) begin
            for (int slot=0;slot<4;slot++)
                tr.vec_table.uop[u].indexedSrc1[slot*32+:32]=32'(28-((u*4+slot)*4));
        end
        return tr;
    endfunction

    virtual task build_main_table();
        int scenario;
        main_control_transaction tr;
        scenario=memblock_vector_actual_fixture::scenario();
        ensure_dispatch_runtime_helpers();
        clear_manual_main_table();
        if (scenario==memblock_vector_actual_fixture::STORE_FAULT_PREFIX) begin
            set_manual_main_transaction(0, make_vector(0,1,1,
                memblock_vector_actual_fixture::FAULT_PAGE-64'd16,8'h11,
                MEMBLOCK_VEC_FORM_NORMAL,8,3'd1));
        end else if (memblock_vector_actual_fixture::is_store_case(scenario)) begin
            set_manual_main_transaction(0, make_vector(0,1,scenario!=memblock_vector_actual_fixture::STORE_MASK_OFF,
                memblock_vector_actual_fixture::STORE_VA,8'h11,MEMBLOCK_VEC_FORM_NORMAL,
                scenario==memblock_vector_actual_fixture::STORE_VL_ZERO ? 0 : 4,3'd0));
            set_manual_main_transaction(1, make_vector(1,1,1,
                memblock_vector_actual_fixture::STORE_VA,8'h22,MEMBLOCK_VEC_FORM_NORMAL,4,3'd0));
            set_manual_main_transaction(2, make_control_main_transaction("actual_checkpoint",2,
                MEMBLOCK_OP_CLASS_CHECK_STORE,'{flag:1'b0,value:MEMBLOCK_ROB_VALUE_W'(2)}));
        end else if (scenario==memblock_vector_actual_fixture::LOAD_CROSS_PAGE) begin
            set_manual_main_transaction(0, make_vector(0,0,1,
                memblock_vector_actual_fixture::FAULT_PAGE-64'd16,8'h33,MEMBLOCK_VEC_FORM_NORMAL,8,3'd1));
        end else if (scenario==memblock_vector_actual_fixture::LOAD_VL_ZERO) begin
            set_manual_main_transaction(0, make_vector(0,0,1,
                memblock_vector_actual_fixture::FAULT_PAGE,8'h33,MEMBLOCK_VEC_FORM_NORMAL,0,3'd1));
        end else if (scenario==memblock_vector_actual_fixture::LOAD_SPARSE_MASK) begin
            tr=make_vector(0,0,1,memblock_vector_actual_fixture::STORE_VA,8'h33,
                MEMBLOCK_VEC_FORM_NORMAL,8,3'd1);
            tr.vec_table.static_cfg.vm=0;
            tr.vec_table.static_cfg.src_mask=128'h99;
            set_manual_main_transaction(0,tr);
        end else if (scenario==memblock_vector_actual_fixture::LOAD_CROSS16_UNALIGNED) begin
            tr=make_vector(0,0,1,memblock_vector_actual_fixture::STORE_VA+64'd3,8'h33,
                MEMBLOCK_VEC_FORM_NORMAL,8,3'd1);
            tr.vec_table.base_aligned=0;
            set_manual_main_transaction(0,tr);
        end else if (scenario==memblock_vector_actual_fixture::LOAD_INDEXED_ORDERED) begin
            set_manual_main_transaction(0,make_ordered_indexed_load());
        end else begin
            set_manual_main_transaction(0, make_vector(0,0,1,
                memblock_vector_actual_fixture::FAULT_PAGE-(scenario==2 ? 64'd16 : 64'd0),8'h33,
                MEMBLOCK_VEC_FORM_FOF,8,3'd1));
        end
        import_manual_main_table();
        check_main_table_control_policy("memblock_vector_actual_directed");
        if (memblock_sync_pkg::uses_control_barrier_topology())
            control_barrier_service.initialize_control_runtime_bootstrap();
    endtask
endclass

class memblock_vector_rm_actual_directed_vseq extends memblock_vector_rm_result_stage_vseq;
    `uvm_object_utils(memblock_vector_rm_actual_directed_vseq)
    int scenario;
    bit old_write_seen, young_write_seen, checkpoint_seen, fof_seen, cross_page_seen;
    bit vl_zero_seen, store_fault_seen, sparse_mask_seen, cross16_unaligned_seen;
    bit ordered_index_seen;
    bit [47:0] shared_pa;
    function new(string name="memblock_vector_rm_actual_directed_vseq"); super.new(name); endfunction

    virtual function void prepare_memory_stage(input memblock_vector_rm rm);
        scenario=memblock_vector_actual_fixture::scenario();
        if (scenario inside {memblock_vector_actual_fixture::STORE_FAULT_PREFIX,
                             memblock_vector_actual_fixture::FOF_SHORT,
                             memblock_vector_actual_fixture::FOF_TRAP,
                             memblock_vector_actual_fixture::LOAD_VL_ZERO})
            uvm_factory::get().set_type_override_by_type(tlb_map_builder::get_type(),
                memblock_vector_actual_fault_builder::get_type());
        check_actual_stage=1;
        if (uses_production_comparison()) rm.enable_comparison();
        else rm.enable_actual_stage();
    endfunction

    virtual task start_main_dispatch_sequence();
        memblock_vector_actual_directed_main main_seq;
        `uvm_do_on(main_seq, p_sequencer)
    endtask

    function void check_ordered_index_addresses(input memblock_vector_rm rm,
        input memblock_vector_rm::task_view_t item, input memblock_vector_rm::actual_result_t actual);
        memblock_vector_rm::address_candidate_t address;
        memblock_vector_rm::actual_path_t ev;
        bit [47:0] expected_pa[8];
        bit [7:0] seen;
        int unsigned samples;
        require_stage(!actual.path_capture_lost && !actual.terminal.fault && actual.terminal.success &&
            item.access_plan.mode==MEMBLOCK_VEC_MODE_INDEXED_ORDERED &&
            item.access_plan.ordered && item.access_plan.active_access_count==8 &&
            item.access_plan.data_uop_num==2 && item.access_plan.positions.size()==8,
            "ordered-index Load did not retain its real two-DATA execution plan");
        require_stage(rm.read_address_candidate(item.instance,address) && address.valid &&
            address.positions.size()==8,"ordered-index Load has no PA candidate");
        for (int pos=0;pos<8;pos++) begin
            bit [63:0] expected_va;
            expected_va=memblock_vector_actual_fixture::STORE_VA+64'(28-pos*4);
            require_stage(item.access_plan.positions[pos].needs_memory &&
                item.access_plan.positions[pos].vaddr==expected_va &&
                item.access_plan.positions[pos].source_data_uop==pos/4 &&
                item.access_plan.positions[pos].index_value==64'(28-pos*4),
                $sformatf("ordered-index element %0d lost its index/address/DATA mapping",pos));
            require_stage(address.positions[pos].bytes_by_offset.size()==4,
                "ordered-index element did not translate to four physical bytes");
            expected_pa[pos]=address.positions[pos].bytes_by_offset[0].paddr[47:0];
            for (int b=0;b<4;b++)
                require_stage(address.positions[pos].bytes_by_offset[b].pa_valid &&
                    address.positions[pos].bytes_by_offset[b].paddr==64'(expected_pa[pos])+64'(b),
                    "ordered-index element has an invalid or noncontiguous PA");
        end
        foreach (actual.events[i]) begin
            int pos;
            logic [31:0] offset;
            ev=actual.events[i];
            // S2可包含翻译未命中的尝试；只比较正常cache S3的最终出队样本。
            if (ev.raw.kind!=cmo_path_agent_dec::CMO_PATH_LOAD_S3 ||
                $isunknown(ev.raw.qual[13:0]) ||
                !(ev.raw.qual[0] && ev.raw.qual[1] && ev.raw.qual[2] && ev.raw.qual[3] &&
                  !ev.raw.qual[7] && ev.raw.qual[8] && ev.raw.qual[9] && ev.raw.qual[12] &&
                  !ev.raw.qual[13])) continue;
            offset=ev.raw.aux-memblock_vector_actual_fixture::STORE_VA[31:0];
            require_stage(ev.has_data_index && !$isunknown({offset,ev.raw.addr,ev.raw.mask}) &&
                offset<=28 && offset[1:0]==0,
                $sformatf("unexpected qualified ordered-index S3 VA=%h sample=%0d",ev.raw.aux,ev.sample));
            pos=7-int'(offset>>2);
            require_stage(ev.data_index==pos/4 &&
                ev.raw.addr[63:4]=={16'b0,expected_pa[pos][47:4]} &&
                ev.raw.mask==(64'hf<<expected_pa[pos][3:0]),
                $sformatf("ordered-index S3 element=%0d DATA=%0d PA=%h expected_PA=%h mask=%h sample=%0d",
                    pos,ev.data_index,ev.raw.addr,expected_pa[pos],ev.raw.mask,ev.sample));
            seen[pos]=1;
            samples++;
        end
        require_stage(seen=='1,$sformatf("ordered-index S3 missing element evidence seen=%b",seen));
        ordered_index_seen=1;
        `uvm_info("VEC_RM_ORDERED_INDEX_PA_PASS",$sformatf("elements=%0d bytes=%0d samples=%0d DATA=2 order=NOT_RUN",
            $countones(seen),4*$countones(seen),samples),UVM_NONE)
    endfunction

    virtual task check_memory_stage(input memblock_vector_rm rm, input memblock_vector_rm::task_view_t item);
        memblock_vector_rm::actual_result_t actual;
        memblock_vector_rm::actual_path_t ev;
        bit touched[bit [47:0]];
        bit [47:0] pa;
        int bytes_seen;
        super.check_memory_stage(rm,item);
        require_stage(rm.read_actual_result(item.instance,actual), "directed actual evidence missing");
        if (scenario==memblock_vector_actual_fixture::STORE_FAULT_PREFIX) begin
            int unsigned written_bytes;
            require_stage(actual.terminal.fault && !actual.terminal.success &&
                actual.terminal.uops.size()==2 && actual.terminal.uops[0].wb_snapshot.valid &&
                actual.terminal.uops[0].wb_snapshot.exception_vec==0 &&
                actual.terminal.uops[1].wb_snapshot.valid &&
                actual.terminal.uops[1].wb_snapshot.exception_vec[13] &&
                actual.terminal.uops[1].wb_snapshot.vstart==4,
                "cross-page Store did not return a normal prefix DATA and a precise next-DATA PF");
            foreach (actual.events[i]) begin
                ev=actual.events[i];
                if (ev.raw.kind!=cmo_path_agent_dec::CMO_PATH_SQ_SBUFFER ||
                    ev.raw.qual[1]!==1'b1 || $isunknown({ev.raw.addr,ev.raw.mask})) continue;
                for (int b=0;b<64;b++) if (ev.raw.mask[b]===1'b1) begin
                    pa={ev.raw.addr[47:4],4'b0}+48'(b);
                    require_stage(pa<memblock_vector_actual_fixture::FAULT_PAGE &&
                        ev.raw.data[b*8+:8]==8'h11,
                        "faulting Store suffix produced an actual write byte");
                    written_bytes++;
                end
            end
            require_stage(written_bytes==16,
                "cross-page Store did not retain exactly the 16-byte legal prefix");
            store_fault_seen=1;
        end else if (memblock_vector_actual_fixture::is_store_case(scenario)) begin
            foreach (actual.events[i]) begin
                ev=actual.events[i];
                if (ev.raw.kind != cmo_path_agent_dec::CMO_PATH_SQ_SBUFFER ||
                    ev.raw.qual[1] !== 1'b1) continue;
                for (int b=0; b<16; b++) if (ev.raw.mask[b] === 1'b1) begin
                    pa=48'(ev.raw.addr)+48'(b);
                    require_stage(!touched.exists(pa), "duplicate Store byte in directed record");
                    touched[pa]=1;
                    bytes_seen++;
                    require_stage(ev.raw.data[b*8+:8] === (item.uid==0 ? 8'h11 : 8'h22),
                        "Store byte came from the wrong UID");
                    if (b==0) begin
                        if (item.uid==1 && old_write_seen)
                            require_stage(pa==shared_pa,"the two stores did not alias");
                        shared_pa=pa;
                    end
                end
            end
            require_stage(bytes_seen==(item.uid==0 && scenario!=memblock_vector_actual_fixture::STORE_PAIR ? 0 : 16),
                "unexpected actual byte count or younger write substituted for older");
            if (item.uid==0) old_write_seen=bytes_seen!=0;
            else young_write_seen=bytes_seen!=0;
        end else if (scenario==memblock_vector_actual_fixture::FOF_SHORT) begin
                require_stage(!actual.terminal.fault && actual.terminal.fof_tail_written_back &&
                    actual.terminal.fof_tail_wb_snapshot.valid &&
                    actual.terminal.fof_tail_wb_snapshot.vl==4 &&
                    actual.terminal.fof_tail_wb_snapshot.data==128'd4,
                    "FOF did not retain the raw shortened VL=4 TAIL");
            fof_seen=1;
        end else if (scenario==memblock_vector_actual_fixture::FOF_TRAP) begin
                require_stage(actual.terminal.fault && actual.terminal.exception_vec[13] &&
                    actual.terminal.uops[0].wb_snapshot.valid &&
                    actual.terminal.uops[0].wb_snapshot.vstart==0 &&
                    !actual.terminal.fof_tail_written_back && !actual.terminal.fof_tail_wb_snapshot.valid,
                    "FOF element-zero PF did not retain DATA-only terminal evidence");
            fof_seen=1;
        end else if (scenario==memblock_vector_actual_fixture::LOAD_VL_ZERO) begin
            bit saw_load_request;
            require_stage(!actual.terminal.fault && actual.terminal.success &&
                !actual.terminal.fof_tail_written_back && actual.terminal.uops.size()==2 &&
                item.access_plan.input_vl==0 && item.access_plan.active_access_count==0,
                "VL=0 Load did not produce a normal zero-access two-DATA result");
            foreach (actual.events[i]) begin
                ev=actual.events[i];
                if (ev.raw.kind==cmo_path_agent_dec::CMO_PATH_LOAD_S2 &&
                    !$isunknown(ev.raw.qual[6:2]) && ev.raw.qual[2] && ev.raw.qual[5] && !ev.raw.qual[6])
                    saw_load_request=1;
                if (ev.raw.kind==cmo_path_agent_dec::CMO_PATH_LOAD_S3 &&
                    !$isunknown(ev.raw.qual[13:0]) && ev.raw.qual[0] && ev.raw.qual[1] &&
                    ev.raw.qual[2] && ev.raw.qual[3] && !ev.raw.qual[7] && ev.raw.qual[8] &&
                    ev.raw.qual[9] && ev.raw.qual[12] && !ev.raw.qual[13])
                    saw_load_request=1;
            end
            require_stage(!saw_load_request,
                "VL=0 Load generated a qualified real LoadUnit request/response");
            vl_zero_seen=1;
        end else if (scenario==memblock_vector_actual_fixture::LOAD_SPARSE_MASK) begin
            require_stage(!actual.terminal.fault && actual.terminal.success &&
                !actual.terminal.fof_tail_written_back && actual.terminal.uops.size()==2 &&
                item.access_plan.input_vl==8 && item.access_plan.active_access_count==4 &&
                !item.static_input.cfg.vm && item.static_input.cfg.src_mask[7:0]==8'h99,
                "sparse-mask Load did not retain four active elements across two DATA");
            foreach (actual.terminal.uops[u])
                require_stage(actual.terminal.uops[u].wb_snapshot.valid &&
                    actual.terminal.uops[u].wb_snapshot.exception_vec==0 &&
                    actual.terminal.uops[u].wb_snapshot.vmask_valid,
                    "sparse-mask Load lacks a normal DATA WB/mask result");
            sparse_mask_seen=1;
        end else if (scenario==memblock_vector_actual_fixture::LOAD_CROSS16_UNALIGNED) begin
            require_stage(!actual.terminal.fault && actual.terminal.success &&
                !actual.terminal.fof_tail_written_back && actual.terminal.uops.size()==2 &&
                item.access_plan.active_access_count==8 && item.access_plan.positions.size()>3 &&
                item.access_plan.positions[3].needs_memory &&
                item.access_plan.positions[3].vaddr[3:0]==4'hf &&
                item.access_plan.positions[3].width_bytes==4,
                "unaligned Load plan did not retain the 16-byte-crossing element");
            foreach (actual.terminal.uops[u])
                require_stage(actual.terminal.uops[u].wb_snapshot.valid &&
                    actual.terminal.uops[u].wb_snapshot.exception_vec==0,
                    "unaligned Load lacks a normal DATA result");
            cross16_unaligned_seen=1;
        end else if (scenario==memblock_vector_actual_fixture::LOAD_INDEXED_ORDERED) begin
            check_ordered_index_addresses(rm,item,actual);
        end else begin
            bit saw_first_page, saw_second_page, saw_first_data, saw_second_data;
            int unsigned s3_samples;
            require_stage(scenario==memblock_vector_actual_fixture::LOAD_CROSS_PAGE &&
                !actual.terminal.fault && actual.terminal.success &&
                !actual.terminal.fof_tail_written_back && actual.terminal.uops.size()==2,
                "cross-page normal Load did not complete as a two-DATA non-FOF macro");
            foreach (actual.terminal.uops[u])
                require_stage(actual.terminal.uops[u].wb_snapshot.valid &&
                    actual.terminal.uops[u].wb_snapshot.exception_vec==0,
                    "cross-page normal Load lacks a normal DATA result");
            foreach (actual.events[i]) begin
                ev=actual.events[i];
                if (ev.raw.kind!=cmo_path_agent_dec::CMO_PATH_LOAD_S3 || !ev.has_data_index) continue;
                if ($isunknown(ev.raw.qual[13:0]) ||
                    !(ev.raw.qual[0] && ev.raw.qual[1] && ev.raw.qual[2] && ev.raw.qual[3] &&
                      !ev.raw.qual[7] && ev.raw.qual[8] && ev.raw.qual[9] && ev.raw.qual[12] &&
                      !ev.raw.qual[13])) continue;
                s3_samples++;
                if (ev.raw.aux[31:12] == (memblock_vector_actual_fixture::FAULT_PAGE[31:12]-20'd1)) begin
                    saw_first_page=1;
                    saw_first_data |= ev.data_index==0;
                end
                if (ev.raw.aux[31:12] == memblock_vector_actual_fixture::FAULT_PAGE[31:12]) begin
                    saw_second_page=1;
                    saw_second_data |= ev.data_index==1;
                end
            end
            require_stage(s3_samples>=2 && saw_first_page && saw_second_page &&
                saw_first_data && saw_second_data,
                "cross-page Load lacks qualified S3 observations for both DATA on both virtual pages");
            cross_page_seen=1;
        end
    endtask

    virtual function void check_scalar_memory(input memblock_vector_rm rm,input main_control_transaction tr);
        memblock_vector_rm::progress_view_t progress;
        longint unsigned generation, sample, hit_sample;
        byte unsigned value;
        bit valid, corrupt;
        if (tr.op_class != MEMBLOCK_OP_CLASS_CHECK_STORE) return;
        progress=rm.read_progress();
        generation=progress.table_generation;
        require_stage(young_write_seen && old_write_seen==(scenario==0), "Store pair observations are incomplete");
        require_stage(!rm.read_actual_checkpoint_byte(generation,tr.uid-1,64'(shared_pa),
            sample,value,valid,corrupt) && sample==0, "wrong UID read the checkpoint");
        for (int b=0;b<16;b++) begin
            require_stage(rm.read_actual_checkpoint_byte(generation,tr.uid,64'(shared_pa)+64'(b),
                sample,value,valid,corrupt) && sample!=0 && valid && !corrupt && value==8'h22,
                "downstream checkpoint lost the younger Store byte");
            if (b==0) hit_sample=sample;
            else require_stage(sample==hit_sample,"checkpoint sample changed across bytes");
        end
        require_stage(!rm.release_actual_checkpoint(generation,tr.uid,hit_sample+1) &&
            rm.release_actual_checkpoint(generation,tr.uid,hit_sample), "checkpoint release identity failed");
        require_stage(!rm.read_actual_checkpoint_byte(generation,tr.uid,64'(shared_pa),
            sample,value,valid,corrupt), "released checkpoint remained readable");
        checkpoint_seen=1;
    endfunction

    virtual function void audit_memory_stage(input memblock_vector_rm rm);
        memblock_vector_rm_actual_drop_fixture drop_fixture;
        int unsigned dropped_bytes;
        super.audit_memory_stage(rm);
        if (scenario==memblock_vector_actual_fixture::STORE_FAULT_PREFIX)
            require_stage(store_fault_seen,"Store fault-prefix evidence was not checked");
        else if (memblock_vector_actual_fixture::is_store_case(scenario))
            require_stage(checkpoint_seen,"Store observation did not reach its checkpoint");
        else if (scenario inside {memblock_vector_actual_fixture::FOF_SHORT,memblock_vector_actual_fixture::FOF_TRAP})
            require_stage(fof_seen,"FOF observation did not reach its terminal boundary");
        else if (scenario==memblock_vector_actual_fixture::LOAD_CROSS_PAGE)
            require_stage(cross_page_seen,"cross-page Load observation was not checked");
        else if (scenario==memblock_vector_actual_fixture::LOAD_SPARSE_MASK)
            require_stage(sparse_mask_seen,"sparse-mask Load was not checked");
        else if (scenario==memblock_vector_actual_fixture::LOAD_CROSS16_UNALIGNED)
            require_stage(cross16_unaligned_seen,"cross-16B unaligned Load was not checked");
        else if (scenario==memblock_vector_actual_fixture::LOAD_INDEXED_ORDERED)
            require_stage(ordered_index_seen,"ordered-index Load address/data ownership was not checked");
        else require_stage(vl_zero_seen,"VL=0 Load was not checked");
        if (scenario==memblock_vector_actual_fixture::STORE_LOST_SAMPLE) begin
            require_stage($cast(drop_fixture,rm),"missing observer-side fault injection fixture");
            dropped_bytes=drop_fixture.dropped_bytes;
            require_stage(dropped_bytes==16,"negative case did not drop the older Store's real bytes");
        end
        `uvm_info("VEC_RM_ACTUAL_DIRECTED_PASS",
            $sformatf("case=%0d old_write=%0b young_write=%0b checkpoint=%0b fof=%0b dropped_bytes=%0d architecture_compare=%s",
            scenario,old_write_seen,young_write_seen,checkpoint_seen,fof_seen,dropped_bytes,
            uses_production_comparison() ? "RUN" : "NOT_RUN"),UVM_NONE)
    endfunction
endclass
`endif
