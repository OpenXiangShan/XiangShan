`ifndef MEMBLOCK_VECTOR_RM_RESULT_SOFT_VSEQ_SV
`define MEMBLOCK_VECTOR_RM_RESULT_SOFT_VSEQ_SV

class memblock_vector_rm_result_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_rm_result_soft_vseq)
    int unsigned checks;
    function new(string name = "memblock_vector_rm_result_soft_vseq"); super.new(name); endfunction

    function void require_result(input bit condition, input string message);
        checks++;
        if (!condition) `uvm_fatal("VEC_RM_RESULT_SOFT", message)
    endfunction

    function void check_comparator();
        memblock_vector_rm::task_view_t item;
        memblock_vector_rm::address_candidate_t address;
        memblock_vector_rm::memory_candidate_t memory;
        memblock_vector_rm::result_expectation_t expected;
        memblock_vector_rm::actual_result_t actual;
        memblock_vector_rm::comparison_result_t report;
        memblock_vector_rm::actual_path_t ev;
        string reason;
        make_fixture(1,1,-1,item,address,memory);
        require_result(memblock_vector_rm::build_result_expectation(item,address,memory,expected,reason),reason);
        actual.terminal.valid=1; actual.terminal.success=1;
        actual.terminal.instance=item.instance;
        actual.terminal.static_input=item.static_input;
        actual.terminal.uops=new[2];
        foreach (actual.terminal.uops[u]) begin
            actual.terminal.uops[u].wb_snapshot.valid=1;
            actual.terminal.uops[u].wb_snapshot.vuop_idx=u;
        end
        ev='0;
        ev.raw.kind=cmo_path_agent_dec::CMO_PATH_SQ_SBUFFER;
        ev.raw.qual[1]=1;
        ev.raw.addr=64'h80001002;
        ev.raw.mask=64'hf;
        ev.raw.data[31:0]=32'h03020100;
        ev.has_data_index=1;
        actual.events.push_back(ev);
        memblock_vector_rm::compare_vector_result(expected,actual,report);
        require_result(report.different==0 && report.missing==0,"aligned-word Store lane projection failed");
        actual.events[0].raw.data[15:8]=8'hff;
        memblock_vector_rm::compare_vector_result(expected,actual,report);
        require_result(report.different!=0 && report.missing==0,"wrong Store data accepted");
        actual.events[0]=ev;
        actual.events[0].raw.addr=64'h80001010;
        memblock_vector_rm::compare_vector_result(expected,actual,report);
        require_result(report.different==8 && report.missing==0,"wrong Store PA did not yield extra and missing bytes");
        actual.events[0]=ev;
        actual.events[0].raw.mask=64'h1f;
        memblock_vector_rm::compare_vector_result(expected,actual,report);
        require_result(report.different==1 && report.missing==0,"unexpected Store mask byte accepted");
        actual.events.delete();
        memblock_vector_rm::compare_vector_result(expected,actual,report);
        require_result(report.different==4 && report.missing==0,"complete observation did not detect a missing Store");
        actual.path_capture_lost=1;
        memblock_vector_rm::compare_vector_result(expected,actual,report);
        require_result(report.different==0 && report.missing==1,"marked sample loss was not INCOMPLETE");
        actual.path_capture_lost=0;
        actual.terminal.instance.dynamic_epoch++;
        memblock_vector_rm::compare_vector_result(expected,actual,report);
        require_result(report.different==0 && report.missing==1,"mismatched actual epoch accepted");
        `uvm_info("VEC_RM_COMPARE_SOFT_STORE","positive projection and negative data/PA/mask/missing/loss/epoch checks passed",UVM_NONE)
    endfunction

    function void check_load_comparator(input bit fof);
        memblock_vector_rm::task_view_t item;
        memblock_vector_rm::address_candidate_t address;
        memblock_vector_rm::memory_candidate_t memory;
        memblock_vector_rm::result_expectation_t expected;
        memblock_vector_rm::actual_result_t actual;
        memblock_vector_rm::comparison_result_t report;
        memblock_vector_rm::actual_path_t ev;
        string reason;
        make_fixture(0,8,fof ? 5 : -1,item,address,memory);
        if (!fof) begin
            item.access_plan.fof=0;
            item.access_plan.form=MEMBLOCK_VEC_FORM_NORMAL;
            foreach (item.access_plan.positions[i]) begin
                item.access_plan.positions[i].kind=memblock_vector_rm::VECTOR_POSITION_ACTIVE;
                address.positions[i].source_data_uop=i/4;
                foreach (address.positions[i].bytes_by_offset[b])
                    address.positions[i].bytes_by_offset[b].effective_vaddr=64'h10000+4*i+b;
            end
        end
        require_result(memblock_vector_rm::build_result_expectation(item,address,memory,expected,reason),reason);
        actual.terminal.valid=1;
        actual.terminal.success=1;
        actual.terminal.instance=item.instance;
        actual.terminal.static_input=item.static_input;
        actual.terminal.uops=new[2];
        foreach (actual.terminal.uops[u]) begin
            memblock_vector_rm::load_data_expectation_t want;
            want=expected.load_data[u];
            actual.terminal.uops[u].wb_snapshot.valid=1;
            actual.terminal.uops[u].wb_snapshot.vuop_idx=u;
            actual.terminal.uops[u].wb_snapshot.vec_wen=want.vec_wen;
            actual.terminal.uops[u].wb_snapshot.v0_wen=want.v0_wen;
            actual.terminal.uops[u].wb_snapshot.vl_wen=want.vl_wen;
            actual.terminal.uops[u].wb_snapshot.vmask_valid=1;
            actual.terminal.uops[u].wb_snapshot.vl=want.wb_vl;
            actual.terminal.uops[u].wb_snapshot.vmask=want.wb_element_mask;
            actual.terminal.uops[u].wb_snapshot.data=want.data;
        end
        if (fof) begin
            actual.terminal.fof_tail_wb_snapshot.valid=1;
            actual.terminal.fof_tail_wb_snapshot.vl_wen=1;
            actual.terminal.fof_tail_written_back=1;
            actual.terminal.fof_tail_wb_snapshot.vl=5;
            actual.terminal.fof_tail_wb_snapshot.data=5;
            actual.terminal.fof_final_vl=5;
            memblock_vector_rm::compare_vector_result(expected,actual,report);
            require_result(report.different==0 && report.missing==0,"legal FOF shortening was rejected");
            actual.terminal.fof_tail_wb_snapshot.vl=6;
            actual.terminal.fof_tail_wb_snapshot.data=6;
            actual.terminal.fof_final_vl=6;
            memblock_vector_rm::compare_vector_result(expected,actual,report);
            require_result(report.different==1 && report.missing==0,"FOF VL past the fault boundary was accepted");
            actual.terminal.fof_tail_wb_snapshot.valid=0;
            memblock_vector_rm::compare_vector_result(expected,actual,report);
            require_result(report.different==0 && report.missing==1,"missing FOF TAIL did not report missing evidence");
            `uvm_info("VEC_RM_COMPARE_SOFT_FOF","valid shortening, illegal VL and absent TAIL passed",UVM_NONE)
        end else begin
            memblock_vector_rm::compare_vector_result(expected,actual,report);
            require_result(report.different==0 && report.missing==0,"valid Load WB rejected");
            actual.terminal.uops[0].wb_snapshot.data[7:0]^=8'h01;
            actual.terminal.uops[0].wb_snapshot.pdest^=1;
            actual.terminal.uops[0].wb_snapshot.vmask[0]^=1'b1;
            memblock_vector_rm::compare_vector_result(expected,actual,report);
            require_result(report.different==3 && report.missing==0,"wrong Load data, tag or mask escaped");
            ev='0;
            ev.has_data_index=1;
            ev.raw.kind=cmo_path_agent_dec::CMO_PATH_LOAD_S3;
            ev.raw.qual=16'h130f;
            ev.raw.addr=64'h80001000;
            ev.raw.aux=32'h10000;
            ev.raw.mask=64'hf;
            actual.events.push_back(ev);
            report.different=0;
            memblock_vector_rm::compare_load_address_subset(item,address,actual,report);
            require_result(report.address_samples==1 && report.different==0,"valid Load S3 PA not checked");
            actual.events[0].raw.addr+=16;
            memblock_vector_rm::compare_load_address_subset(item,address,actual,report);
            require_result(report.address_samples==2 && report.different==1,"wrong Load S3 PA escaped");
            `uvm_info("VEC_RM_COMPARE_SOFT_LOAD","positive WB/PA and negative data/PDest/mask/PA passed",UVM_NONE)
        end
    endfunction

    // 构造两个32位元素组的参考输入，直接控制故障位置和重叠PA。
    function void make_fixture(input bit store, input int vl, input int fault_pos,
        output memblock_vector_rm::task_view_t item,
        output memblock_vector_rm::address_candidate_t address,
        output memblock_vector_rm::memory_candidate_t memory);
        memblock_vector_rm::task_view_t empty_item;
        memblock_vector_rm::address_candidate_t empty_address;
        memblock_vector_rm::memory_candidate_t empty_memory;
        item = empty_item; address = empty_address; memory = empty_memory;
        item.instance = '{valid:1, table_generation:1, uid:4, dynamic_epoch:3, rob_key:'0};
        item.kind = store ? memblock_vector_rm::VECTOR_TASK_STORE : memblock_vector_rm::VECTOR_TASK_LOAD;
        item.access_plan_state = memblock_vector_rm::VECTOR_PLAN_READY;
        item.access_plan.fof = !store;
        item.access_plan.form = store ? MEMBLOCK_VEC_FORM_NORMAL : MEMBLOCK_VEC_FORM_FOF;
        item.access_plan.mode = MEMBLOCK_VEC_MODE_UNIT_STRIDE;
        item.access_plan.input_vl = vl;
        item.access_plan.data_uop_num = 2;
        item.static_input.data_uops = new[2];
        foreach (item.static_input.data_uops[u]) begin
            item.static_input.data_uops[u].vuopIdx = u;
            item.static_input.data_uops[u].src2 = u == 0 ? '0 : '1;
        end
        address.instance = item.instance; address.valid = 1;
        memory.instance = item.instance; memory.valid = 1; memory.is_store = store;
        memory.fault = fault_pos >= 0; memory.fault_position_valid = memory.fault;
        memory.fault_position = memory.fault ? fault_pos : 0;
        memory.expected_exception = memory.fault ? (store ? 24'h008000 : 24'h002000) : 0;
        item.access_plan.positions = new[8]; address.positions = new[8]; memory.positions = new[8];
        foreach (item.access_plan.positions[i]) begin
            memblock_vector_rm::access_position_t pos;
            pos.position_idx = i; pos.width_bytes = 4; pos.needs_memory = i < vl;
            pos.result_valid = !store;
            pos.result_reg = i/4; pos.result_byte = (i%4)*4;
            pos.source_valid = pos.needs_memory; pos.source_data_uop = i/4;
            if (pos.needs_memory) begin
                pos.kind = store ? memblock_vector_rm::VECTOR_POSITION_ACTIVE : memblock_vector_rm::VECTOR_POSITION_FOF_CANDIDATE;
                pos.result_policy = store ? memblock_vector_rm::VECTOR_RESULT_STORE_WRITE : memblock_vector_rm::VECTOR_RESULT_MEMORY;
            end else begin
                pos.kind = vl == 0 ? memblock_vector_rm::VECTOR_POSITION_NO_BODY : memblock_vector_rm::VECTOR_POSITION_TAIL;
                pos.result_policy = vl == 0 ? memblock_vector_rm::VECTOR_RESULT_NO_UPDATE :
                    memblock_vector_rm::VECTOR_RESULT_KEEP_OLD;
            end
            item.access_plan.positions[i] = pos;
            memory.positions[i].position_idx = i;
            memory.positions[i].bytes_by_offset = new[pos.needs_memory ? 4 : 0];
            address.positions[i].bytes_by_offset = new[pos.needs_memory ? 4 : 0];
            foreach (memory.positions[i].bytes_by_offset[b]) begin
                address.positions[i].bytes_by_offset[b].pa_valid = 1;
                address.positions[i].bytes_by_offset[b].evaluated = 1;
                address.positions[i].bytes_by_offset[b].paddr = 'h80001000+b;
                if (memory.fault && i >= fault_pos) continue;
                memory.positions[i].bytes_by_offset[b].valid = 1;
                memory.positions[i].bytes_by_offset[b].paddr = 48'h80001000+b;
                memory.positions[i].bytes_by_offset[b].value = 8'(16*i+b);
                if (store) memory.write_bytes++;
                else memory.data_bytes++;
            end
        end
    endfunction

    virtual task body();
        memblock_vector_rm::task_view_t item;
        memblock_vector_rm::address_candidate_t address;
        memblock_vector_rm::memory_candidate_t memory;
        memblock_vector_rm::result_expectation_t result;
        string reason;
        make_fixture(0, 8, -1, item, address, memory);
        require_result(memblock_vector_rm::build_result_expectation(item, address, memory, result, reason), reason);
        require_result(memblock_vector_rm::result_accepts_fof_control(result, 0, 0, 1, 1) &&
            memblock_vector_rm::result_accepts_fof_control(result, 0, 0, 8, 1) &&
            !memblock_vector_rm::result_accepts_fof_control(result, 0, 0, 0, 1) &&
            !memblock_vector_rm::result_accepts_fof_control(result, 0, 0, 9, 1) &&
            !memblock_vector_rm::result_accepts_fof_control(result, 0, 0, 4, 0),
            "FOF accepted invalid progress or TAIL role");
        require_result(result.load_data[0].fixed_bytes == 'h000f && result.load_data[0].fof_prefix_bytes == 'hfff0 &&
            result.load_data[1].fof_prefix_bytes == '1 && result.load_data[1].data[31:0] == 32'h43424140,
            "FOF conditional DATA bytes misplaced across the register boundary");
        `uvm_info("VEC_RM_RESULT_SOFT_CASE", "FOF nonfaulting alternatives PASS", UVM_NONE)

        make_fixture(0, 8, 0, item, address, memory);
        require_result(memblock_vector_rm::build_result_expectation(item, address, memory, result, reason), reason);
        require_result(memblock_vector_rm::result_accepts_fof_control(result, 1, 24'h002000, 8, 0) &&
            !memblock_vector_rm::result_accepts_fof_control(result, 0, 0, 1, 1) &&
            !memblock_vector_rm::result_accepts_fof_control(result, 1, 24'h002000, 0, 0) &&
            result.load_data[0].fixed_bytes == 0, "FOF element zero lost trap or original VL");
        `uvm_info("VEC_RM_RESULT_SOFT_CASE", "FOF element zero trap PASS", UVM_NONE)

        make_fixture(0, 8, 5, item, address, memory);
        require_result(memblock_vector_rm::build_result_expectation(item, address, memory, result, reason), reason);
        require_result(memblock_vector_rm::result_accepts_fof_control(result, 0, 0, 5, 1) &&
            !memblock_vector_rm::result_accepts_fof_control(result, 0, 0, 6, 1) &&
            result.load_data[1].fof_prefix_bytes == 'hf && result.load_positions[5].fault_region,
            "FOF later fault allowed a prefix past the independent boundary");
        `uvm_info("VEC_RM_RESULT_SOFT_CASE", "FOF later fault upper bound PASS", UVM_NONE)

        make_fixture(0, 0, -1, item, address, memory);
        require_result(memblock_vector_rm::build_result_expectation(item, address, memory, result, reason), reason);
        require_result(memblock_vector_rm::result_accepts_fof_control(result, 0, 0, 0, 1) &&
            result.load_positions[0].policy == memblock_vector_rm::VECTOR_RESULT_NO_UPDATE &&
            result.load_data[1].wb_element_mask == 0 && result.load_data[1].data == '1,
            "FOF VL0 updated unused DATA");
        `uvm_info("VEC_RM_RESULT_SOFT_CASE", "FOF VL0 PASS", UVM_NONE)

        make_fixture(1, 8, 2, item, address, memory);
        require_result(memblock_vector_rm::build_result_expectation(item, address, memory, result, reason), reason);
        require_result(result.trap && result.expected_vstart == 2 && result.store_bytes.size() == 32 &&
            result.store_final.size() == 4 && result.store_final[0].pa == 48'h80001000 &&
            result.store_final[0].value == 'h10 && result.store_final[0].position == 1 &&
            result.store_bytes[0].value == 0 && result.store_bytes[8].pa == 48'h80001000 &&
            result.store_bytes[8].policy == memblock_vector_rm::STORE_FAULT_SUPPRESSED,
            "Store lost overwritten source or suppressed alias");
        `uvm_info("VEC_RM_RESULT_SOFT_CASE", "Store fault prefix overlapping suppressed suffix PASS", UVM_NONE)

        memory.instance.dynamic_epoch++;
        require_result(!memblock_vector_rm::build_result_expectation(item, address, memory, result, reason) &&
            !result.valid, "mixed execution instances were accepted");
        memory.instance = item.instance;
        memory.positions[0].bytes_by_offset[0].valid = 0;
        require_result(!memblock_vector_rm::build_result_expectation(item, address, memory, result, reason) &&
            !result.valid, "missing legal Store byte was accepted");
        `uvm_info("VEC_RM_RESULT_SOFT_CASE", "wrong epoch or missing byte rejected PASS", UVM_NONE)
        `uvm_info("VEC_RM_RESULT_SOFT_PASS", $sformatf("checks=%0d cases=6 architecture_compare=NOT_RUN", checks), UVM_NONE)
        if ($test$plusargs("vec_rm_compare_soft")) begin
            check_comparator();
            check_load_comparator(0);
            check_load_comparator(1);
        end
    endtask
endclass
`endif
