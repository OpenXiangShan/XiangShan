`ifndef MEMBLOCK_VECTOR_RM_TYPE_SWEEP_VSEQ_SV
`define MEMBLOCK_VECTOR_RM_TYPE_SWEEP_VSEQ_SV

class memblock_vector_rm_type_sweep_main extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_vector_rm_type_sweep_main)

    function new(string name="memblock_vector_rm_type_sweep_main"); super.new(name); endfunction

    // 统一构造合法向量宏指令，避免随机权重决定类型矩阵。
    function main_control_transaction make_vector(input memblock_uid_t uid, input bit store,
        input memblock_vec_form_e form, input memblock_vec_mode_e mode,
        input bit [63:0] base, input bit [1:0] vsew, veew, input bit [2:0] vlmul,
        input int unsigned vl, nf, input longint signed stride, input byte unsigned data_byte);
        main_control_transaction tr;
        tr=main_control_transaction::type_id::create($sformatf("type_sweep_%0d",uid));
        tr.uid=uid;
        tr.robIdx_value=MEMBLOCK_ROB_VALUE_W'(uid);
        tr.op_class=store ? MEMBLOCK_OP_CLASS_V_STORE : MEMBLOCK_OP_CLASS_V_LOAD;
        tr.src_0=base;
        tr.imm=0;
        tr.update_vaddr();
        tr.vec_table=memblock_vector_table::type_id::create($sformatf("type_sweep_table_%0d",uid));
        tr.vec_table.static_cfg='0;
        tr.vec_table.static_cfg.v_form=form;
        tr.vec_table.static_cfg.v_mode=mode;
        tr.vec_table.static_cfg.vsew=vsew;
        tr.vec_table.static_cfg.veew=veew;
        tr.vec_table.static_cfg.vlmul=vlmul;
        tr.vec_table.static_cfg.vl=8'(vl);
        tr.vec_table.static_cfg.nf=3'(nf);
        tr.vec_table.static_cfg.vm=1;
        tr.vec_table.static_cfg.src_mask='1;
        tr.vec_table.static_cfg.stride=stride;
        tr.vec_table.base_aligned=1;
        if (!memblock_vector_table::derive_shape(tr.vec_table.static_cfg,form,mode,tr.vec_table.layout))
            `uvm_fatal("VEC_RM_TYPE_SWEEP","directed vector shape is invalid")
        memblock_vector_static_builder::build_uops(tr,seq_csr_common::get_vector_gen_cfg());
        foreach (tr.vec_table.uop[u]) begin
            for (int b=0;b<MEMBLOCK_DUT_VLEN/8;b++)
                tr.vec_table.uop[u].src2[b*8+:8]=8'(data_byte+b);
        end
        if (!tr.vec_table.check_base(base,seq_csr_common::get_main_vaddr_base(),
            seq_csr_common::get_main_vaddr_base()+seq_csr_common::get_main_vaddr_range()-1))
            `uvm_fatal("VEC_RM_TYPE_SWEEP","directed vector base/span is outside MAIN")
        return tr;
    endfunction

    // 给 indexed 两类安排明确且可区分的逐元素偏移；ordered 与 unordered 都保留真实 DATA 分片。
    function void set_indices(ref main_control_transaction tr, input bit reverse_order);
        int unsigned element, fields;
        fields=MEMBLOCK_DUT_VLEN/32;
        foreach (tr.vec_table.uop[u]) begin
            tr.vec_table.uop[u].indexedSrc1='0;
            for (int slot=0;slot<fields;slot++) begin
                element=u*tr.vec_table.layout.data_uop_numLsElem+slot;
                if (element<tr.vec_table.static_cfg.vl) begin
                    tr.vec_table.uop[u].indexedSrc1[slot*32+:32]=32'(
                        (reverse_order ? tr.vec_table.static_cfg.vl-1-element : element)*4);
                end
            end
        end
        tr.vec_table.derive_vector_layout();
    endfunction

    virtual task build_main_table();
        main_control_transaction tr;
        bit [63:0] base;
        ensure_dispatch_runtime_helpers();
        clear_manual_main_table();
        for (int uid=0;uid<12;uid++) begin
            base=seq_csr_common::get_main_vaddr_base()+64'h4000+64'(uid)*64'h1000;
            case (uid)
                0: tr=make_vector(memblock_uid_t'(uid),0,MEMBLOCK_VEC_FORM_NORMAL,
                    MEMBLOCK_VEC_MODE_UNIT_STRIDE,base,2,2,3'd1,8,0,0,8'h20);
                1: tr=make_vector(memblock_uid_t'(uid),0,MEMBLOCK_VEC_FORM_NORMAL,
                    MEMBLOCK_VEC_MODE_STRIDED,base,2,2,3'd1,8,0,64'sd8,8'h30);
                2: begin
                    tr=make_vector(memblock_uid_t'(uid),0,MEMBLOCK_VEC_FORM_NORMAL,
                        MEMBLOCK_VEC_MODE_INDEXED_ORDERED,base,2,2,3'd1,8,0,0,8'h40);
                    set_indices(tr,0);
                end
                3: begin
                    tr=make_vector(memblock_uid_t'(uid),0,MEMBLOCK_VEC_FORM_NORMAL,
                        MEMBLOCK_VEC_MODE_INDEXED_UNORDERED,base,2,2,3'd1,8,0,0,8'h50);
                    set_indices(tr,1);
                end
                4: tr=make_vector(memblock_uid_t'(uid),0,MEMBLOCK_VEC_FORM_WHOLE_REGISTER,
                    MEMBLOCK_VEC_MODE_UNIT_STRIDE,base,0,0,3'd0,0,1,0,8'h60);
                5: tr=make_vector(memblock_uid_t'(uid),0,MEMBLOCK_VEC_FORM_MASK_LOAD,
                    MEMBLOCK_VEC_MODE_UNIT_STRIDE,base,0,0,3'd0,8,0,0,8'h70);
                6: tr=make_vector(memblock_uid_t'(uid),0,MEMBLOCK_VEC_FORM_FOF,
                    MEMBLOCK_VEC_MODE_UNIT_STRIDE,base,2,2,3'd1,8,0,0,8'h80);
                7: tr=make_vector(memblock_uid_t'(uid),1,MEMBLOCK_VEC_FORM_NORMAL,
                    MEMBLOCK_VEC_MODE_UNIT_STRIDE,base,2,2,3'd1,8,0,0,8'h90);
                8: tr=make_vector(memblock_uid_t'(uid),1,MEMBLOCK_VEC_FORM_NORMAL,
                    MEMBLOCK_VEC_MODE_STRIDED,base,2,2,3'd1,8,0,64'sd8,8'ha0);
                9: begin
                    tr=make_vector(memblock_uid_t'(uid),1,MEMBLOCK_VEC_FORM_NORMAL,
                        MEMBLOCK_VEC_MODE_INDEXED_ORDERED,base,2,2,3'd1,8,0,0,8'hb0);
                    set_indices(tr,0);
                end
                10: begin
                    tr=make_vector(memblock_uid_t'(uid),1,MEMBLOCK_VEC_FORM_NORMAL,
                        MEMBLOCK_VEC_MODE_INDEXED_UNORDERED,base,2,2,3'd1,8,0,0,8'hc0);
                    set_indices(tr,1);
                end
                default: tr=make_vector(memblock_uid_t'(uid),1,MEMBLOCK_VEC_FORM_WHOLE_REGISTER,
                    MEMBLOCK_VEC_MODE_UNIT_STRIDE,base,0,0,3'd0,0,1,0,8'hd0);
            endcase
            set_manual_main_transaction(memblock_uid_t'(uid),tr);
        end
        import_manual_main_table();
        check_main_table_control_policy("memblock_vector_rm_type_sweep");
        if (memblock_sync_pkg::uses_control_barrier_topology())
            control_barrier_service.initialize_control_runtime_bootstrap();
    endtask
endclass

class memblock_vector_rm_type_sweep_vseq extends memblock_vector_rm_result_stage_vseq;
    `uvm_object_utils(memblock_vector_rm_type_sweep_vseq)
    function new(string name="memblock_vector_rm_type_sweep_vseq"); super.new(name); endfunction

    // 本用例独立核验访问计划、PA、内存候选、结果和真实写回，不隐式切换到正式架构比较。
    virtual function bit uses_production_comparison(); return 0; endfunction

    virtual task start_main_dispatch_sequence();
        memblock_vector_rm_type_sweep_main main_seq;
        `uvm_do_on(main_seq,p_sequencer)
    endtask

    function bit expected_type(input int direction,form,mode);
        if (form==int'(MEMBLOCK_VEC_FORM_NORMAL)) return 1;
        if (mode!=int'(MEMBLOCK_VEC_MODE_UNIT_STRIDE)) return 0;
        if (direction==0)
            return form inside {int'(MEMBLOCK_VEC_FORM_WHOLE_REGISTER),
                                int'(MEMBLOCK_VEC_FORM_MASK_LOAD),int'(MEMBLOCK_VEC_FORM_FOF)};
        return form==int'(MEMBLOCK_VEC_FORM_WHOLE_REGISTER);
    endfunction

    virtual function void audit_memory_stage(input memblock_vector_rm rm);
        int unsigned type_total;
        super.audit_memory_stage(rm);
        foreach (type_count[d,f,m]) begin
            int unsigned expected;
            expected=expected_type(d,f,m) ? 1 : 0;
            require_stage(type_count[d][f][m]==expected,
                $sformatf("type matrix mismatch direction=%0d form=%0d mode=%0d expected=%0d got=%0d",
                    d,f,m,expected,type_count[d][f][m]));
            type_total+=type_count[d][f][m];
        end
        require_stage(type_total==12 && checked_loads==7 && checked_stores==5,
            $sformatf("expected 12 macros (7 Load/5 Store), got total=%0d Load=%0d Store=%0d",
                type_total,checked_loads,checked_stores));
        `uvm_info("VEC_RM_TYPE_SWEEP_PASS",
            "macros=12 load(unit,strided,indexed-ordered,indexed-unordered,whole,mask,fof)=7 store(unit,strided,indexed-ordered,indexed-unordered,whole)=5 result_stage=PASS actual_stage=CHECKED architecture_compare=NOT_RUN",
            UVM_NONE)
    endfunction
endclass

`endif
