`ifndef SOFT_TEST_VECTOR_STATIC_SEQUENCE__SV
`define SOFT_TEST_VECTOR_STATIC_SEQUENCE__SV
// 抽象职责：只运行第三章主表构造及地址配对，不驱动 DUT，不创建 status/LSQ owner。
// 定向场景使用独立预期常数核对 fractional、index 双宽度、mask、MAIN 边界及 FOF 转换。
class soft_test_vector_static_sequence extends memblock_dispatch_base_sequence;
    `uvm_object_utils(soft_test_vector_static_sequence)
    function new(string name="soft_test_vector_static_sequence"); super.new(name); endfunction

    function main_control_transaction directed_vector(
        input memblock_uid_t uid, input memblock_vec_form_e form,
        input memblock_vec_mode_e mode, input int sew, input int eew,
        input int lmul, input int vl, input bit [63:0] base,
        input longint signed stride=0);
        main_control_transaction tr;
        memblock_vec_layout_t shape;
        tr = main_control_transaction::type_id::create("directed_vector");
        tr.uid = uid;
        tr.op_class = MEMBLOCK_OP_CLASS_V_LOAD;
        tr.src_0 = base;
        tr.vec_table = memblock_vector_table::type_id::create("directed_vec_table");
        tr.vec_table.static_cfg.v_form = form; tr.vec_table.static_cfg.v_mode = mode;
        tr.vec_table.static_cfg.vsew = 2'(sew);
        tr.vec_table.static_cfg.veew = 2'(eew);
        tr.vec_table.static_cfg.vlmul = 3'(lmul);
        tr.vec_table.static_cfg.vl = 8'(vl);
        tr.vec_table.static_cfg.vm = 1;
        tr.vec_table.static_cfg.src_mask = '1;
        tr.vec_table.static_cfg.stride = stride;
        tr.vec_table.base_aligned = (base%16 == 0);
        if (!memblock_vector_table::derive_shape(tr.vec_table.static_cfg,form,mode,shape))
            `uvm_fatal("VEC_TEST", "invalid directed vector fixture")
        tr.vec_table.layout = shape;
        memblock_vector_static_builder::build_uops(tr,seq_csr_common::get_vector_gen_cfg());
        tr.update_vaddr();
        return tr;
    endfunction

    virtual task body();
        main_control_transaction ref_tr, cur, mask_tr;
        memblock_vec_access_t access;
        bit ok;
        bit [63:0] main_lo, main_hi;
        int form_seen[5], mode_seen[4], relation_seen[4];
        memblock_uid_t load_q[$], store_q[$];
        memblock_vector_gen_cfg_t cfg;
        seq_csr_common::init();
        data = common_data_transaction::get();
        cfg = seq_csr_common::get_vector_gen_cfg();
        main_lo = seq_csr_common::get_main_vaddr_base();
        main_hi = main_lo+seq_csr_common::get_main_vaddr_range()-1;

        // m4/e32：4 个 data-uop，每个 F=4，负 stride 的最小偏移为 -24。
        ref_tr = directed_vector(0,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_STRIDED,
                                 2,2,2,4,main_lo+4096,-8);
        if (ref_tr.vec_table.layout.data_uop_num != 4 ||
            ref_tr.vec_table.layout.data_uop_numLsElem != 4 ||
            ref_tr.vec_table.layout.addr_offset_lo != -24 ||
            ref_tr.vec_table.layout.addr_offset_hi != 3)
            `uvm_fatal("VEC_TEST", "strided m4 layout/span mismatch")
        if (ref_tr.vec_table.check_base(main_lo,main_lo,main_hi))
            `uvm_fatal("VEC_TEST", "negative stride underflow accepted")
        ref_tr.vec_table.static_cfg.src_mask = 0;
        ref_tr.vec_table.static_cfg.vm = 0;
        ref_tr.vec_table.derive_vector_layout();
        if (ref_tr.vec_table.get_access(1,1,access) || !ref_tr.vec_table.get_access(1,0,access) ||
            ref_tr.vec_table.check_base(main_lo,main_lo,main_hi))
            `uvm_fatal("VEC_TEST", "mask-off incorrectly removed conservative range")

        // mf2、EEW=SEW=e16：D=1、F=4，不能把 fractional 编码按无符号倍率解释。
        cur = directed_vector(1,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_STRIDED,
                              1,1,7,4,main_lo+4096,2);
        if (cur.vec_table.layout.data_uop_num != 1 || cur.vec_table.layout.data_uop_numLsElem != 4)
            `uvm_fatal("VEC_TEST", "fractional shape mismatch")

        // 数据 e8,m1/index e64：8 个 uop，每个 2 个元素；真实宽度为 1B。
        ref_tr = directed_vector(2,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_INDEXED_UNORDERED,
                                 0,3,0,4,main_lo+4096);
        ref_tr.vec_table.uop[0].indexedSrc1 = {64'd32,64'd16};
        ref_tr.vec_table.uop[1].indexedSrc1 = {64'd64,64'd48};
        ref_tr.vec_table.derive_vector_layout();
        if (ref_tr.vec_table.layout.data_uop_num != 8 || ref_tr.vec_table.layout.data_uop_numLsElem != 2)
            `uvm_fatal("VEC_TEST", "indexed widening shape mismatch")
        if (!ref_tr.vec_table.get_access(3,1,access) || access.vuopIdx != 1 ||
            access.offset != 64 || access.width_bytes != 1)
            `uvm_fatal("VEC_TEST", "index EEW confused with data width or slice coordinate")
        // 只启用元素 3，确保标量引用完整 base+index，且保持自己的 8B 宽度。
        ref_tr.vec_table.static_cfg.vm = 0;
        ref_tr.vec_table.static_cfg.src_mask = 128'h8;
        cur = main_control_transaction::type_id::create("scalar_current");
        cur.uid = 3; cur.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        apply_op_class_template(cur,MEMBLOCK_LSUOP_LD);
        apply_mixed_addr_reuse(cur,ref_tr,MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD,ok);
        if (!ok || cur.vaddr != main_lo+4096+64 ||
            derive_size_bytes(cur.op_class,cur.fuOpType) != 8)
            `uvm_fatal("VEC_TEST", "scalar/vector target or scalar width mismatch")

        // 当前 prefetch 按关系先转成合法标量 store，64B hint 范围不能当作数据宽度。
        cur = main_control_transaction::type_id::create("prefetch_current");
        cur.uid = 3; cur.op_class = MEMBLOCK_OP_CLASS_PREFETCH;
        apply_op_class_template(cur,MEMBLOCK_LSUOP_PREFETCH_R);
        apply_mixed_addr_reuse(cur,ref_tr,MEMBLOCK_ADDR_REUSE_STORE_AFTER_LOAD,ok);
        if (!ok || cur.op_class != MEMBLOCK_OP_CLASS_STORE ||
            derive_size_bytes(cur.op_class,cur.fuOpType) > 8 || cur.vaddr != main_lo+4096+64)
            `uvm_fatal("VEC_TEST", "prefetch hint range was used as scalar data width")

        // 当前 stride 元素 1 唯一有效，反推 base=target-16，不能直接复制 target。
        cur = directed_vector(4,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_STRIDED,
                              2,2,0,2,main_lo+8192,16);
        cur.vec_table.static_cfg.vm = 0; cur.vec_table.static_cfg.src_mask = 128'h2;
        apply_mixed_addr_reuse(cur,ref_tr,MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD,ok);
        if (!ok || cur.src_0 != main_lo+4096+48 || cur.addr_reuse_record.cur_element != 1)
            `uvm_fatal("VEC_TEST", "vector/vector did not invert current active offset")

        // 旧标量目标位于窗口下界，当前负 stride 的保守范围不合法，保留原基地址。
        ref_tr = main_control_transaction::type_id::create("scalar_reference");
        ref_tr.src_0 = main_lo; ref_tr.update_vaddr();
        ref_tr.op_class = MEMBLOCK_OP_CLASS_INT_LOAD;
        apply_op_class_template(ref_tr,MEMBLOCK_LSUOP_LD);
        cur = directed_vector(5,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_STRIDED,
                              2,2,0,2,main_lo+8192,-16);
        cur.vec_table.static_cfg.vm=0; cur.vec_table.static_cfg.src_mask=1;
        apply_mixed_addr_reuse(cur,ref_tr,MEMBLOCK_ADDR_REUSE_LOAD_AFTER_LOAD,ok);
        if (ok || cur.src_0 != main_lo+8192)
            `uvm_fatal("VEC_TEST", "vector/scalar failure changed original legal base")

        // 数据侧比 index 宽时，多个 uop 使用同一个 index 寄存器分片的不同字段。
        cur = directed_vector(6,MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_INDEXED_UNORDERED,
                              3,0,2,8,main_lo+8192);
        foreach (cur.vec_table.uop[i]) cur.vec_table.uop[i].indexedSrc1 = 128'h78706860585048403830282018100800;
        cur.vec_table.derive_vector_layout();
        if (!cur.vec_table.get_access(6,1,access) || access.vuopIdx != 3 ||
            access.offset != 48 || access.width_bytes != 8)
            `uvm_fatal("VEC_TEST", "data-dominant indexed register/field mapping mismatch")
        // whole-register 的 VL=0 为占位；nf=3 仍传输 64B，拆为 4 个 data-uop。
        cur = directed_vector(6,MEMBLOCK_VEC_FORM_WHOLE_REGISTER,MEMBLOCK_VEC_MODE_UNIT_STRIDE,
                              2,2,0,0,main_lo+8192);
        cur.vec_table.static_cfg.nf = 3;
        memblock_vector_static_builder::set_direction(cur,1);
        if (cur.vec_table.uop.size() != 4 || cur.vec_table.access_count() != 16 ||
            cur.vec_table.layout.addr_offset_hi != 63)
            `uvm_fatal("VEC_TEST", "whole-register VL=0 incorrectly treated as empty")

        mask_tr = directed_vector(6,MEMBLOCK_VEC_FORM_MASK_LOAD,MEMBLOCK_VEC_MODE_UNIT_STRIDE,
                                  0,0,3,17,main_lo+8192);
        if (mask_tr.vec_table.access_count()!=3 || mask_tr.vec_table.layout.data_uop_num != 1)
            `uvm_fatal("VEC_TEST", "mask transfer is not ceil(VL/8)")
        memblock_vector_static_builder::set_direction(mask_tr,0);
        if (mask_tr.op_class != MEMBLOCK_OP_CLASS_V_STORE ||
            mask_tr.vec_table.static_cfg.v_form != MEMBLOCK_VEC_FORM_NORMAL || mask_tr.vec_table.uop.size() != 8)
            `uvm_fatal("VEC_TEST", "mask direction conversion did not rebuild D data-uops")
        cur = directed_vector(7,MEMBLOCK_VEC_FORM_FOF,MEMBLOCK_VEC_MODE_UNIT_STRIDE,
                              0,0,0,8,main_lo+8192);
        if (cur.vec_table.uop[0].lastUop || !cur.vec_table.uop[0].isVleff)
            `uvm_fatal("VEC_TEST", "FOF tail incorrectly stored as data-uop")
        memblock_vector_static_builder::set_direction(cur,0);
        if (cur.vec_table.uop[0].isVleff || !cur.vec_table.uop[0].lastUop)
            `uvm_fatal("VEC_TEST", "FOF direction conversion left special flags")

        // 随机混合建表，覆盖类型/形式/方向转换、UID/ROB 稳定和地址复用后检查。
        build_random_main_table(seq_csr_common::get_main_trans_num(),1);
        if (data.main_table_ready || data.uid_by_active_rob.num() != 0)
            `uvm_fatal("VEC_TEST", "static build published runtime state")
        foreach (data.main_table_by_uid[i]) begin
            cur = data.main_table_by_uid[i];
            if (cur == null || cur.uid != i)
                `uvm_fatal("VEC_TEST", $sformatf("main table UID hole at index=%0d",i))
            // reset_all_tables 原本就预建 status 空壳；静态模式保留这一行为，只禁止激活。
            if (data.status_by_uid[i] == null || data.status_by_uid[i].active ||
                data.status_by_uid[i].enq || data.status_by_uid[i].rob_commit ||
                data.status_by_uid[i].terminal_done)
                `uvm_fatal("VEC_TEST", $sformatf("static entry unexpectedly activated uid=%0d",i))
            validate_main_table_entry(cur,"software vector static test");
            if (is_vector_ls_main_tr(cur)) begin
                form_seen[int'(cur.vec_table.static_cfg.v_form)]++;
                mode_seen[int'(cur.vec_table.static_cfg.v_mode)]++;
            end
            if (cur.addr_reuse_record.success) relation_seen[int'(cur.addr_reuse_record.kind)]++;
        end
        `uvm_info("VEC_TEST",$sformatf("static table entries=%0d form=%p mode=%p successful_relation=%p",
                  data.main_trans_num,form_seen,mode_seen,relation_seen),UVM_LOW)
        `uvm_info("VEC_TEST","chapter 3 static generation and directed address checks passed",UVM_LOW)
    endtask
endclass
`endif
