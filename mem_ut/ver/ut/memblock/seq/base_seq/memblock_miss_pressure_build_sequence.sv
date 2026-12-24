`ifndef MEMBLOCK_MISS_PRESSURE_BUILD_SEQUENCE__SV
`define MEMBLOCK_MISS_PRESSURE_BUILD_SEQUENCE__SV
// 抽象职责：仅定向短用例使用。构造不同cacheline上的向量store、无序load与有序load，
// 复用生产建表、入队、发射及资源生命周期；不注入内部请求或人工完成事件。
class memblock_miss_pressure_build_sequence extends memblock_known_sta0_exclusion_build_sequence;
    `uvm_object_utils(memblock_miss_pressure_build_sequence)
    function new(string name="memblock_miss_pressure_build_sequence"); super.new(name); endfunction

    virtual function void randomize_main_transaction(input main_control_transaction tr,
        input memblock_uid_t uid, input memblock_rob_key_t rob_key);
        // 原对象的默认合法字段由生产builder生成，然后只替换尚未发布的静态访存payload。
        super.randomize_main_transaction(tr,uid,rob_key);
        tr.op_class=(uid%4==0)?MEMBLOCK_OP_CLASS_V_STORE:MEMBLOCK_OP_CLASS_V_LOAD;
        tr.src_0=seq_csr_common::get_main_vaddr_base()+64'h20000+64'(uid)*64'h1000;
        tr.imm=0; tr.update_vaddr(); tr.delay=0; tr.send_pri=50; tr.send_pri_std=50;
        tr.vec_table=memblock_vector_table::type_id::create($sformatf("miss_pressure_vec_%0d",uid));
        tr.vec_table.static_cfg.v_form=MEMBLOCK_VEC_FORM_NORMAL;
        tr.vec_table.static_cfg.v_mode=(uid%4==2)?MEMBLOCK_VEC_MODE_INDEXED_ORDERED:MEMBLOCK_VEC_MODE_STRIDED;
        tr.vec_table.static_cfg.vsew=3; tr.vec_table.static_cfg.veew=3;
        tr.vec_table.static_cfg.vlmul=3; tr.vec_table.static_cfg.vl=16;
        tr.vec_table.static_cfg.vm=1; tr.vec_table.static_cfg.src_mask='1;
        tr.vec_table.static_cfg.stride=64;
        if(!memblock_vector_table::derive_shape(tr.vec_table.static_cfg,
            tr.vec_table.static_cfg.v_form,tr.vec_table.static_cfg.v_mode,tr.vec_table.layout))
            `uvm_fatal("MISS_PRESSURE_BUILD","invalid e64m8 shape")
        memblock_vector_static_builder::build_uops(tr,seq_csr_common::get_vector_gen_cfg());
        foreach(tr.vec_table.uop[i]) begin
            // e64m8每DATA两个元素；每个元素独占cacheline，维持地址递增的ordered语义。
            tr.vec_table.uop[i].indexedSrc1=(128'(i*128+64)<<64)|128'(i*128);
            tr.vec_table.uop[i].uop_send_pri=50;
        end
        validate_main_table_entry(tr,"directed MissQueue pressure");
        `uvm_info("MISS_PRESSURE_BUILD",$sformatf("uid=%0d class=%0d mode=%0d vl=16 DATA=%0d address=%h",
            uid,tr.op_class,tr.vec_table.static_cfg.v_mode,tr.vec_table.layout.data_uop_num,tr.vaddr),UVM_NONE)
    endfunction
endclass
`endif
