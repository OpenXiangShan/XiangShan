`ifndef TC_VECTOR_RM_TYPE_SWEEP__SV
`define TC_VECTOR_RM_TYPE_SWEEP__SV

class tc_vector_rm_type_sweep extends tc_vector_lifecycle;
    `uvm_component_utils(tc_vector_rm_type_sweep)
    function new(string name="tc_vector_rm_type_sweep",uvm_component parent=null);
        super.new(name,parent);
    endfunction

    virtual function void build_phase(uvm_phase phase);
        uvm_factory::get().set_type_override_by_type(memblock_dispatch_real_smoke_vseq::get_type(),
            memblock_vector_rm_type_sweep_vseq::get_type());
        super.build_phase(phase);
    endfunction

    virtual task main_phase(uvm_phase phase);
        memblock_dispatch_real_smoke_vseq seq;
        phase.raise_objection(this);
        seq=memblock_dispatch_real_smoke_vseq::type_id::create("vector_rm_type_sweep");
        seq.start(env.vsqr);
        `uvm_info("VEC_RM_TYPE_SWEEP_TEST_PASS",
            "real vector traffic and RM stage matrix passed; scalar/formal architecture comparison NOT_RUN",
            UVM_LOW)
        phase.drop_objection(this);
    endtask
endclass

`endif
