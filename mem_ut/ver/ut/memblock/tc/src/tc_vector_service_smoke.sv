`ifndef TC_VECTOR_SERVICE_SMOKE__SV
`define TC_VECTOR_SERVICE_SMOKE__SV
// 中文注释：复用端口专项的输出隔离拓扑；仅本test不启用未review的WB/恢复/RM消费者。
// vseq仍显式启动原agent responder，直接采样WB仅作为服务验收证据。
class tc_vector_service_smoke extends tc_vector_port_smoke;
    `uvm_component_utils(tc_vector_service_smoke)
    function new(string name="tc_vector_service_smoke",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    virtual function bit vseq_starts_l2tlb(input string vseq_name);
        return vseq_name=="memblock_vector_service_smoke_vseq" || super.vseq_starts_l2tlb(vseq_name);
    endfunction
    virtual function bit l2tlb_dispatch_topology_active(); return 1'b1; endfunction
    virtual task main_phase(uvm_phase phase);
        memblock_vector_service_smoke_vseq seq;
        phase.raise_objection(this);
        seq=memblock_vector_service_smoke_vseq::type_id::create("vector_service_smoke");
        seq.start(env.vsqr);
        phase.drop_objection(this);
    endtask
endclass
`endif
