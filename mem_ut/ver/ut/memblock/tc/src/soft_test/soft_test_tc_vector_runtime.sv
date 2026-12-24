`ifndef SOFT_TEST_TC_VECTOR_RUNTIME__SV
`define SOFT_TEST_TC_VECTOR_RUNTIME__SV
// 中文注释：沿用 software smoke 拓扑，只启动第四章状态表专项，不驱动向量接口。
class soft_test_tc_vector_runtime extends soft_test_tc_dispatch_smoke;
    `uvm_component_utils(soft_test_tc_vector_runtime)
    function new(string name="soft_test_tc_vector_runtime",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    virtual task run_dispatch_smoke_sequence();
        soft_test_vector_runtime_sequence seq;
        seq=soft_test_vector_runtime_sequence::type_id::create("vector_runtime_seq");
        seq.start(null);
    endtask
endclass
`endif
