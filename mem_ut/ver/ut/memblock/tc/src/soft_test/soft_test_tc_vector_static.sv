`ifndef SOFT_TEST_TC_VECTOR_STATIC__SV
`define SOFT_TEST_TC_VECTOR_STATIC__SV
// 中文注释：沿用已有 software smoke 环境，仅替换主 sequence，不启用 DUT 向量运行期。
class soft_test_tc_vector_static extends soft_test_tc_dispatch_smoke;
    `uvm_component_utils(soft_test_tc_vector_static)
    function new(string name="soft_test_tc_vector_static",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    virtual task run_dispatch_smoke_sequence();
        soft_test_vector_static_sequence seq;
        seq = soft_test_vector_static_sequence::type_id::create("vector_static_seq");
        seq.start(null);
    endtask
endclass
`endif
