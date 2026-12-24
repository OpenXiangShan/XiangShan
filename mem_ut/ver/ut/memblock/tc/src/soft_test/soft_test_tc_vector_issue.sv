`ifndef SOFT_TEST_TC_VECTOR_ISSUE__SV
`define SOFT_TEST_TC_VECTOR_ISSUE__SV
// 中文注释：仅启动向量调度与payload软件专项，不开启DUT向量发送或真实反馈。
class soft_test_tc_vector_issue extends soft_test_tc_dispatch_smoke;
    `uvm_component_utils(soft_test_tc_vector_issue)
    function new(string name="soft_test_tc_vector_issue",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    virtual task run_dispatch_smoke_sequence();
        soft_test_vector_issue_sequence seq;
        seq=soft_test_vector_issue_sequence::type_id::create("vector_issue_seq");
        seq.start(null);
    endtask
endclass
`endif
