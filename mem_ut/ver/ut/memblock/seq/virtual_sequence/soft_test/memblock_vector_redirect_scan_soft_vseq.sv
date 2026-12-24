`ifndef MEMBLOCK_VECTOR_REDIRECT_SCAN_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_REDIRECT_SCAN_SOFT_VSEQ__SV
// 抽象职责：只运行redirect scan/protection owner范围的软件专项，不驱动DUT或生产RM。
class soft_test_vector_redirect_scan_sequence extends soft_test_vector_issue_sequence;
    `uvm_object_utils(soft_test_vector_redirect_scan_sequence)
    function new(string name="soft_test_vector_redirect_scan_sequence");super.new(name);endfunction
    virtual task body();
        seq_csr_common::init();
        data=common_data_transaction::get();
        ctrl=lsq_ctrl_model::get();
        scheduler=memblock_vector_issue_scheduler::type_id::create("redirect_scan_scheduler");
        test_redirect_scan_ready_pending_scope();
        `uvm_info("VEC_REDIRECT_SCAN_SOFT_PASS",
                  $sformatf("%0d assertions PASS; software-only",checks),UVM_LOW)
    endtask
endclass

class memblock_vector_redirect_scan_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_redirect_scan_soft_vseq)
    function new(string name="memblock_vector_redirect_scan_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_vector_redirect_scan_sequence seq;
        seq=soft_test_vector_redirect_scan_sequence::type_id::create("redirect_scan_soft");
        seq.start(null);
    endtask
endclass
`endif
