`ifndef MEMBLOCK_VECTOR_RM_INPUT_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_RM_INPUT_SOFT_VSEQ__SV

// 抽象职责：仅调度静态输入软件专项，不驱动向量DUT，也不启动生产RM自动发现任务。
class memblock_vector_rm_input_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_rm_input_soft_vseq)
    function new(string name = "memblock_vector_rm_input_soft_vseq");
        super.new(name);
    endfunction
    virtual task body();
        soft_test_vector_rm_input_sequence input_seq;
        require_virtual_sqr();
        `uvm_do_on(input_seq, p_sequencer)
    endtask
endclass

`endif
