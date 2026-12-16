`ifndef MEMBLOCK_TLB_REPLAY_STAGE_VSEQ_SV
`define MEMBLOCK_TLB_REPLAY_STAGE_VSEQ_SV

class memblock_tlb_replay_stage_vseq extends memblock_csr_random_config_vseq;
    `uvm_object_utils(memblock_tlb_replay_stage_vseq)

    function new(string name = "memblock_tlb_replay_stage_vseq");
        super.new(name);
    endfunction

    // 仅替换本实例的主序列，沿用 guest 初始 CSR、发射和翻译服务。
    virtual task pre_body();
        uvm_factory factory;
        super.pre_body();
        factory = uvm_factory::get();
        factory.set_inst_override_by_type(
            memblock_main_dispatch_auto_build_main_table_base_sequence::get_type(),
            memblock_tlb_replay_stage_main_sequence::get_type(), {get_full_name(), ".main_seq"});
    endtask
endclass

`endif
