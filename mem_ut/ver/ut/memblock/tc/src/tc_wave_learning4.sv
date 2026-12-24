`ifndef TC_WAVE_LEARNING4__SV
`define TC_WAVE_LEARNING4__SV
// 只在本test中替换admission和CSR类型；生产标量/向量默认test无覆盖。
class tc_wave_learning4 extends tc_vector_lifecycle;
    `uvm_component_utils(tc_wave_learning4)
    function new(string name="tc_wave_learning4",uvm_component parent=null); super.new(name,parent); endfunction
    virtual function void build_phase(uvm_phase phase);
        uvm_factory::get().set_type_override_by_type(memblock_lsqenq_dispatch_base_sequence::get_type(),
            memblock_wave_learning_lsqenq_sequence::get_type());
        uvm_factory::get().set_type_override_by_type(memblock_mmu_sv39_csr_sequence::get_type(),
            memblock_wave_learning_csr_sequence::get_type());
        super.build_phase(phase);
    endfunction
    // 只读采样，验证实际输入握手次数；不调用框架mark/fire接口。
    function void observe_scalar_fire(input int unsigned target,input int unsigned rob);
        if((target==0 && rob!=0) || (target!=0 && rob!=2))
            `uvm_fatal("WAVE_LEARN_PORT","unexpected scalar ROB on teaching input")
        case(target)
            0: memblock_wave_learning_plan::scalar_load_fires++;
            1: memblock_wave_learning_plan::scalar_sta_fires++;
            2: memblock_wave_learning_plan::scalar_std_fires++;
        endcase
        `uvm_info("WAVE_LEARN_FIRE",$sformatf("scalar target=%0d rob=0/%0d",target,rob),UVM_LOW)
    endfunction
    virtual task main_phase(uvm_phase phase);
        memblock_wave_learning_vseq seq;
        virtual lintsissue_agent_agent_interface vif;
        bit observation_done;
        phase.raise_objection(this);
        if(!uvm_config_db#(virtual lintsissue_agent_agent_interface)::get(null,
            "uvm_test_top.env.u_lintsissue_agent_agent*","vif",vif))
            `uvm_fatal("WAVE_LEARN_PORT","missing scalar input observation interface")
        observation_done=0;
        seq=memblock_wave_learning_vseq::type_id::create("wave_learning4");
        fork
            begin
                seq.start(env.vsqr);
                observation_done=1;
            end
            begin
                while(!observation_done) begin
                    @(vif.mon_cb);
                    if(vif.rst_n!==1'b1 || !memblock_sync_pkg::reset_backend_done) continue;
                    if(vif.mon_cb.io_ooo_to_mem_issueLda_0_valid===1'b1 && vif.mon_cb.io_ooo_to_mem_issueLda_0_ready===1'b1)
                        observe_scalar_fire(0,vif.mon_cb.io_ooo_to_mem_issueLda_0_bits_uop_robIdx_value);
                    if(vif.mon_cb.io_ooo_to_mem_issueLda_1_valid===1'b1 && vif.mon_cb.io_ooo_to_mem_issueLda_1_ready===1'b1)
                        observe_scalar_fire(0,vif.mon_cb.io_ooo_to_mem_issueLda_1_bits_uop_robIdx_value);
                    if(vif.mon_cb.io_ooo_to_mem_issueLda_2_valid===1'b1 && vif.mon_cb.io_ooo_to_mem_issueLda_2_ready===1'b1)
                        observe_scalar_fire(0,vif.mon_cb.io_ooo_to_mem_issueLda_2_bits_uop_robIdx_value);
                    if(vif.mon_cb.io_ooo_to_mem_issueSta_0_valid===1'b1 && vif.mon_cb.io_ooo_to_mem_issueSta_0_ready===1'b1)
                        observe_scalar_fire(1,vif.mon_cb.io_ooo_to_mem_issueSta_0_bits_uop_robIdx_value);
                    if(vif.mon_cb.io_ooo_to_mem_issueSta_1_valid===1'b1 && vif.mon_cb.io_ooo_to_mem_issueSta_1_ready===1'b1)
                        observe_scalar_fire(1,vif.mon_cb.io_ooo_to_mem_issueSta_1_bits_uop_robIdx_value);
                    if(vif.mon_cb.io_ooo_to_mem_issueStd_0_valid===1'b1 && vif.mon_cb.io_ooo_to_mem_issueStd_0_ready===1'b1)
                        observe_scalar_fire(2,vif.mon_cb.io_ooo_to_mem_issueStd_0_bits_uop_robIdx_value);
                    if(vif.mon_cb.io_ooo_to_mem_issueStd_1_valid===1'b1 && vif.mon_cb.io_ooo_to_mem_issueStd_1_ready===1'b1)
                        observe_scalar_fire(2,vif.mon_cb.io_ooo_to_mem_issueStd_1_bits_uop_robIdx_value);
                end
            end
        join
        phase.drop_objection(this);
    endtask
endclass
`endif
