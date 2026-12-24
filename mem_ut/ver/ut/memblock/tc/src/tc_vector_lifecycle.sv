`ifndef TC_VECTOR_LIFECYCLE__SV
`define TC_VECTOR_LIFECYCLE__SV
// 完整运行期验收：复用正式建表/issue/提交/恢复及responder；本test暂不运行向量RM。
class tc_vector_lifecycle extends tc_vector_port_smoke;
    `uvm_component_utils(tc_vector_lifecycle)
    function new(string name="tc_vector_lifecycle",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    virtual function bit l2tlb_dispatch_topology_active(); return 1; endfunction
    virtual function bit vseq_starts_l2tlb(input string vseq_name); return 1; endfunction
    virtual function void configure_smoke_env_cfg(input memblock_env_cfg cfg);
        super.configure_smoke_env_cfg(cfg);
        // 正式输出monitor持续采样，由主service统一转换事件，不能在测试中伪造WB/deq。
        cfg.u_io_mem_to_ooo_ctrl_agent_agent_cfg.mon_sw=tcnt_dec_base::ON;
        cfg.u_io_mem_to_ooo_int_wb_agent_agent_cfg.mon_sw=tcnt_dec_base::ON;
        cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg.mon_sw=tcnt_dec_base::ON;
        cfg.u_io_mem_to_ooo_iq_feedback_agent_agent_cfg.mon_sw=tcnt_dec_base::ON;
    endfunction
    virtual function void build_phase(uvm_phase phase);
        uvm_cmdline_processor clp;
        string timeout_arg;
        bit cli_timeout_present;
        time saved_timeout;
        clp=uvm_cmdline_processor::get_inst();
        cli_timeout_present=(clp.get_arg_value("+UVM_TIMEOUT=",timeout_arg)!=0);
        // UVM root已解析标准参数；在父类设置smoke默认值前保存其time值。
        saved_timeout=uvm_top.phase_timeout;
        // FOF汇总和恢复producer边界均依赖此真实内部观察点；仅本向量test打开。
        uvm_config_db#(bit)::set(this,"env.u_vector_merge_observer","capture_enabled",1);
        super.build_phase(phase);
        if (cli_timeout_present) uvm_top.set_timeout(saved_timeout);
        else uvm_top.set_timeout(100us);
        `uvm_info("VEC_LIFECYCLE_TIMEOUT",
            $sformatf("cli_present=%0b cli_arg=%s effective_timeout=%0t",
                      cli_timeout_present,timeout_arg,uvm_top.phase_timeout),UVM_LOW)
    endfunction
    virtual task main_phase(uvm_phase phase);
        memblock_dispatch_real_smoke_vseq seq;
        phase.raise_objection(this);
        seq=memblock_dispatch_real_smoke_vseq::type_id::create("vector_lifecycle");
        seq.start(env.vsqr);
        `uvm_info("VEC_LIFECYCLE_PASS", "real runtime completed; vector RM=NOT_RUN",UVM_LOW)
        phase.drop_objection(this);
    endtask
endclass
`endif
