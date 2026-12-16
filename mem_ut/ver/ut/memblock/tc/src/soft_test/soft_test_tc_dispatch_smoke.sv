//=========================================================
//File name    : soft_test_tc_dispatch_smoke.sv
//Author       : OpenAI_Codex
//Module name  : soft_test_tc_dispatch_smoke
//Discribution : software-only dispatch end-to-end smoke test
//Date         : 2026-05-19
//=========================================================
`ifndef SOFT_TEST_TC_DISPATCH_SMOKE__SV
`define SOFT_TEST_TC_DISPATCH_SMOKE__SV

class soft_test_tc_dispatch_smoke extends tc_smoke;

    `uvm_component_utils(soft_test_tc_dispatch_smoke)

    function new(string name = "soft_test_tc_dispatch_smoke", uvm_component parent = null);
        super.new(name, parent);
    endfunction:new

    virtual function void configure_smoke_env_cfg(input memblock_env_cfg cfg);
        if (cfg == null) begin
            `uvm_fatal(get_type_name(), "software smoke got null env cfg")
        end
        super.configure_smoke_env_cfg(cfg);
        // 软件序列只提交合成事件；真实 driver 在无 item 时维持安全空闲，
        // 避免随机 valid 或 CSR 输入进入 DUT 与真实 monitor/RM 观测链。
        cfg.u_backendToTopBypass_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_fence_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_csr_ctrl_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_lsqcommit_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_lsqenq_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_lintsissue_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_vecissue_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_redirect_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_sbuffer_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_dcache_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_int_sink_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_L2tlb_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_itlb_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        cfg.u_other_ctrl_agent_agent_cfg.drv_mode = tcnt_dec_base::DRV_0;
        // Software smoke injects synthetic events directly and does not consume DUT output raw queues.
        cfg.u_io_mem_to_ooo_ctrl_agent_agent_cfg.mon_sw = tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_int_wb_agent_agent_cfg.mon_sw = tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg.mon_sw = tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_wakeup_agent_agent_cfg.mon_sw = tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_iq_feedback_agent_agent_cfg.mon_sw = tcnt_dec_base::OFF;
    endfunction:configure_smoke_env_cfg

    virtual function void build_phase(uvm_phase phase);
        super.build_phase(phase);
        configure_software_smoke_default_sequences();
    endfunction:build_phase

    virtual task run_dispatch_smoke_sequence();
        soft_test_memblock_dispatch_smoke_sequence smoke_seq;

        `uvm_info(get_type_name(), "Starting software dispatch smoke", UVM_MEDIUM)
        smoke_seq = soft_test_memblock_dispatch_smoke_sequence::type_id::create("smoke_seq");
        if (smoke_seq == null) begin
            `uvm_fatal(get_type_name(), "failed to create soft_test_memblock_dispatch_smoke_sequence")
        end
        smoke_seq.start(null);
        `uvm_info(get_type_name(), "soft_test_tc_dispatch_smoke completed", UVM_MEDIUM)
    endtask:run_dispatch_smoke_sequence

    virtual function void configure_software_smoke_default_sequences();
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_backendToTopBypass_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(backendToTopBypass_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_fence_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(fence_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_csr_ctrl_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(csr_ctrl_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_lsqcommit_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(lsqcommit_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_lsqenq_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(lsqenq_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_lintsissue_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(lintsissue_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_redirect_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(redirect_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_sbuffer_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(sbuffer_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_dcache_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(dcache_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_int_sink_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(int_sink_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_itlb_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(itlb_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this, "env.u_other_ctrl_agent_agent.sqr.main_phase", "default_sequence", tcnt_default_sequence_base#(other_ctrl_agent_agent_xaction)::type_id::get());
    endfunction:configure_software_smoke_default_sequences

    virtual task main_phase(uvm_phase phase);
        phase.raise_objection(this);
        super.main_phase(phase);
        run_dispatch_smoke_sequence();
        phase.drop_objection(this);
    endtask:main_phase

endclass:soft_test_tc_dispatch_smoke

class tc_dispatch_smoke extends soft_test_tc_dispatch_smoke;

    `uvm_component_utils(tc_dispatch_smoke)

    function new(string name = "tc_dispatch_smoke", uvm_component parent = null);
        super.new(name, parent);
    endfunction:new

endclass:tc_dispatch_smoke

`endif
