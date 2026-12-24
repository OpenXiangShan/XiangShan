`ifndef TC_VECTOR_PORT_SMOKE__SV
`define TC_VECTOR_PORT_SMOKE__SV
// 本专项终点为真实输入握手，不启动标量RM的提交比较；只覆写当前test的工厂类型。
class memblock_vector_port_rm extends memblock_rm;
    `uvm_component_utils(memblock_vector_port_rm)
    // 仅禁RM专项持有的释放计数：new清零，各消费者递增，check_phase只报告不比较。
    longint unsigned cmo_discarded_samples;
    longint unsigned other_discarded_samples;
    function new(string name,uvm_component parent);
        super.new(name,parent);
        cmo_discarded_samples=0;
        other_discarded_samples=0;
    endfunction
    // 延续禁标量RM专项的边界：主线新增同步提交回调也不启动标量比较。
    virtual function void observer_on_commit(input memblock_commit_event_t event_item); endfunction
    virtual task run_phase(uvm_phase phase); endtask
    // 抽象职责：禁用正式RM执行和比较时，释放它独占的两路被动采样副本。
    // 不解析事件、不更新框架或DUT；并列vector_rm的输入准备服务保持原样。
    virtual task main_phase(uvm_phase phase);
        cmo_path_agent_pkg::cmo_path_agent_xaction cmo_tr;
        other_ctrl_agent_agent_xaction other_tr;
        if(cmo_path_fifo==null || other_ctrl_agent_mon_item_port.size()<1)
            `uvm_fatal("VEC_RM_SINK_CONNECTION", "禁RM专项缺少被动采样释放连接")
        // 两路独立阻塞，空队列不轮询；不持有objection，随UVM main_phase一起终止。
        fork
            forever begin
                cmo_path_fifo.get(cmo_tr);
                cmo_discarded_samples++;
                cmo_tr=null;
            end
            forever begin
                other_ctrl_agent_mon_item_port.get(other_tr);
                other_discarded_samples++;
                other_tr=null;
            end
        join
    endtask
    // 本类型明确不运行RM；主线新增的最终比较不能在没有RM采集状态时单独执行。
    // 只影响选择该工厂覆盖的向量专项，正式标量RM保留完整check_phase。
    virtual function void check_phase(uvm_phase phase);
        `uvm_info("VEC_RM_NOT_RUN", $sformatf("vector lifecycle validation has no reference-model comparison; cmo_discarded=%0d other_discarded=%0d",
            cmo_discarded_samples,other_discarded_samples), UVM_LOW)
    endfunction
endclass

class tc_vector_port_smoke extends tc_smoke;
    `uvm_component_utils(tc_vector_port_smoke)
    function new(string name="tc_vector_port_smoke",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    // 抽象职责：本test启用LSQ/向量driver、CSR采样时钟及LSQ信用所需的ctrl monitor。
    virtual function void configure_smoke_env_cfg(input memblock_env_cfg cfg);
        tcnt_agent_cfg_base agents[$];
        super.configure_smoke_env_cfg(cfg);
        agents.push_back(cfg.u_backendToTopBypass_agent_agent_cfg);
        agents.push_back(cfg.u_fence_agent_agent_cfg);
        agents.push_back(cfg.u_csr_ctrl_agent_agent_cfg);
        agents.push_back(cfg.u_lsqcommit_agent_agent_cfg);
        agents.push_back(cfg.u_lsqenq_agent_agent_cfg);
        agents.push_back(cfg.u_lintsissue_agent_agent_cfg);
        agents.push_back(cfg.u_vecissue_agent_agent_cfg);
        agents.push_back(cfg.u_redirect_agent_agent_cfg);
        agents.push_back(cfg.u_sbuffer_agent_agent_cfg);
        agents.push_back(cfg.u_dcache_agent_agent_cfg);
        agents.push_back(cfg.u_int_sink_agent_agent_cfg);
        agents.push_back(cfg.u_L2tlb_agent_agent_cfg);
        agents.push_back(cfg.u_itlb_agent_agent_cfg);
        agents.push_back(cfg.u_prefetch_agent_agent_cfg);
        agents.push_back(cfg.u_io_mem_to_ooo_ctrl_agent_agent_cfg);
        agents.push_back(cfg.u_io_mem_to_ooo_int_wb_agent_agent_cfg);
        agents.push_back(cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg);
        agents.push_back(cfg.u_io_mem_to_ooo_wakeup_agent_agent_cfg);
        agents.push_back(cfg.u_io_mem_to_ooo_iq_feedback_agent_agent_cfg);
        agents.push_back(cfg.u_other_ctrl_agent_agent_cfg);
        foreach(agents[i]) begin
            agents[i].drv_mode=tcnt_dec_base::DRV_0;
            // 环境对常规agent的analysis port采用固定连接，必须保留monitor实例。
            agents[i].mon_sw=tcnt_dec_base::ON;
        end
        // 本专项止于输入接收，保留WB/反馈monitor的原隔离边界。
        // LSQ shadow依赖ctrl monitor每拍发布的真实deq/cancel快照，即使验收止于输入也要采样。
        // WB/反馈monitor仍由各专项边界决定；不启动ROB或资源结算handler。
        cfg.u_io_mem_to_ooo_ctrl_agent_agent_cfg.mon_sw=tcnt_dec_base::ON;
        cfg.u_io_mem_to_ooo_int_wb_agent_agent_cfg.mon_sw=tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg.mon_sw=tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_wakeup_agent_agent_cfg.mon_sw=tcnt_dec_base::OFF;
        cfg.u_io_mem_to_ooo_iq_feedback_agent_agent_cfg.mon_sw=tcnt_dec_base::OFF;
    endfunction
    virtual function void build_phase(uvm_phase phase);
        uvm_factory::get().set_type_override_by_type(memblock_rm::get_type(),memblock_vector_port_rm::get_type());
        super.build_phase(phase);
        // 所有default sequence使用无producer基类，真实LSQ和向量任务由本vseq唯一持有。
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_backendToTopBypass_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(backendToTopBypass_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_fence_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(fence_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_csr_ctrl_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(csr_ctrl_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_lsqcommit_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(lsqcommit_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_lsqenq_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(lsqenq_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_lintsissue_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(lintsissue_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_vecissue_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(vecissue_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_redirect_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(redirect_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_sbuffer_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(sbuffer_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_dcache_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(dcache_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_int_sink_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(int_sink_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_L2tlb_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(L2tlb_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_itlb_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(itlb_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_prefetch_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(prefetch_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_ctrl_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_ctrl_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_int_wb_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_int_wb_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_vec_wb_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_vec_wb_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_wakeup_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_wakeup_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_io_mem_to_ooo_iq_feedback_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(io_mem_to_ooo_iq_feedback_agent_agent_xaction)::type_id::get());
        uvm_config_db#(uvm_object_wrapper)::set(this,"env.u_other_ctrl_agent_agent.sqr.main_phase",
            "default_sequence",tcnt_default_sequence_base#(other_ctrl_agent_agent_xaction)::type_id::get());
    endfunction
    virtual task main_phase(uvm_phase phase);
        memblock_vector_port_smoke_vseq seq;
        phase.raise_objection(this);
        seq=memblock_vector_port_smoke_vseq::type_id::create("vector_port_smoke");
        seq.start(env.vsqr);
        phase.drop_objection(this);
    endtask
endclass
`endif
