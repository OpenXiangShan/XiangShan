//=========================================================
//File name    : memblock_env.sv
//Author       : OpenAI_Codex
//Module name  : memblock_env
//Discribution : memblock_env : environment top
//Date         : 2026-04-12
//=========================================================
`ifndef MEMBLOCK_ENV__SV
`define MEMBLOCK_ENV__SV

class memblock_env  extends tcnt_env_base;

    memblock_env_cfg cfg;
    memblock_virtual_sequencer vsqr;
    frontend_bridge_agent u_frontend_bridge_agent;

    backendToTopBypass_agent_agent  u_backendToTopBypass_agent_agent    ;
    uvm_tlm_analysis_fifo #(backendToTopBypass_agent_agent_xaction) backendToTopBypass_agent_mon2rm_fifo;

    fence_agent_agent  u_fence_agent_agent    ;
    uvm_tlm_analysis_fifo #(fence_agent_agent_xaction) fence_agent_mon2rm_fifo;

    csr_ctrl_agent_agent  u_csr_ctrl_agent_agent    ;
    uvm_tlm_analysis_fifo #(csr_ctrl_agent_agent_xaction) csr_ctrl_agent_mon2rm_fifo;

    lsqcommit_agent_agent  u_lsqcommit_agent_agent    ;
    uvm_tlm_analysis_fifo #(lsqcommit_agent_agent_xaction) lsqcommit_agent_mon2rm_fifo;

    lsqenq_agent_agent  u_lsqenq_agent_agent    ;
    uvm_tlm_analysis_fifo #(lsqenq_agent_agent_xaction) lsqenq_agent_mon2rm_fifo;

    lintsissue_agent_agent  u_lintsissue_agent_agent    ;
    uvm_tlm_analysis_fifo #(lintsissue_agent_agent_xaction) lintsissue_agent_mon2rm_fifo;

    vecissue_agent_agent  u_vecissue_agent_agent    ;
    uvm_tlm_analysis_fifo #(vecissue_agent_agent_xaction) vecissue_agent_mon2rm_fifo;

    redirect_agent_agent  u_redirect_agent_agent    ;
    uvm_tlm_analysis_fifo #(redirect_agent_agent_xaction) redirect_agent_mon2rm_fifo;

    sbuffer_agent_agent  u_sbuffer_agent_agent    ;
    uvm_tlm_analysis_fifo #(sbuffer_agent_agent_xaction) sbuffer_agent_mon2rm_fifo;

    dcache_agent_agent  u_dcache_agent_agent    ;
    uvm_tlm_analysis_fifo #(dcache_agent_agent_xaction) dcache_agent_mon2rm_fifo;

    int_sink_agent_agent  u_int_sink_agent_agent    ;
    uvm_tlm_analysis_fifo #(int_sink_agent_agent_xaction) int_sink_agent_mon2rm_fifo;

    L2tlb_agent_agent  u_L2tlb_agent_agent    ;
    uvm_tlm_analysis_fifo #(L2tlb_agent_agent_xaction) L2tlb_agent_mon2rm_fifo;

    itlb_agent_agent  u_itlb_agent_agent    ;
    uvm_tlm_analysis_fifo #(itlb_agent_agent_xaction) itlb_agent_mon2rm_fifo;

    prefetch_agent_agent  u_prefetch_agent_agent    ;
    uvm_tlm_analysis_fifo #(prefetch_agent_agent_xaction) prefetch_agent_mon2rm_fifo;

    io_mem_to_ooo_ctrl_agent_agent  u_io_mem_to_ooo_ctrl_agent_agent    ;
    uvm_tlm_analysis_fifo #(io_mem_to_ooo_ctrl_agent_agent_xaction) io_mem_to_ooo_ctrl_agent_mon2rm_fifo;

    io_mem_to_ooo_int_wb_agent_agent  u_io_mem_to_ooo_int_wb_agent_agent    ;
    uvm_tlm_analysis_fifo #(io_mem_to_ooo_int_wb_agent_agent_xaction) io_mem_to_ooo_int_wb_agent_mon2rm_fifo;

    io_mem_to_ooo_vec_wb_agent_agent  u_io_mem_to_ooo_vec_wb_agent_agent    ;
    uvm_tlm_analysis_fifo #(io_mem_to_ooo_vec_wb_agent_agent_xaction) io_mem_to_ooo_vec_wb_agent_mon2rm_fifo;

    io_mem_to_ooo_wakeup_agent_agent  u_io_mem_to_ooo_wakeup_agent_agent    ;
    uvm_tlm_analysis_fifo #(io_mem_to_ooo_wakeup_agent_agent_xaction) io_mem_to_ooo_wakeup_agent_mon2rm_fifo;

    io_mem_to_ooo_iq_feedback_agent_agent  u_io_mem_to_ooo_iq_feedback_agent_agent    ;
    uvm_tlm_analysis_fifo #(io_mem_to_ooo_iq_feedback_agent_agent_xaction) io_mem_to_ooo_iq_feedback_agent_mon2rm_fifo;

    other_ctrl_agent_agent  u_other_ctrl_agent_agent    ;
    uvm_tlm_analysis_fifo #(other_ctrl_agent_agent_xaction) other_ctrl_agent_mon2rm_fifo;

    // 内部请求/错误来源共用一条被动事实流，RM adapter是唯一消费者。
    cmo_path_agent u_cmo_path_agent;
    cmo_path_agent_cfg cmo_path_cfg;
    uvm_tlm_analysis_fifo #(cmo_path_agent_xaction) cmo_path_agent_mon2rm_fifo;

    uvm_tlm_analysis_fifo #(memblock_common_xaction) rm2scb_exp_fifo;
    uvm_tlm_analysis_fifo #(memblock_common_xaction) rm2scb_act_fifo;

    memblock_rm  rm;
    // 与标量RM并列的向量组件；本环只初始化只读API，不接管标量端口或执行流程。
    memblock_vector_rm vector_rm;
    // 中文注释：单向提交观察者与实际内存边界源；框架不查询RM进度。
    memblock_rm_commit_observer commit_observer;
    memblock_shared_store_checkpoint_source store_checkpoint_source;
    //aa_test_reg_model	reg_model;
    tcnt_scb_base #(memblock_common_xaction) scb;

    `uvm_component_utils(memblock_env)

    extern         function      new(string name , uvm_component parent);
    // 内部汇总采样只入公共raw服务，不接RM/scoreboard，不拥有恢复或状态表。
    vector_merge_observer u_vector_merge_observer;
    extern virtual function void build_phase(uvm_phase phase);
    extern virtual function void connect_phase(uvm_phase phase);
    extern virtual task run_phase(uvm_phase phase);
endclass

function memblock_env::new(string name , uvm_component parent);
    super.new(name, parent);
endfunction

function void memblock_env::build_phase(uvm_phase phase);
    super.build_phase(phase);

    if(!uvm_config_db#(memblock_env_cfg)::get(this,"","cfg",this.cfg)) begin
        cfg = memblock_env_cfg::type_id::create("cfg",this);
        void'(this.cfg.randomize());
        `uvm_info(get_type_name(),$sformatf("build_phase: env cfg is not set, create and randomize by self!!!"),UVM_NONE);
    end else begin
        `uvm_info(get_type_name(),$sformatf("build_phase: get_cfg !!!"),UVM_DEBUG);
    end

    begin
        vector_merge_observer_cfg observer_cfg;
        memblock_vector_scalar_cache_owner_reader scalar_reader;
        process reader_creation_process;
        string reader_creation_randstate;
        observer_cfg=vector_merge_observer_cfg::type_id::create("vector_merge_cfg");
        // plain class构造同样消耗parent随机种子；只读桥不能改变标量/向量原随机序列。
        reader_creation_process=process::self();reader_creation_randstate=reader_creation_process.get_randstate();
        scalar_reader=new();reader_creation_process.set_randstate(reader_creation_randstate);
        observer_cfg.scalar_owner_reader=scalar_reader;
        uvm_config_db#(vector_merge_observer_cfg)::set(this,"u_vector_merge_observer","cfg",observer_cfg);
        u_vector_merge_observer=vector_merge_observer::type_id::create("u_vector_merge_observer",this);
    end
    this.cfg.apply_user_cfg();
    this.vsqr = memblock_virtual_sequencer::type_id::create("vsqr", this);
    if (cfg.u_frontend_bridge_agent_cfg.enabled) begin
        uvm_config_db#(frontend_bridge_agent_cfg)::set(
            this, "u_frontend_bridge_agent", "cfg", cfg.u_frontend_bridge_agent_cfg);
        u_frontend_bridge_agent = frontend_bridge_agent::type_id::create("u_frontend_bridge_agent", this);
    end

    backendToTopBypass_agent_mon2rm_fifo = new($sformatf("backendToTopBypass_agent_mon2rm_fifo"),this) ;
    this.u_backendToTopBypass_agent_agent = backendToTopBypass_agent_agent::type_id::create("u_backendToTopBypass_agent_agent",this);
    uvm_config_db#(backendToTopBypass_agent_agent_cfg)::set(this,"u_backendToTopBypass_agent_agent","cfg",this.cfg.u_backendToTopBypass_agent_agent_cfg) ;

    fence_agent_mon2rm_fifo = new($sformatf("fence_agent_mon2rm_fifo"),this) ;
    this.u_fence_agent_agent = fence_agent_agent::type_id::create("u_fence_agent_agent",this);
    uvm_config_db#(fence_agent_agent_cfg)::set(this,"u_fence_agent_agent","cfg",this.cfg.u_fence_agent_agent_cfg) ;

    csr_ctrl_agent_mon2rm_fifo = new($sformatf("csr_ctrl_agent_mon2rm_fifo"),this) ;
    this.u_csr_ctrl_agent_agent = csr_ctrl_agent_agent::type_id::create("u_csr_ctrl_agent_agent",this);
    uvm_config_db#(csr_ctrl_agent_agent_cfg)::set(this,"u_csr_ctrl_agent_agent","cfg",this.cfg.u_csr_ctrl_agent_agent_cfg) ;

    lsqcommit_agent_mon2rm_fifo = new($sformatf("lsqcommit_agent_mon2rm_fifo"),this) ;
    this.u_lsqcommit_agent_agent = lsqcommit_agent_agent::type_id::create("u_lsqcommit_agent_agent",this);
    uvm_config_db#(lsqcommit_agent_agent_cfg)::set(this,"u_lsqcommit_agent_agent","cfg",this.cfg.u_lsqcommit_agent_agent_cfg) ;

    lsqenq_agent_mon2rm_fifo = new($sformatf("lsqenq_agent_mon2rm_fifo"),this) ;
    this.u_lsqenq_agent_agent = lsqenq_agent_agent::type_id::create("u_lsqenq_agent_agent",this);
    uvm_config_db#(lsqenq_agent_agent_cfg)::set(this,"u_lsqenq_agent_agent","cfg",this.cfg.u_lsqenq_agent_agent_cfg) ;

    lintsissue_agent_mon2rm_fifo = new($sformatf("lintsissue_agent_mon2rm_fifo"),this) ;
    this.u_lintsissue_agent_agent = lintsissue_agent_agent::type_id::create("u_lintsissue_agent_agent",this);
    uvm_config_db#(lintsissue_agent_agent_cfg)::set(this,"u_lintsissue_agent_agent","cfg",this.cfg.u_lintsissue_agent_agent_cfg) ;

    vecissue_agent_mon2rm_fifo = new($sformatf("vecissue_agent_mon2rm_fifo"),this) ;
    this.u_vecissue_agent_agent = vecissue_agent_agent::type_id::create("u_vecissue_agent_agent",this);
    uvm_config_db#(vecissue_agent_agent_cfg)::set(this,"u_vecissue_agent_agent","cfg",this.cfg.u_vecissue_agent_agent_cfg) ;

    redirect_agent_mon2rm_fifo = new($sformatf("redirect_agent_mon2rm_fifo"),this) ;
    this.u_redirect_agent_agent = redirect_agent_agent::type_id::create("u_redirect_agent_agent",this);
    uvm_config_db#(redirect_agent_agent_cfg)::set(this,"u_redirect_agent_agent","cfg",this.cfg.u_redirect_agent_agent_cfg) ;

    sbuffer_agent_mon2rm_fifo = new($sformatf("sbuffer_agent_mon2rm_fifo"),this) ;
    this.u_sbuffer_agent_agent = sbuffer_agent_agent::type_id::create("u_sbuffer_agent_agent",this);
    uvm_config_db#(sbuffer_agent_agent_cfg)::set(this,"u_sbuffer_agent_agent","cfg",this.cfg.u_sbuffer_agent_agent_cfg) ;

    dcache_agent_mon2rm_fifo = new($sformatf("dcache_agent_mon2rm_fifo"),this) ;
    this.u_dcache_agent_agent = dcache_agent_agent::type_id::create("u_dcache_agent_agent",this);
    uvm_config_db#(dcache_agent_agent_cfg)::set(this,"u_dcache_agent_agent","cfg",this.cfg.u_dcache_agent_agent_cfg) ;

    int_sink_agent_mon2rm_fifo = new($sformatf("int_sink_agent_mon2rm_fifo"),this) ;
    this.u_int_sink_agent_agent = int_sink_agent_agent::type_id::create("u_int_sink_agent_agent",this);
    uvm_config_db#(int_sink_agent_agent_cfg)::set(this,"u_int_sink_agent_agent","cfg",this.cfg.u_int_sink_agent_agent_cfg) ;

    L2tlb_agent_mon2rm_fifo = new($sformatf("L2tlb_agent_mon2rm_fifo"),this) ;
    this.u_L2tlb_agent_agent = L2tlb_agent_agent::type_id::create("u_L2tlb_agent_agent",this);
    uvm_config_db#(L2tlb_agent_agent_cfg)::set(this,"u_L2tlb_agent_agent","cfg",this.cfg.u_L2tlb_agent_agent_cfg) ;

    itlb_agent_mon2rm_fifo = new($sformatf("itlb_agent_mon2rm_fifo"),this) ;
    this.u_itlb_agent_agent = itlb_agent_agent::type_id::create("u_itlb_agent_agent",this);
    uvm_config_db#(itlb_agent_agent_cfg)::set(this,"u_itlb_agent_agent","cfg",this.cfg.u_itlb_agent_agent_cfg) ;

    prefetch_agent_mon2rm_fifo = new($sformatf("prefetch_agent_mon2rm_fifo"),this) ;
    this.u_prefetch_agent_agent = prefetch_agent_agent::type_id::create("u_prefetch_agent_agent",this);
    uvm_config_db#(prefetch_agent_agent_cfg)::set(this,"u_prefetch_agent_agent","cfg",this.cfg.u_prefetch_agent_agent_cfg) ;

    io_mem_to_ooo_ctrl_agent_mon2rm_fifo = new($sformatf("io_mem_to_ooo_ctrl_agent_mon2rm_fifo"),this) ;
    this.u_io_mem_to_ooo_ctrl_agent_agent = io_mem_to_ooo_ctrl_agent_agent::type_id::create("u_io_mem_to_ooo_ctrl_agent_agent",this);
    uvm_config_db#(io_mem_to_ooo_ctrl_agent_agent_cfg)::set(this,"u_io_mem_to_ooo_ctrl_agent_agent","cfg",this.cfg.u_io_mem_to_ooo_ctrl_agent_agent_cfg) ;

    io_mem_to_ooo_int_wb_agent_mon2rm_fifo = new($sformatf("io_mem_to_ooo_int_wb_agent_mon2rm_fifo"),this) ;
    this.u_io_mem_to_ooo_int_wb_agent_agent = io_mem_to_ooo_int_wb_agent_agent::type_id::create("u_io_mem_to_ooo_int_wb_agent_agent",this);
    uvm_config_db#(io_mem_to_ooo_int_wb_agent_agent_cfg)::set(this,"u_io_mem_to_ooo_int_wb_agent_agent","cfg",this.cfg.u_io_mem_to_ooo_int_wb_agent_agent_cfg) ;

    io_mem_to_ooo_vec_wb_agent_mon2rm_fifo = new($sformatf("io_mem_to_ooo_vec_wb_agent_mon2rm_fifo"),this) ;
    this.u_io_mem_to_ooo_vec_wb_agent_agent = io_mem_to_ooo_vec_wb_agent_agent::type_id::create("u_io_mem_to_ooo_vec_wb_agent_agent",this);
    uvm_config_db#(io_mem_to_ooo_vec_wb_agent_agent_cfg)::set(this,"u_io_mem_to_ooo_vec_wb_agent_agent","cfg",this.cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg) ;

    io_mem_to_ooo_wakeup_agent_mon2rm_fifo = new($sformatf("io_mem_to_ooo_wakeup_agent_mon2rm_fifo"),this) ;
    this.u_io_mem_to_ooo_wakeup_agent_agent = io_mem_to_ooo_wakeup_agent_agent::type_id::create("u_io_mem_to_ooo_wakeup_agent_agent",this);
    uvm_config_db#(io_mem_to_ooo_wakeup_agent_agent_cfg)::set(this,"u_io_mem_to_ooo_wakeup_agent_agent","cfg",this.cfg.u_io_mem_to_ooo_wakeup_agent_agent_cfg) ;

    io_mem_to_ooo_iq_feedback_agent_mon2rm_fifo = new($sformatf("io_mem_to_ooo_iq_feedback_agent_mon2rm_fifo"),this) ;
    this.u_io_mem_to_ooo_iq_feedback_agent_agent = io_mem_to_ooo_iq_feedback_agent_agent::type_id::create("u_io_mem_to_ooo_iq_feedback_agent_agent",this);
    uvm_config_db#(io_mem_to_ooo_iq_feedback_agent_agent_cfg)::set(this,"u_io_mem_to_ooo_iq_feedback_agent_agent","cfg",this.cfg.u_io_mem_to_ooo_iq_feedback_agent_agent_cfg) ;

    other_ctrl_agent_mon2rm_fifo = new($sformatf("other_ctrl_agent_mon2rm_fifo"),this) ;
    this.u_other_ctrl_agent_agent = other_ctrl_agent_agent::type_id::create("u_other_ctrl_agent_agent",this);
    uvm_config_db#(other_ctrl_agent_agent_cfg)::set(this,"u_other_ctrl_agent_agent","cfg",this.cfg.u_other_ctrl_agent_agent_cfg) ;

    cmo_path_agent_mon2rm_fifo = new("cmo_path_agent_mon2rm_fifo",this);
    cmo_path_cfg = cmo_path_agent_cfg::type_id::create("cmo_path_cfg");
    uvm_config_db#(cmo_path_agent_cfg)::set(this,"u_cmo_path_agent","cfg",cmo_path_cfg);
    this.u_cmo_path_agent = cmo_path_agent::type_id::create("u_cmo_path_agent",this);
    // 通过现有RM实例config入口交接FIFO，避免新增竞争消费者或公共错误历史副本。
    uvm_config_db#(uvm_tlm_analysis_fifo#(cmo_path_agent_xaction))::set(
        this,"rm","cmo_path_fifo",cmo_path_agent_mon2rm_fifo);

    rm2scb_exp_fifo = new($sformatf("rm2scb_exp_fifo"),this) ;
    rm2scb_act_fifo = new($sformatf("rm2scb_act_fifo"),this) ;

    this.rm = memblock_rm::type_id::create("rm", this);
    uvm_config_db#(memblock_env_cfg)::set(this,"rm","cfg",this.cfg) ;
    this.vector_rm = memblock_vector_rm::type_id::create("vector_rm", this);
    this.scb = tcnt_scb_base#(memblock_common_xaction)::type_id::create("scb", this);

endfunction

function void memblock_env::connect_phase(uvm_phase phase);
    super.connect_phase(phase);
    // 三个桥的传输由 scenario 比对，不接入架构访存 RM。
    if (u_frontend_bridge_agent != null)
        vsqr.frontend_bridge_sqr = u_frontend_bridge_agent.sqr;
    // 中文注释：连接期建立类型化事实通道，早于任何真实dispatch admission。
    commit_observer = new();
    commit_observer.owner = this.rm;
    this.rm.observer_commit_binding = commit_observer;
    store_checkpoint_source = new();
    common_data_transaction::get().bind_commit_observer(commit_observer);
    common_data_transaction::get().bind_store_checkpoint_source(store_checkpoint_source);
    //rm.reg_model = this.reg_model;
    this.u_cmo_path_agent.mon_item_port.connect(this.cmo_path_agent_mon2rm_fifo.analysis_export);
    // 独立被动订阅，不与原标量FIFO竞争消费；向量阶段独立维护错误来源归属。
    // 生产vector RM必构造两个端点；显式no-RM替身保持两者为空，不订阅输入。
    if(this.vector_rm!=null) begin
        if(this.vector_rm.memory_path_fifo!=null && this.vector_rm.actual_path_port!=null) begin
            this.u_cmo_path_agent.mon_item_port.connect(this.vector_rm.memory_path_fifo.analysis_export);
            this.u_cmo_path_agent.mon_item_port.connect(this.vector_rm.actual_path_port);
        end else if(this.vector_rm.memory_path_fifo!=null || this.vector_rm.actual_path_port!=null) begin
            `uvm_fatal("VEC_RM_PATH_ENDPOINTS","vector RM CMO path endpoints must both be constructed or both absent")
        end
    end

    this.u_backendToTopBypass_agent_agent.mon_item_port.connect(this.backendToTopBypass_agent_mon2rm_fifo.analysis_export);
    this.rm.backendToTopBypass_agent_mon_item_port.connect(this.backendToTopBypass_agent_mon2rm_fifo.blocking_get_export);

    this.u_fence_agent_agent.mon_item_port.connect(this.fence_agent_mon2rm_fifo.analysis_export);
    this.rm.fence_agent_mon_item_port.connect(this.fence_agent_mon2rm_fifo.blocking_get_export);

    this.u_csr_ctrl_agent_agent.mon_item_port.connect(this.csr_ctrl_agent_mon2rm_fifo.analysis_export);
    this.rm.csr_ctrl_agent_mon_item_port.connect(this.csr_ctrl_agent_mon2rm_fifo.blocking_get_export);

    this.u_lsqcommit_agent_agent.mon_item_port.connect(this.lsqcommit_agent_mon2rm_fifo.analysis_export);
    this.rm.lsqcommit_agent_mon_item_port.connect(this.lsqcommit_agent_mon2rm_fifo.blocking_get_export);

    this.u_lsqenq_agent_agent.mon_item_port.connect(this.lsqenq_agent_mon2rm_fifo.analysis_export);
    this.rm.lsqenq_agent_mon_item_port.connect(this.lsqenq_agent_mon2rm_fifo.blocking_get_export);

    this.u_lintsissue_agent_agent.mon_item_port.connect(this.lintsissue_agent_mon2rm_fifo.analysis_export);
    this.rm.lintsissue_agent_mon_item_port.connect(this.lintsissue_agent_mon2rm_fifo.blocking_get_export);

    this.u_vecissue_agent_agent.mon_item_port.connect(this.vecissue_agent_mon2rm_fifo.analysis_export);
    this.rm.vecissue_agent_mon_item_port.connect(this.vecissue_agent_mon2rm_fifo.blocking_get_export);

    this.u_redirect_agent_agent.mon_item_port.connect(this.redirect_agent_mon2rm_fifo.analysis_export);
    this.rm.redirect_agent_mon_item_port.connect(this.redirect_agent_mon2rm_fifo.blocking_get_export);

    this.u_sbuffer_agent_agent.mon_item_port.connect(this.sbuffer_agent_mon2rm_fifo.analysis_export);
    this.rm.sbuffer_agent_mon_item_port.connect(this.sbuffer_agent_mon2rm_fifo.blocking_get_export);

    this.u_dcache_agent_agent.mon_item_port.connect(this.dcache_agent_mon2rm_fifo.analysis_export);
    this.rm.dcache_agent_mon_item_port.connect(this.dcache_agent_mon2rm_fifo.blocking_get_export);

    this.u_int_sink_agent_agent.mon_item_port.connect(this.int_sink_agent_mon2rm_fifo.analysis_export);
    this.rm.int_sink_agent_mon_item_port.connect(this.int_sink_agent_mon2rm_fifo.blocking_get_export);

    this.rm.L2tlb_agent_mon_item_port.connect(this.L2tlb_agent_mon2rm_fifo.blocking_get_export);
    if(this.cfg.u_L2tlb_agent_agent_cfg.mon_sw==tcnt_dec_base::ON) begin
        this.u_L2tlb_agent_agent.mon_item_port.connect(this.L2tlb_agent_mon2rm_fifo.analysis_export);
    end

    this.u_itlb_agent_agent.mon_item_port.connect(this.itlb_agent_mon2rm_fifo.analysis_export);
    this.rm.itlb_agent_mon_item_port.connect(this.itlb_agent_mon2rm_fifo.blocking_get_export);

    this.u_prefetch_agent_agent.mon_item_port.connect(this.prefetch_agent_mon2rm_fifo.analysis_export);
    this.rm.prefetch_agent_mon_item_port.connect(this.prefetch_agent_mon2rm_fifo.blocking_get_export);

    this.rm.io_mem_to_ooo_ctrl_agent_mon_item_port.connect(this.io_mem_to_ooo_ctrl_agent_mon2rm_fifo.blocking_get_export);
    if(this.cfg.u_io_mem_to_ooo_ctrl_agent_agent_cfg.mon_sw==tcnt_dec_base::ON) begin
        this.u_io_mem_to_ooo_ctrl_agent_agent.mon_item_port.connect(this.io_mem_to_ooo_ctrl_agent_mon2rm_fifo.analysis_export);
    end

    this.rm.io_mem_to_ooo_int_wb_agent_mon_item_port.connect(this.io_mem_to_ooo_int_wb_agent_mon2rm_fifo.blocking_get_export);
    if(this.cfg.u_io_mem_to_ooo_int_wb_agent_agent_cfg.mon_sw==tcnt_dec_base::ON) begin
        this.u_io_mem_to_ooo_int_wb_agent_agent.mon_item_port.connect(this.io_mem_to_ooo_int_wb_agent_mon2rm_fifo.analysis_export);
    end

    this.rm.io_mem_to_ooo_vec_wb_agent_mon_item_port.connect(this.io_mem_to_ooo_vec_wb_agent_mon2rm_fifo.blocking_get_export);
    if(this.cfg.u_io_mem_to_ooo_vec_wb_agent_agent_cfg.mon_sw==tcnt_dec_base::ON) begin
        this.u_io_mem_to_ooo_vec_wb_agent_agent.mon_item_port.connect(this.io_mem_to_ooo_vec_wb_agent_mon2rm_fifo.analysis_export);
    end

    this.rm.io_mem_to_ooo_wakeup_agent_mon_item_port.connect(this.io_mem_to_ooo_wakeup_agent_mon2rm_fifo.blocking_get_export);
    if(this.cfg.u_io_mem_to_ooo_wakeup_agent_agent_cfg.mon_sw==tcnt_dec_base::ON) begin
        this.u_io_mem_to_ooo_wakeup_agent_agent.mon_item_port.connect(this.io_mem_to_ooo_wakeup_agent_mon2rm_fifo.analysis_export);
    end

    this.rm.io_mem_to_ooo_iq_feedback_agent_mon_item_port.connect(this.io_mem_to_ooo_iq_feedback_agent_mon2rm_fifo.blocking_get_export);
    if(this.cfg.u_io_mem_to_ooo_iq_feedback_agent_agent_cfg.mon_sw==tcnt_dec_base::ON) begin
        this.u_io_mem_to_ooo_iq_feedback_agent_agent.mon_item_port.connect(this.io_mem_to_ooo_iq_feedback_agent_mon2rm_fifo.analysis_export);
    end

    this.u_other_ctrl_agent_agent.mon_item_port.connect(this.other_ctrl_agent_mon2rm_fifo.analysis_export);
    this.rm.other_ctrl_agent_mon_item_port.connect(this.other_ctrl_agent_mon2rm_fifo.blocking_get_export);

    this.rm.rm_item_exp_port.connect(this.rm2scb_exp_fifo.analysis_export);
    this.scb.exp_port.connect(this.rm2scb_exp_fifo.blocking_get_export);
    this.rm.rm_item_act_port.connect(this.rm2scb_act_fifo.analysis_export);
    this.scb.act_port.connect(this.rm2scb_act_fifo.blocking_get_export);

    if (this.vsqr == null) begin
        `uvm_fatal(get_type_name(), "vsqr is null")
    end

    if (this.u_backendToTopBypass_agent_agent != null) begin
        this.vsqr.backendToTopBypass_sqr = this.u_backendToTopBypass_agent_agent.sqr;
    end
    if (this.u_fence_agent_agent != null) begin
        this.vsqr.fence_sqr = this.u_fence_agent_agent.sqr;
    end
    if (this.u_csr_ctrl_agent_agent != null) begin
        this.vsqr.csr_ctrl_sqr = this.u_csr_ctrl_agent_agent.sqr;
    end
    if (this.u_lsqcommit_agent_agent != null) begin
        this.vsqr.lsqcommit_sqr = this.u_lsqcommit_agent_agent.sqr;
    end
    if (this.u_lsqenq_agent_agent != null) begin
        this.vsqr.lsqenq_sqr = this.u_lsqenq_agent_agent.sqr;
    end
    if (this.u_lintsissue_agent_agent != null) begin
        this.vsqr.lintsissue_sqr = this.u_lintsissue_agent_agent.sqr;
    end
    if (this.u_vecissue_agent_agent != null) begin
        this.vsqr.vecissue_sqr = this.u_vecissue_agent_agent.sqr;
    end
    if (this.u_redirect_agent_agent != null) begin
        this.vsqr.redirect_sqr = this.u_redirect_agent_agent.sqr;
    end
    if (this.u_sbuffer_agent_agent != null) begin
        this.vsqr.sbuffer_sqr = this.u_sbuffer_agent_agent.sqr;
    end
    if (this.u_dcache_agent_agent != null) begin
        this.vsqr.dcache_sqr = this.u_dcache_agent_agent.sqr;
    end
    if (this.u_int_sink_agent_agent != null) begin
        this.vsqr.int_sink_sqr = this.u_int_sink_agent_agent.sqr;
    end
    if (this.u_L2tlb_agent_agent != null) begin
        this.vsqr.L2tlb_sqr = this.u_L2tlb_agent_agent.sqr;
    end
    if (this.u_itlb_agent_agent != null) begin
        this.vsqr.itlb_sqr = this.u_itlb_agent_agent.sqr;
    end
    if (this.u_prefetch_agent_agent != null) begin
        this.vsqr.prefetch_sqr = this.u_prefetch_agent_agent.sqr;
    end
    if (this.u_io_mem_to_ooo_ctrl_agent_agent != null) begin
        this.vsqr.io_mem_to_ooo_ctrl_sqr = this.u_io_mem_to_ooo_ctrl_agent_agent.sqr;
    end
    if (this.u_io_mem_to_ooo_int_wb_agent_agent != null) begin
        this.vsqr.io_mem_to_ooo_int_wb_sqr = this.u_io_mem_to_ooo_int_wb_agent_agent.sqr;
    end
    if (this.u_io_mem_to_ooo_vec_wb_agent_agent != null) begin
        this.vsqr.io_mem_to_ooo_vec_wb_sqr = this.u_io_mem_to_ooo_vec_wb_agent_agent.sqr;
    end
    if (this.u_io_mem_to_ooo_wakeup_agent_agent != null) begin
        this.vsqr.io_mem_to_ooo_wakeup_sqr = this.u_io_mem_to_ooo_wakeup_agent_agent.sqr;
    end
    if (this.u_io_mem_to_ooo_iq_feedback_agent_agent != null) begin
        this.vsqr.io_mem_to_ooo_iq_feedback_sqr = this.u_io_mem_to_ooo_iq_feedback_agent_agent.sqr;
    end
    if (this.u_other_ctrl_agent_agent != null) begin
        this.vsqr.other_ctrl_sqr = this.u_other_ctrl_agent_agent.sqr;
    end

endfunction

// 常驻承接真实复位，避免复位后才启动的专项 adapter 漏同步公共模型。
task memblock_env::run_phase(uvm_phase phase);
    super.run_phase(phase);
    forever begin
        // 直接等待公共状态变化；复位发布者及按代次幂等服务沿用原实现。
        wait (memblock_sync_pkg::l2tlb_runtime_reset_active);
        common_data_transaction::get().reset_pma_pmp_csr_replay_for_runtime_epoch();
        wait (!memblock_sync_pkg::l2tlb_runtime_reset_active);
    end
endtask

`endif
