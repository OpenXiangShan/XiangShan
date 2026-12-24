`ifndef TC_VECTOR_FRAMEWORK_NO_RM_SOFT__SV
`define TC_VECTOR_FRAMEWORK_NO_RM_SOFT__SV

// 软件人工事件专项：保留basicTest启动和observer拓扑，隔离生产RM的真实程序比较合同。
// 必须显式选择本test；不改变basicTest、生产RM或真实RTL生命周期入口。
class tc_vector_framework_no_rm_soft extends basicTest;
    `uvm_component_utils(tc_vector_framework_no_rm_soft)
    function new(string name = "tc_vector_framework_no_rm_soft", uvm_component parent = null);
        super.new(name, parent);
    endfunction
    // env在父类build中创建，故须先安装类型覆盖，再沿用原软件VSEQ配置。
    virtual function void build_phase(uvm_phase phase);
        uvm_factory::get().set_type_override_by_type(
            memblock_rm::get_type(), memblock_vector_port_rm::get_type());
        uvm_factory::get().set_type_override_by_type(
            memblock_vector_rm::get_type(), memblock_vector_regression_no_rm::get_type());
        super.build_phase(phase);
    endfunction
    // 只检查实际工厂类型，不清空状态，不替代软件断言或真实RTL端到端验收。
    virtual function void start_of_simulation_phase(uvm_phase phase);
        super.start_of_simulation_phase(phase);
        if (env == null || env.rm == null || env.vector_rm == null ||
            env.rm.get_type_name() != "memblock_vector_port_rm" ||
            env.vector_rm.get_type_name() != "memblock_vector_regression_no_rm")
            `uvm_fatal("SOFT_NO_RM_TOPOLOGY", "explicit software-only no-RM topology was not installed")
        `uvm_info("SOFT_NO_RM_TOPOLOGY", "software-only; scalar_compare=NOT_RUN vector_compare=NOT_RUN; original software assertions retained", UVM_NONE)
    endfunction
endclass
`endif
