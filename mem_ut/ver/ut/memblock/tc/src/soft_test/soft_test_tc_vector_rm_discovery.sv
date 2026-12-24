`ifndef SOFT_TEST_TC_VECTOR_RM_DISCOVERY__SV
`define SOFT_TEST_TC_VECTOR_RM_DISCOVERY__SV

// 中文注释：仅用于无DUT激励、反复重建主表的软件fixture，不能用于真实指令验收。
// 保留标量组件的构建/连接/终场检查，只不让其把人工静态表初始化为待比较程序。
class memblock_rm_static_fixture extends memblock_rm;
    `uvm_component_utils(memblock_rm_static_fixture)
    function new(string name, uvm_component parent);
        super.new(name, parent);
    endfunction
    virtual task main_phase(uvm_phase phase);
        // 不调用原main_phase；软件fixture没有标量接口流量或提交事实。
    endtask
endclass

// 抽象职责：软件专项独立拓扑；只覆盖本testcase的env.rm，不影响生产工厂默认值。
class soft_test_tc_vector_rm_discovery extends basicTest;
    `uvm_component_utils(soft_test_tc_vector_rm_discovery)
    function new(string name = "soft_test_tc_vector_rm_discovery", uvm_component parent = null);
        super.new(name, parent);
    endfunction
    virtual function void build_phase(uvm_phase phase);
        memblock_rm::type_id::set_inst_override(memblock_rm_static_fixture::get_type(), "env.rm", this);
        super.build_phase(phase);
    endfunction
endclass

`endif
