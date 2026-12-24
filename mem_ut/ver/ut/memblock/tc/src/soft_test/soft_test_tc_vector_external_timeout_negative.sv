`ifndef SOFT_TEST_TC_VECTOR_EXTERNAL_TIMEOUT_NEGATIVE__SV
`define SOFT_TEST_TC_VECTOR_EXTERNAL_TIMEOUT_NEGATIVE__SV
// 仅全局绝对timeout负向入口恢复显式命令行time；basicTest及标量默认设置完整保留。
class soft_test_tc_vector_external_timeout_negative extends basicTest;
    `uvm_component_utils(soft_test_tc_vector_external_timeout_negative)
    function new(string name="soft_test_tc_vector_external_timeout_negative",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    virtual function void build_phase(uvm_phase phase);
        time saved_timeout;
        string timeout_argument;
        uvm_cmdline_processor clp;
        bit explicit_timeout;
        clp=uvm_cmdline_processor::get_inst();
        explicit_timeout=clp.get_arg_value("+UVM_TIMEOUT=",timeout_argument)!=0;
        saved_timeout=uvm_top.phase_timeout;
        super.build_phase(phase);
        if(!explicit_timeout || saved_timeout==0)
            `uvm_fatal("VEC_EXTERNAL_TIMEOUT_SETUP","negative test requires explicit nonzero +UVM_TIMEOUT")
        // root已在build解析为time；不重算单位，不在run启动后替换正在计时的deadline。
        uvm_top.set_timeout(saved_timeout);
        `uvm_info("VEC_EXTERNAL_TIMEOUT_SETUP",$sformatf("restored explicit absolute phase_timeout=%0t arg=%s; no timeout catcher",
            uvm_top.phase_timeout,timeout_argument),UVM_LOW)
    endfunction
endclass
`endif
