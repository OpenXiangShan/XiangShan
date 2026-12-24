`ifndef TC_VECTOR_LIFECYCLE_KNOWN_STA0_EXCLUSION__SV
`define TC_VECTOR_LIFECYCLE_KNOWN_STA0_EXCLUSION__SV
// 显式选择才暂排除已确认RTL场景；原tc_vector_lifecycle和标量入口不安装覆盖。
class tc_vector_lifecycle_known_sta0_exclusion extends tc_vector_lifecycle;
    `uvm_component_utils(tc_vector_lifecycle_known_sta0_exclusion)
    function new(string name="tc_vector_lifecycle_known_sta0_exclusion",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    virtual function void build_phase(uvm_phase phase);
        uvm_factory::get().set_type_override_by_type(
            memblock_main_dispatch_auto_build_main_table_base_sequence::get_type(),
            memblock_known_sta0_exclusion_build_sequence::get_type());
        super.build_phase(phase);
        `uvm_info("KNOWN_RTL_SCOPED_RUN", "STA0 MAB trigger bug confirmed/unfixed: ordinary scalar STORE cross16B excluded; other checks remain enabled", UVM_LOW)
    endfunction
endclass
`endif
