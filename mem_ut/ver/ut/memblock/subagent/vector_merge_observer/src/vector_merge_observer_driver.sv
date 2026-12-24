class vector_merge_observer_driver extends uvm_driver#(vector_merge_observer_xaction);
    `uvm_component_utils(vector_merge_observer_driver)
    // 固定被动观察器不例化driver，本类保留完整agent结构，禁止驱动只读接口。
    function new(string name,uvm_component parent); super.new(name,parent); endfunction
endclass
