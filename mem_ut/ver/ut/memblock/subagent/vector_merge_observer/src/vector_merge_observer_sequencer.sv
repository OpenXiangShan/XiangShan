class vector_merge_observer_sequencer extends uvm_sequencer#(vector_merge_observer_xaction);
    `uvm_component_utils(vector_merge_observer_sequencer)
    function new(string name,uvm_component parent); super.new(name,parent); endfunction
endclass
