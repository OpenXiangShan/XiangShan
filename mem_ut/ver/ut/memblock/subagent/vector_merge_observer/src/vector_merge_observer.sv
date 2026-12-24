class vector_merge_observer extends uvm_agent;
    `uvm_component_utils(vector_merge_observer)
    vector_merge_observer_cfg cfg;
    vector_merge_observer_monitor mon;
    function new(string name,uvm_component parent); super.new(name,parent); endfunction
    function void build_phase(uvm_phase phase);
        super.build_phase(phase);
        if(!uvm_config_db#(vector_merge_observer_cfg)::get(this,"","cfg",cfg))
            `uvm_fatal("VEC_MERGE_MON","passive observer requires explicit env cfg")
        void'(uvm_config_db#(bit)::get(this,"","capture_enabled",cfg.capture_enabled));
        uvm_config_db#(vector_merge_observer_cfg)::set(this,"mon","cfg",cfg);
        mon=vector_merge_observer_monitor::type_id::create("mon",this);
    endfunction
endclass
