class frontend_bridge_agent extends uvm_agent;
    `uvm_component_utils(frontend_bridge_agent)

    frontend_bridge_agent_sequencer sqr;
    frontend_bridge_agent_driver drv;
    frontend_bridge_agent_monitor mon;

    function new(string name, uvm_component parent);
        super.new(name, parent);
    endfunction

    function void build_phase(uvm_phase phase);
        frontend_bridge_agent_cfg cfg;
        virtual frontend_bridge_agent_interface vif;
        super.build_phase(phase);
        if (!uvm_config_db#(frontend_bridge_agent_cfg)::get(this, "", "cfg", cfg) ||
            cfg == null || !cfg.enabled) begin
            `uvm_fatal(get_type_name(), "frontend bridge agent requires enabled cfg")
        end
        if (!uvm_config_db#(virtual frontend_bridge_agent_interface)::get(this, "", "vif", vif) ||
            vif == null) begin
            `uvm_fatal(get_type_name(), "frontend bridge interface is not connected")
        end
        uvm_config_db#(virtual frontend_bridge_agent_interface)::set(this, "drv", "vif", vif);
        uvm_config_db#(virtual frontend_bridge_agent_interface)::set(this, "mon", "vif", vif);
        sqr = frontend_bridge_agent_sequencer::type_id::create("sqr", this);
        drv = frontend_bridge_agent_driver::type_id::create("drv", this);
        mon = frontend_bridge_agent_monitor::type_id::create("mon", this);
    endfunction

    function void connect_phase(uvm_phase phase);
        super.connect_phase(phase);
        drv.seq_item_port.connect(sqr.seq_item_export);
    endfunction
endclass
