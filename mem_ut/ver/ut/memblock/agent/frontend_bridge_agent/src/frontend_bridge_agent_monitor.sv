class frontend_bridge_agent_monitor extends uvm_monitor;
    `uvm_component_utils(frontend_bridge_agent_monitor)
    virtual frontend_bridge_agent_interface vif;
    // 按四个边界分别计数；不写入架构访存 RM。
    int unsigned in_a_count[FRONTEND_BRIDGE_PORTS], out_a_count[FRONTEND_BRIDGE_PORTS];
    int unsigned out_d_count[FRONTEND_BRIDGE_PORTS], in_d_count[FRONTEND_BRIDGE_PORTS];

    function new(string name, uvm_component parent);
        super.new(name, parent);
    endfunction

    function void build_phase(uvm_phase phase);
        super.build_phase(phase);
        if (!uvm_config_db#(virtual frontend_bridge_agent_interface)::get(this, "", "vif", vif))
            `uvm_fatal(get_type_name(), "missing monitor frontend bridge interface")
    endfunction

    task run_phase(uvm_phase phase);
        forever begin
            @(vif.sample_cb);
            if (vif.sample_cb.rst_n !== 1'b1) continue;
            for (int p = 0; p < FRONTEND_BRIDGE_PORTS; p++) begin
                if (vif.sample_cb.in_a_valid[p] === 1'b1 && vif.sample_cb.in_a_ready[p] === 1'b1)
                    in_a_count[p]++;
                if (vif.sample_cb.out_a_valid[p] === 1'b1 && vif.sample_cb.out_a_ready[p] === 1'b1) begin
                    out_a_count[p]++;
                    `uvm_info("FRONTEND_BRIDGE_A", $sformatf("bridge=%0d source=%0d address=0x%0h size=%0d",
                        p, vif.sample_cb.out_a[p].source, vif.sample_cb.out_a[p].address,
                        vif.sample_cb.out_a[p].size), UVM_LOW)
                end
                if (vif.sample_cb.out_d_valid[p] === 1'b1 && vif.sample_cb.out_d_ready[p] === 1'b1)
                    out_d_count[p]++;
                if (vif.sample_cb.in_d_valid[p] === 1'b1 && vif.sample_cb.actual_in_d_ready[p] === 1'b1) begin
                    in_d_count[p]++;
                    `uvm_info("FRONTEND_BRIDGE_D", $sformatf("bridge=%0d source=%0d beat_total=%0d data_low=0x%0h",
                        p, vif.sample_cb.in_d[p].source, in_d_count[p], vif.sample_cb.in_d[p].data[63:0]), UVM_LOW)
                end
            end
        end
    endtask

    function void check_phase(uvm_phase phase);
        super.check_phase(phase);
        for (int p = 0; p < FRONTEND_BRIDGE_PORTS; p++) begin
            if (in_a_count[p] != out_a_count[p] || out_d_count[p] != in_d_count[p])
                `uvm_error("FRONTEND_BRIDGE_COUNTS", $sformatf("bridge=%0d A in/out=%0d/%0d D out/in=%0d/%0d",
                    p, in_a_count[p], out_a_count[p], out_d_count[p], in_d_count[p]))
        end
    endfunction
endclass
