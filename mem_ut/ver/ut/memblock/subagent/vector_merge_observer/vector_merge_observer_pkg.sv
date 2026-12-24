`include "uvm_macros.svh"
package vector_merge_observer_pkg;
    import uvm_pkg::*;
    `include "vector_merge_observer_cfg.sv"
    `include "vector_merge_observer_xaction.sv"
    `include "vector_merge_observer_sequencer.sv"
    `include "vector_merge_observer_default_sequence.sv"
    `include "vector_merge_observer_driver.sv"
    `include "vector_merge_observer_monitor.sv"
    `include "vector_merge_observer.sv"
endpackage
