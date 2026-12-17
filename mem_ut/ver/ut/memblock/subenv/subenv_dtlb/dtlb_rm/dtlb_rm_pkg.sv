`ifndef MEMBLOCK_DTLB_RM_PKG_SV
`define MEMBLOCK_DTLB_RM_PKG_SV
`include "memblock_compile_params.svh"
`ifdef MEMBLOCK_RM_DTLB_EN
package dtlb_rm_pkg;
    `include "dtlb_rm_types.sv"
    `include "dtlb_rm_translate.sv"
    `include "dtlb_rm_permission.sv"
    `include "dtlb_rm_plru.sv"
    `include "dtlb_rm_storage.sv"
    `include "dtlb_rm_core.sv"
`ifdef TCNT_USE_UVM12
    import seq_pkg::*;
    `include "dtlb_rm_commit.svh"
    `include "dtlb_rm_commit_source.svh"
`endif
endpackage
`endif
`endif
