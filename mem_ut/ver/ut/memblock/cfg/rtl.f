
$MEMBLOCK_XS_HOME/mem_ut/ver/common/tcnt_base/src/tcnt_macro_for_rtl.sv
-F $MEMBLOCK_XS_HOME/mem_ut/ver/common/tcnt_assertion/sva_lib.f
-F $MEMBLOCK_RTL_HOME/build/rtl/filelist.f

// V2生成的array_*_ext.v不在主filelist中，按同一worktree解析真实SRAM模型。
-y $MEMBLOCK_RTL_HOME/build/rtl
