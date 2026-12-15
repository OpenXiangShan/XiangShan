// 只读取当前存储快照。有效位、PLRU、各端口冲突计数每拍检查，失效条目内容无定义。
`define DTLB_RM_SLOT_CHECK(F,ACTIVE) \
    if (a.F !== e.F || ((ACTIVE) && $isunknown(a.F))) \
        mismatch($sformatf("way=%0d tag=%h stage=%b %s expected=%h actual=%h", \
                 w,e.tag,e.stage,`"F`",e.F,a.F));
`define DTLB_RM_SLOT_FIELD(F) `DTLB_RM_SLOT_CHECK(F,1'b1)

function automatic void check_storage(input ways_t actual_v, input entries_t slots,
                                      input plru_t plru, input counts_t counts);
    entry_t e,a;
    if (actual_v !== model.valid || $isunknown(actual_v))
        mismatch($sformatf("valid expected=%h actual=%h changed=%h",model.valid,actual_v,actual_v^model.valid));
    if (plru !== model.tree || $isunknown(plru))
        mismatch($sformatf("PLRU expected=%h actual=%h victim=%0d/%0d",
                 model.tree,plru,victim(model.tree),victim(plru)));
    for (int i = 0; i < PORTS; i++) begin
        if (counts[i] !== model.conflicts[i] || $isunknown(counts[i]))
            mismatch($sformatf("port=%0d multiHitCount expected=%0d actual=%0d",i,model.conflicts[i],counts[i]));
    end
    for (int w = 0; w < WAYS; w++) if (model.valid[w] && actual_v[w]) begin
        e = model.ram[w];
        a = slots[w];
        checked_entries++;
        if (e !== a || $isunknown(a)) begin
            `DTLB_RM_SLOT_FIELD(tag)
            `DTLB_RM_SLOT_CHECK(asid,e.stage != GUEST)
            `DTLB_RM_SLOT_FIELD(lvl)
            `DTLB_RM_SLOT_FIELD(ppn)
            `DTLB_RM_SLOT_FIELD(napot)
            `DTLB_RM_SLOT_CHECK(pbmt,e.stage != GUEST)
            `DTLB_RM_SLOT_CHECK(gpbmt,e.stage[1])
            `DTLB_RM_SLOT_CHECK(perm,e.stage != GUEST)
            `DTLB_RM_SLOT_FIELD(sectors)
            `DTLB_RM_SLOT_FIELD(pteidx)
            `DTLB_RM_SLOT_FIELD(low)
            `DTLB_RM_SLOT_CHECK(gp,e.stage[1])
            `DTLB_RM_SLOT_CHECK(vmid,e.stage != HOST)
            `DTLB_RM_SLOT_FIELD(stage)
            `DTLB_RM_SLOT_FIELD(hwpf)
        end
    end
endfunction
`undef DTLB_RM_SLOT_FIELD
`undef DTLB_RM_SLOT_CHECK
