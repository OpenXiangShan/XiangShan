`ifdef MEMBLOCK_RM_DCACHECTRL_EN
class rm_dcachectrl_device;
    // 由已退休的写维护独立寄存器期望。持续模式的 ESE 由软件显式清零。
    bit [63:0] expected_registers[dcachectrl_monitor_pkg::CTRL_REGISTER_COUNT];
    longint unsigned reset_epoch, last_d_sample;

    static function bit selects(rm_ls_program_item_t item);
        return item != null && item.translation_valid && item.pa_valid_mask[0] &&
            item.uncache_path && !item.uncache_nc_path && item.all_pma_mmio &&
            item.expected_exception == 0 &&
            item.pa_by_byte[0][63:7] == (64'h3802_2000 >> 7);
    endfunction

    // 仅专项允许持续使能 bank0。以退休历史约束注入前和注入中的掩码。
    local function bit supported_write(int unsigned idx, bit [63:0] value);
        if (idx==0 && value[0]) begin
            if (!dcachectrl_monitor_pkg::expect_pseudo_zero ||
                !(value inside {64'h17,64'h1f}) || expected_registers[1]!=4)
                return 0;
            for (int i=2; i<dcachectrl_monitor_pkg::CTRL_REGISTER_COUNT; i++)
                if (expected_registers[i]!=0) return 0;
        end
        return !(idx>=2 && expected_registers[0][0] && value!=0);
    endfunction

    // 抽象职责：用冻结 ROB 和已翻译 PA 检查设备 A；用独立状态检查设备 D。
    // 比较阶段只读，直到公共 RM 确认这条指令已成功消费。
    function bit check(rm_ls_program_item_t item, longint unsigned wb_sample,
                       longint unsigned issue_sample, output bit pending, output string detail);
        dcachectrl_monitor_pkg::device_transfer_t t;
        int unsigned idx;
        bit store;
        pending=0; detail="";
        if (reset_epoch != item.reset_epoch) begin
            reset_epoch=item.reset_epoch; last_d_sample=0;
            foreach (expected_registers[i]) expected_registers[i]=0;
        end
        if (dcachectrl_monitor_pkg::epoch != reset_epoch ||
            dcachectrl_monitor_pkg::watermark < wb_sample) begin
            pending=1; detail="等待设备 A/D 样本达到真实 WB";
            return 0;
        end
        idx=int'(item.pa_by_byte[0][6:3]);
        store=item.kind==RM_LS_KIND_STORE;
        if (!selects(item) || !(item.kind inside {RM_LS_KIND_LOAD, RM_LS_KIND_STORE}) ||
            item.hyperinst || item.size_bytes != 8 || item.pa_valid_mask != 16'h00ff ||
            item.pa_by_byte[0][2:0] != 0 || idx>=dcachectrl_monitor_pkg::CTRL_REGISTER_COUNT ||
            (store && (item.store_byte_mask != 16'h00ff ||
                       !supported_write(idx,item.store_data[63:0])))) begin
            detail="DCacheCtrl 需要自然对齐全宽 LD/SD，使能仅支持零掩码持续模式专项";
            return 0;
        end
        for (int i=0;i<8;i++) begin
            if (item.pa_by_byte[i] != item.pa_by_byte[0]+64'(i)) begin
                detail="设备访问的翻译字节不连续"; return 0;
            end
        end
        if (dcachectrl_monitor_pkg::completed.size()==0) begin
            detail="已写回的设备访存缺少实际内部 D"; return 0;
        end
        t=dcachectrl_monitor_pkg::completed[0];
        if (t.reset_epoch != item.reset_epoch || t.a_sample <= last_d_sample ||
            (issue_sample != 0 && t.a_sample < issue_sample) ||
            t.d_sample < t.a_sample || t.d_sample > wb_sample ||
            t.a.rob !== {item.rob.flag,item.rob.value[7:0]} ||
            t.a.address !== item.pa_by_byte[0][29:0] ||
            t.a.size !== 2'd3 || t.a.mask !== 8'hff ||
            (store ? !(t.a.opcode inside {4'd0,4'd1}) : t.a.opcode !== 4'd4) ||
            (store && t.a.data !== item.store_data[63:0]) ||
            t.d.opcode !== (store ? 4'd0 : 4'd1) ||
            t.d.denied !== 1'b0 || t.d.corrupt !== 1'b0 ||
            (!store && t.d.data !== expected_registers[idx])) begin
            detail=$sformatf("uid=%0d epoch=%0d expected ROB=%0d/%0d PA=%h write=%0b data=%h wb=%0d issue=%0d device A=%p D=%p sample=%0d/%0d",
                item.uid,item.dynamic_epoch,item.rob.flag,item.rob.value,item.pa_by_byte[0],
                store,store ? item.store_data[63:0] : expected_registers[idx],wb_sample,
                issue_sample,t.a,t.d,t.a_sample,t.d_sample);
            return 0;
        end
        item.dcachectrl_selected=1;
        item.dcachectrl_expected_data=expected_registers[idx];
        return 1;
    endfunction

    // 抽象职责：只在同一条真实 WB/ROB 已通过公共比较后移除证据并发布设备写入。
    function void retire(rm_ls_program_item_t item);
        dcachectrl_monitor_pkg::device_transfer_t t;
        t=dcachectrl_monitor_pkg::completed.pop_front();
        last_d_sample=t.d_sample;
        if (item.kind==RM_LS_KIND_STORE)
            expected_registers[item.pa_by_byte[0][6:3]]=item.store_data[63:0];
        `uvm_info("DCACHECTRL_COMPARE",
            $sformatf("uid=%0d epoch=%0d ROB=%0d/%0d source=%0d PA=%h A/D=%0d/%0d %s PASS",
                item.uid,item.dynamic_epoch,item.rob.flag,item.rob.value,t.a.source,
                t.a.address,t.a_sample,t.d_sample,item.kind==RM_LS_KIND_STORE ? "SD" : "LD"), UVM_LOW)
    endfunction

    function void final_check();
        if (dcachectrl_monitor_pkg::expect_pseudo_zero &&
            (dcachectrl_monitor_pkg::a_count!=8 || expected_registers[0]!=0 ||
             dcachectrl_monitor_pkg::active_component!=-1 ||
             dcachectrl_monitor_pkg::next_component!=2 ||
             dcachectrl_monitor_pkg::pseudo_out_sample[0]==0 ||
             dcachectrl_monitor_pkg::pseudo_out_sample[1]==0 ||
             dcachectrl_monitor_pkg::pseudo_out_valid!==2'b00))
            `uvm_error("DCACHECTRL_PSEUDO","设备操作数、CTRL 清零或两路伪错误排空检查失败")
        if (dcachectrl_monitor_pkg::pending_valid ||
            dcachectrl_monitor_pkg::completed.size()!=0 ||
            dcachectrl_monitor_pkg::a_count != dcachectrl_monitor_pkg::d_count)
            `uvm_error("DCACHECTRL_DRAIN",
                $sformatf("未结清设备 A/D：A=%0d D=%0d pending=%0d completed=%0d",
                    dcachectrl_monitor_pkg::a_count,dcachectrl_monitor_pkg::d_count,
                    dcachectrl_monitor_pkg::pending_valid,dcachectrl_monitor_pkg::completed.size()))
    endfunction
endclass
`endif
