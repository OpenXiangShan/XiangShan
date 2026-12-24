`ifndef MEMBLOCK_WAVE_LEARNING_MAIN_SEQUENCE__SV
`define MEMBLOCK_WAVE_LEARNING_MAIN_SEQUENCE__SV

// 抽象职责：仅供四指令真实DUT教学场景使用，预留UID/ROB和类别槽位；上一条
// 实际完成后才构造下一条地址、操作数及向量拆分。不修改公共建表或恢复策略。
class memblock_wave_learning_plan;
    // 仅本场景的构造/验收账本；initialize清零，construct和audit_completion置位。
    // 占位槽不具备执行payload，必须由专用admission gate阻止其进入生产分配器。
    static bit [3:0] built, audited;
    static time build_time[4], done_time[4];
    // 只读验收引用：正式retire会删除runtime表项；service在其存活时保存同一对象句柄，
    // 结束时检查已冻结的真实发射/WB/释放记录，不延长生产owner或资源生命周期。
    static memblock_vector_runtime runtime_history[4];
    // 独立端口采样计数，tc的mon_cb观察线程在真实valid&&ready时递增；
    // issue_epoch是全局身份序号，不能作为每UID发送次数。
    static int unsigned scalar_load_fires, scalar_sta_fires, scalar_std_fires;

    static function memblock_op_class_e kind(input int unsigned uid);
        case(uid)
            0: return MEMBLOCK_OP_CLASS_INT_LOAD;
            1: return MEMBLOCK_OP_CLASS_V_LOAD;
            2: return MEMBLOCK_OP_CLASS_STORE;
            3: return MEMBLOCK_OP_CLASS_V_STORE;
            default: `uvm_fatal("WAVE_LEARN", "instruction index outside four teaching stages")
        endcase
        return MEMBLOCK_OP_CLASS_UNKNOWN;
    endfunction

    // 抽象职责：只检查真实handler已记录的完成事实，不制造WB/commit/deq。
    static function void audit_completion(input int unsigned uid);
        common_data_transaction data;
        status_transaction st;
        data=common_data_transaction::get(); st=data.get_status(uid);
        if (!built[uid] || !st.terminal_done || !st.success || !st.writeback ||
            !st.rob_commit || !st.lsq_deq || st.active || st.fault || st.exception_vec!=0 ||
            st.exception_pending || st.replay_pending || st.redirect_pending ||
            st.replay_seq!=0 || st.dynamic_epoch!=0)
            `uvm_fatal("WAVE_LEARN",$sformatf("uid=%0d did not complete normally without recovery/replay",uid))
        if (uid inside {1,3}) begin
            memblock_vector_runtime rt;
            rt=runtime_history[uid];
            if(rt==null) `uvm_fatal("WAVE_LEARN","missing observed vector runtime history")
            if (rt.data_uop_num!=4 || !rt.resources_released())
                `uvm_fatal("WAVE_LEARN","vector macro did not release all four DATA ranges")
            foreach(rt.uop[i]) begin
                if(rt.uop[i].fire_count!=1 || rt.uop[i].replay_seq!=0 ||
                   !rt.uop[i].written_back || !rt.uop[i].success || rt.uop[i].fault)
                    `uvm_fatal("WAVE_LEARN",$sformatf("uid=%0d DATA=%0d replayed or failed",uid,i))
            end
        end else if ((uid==0 && scalar_load_fires!=1) ||
                     (uid==2 && (scalar_sta_fires!=1 || scalar_std_fires!=1)))
            `uvm_fatal("WAVE_LEARN","scalar instruction issued more than once")
        if (!audited[uid]) begin
            audited[uid]=1; done_time[uid]=$time;
            `uvm_info("WAVE_LEARN_DONE",$sformatf("uid=%0d WB=1 ROB_commit=1 LSQ_deq=1 success=1 replay=0",uid),UVM_LOW)
        end
    endfunction

    // 抽象职责：在阶段切换时构造真实指令，使用生产向量shape和uop生成器；
    // 仅写尚未admit的槽位，真实LSQ资源、发送与回收仍由原worker负责。
    static function void construct(input int unsigned uid);
        common_data_transaction data;
        main_control_transaction tr;
        memblock_dispatch_base_sequence validator;
        status_transaction st;
        data=common_data_transaction::get();
        if(uid>=4 || built[uid]) `uvm_fatal("WAVE_LEARN","duplicate or invalid construction")
        if(uid!=0) audit_completion(uid-1);
        tr=main_control_transaction::type_id::create($sformatf("learning_actual_uid_%0d",uid));
        tr.uid=uid; tr.op_class=kind(uid); tr.robIdx_value=MEMBLOCK_ROB_VALUE_W'(uid);
        // 四阶段使用同一DRAM页内不同cacheline，全部64B对齐，避免地址属性和违例分支。
        tr.src_0=seq_csr_common::get_main_vaddr_base()+64'h1000+64'(uid)*64'h100;
        tr.imm=0; tr.update_vaddr();
        if(uid inside {1,3}) begin
            tr.vec_table=memblock_vector_table::type_id::create($sformatf("learning_vector_%0d",uid));
            tr.vec_table.static_cfg.v_form=MEMBLOCK_VEC_FORM_NORMAL;
            tr.vec_table.static_cfg.v_mode=MEMBLOCK_VEC_MODE_UNIT_STRIDE;
            tr.vec_table.static_cfg.vsew=2; tr.vec_table.static_cfg.veew=2;
            tr.vec_table.static_cfg.vlmul=2; // m4，VLEN=128时每宏四个16B DATA-uop。
            tr.vec_table.static_cfg.vl=16; tr.vec_table.static_cfg.vm=1;
            tr.vec_table.static_cfg.src_mask='1;
            if(!memblock_vector_table::derive_shape(tr.vec_table.static_cfg,
                MEMBLOCK_VEC_FORM_NORMAL,MEMBLOCK_VEC_MODE_UNIT_STRIDE,tr.vec_table.layout))
                `uvm_fatal("WAVE_LEARN","invalid e32m4 teaching shape")
            memblock_vector_static_builder::build_uops(tr,seq_csr_common::get_vector_gen_cfg());
            // 定向数据让波形可读；不改变生产payload转换规则。
            foreach(tr.vec_table.uop[i])
                tr.vec_table.uop[i].src2=128'h13121110_0f0e0d0c_0b0a0908_07060504+128'(i);
        end else begin
            tr.numLsElem=1;
            tr.fuType=uid==0 ? MEMBLOCK_FUTYPE_LDU : MEMBLOCK_FUTYPE_STU;
            tr.fuOpType=uid==0 ? MEMBLOCK_LSUOP_LD : MEMBLOCK_LSUOP_SD;
            tr.lsq_flow=uid==0 ? MEMBLOCK_LSQ_FLOW_LOAD : MEMBLOCK_LSQ_FLOW_STORE;
            if(uid==2) begin
                tr.std_data_override_valid[0]=1;
                tr.std_data_override[0]=64'h1122334455667788;
            end
        end
        validator=memblock_dispatch_base_sequence::type_id::create("learning_static_validator");
        validator.validate_main_table_entry(tr,"four-stage teaching construction");
        data.set_main_transaction(uid,tr);
        if(uid inside {1,3}) st=data.init_vector_status_for_uid(uid);
        else st=data.init_status_for_uid(uid);
        built[uid]=1; build_time[uid]=$time;
        `uvm_info("WAVE_LEARN_BUILD",$sformatf("uid=%0d class=%0d rob=0/%0d addr=0x%0h DATA=%0d previous_completed=%0b",
            uid,tr.op_class,uid,tr.vaddr,(uid inside {1,3})?4:1,uid==0 ? 1'b1 : audited[uid-1]),UVM_LOW)
    endfunction

    static function void initialize();
        common_data_transaction data;
        main_control_transaction slot;
        status_transaction st;
        memblock_uid_t uid;
        data=common_data_transaction::get(); data.reset_all_tables(4);
        built=0; audited=0;
        scalar_load_fires=0; scalar_sta_fires=0; scalar_std_fires=0;
        for(int i=0;i<4;i++) begin
            uid=data.alloc_uid();
            slot=main_control_transaction::type_id::create($sformatf("reserved_learning_slot_%0d",uid));
            slot.op_class=kind(uid); slot.robIdx_value=MEMBLOCK_ROB_VALUE_W'(uid);
            // 提交器会在active判断前解码静态类别，因此预约槽也必须有合法操作种类。
            // 地址、源数据和vec_table仍未构造；专用admission gate确保预约槽不发往DUT。
            case(uid)
                0: begin
                    slot.fuType=MEMBLOCK_FUTYPE_LDU; slot.fuOpType=MEMBLOCK_LSUOP_LD;
                    slot.lsq_flow=MEMBLOCK_LSQ_FLOW_LOAD; slot.numLsElem=1;
                end
                2: begin
                    slot.fuType=MEMBLOCK_FUTYPE_STU; slot.fuOpType=MEMBLOCK_LSUOP_SD;
                    slot.lsq_flow=MEMBLOCK_LSQ_FLOW_STORE; slot.numLsElem=1;
                end
                default: begin
                    slot.fuType=uid==1 ? MEMBLOCK_FUTYPE_VLDU : MEMBLOCK_FUTYPE_VSTU;
                    slot.fuOpType=uid==1 ? 9'b01_00_00000 : 9'b10_00_00000;
                    slot.lsq_flow=uid==1 ? MEMBLOCK_LSQ_FLOW_LOAD : MEMBLOCK_LSQ_FLOW_STORE;
                end
            endcase
            data.set_main_transaction(uid,slot); st=data.init_status_for_uid(uid);
            build_time[i]=0; done_time[i]=0; runtime_history[i]=null;
        end
        construct(0);
        data.check_main_table_complete();
    endfunction
endclass

class memblock_wave_learning_main_sequence extends memblock_main_dispatch_auto_build_main_table_base_sequence;
    `uvm_object_utils(memblock_wave_learning_main_sequence)
    function new(string name="memblock_wave_learning_main_sequence"); super.new(name); endfunction
    virtual task service_monitor_once();
        foreach(data.vec_runtime_table[uid])
            memblock_wave_learning_plan::runtime_history[uid]=data.vec_runtime_table[uid];
        super.service_monitor_once();
    endtask
    virtual task build_main_table();
        ensure_dispatch_runtime_helpers();
        if(memblock_sync_pkg::uses_control_barrier_topology())
            `uvm_fatal("WAVE_LEARN","teaching case requires disabled CSR/SFence control topology")
        memblock_wave_learning_plan::initialize();
    endtask
endclass

// 抽象职责：沿用真实LSQ source-offer/D/R/Q协议，只限制新宏的构造和admission。
// 两个标量之后均是向量类别槽，原scalar bundle在该边界停止，不会预取未构造payload。
class memblock_wave_learning_lsqenq_sequence extends memblock_lsqenq_dispatch_base_sequence;
    `uvm_object_utils(memblock_wave_learning_lsqenq_sequence)
    function new(string name="memblock_wave_learning_lsqenq_sequence"); super.new(name); endfunction
    virtual task send_lsqenq_cycle(input int unsigned cycle_idx, output bit has_progress);
        memblock_uid_t uid;
        has_progress=0;
        wait_or_cancel_pending_sample();
        if(pending_sample_valid) complete_v2_pending_sample(has_progress);
        apply_pending_lsq_cancels();
        uid=data.get_next_new_admit_uid();
        if(uid<4 && !memblock_wave_learning_plan::built[uid]) begin
            if(uid==0 || !data.get_status(uid-1).terminal_done) begin
                send_idle_lsqenq_boundary(cycle_idx,"wait for previous teaching stage terminal",has_progress);
                return;
            end
            memblock_wave_learning_plan::construct(uid);
        end
        super.send_lsqenq_cycle(cycle_idx,has_progress);
    endtask
endclass
`endif
