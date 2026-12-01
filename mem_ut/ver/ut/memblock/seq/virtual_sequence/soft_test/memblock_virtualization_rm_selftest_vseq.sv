`ifndef MEMBLOCK_VIRTUALIZATION_RM_SELFTEST_VSEQ__SV
`define MEMBLOCK_VIRTUALIZATION_RM_SELFTEST_VSEQ__SV

// 中文注释：纯软件专项，调用正式RM构造/比较及只读接口；不发射DUT激励。
// 因RM类型晚于seq_pkg定义，本类由tc_pkg在导入env package后注册。
class memblock_virtualization_rm_expected_report extends uvm_report_catcher;
    string expected_id;
    int unsigned caught;
    function new(string id_v); super.new("virtualization_rm_expected"); expected_id=id_v; caught=0; endfunction
    virtual function action_e catch();
        if(get_id()==expected_id && get_severity()==UVM_ERROR) begin caught++;return CAUGHT;end
        return THROW;
    endfunction
endclass

class memblock_virtualization_rm_selftest_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_virtualization_rm_selftest_vseq)
    memblock_env test_env;
    common_data_transaction data;
    memblock_rm_readonly_api ro;
    int unsigned checks;
    function new(string name="memblock_virtualization_rm_selftest_vseq"); super.new(name); checks=0; endfunction
    function void expect_true(bit condition,string text);
        checks++;
        if(!condition) `uvm_fatal("VIRTUALIZATION_RM_SELFTEST",text)
    endfunction
    function void passed(string scenario);
        `uvm_info("VIRTUALIZATION_RM_SELFTEST",{"scenario=",scenario," PASS"},UVM_LOW)
    endfunction

    // 抽象职责：软件专项显式发布人工CSR，使用与monitor相同的公共入口，不给生产查询加fallback。
    function void publish_test_csr(mmu_csr_runtime_state csr);
        memblock_sync_pkg::dispatch_raw_csr_t raw;
        int unsigned seq;
        raw=memblock_sync_pkg::make_empty_raw_csr();raw.valid=1;
        raw.satp_mode=csr.satp_mode;
        raw.satp_asid=csr.satp_asid;
        raw.satp_ppn=csr.satp_ppn;
        raw.vsatp_mode=csr.vsatp_mode;
        raw.vsatp_asid=csr.vsatp_asid;
        raw.vsatp_ppn=csr.vsatp_ppn;
        raw.hgatp_mode=csr.hgatp_mode;
        raw.hgatp_vmid=csr.hgatp_vmid;
        raw.hgatp_ppn=csr.hgatp_ppn;
        raw.priv_virt=csr.priv_virt;
        raw.priv_spvp=csr.priv_spvp;
        raw.pmm_mseccfg=csr.pmm_mseccfg;
        raw.pmm_menvcfg=csr.pmm_menvcfg;
        raw.pmm_henvcfg=csr.pmm_henvcfg;
        raw.pmm_hstatus=csr.pmm_hstatus;
        raw.pmm_senvcfg=csr.pmm_senvcfg;
        raw.priv_imode=csr.priv_imode;
        raw.priv_dmode=csr.priv_dmode;
        raw.priv_mxr=csr.priv_mxr;
        raw.priv_sum=csr.priv_sum;
        raw.priv_vmxr=csr.priv_vmxr;
        raw.priv_vsum=csr.priv_vsum;
        raw.m_pbmt_en=csr.m_pbmt_en;
        raw.h_pbmt_en=csr.h_pbmt_en;
        raw.hd_misalign_ld_enable=csr.hd_misalign_ld_enable;
        raw.hd_misalign_st_enable=csr.hd_misalign_st_enable;
        raw.priv_debug=csr.priv_debug;
        memblock_sync_pkg::publish_runtime_csr_snapshot(raw,1);
        void'(memblock_sync_pkg::get_latest_runtime_csr_snapshot(raw,seq));
        data.apply_raw_csr_runtime(raw,seq);
    endfunction

    // 抽象职责：用可区分的控制值检查五来源、优先级及禁止掩码分支。
    function void check_pmm_selection();
        expect_true(rm_ls_select_pmm(0,0,0,0,3,3,1,1,2,3,0,0,0)==2,"M PMM must precede MXR");passed("pmm_mseccfg_priority");
        expect_true(rm_ls_select_pmm(0,0,0,0,1,1,0,0,0,2,0,0,0)==2,"Host S menvcfg");passed("pmm_menvcfg");
        expect_true(rm_ls_select_pmm(0,1,1,1,3,0,0,0,0,0,3,2,0)==3,"Guest S must precede U execution HUPMM");passed("pmm_henvcfg_priority");
        expect_true(rm_ls_select_pmm(0,1,1,0,3,0,0,0,0,0,0,2,3)==2,"U HLV HUPMM");passed("pmm_hupmm");
        expect_true(rm_ls_select_pmm(0,0,1,0,0,0,0,0,0,0,0,0,3)==3,"VU senvcfg");passed("pmm_senvcfg");
        expect_true(rm_ls_select_pmm(0,0,0,0,1,1,1,0,0,3,3,3,3)==0,"Host MXR suppresses PMM");
        expect_true(rm_ls_select_pmm(0,1,1,1,1,1,0,1,0,3,3,3,3)==0,"Guest vMXR suppresses PMM");
        expect_true(rm_ls_select_pmm(0,1,1,1,1,1,1,0,0,3,3,3,3)==0,"Guest mMXR suppresses PMM");passed("pmm_mxr_disable");
        expect_true(rm_ls_select_pmm(1,1,1,1,3,3,0,0,3,3,3,3,3)==0,"HLVX always suppresses PMM");passed("pmm_hlvx_disable");
    endfunction

    // 抽象职责：检查数学地址处理、首末边界和独立故障上报，不复制生产计算算法。
    function void address_case(string scenario,bit [63:0] raw,bit [1:0] pmm,mode,stage,
        bit guest,bit checkfull,bit [3:0] satp,vsatp,hgatp,int unsigned size,
        bit [63:0] expected_effective,expected_report,bit [1:0] af,pf,gpf);
        bit [63:0] effective,report_va;
        bit [1:0] actual_af,actual_pf,actual_gpf;
        expect_true(rm_ls_compute_address_precheck(raw,pmm,mode,stage,guest,1,checkfull,
            satp,vsatp,hgatp,size,effective,report_va,actual_af,actual_pf,actual_gpf),{scenario," rejected legal PMM"});
        expect_true(effective==expected_effective && report_va==expected_report &&
            actual_af==af && actual_pf==pf && actual_gpf==gpf,
            $sformatf("%s actual effective=%h report=%h af/pf/gpf=%b/%b/%b",scenario,effective,report_va,actual_af,actual_pf,actual_gpf));
        passed(scenario);
    endfunction
    function void check_address_math();
        bit [63:0] effective,report_va;
        bit [1:0] af,pf,gpf;
        address_case("pmm57_sign_positive",64'hfe00000080001000,2,1,0,0,1,8,0,0,8,64'h80001000,64'h80001000,0,0,0);
        address_case("pmm57_sign_negative",64'h0100000000000000,2,1,0,0,1,9,0,0,1,64'hff00000000000000,64'hff00000000000000,0,3,0);
        address_case("pmm48_sign_negative",64'h1234ffff80001000,3,1,0,0,1,9,0,0,8,64'hffffffff80001000,64'hffffffff80001000,0,0,0);
        address_case("pmm57_zero_bare",64'hfe00000080001000,2,3,0,0,1,0,0,0,8,64'h80001000,64'h80001000,0,0,0);
        address_case("pmm48_zero_onlys2",64'hffff800080001000,3,1,2,1,1,0,0,9,8,64'h0000800080001000,64'h0000800080001000,0,0,0);
        address_case("pmm00_preaf",64'h0001000080001000,0,3,0,0,1,0,0,0,8,64'h0001000080001000,64'h0001000080001000,3,0,0);
        address_case("sv39_last_invalid",64'h0000003ffffffffc,0,1,0,0,1,8,0,0,8,64'h0000003ffffffffc,64'h0000004000000000,0,2,0);
        address_case("sv39_first_invalid",64'hffffffbffffffffc,0,1,0,0,1,8,0,0,8,64'hffffffbffffffffc,64'hffffffbffffffffc,0,1,0);
        address_case("sv48_last_invalid",64'h00007ffffffffffc,0,1,0,0,1,9,0,0,8,64'h00007ffffffffffc,64'h0000800000000000,0,2,0);
        address_case("sv39x4_last_invalid",64'h000001fffffffffc,0,1,2,1,1,0,0,8,8,64'h000001fffffffffc,64'h0000020000000000,0,0,2);
        address_case("sv48x4_last_invalid",64'h0003fffffffffffc,0,1,2,1,1,0,0,9,8,64'h0003fffffffffffc,64'h0004000000000000,0,0,2);
        address_case("physical_last_invalid",64'h0000fffffffffffc,0,3,0,0,1,0,0,0,8,64'h0000fffffffffffc,64'h0001000000000000,2,0,0);
        address_case("later_checkfullva_off",64'h0004000000000000,0,1,2,1,0,0,0,9,8,64'h0004000000000000,64'h0004000000000000,0,0,0);
        address_case("overflow_wrap",64'hfffffffffffffffc,0,3,0,0,1,0,0,0,8,64'hfffffffffffffffc,64'hfffffffffffffffc,1,0,0);
        expect_true(!rm_ls_compute_address_precheck(0,1,1,0,0,1,1,8,0,0,8,effective,report_va,af,pf,gpf),"PMM01 accepted");passed("pmm01_reject");
    endfunction

    // 抽象职责：使用同一PTE改变访问身份及MXR，检查两阶段读取/执行权限彼此独立。
    function void check_permissions();
        memblock_rm_readonly_api::tlb_entry_view_t entry;
        memblock_rm_readonly_api::tlb_request_context_view_t context_v;
        entry='0;context_v='0;
        entry.valid=1;entry.s1_stage_active=1;entry.s2_stage_active=1;
        entry.s1_pte_v=1;entry.s1_pte_r=1;entry.s1_pte_a=1;entry.s1_pte_d=1;
        entry.s2_pte_r=1;entry.s2_pte_a=1;entry.s2_pte_d=1;
        context_v.s2xlate=3;context_v.is_hypervisor_inst=1;context_v.priv_dmode=3;
        context_v.priv_spvp=0;
        expect_true(test_env.rm.observer_stage_permission_fault(entry,context_v,0,1),"SPVP U read supervisor page allowed");
        context_v.priv_spvp=1;
        expect_true(!test_env.rm.observer_stage_permission_fault(entry,context_v,0,1),"SPVP S rejected supervisor page");
        entry.s1_pte_u=1;
        expect_true(test_env.rm.observer_stage_permission_fault(entry,context_v,0,1),"SPVP S ignored VS SUM");
        context_v.priv_vsum=1;
        expect_true(!test_env.rm.observer_stage_permission_fault(entry,context_v,0,1),"VS SUM did not allow user page");passed("spvp_sum_identity");
        entry.s1_pte_u=0;entry.s1_pte_r=0;entry.s1_pte_x=1;
        context_v.priv_vmxr=1;
        expect_true(!test_env.rm.observer_stage_permission_fault(entry,context_v,0,1),"VS MXR did not permit X-only");
        context_v.priv_vmxr=0;context_v.priv_mxr=1;
        expect_true(!test_env.rm.observer_stage_permission_fault(entry,context_v,0,1),"M MXR did not permit VS X-only");
        entry.s2_pte_r=0;entry.s2_pte_x=1;context_v.priv_mxr=0;context_v.priv_vmxr=1;
        expect_true(test_env.rm.observer_stage_permission_fault(entry,context_v,0,0),"VS MXR leaked into G stage");
        context_v.priv_mxr=1;
        expect_true(!test_env.rm.observer_stage_permission_fault(entry,context_v,0,0),"M MXR missing G stage");passed("vs_g_mxr_independent");
        entry.s1_pte_r=1;entry.s1_pte_x=0;entry.s2_pte_r=1;entry.s2_pte_x=0;
        expect_true(test_env.rm.observer_stage_permission_fault(entry,context_v,0,1,1),"HLVX S1 accepted R-only");
        expect_true(test_env.rm.observer_stage_permission_fault(entry,context_v,0,0,1),"HLVX G accepted R-only");
        entry.s1_pte_x=1;entry.s2_pte_x=1;
        expect_true(!test_env.rm.observer_stage_permission_fault(entry,context_v,0,1,1) &&
            !test_env.rm.observer_stage_permission_fault(entry,context_v,0,0,1),"HLVX X page rejected");passed("hlvx_two_stage_x");
    endfunction

    // 抽象职责：通过生产构造入口消费人工的真实形状issue记录；检查13op与Bare合法tag。
    function void build_case(bit [8:0] op,bit store_access,bit [63:0] raw,
        bit [1:0] pmm,output rm_ls_program_item_t item,
        input bit [3:0] satp=0,vsatp=0,hgatp=0,input bit guest=0,input bit [1:0] mode=3);
        mmu_csr_runtime_state csr;
        memblock_uid_tlb_record record_v;
        memblock_rm_readonly_api::main_transaction_view_t main_v;
        memblock_rm_readonly_api::status_view_t status_v;
        memblock_rm_readonly_api::tlb_request_context_view_t context_v;
        csr=new("rm_selftest_csr");csr.satp_mode=satp;csr.vsatp_mode=vsatp;csr.hgatp_mode=hgatp;
        csr.priv_virt=guest;csr.priv_dmode=mode;csr.priv_imode=1;csr.priv_spvp=1;
        csr.pmm_mseccfg=pmm;csr.pmm_henvcfg=pmm;csr.pmm_senvcfg=pmm;
        data.main_table_by_uid[0]=new("rm_selftest_main");
        data.main_table_by_uid[0].uid=0;data.main_table_by_uid[0].fuType=store_access?MEMBLOCK_FUTYPE_STU:MEMBLOCK_FUTYPE_LDU;
        data.main_table_by_uid[0].fuOpType=op;data.main_table_by_uid[0].src_0=raw;data.main_table_by_uid[0].vaddr=raw;
        data.main_table_by_uid[0].op_class=store_access?MEMBLOCK_OP_CLASS_STORE:MEMBLOCK_OP_CLASS_INT_LOAD;
        data.status_by_uid[0]=new("rm_selftest_status");data.status_by_uid[0].reset(0);
        data.status_by_uid[0].dynamic_epoch=7;data.status_by_uid[0].robIdx_value=23;
        data.main_table_by_uid[0].robIdx_value=23;
        record_v=new("rm_selftest_record");
        record_v.init_context(0,raw[63:12],(guest || memblock_op_behavior_util::is_guest_memory(data.main_table_by_uid[0].fuType,op)) ?
            (vsatp!=0 ? (hgatp!=0 ? 3 : 1) : 2) : 0,
            memblock_op_behavior_util::is_guest_memory(data.main_table_by_uid[0].fuType,op),csr,10);
        data.uid_tlb_record_by_uid[0]=record_v;
        publish_test_csr(csr);
        main_v='0;status_v='0;
        expect_true(ro.read_main_transaction_for_rm(0,main_v) && ro.read_status_for_rm(0,status_v),"main/status views unavailable");
        main_v.atomic_std_valid_mask=1;main_v.atomic_std_data_flat[63:0]=64'haabbccdd;
        expect_true(ro.read_shared_mmu_context_for_rm(memblock_op_behavior_util::is_guest_memory(main_v.fu_type,main_v.fu_op_type),context_v) &&
            test_env.rm.observer_capture_reference_candidate(main_v,status_v,context_v,0,item),
            $sformatf("production build failed op=%h error=%s",op,test_env.rm.ls_model.last_error_text));
    endfunction
    function void check_production_opcodes();
        bit [8:0] ops[13]='{MEMBLOCK_LSUOP_HLVB,MEMBLOCK_LSUOP_HLVH,MEMBLOCK_LSUOP_HLVW,MEMBLOCK_LSUOP_HLVD,
            MEMBLOCK_LSUOP_HLVBU,MEMBLOCK_LSUOP_HLVHU,MEMBLOCK_LSUOP_HLVWU,MEMBLOCK_LSUOP_HLVXHU,
            MEMBLOCK_LSUOP_HLVXWU,MEMBLOCK_LSUOP_HSVB,MEMBLOCK_LSUOP_HSVH,MEMBLOCK_LSUOP_HSVW,MEMBLOCK_LSUOP_HSVD};
        int unsigned widths[13]='{1,2,4,8,1,2,4,2,4,1,2,4,8};
        rm_ls_program_item_t item;
        foreach(ops[i]) begin
            build_case(ops[i],i>=9,64'h80001000,0,item);
            expect_true(item.hyperinst && item.kind==(i>=9?RM_LS_KIND_STORE:RM_LS_KIND_LOAD) && item.size_bytes==widths[i] &&
                !item.fp_wen && item.hlvx==(i inside {7,8}) && item.is_signed==(i<4),$sformatf("13op semantic mismatch index=%0d",i));
            if(i>=9) expect_true(item.store_data==64'haabbccdd && item.store_data!=item.computed_vaddr,"HSV address replaced STD");
            passed($sformatf("production_op_%0d",i));
        end
        expect_true(!memblock_op_behavior_util::is_guest_memory(MEMBLOCK_FUTYPE_MOU,MEMBLOCK_LSUOP_AMOXOR_D),"AMOXOR classified Guest");passed("amoxor_isolation");
        build_case(MEMBLOCK_LSUOP_LD,0,64'habcd000080001000,3,item);
        expect_true(item.expected_exception==0 && item.pa_by_byte[0]==64'h80001000 && item.computed_vaddr==64'habcd000080001000,"Bare tagged data geometry");passed("production_bare_tag");
        build_case(MEMBLOCK_LSUOP_LD,0,64'h0001000080001000,0,item);
        expect_true(item.expected_exception[5] && item.pa_valid_mask==0,"preAF required nonexistent PTE");passed("production_preaf_without_pte");
        build_case(MEMBLOCK_LSUOP_LD,0,64'h0000004000001000,0,item,8,0,0,0,1);
        expect_true(item.expected_exception[13] && item.expected_vaddr==64'h0000004000001000 && item.pa_valid_mask==0,"production prePF expected independent address");passed("production_prepf_without_pte");
        build_case(MEMBLOCK_LSUOP_HLVH,0,64'h0004000000001000,0,item,0,0,9);
        expect_true(item.expected_exception[21] && item.expected_gpaddr_valid && item.expected_gpaddr==64'h0004000000001000 && !item.expected_vs_nonleaf,"production preGPF address and VS marker");passed("production_pregpf_without_pte");
        expect_true(memblock_rm_format_load_data(64'h80,MEMBLOCK_LSUOP_HLVB,0,1,1)==64'hffffffffffffff80 &&
            memblock_rm_format_load_data(64'h80,MEMBLOCK_LSUOP_HLVBU,0,0,1)==64'h80 &&
            memblock_rm_format_load_data(64'h8000,MEMBLOCK_LSUOP_HLVXHU,0,0,2)==64'h8000,"Guest signed/unsigned formatter");passed("guest_load_extension");
    endfunction

    // 抽象职责：在真实PMP模型冻结不同权限代次，再由生产HLVX构造合入读/执行AF。
    function void check_hlvx_pmp();
        memblock_pma_pmp_model model;
        rm_ls_program_item_t item;
        model=memblock_pma_pmp_model::get();
        model.reset_and_init_v2_profile();
        model.apply_csr_write(12'h3b0,64'h00003fffffffffff,1);
        model.apply_csr_write(12'h3a0,64'h09,2);
        expect_true(model.capture_uid_context(0,7,1,0,0,0,0,0,10),"read-only PMP context");
        build_case(MEMBLOCK_LSUOP_HLVXHU,0,64'h80001000,0,item);
        expect_true(item.expected_exception[5],"HLVX PMP X denied did not cause Load AF");passed("hlvx_pmp_x_failure");
        model.reset_and_init_v2_profile();
        model.apply_csr_write(12'h3b0,64'h00003fffffffffff,1);
        model.apply_csr_write(12'h3a0,64'h0c,2);
        expect_true(model.capture_uid_context(0,7,1,0,0,0,0,0,10),"execute-only PMP context");
        build_case(MEMBLOCK_LSUOP_HLVXHU,0,64'h80001000,0,item);
        expect_true(item.expected_exception[5],"HLVX PMP R denied did not cause Load AF");passed("hlvx_pmp_r_failure");
        model.reset_and_init_v2_profile();
        model.apply_csr_write(12'h3b0,64'h00003fffffffffff,1);
        model.apply_csr_write(12'h3a0,64'h0f,2);
        expect_true(model.capture_uid_context(0,7,1,0,0,0,0,0,10),"PMP restore context");
    endfunction

    // 抽象职责：直接核对独立S1输入生成的叶/fake/非叶GPA及onlyS2跨页几何。
    function void check_guest_gpa();
        rm_ls_program_item_t item;
        memblock_rm_readonly_api::tlb_entry_view_t entry;
        memblock_rm_readonly_api::tlb_request_context_view_t context_v;
        item=new(0);item.effective_fullva=64'h12345678;entry='0;context_v='0;
        context_v.s2xlate=3;context_v.vsatp_mode=8;
        entry.valid=1;entry.s1_stage_active=1;entry.s1_pte_v=1;entry.s1_pte_r=1;
        entry.s1_entry_ppn_raw=41'h2468;entry.s1_ppn_low[5]=3'h3;
        test_env.rm.observer_compute_guest_fault_address(item,context_v,entry,64'h12345678);
        expect_true(item.expected_gpaddr_valid && !item.expected_vs_nonleaf && item.expected_gpaddr==64'h12343678,"leaf GPA sector/offset");passed("guest_gpa_leaf");
        entry.s1_pte_r=0;entry.s1_level=2;
        test_env.rm.observer_compute_guest_fault_address(item,context_v,entry,64'h12345678);
        expect_true(item.expected_vs_nonleaf && item.expected_gpaddr==64'h12343488,"nonleaf PTE GPA index");passed("guest_gpa_nonleaf");
        entry.s1_pte_v=0;entry.s1_level=2;
        test_env.rm.observer_compute_guest_fault_address(item,context_v,entry,64'h12345678);
        expect_true(item.expected_vs_nonleaf && item.expected_gpaddr_valid && item.expected_gpaddr[11:0]==0,"fake root PTE GPA");passed("guest_gpa_fake");
        context_v.s2xlate=2;item.effective_fullva=64'hfff;
        test_env.rm.observer_compute_guest_fault_address(item,context_v,entry,64'h1000);
        expect_true(item.expected_gpaddr==64'h1000 && !item.expected_vs_nonleaf,"onlyS2 cross-page GPA");passed("guest_gpa_onlys2_cross");
    endfunction

    // 抽象职责：用既有core程序序门槛检查同PA共享数据，异常Store与未提交访问无写效果。
    function void check_memory_effects();
        rm_ls_model_t model;
        rm_ls_program_item_t store_item,load_item,fault_item;
        rm_ls_load_actual_t actual;
        byte unsigned value_v;
        model=new();expect_true(model.configure(3),"core configure");
        store_item=new(0);store_item.valid=1;store_item.kind=RM_LS_KIND_STORE;store_item.op=MEMBLOCK_LSUOP_HSVD;
        store_item.rob.value=1;store_item.main_vaddr=64'h1234;store_item.computed_vaddr=64'h1234;
        store_item.size_bytes=8;store_item.store_data=64'haabbccdd11223344;store_item.store_byte_mask=8'hff;
        store_item.translation_valid=1;store_item.pa_valid_mask=8'hff;
        for(int i=0;i<8;i++)store_item.pa_by_byte[i]=64'h80001000+i;
        expect_true(model.add_item(store_item) && model.consume_if_rob_commit(0,store_item.rob),"uncommitted HSV gate");
        expect_true(!model.read_expected_memory_byte(64'h80001000,value_v) && model.current_uid==0,"replay/uncommitted HSV wrote data");passed("hsv_no_effect_before_commit");
        expect_true(model.commit(store_item.rob),"HSV committed effect");
        load_item=new(1);load_item.valid=1;load_item.kind=RM_LS_KIND_LOAD;load_item.op=MEMBLOCK_LSUOP_LD;
        load_item.rob.value=2;load_item.main_vaddr=64'h8765;load_item.computed_vaddr=64'h8765;
        load_item.size_bytes=8;load_item.translation_valid=1;load_item.pa_valid_mask=8'hff;
        for(int i=0;i<8;i++)load_item.pa_by_byte[i]=64'h80001000+i;
        actual=new();actual.valid=1;actual.uid=1;actual.rob=load_item.rob;actual.data_valid=1;actual.data=64'haabbccdd11223344;
        expect_true(model.add_item(load_item) && model.push_load_actual(actual) && model.commit(load_item.rob),"ordinary Load did not share HSV HPA overlay");passed("hsv_shared_hpa_overlay");
        fault_item=new(2);fault_item.valid=1;fault_item.kind=RM_LS_KIND_STORE;fault_item.op=MEMBLOCK_LSUOP_HSVD;
        fault_item.rob.value=3;fault_item.main_vaddr=8;fault_item.computed_vaddr=8;fault_item.size_bytes=8;
        fault_item.expected_exception[23]=1;fault_item.store_data=0;fault_item.translation_valid=1;fault_item.pa_valid_mask=8'hff;
        for(int i=0;i<8;i++)fault_item.pa_by_byte[i]=64'h80001000+i;
        expect_true(model.add_item(fault_item) && model.commit(fault_item.rob,24'h800000),"fault HSV compare");
        expect_true(model.read_expected_memory_byte(64'h80001000,value_v) && value_v==8'h44 && model.consumed_commit_count==3,"fault HSV changed shared data");passed("hsv_fault_no_effect");
    endfunction

    // 抽象职责：公共查询不读取UID历史页，失效后不回落已完成运输载荷。
    function void check_shared_query();
        mmu_csr_runtime_state csr;
        memblock_tlb_entry entry_v;
        memblock_tlb_lookup_key_t key;
        memblock_rm_readonly_api::tlb_request_context_view_t context_v,page_context;
        memblock_rm_readonly_api::tlb_entry_view_t entry_view;
        int unsigned count_before;
        csr=new("shared_query_test");csr.priv_dmode=1;csr.satp_mode=8;
        key=csr.make_lookup_key(52'h80001,0);
        entry_v=new("shared_query_page");entry_v.lookup_key=key;entry_v.s2xlate=0;
        entry_v.s1_stage_active=1;entry_v.s1_translation_mode_at_build=8;
        entry_v.s1_tag=52'h80001;entry_v.s1_entry_ppn_raw=41'h1234;
        entry_v.s1_pte_v=1;entry_v.s1_pte_r=1;entry_v.s1_pte_a=1;
        entry_v.s1_addr_low=1;entry_v.s1_valididx[1]=1;entry_v.s1_pteidx[1]=1;
        entry_v.entry_generation=data.allocate_tlb_entry_generation();
        entry_v.payload_phase=memblock_tlb_entry::MEMBLOCK_TLB_PAYLOAD_FINALIZED;
        data.publish_live_tlb_entry(key,entry_v,csr);publish_test_csr(csr);
        expect_true(ro.read_shared_mmu_context_for_rm(0,context_v) &&
            ro.resolve_shared_tlb_entry_for_rm(52'h80001,context_v,entry_view,page_context) &&
            entry_view.entry_generation==entry_v.entry_generation,"public page unavailable");
        passed("shared_query_current_page");
        count_before=data.tlb_entry_by_key.num();
        expect_true(!ro.resolve_shared_tlb_entry_for_rm(52'h90007,context_v,entry_view,page_context) &&
            data.tlb_entry_by_key.num()==count_before,"readonly missing query created a page");
        passed("shared_query_miss_no_create");
        data.delete_live_tlb_entry_by_anchor_key(key,"shared readonly fence probe");
        expect_true(!ro.resolve_shared_tlb_entry_for_rm(52'h80001,context_v,entry_view,page_context),
            "public query used UID/completed history after invalidation");
        passed("shared_query_fence_no_history_fallback");
    endfunction

    // 抽象职责：区分范围内可证明的相同/不同PA与参考不足，不把key变化直接当DUT错。
    function void check_pmm_reference();
        bit [63:0] implementation_pa,architectural_pa;
        rm_pmm_reference_result_e result_v;
        result_v=rm_ls_check_pmm_stage2_reference(52'h200,52'h200,52'h200,0,0,38'h1234,12'h678,implementation_pa,architectural_pa);
        expect_true(result_v==RM_PMM_REFERENCE_MATCH && implementation_pa==64'h1234678 && architectural_pa==64'h1234678,"equal VPN reference PA");passed("pmm_reference_match");
        result_v=rm_ls_check_pmm_stage2_reference(52'h200,52'h201,52'h200,1,0,38'h1200,0,implementation_pa,architectural_pa);
        expect_true(result_v==RM_PMM_REFERENCE_MISMATCH && implementation_pa==64'h1200000 && architectural_pa==64'h1201000,"covered superpage failed independent VPN offset");passed("pmm_reference_covered_mismatch");
        result_v=rm_ls_check_pmm_stage2_reference(52'h200,52'h201,52'h200,0,0,38'h1234,0,implementation_pa,architectural_pa);
        expect_true(result_v==RM_PMM_REFERENCE_MISSING,"4K key difference must require independent evidence");passed("pmm_reference_missing_4k");
        result_v=rm_ls_check_pmm_stage2_reference(52'h1000000200,52'h200,52'h1000000200,3,0,38'h1234,0,implementation_pa,architectural_pa);
        expect_true(result_v==RM_PMM_REFERENCE_MISSING,"Sv48x4 bit48 masked edge falsely covered by level3");passed("pmm_reference_missing_high_tag");
    endfunction

    // 抽象职责：验证raw tag保留在原VA中，实际分段request/data/response使用低50位同形地址。
    function void check_tagged_first_split();
        memblock_rob_key_t key;
        memblock_rob_map_key_t map_key;
        memblock_uid_t saved_owner;
        bit owner_present,pending,saved_active;
        longint unsigned saved_sample,saved_reset,reset_v;
        bit [63:0] raw_va,request_va;
        memblock_first_split_access_context_t context_v;
        key=data.status_by_uid[0].get_rob_key();map_key=rob_order_util::rob_to_map_key(key);
        owner_present=data.uid_by_active_rob.exists(map_key);
        if(owner_present)saved_owner=data.uid_by_active_rob[map_key];
        saved_active=data.status_by_uid[0].active;data.status_by_uid[0].active=1;
        data.uid_by_active_rob[map_key]=0;
        saved_sample=data.split_observed_sample_seq;saved_reset=data.split_observed_reset_epoch;
        reset_v=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        data.main_table_by_uid[0].fuType=MEMBLOCK_FUTYPE_LDU;data.main_table_by_uid[0].fuOpType=MEMBLOCK_LSUOP_HLVH;
        for(int high_bit=0;high_bit<2;high_bit++) begin
            raw_va=high_bit ? 64'habce000080001fff : 64'habcc000080001fff;
            request_va={{14{raw_va[49]}},raw_va[49:0]};
            data.main_table_by_uid[0].vaddr=raw_va;
            data.status_by_uid[0].first_split_access='{default:'0};
            data.observe_first_split_request_sample(1,key,request_va,10,reset_v);
            data.observe_first_split_data_sample(1,key,request_va,1,20,reset_v);
            data.observe_first_split_response_sample(1,key,request_va,0,0,0,30,reset_v);
            data.split_observed_sample_seq=40;data.split_observed_reset_epoch=reset_v;
            expect_true(ro.try_read_first_split_access_context_for_rm(0,data.status_by_uid[0].dynamic_epoch,
                key,raw_va,40,context_v,pending) && !pending && context_v.original_vaddr==raw_va &&
                context_v.request_vaddr==request_va && context_v.data_sample_seq==20,
                "tagged raw VA lost low50 first-segment provenance");
            passed(high_bit ? "tagged_firstsplit_bit49_one" : "tagged_firstsplit_bit49_zero");
        end
        data.status_by_uid[0].first_split_access='{default:'0};
        data.split_observed_sample_seq=saved_sample;data.split_observed_reset_epoch=saved_reset;
        if(owner_present)data.uid_by_active_rob[map_key]=saved_owner;else data.uid_by_active_rob.delete(map_key);
        data.status_by_uid[0].active=saved_active;
    endfunction

    // 抽象职责：用公共masked映射计算独立语义，保留权限、PBMT和PMP负例。
    function void check_masked_public_reference();
        mmu_csr_runtime_state csr;
        memblock_uid_tlb_record record_v;
        memblock_tlb_entry canonical;
        memblock_tlb_lookup_key_t key;
        rm_ls_program_item_t semantic_item;
        memblock_pma_pmp_model pmp;
        memblock_rm_readonly_api::tlb_request_context_view_t context_v,page_context;
        memblock_rm_readonly_api::tlb_entry_view_t entry_view;
        csr=new("masked_history_csr");csr.priv_dmode=1;csr.priv_virt=1;
        csr.vsatp_mode=0;csr.hgatp_mode=9;csr.hgatp_vmid=3;csr.pmm_senvcfg=3;
        key=csr.make_lookup_key(52'h200,2);
        canonical=new("masked_history_canonical");canonical.lookup_key=key;canonical.s2xlate=2;
        canonical.s2_stage_active=1;canonical.s2_translation_mode_at_build=9;
        canonical.s2_vmid=3;canonical.s2_tag=38'h200;canonical.s2_entry_ppn_raw=38'h80001;
        canonical.s2_pte_r=1;canonical.s2_pte_w=1;canonical.s2_pte_x=1;
        canonical.s2_pte_u=1;canonical.s2_pte_a=1;canonical.s2_pte_d=1;
        canonical.entry_generation=data.allocate_tlb_entry_generation();
        canonical.payload_phase=memblock_tlb_entry::MEMBLOCK_TLB_PAYLOAD_FINALIZED;
        data.publish_live_tlb_entry(key,canonical,csr);
        data.main_table_by_uid[0].fuType=MEMBLOCK_FUTYPE_LDU;data.main_table_by_uid[0].fuOpType=MEMBLOCK_LSUOP_LD;
        data.main_table_by_uid[0].op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
        data.main_table_by_uid[0].src_0=64'h0001000000200000;data.main_table_by_uid[0].vaddr=64'h0001000000200000;
        record_v=new("masked_history_record");record_v.init_context(0,52'h1000000200,2,0,csr,10);
        data.uid_tlb_record_by_uid[0]=record_v;publish_test_csr(csr);
        expect_true(ro.read_shared_mmu_context_for_rm(0,context_v) &&
            ro.resolve_shared_tlb_entry_for_rm(52'h200,context_v,entry_view,page_context),
            "independent masked public mapping missing");passed("masked_reference_public_lookup");
        semantic_item=new(0);semantic_item.valid=1;semantic_item.dynamic_epoch=data.status_by_uid[0].dynamic_epoch;
        semantic_item.rob.flag=data.status_by_uid[0].robIdx_flag;semantic_item.rob.value=data.status_by_uid[0].robIdx_value;
        semantic_item.kind=RM_LS_KIND_LOAD;semantic_item.size_bytes=1;
        semantic_item.pmm_address_semantic_mismatch=1;semantic_item.pmm_reference_result=RM_PMM_REFERENCE_MISSING;
        semantic_item.effective_fullva=64'h200000;semantic_item.pa_valid_mask=1;
        semantic_item.pa_by_byte[0]=64'h80001000;semantic_item.all_normal_cacheable=1;
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MATCH,"independent alias same HPA did not prove semantic match");passed("masked_reference_semantic_match");
        semantic_item.pa_by_byte[0]=64'h80002000;
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MISMATCH,"independent different HPA did not fail semantics");passed("masked_reference_semantic_mismatch");
        semantic_item.pa_by_byte[0]=64'h80001000;
        context_v.m_pbmt_en=1;canonical.s2_entry_pbmt=1;
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MISMATCH,"independent PBMT path mismatch ignored");passed("masked_reference_pbmt_mismatch");
        context_v.m_pbmt_en=0;canonical.s2_entry_pbmt=0;
        pmp=memblock_pma_pmp_model::get();pmp.reset_and_init_v2_profile();
        pmp.apply_csr_write(12'h3b0,64'h00003fffffffffff,1);pmp.apply_csr_write(12'h3a0,64'h0c,2);
        expect_true(pmp.capture_uid_context(0,7,1,0,0,0,0,0,10),"masked reference PMP deny context");
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MISMATCH,"independent PMP access mismatch ignored");passed("masked_reference_pmp_mismatch");
        semantic_item.size_bytes=8;semantic_item.pa_valid_mask=8'hff;
        for(int i=0;i<8;i++)semantic_item.pa_by_byte[i]=64'h80001000+64'(i);
        semantic_item.expected_exception[5]=1;
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MATCH,"aligned same Load PMP AF lost");passed("masked_aligned_load_same_pmp_af");
        semantic_item.kind=RM_LS_KIND_STORE;semantic_item.expected_exception=0;semantic_item.expected_exception[7]=1;
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MATCH,"aligned same Store PMP AF lost");passed("masked_aligned_store_same_pmp_af");
        semantic_item.expected_exception=0;
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MISMATCH,"aligned Store PMP AF difference ignored");passed("masked_aligned_store_pmp_difference");
        semantic_item.kind=RM_LS_KIND_LOAD;semantic_item.size_bytes=1;semantic_item.pa_valid_mask=1;
        pmp.reset_and_init_v2_profile();pmp.apply_csr_write(12'h3b0,64'h00003fffffffffff,1);pmp.apply_csr_write(12'h3a0,64'h0f,2);
        expect_true(pmp.capture_uid_context(0,7,1,0,0,0,0,0,10),"masked reference PMP context restore");
        canonical.s2_pte_r=0;
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MISMATCH,"independent G-stage permission mismatch ignored");passed("masked_reference_permission_mismatch");
        canonical.fault_effective_s2_gpf=1;semantic_item.expected_exception[21]=1;
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MATCH,"same GPF incorrectly required normal PA");passed("masked_reference_same_fault_match");
        data.delete_live_tlb_entry_by_anchor_key(key,"masked public missing");
        semantic_item.pmm_reference_result=RM_PMM_REFERENCE_MISSING;
        test_env.rm.observer_check_pmm_arch_reference(semantic_item,context_v);
        expect_true(semantic_item.pmm_reference_result==RM_PMM_REFERENCE_MISSING,
            "missing independent public input passed");passed("masked_reference_semantic_missing");
        expect_true(!ro.resolve_shared_tlb_entry_for_rm(52'h200,context_v,entry_view,page_context),
            "missing masked mapping was created");passed("masked_reference_absent_no_create");
    endfunction

    // 抽象职责：用两份公共4K架构输入验证跨页换参考及首fault的消费边界。
    function void check_masked_crosspage_reference();
        mmu_csr_runtime_state csr;
        memblock_tlb_entry canonical[2];
        memblock_tlb_lookup_key_t key[2];
        memblock_uid_tlb_record record_v;
        rm_ls_program_item_t item;
        memblock_rm_readonly_api::tlb_request_context_view_t context_v,page_context;
        memblock_rm_readonly_api::tlb_entry_view_t entry_view;
        csr=new("masked_cross_csr");csr.priv_dmode=1;csr.priv_virt=1;
        csr.hgatp_mode=9;csr.hgatp_vmid=3;csr.pmm_senvcfg=3;
        data.main_table_by_uid[0].fuType=MEMBLOCK_FUTYPE_LDU;
        data.main_table_by_uid[0].fuOpType=MEMBLOCK_LSUOP_LD;
        data.main_table_by_uid[0].op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
        data.main_table_by_uid[0].vaddr=64'h0001000000200ffc;
        data.main_table_by_uid[0].src_0=data.main_table_by_uid[0].vaddr;
        for(int page=0;page<2;page++) begin
            key[page]=csr.make_lookup_key(52'h200+52'(page),2);
            canonical[page]=new($sformatf("masked_cross_%0d",page));
            canonical[page].lookup_key=key[page];canonical[page].s2xlate=2;
            canonical[page].s2_stage_active=1;canonical[page].s2_translation_mode_at_build=9;
            canonical[page].s2_vmid=3;canonical[page].s2_tag=38'h200+38'(page);
            canonical[page].s2_entry_ppn_raw=page==0?38'h80001:38'h90002;
            canonical[page].s2_pte_r=1;canonical[page].s2_pte_w=1;canonical[page].s2_pte_x=1;
            canonical[page].s2_pte_u=1;canonical[page].s2_pte_a=1;canonical[page].s2_pte_d=1;
            canonical[page].entry_generation=data.allocate_tlb_entry_generation();
            canonical[page].payload_phase=memblock_tlb_entry::MEMBLOCK_TLB_PAYLOAD_FINALIZED;
            data.publish_live_tlb_entry(key[page],canonical[page],csr);
        end
        record_v=new("masked_cross_record");record_v.init_context(0,52'h1000000200,2,0,csr,10);
        data.uid_tlb_record_by_uid[0]=record_v;publish_test_csr(csr);
        expect_true(ro.read_shared_mmu_context_for_rm(0,context_v),"crosspage public CSR missing");
        for(int page=0;page<2;page++)
            expect_true(ro.resolve_shared_tlb_entry_for_rm(52'h200+52'(page),context_v,entry_view,page_context),
                "crosspage public reference missing");
        passed("masked_crosspage_two_public_inputs");
        item=new(0);item.valid=1;item.dynamic_epoch=data.status_by_uid[0].dynamic_epoch;
        item.rob.flag=data.status_by_uid[0].robIdx_flag;item.rob.value=data.status_by_uid[0].robIdx_value;
        item.kind=RM_LS_KIND_LOAD;item.size_bytes=8;item.effective_fullva=64'h200ffc;
        item.pmm_address_semantic_mismatch=1;item.pmm_reference_result=RM_PMM_REFERENCE_MISSING;
        item.pa_valid_mask=8'hff;item.all_normal_cacheable=1;
        for(int i=0;i<8;i++)item.pa_by_byte[i]=i<4?64'h80001ffc+64'(i):64'h90002000+64'(i-4);
        test_env.rm.observer_check_pmm_arch_reference(item,context_v);
        expect_true(item.pmm_reference_result==RM_PMM_REFERENCE_MATCH,"two independent 4K references failed crosspage MATCH");passed("masked_crosspage_match");
        context_v.m_pbmt_en=1;canonical[1].s2_entry_pbmt=1;
        test_env.rm.observer_check_pmm_arch_reference(item,context_v);
        expect_true(item.pmm_reference_result==RM_PMM_REFERENCE_MISMATCH,"later-page PBMT was ignored");passed("masked_crosspage_tail_pbmt");
        context_v.m_pbmt_en=0;canonical[1].s2_entry_pbmt=0;
        canonical[1].s2_pte_r=0;
        test_env.rm.observer_check_pmm_arch_reference(item,context_v);
        expect_true(item.pmm_reference_result==RM_PMM_REFERENCE_MISMATCH,"later-page permission was ignored");passed("masked_crosspage_tail_permission");
        canonical[1].fault_effective_s2_gpf=1;item.expected_exception[21]=1;
        test_env.rm.observer_check_pmm_arch_reference(item,context_v);
        expect_true(item.pmm_reference_result==RM_PMM_REFERENCE_MATCH,"same later-page GPF did not match");passed("masked_crosspage_tail_fault");
        context_v.m_pbmt_en=1;canonical[1].s2_entry_pbmt=1;
        item.expected_exception=0;item.expected_exception[4]=1;
        test_env.rm.observer_check_pmm_arch_reference(item,context_v);
        expect_true(item.pmm_reference_result==RM_PMM_REFERENCE_MATCH,"later NC did not override simultaneous GPF");passed("masked_crosspage_nc_fault_priority_match");
        item.expected_exception=0;item.expected_exception[21]=1;
        test_env.rm.observer_check_pmm_arch_reference(item,context_v);
        expect_true(item.pmm_reference_result==RM_PMM_REFERENCE_MISMATCH,"later NC priority difference ignored");passed("masked_crosspage_nc_fault_priority_difference");
        context_v.m_pbmt_en=0;canonical[1].s2_entry_pbmt=0;
        canonical[1].fault_effective_s2_gpf=0;canonical[1].s2_pte_r=1;
        data.delete_live_tlb_entry_by_anchor_key(key[1],"missing tail reference");item.expected_exception=0;
        test_env.rm.observer_check_pmm_arch_reference(item,context_v);
        expect_true(item.pmm_reference_result==RM_PMM_REFERENCE_MISSING,"required later-page input missing was accepted");passed("masked_crosspage_tail_missing");
        canonical[0].fault_effective_s2_gpf=1;item.expected_exception[21]=1;
        test_env.rm.observer_check_pmm_arch_reference(item,context_v);
        expect_true(item.pmm_reference_result==RM_PMM_REFERENCE_MATCH,"first fault incorrectly required unconsumed later page");passed("masked_crosspage_first_fault_no_tail");
        canonical[0].fault_effective_s2_gpf=0;item.expected_exception=0;item.expected_exception[5]=1;
        item.expected_dcache_denied=1;item.pa_valid_mask=4'hf;
        test_env.rm.observer_check_pmm_arch_reference(item,context_v);
        expect_true(item.pmm_reference_result==RM_PMM_REFERENCE_MATCH,"first data error prefix incorrectly required later page");passed("masked_crosspage_first_data_error_no_tail");
    endfunction

    // 抽象职责：先屏蔽原始tag再做架构末地址加法，保留跨48bit边界产生的新地址位。
    function void check_masked_boundary_carry_query();
        mmu_csr_runtime_state csr;
        memblock_uid_tlb_record record_v;
        memblock_tlb_entry canonical;
        memblock_tlb_lookup_key_t key[2];
        bit [51:0] vpn[2];
        memblock_rm_readonly_api::tlb_request_context_view_t context_v,page_context;
        memblock_rm_readonly_api::tlb_entry_view_t entry_view;
        csr=new("masked_carry_csr");csr.priv_dmode=1;csr.priv_virt=1;
        csr.hgatp_mode=9;csr.hgatp_vmid=3;csr.pmm_senvcfg=3;
        data.main_table_by_uid[0].fuType=MEMBLOCK_FUTYPE_LDU;
        data.main_table_by_uid[0].fuOpType=MEMBLOCK_LSUOP_LD;
        data.main_table_by_uid[0].vaddr=64'h0001fffffffffffc;
        data.main_table_by_uid[0].src_0=data.main_table_by_uid[0].vaddr;
        vpn[0]=52'hfffffffff;vpn[1]=52'h1000000000;
        for(int page=0;page<2;page++)begin
            key[page]=csr.make_lookup_key(vpn[page],2);canonical=new($sformatf("masked_carry_%0d",page));
            canonical.lookup_key=key[page];canonical.s2xlate=2;
            canonical.s2_stage_active=1;canonical.s2_translation_mode_at_build=9;
            canonical.s2_vmid=3;canonical.s2_tag=vpn[page][37:0];canonical.s2_entry_ppn_raw=38'h80001+38'(page);
            canonical.s2_pte_r=1;canonical.s2_pte_w=1;canonical.s2_pte_x=1;
            canonical.s2_pte_u=1;canonical.s2_pte_a=1;canonical.s2_pte_d=1;
            canonical.entry_generation=data.allocate_tlb_entry_generation();
            canonical.payload_phase=memblock_tlb_entry::MEMBLOCK_TLB_PAYLOAD_FINALIZED;
            data.publish_live_tlb_entry(key[page],canonical,csr);
        end
        record_v=new("masked_carry_record");record_v.init_context(0,52'h1fffffffff,2,0,csr,10);
        publish_test_csr(csr);
        expect_true(ro.read_shared_mmu_context_for_rm(0,context_v),"carry public CSR missing");
        for(int page=0;page<2;page++)
            expect_true(ro.resolve_shared_tlb_entry_for_rm(vpn[page],context_v,entry_view,page_context) &&
                page_context.request_vpn==vpn[page],"public masked endpoint lost bit48 carry");
        passed("masked_crosspage_bit48_carry_query");
        for(int page=0;page<2;page++)data.delete_live_tlb_entry_by_anchor_key(key[page],"masked carry cleanup");
    endfunction

    // 抽象职责：两个真实形状的后页observer共享一次L2 token，历史同VPN不进入活跃候选。
    function void check_split_shared_token();
        main_control_transaction saved_main[];
        status_transaction saved_status[];
        int unsigned saved_count;
        memblock_rob_key_t load_key,store_key;
        memblock_rob_map_key_t load_map,store_map;
        mmu_csr_runtime_state csr;
        memblock_uid_tlb_record first;
        memblock_later_split_tlb_record owner,historical;
        memblock_tlb_entry response_v;
        memblock_tlb_lookup_key_t request_key;
        saved_main=data.main_table_by_uid;saved_status=data.status_by_uid;saved_count=data.main_trans_num;
        data.main_trans_num=3;data.main_table_by_uid=new[3];data.status_by_uid=new[3];
        csr=new("shared_split_csr");csr.satp_mode=8;csr.priv_dmode=1;
        load_key='{flag:0,value:41};store_key='{flag:0,value:42};
        load_map=rob_order_util::rob_to_map_key(load_key);store_map=rob_order_util::rob_to_map_key(store_key);
        data.uid_by_active_rob[load_map]=0;data.uid_by_active_rob[store_map]=1;
        for(int i=0;i<3;i++) begin
            data.main_table_by_uid[i]=new($sformatf("shared_split_main_%0d",i));
            data.status_by_uid[i]=new($sformatf("shared_split_status_%0d",i));data.status_by_uid[i].reset(i);
            data.status_by_uid[i].active=1;data.status_by_uid[i].dynamic_epoch=7;
            data.status_by_uid[i].robIdx_value=MEMBLOCK_ROB_VALUE_W'(41+i);
            data.main_table_by_uid[i].robIdx_flag=0;
            data.main_table_by_uid[i].robIdx_value=MEMBLOCK_ROB_VALUE_W'(41+i);
            data.main_table_by_uid[i].fuType=i==1?MEMBLOCK_FUTYPE_STU:MEMBLOCK_FUTYPE_LDU;
            data.main_table_by_uid[i].fuOpType=i==1?MEMBLOCK_LSUOP_HSVH:MEMBLOCK_LSUOP_HLVH;
            data.main_table_by_uid[i].vaddr=64'h80001fff;
            first=new($sformatf("shared_split_first_%0d",i));first.init_context(i,52'h80001,0,0,csr,10);
            data.uid_tlb_record_by_uid[i]=first;
        end
        // 先建立已完成旧记录；它不在两个active cursor内，不能被新PTW反查选中。
        historical=new("shared_split_history");historical.uid=2;historical.dynamic_epoch=7;
        historical.split_vpn=52'h80002;historical.s2xlate=0;
        historical.state=memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED;
        data.later_split_tlb_record_by_uid[2]=historical;
        request_key=csr.make_lookup_key(52'h80002,0);
        for(int cancel_case=0;cancel_case<2;cancel_case++) begin
            data.later_split_tlb_record_by_uid.delete(0);data.later_split_tlb_record_by_uid.delete(1);
            data.active_load_later_split_valid=0;data.active_store_later_split_valid=0;
            data.observe_later_split_tlb_sample(1,load_key,64'h80002000,1,1,0,load_key,64'h80002000,1,38'h80002,0,20);
            data.observe_later_split_store_tlb_sample(1,store_key,64'h80002000,1,1,store_key,64'h80002000,1,38'h80002,0,20);
            owner=data.bind_later_split_l2_request_token(request_key,100+cancel_case,21);
            expect_true(owner!=null && data.later_split_owners_by_token[100+cancel_case].size()==2 &&
                data.later_split_tlb_record_by_uid[0].response_token==100+cancel_case &&
                data.later_split_tlb_record_by_uid[1].response_token==100+cancel_case &&
                historical.state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED,"Load/Store shared token binding or history isolation failed");
            if(cancel_case) begin
                data.cancel_later_split_l2_token(101,"shared token selftest");
                expect_true(data.later_split_tlb_record_by_uid[0].state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_CANCELED &&
                    data.later_split_tlb_record_by_uid[1].state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_CANCELED &&
                    !data.later_split_owners_by_token.exists(101),"shared token cancel did not release both owners");passed("split_shared_token_cancel");
            end else begin
                response_v=new("shared_split_response");response_v.lookup_key=request_key;
                response_v.entry_generation=123;response_v.s1_stage_active=1;response_v.s1_translation_mode_at_build=8;
                response_v.s1_addr_low=2;response_v.s1_pteidx[2]=1;response_v.s1_valididx[2]=1;
                data.complete_later_split_l2_response(owner,100,request_key,request_key,123,response_v,30);
                expect_true(data.later_split_tlb_record_by_uid[0].state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED &&
                    data.later_split_tlb_record_by_uid[1].state==memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED &&
                    data.later_split_tlb_record_by_uid[0].response_sample_seq==30 &&
                    data.later_split_tlb_record_by_uid[1].response_sample_seq==30,"single completion did not fan out to both owners");passed("split_shared_token_complete");
            end
        end
        for(int i=0;i<3;i++)begin data.uid_tlb_record_by_uid.delete(i);data.later_split_tlb_record_by_uid.delete(i);end
        data.uid_by_active_rob.delete(load_map);data.uid_by_active_rob.delete(store_map);
        data.active_load_later_split_valid=0;data.active_store_later_split_valid=0;
        data.main_table_by_uid=saved_main;data.status_by_uid=saved_status;data.main_trans_num=saved_count;
    endfunction

    // 抽象职责：构造被动WB历史值，验证ROB复用不能跨UID/代次/issue/采样界限取得旧值。
    function void check_wb_identity();
        memblock_rm_dut_writeback_observer observer;
        memblock_rm_dut_writeback_record_t record_v,result_v;
        memblock_rob_key_t key;
        key='{flag:0,value:23};observer=new("rm_selftest_wb");record_v='0;
        record_v.valid=1;record_v.owner_valid=1;record_v.owner_uid=0;record_v.owner_dynamic_epoch=7;
        record_v.owner_issue_epoch=3;record_v.replay_inst_valid=1;record_v.flush_pipe_valid=1;
        record_v.sample_seq=100;record_v.sample_flush_epoch=2;
        observer.load_history_by_rob[{key.flag,key.value}].push_back(record_v);
        expect_true(observer.read_load_instance(0,key,7,3,1,2,100,result_v),"matching WB rejected");
        expect_true(!observer.read_load_instance(1,key,7,3,1,2,100,result_v) &&
            !observer.read_load_instance(0,key,8,3,1,2,100,result_v) &&
            !observer.read_load_instance(0,key,7,4,1,2,100,result_v) &&
            !observer.read_load_instance(0,key,7,3,1,3,100,result_v) &&
            !observer.read_load_instance(0,key,7,3,1,2,101,result_v),"old WB identity accepted");passed("wb_instance_filter");
    endfunction

    // 抽象职责：让正式地址责任服务先等待再消费S+2，负例只捕获预期报告，不重新提交数据。
    function void check_address_obligation();
        memblock_backend_cycle_frame_t frame;
        rm_ls_program_item_t item;
        memblock_virtualization_rm_expected_report catcher;
        int unsigned before_commits;
        frame=new();frame.uid=0;frame.rob_key=data.status_by_uid[0].get_rob_key();frame.dynamic_epoch=7;
        frame.issue_epoch=3;frame.replay_seq=2;frame.transport.reset_epoch=4;frame.transport.frame_id=9;
        frame.input_sample=100;frame.target_sample=102;frame.address_required=1;frame.address_status=memblock_backend_cycle_frame_t::WAITING;
        data.backend_fault_address_by_uid[0]=frame;
        item=new(0);item.dynamic_epoch=7;item.rob.flag=frame.rob_key.flag;item.rob.value=frame.rob_key.value;
        item.address_inputs_valid=1;item.reset_epoch=4;item.issue_epoch=3;item.replay_seq=2;
        item.expected_exception[21]=1;item.expected_address_valid=1;item.expected_vaddr=0;
        item.expected_gpaddr_valid=1;item.expected_gpaddr=0;item.expected_vs_nonleaf=1;
        before_commits=test_env.rm.ls_model.consumed_commit_count;
        test_env.rm.observer_pending_address.push_back(item);test_env.rm.observer_service_exception_addresses();
        expect_true(test_env.rm.observer_pending_address.size()==1,"pending address consumed early");
        frame.address_captured=1;frame.address_status=memblock_backend_cycle_frame_t::CAPTURED;
        frame.address.sample_seq=102;frame.address.vaddr=0;frame.address.gpaddr=0;frame.address.is_for_vs_non_leaf=1;
        test_env.rm.observer_service_exception_addresses();
        expect_true(test_env.rm.observer_pending_address.size()==0 && test_env.rm.ls_model.consumed_commit_count==before_commits,"S+2 zero address lost or committed twice");passed("address_late_s_plus_2_zero");
        frame.address.sample_seq=101;test_env.rm.observer_pending_address.push_back(item);
        catcher=new("RM_EXCEPTION_ADDRESS_MISMATCH");uvm_report_cb::add(null,catcher);
        test_env.rm.observer_service_exception_addresses();uvm_report_cb::delete(null,catcher);
        expect_true(catcher.caught==1 && test_env.rm.observer_pending_address.size()==0,"wrong address sample accepted");passed("address_sample_reject");
        frame.address.sample_seq=102;frame.address.gpaddr=1;test_env.rm.observer_pending_address.push_back(item);
        catcher=new("RM_EXCEPTION_ADDRESS_MISMATCH");uvm_report_cb::add(null,catcher);
        test_env.rm.observer_service_exception_addresses();uvm_report_cb::delete(null,catcher);
        expect_true(catcher.caught==1,"wrong GPA accepted");passed("address_gpa_reject");
        data.backend_fault_address_by_uid.delete(0);
    endfunction

    // 抽象职责：真实同步提交捕获不依赖比较游标，公共环境变化后仍消费原派生结果。
    function void check_commit_reference_decoupling();
        main_control_transaction saved_main[];
        status_transaction saved_status[];
        int unsigned saved_count;
        bit saved_ready;
        int unsigned saved_rm_count;
        longint unsigned saved_rm_reset;
        memblock_pma_pmp_model pmp;
        rm_ls_model_t saved_model;
        memblock_commit_event_t event_item;
        rm_ls_program_item_t item;
        mmu_csr_runtime_state csr;
        bit deferred;
        saved_main=data.main_table_by_uid;saved_status=data.status_by_uid;
        saved_count=data.main_trans_num;saved_ready=data.main_table_ready;
        saved_rm_count=test_env.rm.observer_main_count;
        saved_rm_reset=test_env.rm.observer_program_reset_epoch;
        pmp=memblock_pma_pmp_model::get();
        saved_model=test_env.rm.ls_model;test_env.rm.ls_model=new();
        test_env.rm.commit_reference_by_uid.delete();
        data.main_trans_num=2;data.main_table_ready=1;
        data.main_table_by_uid=new[2];data.status_by_uid=new[2];
        csr=new("decoupled_bare_csr");csr.priv_dmode=3;
        publish_test_csr(csr);
        for(int uid=0;uid<2;uid++) begin
            data.main_table_by_uid[uid]=new("decoupled_main");
            data.main_table_by_uid[uid].uid=uid;
            data.main_table_by_uid[uid].fuType=MEMBLOCK_FUTYPE_LDU;
            data.main_table_by_uid[uid].fuOpType=MEMBLOCK_LSUOP_LD;
            data.main_table_by_uid[uid].op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
            data.main_table_by_uid[uid].src_0=64'h80001000+64'(uid*8);
            data.main_table_by_uid[uid].vaddr=data.main_table_by_uid[uid].src_0;
            data.main_table_by_uid[uid].robIdx_value=MEMBLOCK_ROB_VALUE_W'(uid+1);
            data.status_by_uid[uid]=new("decoupled_status");
            data.status_by_uid[uid].reset(uid);
            data.status_by_uid[uid].robIdx_value=MEMBLOCK_ROB_VALUE_W'(uid+1);
            data.status_by_uid[uid].dynamic_epoch=7;
            data.status_by_uid[uid].rob_commit=1;
            event_item.uid=uid;event_item.rob_key=data.status_by_uid[uid].get_rob_key();
            event_item.dynamic_epoch=7;
            event_item.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
            event_item.load_issue_epoch=data.status_by_uid[uid].load_issue_epoch;
            event_item.sta_issue_epoch=0;event_item.std_issue_epoch=0;event_item.replay_seq=0;
            event_item.commit_sample=100+uid;event_item.kind=MEMBLOCK_COMMIT_NORMAL;event_item.checkpoint=null;
            // 比较仍在最老UID且没有WB，年轻提交必须立即捕获。
            expect_true(pmp.capture_uid_context(uid,7,3,0,0,0,0,0,100+uid),"decoupled UID PMP context missing");
            test_env.rm.observer_on_commit(event_item);
        end
        expect_true(test_env.rm.ls_model.current_uid==0 &&
            test_env.rm.commit_reference_by_uid.exists(0) &&
            test_env.rm.commit_reference_by_uid.exists(1),"actual wait blocked younger reference capture");
        passed("commit_capture_while_older_actual_pending");
        csr.priv_dmode=1;csr.satp_mode=8;csr.satp_asid=19;
        publish_test_csr(csr);
        expect_true(test_env.rm.observer_build_commit_item_with_observation(
            test_env.rm.commit_reference_by_uid[1].main_view,
            test_env.rm.commit_reference_by_uid[1].status_view,item,deferred) && !deferred &&
            item.pa_by_byte[0]==64'h80001008 && item.expected_exception==0,
            "deferred comparison reread changed public CSR/PTE");
        passed("commit_reference_survives_context_change");
        test_env.rm.commit_reference_by_uid.delete();test_env.rm.ls_model=saved_model;
        test_env.rm.observer_main_count=saved_rm_count;
        test_env.rm.observer_program_reset_epoch=saved_rm_reset;
        data.main_table_by_uid=saved_main;data.status_by_uid=saved_status;
        data.main_trans_num=saved_count;data.main_table_ready=saved_ready;
    endfunction

    // 抽象职责：真实source只在两个生产者处理同拍后捕获，两个标记分别持有不可变实际值。
    function void check_store_checkpoint_boundaries();
        memblock_shared_store_checkpoint_source source;
        memblock_store_checkpoint first,second;
        memblock_control_owner_t owner;
        mem_access_base_sequence::dcache_aggregate_snapshot_t saved_aggregate;
        longint unsigned saved_dc_sample,saved_uc_sample,saved_dc_reset,saved_uc_reset,reset_v;
        mem_access_base_sequence::mem_line_addr_t line_key;
        byte unsigned value_v;
        bit valid_v,corrupt_v;
        rm_ls_model_t model;
        rm_ls_program_item_t store_item;
        rm_ls_store_cache_entry_t store_entry;
        bit [127:0] expected;
        source=new();line_key=38'h3fffffff00;
        expect_true(!mem_access_base_sequence::write_overlay_mem.exists(line_key),"checkpoint test line collision");
        saved_aggregate=mem_access_base_sequence::dcache_aggregate_snapshot;
        saved_dc_sample=mem_access_base_sequence::dcache_history_sample_watermark;
        saved_uc_sample=mem_access_base_sequence::uncache_history_sample_watermark;
        saved_dc_reset=mem_access_base_sequence::dcache_history_reset_epoch;
        saved_uc_reset=mem_access_base_sequence::uncache_history_reset_epoch;
        reset_v=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        expect_true(reset_v!=0,"checkpoint test requires initialized runtime reset identity");
        owner='{default:'0};owner.valid=1;owner.uid=0;owner.dynamic_epoch=data.status_by_uid[0].dynamic_epoch;
        mem_access_base_sequence::dcache_aggregate_snapshot='0;
        mem_access_base_sequence::dcache_aggregate_snapshot.published=1;
        mem_access_base_sequence::dcache_aggregate_snapshot.owner_valid=1;
        mem_access_base_sequence::dcache_aggregate_snapshot.observer_ready=1;
        mem_access_base_sequence::dcache_history_reset_epoch=reset_v;
        mem_access_base_sequence::uncache_history_reset_epoch=reset_v;
        mem_access_base_sequence::dcache_history_sample_watermark=100;
        mem_access_base_sequence::uncache_history_sample_watermark=99;
        expect_true(!source.try_capture(owner,100,first),"incomplete dual-producer boundary accepted");
        passed("checkpoint_waits_both_producers");
        mem_access_base_sequence::write_overlay_mem[line_key]='0;
        mem_access_base_sequence::write_overlay_mem[line_key][7:0]=8'h11;
        mem_access_base_sequence::write_overlay_byte_valid[line_key]=1;
        mem_access_base_sequence::uncache_history_sample_watermark=100;
        expect_true(source.try_capture(owner,100,first) && source.has_pending(),"complete actual boundary missing");
        source.release_delivered(owner);
        mem_access_base_sequence::write_overlay_mem[line_key][7:0]=8'h22;
        mem_access_base_sequence::write_overlay_corrupt_byte_mask[line_key]=1;
        mem_access_base_sequence::dcache_aggregate_snapshot.observed_corrupt_line_count=1;
        mem_access_base_sequence::dcache_history_sample_watermark=101;
        mem_access_base_sequence::uncache_history_sample_watermark=101;
        expect_true(source.try_capture(owner,101,second),"stable corrupt incorrectly blocked source");
        expect_true(first.read_byte({line_key,10'b0},value_v,valid_v,corrupt_v) &&
            valid_v && !corrupt_v && value_v==8'h11,"first marker changed with younger overlay");
        expect_true(second.read_byte({line_key,10'b0},value_v,valid_v,corrupt_v) &&
            valid_v && corrupt_v && value_v==8'h22,"second marker lost corrupt actual");
        passed("checkpoint_two_markers_immutable_corrupt");
        source.release_delivered(owner);expect_true(!source.has_pending(),"source retained delivered checkpoint");
        model=new();expect_true(model.configure(1),"checkpoint store model configure");
        store_item=new(0);store_item.valid=1;store_item.kind=RM_LS_KIND_STORE;
        store_item.op=MEMBLOCK_LSUOP_SB;store_item.size_bytes=1;
        store_item.translation_valid=1;store_item.pa_valid_mask=1;store_item.store_byte_mask=1;
        store_item.store_data=8'h11;store_item.pa_by_byte[0]={line_key,10'b0};
        expect_true(model.add_item(store_item) && model.commit(store_item.rob) &&
            model.read_expected_store_entry(0,store_entry),"required store effect setup");
        expect_true(!model.compare_overlay_store_entry(store_entry,0,0,0,expected) &&
            model.last_error==RM_LS_ERR_OVERLAY_BYTE_MISSING,"missing byte fell back to backing");
        expect_true(!model.compare_overlay_store_entry(store_entry,1,1,128'h11,expected) &&
            model.last_error==RM_LS_ERR_OVERLAY_BYTE_CORRUPT,"stable corrupt passed comparison");
        passed("checkpoint_required_missing_corrupt_rejected");
        mem_access_base_sequence::write_overlay_mem.delete(line_key);
        mem_access_base_sequence::write_overlay_byte_valid.delete(line_key);
        mem_access_base_sequence::write_overlay_corrupt_byte_mask.delete(line_key);
        mem_access_base_sequence::dcache_aggregate_snapshot=saved_aggregate;
        mem_access_base_sequence::dcache_history_sample_watermark=saved_dc_sample;
        mem_access_base_sequence::uncache_history_sample_watermark=saved_uc_sample;
        mem_access_base_sequence::dcache_history_reset_epoch=saved_dc_reset;
        mem_access_base_sequence::uncache_history_reset_epoch=saved_uc_reset;
    endfunction

    // 抽象职责：补充软件集成fixture，以真实公共页及被动事实入口验证同步捕获/延后选择。
    function memblock_commit_event_t extra_commit_event(input int uid);
        memblock_commit_event_t event_item;
        event_item.uid=uid;event_item.rob_key=data.status_by_uid[uid].get_rob_key();
        event_item.dynamic_epoch=data.status_by_uid[uid].dynamic_epoch;
        event_item.reset_epoch=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        event_item.load_issue_epoch=data.status_by_uid[uid].load_issue_epoch;
        event_item.sta_issue_epoch=data.status_by_uid[uid].sta_issue_epoch;
        event_item.std_issue_epoch=data.status_by_uid[uid].std_issue_epoch;
        event_item.replay_seq=data.status_by_uid[uid].replay_seq;
        event_item.commit_sample=50;event_item.kind=MEMBLOCK_COMMIT_FAULT;event_item.checkpoint=null;
        return event_item;
    endfunction

    // 抽象职责：构造独立、确定且已发布的普通S1页输入；不从DUT异常倒推页表。
    function memblock_tlb_entry extra_publish_page(input mmu_csr_runtime_state csr,
        input bit [51:0] vpn,input bit fault);
        memblock_tlb_entry page;
        memblock_tlb_lookup_key_t key;
        key=csr.make_lookup_key(vpn,0);
        if(data.has_tlb_entry(key)) data.delete_live_tlb_entry_by_anchor_key(key,"extra selftest replace");
        page=new("extra_public_page");page.lookup_key=key;page.s2xlate=0;
        page.s1_stage_active=1;page.s1_translation_mode_at_build=8;
        page.s1_tag=vpn[37:3];page.s1_addr_low=vpn[2:0];
        page.s1_valididx[vpn[2:0]]=1;page.s1_pteidx[vpn[2:0]]=1;
        page.s1_entry_ppn_raw=41'h10000;page.s1_ppn_low[vpn[2:0]]=1;
        page.s1_pte_v=1;page.s1_pte_r=1;page.s1_pte_w=1;page.s1_pte_x=1;
        page.s1_pte_a=1;page.s1_pte_d=1;
        page.fault_effective_s1_pf=fault;
        page.entry_generation=data.allocate_tlb_entry_generation();
        page.payload_phase=memblock_tlb_entry::MEMBLOCK_TLB_PAYLOAD_FINALIZED;
        data.publish_live_tlb_entry(key,page,csr);return page;
    endfunction

    // 抽象职责：构造已采集WB值历史，异常是待比较actual，不参与expected计算。
    function void extra_publish_wb(input memblock_rm_dut_writeback_observer observer,
        input int uid,input bit [23:0] exception_v);
        memblock_rm_dut_writeback_record_t wb;
        wb='0;wb.valid=1;wb.source_kind=1;wb.rob_valid=1;wb.rob_flag_valid=1;
        wb.rob_flag=data.status_by_uid[uid].robIdx_flag;wb.rob_value=data.status_by_uid[uid].robIdx_value;
        wb.owner_valid=1;wb.owner_uid=uid;wb.owner_dynamic_epoch=data.status_by_uid[uid].dynamic_epoch;
        wb.owner_issue_epoch=data.status_by_uid[uid].load_issue_epoch;
        wb.replay_inst_valid=1;wb.flush_pipe_valid=1;wb.exception_valid=1;
        wb.exception_vec=exception_v;wb.data_valid=exception_v==0;wb.sample_seq=40;wb.sample_cycle=40;
        observer.load_history_by_rob[{wb.rob_flag,wb.rob_value}].push_back(wb);
    endfunction

    // 抽象职责：首页错误来源来自独立L2冻结选择/beat历史，再经真实S2/S3观察入口归档。
    function void extra_publish_first_split_error(input memblock_rob_key_t key,
        input bit denied_v);
        mem_access_base_sequence::l2_d_error_line_record_t choice;
        rm_dcache_error_observer::transport_t transport;
        cmo_path_agent_pkg::cmo_path_agent_xaction batch_v;
        cmo_path_agent_dec::cmo_path_probe_t probe;
        longint unsigned token;
        bit need;
        bit [47:0] line_pa;
        line_pa=48'h80001fc0;
        mem_access_base_sequence::reset_l2_line_history();
        expect_true(mem_access_base_sequence::lookup_l2_line_choice(line_pa,12,10'h2a,2,
            MEMBLOCK_REQ_CPU_LOAD,1,denied_v ? mem_access_base_sequence::L2_D_ERROR_DENIED :
            mem_access_base_sequence::L2_D_ERROR_NONE,need,choice) && !need,"extra independent L2 choice");
        token=mem_access_base_sequence::begin_l2_response_history(line_pa,12,10'h2a,0,2,6,
            MEMBLOCK_REQ_CPU_LOAD,1,denied_v,denied_v,0);
        expect_true(token!=0,"extra independent L2 token");
        mem_access_base_sequence::publish_l2_response_beat_history(token,0,15);
        mem_access_base_sequence::publish_l2_response_beat_history(token,1,15);
        mem_access_base_sequence::complete_l2_response_history(token);
        transport='0;transport.valid=1;transport.token=token;transport.line_addr=line_pa;
        transport.generation=mem_access_base_sequence::l2_response_history_by_token[token].source_generation;
        batch_v=rm_dcache_error_observer_soft_test::batch(19);test_env.rm.dcache_errors.observe_batch(batch_v);
        // 前拍来源仅供下一拍S2消费：重建夹具时清除旧运输，并显式固定采样与uop身份。
        test_env.rm.dcache_errors.forward_pending[0]='0;
        test_env.rm.dcache_errors.forward_pending[0].valid=1;
        test_env.rm.dcache_errors.forward_pending[0].sample=19;
        test_env.rm.dcache_errors.forward_pending[0].uop=0;
        test_env.rm.dcache_errors.forward_pending[0].owner='{valid:1,uid:0,epoch:77,rob:{key.flag,key.value},lq:8'h00};
        test_env.rm.dcache_errors.forward_pending[0].direct=
            test_env.rm.dcache_errors.resolve_delivered(transport,64'h80001ffc,19,0);
        batch_v=rm_dcache_error_observer_soft_test::batch(20);probe='0;
        probe.valid=1;probe.owner_valid=1;probe.op=0;probe.kind=cmo_path_agent_dec::CMO_PATH_LOAD_S2;probe.rob={key.flag,key.value};probe.lq=0;
        probe.qual=16'h003d;probe.raw=denied_v ? 2'b11 : 0;batch_v.events.push_back(probe);
        test_env.rm.dcache_errors.observe_batch(batch_v);
        // S2到S3以及后续空拍均连续采样，保留首页事实并推进到WB水位40。
        batch_v=rm_dcache_error_observer_soft_test::batch(21);probe='0;
        probe.valid=1;probe.owner_valid=1;probe.op=0;probe.kind=cmo_path_agent_dec::CMO_PATH_LOAD_S3;probe.rob={key.flag,key.value};probe.lq=0;
        probe.qual=16'h03c7;probe.addr=64'h80001ffc;probe.mask=16'hf000;
        batch_v.events.push_back(probe);test_env.rm.dcache_errors.observe_batch(batch_v);
        for (int unsigned sample=22; sample<=40; sample++) begin
            batch_v=rm_dcache_error_observer_soft_test::batch(sample);
            test_env.rm.dcache_errors.observe_batch(batch_v);
        end
    endfunction

    // 抽象职责：真实on_commit计算候选后，延后注入实际证据并调用生产选择/原顺序消费。
    function void check_extra_commit_integration();
        main_control_transaction saved_main[];
        status_transaction saved_status[];
        int unsigned saved_count,saved_rm_count;
        bit saved_ready,saved_mismatch;
        longint unsigned saved_rm_reset,saved_split_sample,saved_split_reset,reset_v;
        rm_ls_model_t saved_model;
        rm_dcache_error_observer saved_errors;
        memblock_rm_dut_writeback_observer saved_wb,observer;
        memblock_pma_pmp_model saved_pmp,pmp;
        mmu_csr_runtime_state csr,changed;
        memblock_tlb_entry first_page,tail_page;
        memblock_tlb_lookup_key_t first_key,tail_key;
        memblock_rob_key_t key;
        memblock_rob_map_key_t map_key;
        memblock_uid_t saved_owner;
        bit owner_present,deferred,selected;
        rm_ls_program_item_t item;
        rm_commit_reference reference;
        memblock_later_split_tlb_record later;
        memblock_backend_cycle_frame_t address_frame;
        memblock_commit_event_t event_item;
        bit [51:0] vpn;
        saved_main=data.main_table_by_uid;saved_status=data.status_by_uid;
        saved_count=data.main_trans_num;saved_ready=data.main_table_ready;
        saved_model=test_env.rm.ls_model;saved_errors=test_env.rm.dcache_errors;
        saved_rm_count=test_env.rm.observer_main_count;saved_rm_reset=test_env.rm.observer_program_reset_epoch;
        saved_mismatch=test_env.rm.observer_mismatch_reported;
        saved_split_sample=data.split_observed_sample_seq;saved_split_reset=data.split_observed_reset_epoch;
        saved_wb=memblock_rm_readonly_api::m_dut_writeback_observer;
        saved_pmp=data.pma_pmp_model;pmp=new("extra_pmp");pmp.reset_and_init_v2_profile();
        pmp.apply_csr_write(12'h3b0,64'h00003fffffffffff,1);pmp.apply_csr_write(12'h3a0,64'h0f,2);
        data.pma_pmp_model=pmp;reset_v=memblock_sync_pkg::get_l2tlb_current_reset_epoch();
        vpn=52'h7ab1;key='{flag:0,value:111};map_key={key.flag,key.value};
        owner_present=data.uid_by_active_rob.exists(map_key);if(owner_present)saved_owner=data.uid_by_active_rob[map_key];
        data.main_trans_num=2;data.main_table_ready=1;
        data.main_table_by_uid=new[2];data.status_by_uid=new[2];
        csr=new("extra_csr");csr.priv_dmode=1;csr.satp_mode=8;csr.satp_asid=16'h7a;
        csr.hd_misalign_ld_enable=1;first_key=csr.make_lookup_key(vpn,0);tail_key=csr.make_lookup_key(vpn+1,0);
        for(int uid=0;uid<2;uid++) begin
            data.main_table_by_uid[uid]=new("extra_main");data.main_table_by_uid[uid].uid=uid;
            data.main_table_by_uid[uid].fuType=MEMBLOCK_FUTYPE_LDU;
            data.main_table_by_uid[uid].fuOpType=MEMBLOCK_LSUOP_LD;
            data.main_table_by_uid[uid].op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
            data.main_table_by_uid[uid].src_0={vpn,12'hffc};data.main_table_by_uid[uid].vaddr={vpn,12'hffc};
            data.main_table_by_uid[uid].robIdx_value=MEMBLOCK_ROB_VALUE_W'(111+uid);
            data.status_by_uid[uid]=new("extra_status");data.status_by_uid[uid].reset(uid);
            data.status_by_uid[uid].robIdx_value=MEMBLOCK_ROB_VALUE_W'(111+uid);
            data.status_by_uid[uid].dynamic_epoch=77;data.status_by_uid[uid].rob_commit=1;
            expect_true(pmp.capture_uid_context(uid,77,1,0,0,0,0,0,10),"extra PMP context");
        end
        data.uid_by_active_rob[map_key]=0;
        for(int scenario=0;scenario<3;scenario++) begin
            test_env.rm.ls_model=new();test_env.rm.commit_reference_by_uid.delete();
            test_env.rm.dcache_errors=new();observer=new("extra_wb");
            memblock_rm_readonly_api::m_dut_writeback_observer=observer;
            data.status_by_uid[0].first_split_access='{default:'0};
            data.later_split_tlb_record_by_uid.delete(0);
            first_page=extra_publish_page(csr,vpn,0);
            if(data.has_tlb_entry(tail_key))data.delete_live_tlb_entry_by_anchor_key(tail_key,"extra absent tail");
            if(scenario==2)tail_page=extra_publish_page(csr,vpn+1,1);
            publish_test_csr(csr);event_item=extra_commit_event(0);test_env.rm.observer_on_commit(event_item);
            reference=test_env.rm.commit_reference_by_uid[0];
            if(scenario<2) begin
                expect_true(reference.prefix_valid && !reference.full_valid &&
                    reference.full_error==RM_LS_ERR_TLB_ENTRY_NOT_READY,"actual commit did not retain prefix/missing full");
                if(scenario==0)passed("commit_split_missing_tail_captured");
            end else expect_true(reference.full_valid && reference.full_item.split_translation_fault,
                "tail fault was not captured at real commit");
            selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
            expect_true(!selected && deferred,"missing passive WB did not defer selector");
            if(scenario==0)passed("commit_split_late_wb_deferred");
            extra_publish_wb(observer,0,scenario==0 ? 24'h20 : 24'h2000);
            data.split_observed_reset_epoch=reset_v;data.split_observed_sample_seq=39;
            selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
            expect_true(!selected && deferred,"lagging split producer did not defer selector");
            if(scenario==0)passed("commit_split_late_watermark_deferred");
            data.split_observed_sample_seq=40;
            if(scenario==0) begin
                data.status_by_uid[0].active=1;
                data.observe_first_split_request_sample(1,key,{vpn,12'hffc},10,reset_v);
                data.observe_first_split_data_sample(1,key,{vpn,12'hffc},1,20,reset_v);
                data.observe_first_split_response_sample(1,key,{vpn,12'hffc},0,0,0,21,reset_v);
                extra_publish_first_split_error(key,1);
                selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
                expect_true(selected && !deferred && item.expected_dcache_denied && item.expected_exception[5] &&
                    item.pa_valid_mask==16'h000f && !data.has_tlb_entry(tail_key),"first D error did not select captured prefix");
                passed("commit_split_missing_tail_prefix_success");
            end else if(scenario==1) begin
                selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
                expect_true(!selected && !deferred && test_env.rm.ls_model.last_error==RM_LS_ERR_TLB_ENTRY_NOT_READY,
                    "required missing tail was not a settled error");passed("commit_split_required_tail_missing_rejected");
            end else begin
                later=new("extra_later");later.uid=0;later.dynamic_epoch=77;later.rob_key=key;
                later.split_vaddr={vpn+52'd1,12'b0};later.split_vpn=vpn+1;later.s2xlate=0;
                later.split_fire_sample_seq=31;later.lu1_request_sample_seq=31;later.lu1_ptw_sample_seq=32;
                later.l2_request_sample_seq=33;later.response_token=99001;
                later.mabuf_response_sample_seq=39;later.mabuf_response_vaddr=later.split_vaddr;
                later.mabuf_response_nc=1;later.state=memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_WAIT_RESPONSE;
                later.request_lookup_key=tail_key;later.entry_anchor_key=tail_key;
                data.later_split_tlb_record_by_uid[0]=later;
                selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
                expect_true(!selected && deferred,"late NC provenance did not defer");passed("commit_split_nc_provenance_deferred");
                later.payload.copy_from(tail_page);later.entry_generation=tail_page.entry_generation;
                later.response_sample_seq=38;later.state=memblock_later_split_tlb_record::MEMBLOCK_LATER_SPLIT_COMPLETED;
                selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
                expect_true(selected && !deferred && item.expected_exception==24'h10,
                    "settled NC did not override captured page fault");passed("commit_split_nc_provenance_settled");
            end
        end
        // 原子冻结STD从主表计算；被动STD/pdest先缺后齐，未改变expected。
        test_env.rm.ls_model=new();test_env.rm.commit_reference_by_uid.delete();
        data.main_table_by_uid[0].fuType=MEMBLOCK_FUTYPE_MOU;
        data.main_table_by_uid[0].fuOpType=MEMBLOCK_LSUOP_AMOADD_D;
        data.main_table_by_uid[0].op_class=MEMBLOCK_OP_CLASS_AMO;
        data.main_table_by_uid[0].src_0=64'h80001000;data.main_table_by_uid[0].vaddr=64'h80001000;
        data.main_table_by_uid[0].std_data_override_valid[0]=1;data.main_table_by_uid[0].std_data_override[0]=64'h1234;
        changed=new("extra_atomic_csr");changed.priv_dmode=3;publish_test_csr(changed);
        test_env.rm.observer_atomic_std_checked_mask.delete(0);test_env.rm.observer_atomic_sta_pdest_valid.delete(0);
        event_item=extra_commit_event(0);test_env.rm.observer_on_commit(event_item);
        reference=test_env.rm.commit_reference_by_uid[0];
        expect_true(reference.full_valid && reference.full_item.atomic_operand[63:0]==64'h1234,"atomic frozen STD not captured");
        selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
        expect_true(!selected && deferred,"atomic missing passive STD/pdest did not defer");passed("commit_atomic_passive_evidence_deferred");
        test_env.rm.observer_atomic_std_checked_mask[0]=1;test_env.rm.observer_atomic_sta_pdest_valid[0]=1;
        test_env.rm.observer_atomic_sta_pdest_flat[0]=16'h002a;
        selected=test_env.rm.observer_select_commit_reference(reference,item,deferred);
        expect_true(selected && !deferred && item.atomic_expected_pdest[0]==8'h2a && item.atomic_operand[63:0]==64'h1234,
            "atomic late passive evidence did not settle frozen reference");passed("commit_atomic_passive_evidence_settled");
        test_env.rm.observer_atomic_std_checked_mask.delete(0);test_env.rm.observer_atomic_sta_pdest_valid.delete(0);
        test_env.rm.observer_atomic_sta_pdest_flat.delete(0);
        // 两条跨页PF经原后台消费：先缺WB等待，公共环境改变后再补实际并顺序完成。
        test_env.rm.ls_model=new();test_env.rm.commit_reference_by_uid.delete();test_env.rm.observer_mismatch_reported=0;
        observer=new("extra_ordered_wb");memblock_rm_readonly_api::m_dut_writeback_observer=observer;
        data.status_by_uid[0].active=0;data.status_by_uid[0].first_split_access='{default:'0};
        data.later_split_tlb_record_by_uid.delete(0);
        for(int uid=0;uid<2;uid++) begin
            data.main_table_by_uid[uid].fuType=MEMBLOCK_FUTYPE_LDU;
            data.main_table_by_uid[uid].fuOpType=MEMBLOCK_LSUOP_LD;
            data.main_table_by_uid[uid].op_class=MEMBLOCK_OP_CLASS_INT_LOAD;
            data.main_table_by_uid[uid].src_0={vpn,12'hffc};data.main_table_by_uid[uid].vaddr={vpn,12'hffc};
            data.status_by_uid[uid].exception_vec=24'h2000;
            publish_test_csr(csr);event_item=extra_commit_event(uid);test_env.rm.observer_on_commit(event_item);
        end
        expect_true(!test_env.rm.observer_process_current_commit() && test_env.rm.ls_model.current_uid==0 &&
            test_env.rm.commit_reference_by_uid.exists(1),"late older actual blocked younger capture or advanced cursor");
        passed("commit_ordered_actual_wait_preserves_younger");
        changed=new("extra_changed_context");changed.priv_dmode=1;changed.satp_mode=8;changed.satp_asid=16'h7b;
        publish_test_csr(changed);
        data.delete_live_tlb_entry_by_anchor_key(first_key,"extra environment changed");
        data.delete_live_tlb_entry_by_anchor_key(tail_key,"extra environment changed");
        data.split_observed_sample_seq=40;data.split_observed_reset_epoch=reset_v;
        for(int uid=0;uid<2;uid++) begin
            extra_publish_wb(observer,uid,24'h2000);
            reference=test_env.rm.commit_reference_by_uid[uid];
            address_frame=new();address_frame.uid=uid;address_frame.rob_key=data.status_by_uid[uid].get_rob_key();
            address_frame.dynamic_epoch=77;address_frame.issue_epoch=data.status_by_uid[uid].load_issue_epoch;
            address_frame.replay_seq=data.status_by_uid[uid].replay_seq;address_frame.transport.reset_epoch=reset_v;
            address_frame.input_sample=50;address_frame.target_sample=52;address_frame.address.sample_seq=52;
            address_frame.address_required=1;address_frame.address_captured=1;
            address_frame.address_status=memblock_backend_cycle_frame_t::CAPTURED;
            expect_true(reference.full_item.expected_vaddr=={vpn+52'd1,12'b0},
                "captured split tail PF address differs from independent next-page boundary");
            address_frame.address.vaddr={vpn+52'd1,12'b0};
            data.backend_fault_address_by_uid[uid]=address_frame;
            expect_true(test_env.rm.observer_process_current_commit() && test_env.rm.ls_model.current_uid==uid+1,
                "late actual did not resume original ordered consumer after context deletion");
            data.backend_fault_address_by_uid.delete(uid);
        end
        expect_true(test_env.rm.commit_reference_by_uid.num()==0 && test_env.rm.observer_pending_address.size()==0,
            "ordered delayed consumption leaked reference/address");passed("commit_ordered_actual_resume_without_public_pages");
        if(data.has_tlb_entry(first_key))data.delete_live_tlb_entry_by_anchor_key(first_key,"extra cleanup");
        if(data.has_tlb_entry(tail_key))data.delete_live_tlb_entry_by_anchor_key(tail_key,"extra cleanup");
        data.later_split_tlb_record_by_uid.delete(0);data.uid_tlb_record_by_uid.delete(0);data.uid_tlb_record_by_uid.delete(1);
        if(owner_present)data.uid_by_active_rob[map_key]=saved_owner;else data.uid_by_active_rob.delete(map_key);
        data.main_table_by_uid=saved_main;data.status_by_uid=saved_status;data.main_trans_num=saved_count;data.main_table_ready=saved_ready;
        data.split_observed_sample_seq=saved_split_sample;data.split_observed_reset_epoch=saved_split_reset;
        data.pma_pmp_model=saved_pmp;memblock_rm_readonly_api::m_dut_writeback_observer=saved_wb;
        test_env.rm.ls_model=saved_model;test_env.rm.dcache_errors=saved_errors;
        test_env.rm.observer_main_count=saved_rm_count;test_env.rm.observer_program_reset_epoch=saved_rm_reset;
        test_env.rm.observer_mismatch_reported=saved_mismatch;test_env.rm.observer_first_split_wait_count=0;
        mem_access_base_sequence::reset_l2_line_history();
    endfunction

    virtual task body();
        main_control_transaction saved_main[];
        status_transaction saved_status[];
        int unsigned saved_count;
        rm_ls_model_t saved_model;
        memblock_pma_pmp_model pmp;
        require_virtual_sqr();
        if(!$cast(test_env,p_sequencer.get_parent()) || test_env.rm==null)
            `uvm_fatal("VIRTUALIZATION_RM_SELFTEST","virtual sequencer parent has no RM")
        data=common_data_transaction::get();ro=memblock_rm_readonly_api::get();
        saved_main=data.main_table_by_uid;saved_status=data.status_by_uid;saved_count=data.main_trans_num;
        saved_model=test_env.rm.ls_model;test_env.rm.ls_model=new();
        data.main_trans_num=1;data.main_table_by_uid=new[1];data.status_by_uid=new[1];
        pmp=memblock_pma_pmp_model::get();pmp.reset_and_init_v2_profile();
        pmp.apply_csr_write(12'h3b0,64'h00003fffffffffff,1);pmp.apply_csr_write(12'h3a0,64'h0f,2);
        data.pma_pmp_model=pmp;
        expect_true(pmp.capture_uid_context(0,7,1,0,0,0,0,0,10),"PMP context setup failed");
        check_pmm_selection();check_address_math();check_permissions();check_production_opcodes();
        check_hlvx_pmp();check_guest_gpa();check_memory_effects();check_shared_query();check_pmm_reference();check_tagged_first_split();check_masked_public_reference();check_masked_crosspage_reference();check_masked_boundary_carry_query();check_split_shared_token();check_wb_identity();check_address_obligation();check_store_checkpoint_boundaries();check_commit_reference_decoupling();check_extra_commit_integration();
        data.uid_tlb_record_by_uid.delete(0);data.later_split_tlb_record_by_uid.delete(0);
        data.main_table_by_uid=saved_main;data.status_by_uid=saved_status;data.main_trans_num=saved_count;
        test_env.rm.ls_model=saved_model;
        `uvm_info("VIRTUALIZATION_RM_SELFTEST",$sformatf("TEST CASE PASSED checks=%0d",checks),UVM_LOW)
    endtask
endclass
`endif
