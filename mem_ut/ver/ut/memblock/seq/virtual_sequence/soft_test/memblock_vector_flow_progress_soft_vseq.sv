`ifndef MEMBLOCK_VECTOR_FLOW_PROGRESS_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_FLOW_PROGRESS_SOFT_VSEQ__SV
// 软件fixture人工构造诊断raw，验证真实adapter入口；不构成DUT完成证据。
class soft_test_vector_flow_progress_sequence extends soft_test_vector_issue_sequence;
    `uvm_object_utils(soft_test_vector_flow_progress_sequence)
    dispatch_monitor_event_adapter adapter;
    memblock_sync_pkg::dispatch_raw_vec_flow_t allocation,flow;
    function new(string name="soft_test_vector_flow_progress_sequence");super.new(name);endfunction
    function void fixture();
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        reset_fixture();tr=install(0);route_members(0);
        item=data.vector_unordered_issue_q[0];
        require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"flow issue reservation");
        accept_item(item,0,10);
        adapter=dispatch_monitor_event_adapter::type_id::create("flow_adapter");
        allocation='{default:'0};allocation.allocation=1;allocation.slot=4;allocation.generation=1;
        allocation.allocation_sample=11;allocation.sample_seq=11;allocation.flow_budget=2;
        allocation.rob_flag=0;allocation.rob_value=0;allocation.uop_idx=0;
        allocation.pdest=tr.vec_table.uop[0].pdest;
        allocation.sample_flush_epoch=data.vec_runtime_table[0].activation_flush_epoch;
        allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;
        flow=allocation;flow.allocation=0;flow.sample_seq=13;flow.mask=15;flow.vaddr=64'h80001000;
    endfunction
    // 人工输入与反馈分开构造：只用于软件夹具，不根据待测反馈自动补凭据。
    function void input_request(input bit [63:0] address,input bit [7:0] element,
        input bit [15:0] mask_value,input bit [7:0] inside_index=0,
        input bit [3:0] offset=0,input bit [2:0] aligned=0);
        memblock_sync_pkg::dispatch_raw_vec_flow_t request;
        request=allocation;request.allocation=0;request.request_receipt=1;
        request.sample_seq=allocation.allocation_sample+1;
        request.vaddr=address;request.elem_idx=element;request.elem_inside=inside_index;
        request.mask=mask_value;request.reg_offset=offset;request.aligned_type=aligned;
        adapter.apply_vector_flow_progress_raw(request);
    endfunction
    // 使用实际monitor的生产生命周期方法验证等待锚点期间清raw的边界，不驱动RTL。
    function void check_monitor_lifecycle();
        vector_merge_observer_pkg::vector_merge_observer_monitor mon;
        uvm_component component;
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$],raw;
        memblock_sync_pkg::dispatch_raw_vec_merge_t pending_merge[$];
        longint unsigned version,watermark;
        component=uvm_root::get().find("uvm_test_top.env.u_vector_merge_observer.mon");
        require($cast(mon,component),"actual merge monitor unavailable");
        require(!mon.cfg.capture_enabled,"software fixture must not interleave active DUT observation");
        memblock_sync_pkg::clear_raw_monitor_queues();
        require(mon.begin_flow_observation(1),"monitor failed to accept initial capture");
        mon.slot_valid[4]=1;
        require(!mon.begin_flow_observation(0) && !mon.slot_valid[4],
                "disabled capture/local reset retained old slot");
        require(mon.begin_flow_observation(1) && !mon.slot_valid[4],
                "capture restart guessed existing slot owner");
        raw='{default:'0};raw.allocation=1;raw.slot=4;raw.generation=1;
        raw.observation_version=memblock_sync_pkg::vector_flow_observation_version;
        pending.push_back(raw);version=raw.observation_version;
        watermark=memblock_sync_pkg::vector_merge_capture_sample;
        memblock_sync_pkg::clear_raw_monitor_queues(); // begin与publish之间，等价于等待anchor时清raw。
        require(!mon.publish_flow_observation(version,1,100,pending,pending_merge),
                "monitor published pending captured before raw reset");
        require(memblock_sync_pkg::raw_vec_flow_q.size()==0 && !mon.slot_valid[4] &&
                memblock_sync_pkg::vector_merge_capture_sample==watermark,
                "old pending changed raw queue, owner or watermark");
        require(mon.begin_flow_observation(1),"monitor failed after version change");
        pending[0].observation_version=memblock_sync_pkg::vector_flow_observation_version;
        version=pending[0].observation_version;
        require(mon.publish_flow_observation(version,1,101,pending,pending_merge),
                "new allocation rejected after observation reset");
        require(mon.slot_valid[4] && mon.slot_owner[4].allocation_sample==101 &&
                memblock_sync_pkg::raw_vec_flow_q.size()==1,"new allocation binding not published");
        pending[0]=mon.slot_owner[4];pending[0].allocation=0;
        require(mon.publish_flow_observation(version,1,102,pending,pending_merge),
                "new flow rejected after observation reset");
        require(memblock_sync_pkg::raw_vec_flow_q.size()==2 &&
                !memblock_sync_pkg::raw_vec_flow_q[1].allocation &&
                memblock_sync_pkg::raw_vec_flow_q[1].allocation_sample==101,
                "new flow lost allocation identity");
        watermark=memblock_sync_pkg::vector_merge_capture_sample;
        require(!mon.publish_flow_observation(version,0,103,pending,pending_merge) &&
                !mon.slot_valid[4] && memblock_sync_pkg::raw_vec_flow_q.size()==2 &&
                memblock_sync_pkg::vector_merge_capture_sample==watermark,
                "capture/reset stop during anchor wait published pending");
        void'(mon.begin_flow_observation(0));
        memblock_sync_pkg::clear_raw_monitor_queues();
    endfunction
    // 软件用例复用生产四态decoder和原发布/adapter，输入与反馈分别构造。
    function void check_request_receipt_identity();
        vector_merge_observer_pkg::vector_merge_observer_monitor mon;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_request_sample_t request;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_feedback_sample_t feedback;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_allocation_sample_t alloc_sample;
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_sample_t mab;
        vector_merge_observer_pkg::vector_merge_observer_monitor::vector_mab_owner_sample_t admissions[3];
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$],raw;
        memblock_sync_pkg::dispatch_raw_vec_merge_t merges[$];
        memblock_vector_runtime rt;
        uvm_component component;
        longint unsigned version,validity;
        component=uvm_root::get().find("uvm_test_top.env.u_vector_merge_observer.mon");
        require($cast(mon,component) && !mon.cfg.capture_enabled,"receipt requires idle production observer");
        for(int unsigned scenario=0;scenario<30;scenario++) begin
            fixture();rt=data.vec_runtime_table[0];pending.delete();merges.delete();
            void'(mon.begin_flow_observation(0));require(mon.begin_flow_observation(1),"receipt capture start");
            alloc_sample='0;alloc_sample.valid=1;alloc_sample.ready=1;alloc_sample.response_valid=1;
            alloc_sample.slot=4;alloc_sample.pdest=allocation.pdest;alloc_sample.budget=2;
            mon.decode_load_allocation(alloc_sample,pending);version=mon.observed_version;
            require(mon.publish_flow_observation(version,1,11,pending,merges),"receipt allocation publish");
            allocation=mon.slot_owner[4];
            while(memblock_sync_pkg::raw_vec_flow_q.size()!=0)
                adapter.apply_vector_flow_progress_raw(memblock_sync_pkg::raw_vec_flow_q.pop_front());
            pending.delete();
            request='0;request.valid=1;request.ready=1;request.slot=4;request.pdest=allocation.pdest;
            request.vaddr=64'h19efda917;request.elem_idx=3;request.elem_inside=1;
            request.mask=16'h7f80;request.reg_offset=7;request.aligned_type=3;
            mon.decode_load_request_receipt(request,pending);
            require(mon.publish_flow_observation(version,1,12,pending,merges),"receipt input publish");
            while(memblock_sync_pkg::raw_vec_flow_q.size()!=0)
                adapter.apply_vector_flow_progress_raw(memblock_sync_pkg::raw_vec_flow_q.pop_front());
            require(rt.load_request_receipt_count[0]==1 && rt.completed_load_flow_count==0,
                    "input receipt changed FLOW progress or was lost");
            pending.delete();feedback='0;feedback.valid=1;feedback.slot=4;
            feedback.vaddr=64'h19efda8ff;feedback.elem_idx=3;feedback.elem_inside=1;
            feedback.mask=16'h7f80;feedback.reg_offset=7;feedback.aligned_type=3;
            validity=memblock_sync_pkg::vector_external_validity_version;
            case(scenario)
                0:begin end // 目标fastReplay的正常FLOW：原始反馈VA不同，真实输入不变。
                1:begin // MISS真实alignedType=3，然后FLOW仍引用原输入，不需要第二次输入fire。
                    feedback.external_miss=1;feedback.isvec=1;feedback.handled=1;feedback.cause=1;
                    feedback.mshr=3;feedback.paddr=48'h80001000;
                    mon.mshr_owner[3]='{valid:1,line_addr:48'h80001000,generation:3,allocation_sample:11};
                end
                2:feedback.mask^=16'h1;
                3:feedback.reg_offset=0; // 普通口不允许MAB规则。
                4:feedback.aligned_type=2;
                5:feedback.elem_inside=2;
                6:feedback.elem_idx=4;
                7:begin request.vaddr[0]=1'bx;mon.decode_load_request_receipt(request,pending);end
                8:begin request.vaddr[0]=1'bz;mon.decode_load_request_receipt(request,pending);end
                9:begin request.valid=1'bx;mon.decode_load_request_receipt(request,pending);end
                10:begin request.ready=1'bz;mon.decode_load_request_receipt(request,pending);end
                11:begin request.slot='x;mon.decode_load_request_receipt(request,pending);end
                12:feedback.elem_idx[0]=1'bx;
                13:feedback.valid=1'bz;
                14:begin alloc_sample.budget='x;mon.decode_load_allocation(alloc_sample,pending);end
                15:begin alloc_sample.slot='z;mon.decode_load_allocation(alloc_sample,pending);end
                16:mon.decode_load_request_receipt(request,pending); // 完全相同的第二次fire仍是歧义。
                17:begin request.vaddr++;mon.decode_load_request_receipt(request,pending);end
                18:begin // 真实MAB admission后到收尾，has_miss为0仍可按真实来源验证offset0。
                    mab='0;foreach(admissions[i]) admissions[i]='0;
                    admissions[0].valid=1;admissions[0].ready=1;admissions[0].isvec=1;
                    admissions[0].slot=4;admissions[0].pdest=allocation.pdest;
                    admissions[0].elem_idx=3;admissions[0].elem_inside=1;
                    admissions[0].vaddr=50'h19efda917;admissions[0].fullva=64'h19efda917;
                    mon.observe_vector_mab(mab,admissions);
                    mab.owner=admissions[0];mab.state=5;foreach(admissions[i]) admissions[i]='0;
                    mon.observe_vector_mab(mab,admissions);
                    feedback.from_mab=1;feedback.reg_offset=0;feedback.vaddr=64'h19efda917;
                end
                19:begin feedback.from_mab=1;feedback.reg_offset=0;feedback.vaddr=64'h19efda917;end
                20:begin request.valid=0;request.vaddr='x;mon.decode_load_request_receipt(request,pending);end
                21:begin request.ready=0;request.slot='x;mon.decode_load_request_receipt(request,pending);end
                22:begin // 明确MAB分片不成为普通MISS；普通FLOW随后仍可以完成。
                    raw=allocation;feedback.external_miss=1;feedback.isvec=1;feedback.handled=1;
                    feedback.cause=1;feedback.from_mab=1;mon.decode_load_feedback(feedback,pending);
                    require(pending.size()==0,"MAB fragment entered ordinary MISS receipt path");
                    feedback.external_miss=0;feedback.isvec=0;feedback.handled=0;feedback.cause=0;feedback.from_mab=0;
                end
                23:begin // raw版本切换不能让旧凭据复活。
                    memblock_sync_pkg::clear_raw_monitor_queues();void'(mon.begin_flow_observation(1));
                end
                24:begin void'(mon.begin_flow_observation(0));void'(mon.begin_flow_observation(1));end
                25:begin request.rob_value=1;mon.decode_load_request_receipt(request,pending);end
                26:begin request.pdest++;mon.decode_load_request_receipt(request,pending);end
                27:begin request.elem_idx[0]=1'bx;mon.decode_load_request_receipt(request,pending);end
                28:feedback.mask[0]=1'bz;
                29:begin alloc_sample.valid=1'bx;mon.decode_load_allocation(alloc_sample,pending);end
            endcase
            mon.decode_load_feedback(feedback,pending);
            if(scenario==23) begin
                require(!mon.publish_flow_observation(version,1,13,pending,merges),"old version published receipt");
            end else begin
                require(mon.publish_flow_observation(version,1,13,pending,merges),"receipt feedback publication");
                while(memblock_sync_pkg::raw_vec_flow_q.size()!=0)
                    adapter.apply_vector_flow_progress_raw(memblock_sync_pkg::raw_vec_flow_q.pop_front());
            end
            if(scenario==1) begin
                require(rt.completed_load_flow_count==0 && rt.external_dependencies.num()==1,
                        "MISS counted completion or lost actual alignedType");
                feedback.external_miss=0;feedback.isvec=0;feedback.handled=0;feedback.cause=0;
                feedback.mshr=0;feedback.paddr=0;pending.delete();
                mon.decode_load_feedback(feedback,pending);
                require(mon.publish_flow_observation(version,1,14,pending,merges),"receipt FLOW after MISS publish");
                while(memblock_sync_pkg::raw_vec_flow_q.size()!=0)
                    adapter.apply_vector_flow_progress_raw(memblock_sync_pkg::raw_vec_flow_q.pop_front());
            end
            if(scenario==0 || scenario==1 || scenario==18 || scenario==20 || scenario==21 || scenario==22) begin
                require(rt.completed_load_flow_count==1 && rt.external_dependencies.num()==1 &&
                    rt.external_dependencies.exists("0:19efda917:3:1:7f80:7"),"real request address did not normalize flow identity");
                require(rt.last_completed_load_flow[0].request_sample==12 &&
                    rt.last_completed_load_flow[0].vaddr==64'h19efda917,"lost exact original request receipt");
                if(scenario==0) require(rt.last_completed_load_flow[0].feedback_vaddr==64'h19efda8ff,
                    "normalization discarded original reported fullva");
                if(scenario==18) require(rt.last_completed_load_flow[0].feedback_reg_offset==0 &&
                    rt.last_completed_load_flow[0].reg_offset==7,"MAB offset normalization lost raw field");
            end else begin
                require(rt.completed_load_flow_count==0,"invalid receipt/feedback counted progress");
                if(scenario!=23 && scenario!=24)
                    require(rt.external_diagnostic_invalid[0] && !rt.external_cache_valid,
                        "invalid identity did not persistently poison diagnostics");
            end
            if(scenario>=7 && scenario<=15)
                require(memblock_sync_pkg::vector_external_validity_version>validity,
                    "unknown identity retained cached physical observation eligibility");
            void'(mon.begin_flow_observation(0));
        end
        // 同冻结组两lane分配／未知的顺序及预检查先撤slot，不得复活或漏poison。
        for(int unsigned mode=0;mode<5;mode++) begin
            fixture();rt=data.vec_runtime_table[0];pending.delete();merges.delete();
            void'(mon.begin_flow_observation(0));void'(mon.begin_flow_observation(1));
            alloc_sample='0;alloc_sample.valid=1;alloc_sample.ready=1;alloc_sample.response_valid=1;
            alloc_sample.slot=4;alloc_sample.pdest=allocation.pdest;alloc_sample.budget=2;
            if(mode>=2) begin
                mon.decode_load_allocation(alloc_sample,pending);
                require(mon.publish_flow_observation(mon.observed_version,1,11,pending,merges),"prior alloc publish");
                while(memblock_sync_pkg::raw_vec_flow_q.size()!=0)
                    adapter.apply_vector_flow_progress_raw(memblock_sync_pkg::raw_vec_flow_q.pop_front());
                pending.delete();void'(mon.begin_flow_observation(1));
            end
            if(mode==0 || mode==2) mon.decode_load_allocation(alloc_sample,pending);
            if(mode==4) begin
                mon.observe_load_merge_slot(4,1,0,8'bx,allocation.pdest,0,0,pending);
            end else begin
                alloc_sample.slot='x;mon.decode_load_allocation(alloc_sample,pending);
            end
            if(mode==1 || mode==3) begin
                alloc_sample.slot=4;mon.decode_load_allocation(alloc_sample,pending);
            end
            require(mon.publish_flow_observation(mon.observed_version,1,13,pending,merges),"revoked frozen group publish");
            while(memblock_sync_pkg::raw_vec_flow_q.size()!=0)
                adapter.apply_vector_flow_progress_raw(memblock_sync_pkg::raw_vec_flow_q.pop_front());
            require(!mon.slot_valid[4] && rt.external_diagnostic_invalid[0] && !rt.external_cache_valid,
                "same-group ALLOC or precheck unknown revived diagnostic permission");
            void'(mon.begin_flow_observation(0));
        end
        // 固定预算边界：31份输入不产生完成，第32份必须poison而不增长map。
        fixture();rt=data.vec_runtime_table[0];allocation.flow_budget=31;
        adapter.apply_vector_flow_progress_raw(allocation);
        for(int unsigned i=0;i<31;i++) input_request(64'h80002000+i*8,8'(i),16'hff);
        require(rt.load_request_receipts.num()==31 && rt.load_request_receipt_count[0]==31 &&
            rt.completed_load_flow_count==0 && !rt.external_diagnostic_invalid[0],"receipt31 boundary or request progress invalid");
        input_request(64'h80002100,31,16'hff);
        require(rt.load_request_receipts.num()==31 && rt.external_diagnostic_invalid[0],"receipt32 overflow accepted");
        // 完成反馈先于／同拍请求以及没有输入凭据均不能给诊断进展。
        for(int unsigned i=0;i<3;i++) begin
            fixture();rt=data.vec_runtime_table[0];adapter.apply_vector_flow_progress_raw(allocation);
            if(i!=2) input_request(64'h80001000,0,15);
            if(i==1) begin
                // ALLOC11 < feedback12 < receipt13，确实进入关联失败分支。
                rt.load_request_receipts["0:0:0"].sample_seq=13;
            end
            flow.sample_seq=(i==2)?13:12;
            adapter.apply_vector_flow_progress_raw(flow);
            require(rt.completed_load_flow_count==0,"early or missing request counted progress");
            require(rt.external_diagnostic_invalid[0],"failed receipt relation did not poison");
        end
        reset_fixture();
    endfunction

    // 抽象职责：软件人工四态输入验证空槽预检查和同组ALLOC，不驱动DUT或制造真实完成。
    function void check_empty_slot_reallocation();
        vector_merge_observer_pkg::vector_merge_observer_monitor mon;
        vector_merge_observer_pkg::vector_merge_observer_monitor::load_allocation_sample_t alloc_sample;
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$];
        memblock_sync_pkg::dispatch_raw_vec_merge_t merges[$];
        memblock_vector_runtime rt;
        memblock_sync_pkg::vector_external_a_t empty_a;
        memblock_sync_pkg::vector_merge_validity_t old_public;
        uvm_component component;
        logic occupied_bit,owner_flag;
        logic [7:0] owner_value,owner_pdest;
        logic [6:0] owner_uop;
        component=uvm_root::get().find("uvm_test_top.env.u_vector_merge_observer.mon");
        require($cast(mon,component) && !mon.cfg.capture_enabled,"empty slot requires idle observer");
        empty_a='0;
        for(int unsigned mode=0;mode<9;mode++) begin
            fixture();rt=data.vec_runtime_table[0];pending.delete();merges.delete();
            void'(mon.begin_flow_observation(0));require(mon.begin_flow_observation(1),"empty slot begin");
            alloc_sample='0;alloc_sample.valid=1;alloc_sample.ready=1;alloc_sample.response_valid=1;
            alloc_sample.slot=4;alloc_sample.pdest=allocation.pdest;alloc_sample.budget=2;
            // 先通过正式分配入口建立旧代，空槽观测必须立即撤旧slot/旧public资格。
            mon.decode_load_allocation(alloc_sample,pending);
            require(mon.publish_flow_observation(mon.observed_version,1,11,pending,merges),"old empty-slot alloc");
            while(memblock_sync_pkg::raw_vec_flow_q.size()!=0)
                adapter.apply_vector_flow_progress_raw(memblock_sync_pkg::raw_vec_flow_q.pop_front());
            // 正式摘要发布后才证明旧public曾有效，避免初始0被误计为撤销覆盖。
            mon.publish_external_dependencies(11,empty_a);
            old_public=memblock_sync_pkg::vector_merge_validity[4];
            require(mon.slot_valid[4] && old_public.valid && old_public.rob_flag==allocation.rob_flag &&
                old_public.rob_value==allocation.rob_value && old_public.pdest==allocation.pdest &&
                old_public.uop_idx==allocation.uop_idx && old_public.allocation_sample==11 &&
                old_public.generation==mon.slot_owner[4].generation &&
                old_public.generation==rt.load_flow_allocation[0].allocation.generation,
                "old public identity never formally published");
            pending.delete();void'(mon.begin_flow_observation(1));
            occupied_bit=0;owner_flag='x;owner_value='x;owner_pdest='x;owner_uop='x;
            case(mode)
                1:begin owner_flag='z;owner_value='z;owner_pdest='z;owner_uop='z;end
                2:begin owner_flag=0;owner_value=0;owner_pdest=allocation.pdest;owner_uop='z;end
                3:occupied_bit='x;
                4:occupied_bit='z;
                5:occupied_bit=1;
                6:begin occupied_bit=1;owner_flag=0;owner_value=0;owner_pdest='z;owner_uop=0;end
                7:begin // 真正未知分配先锁组，随后空槽不得清锁。
                    alloc_sample.slot='x;mon.decode_load_allocation(alloc_sample,pending);alloc_sample.slot=4;
                end
                8:begin // 同组已知分配后再遇有效未知身份，后续空槽不得复活。
                    mon.decode_load_allocation(alloc_sample,pending);
                    mon.observe_load_merge_slot(4,1,0,8'bx,allocation.pdest,0,0,pending);
                end
            endcase
            mon.observe_load_merge_slot(4,occupied_bit,owner_flag,owner_value,owner_pdest,owner_uop,0,pending);
            // 锚点前由revoked撤资格；公开摘要在下一正式发布时更新，不能要求即时清public。
            require(!mon.slot_valid[4] && memblock_sync_pkg::vector_diag_merge_revoked[4],
                "empty or unknown slot retained immediate permission");
            mon.publish_external_dependencies(12,empty_a);
            require(!memblock_sync_pkg::vector_merge_validity[4].valid &&
                memblock_sync_pkg::vector_diag_merge_revoked[4],
                "formally published old public identity not revoked");
            mon.decode_load_allocation(alloc_sample,pending);
            require(mon.publish_flow_observation(mon.observed_version,1,13,pending,merges),"empty-slot new publish");
            while(memblock_sync_pkg::raw_vec_flow_q.size()!=0)
                adapter.apply_vector_flow_progress_raw(memblock_sync_pkg::raw_vec_flow_q.pop_front());
            if(mode<3) begin
                require(mon.slot_valid[4] && rt.load_flow_allocation[0].valid &&
                    rt.load_flow_allocation[0].allocation.allocation_sample==13 &&
                    rt.load_flow_budget_valid[0] && rt.load_flow_budget[0]==2 &&
                    !rt.external_diagnostic_invalid[0],"inactive X/Z poisoned new same-group allocation");
                allocation=rt.load_flow_allocation[0].allocation;
                input_request(64'h80001000,0,15);
                flow=allocation;flow.allocation=0;flow.sample_seq=15;flow.mask=15;flow.vaddr=64'h80001000;
                adapter.apply_vector_flow_progress_raw(flow);
                require(rt.completed_load_flow_count==1 && !rt.external_diagnostic_invalid[0],
                    "recovered allocation cannot accept independent request/FLOW");
            end else require(!mon.slot_valid[4] && rt.external_diagnostic_invalid[0] &&
                mon.request_group_revoked[4],"true unknown revived through inactive slot");
            `uvm_info("VEC_EMPTY_SLOT_PUBLIC_CASE",
                $sformatf("case=%0d old_valid=1 immediate_revoked=1 published_valid=0 PASS; software-only",mode),UVM_LOW)
            `uvm_info("VEC_EMPTY_SLOT_CASE",$sformatf("case=%0d PASS; software-only",mode),UVM_LOW)
            void'(mon.begin_flow_observation(0));
        end
        reset_fixture();
    endfunction

    virtual task body();
        memblock_sync_pkg::dispatch_raw_vec_flow_t invalid;
        seq_csr_common::init();data=common_data_transaction::get();ctrl=lsq_ctrl_model::get();
        scheduler=memblock_vector_issue_scheduler::type_id::create("flow_scheduler");
        fixture();adapter.apply_vector_flow_progress_raw(flow);
        require(data.vec_runtime_table[0].completed_load_flow_count==0,"FLOW without ALLOC counted");
        adapter.apply_vector_flow_progress_raw(allocation);
        input_request(64'h80001000,0,15);adapter.apply_vector_flow_progress_raw(flow);
        adapter.apply_vector_flow_progress_raw(flow);
        require(data.vec_runtime_table[0].completed_load_flow_count==1,"unique flow/dedup failed");
        // 预算尚有余量时跨代次保留同一个flow键，避免用预算耗尽掩盖去重缺陷。
        allocation.generation++;allocation.allocation_sample=13;allocation.sample_seq=13;
        allocation.flow_budget=31;adapter.apply_vector_flow_progress_raw(allocation);
        flow.generation=allocation.generation;flow.allocation_sample=13;flow.sample_seq=15;
        input_request(64'h80001000,0,15);adapter.apply_vector_flow_progress_raw(flow);
        require(data.vec_runtime_table[0].completed_load_flow_count==1 &&
                data.vec_runtime_table[0].completed_load_flow_keys.num()==1 &&
                data.vec_runtime_table[0].load_flow_budget[0]==2,
                "same flow counted twice across generation before budget exhausted");
        invalid=flow;invalid.generation++;invalid.vaddr+=8;adapter.apply_vector_flow_progress_raw(invalid);
        invalid=flow;invalid.pdest++;adapter.apply_vector_flow_progress_raw(invalid);
        invalid=flow;invalid.sample_seq=9;adapter.apply_vector_flow_progress_raw(invalid);
        require(data.vec_runtime_table[0].completed_load_flow_count==1,"wrong allocation/pdest/sample counted");
        for(int unsigned i=1;i<100;i++) begin
            flow.vaddr+=8;flow.mask=i;flow.elem_idx=8'(i);
            input_request(64'h80001000+i*8,8'(i),16'(i));adapter.apply_vector_flow_progress_raw(flow);
        end
        require(data.vec_runtime_table[0].completed_load_flow_count==2 &&
                data.vec_runtime_table[0].completed_load_flow_keys.num()==2,"flow budget or storage unbounded");
        allocation.generation++;allocation.sample_seq=allocation.allocation_sample+1;
        allocation.allocation_sample=allocation.sample_seq;allocation.flow_budget=31;
        adapter.apply_vector_flow_progress_raw(allocation);
        flow.generation=allocation.generation;flow.allocation_sample=allocation.allocation_sample;
        flow.sample_seq=allocation.sample_seq+2;flow.vaddr+=8;
        adapter.apply_vector_flow_progress_raw(flow);
        require(data.vec_runtime_table[0].load_flow_budget[0]==2 &&
                data.vec_runtime_table[0].completed_load_flow_count==2,"reallocation replenished flow budget");
        // 干净实例先完成两笔，再新ALLOC→新receipt→新FLOW，原联合预算必须拒绝第三键。
        fixture();adapter.apply_vector_flow_progress_raw(allocation);
        input_request(64'h80001000,0,15);input_request(64'h80001008,1,15);
        adapter.apply_vector_flow_progress_raw(flow);flow.elem_idx=1;flow.vaddr=64'h80001008;
        adapter.apply_vector_flow_progress_raw(flow);
        require(data.vec_runtime_table[0].completed_load_flow_count==2 &&
            !data.vec_runtime_table[0].external_diagnostic_invalid[0],"clean completion budget fixture failed");
        allocation.generation++;allocation.sample_seq=14;allocation.allocation_sample=14;allocation.flow_budget=31;
        adapter.apply_vector_flow_progress_raw(allocation);input_request(64'h80001010,2,15);
        flow.generation=allocation.generation;flow.allocation_sample=14;flow.sample_seq=16;
        flow.elem_idx=2;flow.vaddr=64'h80001010;adapter.apply_vector_flow_progress_raw(flow);
        require(data.vec_runtime_table[0].load_request_receipt_count[0]==1 &&
            data.vec_runtime_table[0].load_flow_budget[0]==2 && data.vec_runtime_table[0].completed_load_flow_count==2 &&
            data.vec_runtime_table[0].external_diagnostic_invalid[0] &&
            data.vec_runtime_table[0].external_dependencies.num()==2 &&
            !data.vec_runtime_table[0].external_dependencies.exists("0:80001010:2:0:f:0"),
            "new actual FLOW bypassed original fixed diagnostic/completion budget");
        fixture();adapter.apply_vector_flow_progress_raw(allocation);
        memblock_sync_pkg::clear_raw_monitor_queues();adapter.apply_vector_flow_progress_raw(flow);
        require(data.vec_runtime_table[0].completed_load_flow_count==0,"raw reset accepted old event");
        fixture();adapter.apply_vector_flow_progress_raw(allocation);
        data.vec_runtime_table[0].canceled=1;adapter.apply_vector_flow_progress_raw(flow);
        require(data.vec_runtime_table[0].completed_load_flow_count==0,"canceled runtime counted flow");
        fixture();adapter.apply_vector_flow_progress_raw(allocation);
        data.vec_runtime_table[0].dynamic_epoch++;adapter.apply_vector_flow_progress_raw(flow);
        require(data.vec_runtime_table[0].completed_load_flow_count==0,"stale epoch counted flow");
        reset_fixture();
        check_monitor_lifecycle();check_request_receipt_identity();check_empty_slot_reallocation();
        `uvm_info("VEC_FLOW_SOFT_PASS",$sformatf("%0d assertions PASS; software-only",checks),UVM_LOW)
    endtask
endclass
class memblock_vector_flow_progress_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_flow_progress_soft_vseq)
    function new(string name="memblock_vector_flow_progress_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_vector_flow_progress_sequence seq;
        seq=soft_test_vector_flow_progress_sequence::type_id::create("flow_soft");seq.start(null);
    endtask
endclass
`endif
