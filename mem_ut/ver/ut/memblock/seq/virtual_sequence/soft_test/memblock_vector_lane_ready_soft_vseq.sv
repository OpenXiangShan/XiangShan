`ifndef MEMBLOCK_VECTOR_LANE_READY_SOFT_VSEQ__SV
`define MEMBLOCK_VECTOR_LANE_READY_SOFT_VSEQ__SV
// 仅软件专项捕获严格预期的一次ready超时；真实DUT回归不安装此catcher。
class vector_lane_ready_expected_fatal extends uvm_report_catcher;
    int unsigned expected,caught;
    function new(string name="vector_lane_ready_expected_fatal");super.new(name);endfunction
    virtual function action_e catch();
        if(expected!=0 && get_severity()==UVM_FATAL && get_id()=="VEC_ISSUE" &&
           uvm_is_match("vector lane * ready timeout after * cycles",get_message())) begin
            expected--;caught++;return CAUGHT;
        end
        return THROW;
    endfunction
endclass
// 抽象职责：人工输入实际observer decoder/发布入口，再走adapter、派生hook和真实driver计数。
// 不向DUT驱动/伪造握手；本专项PASS只验证软件诊断合同，原seed另行带波形验收。
class soft_test_vector_lane_ready_sequence extends soft_test_vector_flow_progress_sequence;
    `uvm_object_utils(soft_test_vector_lane_ready_sequence)
    vector_merge_observer_pkg::vector_merge_observer_monitor mon;
    vecissue_agent_agent_driver drv;
    memblock_vector_dispatch_xaction held;
    vector_lane_ready_expected_fatal errors;
    vector_merge_observer_pkg::vector_merge_observer_monitor::lane_blocker_sample_t sample;
    memblock_sync_pkg::vector_lane_blocker_t captured[2];
    longint unsigned tick;
    int unsigned age;
    function new(string name="soft_test_vector_lane_ready_sequence");super.new(name);endfunction
    function void publish_group(input longint unsigned at_sample);
        memblock_sync_pkg::vector_external_a_t empty_a;
        empty_a='0;
        mon.publish_external_dependencies(at_sample,empty_a);
        mon.publish_lane_blockers(captured,at_sample);
        mon.finish_external_publication(at_sample);
        tick=at_sample;
    endfunction
    // 独立的软件输入刺激：由夹具显式给出VA及元素字段，不从待测反馈反推凭据。
    function void given_request(input memblock_sync_pkg::dispatch_raw_vec_flow_t owner,
        input bit [63:0] address,input bit [7:0] element,input bit [7:0] inside_index,
        input bit [15:0] request_mask,input bit [3:0] offset=0,input bit [2:0] aligned=0);
        memblock_sync_pkg::dispatch_raw_vec_flow_t request;
        request=owner;request.allocation=0;request.external_miss=0;request.handled_by_mshr=0;
        request.request_receipt=1;request.invalid_observation=0;request.from_mab=0;
        request.sample_seq=owner.allocation_sample+1;
        request.vaddr=address;request.elem_idx=element;request.elem_inside=inside_index;
        request.mask=request_mask;request.reg_offset=offset;request.aligned_type=aligned;
        send_raw(request);
    endfunction
    function void send_raw(input memblock_sync_pkg::dispatch_raw_vec_flow_t raw,input bit consume=1);
        memblock_sync_pkg::dispatch_raw_vec_flow_t pending[$];
        memblock_sync_pkg::dispatch_raw_vec_merge_t merges[$];
        pending.push_back(raw);
        require(mon.publish_flow_observation(raw.observation_version,1,raw.sample_seq,pending,merges),"raw publish rejected");
        if(consume) adapter.service_vector_flow_progress();
    endfunction
    function void lane_fixture(input bit two_data=0);
        main_control_transaction tr;
        memblock_vec_issue_item_t item;
        fixture(); // 原正式软件资源/真实fire模拟入口，DATA0 lane0，sample10。
        if(two_data) begin
            reset_fixture();tr=install(0,MEMBLOCK_VEC_FORM_NORMAL,0,1,8);route_members(0);
            item=data.vector_unordered_issue_q[0];
            require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"two-DATA reservation0");
            accept_item(item,0,10);item=data.vector_unordered_issue_q[0];
            require(data.reserve_vector_issue(item,0,ctrl.lq_deq_ptr,1),"two-DATA reservation1");
            accept_item(item,0,10);
            adapter=dispatch_monitor_event_adapter::type_id::create("two_data_adapter");
            allocation='{default:'0};allocation.allocation=1;allocation.slot=4;allocation.generation=1;
            allocation.allocation_sample=11;allocation.sample_seq=11;allocation.flow_budget=8;
            allocation.pdest=tr.vec_table.uop[0].pdest;
            allocation.sample_flush_epoch=data.vec_runtime_table[0].activation_flush_epoch;
            allocation.observation_version=memblock_sync_pkg::vector_flow_observation_version;
            flow=allocation;flow.allocation=0;flow.sample_seq=12;flow.mask=15;flow.vaddr=64'h80001000;
        end
        tr=install(1);route_members(1);
        held=memblock_vector_dispatch_xaction::type_id::create("held_lane_ready");
        held.item_by_lane[0]=data.vector_unordered_issue_q[$];held.occupied[0]=1;
        held.memblock_dispatch_ready_timeout=5000;
        require(held.item_by_lane[0].uid==1,"held fixture UID");
        require(mon.begin_flow_observation(1),"capture begin");
        foreach(mon.slot_valid[i]) mon.slot_valid[i]=0;
        allocation.flow_budget=8;flow.flow_budget=8;
        allocation.allocation_sample=10;allocation.sample_seq=10;
        flow.allocation_sample=10;flow.sample_seq=12;
        send_raw(allocation);
        given_request(allocation,64'h80001000,0,0,15);
        given_request(allocation,64'h80001008,1,0,15);
        sample='0;sample.allocated=1;sample.pipe_valid=1;sample.pipe_ready=0;sample.buffer_ready=0;
        sample.rob_flag=allocation.rob_flag;sample.rob_value=allocation.rob_value;
        sample.pdest=allocation.pdest;sample.uop_idx=allocation.uop_idx;sample.slot=allocation.slot;
        sample.held_valid=1;sample.held_ready=0;sample.held_rob_value=1;
        captured[1]='0;mon.decode_lane_blocker(sample,0,captured[0]);
        require(captured[0].valid,"real decoder rejected valid blocker");
        publish_group(11);age=0;errors.expected=0;
    endfunction
    function void settle(input bit pending=1,input int unsigned lane=0);
        drv.settle_dispatch_lane_wait(held,lane,pending,tick,age,0);
    endfunction
    function void expect_boundary(input string message);
        int unsigned before_count;
        before_count=errors.caught;age=4999;errors.expected=1;
        if(!memblock_sync_pkg::vector_external_capture_valid)
            require(!memblock_sync_pkg::vector_lane_capture_current(tick),"package getter accepted invalid capture");
        settle();
        require(age==5000 && errors.expected==0 && errors.caught==before_count+1,
            $sformatf("%s age=%0d expected=%0d caught=%0d before=%0d capture_valid=%0d",message,age,errors.expected,errors.caught,before_count,memblock_sync_pkg::vector_external_capture_valid));
    endfunction
    virtual task body();
        uvm_component component;
        vecissue_agent_agent_xaction base_item;
        memblock_sync_pkg::dispatch_raw_vec_flow_t changed;
        memblock_sync_pkg::vector_lane_blocker_t old_capture;
        vector_merge_observer_pkg::vector_merge_observer_monitor::lane_blocker_sample_t bad;
        seq_csr_common::init();data=common_data_transaction::get();ctrl=lsq_ctrl_model::get();
        scheduler=memblock_vector_issue_scheduler::type_id::create("lane_ready_scheduler");
        component=uvm_root::get().find("uvm_test_top.env.u_vector_merge_observer.mon");
        require($cast(mon,component) && !mon.cfg.capture_enabled,"actual passive monitor required");
        component=uvm_root::get().find("uvm_test_top.env.u_vecissue_agent_agent.drv");
        require($cast(drv,component),"actual driver required");
        errors=new();uvm_report_cb::add(null,errors);

        lane_fixture();settle();require(age==1,"first sight granted renewal");
        age=4999;send_raw(flow);publish_group(12);settle();
        require(age==0 && held.lane_blocker_renewals[0]==1,"unique matching FLOW did not renew");
        settle();require(age==1,"same completed FLOW renewed twice");
        send_raw(flow);publish_group(13);settle();require(age==2,"duplicate raw renewed");
        flow.elem_idx++;flow.vaddr+=8;flow.sample_seq=14;send_raw(flow);publish_group(14);age=4999;settle();
        require(age==0 && held.lane_blocker_renewals[0]==2,"second unique FLOW rejected");
        expect_boundary("unchanged FLOW failed exact 5000 boundary");

        lane_fixture();expect_boundary("initial baseline reset age at4999");
        lane_fixture();settle();send_raw(flow,0);publish_group(12);age=10;settle();
        require(age==11,"unconsumed raw falsely counted");
        adapter.service_vector_flow_progress();publish_group(13);settle();
        require(age==0,"sample S FLOW settled later was not recognized at S+1");

        // 同UID同DATA另一slot的正式完成，不能给当前slot旧归属续期。
        lane_fixture();settle();changed=allocation;changed.slot=5;changed.generation=2;
        changed.sample_seq=11;changed.allocation_sample=11;send_raw(changed);
        given_request(changed,64'h80003000,3,0,15);
        changed.allocation=0;changed.sample_seq=13;changed.elem_idx=3;changed.vaddr=64'h80003000;changed.mask=15;
        send_raw(changed);publish_group(13);age=4999;expect_boundary("same DATA other slot renewed");
        // 恢复旧slot正式绑定仅可建基线，旧增量不能稍后领取。
        send_raw(allocation);given_request(allocation,64'h80001000,0,0,15);
        given_request(allocation,64'h80001008,1,0,15);publish_group(14);expect_boundary("restored binding claimed old unrelated delta");

        // 当前ALLOC绑定恢复为slot4而最新正式完成来自slot5，单独验收FLOW来源门槛。
        lane_fixture();settle();changed=allocation;changed.slot=5;changed.generation=2;
        changed.sample_seq=11;changed.allocation_sample=11;send_raw(changed);
        given_request(changed,64'h80003000,3,0,15);
        changed.allocation=0;changed.sample_seq=13;changed.elem_idx=3;changed.vaddr=64'h80003000;changed.mask=15;
        send_raw(changed);send_raw(allocation);given_request(allocation,64'h80001000,0,0,15);
        given_request(allocation,64'h80001008,1,0,15);publish_group(14);
        expect_boundary("latest FLOW wrong slot bypassed source gate");
        expect_boundary("mismatched source delta reused later");
        flow.sample_seq=15;flow.elem_idx=1;flow.vaddr+=8;send_raw(flow);publish_group(15);settle();
        require(age==0,"new matching source after foreign delta rejected");

        // 旧代真实完成先入账，新代相同FLOW键仍不得重复计数；预算仍有余量。
        lane_fixture();settle();send_raw(flow);publish_group(12);settle();
        changed=allocation;changed.generation=2;changed.sample_seq=12;changed.allocation_sample=12;
        send_raw(changed);given_request(changed,64'h80001000,0,0,15);
        given_request(changed,64'h80001008,1,0,15);
        mon.decode_lane_blocker(sample,0,captured[0]);publish_group(13);settle();
        changed=flow;changed.generation=2;changed.sample_seq=14;changed.allocation_sample=12;
        send_raw(changed);publish_group(14);expect_boundary("cross-generation old key renewed with budget available");
        changed.elem_idx++;changed.vaddr+=8;changed.sample_seq=15;send_raw(changed);publish_group(15);settle();
        require(age==0,"cross-generation genuinely new key rejected");

        // 同一UID的另一DATA通过正式ALLOC/FLOW完成，当前blocker DATA0计数不应增长。
        lane_fixture(1);settle();changed=allocation;changed.slot=5;changed.uop_idx=1;
        changed.pdest=data.get_main_transaction(0).vec_table.uop[1].pdest;send_raw(changed);
        given_request(changed,64'h80004000,4,0,15);
        changed.allocation=0;changed.sample_seq=12;changed.elem_idx=4;changed.vaddr=64'h80004000;changed.mask=15;
        send_raw(changed);publish_group(12);
        require(data.vec_runtime_table[0].load_flow_completed[1]==1 &&
                data.vec_runtime_table[0].load_flow_completed[0]==0,"other DATA fixture did not genuinely complete");
        expect_boundary("same UID other DATA renewed current blocker");

        lane_fixture();settle();changed=allocation;changed.generation++;changed.sample_seq=12;changed.allocation_sample=12;
        send_raw(changed);given_request(changed,64'h80001000,0,0,15);
        given_request(changed,64'h80001008,1,0,15);
        mon.decode_lane_blocker(sample,0,captured[0]);publish_group(13);
        expect_boundary("new generation granted first-sight renewal");
        changed=flow;changed.generation++;changed.allocation_sample=12;changed.sample_seq=14;send_raw(changed);
        publish_group(14);settle();require(age==0,"new generation genuine unique FLOW rejected");
        changed.sample_seq=15;send_raw(changed);publish_group(15);expect_boundary("replayed old FLOW key granted renewal");

        lane_fixture();settle();old_capture=captured[0];changed=allocation;changed.generation++;
        changed.sample_seq=11;changed.allocation_sample=11;send_raw(changed);publish_group(12);
        require(!memblock_sync_pkg::vector_lane_blocker[0].valid,"frozen old blocker acquired new generation");
        expect_boundary("current invalid snapshot fell back to history");

        // 当前冻结已经失效但anchor后整组尚未发布，旧样本的晚结算也不能续期。
        lane_fixture();settle();send_raw(flow);tick=12;bad=sample;bad.allocated=0;
        mon.decode_lane_blocker(bad,0,captured[0]);mon.revoke_changed_lane_blockers(captured);
        require(!memblock_sync_pkg::vector_lane_blocker[0].valid,"pre-anchor invalidation retained old public owner");
        expect_boundary("pre-anchor invalidation claimed late FLOW");
        lane_fixture();settle();send_raw(flow);tick=12;mon.revoke_lane_blockers_for_allocation(4);
        expect_boundary("pre-anchor new allocation retained old public owner");
        lane_fixture();settle();send_raw(flow);tick=12;mon.revoke_changed_lane_blockers(captured);
        require(memblock_sync_pkg::vector_lane_blocker[0].valid,"same valid owner incorrectly revoked");
        age=4999;settle();require(age==0,"same valid owner lost pre-anchor late FLOW progress");

        // 各资格失效分别从有效基线开始，维持原阈值而非清龄。
        for(int unsigned mode=0;mode<16;mode++) begin
            lane_fixture();settle();send_raw(flow);publish_group(12);
            case(mode)
                0:memblock_sync_pkg::vector_lane_blocker[0].valid=0;
                1:memblock_sync_pkg::vector_external_capture_valid=0;
                2:tick=15;
                3:memblock_sync_pkg::vector_lane_blocker[0].raw_version++;
                4:data.vec_runtime_table[0].load_flow_allocation[0].valid=0;
                5:data.vec_runtime_table[0].load_flow_allocation[0].dynamic_epoch++;
                6:data.vec_runtime_table[0].uop[0].fire_count=0;
                7:data.vec_runtime_table[0].uop[0].last_fire_lane=1;
                8:data.vec_runtime_table[0].uop[0].last_fire_sample_seq=20;
                9:memblock_sync_pkg::vector_merge_validity[4].pdest++;
                10:memblock_sync_pkg::vector_lane_blocker[0].held_rob_value++;
                11:held.item_by_lane[0].kind=MEMBLOCK_VEC_ISSUE_TAIL;
                12:data.vec_runtime_table[1].is_store=1;
                13:data.vec_runtime_table[0].canceled=1;
                14:data.vec_runtime_table[0].load_flow_allocation[0].uid=7;
                15:data.vec_runtime_table[0].uop[0].fault=1;
            endcase
            expect_boundary($sformatf("invalid qualification mode%0d renewed",mode));
        end
        lane_fixture();settle();mon.begin_flow_observation(0);expect_boundary("capture stop renewed");
        require(mon.begin_flow_observation(1),"capture restart");
        expect_boundary("capture restart guessed baseline");
        lane_fixture();settle();memblock_sync_pkg::clear_raw_monitor_queues();expect_boundary("raw reset renewed");
        lane_fixture();settle();send_raw(flow);publish_group(12);held.item_by_lane[0].replay_seq++;
        expect_boundary("held replay identity change renewed");
        lane_fixture();settle();send_raw(flow);publish_group(12);settle(1,1);
        require(age==2,"other lane consumed blocker progress");
        // 当前sample未消费的合法FLOW恰在边界时仍保守fatal，保留已知缺口。
        lane_fixture();settle();send_raw(flow,0);publish_group(12);expect_boundary("late boundary FLOW escaped original fatal");
        adapter.service_vector_flow_progress();publish_group(13);settle();require(age==0,"post-boundary observed FLOW unavailable");
        lane_fixture();age=4999;held.memblock_dispatch_ready_timeout=0;settle();require(age==5000,"zero timeout disabled semantics changed");
        settle(0);require(age==0 && !held.lane_progress_baseline[0].valid,"nonpending cleanup failed");
        base_item=vecissue_agent_agent_xaction::type_id::create("default_ready_item");
        age=10;drv.settle_dispatch_lane_wait(base_item,0,1,12,age,0);require(age==11,"default hook changed original age");

        // 真实capture共用decoder对X/Z及阻塞链断开必须保守拒绝。
        lane_fixture();
        for(int unsigned mode=0;mode<12;mode++) begin
            bad=sample;
            case(mode)
                0:bad.allocated=0;1:bad.pipe_valid=0;2:bad.pipe_ready=1;3:bad.buffer_ready=1;
                4:bad.held_valid=0;5:bad.held_ready=1;6:bad.rob_value++;7:bad.pdest++;
                8:bad.uop_idx++;9:bad.slot=5;10:bad.allocated=1'bx;11:bad.held_ready=1'bz;
            endcase
            mon.decode_lane_blocker(bad,0,captured[0]);require(!captured[0].valid,"decoder accepted broken blocker chain");
        end
        mon.decode_lane_blocker(sample,1,captured[0]);require(!captured[0].valid,"decoder accepted local redirect");
        uvm_report_cb::delete(null,errors);mon.begin_flow_observation(0);reset_fixture();
        `uvm_info("VEC_LANE_READY_SOFT_PASS",$sformatf("%0d assertions PASS; expected_boundary_fatals=%0d; software-only",checks,errors.caught),UVM_LOW)
    endtask
endclass
class memblock_vector_lane_ready_soft_vseq extends virtual_base_sequence;
    `uvm_object_utils(memblock_vector_lane_ready_soft_vseq)
    function new(string name="memblock_vector_lane_ready_soft_vseq");super.new(name);endfunction
    virtual task body();
        soft_test_vector_lane_ready_sequence seq;
        seq=soft_test_vector_lane_ready_sequence::type_id::create("lane_ready_soft");seq.start(null);
    endtask
endclass
`endif
