`ifndef TC_VECTOR_MISS_PRESSURE_NO_RM__SV
`define TC_VECTOR_MISS_PRESSURE_NO_RM__SV
// 抽象职责：短场景的真实driver hook之后只读复制held/local/global身份，父返回值不变。
class memblock_miss_pressure_trace_xaction extends memblock_vector_dispatch_xaction;
    `uvm_object_utils(memblock_miss_pressure_trace_xaction)
    function new(string name="memblock_miss_pressure_trace_xaction");super.new(name);endfunction
    // 只读资源补证私有缓存：首个目标窗口初始化，随诊断对象结束；不提供WAIT或进展。
    bit resource_initialized,resource_target_present,resource_seen[21],resource_visible[21][46];
    bit resource_event[21][46],resource_provider_seen[16];
    longint unsigned resource_last_sample;
    string resource_names[21][46],resource_paths[21][46],resource_labels[21];
    string resource_last_snapshot[21],resource_provider_last[16];
    int unsigned resource_widths[21][46],resource_count[21];
    int resource_valid_index[21][46];

    // 抽象职责：一次性缓存固定666条硬件路径，缺失只输出INFO，不调用read。
    function void init_resource_hdl();
        int unsigned count;
        if(resource_initialized) return;
        resource_count[0]=23;
        resource_names[0][0]="s2_valid"; resource_widths[0][0]=1; resource_valid_index[0][0]=-1; resource_event[0][0]=1;
        resource_names[0][1]="s2_valid_dup"; resource_widths[0][1]=1; resource_valid_index[0][1]=-1; resource_event[0][1]=0;
        resource_names[0][2]="s2_req_cmd"; resource_widths[0][2]=5; resource_valid_index[0][2]=0; resource_event[0][2]=0;
        resource_names[0][3]="s2_req_instrtype"; resource_widths[0][3]=4; resource_valid_index[0][3]=0; resource_event[0][3]=0;
        resource_names[0][4]="s2_paddr"; resource_widths[0][4]=48; resource_valid_index[0][4]=0; resource_event[0][4]=0;
        resource_names[0][5]="s2_vaddr"; resource_widths[0][5]=50; resource_valid_index[0][5]=0; resource_event[0][5]=0;
        resource_names[0][6]="s2_real_way_en"; resource_widths[0][6]=4; resource_valid_index[0][6]=-1; resource_event[0][6]=0;
        resource_names[0][7]="s2_tag_errors"; resource_widths[0][7]=4; resource_valid_index[0][7]=-1; resource_event[0][7]=0;
        resource_names[0][8]="s2_grow_perm_btot"; resource_widths[0][8]=1; resource_valid_index[0][8]=-1; resource_event[0][8]=0;
        resource_names[0][9]="s2_btot_occupy_fail"; resource_widths[0][9]=1; resource_valid_index[0][9]=-1; resource_event[0][9]=0;
        resource_names[0][10]="s2_miss_req_valid_dup"; resource_widths[0][10]=1; resource_valid_index[0][10]=-1; resource_event[0][10]=0;
        resource_names[0][11]="s2_nack_no_mshr"; resource_widths[0][11]=1; resource_valid_index[0][11]=-1; resource_event[0][11]=0;
        resource_names[0][12]="io_miss_req_ready"; resource_widths[0][12]=1; resource_valid_index[0][12]=-1; resource_event[0][12]=0;
        resource_names[0][13]="io_miss_req_bits_cancel_0"; resource_widths[0][13]=1; resource_valid_index[0][13]=-1; resource_event[0][13]=0;
        resource_names[0][14]="io_lsu_s2_kill"; resource_widths[0][14]=1; resource_valid_index[0][14]=-1; resource_event[0][14]=0;
        resource_names[0][15]="io_wbq_block_miss_req"; resource_widths[0][15]=1; resource_valid_index[0][15]=-1; resource_event[0][15]=0;
        resource_names[0][16]="io_occupy_fail"; resource_widths[0][16]=1; resource_valid_index[0][16]=-1; resource_event[0][16]=0;
        resource_names[0][17]="io_lsu_s2_mq_nack"; resource_widths[0][17]=1; resource_valid_index[0][17]=-1; resource_event[0][17]=0;
        resource_names[0][18]="real_miss"; resource_widths[0][18]=1; resource_valid_index[0][18]=-1; resource_event[0][18]=0;
        resource_names[0][19]="io_miss_resp_handled"; resource_widths[0][19]=1; resource_valid_index[0][19]=-1; resource_event[0][19]=0;
        resource_names[0][20]="io_miss_req_valid"; resource_widths[0][20]=1; resource_valid_index[0][20]=-1; resource_event[0][20]=0;
        resource_names[0][21]="io_miss_req_bits_addr"; resource_widths[0][21]=48; resource_valid_index[0][21]=-1; resource_event[0][21]=0;
        resource_names[0][22]="io_miss_req_bits_vaddr"; resource_widths[0][22]=50; resource_valid_index[0][22]=-1; resource_event[0][22]=0;
        resource_count[3]=23;
        resource_names[3][0]="io_in_0_ready"; resource_widths[3][0]=1; resource_valid_index[3][0]=-1; resource_event[3][0]=0;
        resource_names[3][1]="io_in_0_valid"; resource_widths[3][1]=1; resource_valid_index[3][1]=-1; resource_event[3][1]=1;
        resource_names[3][2]="io_in_0_bits_source"; resource_widths[3][2]=4; resource_valid_index[3][2]=-1; resource_event[3][2]=0;
        resource_names[3][3]="io_in_0_bits_addr"; resource_widths[3][3]=48; resource_valid_index[3][3]=-1; resource_event[3][3]=0;
        resource_names[3][4]="io_in_0_bits_vaddr"; resource_widths[3][4]=50; resource_valid_index[3][4]=-1; resource_event[3][4]=0;
        resource_names[3][5]="io_queryMQ_0_ready"; resource_widths[3][5]=1; resource_valid_index[3][5]=-1; resource_event[3][5]=0;
        resource_names[3][6]="io_in_1_ready"; resource_widths[3][6]=1; resource_valid_index[3][6]=-1; resource_event[3][6]=0;
        resource_names[3][7]="io_in_1_valid"; resource_widths[3][7]=1; resource_valid_index[3][7]=-1; resource_event[3][7]=1;
        resource_names[3][8]="io_in_1_bits_source"; resource_widths[3][8]=4; resource_valid_index[3][8]=-1; resource_event[3][8]=0;
        resource_names[3][9]="io_in_1_bits_addr"; resource_widths[3][9]=48; resource_valid_index[3][9]=-1; resource_event[3][9]=0;
        resource_names[3][10]="io_in_1_bits_vaddr"; resource_widths[3][10]=50; resource_valid_index[3][10]=-1; resource_event[3][10]=0;
        resource_names[3][11]="io_queryMQ_1_ready"; resource_widths[3][11]=1; resource_valid_index[3][11]=-1; resource_event[3][11]=0;
        resource_names[3][12]="io_in_2_ready"; resource_widths[3][12]=1; resource_valid_index[3][12]=-1; resource_event[3][12]=0;
        resource_names[3][13]="io_in_2_valid"; resource_widths[3][13]=1; resource_valid_index[3][13]=-1; resource_event[3][13]=1;
        resource_names[3][14]="io_in_2_bits_source"; resource_widths[3][14]=4; resource_valid_index[3][14]=-1; resource_event[3][14]=0;
        resource_names[3][15]="io_in_2_bits_addr"; resource_widths[3][15]=48; resource_valid_index[3][15]=-1; resource_event[3][15]=0;
        resource_names[3][16]="io_in_2_bits_vaddr"; resource_widths[3][16]=50; resource_valid_index[3][16]=-1; resource_event[3][16]=0;
        resource_names[3][17]="io_queryMQ_2_ready"; resource_widths[3][17]=1; resource_valid_index[3][17]=-1; resource_event[3][17]=0;
        resource_names[3][18]="io_in_3_ready"; resource_widths[3][18]=1; resource_valid_index[3][18]=-1; resource_event[3][18]=0;
        resource_names[3][19]="io_in_3_bits_source"; resource_widths[3][19]=4; resource_valid_index[3][19]=-1; resource_event[3][19]=0;
        resource_names[3][20]="io_in_3_bits_addr"; resource_widths[3][20]=48; resource_valid_index[3][20]=-1; resource_event[3][20]=0;
        resource_names[3][21]="io_in_3_bits_vaddr"; resource_widths[3][21]=50; resource_valid_index[3][21]=-1; resource_event[3][21]=0;
        resource_names[3][22]="io_queryMQ_3_ready"; resource_widths[3][22]=1; resource_valid_index[3][22]=-1; resource_event[3][22]=0;
        resource_count[4]=46;
        resource_names[4][0]="io_req_valid"; resource_widths[4][0]=1; resource_valid_index[4][0]=-1; resource_event[4][0]=1;
        resource_names[4][1]="io_req_bits_source"; resource_widths[4][1]=4; resource_valid_index[4][1]=-1; resource_event[4][1]=0;
        resource_names[4][2]="io_req_bits_addr"; resource_widths[4][2]=48; resource_valid_index[4][2]=-1; resource_event[4][2]=0;
        resource_names[4][3]="io_req_bits_vaddr"; resource_widths[4][3]=50; resource_valid_index[4][3]=-1; resource_event[4][3]=0;
        resource_names[4][4]="io_req_bits_cancel"; resource_widths[4][4]=1; resource_valid_index[4][4]=-1; resource_event[4][4]=0;
        resource_names[4][5]="io_resp_id"; resource_widths[4][5]=4; resource_valid_index[4][5]=-1; resource_event[4][5]=0;
        resource_names[4][6]="io_resp_handled"; resource_widths[4][6]=1; resource_valid_index[4][6]=-1; resource_event[4][6]=0;
        resource_names[4][7]="miss_req_pipe_reg_alloc"; resource_widths[4][7]=1; resource_valid_index[4][7]=-1; resource_event[4][7]=0;
        resource_names[4][8]="miss_req_pipe_reg_merge"; resource_widths[4][8]=1; resource_valid_index[4][8]=-1; resource_event[4][8]=0;
        resource_names[4][9]="miss_req_pipe_reg_cancel"; resource_widths[4][9]=1; resource_valid_index[4][9]=-1; resource_event[4][9]=0;
        resource_names[4][10]="miss_req_pipe_reg_req_source"; resource_widths[4][10]=4; resource_valid_index[4][10]=-1; resource_event[4][10]=0;
        resource_names[4][11]="miss_req_pipe_reg_req_addr"; resource_widths[4][11]=48; resource_valid_index[4][11]=-1; resource_event[4][11]=0;
        resource_names[4][12]="miss_req_pipe_reg_req_vaddr"; resource_widths[4][12]=50; resource_valid_index[4][12]=-1; resource_event[4][12]=0;
        resource_names[4][13]="io_mem_acquire_ready"; resource_widths[4][13]=1; resource_valid_index[4][13]=-1; resource_event[4][13]=0;
        resource_names[4][14]="io_mem_acquire_valid"; resource_widths[4][14]=1; resource_valid_index[4][14]=-1; resource_event[4][14]=1;
        resource_names[4][15]="io_mem_acquire_bits_source"; resource_widths[4][15]=6; resource_valid_index[4][15]=-1; resource_event[4][15]=0;
        resource_names[4][16]="io_mem_acquire_bits_address"; resource_widths[4][16]=48; resource_valid_index[4][16]=-1; resource_event[4][16]=0;
        resource_names[4][17]="io_mem_grant_ready"; resource_widths[4][17]=1; resource_valid_index[4][17]=-1; resource_event[4][17]=0;
        resource_names[4][18]="io_mem_grant_valid"; resource_widths[4][18]=1; resource_valid_index[4][18]=-1; resource_event[4][18]=1;
        resource_names[4][19]="io_mem_grant_bits_source"; resource_widths[4][19]=6; resource_valid_index[4][19]=-1; resource_event[4][19]=0;
        resource_names[4][20]="io_mem_grant_bits_sink"; resource_widths[4][20]=10; resource_valid_index[4][20]=-1; resource_event[4][20]=0;
        resource_names[4][21]="io_mem_grant_bits_opcode"; resource_widths[4][21]=4; resource_valid_index[4][21]=-1; resource_event[4][21]=0;
        resource_names[4][22]="io_mem_grant_bits_denied"; resource_widths[4][22]=1; resource_valid_index[4][22]=-1; resource_event[4][22]=0;
        resource_names[4][23]="io_mem_grant_bits_corrupt"; resource_widths[4][23]=1; resource_valid_index[4][23]=-1; resource_event[4][23]=0;
        resource_names[4][24]="io_mem_finish_ready"; resource_widths[4][24]=1; resource_valid_index[4][24]=-1; resource_event[4][24]=0;
        resource_names[4][25]="io_mem_finish_valid"; resource_widths[4][25]=1; resource_valid_index[4][25]=-1; resource_event[4][25]=1;
        resource_names[4][26]="io_mem_finish_bits_sink"; resource_widths[4][26]=10; resource_valid_index[4][26]=-1; resource_event[4][26]=0;
        resource_names[4][27]="io_main_pipe_req_valid"; resource_widths[4][27]=1; resource_valid_index[4][27]=-1; resource_event[4][27]=1;
        resource_names[4][28]="io_main_pipe_req_ready"; resource_widths[4][28]=1; resource_valid_index[4][28]=-1; resource_event[4][28]=0;
        resource_names[4][29]="io_main_pipe_req_bits_miss_id"; resource_widths[4][29]=4; resource_valid_index[4][29]=-1; resource_event[4][29]=0;
        resource_names[4][30]="io_queryMQ_0_req_bits_source"; resource_widths[4][30]=4; resource_valid_index[4][30]=-1; resource_event[4][30]=0;
        resource_names[4][31]="io_queryMQ_0_req_bits_addr"; resource_widths[4][31]=48; resource_valid_index[4][31]=-1; resource_event[4][31]=0;
        resource_names[4][32]="io_queryMQ_0_req_bits_vaddr"; resource_widths[4][32]=50; resource_valid_index[4][32]=-1; resource_event[4][32]=0;
        resource_names[4][33]="io_queryMQ_0_ready"; resource_widths[4][33]=1; resource_valid_index[4][33]=-1; resource_event[4][33]=0;
        resource_names[4][34]="io_queryMQ_1_req_bits_source"; resource_widths[4][34]=4; resource_valid_index[4][34]=-1; resource_event[4][34]=0;
        resource_names[4][35]="io_queryMQ_1_req_bits_addr"; resource_widths[4][35]=48; resource_valid_index[4][35]=-1; resource_event[4][35]=0;
        resource_names[4][36]="io_queryMQ_1_req_bits_vaddr"; resource_widths[4][36]=50; resource_valid_index[4][36]=-1; resource_event[4][36]=0;
        resource_names[4][37]="io_queryMQ_1_ready"; resource_widths[4][37]=1; resource_valid_index[4][37]=-1; resource_event[4][37]=0;
        resource_names[4][38]="io_queryMQ_2_req_bits_source"; resource_widths[4][38]=4; resource_valid_index[4][38]=-1; resource_event[4][38]=0;
        resource_names[4][39]="io_queryMQ_2_req_bits_addr"; resource_widths[4][39]=48; resource_valid_index[4][39]=-1; resource_event[4][39]=0;
        resource_names[4][40]="io_queryMQ_2_req_bits_vaddr"; resource_widths[4][40]=50; resource_valid_index[4][40]=-1; resource_event[4][40]=0;
        resource_names[4][41]="io_queryMQ_2_ready"; resource_widths[4][41]=1; resource_valid_index[4][41]=-1; resource_event[4][41]=0;
        resource_names[4][42]="io_queryMQ_3_req_bits_source"; resource_widths[4][42]=4; resource_valid_index[4][42]=-1; resource_event[4][42]=0;
        resource_names[4][43]="io_queryMQ_3_req_bits_addr"; resource_widths[4][43]=48; resource_valid_index[4][43]=-1; resource_event[4][43]=0;
        resource_names[4][44]="io_queryMQ_3_req_bits_vaddr"; resource_widths[4][44]=50; resource_valid_index[4][44]=-1; resource_event[4][44]=0;
        resource_names[4][45]="io_queryMQ_3_ready"; resource_widths[4][45]=1; resource_valid_index[4][45]=-1; resource_event[4][45]=0;
        resource_count[5]=33;
        resource_names[5][0]="req_valid"; resource_widths[5][0]=1; resource_valid_index[5][0]=-1; resource_event[5][0]=0;
        resource_names[5][1]="req_source"; resource_widths[5][1]=4; resource_valid_index[5][1]=0; resource_event[5][1]=0;
        resource_names[5][2]="req_cmd"; resource_widths[5][2]=5; resource_valid_index[5][2]=0; resource_event[5][2]=0;
        resource_names[5][3]="req_addr"; resource_widths[5][3]=48; resource_valid_index[5][3]=0; resource_event[5][3]=0;
        resource_names[5][4]="req_vaddr"; resource_widths[5][4]=50; resource_valid_index[5][4]=0; resource_event[5][4]=0;
        resource_names[5][5]="req_isBtoT"; resource_widths[5][5]=1; resource_valid_index[5][5]=0; resource_event[5][5]=0;
        resource_names[5][6]="s_acquire"; resource_widths[5][6]=1; resource_valid_index[5][6]=-1; resource_event[5][6]=0;
        resource_names[5][7]="s_grantack"; resource_widths[5][7]=1; resource_valid_index[5][7]=-1; resource_event[5][7]=0;
        resource_names[5][8]="s_mainpipe_req"; resource_widths[5][8]=1; resource_valid_index[5][8]=-1; resource_event[5][8]=0;
        resource_names[5][9]="w_grantfirst"; resource_widths[5][9]=1; resource_valid_index[5][9]=-1; resource_event[5][9]=0;
        resource_names[5][10]="w_grantlast"; resource_widths[5][10]=1; resource_valid_index[5][10]=-1; resource_event[5][10]=0;
        resource_names[5][11]="w_mainpipe_resp"; resource_widths[5][11]=1; resource_valid_index[5][11]=-1; resource_event[5][11]=0;
        resource_names[5][12]="w_refill_resp"; resource_widths[5][12]=1; resource_valid_index[5][12]=-1; resource_event[5][12]=0;
        resource_names[5][13]="w_l2hint"; resource_widths[5][13]=1; resource_valid_index[5][13]=-1; resource_event[5][13]=0;
        resource_names[5][14]="no_pending"; resource_widths[5][14]=1; resource_valid_index[5][14]=-1; resource_event[5][14]=0;
        resource_names[5][15]="io_main_pipe_replay"; resource_widths[5][15]=1; resource_valid_index[5][15]=-1; resource_event[5][15]=1;
        resource_names[5][16]="io_main_pipe_resp"; resource_widths[5][16]=1; resource_valid_index[5][16]=-1; resource_event[5][16]=1;
        resource_names[5][17]="io_main_pipe_refill_resp"; resource_widths[5][17]=1; resource_valid_index[5][17]=-1; resource_event[5][17]=1;
        resource_names[5][18]="io_mem_acquire_ready"; resource_widths[5][18]=1; resource_valid_index[5][18]=-1; resource_event[5][18]=0;
        resource_names[5][19]="io_mem_acquire_valid"; resource_widths[5][19]=1; resource_valid_index[5][19]=-1; resource_event[5][19]=0;
        resource_names[5][20]="io_mem_grant_valid"; resource_widths[5][20]=1; resource_valid_index[5][20]=-1; resource_event[5][20]=1;
        resource_names[5][21]="io_queryME_0_primary_ready"; resource_widths[5][21]=1; resource_valid_index[5][21]=-1; resource_event[5][21]=0;
        resource_names[5][22]="io_queryME_0_secondary_ready"; resource_widths[5][22]=1; resource_valid_index[5][22]=-1; resource_event[5][22]=0;
        resource_names[5][23]="io_queryME_0_secondary_reject"; resource_widths[5][23]=1; resource_valid_index[5][23]=-1; resource_event[5][23]=0;
        resource_names[5][24]="io_queryME_1_primary_ready"; resource_widths[5][24]=1; resource_valid_index[5][24]=-1; resource_event[5][24]=0;
        resource_names[5][25]="io_queryME_1_secondary_ready"; resource_widths[5][25]=1; resource_valid_index[5][25]=-1; resource_event[5][25]=0;
        resource_names[5][26]="io_queryME_1_secondary_reject"; resource_widths[5][26]=1; resource_valid_index[5][26]=-1; resource_event[5][26]=0;
        resource_names[5][27]="io_queryME_2_primary_ready"; resource_widths[5][27]=1; resource_valid_index[5][27]=-1; resource_event[5][27]=0;
        resource_names[5][28]="io_queryME_2_secondary_ready"; resource_widths[5][28]=1; resource_valid_index[5][28]=-1; resource_event[5][28]=0;
        resource_names[5][29]="io_queryME_2_secondary_reject"; resource_widths[5][29]=1; resource_valid_index[5][29]=-1; resource_event[5][29]=0;
        resource_names[5][30]="io_queryME_3_primary_ready"; resource_widths[5][30]=1; resource_valid_index[5][30]=-1; resource_event[5][30]=0;
        resource_names[5][31]="io_queryME_3_secondary_ready"; resource_widths[5][31]=1; resource_valid_index[5][31]=-1; resource_event[5][31]=0;
        resource_names[5][32]="io_queryME_3_secondary_reject"; resource_widths[5][32]=1; resource_valid_index[5][32]=-1; resource_event[5][32]=0;
        resource_labels[0]="LOADPIPE0";
        for(int unsigned field=0;field<resource_count[0];field++)
            resource_paths[0][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.ldu_0.",resource_names[0][field]};
        resource_labels[1]="LOADPIPE1";
        resource_count[1]=resource_count[0];
        for(int unsigned field=0;field<resource_count[1];field++) begin
            resource_names[1][field]=resource_names[0][field];
            resource_widths[1][field]=resource_widths[0][field];
            resource_valid_index[1][field]=resource_valid_index[0][field];
            resource_event[1][field]=resource_event[0][field];
        end
        for(int unsigned field=0;field<resource_count[1];field++)
            resource_paths[1][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.ldu_1.",resource_names[1][field]};
        resource_labels[2]="LOADPIPE2";
        resource_count[2]=resource_count[0];
        for(int unsigned field=0;field<resource_count[2];field++) begin
            resource_names[2][field]=resource_names[0][field];
            resource_widths[2][field]=resource_widths[0][field];
            resource_valid_index[2][field]=resource_valid_index[0][field];
            resource_event[2][field]=resource_event[0][field];
        end
        for(int unsigned field=0;field<resource_count[2];field++)
            resource_paths[2][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.ldu_2.",resource_names[2][field]};
        resource_labels[3]="MISS_READY";
        for(int unsigned field=0;field<resource_count[3];field++)
            resource_paths[3][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missReadyGen.",resource_names[3][field]};
        resource_labels[4]="MISS_QUEUE";
        for(int unsigned field=0;field<resource_count[4];field++)
            resource_paths[4][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.",resource_names[4][field]};
        resource_labels[5]="ENTRY0";
        for(int unsigned field=0;field<resource_count[5];field++)
            resource_paths[5][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_0.",resource_names[5][field]};
        resource_labels[6]="ENTRY1";
        resource_count[6]=resource_count[5];
        for(int unsigned field=0;field<resource_count[6];field++) begin
            resource_names[6][field]=resource_names[5][field];
            resource_widths[6][field]=resource_widths[5][field];
            resource_valid_index[6][field]=resource_valid_index[5][field];
            resource_event[6][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[6];field++)
            resource_paths[6][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_1.",resource_names[6][field]};
        resource_labels[7]="ENTRY2";
        resource_count[7]=resource_count[5];
        for(int unsigned field=0;field<resource_count[7];field++) begin
            resource_names[7][field]=resource_names[5][field];
            resource_widths[7][field]=resource_widths[5][field];
            resource_valid_index[7][field]=resource_valid_index[5][field];
            resource_event[7][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[7];field++)
            resource_paths[7][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_2.",resource_names[7][field]};
        resource_labels[8]="ENTRY3";
        resource_count[8]=resource_count[5];
        for(int unsigned field=0;field<resource_count[8];field++) begin
            resource_names[8][field]=resource_names[5][field];
            resource_widths[8][field]=resource_widths[5][field];
            resource_valid_index[8][field]=resource_valid_index[5][field];
            resource_event[8][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[8];field++)
            resource_paths[8][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_3.",resource_names[8][field]};
        resource_labels[9]="ENTRY4";
        resource_count[9]=resource_count[5];
        for(int unsigned field=0;field<resource_count[9];field++) begin
            resource_names[9][field]=resource_names[5][field];
            resource_widths[9][field]=resource_widths[5][field];
            resource_valid_index[9][field]=resource_valid_index[5][field];
            resource_event[9][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[9];field++)
            resource_paths[9][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_4.",resource_names[9][field]};
        resource_labels[10]="ENTRY5";
        resource_count[10]=resource_count[5];
        for(int unsigned field=0;field<resource_count[10];field++) begin
            resource_names[10][field]=resource_names[5][field];
            resource_widths[10][field]=resource_widths[5][field];
            resource_valid_index[10][field]=resource_valid_index[5][field];
            resource_event[10][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[10];field++)
            resource_paths[10][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_5.",resource_names[10][field]};
        resource_labels[11]="ENTRY6";
        resource_count[11]=resource_count[5];
        for(int unsigned field=0;field<resource_count[11];field++) begin
            resource_names[11][field]=resource_names[5][field];
            resource_widths[11][field]=resource_widths[5][field];
            resource_valid_index[11][field]=resource_valid_index[5][field];
            resource_event[11][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[11];field++)
            resource_paths[11][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_6.",resource_names[11][field]};
        resource_labels[12]="ENTRY7";
        resource_count[12]=resource_count[5];
        for(int unsigned field=0;field<resource_count[12];field++) begin
            resource_names[12][field]=resource_names[5][field];
            resource_widths[12][field]=resource_widths[5][field];
            resource_valid_index[12][field]=resource_valid_index[5][field];
            resource_event[12][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[12];field++)
            resource_paths[12][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_7.",resource_names[12][field]};
        resource_labels[13]="ENTRY8";
        resource_count[13]=resource_count[5];
        for(int unsigned field=0;field<resource_count[13];field++) begin
            resource_names[13][field]=resource_names[5][field];
            resource_widths[13][field]=resource_widths[5][field];
            resource_valid_index[13][field]=resource_valid_index[5][field];
            resource_event[13][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[13];field++)
            resource_paths[13][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_8.",resource_names[13][field]};
        resource_labels[14]="ENTRY9";
        resource_count[14]=resource_count[5];
        for(int unsigned field=0;field<resource_count[14];field++) begin
            resource_names[14][field]=resource_names[5][field];
            resource_widths[14][field]=resource_widths[5][field];
            resource_valid_index[14][field]=resource_valid_index[5][field];
            resource_event[14][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[14];field++)
            resource_paths[14][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_9.",resource_names[14][field]};
        resource_labels[15]="ENTRY10";
        resource_count[15]=resource_count[5];
        for(int unsigned field=0;field<resource_count[15];field++) begin
            resource_names[15][field]=resource_names[5][field];
            resource_widths[15][field]=resource_widths[5][field];
            resource_valid_index[15][field]=resource_valid_index[5][field];
            resource_event[15][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[15];field++)
            resource_paths[15][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_10.",resource_names[15][field]};
        resource_labels[16]="ENTRY11";
        resource_count[16]=resource_count[5];
        for(int unsigned field=0;field<resource_count[16];field++) begin
            resource_names[16][field]=resource_names[5][field];
            resource_widths[16][field]=resource_widths[5][field];
            resource_valid_index[16][field]=resource_valid_index[5][field];
            resource_event[16][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[16];field++)
            resource_paths[16][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_11.",resource_names[16][field]};
        resource_labels[17]="ENTRY12";
        resource_count[17]=resource_count[5];
        for(int unsigned field=0;field<resource_count[17];field++) begin
            resource_names[17][field]=resource_names[5][field];
            resource_widths[17][field]=resource_widths[5][field];
            resource_valid_index[17][field]=resource_valid_index[5][field];
            resource_event[17][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[17];field++)
            resource_paths[17][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_12.",resource_names[17][field]};
        resource_labels[18]="ENTRY13";
        resource_count[18]=resource_count[5];
        for(int unsigned field=0;field<resource_count[18];field++) begin
            resource_names[18][field]=resource_names[5][field];
            resource_widths[18][field]=resource_widths[5][field];
            resource_valid_index[18][field]=resource_valid_index[5][field];
            resource_event[18][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[18];field++)
            resource_paths[18][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_13.",resource_names[18][field]};
        resource_labels[19]="ENTRY14";
        resource_count[19]=resource_count[5];
        for(int unsigned field=0;field<resource_count[19];field++) begin
            resource_names[19][field]=resource_names[5][field];
            resource_widths[19][field]=resource_widths[5][field];
            resource_valid_index[19][field]=resource_valid_index[5][field];
            resource_event[19][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[19];field++)
            resource_paths[19][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_14.",resource_names[19][field]};
        resource_labels[20]="ENTRY15";
        resource_count[20]=resource_count[5];
        for(int unsigned field=0;field<resource_count[20];field++) begin
            resource_names[20][field]=resource_names[5][field];
            resource_widths[20][field]=resource_widths[5][field];
            resource_valid_index[20][field]=resource_valid_index[5][field];
            resource_event[20][field]=resource_event[5][field];
        end
        for(int unsigned field=0;field<resource_count[20];field++)
            resource_paths[20][field]={"top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_15.",resource_names[20][field]};
        for(int unsigned group=0;group<21;group++) begin
            count=0;
            for(int unsigned field=0;field<resource_count[group];field++) begin
                resource_visible[group][field]=uvm_hdl_check_path(resource_paths[group][field]);
                if(resource_visible[group][field]) count++;
                else `uvm_info("P4_RESOURCE_VISIBILITY",$sformatf("group=%s field=%s path=%s READ_MISSING",resource_labels[group],resource_names[group][field],resource_paths[group][field]),UVM_NONE)
            end
            `uvm_info("P4_RESOURCE_VISIBILITY",$sformatf("group=%s visible=%0d expected=%0d",resource_labels[group],count,resource_count[group]),UVM_NONE)
        end
        resource_initialized=1;
    endfunction

    // 抽象职责：只读预检成功字段；输出成功位及声明宽内四态值，保留真实DPI错误。
    function bit read_resource_hdl(input int unsigned group,field,output logic [63:0] value);
        uvm_hdl_data_t wide;
        value='x;
        if(group>=21 || field>=46) return 0;
        if(field>=resource_count[group] || !resource_visible[group][field]) return 0;
        if(!uvm_hdl_read(resource_paths[group][field],wide)) return 0;
        value=wide[63:0];
        for(int unsigned bit_idx=resource_widths[group][field];bit_idx<64;bit_idx++) value[bit_idx]=0;
        return 1;
    endfunction

    bit short_identity_initialized,short_identity_visible[3][11];
    string short_identity_path[3][11],short_identity_name[11];
    int unsigned short_identity_width[11];
    string short_identity_last[3];
    bit short_identity_seen[3];
    function void trace_short_identity(input longint unsigned sample_seq);
        uvm_hdl_data_t wide;
        logic [63:0] value[11];
        bit ok[11];
        string snapshot;
        if(!short_identity_initialized) begin
            short_identity_name[0]="s2_valid";short_identity_width[0]=1;
            short_identity_name[1]="s2_fire";short_identity_width[1]=1;
            short_identity_name[2]="s2_in_r_uop_robIdx_flag";short_identity_width[2]=1;
            short_identity_name[3]="s2_in_r_uop_robIdx_value";short_identity_width[3]=8;
            short_identity_name[4]="s2_in_r_uop_pdest";short_identity_width[4]=8;
            short_identity_name[5]="s2_in_r_isvec";short_identity_width[5]=1;
            short_identity_name[6]="s2_in_r_elemIdx";short_identity_width[6]=8;
            short_identity_name[7]="s2_in_r_elemIdxInsideVd";short_identity_width[7]=8;
            short_identity_name[8]="s2_in_r_mbIndex";short_identity_width[8]=4;
            short_identity_name[9]="s2_in_r_vaddr";short_identity_width[9]=50;
            short_identity_name[10]="s2_in_r_tlbMiss";short_identity_width[10]=1;
            for(int unsigned unit=0;unit<3;unit++)
                for(int unsigned field=0;field<11;field++) begin
                    short_identity_path[unit][field]=$sformatf("top_tb.U_MEMBLOCK.inner_LoadUnit_%0d.%s",unit,short_identity_name[field]);
                    short_identity_visible[unit][field]=uvm_hdl_check_path(short_identity_path[unit][field]);
                    if(!short_identity_visible[unit][field])
                        `uvm_info("SHORT_IDENTITY_VISIBILITY",short_identity_path[unit][field],UVM_NONE)
                end
            short_identity_initialized=1;
        end
        for(int unsigned unit=0;unit<3;unit++) begin
            snapshot="";
            for(int unsigned field=0;field<11;field++) begin
                value[field]='x;ok[field]=0;
                if(short_identity_visible[unit][field]) begin
                    ok[field]=uvm_hdl_read(short_identity_path[unit][field],wide);
                    if(ok[field]) begin
                        value[field]=wide[63:0];
                        for(int unsigned b=short_identity_width[field];b<64;b++) value[field][b]=0;
                    end
                end
            end
            for(int unsigned field=0;field<11;field++) begin
                if(field>=2 && ok[0] && value[0]===64'd0 && ok[field]) value[field]=0;
                snapshot={snapshot,ok[field]?$sformatf(" %s=%h",short_identity_name[field],value[field]):
                    $sformatf(" %s=READ_MISSING",short_identity_name[field])};
            end
            if(!short_identity_seen[unit] || short_identity_last[unit]!=snapshot ||
                (ok[0] && value[0]===64'd1) || sample_seq%500==0)
                `uvm_info("SHORT_RESOURCE_IDENTITY",$sformatf("driver_sample=%0d time=%0t region=LIVE_POST_ANCHOR raw_edge_sample=UNKNOWN unit=%0d%s",sample_seq,$time,unit,snapshot),UVM_NONE)
            short_identity_seen[unit]=1;short_identity_last[unit]=snapshot;
        end
    endfunction
    function void trace_short_resource(input longint unsigned sample_seq);
        memblock_vector_runtime rt;
        logic [63:0] values[46];
        bit ok[46],identity_valid,boundary,event_seen,read_ok,healthy;
        memblock_vector_external_response_t response;
        string snapshot,metadata,region;
        int valid_index;
        if(sample_seq<113000 || sample_seq>119500 || sample_seq==resource_last_sample) return;
        resource_last_sample=sample_seq;
        boundary=sample_seq==113000 || sample_seq==119500 || sample_seq%500==0;
        identity_valid=0;
        if(data!=null) begin
            if(data.status_by_uid.size()>22 && data.vec_runtime_table.exists(22)) begin
                if(data.status_by_uid[22]!=null && data.vec_runtime_table[22]!=null) begin
                    rt=data.vec_runtime_table[22];
                    identity_valid=data.status_by_uid[22].dynamic_epoch==0 && rt.uid==22 &&
                        rt.dynamic_epoch==0 && rt.rob_key.flag==0 && rt.rob_key.value==22;
                end
            end
        end
        if(!identity_valid) begin
            if(resource_target_present || boundary)
                `uvm_info("SHORT_RESOURCE_MISSING",$sformatf("driver_sample=%0d time=%0t raw_edge_sample=UNKNOWN target_context=22/e0 identity_valid=0 capture=%0b/%0d",sample_seq,$time,memblock_sync_pkg::vector_external_capture_valid,memblock_sync_pkg::vector_external_capture_sample),UVM_NONE)
            resource_target_present=0;
            return;
        end
        boundary |= !resource_target_present;
        init_resource_hdl();
        trace_short_identity(sample_seq);
        metadata=$sformatf("driver_sample=%0d time=%0t raw_edge_sample=UNKNOWN target_context=22/e0 owner=UNPROVEN published_capture=%0b/%0d provider_sample=%0d runtime_version=%0d execution_version=%0d",
            sample_seq,$time,memblock_sync_pkg::vector_external_capture_valid,
            memblock_sync_pkg::vector_external_capture_sample,
            data.vector_external_provider==null?0:data.vector_external_provider.published_sample(),
            rt.external_diagnostic_version,rt.external_execution_version);
        for(int unsigned group=0;group<21;group++) begin
            event_seen=0;snapshot="";
            for(int unsigned field=0;field<resource_count[group];field++) begin
                ok[field]=read_resource_hdl(group,field,values[field]);
                event_seen |= ok[field] && resource_event[group][field] && values[field]===64'd1;
            end
            // 先完成同组全部读取，再做有效位判断；缺失/XZ从不当作valid0。
            for(int unsigned field=0;field<resource_count[group];field++) begin
                valid_index=resource_valid_index[group][field];
                if(valid_index>=0 && ok[valid_index] && values[valid_index]===64'd0 && ok[field])
                    values[field]=0;
                if(ok[field]) snapshot={snapshot,$sformatf(" %s=%h",resource_names[group][field],values[field])};
                else snapshot={snapshot,$sformatf(" %s=READ_MISSING",resource_names[group][field])};
            end
            region=group<3?"RESOURCE_LOADPIPE":(group==3?"RESOURCE_READY_ARB":(group==4?"RESOURCE_MISS_QUEUE":"RESOURCE_ENTRY"));
            if(boundary || !resource_seen[group] || snapshot!=resource_last_snapshot[group] || event_seen)
                `uvm_info("SHORT_RESOURCE_CHAIN",$sformatf("%s region=%s group=%s payload_rule=valid0_identity0_validXZ_preserved %s",metadata,region,resource_labels[group],snapshot),UVM_NONE)
            resource_seen[group]=1;resource_last_snapshot[group]=snapshot;
        end
        // 固定16-source已发布状态独立去重；read0默认record不是有效资源，不能借token。
        for(int unsigned source=0;source<16;source++) begin
            response='0;read_ok=0;healthy=0;
            if(data.vector_external_provider!=null) begin
                read_ok=data.vector_external_provider.read_source(source,response);
                healthy=data.vector_external_provider.healthy(sample_seq);
            end
            snapshot=$sformatf("source=%0d provider_present=%0b healthy=%0b read_ok=%0b provider_version=%0d mshr=%p internal_a=%p external_a=%p response=%p",
                source,data.vector_external_provider!=null,healthy,read_ok,
                data.vector_external_provider==null?0:data.vector_external_provider.version(),
                memblock_sync_pkg::vector_mshr_validity[source],memblock_sync_pkg::vector_internal_a[source],
                memblock_sync_pkg::vector_external_a[source],response);
            if(boundary || !resource_provider_seen[source] || snapshot!=resource_provider_last[source])
                `uvm_info("SHORT_RESOURCE_CHAIN",$sformatf("%s region=RESOURCE_PROVIDER %s",metadata,snapshot),UVM_NONE)
            resource_provider_seen[source]=1;resource_provider_last[source]=snapshot;
        end
        resource_target_present=1;
    endfunction

    // 抽象职责：短例lane1阻塞交接只读取证；不重入进展/WAIT，不改任何执行或年龄状态。
    function void trace_lane1_handoff(input longint unsigned sample_seq,input string stage,input bit result);
        uvm_component found;
        vector_merge_observer_pkg::vector_merge_observer_monitor mon;
        memblock_lq_map_key_t head_key;
        memblock_vector_runtime rt;
        memblock_uid_t uid;
        memblock_vector_external_response_t response;
        memblock_vector_service_window_t window;
        int unsigned idx,slot;
        bit detail,window_ok,read_ok;
        if(sample_seq<75000 || sample_seq>85000 ||
           !(sample_seq%500==0 || (sample_seq>=78920 && sample_seq<=78960))) return;
        `uvm_info("LANE1_HANDOFF",$sformatf("sample=%0d stage=%s result=%0b current=%0d capture=%0b/%0d freeze=%0b raw=%0d occupied=%0b held=%p qualified=%0b/%0d local=%p global=%p pressure=%p",
            sample_seq,stage,result,memblock_sync_pkg::peek_current_dut_global_sample(),
            memblock_sync_pkg::vector_external_capture_valid,memblock_sync_pkg::vector_external_capture_sample,
            memblock_sync_pkg::normal_wait_freeze_current(),memblock_sync_pkg::vector_flow_observation_version,
            occupied[1],item_by_lane[1],lane_blocker_qualified[1],lane_blocker_qualified_sample[1],
            lane_progress_baseline[1],lane_global_progress_baseline[1],memblock_sync_pkg::vector_lane_merge_pressure[1]),UVM_NONE)
        if(data==null || scheduler==null || scheduler.lsq==null) return;
        head_key=rob_order_util::lq_to_map_key(scheduler.lsq.lq_deq_ptr);
        if(!data.vec_range_owner_by_lq.exists(head_key)) return;
        uid=data.vec_range_owner_by_lq[head_key].uid;idx=data.vec_range_owner_by_lq[head_key].vuopIdx;
        if(!data.vec_runtime_table.exists(uid)) return;
        rt=data.vec_runtime_table[uid];
        if(rt==null || idx>=rt.data_uop_num || idx>=rt.load_flow_allocation.size() ||
           idx>=rt.last_completed_load_flow.size()) return;
        slot=rt.load_flow_allocation[idx].allocation.slot;
        if(slot>=16) return;
        `uvm_info("LANE1_HEAD_FLOW",$sformatf("sample=%0d stage=%s uid=%0d epoch=%0d idx=%0d head=%p owner=%p allocation=%p budget=%0d completed=%0d keys=%0d external_completed=%0d last_flow=%p runtime=%p",
            sample_seq,stage,uid,rt.dynamic_epoch,idx,scheduler.lsq.lq_deq_ptr,
            data.vec_range_owner_by_lq[head_key],rt.load_flow_allocation[idx],rt.load_flow_budget[idx],
            rt.load_flow_completed[idx],rt.external_key_count[idx],rt.external_completed_count[idx],
            rt.last_completed_load_flow[idx],rt.uop[idx]),UVM_NONE)
        if(stage!="after") return;
        if(sample_seq%500==0) dump_one_macro_wait_evidence(uid,"physical_lq_head_trace");
        found=uvm_top.find("uvm_test_top.env.u_vector_merge_observer.mon");
        if(!$cast(mon,found) || mon==null || mon.vif==null) return;
        for(int unsigned lane=0;lane<2;lane++) begin
            `uvm_info("LANE1_SPLIT_CLOCKING",$sformatf("sample=%0d lane=%0d allocated=%b buffer_ready=%b rob=%b/%h pdest=%h uop=%h slot=%h type=%b stop=%b pipe=%b/%b held=%b/%b pressure_pipe=%b/%b threshold=%b/%b/%h/%h element=%b/%b erob=%b/%h epdest=%h euop=%h eslot=%h elem=%h/%h va=%h mask=%h public_blocker=%p internal=%p element_by_slot=%p",
                sample_seq,lane,mon.vif.mon_cb.blocker_allocated[lane],mon.vif.mon_cb.blocker_buffer_ready[lane],
                mon.vif.mon_cb.blocker_rob_flag[lane],mon.vif.mon_cb.blocker_rob_value[lane],
                mon.vif.mon_cb.blocker_pdest[lane],mon.vif.mon_cb.blocker_uop[lane],mon.vif.mon_cb.blocker_slot[lane],
                mon.vif.mon_cb.blocker_inst_type[lane],mon.vif.mon_cb.blocker_stop_state[lane],
                mon.vif.mon_cb.blocker_pipe_valid[lane],mon.vif.mon_cb.blocker_pipe_ready[lane],
                mon.vif.mon_cb.held_valid[lane],mon.vif.mon_cb.held_ready[lane],
                mon.vif.mon_cb.pressure_pipe_valid[lane],mon.vif.mon_cb.pressure_pipe_ready[lane],
                mon.vif.mon_cb.pressure_threshold[lane],mon.vif.mon_cb.pressure_head_flag[lane],
                mon.vif.mon_cb.pressure_head_value[lane],mon.vif.mon_cb.pressure_head_uop[lane],
                mon.vif.mon_cb.ordered_element_valid[lane],mon.vif.mon_cb.ordered_element_ready[lane],
                mon.vif.mon_cb.ordered_element_rob_flag[lane],mon.vif.mon_cb.ordered_element_rob_value[lane],
                mon.vif.mon_cb.ordered_element_pdest[lane],mon.vif.mon_cb.ordered_element_hw_uop_idx[lane],
                mon.vif.mon_cb.ordered_element_slot[lane],mon.vif.mon_cb.ordered_element_elem_idx[lane],
                mon.vif.mon_cb.ordered_element_elem_inside[lane],mon.vif.mon_cb.ordered_element_vaddr[lane],
                mon.vif.mon_cb.ordered_element_mask[lane],memblock_sync_pkg::vector_lane_blocker[lane],
                memblock_sync_pkg::vector_ordered_internal_wait[lane],
                memblock_sync_pkg::vector_ordered_element_by_slot[lane][slot]),UVM_NONE)
        end
        detail=sample_seq%500==0;
        if(!detail) return;
        window='0;window_ok=0;
        if(data.vector_external_provider!=null) window_ok=data.vector_external_provider.read_service_window(window);
        `uvm_info("LANE1_CAPACITY",$sformatf("sample=%0d uid=%0d idx=%0d slot=%0d occupied=%h grantfirst=%h full=%0b cap_sample=%0d waiting=%h reject=%p window_ok=%0b window=%p receipts=%p dependencies=%p",
            sample_seq,uid,idx,slot,mon.vif.mon_cb.mshr_occupied,mon.vif.mon_cb.capacity_grantfirst,
            memblock_sync_pkg::vector_capacity_is_full(),memblock_sync_pkg::vector_capacity_sample,
            memblock_sync_pkg::vector_capacity_waiting_grant,memblock_sync_pkg::vector_capacity_reject[slot],
            window_ok,window,rt.load_request_receipts,rt.external_dependencies),UVM_NONE)
        for(int unsigned source=0;source<16;source++) begin
            response='0;read_ok=0;
            if(data.vector_external_provider!=null) read_ok=data.vector_external_provider.read_source(source,response);
            `uvm_info("LANE1_SOURCE",$sformatf("sample=%0d source=%0d mshr=%p a=%p read=%0b response=%p",
                sample_seq,source,memblock_sync_pkg::vector_mshr_validity[source],
                memblock_sync_pkg::vector_external_a[source],read_ok,response),UVM_NONE)
        end
    endfunction

    virtual function bit dispatch_lane_blocker_progress(input int unsigned lane,
        input bit pending,input longint unsigned sample_seq);
        bit result;
        if(lane==0) trace_short_resource(sample_seq);
        if(lane==1 && pending && occupied[lane]) trace_lane1_handoff(sample_seq,"before",0);
        result=super.dispatch_lane_blocker_progress(lane,pending,sample_seq);
        if(lane==1 && pending && occupied[lane]) trace_lane1_handoff(sample_seq,"after",result);
        if(lane<2 && pending && occupied[lane] && sample_seq>=48000 && sample_seq%500==0) begin
            `uvm_info("MISS_PRESSURE_LANE",$sformatf("sample=%0d lane=%0d progress=%0b item=%p qualified=%0b/%0d ordered_wait=%0b blocker=%p local=%p pressure=%p global=%p",
                sample_seq,lane,result,item_by_lane[lane],lane_blocker_qualified[lane],
                lane_blocker_qualified_sample[lane],memblock_sync_pkg::vector_lane_ordered_wait[lane],
                memblock_sync_pkg::vector_lane_blocker[lane],lane_progress_baseline[lane],
                memblock_sync_pkg::vector_lane_merge_pressure[lane],lane_global_progress_baseline[lane]),UVM_NONE)
            dump_one_macro_wait_evidence(item_by_lane[lane].uid,"short_held_lane");
            // 窄窗口仅补只读证据：当前阻塞宏、clocking采样的MISS和真实响应身份。
            if(sample_seq>=114000 && lane==0) begin
                uvm_component found;
                vector_merge_observer_pkg::vector_merge_observer_monitor mon;
                memblock_uid_t blocker_uid;
                memblock_rob_key_t rob;
                memblock_vector_external_response_t response;
                bit read_ok;
                rob='{flag:memblock_sync_pkg::vector_lane_blocker[lane].rob_flag,
                    value:memblock_sync_pkg::vector_lane_blocker[lane].rob_value};
                if(memblock_sync_pkg::vector_lane_blocker[lane].valid &&
                   data.lookup_active_uid_by_rob(rob,blocker_uid))
                    dump_one_macro_wait_evidence(blocker_uid,"short_capacity_blocker");
                found=uvm_top.find("uvm_test_top.env.u_vector_merge_observer.mon");
                if($cast(mon,found) && mon!=null && mon.vif!=null) begin
                    memblock_vector_service_window_t window;
                    memblock_vector_runtime blocker_rt;
                    bit window_ok;
                    int unsigned slot,idx;
                    window='0;window_ok=0;
                    if(data.vector_external_provider!=null)
                        window_ok=data.vector_external_provider.read_service_window(window);
                    slot=memblock_sync_pkg::vector_lane_blocker[lane].slot;
                    idx=memblock_sync_pkg::vector_lane_blocker[lane].uop_idx;
                    // 只读复制已发布与私有凭据；不再次调用progress/WAIT，不消费资格。
                    `uvm_info("CAPACITY_QUAL_TRACE",$sformatf("sample=%0d current=%0d full=%0b private_full=%0b cap_sample=%0d capture=%0d waiting=%h reject=%p private=%p internal=%p element0=%p element1=%p window_ok=%0b window=%p",
                        sample_seq,memblock_sync_pkg::peek_current_dut_global_sample(),
                        memblock_sync_pkg::vector_capacity_is_full(),mon.capacity_full_current,
                        memblock_sync_pkg::vector_capacity_sample,memblock_sync_pkg::vector_external_capture_sample,
                        memblock_sync_pkg::vector_capacity_waiting_grant,
                        memblock_sync_pkg::vector_capacity_reject[slot],mon.capacity_current[slot],
                        memblock_sync_pkg::vector_ordered_internal_wait[lane],
                        memblock_sync_pkg::vector_ordered_element_by_slot[0][slot],
                        memblock_sync_pkg::vector_ordered_element_by_slot[1][slot],window_ok,window),UVM_NONE)
                    if(data.lookup_active_uid_by_rob(rob,blocker_uid) &&
                       data.vector_runtime_is_live(blocker_uid)) begin
                        blocker_rt=data.vec_runtime_table[blocker_uid];
                        if(idx<blocker_rt.data_uop_num) begin
                            `uvm_info("CAPACITY_QUAL_TRACE",$sformatf("sample=%0d uid=%0d idx=%0d allocation=%p receipts=%p external=%p invalid=%0b budget=%0d completed=%0d keys=%0d external_completed=%0d",
                                sample_seq,blocker_uid,idx,blocker_rt.load_flow_allocation[idx],
                                blocker_rt.load_request_receipts,blocker_rt.external_dependencies,
                                blocker_rt.external_diagnostic_invalid[idx],blocker_rt.load_flow_budget[idx],
                                blocker_rt.load_flow_completed[idx],blocker_rt.external_key_count[idx],
                                blocker_rt.external_completed_count[idx]),UVM_NONE)
                        end
                    end
                    for(int unsigned pipe_id=0;pipe_id<3;pipe_id++)
                        `uvm_info("CAPACITY_QUAL_TRACE",$sformatf("sample=%0d pipe=%0d clocking=%p occupied=%h grantfirst=%h",
                            sample_seq,pipe_id,mon.vif.mon_cb.capacity_pipe[pipe_id],
                            mon.vif.mon_cb.mshr_occupied,mon.vif.mon_cb.capacity_grantfirst),UVM_NONE)
                    for(int unsigned port_id=0;port_id<3;port_id++)
                        `uvm_info("MISS_PRESSURE_RAW",$sformatf("sample=%0d port=%0d valid=%b isvec=%b handled=%b cause=%b rob=%b/%h slot=%h elem=%h/%h va=%h pa=%h causes=%h",
                            sample_seq,port_id,mon.vif.mon_cb.miss_valid[port_id],mon.vif.mon_cb.miss_isvec[port_id],
                            mon.vif.mon_cb.miss_handled[port_id],mon.vif.mon_cb.miss_cause[port_id],
                            mon.vif.mon_cb.miss_rob_flag[port_id],mon.vif.mon_cb.miss_rob_value[port_id],
                            mon.vif.mon_cb.miss_slot[port_id],mon.vif.mon_cb.miss_elem[port_id],
                            mon.vif.mon_cb.miss_inside[port_id],mon.vif.mon_cb.miss_vaddr[port_id],
                            mon.vif.mon_cb.miss_paddr[port_id],mon.vif.mon_cb.scalar_miss_causes[port_id]),UVM_NONE)
                end
                for(int unsigned source=0;source<16;source++) begin
                    response='0;read_ok=0;
                    if(data.vector_external_provider!=null)
                        read_ok=data.vector_external_provider.read_source(source,response);
                    `uvm_info("MISS_PRESSURE_SOURCE",$sformatf("sample=%0d source=%0d mshr=%p a=%p read=%0b response=%p",
                        sample_seq,source,memblock_sync_pkg::vector_mshr_validity[source],
                        memblock_sync_pkg::vector_external_a[source],read_ok,response),UVM_NONE)
                end
            end

        end
        return result;
    endfunction
endclass
// 抽象职责：显式短用例入口，生产生命周期不变；统计真实ready仲裁和MissEntry占用。
// 诊断不改变随机流、请求排期、超时年龄或框架完成状态。
class tc_vector_miss_pressure_no_rm extends tc_vector_lifecycle_known_sta0_no_rm;
    `uvm_component_utils(tc_vector_miss_pressure_no_rm)
    // 仅本test的诊断计数：main开始清零、每拍采样累加、正常返回后输出一次。
    longint unsigned sampled, full_cycles, unknown_entry_samples, priority_denied[3], accepted[3];
    int unsigned peak_entries;
    string ready_paths[9], entry_paths[16];

    function new(string name="tc_vector_miss_pressure_no_rm",uvm_component parent=null);
        super.new(name,parent);
    endfunction
    virtual function void build_phase(uvm_phase phase);
        super.build_phase(phase);
        // 父入口先设置无RM拓扑和既有已知排除；本用例只替换建表类型。
        uvm_factory::get().set_type_override_by_type(
            memblock_main_dispatch_auto_build_main_table_base_sequence::get_type(),
            memblock_miss_pressure_build_sequence::get_type());
        uvm_factory::get().set_type_override_by_type(
            memblock_vector_dispatch_xaction::get_type(),memblock_miss_pressure_trace_xaction::get_type());
        uvm_factory::get().set_type_override_by_type(
            dcache_mem__access_base_sequence::get_type(),memblock_miss_pressure_responder_trace::get_type());
    endfunction
    function logic read_bit(input string path);
        uvm_hdl_data_t raw;
        // 无valid的查询地址可以未初始化，组合ready也可能为X；保留四态，不伪造接纳。
        if(!uvm_hdl_read(path,raw))
            `uvm_fatal("MISS_PRESSURE_VISIBILITY",$sformatf("read failed %s",path))
        return raw[0];
    endfunction
    // 抽象职责：独立只读采样真实仲裁输入和entry有效位，不决定任何worker是否继续。
    task observe_pressure();
        virtual lintsissue_agent_agent_interface vif;
        logic v[3],r[3],q[3],entry_valid;
        bit entries_known;
        int unsigned occupied;
        string base_path;
        base_path="top_tb.U_MEMBLOCK.inner_dcache.dcache.missReadyGen.";
        if(!uvm_config_db#(virtual lintsissue_agent_agent_interface)::get(
            null,"uvm_test_top.env.u_lintsissue_agent_agent*","vif",vif))
            `uvm_fatal("MISS_PRESSURE_VISIBILITY","no service clock interface")
        for(int i=0;i<3;i++) begin
            ready_paths[3*i]={base_path,$sformatf("io_in_%0d_valid",i)};
            ready_paths[3*i+1]={base_path,$sformatf("io_in_%0d_ready",i)};
            ready_paths[3*i+2]={base_path,$sformatf("io_queryMQ_%0d_ready",i)};
        end
        for(int i=0;i<16;i++)
            entry_paths[i]=$sformatf("top_tb.U_MEMBLOCK.inner_dcache.dcache.missQueue.entries_%0d.req_valid",i);
        for(int i=0;i<9;i++) if(!uvm_hdl_check_path(ready_paths[i]))
            `uvm_fatal("MISS_PRESSURE_VISIBILITY",ready_paths[i])
        foreach(entry_paths[i]) if(!uvm_hdl_check_path(entry_paths[i]))
            `uvm_fatal("MISS_PRESSURE_VISIBILITY",entry_paths[i])
        forever begin
            @(negedge vif.clk); #1ns;
            if(vif.rst_n!==1'b1 || memblock_sync_pkg::reset_backend_done!==1'b1) continue;
            occupied=0;entries_known=1;
            for(int i=0;i<3;i++) begin
                v[i]=read_bit(ready_paths[3*i]);r[i]=read_bit(ready_paths[3*i+1]);q[i]=read_bit(ready_paths[3*i+2]);
                accepted[i]+=(v[i]===1'b1 && r[i]===1'b1);
                priority_denied[i]+=(v[i]===1'b1 && q[i]===1'b1 && r[i]===1'b0);
            end
            foreach(entry_paths[i]) begin
                entry_valid=read_bit(entry_paths[i]);
                if($isunknown(entry_valid)) entries_known=0;
                else occupied+=(entry_valid===1'b1);
            end
            sampled++;
            if(entries_known) begin
                full_cycles+=occupied==16;
                if(occupied>peak_entries) peak_entries=occupied;
            end else unknown_entry_samples++;
            // 专项诊断每1000拍只输出一个短摘要，fatal前保留压力证据，不打印全量状态。
            if(sampled%1000==0)
                `uvm_info("MISS_PRESSURE_SAMPLE",$sformatf("sample=%0d peak=%0d full=%0d denied2=%0d accepted2=%0d",
                    sampled,peak_entries,full_cycles,priority_denied[2],accepted[2]),UVM_NONE)
        end
    endtask
    virtual task main_phase(uvm_phase phase);
        sampled=0;full_cycles=0;peak_entries=0;unknown_entry_samples=0;
        foreach(accepted[i]) begin accepted[i]=0;priority_denied[i]=0;end
        fork : diagnostic_lifetime
            super.main_phase(phase);
            observe_pressure();
        join_any
        disable diagnostic_lifetime;
        `uvm_info("MISS_PRESSURE_RESULT",$sformatf("samples=%0d peak_entries=%0d full_cycles=%0d unknown_entry_samples=%0d priority_denied=%0d/%0d/%0d accepted=%0d/%0d/%0d P4_CREDIT=0 RM=NOT_RUN",
            sampled,peak_entries,full_cycles,unknown_entry_samples,priority_denied[0],priority_denied[1],priority_denied[2],
            accepted[0],accepted[1],accepted[2]),UVM_NONE)
    endtask
endclass
`endif
