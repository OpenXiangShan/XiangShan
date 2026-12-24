// 上升沿更新前记录实际握手，和模型事务通过全标签、队列分配代及时间核对。
longint unsigned s1tick = 0;
logic [22:0] s1prev_ptr;
logic [9:0] s1prev_exc;
logic [19:0] s1prev_smb;
final begin
    if (common_fd) begin
        $fdisplay(common_fd,"END %0d %0d",common_serial,s1tick);
        $fclose(common_fd);
    end
end
always @(posedge clk) begin : s1_readonly
    logic [22:0] ptr;
    logic [9:0] exc;
    logic [19:0] smb;
    s1tick = s1tick+1;
    if (!common_enabled || tc_if.rst_n !== 1'b1) begin
        s1prev_ptr='x; s1prev_exc='x; s1prev_smb='x;
    end else begin
        // 上升沿前的真实向量输入、LSQ 写数据和异常返回。只旁观，绝不驱动。
        if ($test$plusargs("vec_element_trace=1")) begin
            // FOF 尾操作由 VfofBuffer 直接消费，普通 DATA 走 ready 握手。
            if (U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_valid &&
                (U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_ready ||
                 (U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_isVleff &&
                  U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_lastUop &&
                  U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_uop_vlWen)))
                common_emit($sformatf("VPORT 0 %h %h %h %h %h %h %h %h %h %h",
                    {U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_flag,U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_uop_robIdx_value},
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vuopIdx,U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_uop_fuOpType,
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vstart,U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_src_4,
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_src_1,U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_src_3,
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_uop_vpu_vm,U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_isVecPartReplay,
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_0_bits_vecReplayMask));
            if (U_MEMBLOCK._inner_vsSplit_0_io_vstd_valid)
                common_emit($sformatf("VSTD 0 %h %h %h",
                    {U_MEMBLOCK._inner_vsSplit_0_io_vstd_bits_uop_sqIdx_flag,U_MEMBLOCK._inner_vsSplit_0_io_vstd_bits_uop_sqIdx_value},
                    U_MEMBLOCK._inner_vsSplit_0_io_vstd_bits_uop_fuOpType,U_MEMBLOCK._inner_vsSplit_0_io_vstd_bits_data));
            // FOF 尾操作由 VfofBuffer 直接消费，普通 DATA 走 ready 握手。
            if (U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_valid &&
                (U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_ready ||
                 (U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_isVleff &&
                  U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_lastUop &&
                  U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_uop_vlWen)))
                common_emit($sformatf("VPORT 1 %h %h %h %h %h %h %h %h %h %h",
                    {U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_flag,U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_uop_robIdx_value},
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vuopIdx,U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_uop_fuOpType,
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vstart,U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_src_4,
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_src_1,U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_src_3,
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_uop_vpu_vm,U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_isVecPartReplay,
                    U_MEMBLOCK.io_ooo_to_mem_issueVldu_1_bits_vecReplayMask));
            if (U_MEMBLOCK._inner_vsSplit_1_io_vstd_valid)
                common_emit($sformatf("VSTD 1 %h %h %h",
                    {U_MEMBLOCK._inner_vsSplit_1_io_vstd_bits_uop_sqIdx_flag,U_MEMBLOCK._inner_vsSplit_1_io_vstd_bits_uop_sqIdx_value},
                    U_MEMBLOCK._inner_vsSplit_1_io_vstd_bits_uop_fuOpType,U_MEMBLOCK._inner_vsSplit_1_io_vstd_bits_data));
            if (U_MEMBLOCK.inner_LoadUnit_0.io_vecldout_valid && U_MEMBLOCK.inner_LoadUnit_0.io_vecldout_bits_hasException)
                common_emit($sformatf("VFAULT 0 %h %h %h %h %h %h",
                    {U_MEMBLOCK.inner_LoadUnit_0.s3_in_uop_robIdx_flag,U_MEMBLOCK.inner_LoadUnit_0.s3_in_uop_robIdx_value},
                    {U_MEMBLOCK.inner_LoadUnit_0.s3_in_uop_lqIdx_flag,U_MEMBLOCK.inner_LoadUnit_0.s3_in_uop_lqIdx_value},
                    U_MEMBLOCK.inner_LoadUnit_0.s3_in_uop_uopIdx,U_MEMBLOCK.inner_LoadUnit_0.io_vecldout_bits_elemIdx,
                    U_MEMBLOCK.inner_LoadUnit_0.io_vecldout_bits_vstart,U_MEMBLOCK.inner_LoadUnit_0.io_vecldout_bits_vaddr));
            if (U_MEMBLOCK.inner_LoadUnit_1.io_vecldout_valid && U_MEMBLOCK.inner_LoadUnit_1.io_vecldout_bits_hasException)
                common_emit($sformatf("VFAULT 1 %h %h %h %h %h %h",
                    {U_MEMBLOCK.inner_LoadUnit_1.s3_in_uop_robIdx_flag,U_MEMBLOCK.inner_LoadUnit_1.s3_in_uop_robIdx_value},
                    {U_MEMBLOCK.inner_LoadUnit_1.s3_in_uop_lqIdx_flag,U_MEMBLOCK.inner_LoadUnit_1.s3_in_uop_lqIdx_value},
                    U_MEMBLOCK.inner_LoadUnit_1.s3_in_uop_uopIdx,U_MEMBLOCK.inner_LoadUnit_1.io_vecldout_bits_elemIdx,
                    U_MEMBLOCK.inner_LoadUnit_1.io_vecldout_bits_vstart,U_MEMBLOCK.inner_LoadUnit_1.io_vecldout_bits_vaddr));
            if (U_MEMBLOCK.inner_LoadUnit_2.io_vecldout_valid && U_MEMBLOCK.inner_LoadUnit_2.io_vecldout_bits_hasException)
                common_emit($sformatf("VFAULT 2 %h %h %h %h %h %h",
                    {U_MEMBLOCK.inner_LoadUnit_2.s3_in_uop_robIdx_flag,U_MEMBLOCK.inner_LoadUnit_2.s3_in_uop_robIdx_value},
                    {U_MEMBLOCK.inner_LoadUnit_2.s3_in_uop_lqIdx_flag,U_MEMBLOCK.inner_LoadUnit_2.s3_in_uop_lqIdx_value},
                    U_MEMBLOCK.inner_LoadUnit_2.s3_in_uop_uopIdx,U_MEMBLOCK.inner_LoadUnit_2.io_vecldout_bits_elemIdx,
                    U_MEMBLOCK.inner_LoadUnit_2.io_vecldout_bits_vstart,U_MEMBLOCK.inner_LoadUnit_2.io_vecldout_bits_vaddr));
        end
        ptr={{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_robHeadPtr_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_robHeadPtr_value},{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_stAddrReadySqPtr_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_stAddrReadySqPtr_value},{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_stIssuePtr_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_stIssuePtr_value}};
        exc={U_MEMBLOCK.inner_lsq.storeQueue.vecExceptionFlag_valid,{U_MEMBLOCK.inner_lsq.storeQueue.vecExceptionFlag_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.storeQueue.vecExceptionFlag_bits_robIdx_value}};
        smb={U_MEMBLOCK.inner_storeMisalignBuffer.req_valid,U_MEMBLOCK.inner_storeMisalignBuffer.cross4KBPageBoundary,U_MEMBLOCK.inner_storeMisalignBuffer.req_isvec,U_MEMBLOCK.inner_storeMisalignBuffer.io_sqControl_toStoreQueue_crossPageCanDeq,{U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_robIdx_flag,U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_robIdx_value},{U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_sqIdx_flag,U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_sqIdx_value}};
        if (ptr !== s1prev_ptr)
            common_emit($sformatf("HW %0d P %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_robHeadPtr_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_robHeadPtr_value},{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_stAddrReadySqPtr_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_stAddrReadySqPtr_value},{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_stIssuePtr_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_stIssuePtr_value}));
        if (exc !== s1prev_exc || U_MEMBLOCK.inner_lsq.storeQueue.vecExceptionFlagCancel)
            common_emit($sformatf("HW %0d X %h %h %h",s1tick,U_MEMBLOCK.inner_lsq.storeQueue.vecExceptionFlag_valid,{U_MEMBLOCK.inner_lsq.storeQueue.vecExceptionFlag_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.storeQueue.vecExceptionFlag_bits_robIdx_value},U_MEMBLOCK.inner_lsq.storeQueue.vecExceptionFlagCancel));
        if (U_MEMBLOCK.inner_lsq.storeQueue.io_exceptionRedirect_valid)
            common_emit($sformatf("HW %0d T %h",s1tick,{U_MEMBLOCK.inner_lsq.storeQueue.io_exceptionRedirect_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.storeQueue.io_exceptionRedirect_bits_robIdx_value}));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_redirect_valid)
            common_emit($sformatf("HW %0d R %h %h",s1tick,{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_redirect_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_redirect_bits_robIdx_value},U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_redirect_bits_level));
        if (smb !== s1prev_smb || (U_MEMBLOCK.inner_storeMisalignBuffer.req_valid && U_MEMBLOCK.inner_storeMisalignBuffer.cross4KBPageBoundary && (U_MEMBLOCK.inner_storeMisalignBuffer.io_sqControl_toStoreMisalignBuffer_doDeq || U_MEMBLOCK.inner_storeMisalignBuffer.io_redirect_valid)))
            common_emit($sformatf("HW %0d M %h %h %h %h %h %h %h %h %h %h %h",s1tick,U_MEMBLOCK.inner_storeMisalignBuffer.req_valid,U_MEMBLOCK.inner_storeMisalignBuffer.cross4KBPageBoundary,U_MEMBLOCK.inner_storeMisalignBuffer.req_isvec,{U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_robIdx_flag,U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_robIdx_value},{U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_sqIdx_flag,U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_sqIdx_value},U_MEMBLOCK.inner_storeMisalignBuffer.io_sqControl_toStoreQueue_crossPageCanDeq,{U_MEMBLOCK.inner_storeMisalignBuffer.io_sqControl_toStoreMisalignBuffer_cmtPtr_flag,U_MEMBLOCK.inner_storeMisalignBuffer.io_sqControl_toStoreMisalignBuffer_cmtPtr_value},U_MEMBLOCK.inner_storeMisalignBuffer.io_sqControl_toStoreMisalignBuffer_doDeq,U_MEMBLOCK.inner_storeMisalignBuffer.io_redirect_valid,U_MEMBLOCK.inner_storeMisalignBuffer.req_vaddr,U_MEMBLOCK.inner_storeMisalignBuffer.io_sqControl_toStoreQueue_paddr));
        if (U_MEMBLOCK.inner_storeMisalignBuffer.req_valid && U_MEMBLOCK.inner_storeMisalignBuffer.cross4KBPageBoundary && U_MEMBLOCK.inner_storeMisalignBuffer.io_splitStoreResp_valid)
            common_emit($sformatf("HW %0d B %h %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_robIdx_flag,U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_robIdx_value},{U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_sqIdx_flag,U_MEMBLOCK.inner_storeMisalignBuffer.req_uop_sqIdx_value},U_MEMBLOCK.inner_storeMisalignBuffer.curPtr,U_MEMBLOCK.inner_storeMisalignBuffer.io_splitStoreResp_bits_paddr,U_MEMBLOCK.inner_storeMisalignBuffer.io_splitStoreResp_bits_need_rep,U_MEMBLOCK.inner_storeMisalignBuffer.hasException,U_MEMBLOCK.inner_storeMisalignBuffer.isUncache));
        if (U_MEMBLOCK.inner_lsq.io_enq_req_0_valid && !U_MEMBLOCK.inner_lsq.storeQueue.enqCancel_0)
            common_emit($sformatf("HW %0d E %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.io_enq_req_0_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_0_bits_robIdx_value},U_MEMBLOCK.inner_lsq.io_enq_req_0_bits_uopIdx,U_MEMBLOCK.inner_lsq.io_enq_req_0_bits_fuType,U_MEMBLOCK.inner_lsq.io_enq_needAlloc_0,U_MEMBLOCK.inner_lsq.io_enq_req_0_bits_numLsElem,{U_MEMBLOCK.inner_lsq.io_enq_req_0_bits_sqIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_0_bits_sqIdx_value}));
        if (U_MEMBLOCK.inner_lsq.io_enq_req_1_valid && !U_MEMBLOCK.inner_lsq.storeQueue.enqCancel_1)
            common_emit($sformatf("HW %0d E %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.io_enq_req_1_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_1_bits_robIdx_value},U_MEMBLOCK.inner_lsq.io_enq_req_1_bits_uopIdx,U_MEMBLOCK.inner_lsq.io_enq_req_1_bits_fuType,U_MEMBLOCK.inner_lsq.io_enq_needAlloc_1,U_MEMBLOCK.inner_lsq.io_enq_req_1_bits_numLsElem,{U_MEMBLOCK.inner_lsq.io_enq_req_1_bits_sqIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_1_bits_sqIdx_value}));
        if (U_MEMBLOCK.inner_lsq.io_enq_req_2_valid && !U_MEMBLOCK.inner_lsq.storeQueue.enqCancel_2)
            common_emit($sformatf("HW %0d E %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.io_enq_req_2_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_2_bits_robIdx_value},U_MEMBLOCK.inner_lsq.io_enq_req_2_bits_uopIdx,U_MEMBLOCK.inner_lsq.io_enq_req_2_bits_fuType,U_MEMBLOCK.inner_lsq.io_enq_needAlloc_2,U_MEMBLOCK.inner_lsq.io_enq_req_2_bits_numLsElem,{U_MEMBLOCK.inner_lsq.io_enq_req_2_bits_sqIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_2_bits_sqIdx_value}));
        if (U_MEMBLOCK.inner_lsq.io_enq_req_3_valid && !U_MEMBLOCK.inner_lsq.storeQueue.enqCancel_3)
            common_emit($sformatf("HW %0d E %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.io_enq_req_3_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_3_bits_robIdx_value},U_MEMBLOCK.inner_lsq.io_enq_req_3_bits_uopIdx,U_MEMBLOCK.inner_lsq.io_enq_req_3_bits_fuType,U_MEMBLOCK.inner_lsq.io_enq_needAlloc_3,U_MEMBLOCK.inner_lsq.io_enq_req_3_bits_numLsElem,{U_MEMBLOCK.inner_lsq.io_enq_req_3_bits_sqIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_3_bits_sqIdx_value}));
        if (U_MEMBLOCK.inner_lsq.io_enq_req_4_valid && !U_MEMBLOCK.inner_lsq.storeQueue.enqCancel_4)
            common_emit($sformatf("HW %0d E %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.io_enq_req_4_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_4_bits_robIdx_value},U_MEMBLOCK.inner_lsq.io_enq_req_4_bits_uopIdx,U_MEMBLOCK.inner_lsq.io_enq_req_4_bits_fuType,U_MEMBLOCK.inner_lsq.io_enq_needAlloc_4,U_MEMBLOCK.inner_lsq.io_enq_req_4_bits_numLsElem,{U_MEMBLOCK.inner_lsq.io_enq_req_4_bits_sqIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_4_bits_sqIdx_value}));
        if (U_MEMBLOCK.inner_lsq.io_enq_req_5_valid && !U_MEMBLOCK.inner_lsq.storeQueue.enqCancel_5)
            common_emit($sformatf("HW %0d E %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.io_enq_req_5_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_5_bits_robIdx_value},U_MEMBLOCK.inner_lsq.io_enq_req_5_bits_uopIdx,U_MEMBLOCK.inner_lsq.io_enq_req_5_bits_fuType,U_MEMBLOCK.inner_lsq.io_enq_needAlloc_5,U_MEMBLOCK.inner_lsq.io_enq_req_5_bits_numLsElem,{U_MEMBLOCK.inner_lsq.io_enq_req_5_bits_sqIdx_flag,U_MEMBLOCK.inner_lsq.io_enq_req_5_bits_sqIdx_value}));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_req_valid && U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_req_ready)
            common_emit($sformatf("HW %0d Q %h %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_req_bits_uop_robIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_req_bits_uop_robIdx_value},{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_req_bits_uop_sqIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_req_bits_uop_sqIdx_value},U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_req_bits_paddr,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_req_bits_mask,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.needEnqueue_0,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_req_bits_data_valid,0));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_0_revoke)
            common_emit($sformatf("HW %0d V %h",s1tick,0));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_req_valid && U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_req_ready)
            common_emit($sformatf("HW %0d Q %h %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_req_bits_uop_robIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_req_bits_uop_robIdx_value},{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_req_bits_uop_sqIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_req_bits_uop_sqIdx_value},U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_req_bits_paddr,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_req_bits_mask,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.needEnqueue_1,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_req_bits_data_valid,1));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_1_revoke)
            common_emit($sformatf("HW %0d V %h",s1tick,1));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_req_valid && U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_req_ready)
            common_emit($sformatf("HW %0d Q %h %h %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_req_bits_uop_robIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_req_bits_uop_robIdx_value},{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_req_bits_uop_sqIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_req_bits_uop_sqIdx_value},U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_req_bits_paddr,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_req_bits_mask,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.needEnqueue_2,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_req_bits_data_valid,2));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_query_2_revoke)
            common_emit($sformatf("HW %0d V %h",s1tick,2));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_0_valid)
            common_emit($sformatf("HW %0d S %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_0_bits_uop_robIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_0_bits_uop_robIdx_value},U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_0_bits_paddr,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_0_bits_mask,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_0_bits_miss,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_0_bits_wlineflag));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_rollback_0_valid)
            common_emit($sformatf("HW %0d L %h",s1tick,{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_rollback_0_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_rollback_0_bits_robIdx_value}));
        if (U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_valid)
            common_emit($sformatf("HW %0d F %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_bits_robidx_flag,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_bits_robidx_value},U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_bits_uopidx,{U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_bits_exceptionVec_3,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_bits_exceptionVec_6,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_bits_exceptionVec_7,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_bits_exceptionVec_15,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_bits_exceptionVec_19,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_0_bits_exceptionVec_23}));
        if (U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_0_valid && U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_0_ready)
            common_emit($sformatf("HW %0d W %h %h %h %h",s1tick,U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_0_bits_vaddr,U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_0_bits_addr,U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_0_bits_mask,U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_0_bits_vecValid));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_1_valid)
            common_emit($sformatf("HW %0d S %h %h %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_1_bits_uop_robIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_1_bits_uop_robIdx_value},U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_1_bits_paddr,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_1_bits_mask,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_1_bits_miss,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_storeIn_1_bits_wlineflag));
        if (U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_rollback_1_valid)
            common_emit($sformatf("HW %0d L %h",s1tick,{U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_rollback_1_bits_robIdx_flag,U_MEMBLOCK.inner_lsq.loadQueue.loadQueueRAW.io_rollback_1_bits_robIdx_value}));
        if (U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_valid)
            common_emit($sformatf("HW %0d F %h %h %h",s1tick,{U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_bits_robidx_flag,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_bits_robidx_value},U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_bits_uopidx,{U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_bits_exceptionVec_3,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_bits_exceptionVec_6,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_bits_exceptionVec_7,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_bits_exceptionVec_15,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_bits_exceptionVec_19,U_MEMBLOCK.inner_lsq.storeQueue.io_vecFeedback_1_bits_exceptionVec_23}));
        if (U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_1_valid && U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_1_ready)
            common_emit($sformatf("HW %0d W %h %h %h %h",s1tick,U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_1_bits_vaddr,U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_1_bits_addr,U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_1_bits_mask,U_MEMBLOCK.inner_lsq.storeQueue.io_sbuffer_1_bits_vecValid));

        s1prev_ptr=ptr; s1prev_exc=exc; s1prev_smb=smb;
    end
end
