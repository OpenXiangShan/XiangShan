/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xiangshan.mem

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import utils._
import utility._
import xiangshan._
import xiangshan.ExceptionNO._
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.backend.fu.FuConfig.MouCfg
import xiangshan.backend.fu.FuType
import xiangshan.backend.Bundles.{DynInst, ExceptionInfo, ExuInput, ExuOutput, MemWriteBack}
import xiangshan.backend.fu.NewCSR.TriggerUtil
import xiangshan.backend.fu.util.SdtrigExt
import xiangshan.backend.exu.ExeUnitParams
import xiangshan.mem.Bundles._
import xiangshan.cache.mmu.Pbmt
import xiangshan.cache.{AtomicWordIO, HasDCacheParameters, MemoryOpConstants, TLError}
import xiangshan.cache.mmu.{TlbCmd, TlbRequestIO}
import xiangshan.tracertl.{TraceRTLChoose, TraceRTLDontCareValue}
import difftest._

class AtomicsUnit(val param: ExeUnitParams)(implicit p: Parameters) extends XSModule
  with MemoryOpConstants
  with HasDCacheParameters
  with SdtrigExt{

  val io = IO(new Bundle() {
    val hartId        = Input(UInt(hartIdLen.W))
    val in            = Flipped(Decoupled(new ExuInput(param)))
    val storeDataIn   = Flipped(Vec(StdCnt, Valid(new ExuInput(moudParam))))
    // AtomicsUnit re-uses lda port to write back
    val out           = new MemWriteBack(ldaParams.head)
    val dcache        = new AtomicWordIO
    val dtlb          = new TlbRequestIO(2)
    val pmpResp       = Flipped(new PMPRespBundle())
    val flush_sbuffer = new SbufferFlushBundle
    val feedbackSlow  = ValidIO(new RSFeedback)
    val redirect      = Flipped(ValidIO(new Redirect))
    val exceptionInfo = ValidIO(new MemExceptionInfo)
    val csrCtrl       = Flipped(new CustomCSRCtrlIO)
  })
  io.in.bits.debug_seqNum.foreach(x => PerfCCT.updateInstPos(x, PerfCCT.InstPos.AtFU.id.U, io.in.valid, clock, reset))
  //-------------------------------------------------------
  // Atomics Memory Accsess FSM
  //-------------------------------------------------------
  val List(
    s_invalid,
    s_tlb_and_flush_sbuffer_req,
    s_pm,
    s_wait_flush_sbuffer_resp,
    s_cache_req,
    s_cache_resp,
    s_cache_resp_latch,
    s_finish,
    s_finish2,
    s_extra_wb2,
    s_extra_wb,
  ) = Enum(11)
  val state = RegInit(s_invalid)
  val out_valid = RegInit(false.B)
  val data_valid = RegInit(false.B)

  val uop = Reg(new DynInst)
  val isLr = LSUOpType.isLr(uop.fuOpType)
  val isSc = LSUOpType.isSc(uop.fuOpType)
  val isAMOCAS = LSUOpType.isAMOCAS(uop.fuOpType)
  val amoSize = LSUOpType.amoSize(uop.fuOpType)
  val isNotLr = !isLr
  val isNotSc = !isSc
  // AMOCAS.Q needs to write two int registers, therefore backend issues two sta uops for AMOCAS.Q.
  // `pdest2` is used to record the pdest of the second uop
  val pdest1, pdest2 = Reg(UInt(PhyRegIdxWidth.W))
  val pdest1Valid, pdest2Valid = RegInit(false.B)
  /**
    * The # of std uops that an atomic instruction require, also the # of write-back:
    * (1) For AMOs (except AMOCAS) and LR/SC, 1 std uop is wanted: X(rs2) with uopIdx = 0
    * (2) For AMOCAS.B/H/W/D, 2 std uops are wanted: X(rd), X(rs2) with uopIdx = 0, 1
    * (3) For AMOCAS.Q, 4 std uops are wanted: X(rd), X(rs2), X(rd+1), X(rs2+1) with uopIdx = 0, 1, 2, 3
    * stds are not needed for write-back.
    *
    * The # of sta uops that an atomic instruction require:
    * (1) For AMOs(except AMOCAS.Q) and LR/SC, 1 sta uop is wanted: X(rs1) with uopIdx = 0
    * (2) For AMOCAS.Q, 2 sta uop is wanted: X(rs1)*2 with uopIdx = 0, 2
    */
  val rs1, rs2_l, rs2_h, rd_l, rd_h = Reg(UInt(XLEN.W))
  val stds = Seq(rd_l, rs2_l, rd_h, rs2_h)
  val rs2 = Cat(rs2_h, Mux(isAMOCAS, rs2_l, stds.head))
  val rd = Cat(rd_h, rd_l)
  val stdCnt = RegInit(0.U(log2Ceil(stds.length + 1).W))

  val exceptionVec = RegInit(ExceptSparseVec.zeros(param.exceptionOut))
  val trigger = RegInit(TriggerAction.None)
  val atom_override_xtval = RegInit(false.B)
  val have_sent_first_tlb_req = RegInit(false.B)
  // paddr after translation
  val paddr = Reg(UInt())
  val gpaddr = Reg(UInt())
  val vaddr = rs1

  val is_mmio = Reg(Bool())
  val isForVSnonLeafPTE = Reg(Bool())

  // dcache response data
  val resp_data = Reg(UInt())
  val resp_data_wire = WireInit(0.U)
  val success = Reg(Bool())
  // sbuffer is empty or not
  val sbuffer_empty = io.flush_sbuffer.empty

  // Only the least significant AMOFuOpWidth bits of fuOpType are used,
  // therefore the MSBs are reused to identify uopIdx
  val stdUopIdxs = io.storeDataIn.map(x => LSUOpType.getAmocasUopIdx(x.bits.fuOpType))
  val staUopIdx = LSUOpType.getAmocasUopIdx(io.in.bits.fuOpType)

  // assign default value to output signals
  io.in.ready          := false.B

  io.dcache.req.valid  := false.B
  io.dcache.req.bits   := DontCare

  io.dtlb.req.valid    := false.B
  io.dtlb.req.bits     := DontCare
  // TODO: Should be fixed later; see https://github.com/OpenXiangShan/XiangShan/pull/5610
  io.dtlb.req.bits.frm_mabuf := false.B
  io.dtlb.req_kill     := false.B
  io.dtlb.resp.ready   := true.B

  io.flush_sbuffer.valid := false.B
  io.flush_sbuffer.isCmo := false.B

  when (state === s_invalid) {
    when (io.in.fire) {
      uop := io.in.bits.toDynInst()
      rs1 := TraceRTLChoose(io.in.bits.src(0), SignExt(io.in.bits.toDynInst().tracertlInfo.get.memoryAddrVA, XLEN))
      state := s_tlb_and_flush_sbuffer_req
      have_sent_first_tlb_req := false.B
    }
  }

  when (io.in.fire) {
    val pdest = io.in.bits.pdest
    when (staUopIdx === 0.U) {
      pdest1Valid := true.B
      pdest1 := pdest
    }.elsewhen (staUopIdx === 2.U) {
      pdest2Valid := true.B
      pdest2 := pdest
    }.otherwise {
      assert(false.B, "unrecognized sta uopIdx")
    }
  }

  stds.zipWithIndex.foreach { case (data, i) =>
    val sels = io.storeDataIn.zip(stdUopIdxs).map { case (in, uopIdx) =>
      val sel = in.fire && uopIdx === i.U
      when (sel) { data := in.bits.src(0) }
      sel
    }
    OneHot.checkOneHot(sels)
  }
  stdCnt := stdCnt + PopCount(io.storeDataIn.map(_.fire))

  val StdCntNCAS = 1 // LR/SC and AMO need only 1 src besides rs1
  val StdCntCASNotQ = 2 // AMOCAS.B/H/W/D needs 2 src regs (rs2 and rd) besides rs1
  val StdCntCASQ = 4 // AMOCAS.Q needs 4 src regs (rs2, rs2+1, rd, rd+1) besides rs1
  when (!data_valid) {
    data_valid := state =/= s_invalid && (
      LSUOpType.isAMOCASQ(uop.fuOpType) && stdCnt === StdCntCASQ.U ||
      LSUOpType.isAMOCASNotQ(uop.fuOpType) && stdCnt === StdCntCASNotQ.U ||
      !isAMOCAS && stdCnt === StdCntNCAS.U
    )
  }
  assert(stdCnt <= stds.length.U, "unexpected std")
  assert(!(Cat(io.storeDataIn.map(_.fire)).orR && data_valid), "atomic unit re-receive data")

  // atomic trigger
  val csrCtrl = io.csrCtrl
  val tdata = Reg(Vec(TriggerNum, new MatchTriggerIO))
  val tEnableVec = RegInit(VecInit(Seq.fill(TriggerNum)(false.B)))
  tEnableVec := csrCtrl.memTrigger.tEnableVec
  when (csrCtrl.memTrigger.tUpdate.valid) {
    tdata(csrCtrl.memTrigger.tUpdate.bits.addr) := csrCtrl.memTrigger.tUpdate.bits.tdata
  }

  val debugMode = csrCtrl.memTrigger.debugMode
  val triggerCanRaiseBpExp = csrCtrl.memTrigger.triggerCanRaiseBpExp
  val backendTriggerTimingVec = VecInit(tdata.map(_.timing))
  val backendTriggerChainVec = VecInit(tdata.map(_.chain))
  val backendTriggerHitVec = WireInit(VecInit(Seq.fill(TriggerNum)(false.B)))
  val backendTriggerCanFireVec = RegInit(VecInit(Seq.fill(TriggerNum)(false.B)))

  assert(state === s_invalid ||
    LSUOpType.amoSizeIs(_.B)(uop.fuOpType) ||
    LSUOpType.amoSizeIs(_.H)(uop.fuOpType) ||
    LSUOpType.amoSizeIs(_.W)(uop.fuOpType) ||
    LSUOpType.amoSizeIs(_.D)(uop.fuOpType) ||
    LSUOpType.amoSizeIs(_.Q)(uop.fuOpType),
    "Unsupported atomic operation size"
  )

  // store trigger
  val store_hit = Wire(Vec(TriggerNum, Bool()))
  for (j <- 0 until TriggerNum) {
    store_hit(j) := !tdata(j).select && !debugMode && isNotLr && TriggerCmp(
      vaddr,
      tdata(j).tdata2,
      tdata(j).matchType,
      tEnableVec(j) && tdata(j).store
    )
  }
  // load trigger
  val load_hit = Wire(Vec(TriggerNum, Bool()))
  for (j <- 0 until TriggerNum) {
    load_hit(j) := !tdata(j).select && !debugMode && isNotSc && TriggerCmp(
      vaddr,
      tdata(j).tdata2,
      tdata(j).matchType,
      tEnableVec(j) && tdata(j).load
    )
  }
  backendTriggerHitVec := store_hit.zip(load_hit).map { case (sh, lh) => sh || lh }
  // triggerCanFireVec will update at T+1
  TriggerCheckCanFire(TriggerNum, backendTriggerCanFireVec, backendTriggerHitVec,
    backendTriggerTimingVec, backendTriggerChainVec)

  val actionVec = VecInit(tdata.map(_.action))
  val triggerAction = Wire(TriggerAction())
  TriggerUtil.triggerActionGen(triggerAction, backendTriggerCanFireVec, actionVec, triggerCanRaiseBpExp, isMem = true)
  val triggerBreakpoint = TriggerAction.isBreakpoint(triggerAction)

  // tlb translation, manipulating signals && deal with exception
  // at the same time, flush sbuffer
  when (state === s_tlb_and_flush_sbuffer_req) {
    // do not accept tlb resp in the first cycle
    // this limition is for hw prefetcher
    // when !have_sent_first_tlb_req, tlb resp may come from hw prefetch
    have_sent_first_tlb_req := true.B

    when (io.dtlb.resp.fire && have_sent_first_tlb_req) {
      paddr   := TraceRTLChoose(io.dtlb.resp.bits.paddr(0), SignExt(uop.tracertlInfo.get.memoryAddrPA, PAddrBits))
      gpaddr  := TraceRTLChoose(io.dtlb.resp.bits.gpaddr(0), SignExt(uop.tracertlInfo.get.memoryAddrPA, PAddrBits))
      vaddr   := TraceRTLChoose(io.dtlb.resp.bits.fullva, vaddr)
      isForVSnonLeafPTE := io.dtlb.resp.bits.isForVSnonLeafPTE
      // exception handling
      val addrAligned = LookupTree(amoSize, List(
        LSUOpType.AMOSize.B.U -> true.B,
        LSUOpType.AMOSize.H.U -> (vaddr(0) === 0.U),
        LSUOpType.AMOSize.W.U -> (vaddr(1,0) === 0.U),
        LSUOpType.AMOSize.D.U -> (vaddr(2,0) === 0.U),
        LSUOpType.AMOSize.Q.U -> (vaddr(3,0) === 0.U)
      ))
      // TraceRTL raises no exceptions: select the trace value where it is set.
      exceptionVec(loadAddrMisaligned)  := TraceRTLDontCareValue(!addrAligned && isLr)
      exceptionVec(storeAddrMisaligned) := TraceRTLDontCareValue(!addrAligned && !isLr)
      exceptionVec(storePageFault)      := TraceRTLDontCareValue(io.dtlb.resp.bits.excp(0).pf.st)
      exceptionVec(loadPageFault)       := TraceRTLDontCareValue(io.dtlb.resp.bits.excp(0).pf.ld)
      exceptionVec(storeAccessFault)    := TraceRTLDontCareValue(io.dtlb.resp.bits.excp(0).af.st)
      exceptionVec(loadAccessFault)     := TraceRTLDontCareValue(io.dtlb.resp.bits.excp(0).af.ld)
      exceptionVec(storeGuestPageFault) := TraceRTLDontCareValue(io.dtlb.resp.bits.excp(0).gpf.st)
      exceptionVec(loadGuestPageFault)  := TraceRTLDontCareValue(io.dtlb.resp.bits.excp(0).gpf.ld)

      exceptionVec(breakPoint) := TraceRTLDontCareValue(triggerBreakpoint)
      trigger                  := triggerAction

      when (!io.dtlb.resp.bits.miss) {
        when (!addrAligned || triggerBreakpoint) {
          // NOTE: when addrAligned or trigger fire, do not need to wait tlb actually
          // check for miss aligned exceptions, tlb exception are checked next cycle for timing
          // if there are exceptions, no need to execute it
          state := s_finish
          out_valid := true.B
          atom_override_xtval := TraceRTLChoose(true.B, false.B)
        }.otherwise {
          state := s_pm
        }
      }
    }
  }

  val pbmtReg = RegEnable(io.dtlb.resp.bits.pbmt(0), io.dtlb.resp.fire && !io.dtlb.resp.bits.miss)
  when (state === s_pm) {
    val pmp = WireInit(io.pmpResp)
    is_mmio := Pbmt.isIO(pbmtReg) || (Pbmt.isPMA(pbmtReg) && pmp.mmio)

    // NOTE: only handle load/store exception here, if other exception happens, don't send here
    val exception_va = exceptionVec(storePageFault) || exceptionVec(loadPageFault) ||
      exceptionVec(storeGuestPageFault) || exceptionVec(loadGuestPageFault) ||
      exceptionVec(storeAccessFault) || exceptionVec(loadAccessFault)
    val exception_pa_mmio_nc = pmp.mmio || Pbmt.isIO(pbmtReg) || Pbmt.isNC(pbmtReg)
    // TraceRTL raises no exceptions: select the trace value where it is set.
    val exception_pa = TraceRTLDontCareValue(pmp.st || pmp.ld || exception_pa_mmio_nc)
    when (exception_va || exception_pa) {
      state := s_finish
      out_valid := true.B
      atom_override_xtval := TraceRTLChoose(true.B, false.B)
    }.otherwise {
      // if sbuffer has been flushed, go to query dcache, otherwise wait for sbuffer.
      state := Mux(sbuffer_empty, s_cache_req, s_wait_flush_sbuffer_resp);
    }
    // update storeAccessFault bit
    exceptionVec(loadAccessFault) := TraceRTLDontCareValue(exceptionVec(loadAccessFault) ||
      (pmp.ld || exception_pa_mmio_nc) && isLr)
    exceptionVec(storeAccessFault) := TraceRTLDontCareValue(exceptionVec(storeAccessFault) || pmp.st ||
      (pmp.ld || exception_pa_mmio_nc) && !isLr)
    // if used atomic access mmio region, should report *accessFault first.
    exceptionVec(loadAddrMisaligned)  := exceptionVec(loadAddrMisaligned) && TraceRTLDontCareValue(!exception_pa_mmio_nc)
    exceptionVec(storeAddrMisaligned) := exceptionVec(storeAddrMisaligned) && TraceRTLDontCareValue(!exception_pa_mmio_nc)
  }

  when (state === s_wait_flush_sbuffer_resp) {
    when (sbuffer_empty) {
      state := s_cache_req
    }
  }

  def genWdataAMO(data: UInt, sizeEncode: UInt): UInt = {
    require(sizeEncode.getWidth == LSUOpType.AMOSize.width)
    LookupTree(sizeEncode, List(
      LSUOpType.AMOSize.B.U -> Fill(16, data(7, 0)),
      LSUOpType.AMOSize.H.U -> Fill(8, data(15, 0)),
      LSUOpType.AMOSize.W.U -> Fill(4, data(31, 0)),
      LSUOpType.AMOSize.D.U -> Fill(2, data(63, 0)),
      LSUOpType.AMOSize.Q.U -> data(127, 0)
    ))
  }

  def genWmaskAMO(addr: UInt, sizeEncode: UInt): UInt = {
    require(sizeEncode.getWidth == LSUOpType.AMOSize.width)
    /**
      * `MainPipeReq` uses `word_idx` to recognize which 64-bits data bank to operate on. Double-word atomics are
      * always 8B aligned and quad-word atomics are always 16B aligned except for misaligned exception, therefore
      * `word_idx` is enough and there is no need to shift according address. B/H/W atomics use address LSBs to
      * shift their mask inside a 64-bits aligned range.
      */
    LookupTree(sizeEncode, List(
      LSUOpType.AMOSize.B.U -> (1.U(QuadWordBytes.W) << addr(2,0)),
      LSUOpType.AMOSize.H.U -> (3.U(QuadWordBytes.W) << addr(2,0)),
      LSUOpType.AMOSize.W.U -> ("hf".U(QuadWordBytes.W) << addr(2,0)),
      LSUOpType.AMOSize.D.U -> "hff".U(QuadWordBytes.W),
      LSUOpType.AMOSize.Q.U -> "hffff".U(QuadWordBytes.W)
    ))
  }

  val dcache_resp_data  = Reg(UInt())
  val dcache_resp_id    = Reg(UInt())
  val dcache_resp_tl_error = Reg(new TLError())

  when (state === s_cache_req) {
    when (io.dcache.req.fire) {
      state := s_cache_resp
    }
    if (env.TraceRTLMode) {
      // TraceRTL has no memory data: skip the dcache access and respond as
      // soon as the store data is valid.
      when (data_valid) {
        dcache_resp_data := 0.U
        dcache_resp_id := true.B
        dcache_resp_tl_error := 0.U.asTypeOf(dcache_resp_tl_error)
        state := s_cache_resp_latch
      }
    }
  }

  when (state === s_cache_resp) {
    // when not miss
    // everything is OK, simply send response back to sbuffer
    // when miss and not replay
    // wait for missQueue to handling miss and replaying our request
    // when miss and replay
    // req missed and fail to enter missQueue, manually replay it later
    // TODO: add assertions:
    // 1. add a replay delay counter?
    // 2. when req gets into MissQueue, it should not miss any more
    when (io.dcache.resp.fire) {
      when (io.dcache.resp.bits.miss) {
        when (io.dcache.resp.bits.replay) {
          state := s_cache_req
        }
      }.otherwise {
        dcache_resp_data := io.dcache.resp.bits.data
        dcache_resp_id := io.dcache.resp.bits.id
        dcache_resp_tl_error := io.dcache.resp.bits.tl_error
        state := s_cache_resp_latch
      }
    }
  }

  when (state === s_cache_resp_latch) {
    success := dcache_resp_id
    val rdataSel = dcache_resp_data >> (paddr(2, 0) << 3)

    resp_data_wire := Mux(
      isSc,
      dcache_resp_data,
      LookupTree(amoSize, List(
        LSUOpType.AMOSize.B.U -> SignExt(rdataSel(7, 0), QuadWordBits),
        LSUOpType.AMOSize.H.U -> SignExt(rdataSel(15, 0), QuadWordBits),
        LSUOpType.AMOSize.W.U -> SignExt(rdataSel(31, 0), QuadWordBits),
        LSUOpType.AMOSize.D.U -> SignExt(rdataSel(63, 0), QuadWordBits),
        LSUOpType.AMOSize.Q.U -> rdataSel
      ))
    )

    val canTriggerCacheError = dcache_resp_tl_error.asUInt.orR && io.csrCtrl.cacheErrorEnable

    exceptionVec(loadAccessFault)  := canTriggerCacheError && isLr && dcache_resp_tl_error.tl_denied
    exceptionVec(storeAccessFault) := canTriggerCacheError && !isLr && dcache_resp_tl_error.tl_denied
    exceptionVec(hardwareError)    := canTriggerCacheError && dcache_resp_tl_error.tl_corrupt && !dcache_resp_tl_error.tl_denied

    resp_data := resp_data_wire
    state := s_finish
    out_valid := true.B
  }

  when (state === s_finish) {
    when (io.out.toRob.fire) {
      when (LSUOpType.isAMOCASQ(uop.fuOpType)) {
        // enter `s_finish2` to write the 2nd uop back
        state := s_finish2
        out_valid := true.B
      }.elsewhen (LSUOpType.isAMOCASNotQ(uop.fuOpType)) {
        // enter `s_extra_wb` to write back the extra std uops
        state := s_extra_wb
        out_valid := true.B
      }.otherwise {
        // otherwise the FSM ends here
        resetFSM()
      }
    }
  }

  when (state === s_finish2) {
    when (io.out.toRob.fire) {
      state := s_extra_wb2
    }
  }

  when (state === s_extra_wb2) {
    when (io.out.toRob.fire) {
      state := s_extra_wb
    }
  }

  when (state === s_extra_wb) {
    when (io.out.toRob.fire) {
      resetFSM()
    }
  }

  when (io.redirect.valid) {
    atom_override_xtval := false.B
  }

  def resetFSM(): Unit = {
    state := s_invalid
    out_valid := false.B
    data_valid := false.B
    stdCnt := 0.U
    pdest1Valid := false.B
    pdest2Valid := false.B
    exceptionVec := ExceptSparseVec.zeros(param.exceptionOut)
  }

  /**
    * IO assignment
    */
  io.exceptionInfo.valid                  := atom_override_xtval
  io.exceptionInfo.bits.robIdx            := uop.robIdx
  io.exceptionInfo.bits.vaddr             := vaddr
  io.exceptionInfo.bits.gpaddr            := gpaddr
  io.exceptionInfo.bits.isForVSnonLeafPTE := isForVSnonLeafPTE
  io.exceptionInfo.bits.exceptionVec extendFrom exceptionVec
  io.exceptionInfo.bits.vaNeedExt         := false.B
  io.exceptionInfo.bits.isHyper           := false.B
  io.exceptionInfo.bits.uopIdx            := 0.U.asTypeOf(io.exceptionInfo.bits.uopIdx)
  io.exceptionInfo.bits.vl                := 0.U.asTypeOf(io.exceptionInfo.bits.vl)
  io.exceptionInfo.bits.vstart            := 0.U.asTypeOf(io.exceptionInfo.bits.vstart)

  // Send TLB feedback to store issue queue
  // we send feedback right after we receives request
  // also, we always treat amo as tlb hit
  // since we will continue polling tlb all by ourself
  io.feedbackSlow.valid       := GatedValidRegNext(GatedValidRegNext(io.in.valid))
  io.feedbackSlow.bits.hit    := true.B
  io.feedbackSlow.bits.robIdx  := RegEnable(io.in.bits.robIdx, io.in.valid)
  io.feedbackSlow.bits.sqIdx   := RegEnable(io.in.bits.sqIdx.getOrElse(0.U.asTypeOf(io.feedbackSlow.bits.sqIdx)), io.in.valid)
  io.feedbackSlow.bits.lqIdx   := RegEnable(io.in.bits.lqIdx.getOrElse(0.U.asTypeOf(io.feedbackSlow.bits.lqIdx)), io.in.valid)
  io.feedbackSlow.bits.flushState := DontCare
  io.feedbackSlow.bits.sourceType := DontCare
  io.feedbackSlow.bits.dataInvalidSqIdx := DontCare

  // send req to dtlb
  // keep firing until tlb hit
  io.dtlb.req.valid       := state === s_tlb_and_flush_sbuffer_req
  io.dtlb.req.bits.vaddr  := vaddr
  io.dtlb.req.bits.fullva := vaddr
  io.dtlb.req.bits.checkfullva := true.B
  io.dtlb.resp.ready      := true.B
  io.dtlb.req.bits.cmd    := Mux(isLr, TlbCmd.atom_read, TlbCmd.atom_write)
  io.dtlb.req.bits.debug.pc := uop.pc
  io.dtlb.req.bits.debug.robIdx := uop.robIdx
  io.dtlb.req.bits.debug.isFirstIssue := false.B

  // send req to sbuffer to flush it if it is not empty
  io.flush_sbuffer.valid := !sbuffer_empty && (
    state === s_tlb_and_flush_sbuffer_req ||
    state === s_pm ||
    state === s_wait_flush_sbuffer_resp
  )

  // When is sta issue port ready:
  // (1) AtomicsUnit is idle, or
  // (2) For AMOCAS.Q, the second uop with the pdest of the higher bits of rd is not received yet
  io.in.ready := state === s_invalid || LSUOpType.isAMOCASQ(uop.fuOpType) && (!pdest2Valid || !pdest1Valid)

  val state_sta_wb = state === s_finish || state === s_finish2
  val state_std_wb = state === s_extra_wb || state === s_extra_wb2
  io.out.toRob.valid := out_valid && Mux(state === s_finish2, pdest2Valid, pdest1Valid)
  assert(!out_valid || state_sta_wb || state_std_wb, "out_valid reg error\n")
  io.out.toIntRf.foreach{case port =>
    port.valid := state_sta_wb
    port.bits.data := Mux(state === s_finish2, resp_data >> XLEN, resp_data)
    port.bits.pdest := Mux(state === s_finish2, pdest2, pdest1)
    port.bits.isFromLoadUnit.get  := false.B
  }
  io.out.toFpRf.foreach{case port =>
    port.valid := false.B // amo will never write fp
    port.bits.data := Mux(state === s_finish2, resp_data >> XLEN, resp_data)
    port.bits.pdest := Mux(state === s_finish2, pdest2, pdest1)
  }
  io.out.toRob.bits.robIdx := uop.robIdx
  io.out.toRob.bits.exceptionVec := exceptionVec
  io.out.toRob.bits.trigger.foreach(_ := trigger)
  io.out.toRob.bits.isRVC.foreach(_ := uop.isRVC)
  io.out.toRob.bits.lqIdx.foreach(_ := uop.lqIdx)
  io.out.toRob.bits.debugInfo.isNCIO.foreach(_ := false.B)
  io.out.toRob.bits.debugInfo.isPerfCnt.foreach(_ := DontCare)
  io.out.toRob.bits.debugInfo.isMMIO.foreach(_ := is_mmio)
  io.out.toRob.bits.debugInfo.paddr.foreach(_ := paddr)
  io.out.toRob.bits.debugInfo.vaddr.foreach(_ := vaddr)
  io.out.toRob.bits.debugInfo.debug_seqNum.foreach(_ := uop.debug_seqNum)
  io.out.toRob.bits.debugInfo.perfDebugInfo.foreach(_ := uop.perfDebugInfo)

  io.dcache.req.valid := TraceRTLChoose(
    Mux(
      io.dcache.req.bits.cmd === M_XLR,
      !io.dcache.block_lr, // block lr to survive in lr storm
      data_valid // wait until src(1) is ready
    ) && state === s_cache_req,
    false.B
  )
  val pipe_req = io.dcache.req.bits
  pipe_req := DontCare
  val amoOpcode = LSUOpType.getAmoOp(uop.fuOpType)
  val size = LSUOpType.size(uop.fuOpType)
  pipe_req.cmd := LookupTree(amoOpcode, List(
    LSUOpType.AmoOp.lr   -> M_XLR,
    LSUOpType.AmoOp.sc   -> M_XSC,
    LSUOpType.AmoOp.swap -> M_XA_SWAP,
    LSUOpType.AmoOp.add  -> M_XA_ADD,
    LSUOpType.AmoOp.xor  -> M_XA_XOR,
    LSUOpType.AmoOp.and  -> M_XA_AND,
    LSUOpType.AmoOp.or   -> M_XA_OR,
    LSUOpType.AmoOp.min  -> M_XA_MIN,
    LSUOpType.AmoOp.max  -> M_XA_MAX,
    LSUOpType.AmoOp.minu -> M_XA_MINU,
    LSUOpType.AmoOp.maxu -> M_XA_MAXU,
    LSUOpType.AmoOp.cas  -> LookupTree(
      size,
      List(
        LSUOpType.B.U -> M_XA_CASB,
        LSUOpType.H.U -> M_XA_CASH,
        LSUOpType.W.U -> M_XA_CASW,
        LSUOpType.D.U -> M_XA_CASD,
        LSUOpType.Q.U -> M_XA_CASQ,
      )
    )
  ))

  pipe_req.miss := false.B
  pipe_req.probe := false.B
  pipe_req.probe_need_data := false.B
  pipe_req.source := AMO_SOURCE.U
  pipe_req.addr   := get_block_addr(paddr)
  pipe_req.vaddr  := get_block_addr(vaddr)
  pipe_req.word_idx  := get_word(paddr)
  pipe_req.amo_data := genWdataAMO(rs2, amoSize)
  pipe_req.amo_mask := genWmaskAMO(paddr, amoSize)
  pipe_req.amo_cmp  := genWdataAMO(rd, amoSize)
  pipe_req.miss_fail_cause_evict_btot := false.B

  if (env.EnableDifftest) {
    val difftest = DifftestModule(new DiffAtomicEvent)
    val en = io.dcache.req.fire
    val difftestFuOp = LSUOpType.formDifftestOpcode(uop.fuOpType)

    difftest.coreid := io.hartId
    difftest.valid  := state === s_cache_resp_latch
    difftest.addr   := RegEnable(paddr, en)
    difftest.data   := RegEnable(io.dcache.req.bits.amo_data.asTypeOf(difftest.data), en)
    difftest.mask   := RegEnable(io.dcache.req.bits.amo_mask, en)
    difftest.cmp    := RegEnable(io.dcache.req.bits.amo_cmp.asTypeOf(difftest.cmp), en)
    difftest.fuop   := RegEnable(difftestFuOp, en)
    difftest.out    := resp_data_wire.asTypeOf(difftest.out)
  }

  if (env.EnableDifftest || env.AlwaysBasicDiff) {
    val difftest = DifftestModule(new DiffLrScEvent)
    difftest.coreid := io.hartId
    difftest.valid := io.out.toRob.fire && state === s_finish && isSc
    difftest.success := success
  }
}
