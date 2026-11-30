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
import xiangshan.frontend.ftq.FtqPtr
import xiangshan.backend._
import xiangshan.backend.fu.fpu._
import xiangshan.backend.rob.RobLsqIO
import xiangshan.backend.Bundles.{DynInst, ExuOutput, IssueQueueLRQWakeUpBundle, MemExuOutput}
import xiangshan.backend.rob.RobPtr
import xiangshan.mem.mdp._
import xiangshan.mem.Bundles._
import xiangshan.cache._
import xiangshan.cache.mmu._

class LqPtr(implicit p: Parameters) extends CircularQueuePtr[LqPtr](
  p => p(XSCoreParamsKey).VirtualLoadQueueSize
){
  // SMT mode partitions the 120 physical entries into two fixed 60-entry banks.
  // LqPtr.value is the global physical index; values below bankSize belong to T0
  // and values at or above bankSize belong to T1.
  private val bankSize = p(XSCoreParamsKey).VirtualLoadQueueSize / 2

  def addWrapCircles(v: UInt): LqPtr = {
    val ptr = Wire(new LqPtr)
    if (isPow2(entries)) {
      ptr := (Cat(this.flag, this.value) + v).asTypeOf(new LqPtr)
    } else {
      val newValue = this.value +& v
      val maxWrapCount = ((BigInt(1) << newValue.getWidth) - 1) / entries
      val wrapWidth = log2Ceil(maxWrapCount + 1)
      val wrapHit = (0 to maxWrapCount.toInt).map(i =>
        if (i == maxWrapCount.toInt) true.B else newValue < ((i + 1) * entries).U(newValue.getWidth.W)
      )
      val wrapCount = PriorityEncoder(wrapHit)
      val wrapBase = PriorityMux(wrapHit, (0 to maxWrapCount.toInt).map(i => (i * entries).U(newValue.getWidth.W)))
      val nextValue = newValue - wrapBase
      ptr.flag := this.flag ^ wrapCount(0)
      ptr.value := nextValue(value.getWidth - 1, 0)
    }
    ptr
  }

  def isRotateBy[T <: LqPtr](right: T): Bool = (this.flag ^ right.flag) && this.value === right.value

  // Derive the owner from the physical index. This is valid for the fixed
  // [0, 59] / [60, 119] bank split used by the SMT LoadQueue.
  def threadId: UInt = Mux(value >= bankSize.U, 1.U, 0.U)

  // Check that this global physical pointer belongs to the requested bank.
  def belongsToThread(tid: UInt): Bool = Mux(tid === 0.U,
    this.value < bankSize.U,
    this.value >= bankSize.U)

  // Compare two pointers inside one bank. The local-bank wrap flag is carried by
  // LqPtr.flag in SMT mode, so this must be used instead of a global 120-entry
  // comparison when the two pointers belong to the same thread.
  def isAfterInThread(right: LqPtr): Bool = (this.flag ^ right.flag) ^ (this.value > right.value)
}

object LqPtr {
  def apply(f: Bool, v: UInt)(implicit p: Parameters): LqPtr = {
    val ptr = Wire(new LqPtr)
    ptr.flag := f
    ptr.value := v
    ptr
  }
}

// A bank-local circular pointer. Its entry count is 60, so flag toggles when a
// thread wraps within its own bank rather than when the global 120-entry queue
// wraps. Keep local pointers separate from global LqPtr arithmetic.
class LqLocalPtr(implicit p: Parameters) extends CircularQueuePtr[LqLocalPtr](
  p => p(XSCoreParamsKey).VirtualLoadQueueSize / 2
) {
  def addWrapCircles(v: UInt): LqLocalPtr = this + v
}

object LqLocalPtr {
  def apply(f: Bool, v: UInt)(implicit p: Parameters): LqLocalPtr = {
    val ptr = Wire(new LqLocalPtr)
    ptr.flag := f
    ptr.value := v
    ptr
  }
}

object LqGlobalPtr {
  // Convert a bank-local pointer into the global physical address space used by
  // lqIdx. T1 is offset by 60; T0 keeps its local value unchanged. The bank is
  // fixed by thread ownership, so this is a pure address translation and does
  // not perform circular-queue arithmetic.
  def fromLocal(tid: UInt, ptr: LqLocalPtr)(implicit p: Parameters): LqPtr = {
    val bankSize = p(XSCoreParamsKey).VirtualLoadQueueSize / 2
    LqPtr(ptr.flag, ptr.value + Mux(tid === 0.U, 0.U, bankSize.U))
  }
}

// TODO: remove this
trait HasLoadHelper { this: XSModule =>
  def rdataHelper(uop: DynInst, rdata: UInt): UInt = {
    val fpWen = uop.fpWen
    LookupTree(LSUOpType.getSignSize(uop.fuOpType), List(
      LSUOpType.sign ## LSUOpType.B -> SignExt(rdata(7, 0) , XLEN),
      LSUOpType.sign ## LSUOpType.H -> SignExt(rdata(15, 0), XLEN),
      /*
          riscv-spec-20191213: 12.2 NaN Boxing of Narrower Values
          Any operation that writes a narrower result to an f register must write
          all 1s to the uppermost FLEN−n bits to yield a legal NaN-boxed value.
      */
      LSUOpType.sign ## LSUOpType.W -> Mux(fpWen, FPU.box(rdata, FPU.S), SignExt(rdata(31, 0), XLEN)),
      LSUOpType.sign ## LSUOpType.D -> Mux(fpWen, FPU.box(rdata, FPU.D), SignExt(rdata(63, 0), XLEN)),
      LSUOpType.unsign ## LSUOpType.W  -> ZeroExt(rdata(7, 0) , XLEN),
      LSUOpType.unsign ## LSUOpType.W  -> ZeroExt(rdata(15, 0), XLEN),
      LSUOpType.unsign ## LSUOpType.W  -> ZeroExt(rdata(31, 0), XLEN),
    ))
  }

  // TODO: remove genRdataOH and newRdataHelper when old LoadUnit is removed
  def genRdataOH(uop: DynInst): UInt = {
    val fuOpType = uop.fuOpType
    val fpWen    = uop.fpWen
    val result = Cat(
      (fuOpType === LSUOpType.lw && fpWen),
      (fuOpType === LSUOpType.lh && fpWen),
      (fuOpType === LSUOpType.lw && !fpWen) || (fuOpType === LSUOpType.hlvw),
      (fuOpType === LSUOpType.lh && !fpWen) || (fuOpType === LSUOpType.hlvh),
      (fuOpType === LSUOpType.lb)           || (fuOpType === LSUOpType.hlvb),
      (fuOpType === LSUOpType.ld)           || (fuOpType === LSUOpType.hlvd),
      (fuOpType === LSUOpType.lwu)          || (fuOpType === LSUOpType.hlvwu) || (fuOpType === LSUOpType.hlvxwu),
      (fuOpType === LSUOpType.lhu)          || (fuOpType === LSUOpType.hlvhu) || (fuOpType === LSUOpType.hlvxhu),
      (fuOpType === LSUOpType.lbu)          || (fuOpType === LSUOpType.hlvbu),
    )
    result
  }

  def newRdataHelper(select: UInt, rdata: UInt): UInt = {
    XSError(PopCount(select) > 1.U, "data selector must be One-Hot!\n")
    val selData = Seq(
      ZeroExt(rdata(7, 0), XLEN),
      ZeroExt(rdata(15, 0), XLEN),
      ZeroExt(rdata(31, 0), XLEN),
      rdata(63, 0),
      SignExt(rdata(7, 0) , XLEN),
      SignExt(rdata(15, 0) , XLEN),
      SignExt(rdata(31, 0) , XLEN),
      FPU.box(rdata, FPU.H),
      FPU.box(rdata, FPU.S)
    )
    Mux1H(select, selData)
  }

  def genDataSelectByOffset(addrOffset: UInt): Vec[Bool] = {
    require(addrOffset.getWidth == 4)
    VecInit((0 until 16).map{ case i =>
      addrOffset === i.U
    })
  }

  def rdataVecHelper(alignedType: UInt, rdata: UInt): UInt = {
    LookupTree(alignedType, List(
      "b00".U -> ZeroExt(rdata(7, 0), VLEN),
      "b01".U -> ZeroExt(rdata(15, 0), VLEN),
      "b10".U -> ZeroExt(rdata(31, 0), VLEN),
      "b11".U -> ZeroExt(rdata(63, 0), VLEN)
    ))
  }
}

class LqEnqIO(implicit p: Parameters) extends MemBlockBundle {
  // Aggregate LoadQueue capacity. SMT dispatch must use canAcceptByThread below
  // for lane admission; this aggregate signal is mainly used for global status.
  val canAccept = Output(Bool())
  // Independent admission for each 60-entry SMT bank. In normal single-thread
  // mode both entries report the same global 120-entry capacity.
  val canAcceptByThread = OptionWrapper(EnableSMT2, Vec(SMT2ThreadCount, Output(Bool())))
  val sqCanAccept = Input(Bool())
  val needAlloc = Vec(LSQEnqWidth, Input(Bool()))
  // Request owner. Dispatch lanes are statically associated with a thread.
  val tid = Input(Vec(LSQEnqWidth, UInt(1.W)))
  val req = Vec(LSQEnqWidth, Flipped(ValidIO(new DynInst)))
  val resp = Vec(LSQEnqWidth, Output(new LqPtr))
}

class LqTriggerIO(implicit p: Parameters) extends XSBundle {
  val hitLoadAddrTriggerHitVec = Input(Vec(TriggerNum, Bool()))
  val lqLoadAddrTriggerHitVec = Output(Vec(TriggerNum, Bool()))
}

class LoadQueueTopDownIO(implicit p: Parameters) extends XSBundle {
  val robHeadVaddr = Flipped(Valid(UInt(VAddrBits.W)))
  val robHeadTlbReplay = Output(Bool())
  val robHeadTlbMiss = Output(Bool())
  val robHeadLoadVio = Output(Bool())
  val robHeadLoadMSHR = Output(Bool())
  val robHeadMissInDTlb = Input(Bool())
  val robHeadOtherReplay = Output(Bool())
}

class LoadQueue(implicit p: Parameters) extends XSModule
  with HasDCacheParameters
  with HasMemBlockParameters
  with HasCircularQueuePtrHelper
  with HasLoadHelper
  with HasPerfEvents
{
  val io = IO(new Bundle() {
    val redirect = Flipped(Valid(new Redirect))
    // Runtime mode selected outside LoadQueue. EnableSMT2 only controls whether
    // the two-bank hardware exists; smtMode selects which control state machine
    // is active in the current cycle.
    val smtMode = Input(Bool())
    // One-cycle indication that the mode controller is switching pointer
    // families. The queue must be empty and redirect-free when this is asserted.
    val smtModeChange = Input(Bool())
    val enq = new LqEnqIO
    val ldu = new Bundle() {
      val rawNukeQuery = Vec(LoadPipelineWidth, Flipped(new LoadRAWNukeQuery()))
      val rarNukeQuery = Vec(LoadPipelineWidth, Flipped(new LoadRARNukeQuery()))
      val ldin         = Vec(LoadPipelineWidth, Flipped(Decoupled(new LqWriteBundle))) // from load_s3
    }
    val sta = new Bundle() {
      val storeAddrIn = Vec(StorePipelineWidth, Flipped(Valid(new StoreAddrIO))) // from store_s1
    }
    val std = new Bundle() {
      val storeDataIn = Vec(StorePipelineWidth, Flipped(Valid(new StoreQueueDataWrite))) // from store_s0, store data, send to sq from rs
    }
    val sq = new Bundle() {
      val stAddrReadySqPtr = Input(new SqPtr)
      val stAddrReadyVec   = Input(Vec(StoreQueuePhysicalSize, Bool()))
      val stDataReadySqPtr = Input(new SqPtr)
      val stDataReadyVec   = Input(Vec(StoreQueuePhysicalSize, Bool()))
      val sqEmpty          = Input(Bool())
      val sqDeqPtr         = Input(new SqPtr)
      val physicalUpperSqIdx = Input(new SqPtr)
    }
    val bypass = Flipped(Vec(LoadPipelineWidth, new UncacheBypass))
    val replay = Vec(LoadPipelineWidth, Decoupled(new LoadReplayIO))
    val loadWakeup  = Flipped(Vec(cfg.numMemChannels, ValidIO(new DCacheLoadWakeup())))
    val release = Flipped(Valid(new Release))
    val nuke_rollback = Vec(StorePipelineWidth, Output(Valid(new Redirect)))
    val nack_rollback = Vec(1, Output(Valid(new Redirect))) // uncachebuffer
    val rob = Flipped(new RobLsqIO)
    val uncache = new UncacheWordIO
    val exceptionInfo = ValidIO(new MemExceptionInfo())
    val lqFull = Output(Bool())
    // Global commit-count output used by the normal 120-entry path. In SMT mode
    // this output is suppressed and LsqEnqCtrl consumes the per-thread counts.
    val lqDeq = ValidIO(UInt(log2Up(CommitWidth + 1).W))
    // Independent commit progress and writeback pointers for the two SMT banks.
    val lqDeqByThread = OptionWrapper(EnableSMT2,
      Vec(SMT2ThreadCount, ValidIO(UInt(log2Up(CommitWidth + 1).W))))
    val lqRedirect = ValidIO(new LqPtr)
    // Each thread redirects only its own reservation/control pointers. Keeping
    // these separate prevents one thread's flush from rewinding the other bank.
    val lqRedirectByThread = OptionWrapper(EnableSMT2, Vec(SMT2ThreadCount, ValidIO(new LqPtr)))
    val lqRecoverStall = Output(Bool())
    // Recover-stall is also reported per thread so SMT dispatch can continue the
    // unaffected thread while the redirected thread waits for recovery.
    val lqRecoverStallByThread = OptionWrapper(EnableSMT2, Vec(SMT2ThreadCount, Output(Bool())))
    val lq_rep_full = Output(Bool())
    val tlbReplayDelayCycleCtrl = Vec(4, Input(UInt(ReSelectLen.W)))
    val l2_hint = Input(Vec(cfg.numMemChannels, Valid(new L2ToL1Hint())))
    val tlb_hint = Flipped(new TlbHintIO)
    val wakeupToLRQ = Vec(StaCnt + StdCnt, Flipped(ValidIO(new IssueQueueLRQWakeUpBundle)))
    val wakeupToLRQCancel = Input(Vec(StaCnt + StdCnt, new LRQWakeUpCancelBundle))
    val lqEmpty = Output(Bool())
    // In SMT mode global empty means both 60-entry banks are empty. This is also
    // the safe condition used by LsqWrapper before switching runtime modes.
    val lqEmptyByThread = OptionWrapper(EnableSMT2, Vec(SMT2ThreadCount, Output(Bool())))

    // mdp train io
    val mdpTrain        = ValidIO(new Redirect)

    val lqDeqPtr = Output(new LqPtr)
    // Per-bank dequeue pointers map into the same global physical address space
    // as their thread's allocated entries.
    val lqDeqPtrByThread = OptionWrapper(EnableSMT2, Vec(SMT2ThreadCount, Output(new LqPtr)))

    val rarValidCount = Output(UInt())

    val debugTopDown = new LoadQueueTopDownIO
    val replayAllocate = Output(Bool())
  })

  val loadQueueRAR = Module(new LoadQueueRAR)  //  read-after-read violation
  val loadQueueRAW = Module(new LoadQueueRAW)  //  read-after-write violation
  val loadQueueReplay = Module(new LoadQueueReplay)  //  enqueue if need replay
  val virtualLoadQueue = Module(new VirtualLoadQueue)  //  control state
  val uncacheBuffer = Module(new LoadQueueUncache) // uncache
  /**
   * LoadQueueRAR
   */
  loadQueueRAR.io.redirect  <> io.redirect
  loadQueueRAR.io.release   <> io.release
  loadQueueRAR.io.ldWbPtr   <> virtualLoadQueue.io.ldWbPtr
  loadQueueRAR.io.validCount<> io.rarValidCount
  loadQueueRAR.io.query     <> io.ldu.rarNukeQuery

  /**
   * LoadQueueRAW
   */
  loadQueueRAW.io.redirect         <> io.redirect
  loadQueueRAW.io.storeIn          <> io.sta.storeAddrIn
  loadQueueRAW.io.stAddrReadySqPtr <> io.sq.stAddrReadySqPtr
  loadQueueRAW.io.query            <> io.ldu.rawNukeQuery
  io.mdpTrain                      := loadQueueRAW.io.mdpTrain

  /**
   * VirtualLoadQueue
   */
  virtualLoadQueue.io.redirect      <> io.redirect
  // Forward the stable runtime mode selected by the external CSR/wrapper.
  virtualLoadQueue.io.smtMode       := io.smtMode
  virtualLoadQueue.io.smtModeChange := io.smtModeChange
  virtualLoadQueue.io.enq           <> io.enq
  virtualLoadQueue.io.ldin          <> io.ldu.ldin // from load_s3
  virtualLoadQueue.io.lqFull        <> io.lqFull
  virtualLoadQueue.io.lqDeq         <> io.lqDeq
  virtualLoadQueue.io.lqRedirect    <> io.lqRedirect
  virtualLoadQueue.io.lqRecoverStall<> io.lqRecoverStall
  virtualLoadQueue.io.lqEmpty       <> io.lqEmpty
  virtualLoadQueue.io.ldWbPtr       <> io.lqDeqPtr
  if (EnableSMT2) {
    virtualLoadQueue.io.lqDeqByThread.get <> io.lqDeqByThread.get
    virtualLoadQueue.io.lqRedirectByThread.get <> io.lqRedirectByThread.get
    virtualLoadQueue.io.lqRecoverStallByThread.get <> io.lqRecoverStallByThread.get
    virtualLoadQueue.io.lqEmptyByThread.get <> io.lqEmptyByThread.get
    virtualLoadQueue.io.ldWbPtrByThread.get <> io.lqDeqPtrByThread.get
  }

  /**
   * Load uncache buffer
   */
  uncacheBuffer.io.redirect <> io.redirect
  uncacheBuffer.io.bypass <> io.bypass
  uncacheBuffer.io.rob <> io.rob
  uncacheBuffer.io.uncache <> io.uncache

  io.exceptionInfo <> uncacheBuffer.io.exceptionInfo

  for ((buff, w) <- uncacheBuffer.io.req.zipWithIndex) {
    // from load_s3
    val ldinBits = io.ldu.ldin(w).bits
    buff.valid := io.ldu.ldin(w).valid && ldinBits.rep_info.mmioOrNc
    buff.bits := ldinBits
  }

  io.uncache.resp.ready := true.B

  io.nuke_rollback := loadQueueRAW.io.rollback
  io.nack_rollback(0) := uncacheBuffer.io.rollback

  /* <------- DANGEROUS: Don't change sequence here ! -------> */

  /**
   * LoadQueueReplay
   */
  loadQueueReplay.io.redirect         <> io.redirect
  loadQueueReplay.io.enq              <> io.ldu.ldin // from load_s3
  loadQueueReplay.io.replay           <> io.replay
  loadQueueReplay.io.loadWakeup       <> io.loadWakeup
  loadQueueReplay.io.stAddrReadySqPtr <> io.sq.stAddrReadySqPtr
  loadQueueReplay.io.stAddrReadyVec   <> io.sq.stAddrReadyVec
  loadQueueReplay.io.stDataReadySqPtr <> io.sq.stDataReadySqPtr
  loadQueueReplay.io.stDataReadyVec   <> io.sq.stDataReadyVec
  loadQueueReplay.io.sqEmpty          <> io.sq.sqEmpty
  loadQueueReplay.io.sqDeqPtr         <> io.sq.sqDeqPtr
  loadQueueReplay.io.lqFull           <> io.lq_rep_full
  loadQueueReplay.io.ldWbPtr          <> virtualLoadQueue.io.ldWbPtr
  loadQueueReplay.io.rarFull          <> loadQueueRAR.io.lqFull
  loadQueueReplay.io.rawFull          <> loadQueueRAW.io.lqFull
  loadQueueReplay.io.l2_hint          <> io.l2_hint
  loadQueueReplay.io.tlb_hint         <> io.tlb_hint
  loadQueueReplay.io.tlbReplayDelayCycleCtrl <> io.tlbReplayDelayCycleCtrl
  loadQueueReplay.io.storeAddrWakeup.zip(io.wakeupToLRQ.take(StaCnt)).foreach { case (sink, source) => sink := source }
  loadQueueReplay.io.storeDataWakeup.zip(io.wakeupToLRQ.drop(StaCnt).take(StdCnt)).foreach { case (sink, source) => sink := source }
  loadQueueReplay.io.storeAddrWakeupCancel.zip(io.wakeupToLRQCancel.take(StaCnt)).foreach { case (sink, source) => sink := source }
  loadQueueReplay.io.storeDataWakeupCancel.zip(io.wakeupToLRQCancel.drop(StaCnt).take(StdCnt)).foreach { case (sink, source) => sink := source }
  loadQueueReplay.io.physicalUpperSqIdx <> io.sq.physicalUpperSqIdx

  loadQueueReplay.io.mmioWakeup := uncacheBuffer.io.mmioWakeup
  loadQueueReplay.io.ncWakeup := uncacheBuffer.io.ncWakeup

  loadQueueReplay.io.debugTopDown <> io.debugTopDown
  loadQueueReplay.io.replayAllocate <> io.replayAllocate

  val full_mask = Cat(loadQueueRAR.io.lqFull, loadQueueRAW.io.lqFull, loadQueueReplay.io.lqFull)
  XSPerfAccumulate("full_mask_000", full_mask === 0.U)
  XSPerfAccumulate("full_mask_001", full_mask === 1.U)
  XSPerfAccumulate("full_mask_010", full_mask === 2.U)
  XSPerfAccumulate("full_mask_011", full_mask === 3.U)
  XSPerfAccumulate("full_mask_100", full_mask === 4.U)
  XSPerfAccumulate("full_mask_101", full_mask === 5.U)
  XSPerfAccumulate("full_mask_110", full_mask === 6.U)
  XSPerfAccumulate("full_mask_111", full_mask === 7.U)
  XSPerfAccumulate("nuke_rollback", io.nuke_rollback.map(_.valid).reduce(_ || _).asUInt)
  XSPerfAccumulate("nack_rollabck", io.nack_rollback.map(_.valid).reduce(_ || _).asUInt)

  // perf cnt
  val perfEvents = Seq(virtualLoadQueue, loadQueueRAR, loadQueueRAW, loadQueueReplay).flatMap(_.getPerfEvents) ++
  Seq(
    ("full_mask_000", full_mask === 0.U),
    ("full_mask_001", full_mask === 1.U),
    ("full_mask_010", full_mask === 2.U),
    ("full_mask_011", full_mask === 3.U),
    ("full_mask_100", full_mask === 4.U),
    ("full_mask_101", full_mask === 5.U),
    ("full_mask_110", full_mask === 6.U),
    ("full_mask_111", full_mask === 7.U),
    ("nuke_rollback", io.nuke_rollback.map(_.valid).reduce(_ || _).asUInt),
    ("nack_rollback", io.nack_rollback.map(_.valid).reduce(_ || _).asUInt)
  )
  generatePerfEvent()
  // end
}
