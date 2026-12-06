// Copyright (c) 2024-2025 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
// Copyright (c) 2020-2021 Peng Cheng Laboratory
//
// XiangShan is licensed under Mulan PSL v2.
// You can use this software according to the terms and conditions of the Mulan PSL v2.
// You may obtain a copy of Mulan PSL v2 at:
//          https://license.coscl.org.cn/MulanPSL2
//
// THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
// EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
// MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
//
// See the Mulan PSL v2 for more details.
//
// Acknowledgement
// This implementation is inspired by several key papers:
// [1] Glenn Reinman, Todd Austin, and Brad Calder. "[A scalable front-end architecture for fast instruction delivery.]
// (https://doi.org/10.1109/ISCA.1999.765954)" 26th International Symposium on Computer Architecture (ISCA). 1999.

package xiangshan.frontend.ftq

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.ChiselDB
import utility.DataHoldBypass
import utility.HasCircularQueuePtrHelper
import utility.HasPerfEvents
import utility.UIntToMask
import utility.XSError
import utility.XSPerfAccumulate
import utility.XSPerfHistogram
import utility.XSPerfRolling
import utility.XSPerfSeqAccumulate
import utility.XSPerfSeqRolling
import xiangshan.RedirectLevel
import xiangshan.SoftIPrefetchBundle
import xiangshan.TopDownCounters
import xiangshan.backend.CtrlToFtqIO
import xiangshan.frontend.BlameBpuSource
import xiangshan.frontend.BpuToFtqIO
import xiangshan.frontend.ExceptionType
import xiangshan.frontend.FtqToBpuIO
import xiangshan.frontend.FtqToICacheIO
import xiangshan.frontend.FtqToIfuIO
import xiangshan.frontend.GuardedPcInit
import xiangshan.frontend.IfuToFtqIO
import xiangshan.frontend.PcInit
import xiangshan.frontend.TopdownOverrideBundle
import xiangshan.frontend.TopDownPipeline
import xiangshan.frontend.TwoPrefetchCase
import xiangshan.frontend.bpu.BpuCommitMeta
import xiangshan.frontend.bpu.BpuPredictionSource
import xiangshan.frontend.bpu.BpuRedirectMeta
import xiangshan.frontend.bpu.BpuResolveMeta
import xiangshan.frontend.bpu.BranchAttribute
import xiangshan.frontend.bpu.BranchInfo
import xiangshan.frontend.bpu.CompareMatrix
import xiangshan.frontend.bpu.HalfAlignHelper
import xiangshan.frontend.icache.ICacheDataHelper
import xiangshan.frontend.icache.ICacheToFtqIO
import xiangshan.frontend.icache.TwoFetchFailReason

class Ftq(implicit p: Parameters) extends FtqModule
    with HalfAlignHelper
    with HasPerfEvents
    with HasCircularQueuePtrHelper
    with IfuRedirectReceiver
    with BackendRedirectReceiver
    with ICacheDataHelper {

  class FtqIO extends FtqBundle {
    val fromBpu: BpuToFtqIO = Flipped(new BpuToFtqIO)
    val toBpu:   FtqToBpuIO = new FtqToBpuIO

    val fromIfu: IfuToFtqIO = Flipped(new IfuToFtqIO)
    val toIfu:   FtqToIfuIO = new FtqToIfuIO

    val fromICache: ICacheToFtqIO = Flipped(new ICacheToFtqIO)
    val toICache:   FtqToICacheIO = new FtqToICacheIO

    val fromBackend: CtrlToFtqIO = Flipped(new CtrlToFtqIO)
    val toBackend:   FtqToCtrlIO = new FtqToCtrlIO

    // ldu -> frontend (prefetch.i instruction handling)
    val softPrefetch: Vec[Valid[SoftIPrefetchBundle]] =
      Vec(backendParams.LduCnt, Flipped(Valid(new SoftIPrefetchBundle)))

    // when a redirect happened, broadcast override to every stage
    val topdownOverride: Valid[TopdownOverrideBundle] = Valid(new TopdownOverrideBundle)
  }

  val io: FtqIO = IO(new FtqIO)

  // FTQ pointers. All the pointers mean the pointed entry is *to be* processed, not already processed.
  // For example, bpuPtr points to the entry that BPU prepares to write,
  // and commitPtr points to the entry to be committed by backend.
  private val bpuPtr    = RegInit(FtqPtrVec())
  private val pfPtr     = RegInit(FtqPtrVec(2))
  private val fetchPtr  = RegInit(FtqPtrVec(3))
  private val commitPtr = RegInit(FtqPtrVec(2))

  // pnrPtr is the "Point of No Return" of Bpu: the oldest entry Bpu can still take back. Every older entry has left
  // Bpu's last override stage, so it cannot be flushed from within Ftq, and can safely be handed to later pipelines
  private val pnrPtr = RegInit(FtqPtrVec())

  XSError(bpuPtr < fetchPtr && !isFull(bpuPtr(0), fetchPtr(0)), "fetchPtr runs ahead of bpuPtr")
  XSError(bpuPtr < pfPtr && !isFull(bpuPtr(0), pfPtr(0)), "pfPtr runs ahead of bpuPtr")
  XSError(pnrPtr > bpuPtr && !isFull(pnrPtr(0), bpuPtr(0)), "pnrPtr runs ahead of bpuPtr")

  // an entry has passed the point of no return, so Bpu can no longer override it
  private def passedPnr(ptr: FtqPtr): Bool = pnrPtr > ptr

  // entryQueue stores predictions made by BPU.
  private val entryQueue = Reg(Vec(FtqSize, new FtqEntry))

  // metaQueueRedirect stores speculation information needed by BPU when redirect happens.
  private val metaQueueRedirect = Reg(Vec(FtqSize, new BpuRedirectMeta))

  // metaQueueCommit stores call/return information needed by RAS after the call/return is committed.
  private val metaQueueCommit = Reg(Vec(FtqSize, new BpuCommitMeta))

  // metaQueueResolve stores information needed to train BPU.
  private val metaQueueResolve = Reg(Vec(FtqSize, new BpuResolveMeta))

  // resolveQueue caches branch resolve information from backend.
  private val resolveQueue = Module(new ResolveQueue)

  // prefetchQueue stores non-FDIP prefetch requests (e.g. Zicbop prefetch.i instruction) and send to ICache.
  private val prefetchQueue = Module(new PrefetchQueue)

  // perfQueue stores information for performance monitoring. These queues should not exist in hardware
  private val perfQueue = Reg(Vec(FtqSize, new PerfMeta))

  private val (backendRedirectFtqIdxInAdvance, backendRedirect) = receiveBackendRedirect(io.fromBackend)

  private val specTopAddr = metaQueueRedirect(io.fromIfu.wbRedirect.bits.ftqIdx.value).ras.topRetAddr.toUInt
  private val (ifuRedirectFtqIdxInAdvance, ifuRedirect, ifuResolve) = receiveIfuRedirect(
    io.fromIfu.wbRedirect,
    specTopAddr,
    backendRedirect.valid
  )

  // redirectFtqIdxInAdvance is always one cycle ahead of redirect
  private val redirectFtqIdxInAdvance = Mux(
    backendRedirectFtqIdxInAdvance.valid,
    backendRedirectFtqIdxInAdvance.bits,
    ifuRedirectFtqIdxInAdvance.bits
  )

  private val redirect = Mux(backendRedirect.valid, backendRedirect, ifuRedirect)

  // Instruction page fault, guest page fault, and access fault are checked by backend and sent with redirect requests.
  private val backendException = RegInit(ExceptionType.None)
  private val hasSatpFlush     = RegInit(false.B)
  private val backendFlagPtr   = RegInit(FtqPtr(false.B, 0.U))
  private def hasBackendFlag   = backendException.hasException || hasSatpFlush
  when(backendRedirect.valid) {
    val exception = ExceptionType.fromBackend(backendRedirect.bits)
    backendException := exception
    hasSatpFlush     := backendRedirect.bits.satpFlush
    when(backendRedirect.bits.hasBackendFault || backendRedirect.bits.satpFlush) {
      backendFlagPtr := backendRedirect.bits.newFtqIdx
    }
  }.elsewhen(distanceBetween(fetchPtr(0), backendFlagPtr) >= 3.U) {
    // We cannot clear backendException flag too early (e.g. once fetch fire),
    // bpu may do an override and the flag can be lost in such case.
    // Here we use a magic number 3 (the length of ifu pipeline):
    //   if fetchPtr is ahead 3 fetch blocks, the marked block should be in ibuffer and cannot be flushed by bpu.
    backendException := ExceptionType.None
    hasSatpFlush     := false.B
  }

  // --------------------------------------------------------------------------------
  // Interaction with BPU
  // --------------------------------------------------------------------------------

  private val bpTrainStallCnt = RegInit(0.U((log2Ceil(BpTrainStallLimit) + 1).W))
  when(io.toBpu.train.valid && !io.toBpu.train.ready) {
    bpTrainStallCnt := bpTrainStallCnt + 1.U
  }.otherwise {
    bpTrainStallCnt := 0.U
  }

  // We limit the distance between BP and IF and stall counts of BP train so that branch update can be written back to
  // BPU
  io.fromBpu.prediction.ready := distanceBetween(bpuPtr(0), commitPtr(0)) < FtqSize.U &&
    distanceBetween(bpuPtr(0), fetchPtr(0)) < PrefetchDepth.U &&
    bpTrainStallCnt < BpTrainStallLimit.U
  io.fromBpu.meta.ready := true.B

  private val prediction = io.fromBpu.prediction

  private val bpuS2Redirect = prediction.valid && prediction.bits.s2Override
  private val bpuS3Redirect = prediction.valid && prediction.bits.s3Override

  io.toBpu.bpuPtr := bpuPtr(0)
  private val bpuEnqueue = prediction.fire && !redirect.valid

  private val predictionPtr = MuxCase(
    bpuPtr(0),
    Seq(
      prediction.bits.s3Override -> io.fromBpu.s3FtqPtr,
      prediction.bits.s2Override -> io.fromBpu.s2FtqPtr
    )
  )

  when(prediction.bits.s3Override) {
    bpuPtr := io.fromBpu.s3FtqPtr + 1.U
  }.elsewhen(prediction.bits.s2Override) {
    bpuPtr := io.fromBpu.s2FtqPtr + 1.U
  }.elsewhen(bpuEnqueue) {
    bpuPtr := bpuPtr + 1.U
  }

  when((prediction.fire || bpuS2Redirect || bpuS3Redirect) && !redirect.valid) {
    entryQueue(predictionPtr.value).startPc     := prediction.bits.startPc
    entryQueue(predictionPtr.value).taken       := prediction.bits.taken
    entryQueue(predictionPtr.value).endPosition := prediction.bits.endPosition
  }

  private val s3PerfQueue = WireInit(perfQueue)
  when(io.fromBpu.meta.valid) {
    val s3BpuPtr = io.fromBpu.s3FtqPtr.value
    metaQueueRedirect(s3BpuPtr) := io.fromBpu.meta.bits.redirectMeta
    metaQueueResolve(s3BpuPtr)  := io.fromBpu.meta.bits.resolveMeta
    metaQueueCommit(s3BpuPtr)   := io.fromBpu.meta.bits.commitMeta

    s3PerfQueue(s3BpuPtr).bpuPerf := io.fromBpu.perfMeta
    s3PerfQueue(s3BpuPtr).isCfi.foreach(_ := false.B)
    s3PerfQueue(s3BpuPtr).mispredict             := false.B
    s3PerfQueue(s3BpuPtr).nonCfiInfo.hasRedirect := false.B
    s3PerfQueue(s3BpuPtr).nonCfiInfo.cfiPosition := 0.U
  }

  // The entry sitting in s3 always leaves s3 in the next cycle, whether or not it overrides, and an override writes
  // its final prediction straight into Ftq instead of sending it around the Bpu pipeline again. So by the next cycle
  // it has passed the point of no return, and pnrPtr can be advanced past it.
  // A redirect resets pnrPtr along with the other pointers, see the redirect section below.
  when(io.fromBpu.meta.valid) {
    pnrPtr := io.fromBpu.s3FtqPtr + 1.U
  }

  // The entry in s3 can still be overridden, so pnrPtr must never have passed it. In steady state pnrPtr equals
  // s3FtqPtr, so this also catches pnrPtr being advanced too far.
  XSError(
    io.fromBpu.meta.valid && pnrPtr > io.fromBpu.s3FtqPtr,
    "pnrPtr passed the entry that is still in Bpu s3\n"
  )

  resolveQueue.io.bpuEnqueue    := bpuEnqueue
  resolveQueue.io.bpuEnqueuePtr := predictionPtr

  // --------------------------------------------------------------------------------
  // Interaction with ICache and IFU
  // --------------------------------------------------------------------------------
  // prefetch
  (prefetchQueue.io.enqFromSw zip io.softPrefetch).foreach { case (qPort, ioPort) =>
    // qPort.ready is ignored, because we don't want to back-pressure load unit
    // any extra softPrefetch requests that out of prefetchQueue capacity is silently dropped
    qPort.valid := ioPort.valid
    qPort.bits  := ioPort.bits // NOTE this ":=" is overloaded, we cannot use qPort := ioPort on a whole
  }

  prefetchQueue.io.fdip.entries.zipWithIndex.foreach { case (qPort, i) =>
    qPort.bits := entryQueue(pfPtr(i).value)
    if (i == 0) {
      qPort.valid := bpuPtr(0) > pfPtr(0) && !redirect.valid
    } else {
      qPort.valid := bpuPtr(0) > pfPtr(0) && !redirect.valid &&
        // to simplify ICache/Ifu bpuFlush logic, we ask the second fetch block to be flushed within Ftq,
        // so it must have passed the point of no return (override).
        // The first one may still be overridden, ICache/Ifu can flush it themselves.
        // bpu -> | fb4 | fb3 | fb2 | fb1 | fb0 | -> prefetch
        //        bpuPtr             pnrPtr      pfPtr
        passedPnr(pfPtr(i)) &&
        // and they cannot have known exception or pending satp flush, or we may mark them on the wrong fetch block
        !(hasBackendFlag && (backendFlagPtr === pfPtr(0) || backendFlagPtr === pfPtr(1)))
    }
  }
  prefetchQueue.io.fdip.distance := distanceBetween(pfPtr(0), fetchPtr(0))

  when(io.toICache.toPrefetch.fire) {
    pfPtr := pfPtr + prefetchQueue.io.deq.bits.numFdip
  }

  io.toICache.toPrefetch.valid := prefetchQueue.io.deq.valid
  (io.toICache.toPrefetch.bits.req zip prefetchQueue.io.deq.bits.req).zipWithIndex.foreach { case ((req, deq), i) =>
    req.startVAddr    := deq.startVAddr
    req.nextLineVAddr := deq.nextLineVAddr
    req.vSetIdx       := deq.vSetIdx
    req.isCrossLine   := deq.isCrossLine
    req.ftqIdx        := pfPtr(i)
    if (i == 0) {
      req.backendException := Mux(backendFlagPtr === pfPtr(0), backendException, ExceptionType.None)
    } else { // we can do 2-prefetch only when !hasBackendFlag, so setting backendException on i != 0 is useless
      req.backendException := ExceptionType.None
    }
    req.source := deq.source
  }
  io.toICache.toPrefetch.bits.twoPrefetchCase := prefetchQueue.io.deq.bits.twoPrefetchCase

  prefetchQueue.io.deq.ready := io.toICache.toPrefetch.ready

  // fetch
  private val fetchReq = VecInit(
    Wire(new FtqFetchReq).fromFtqEntry(entryQueue(fetchPtr(0).value)),
    Wire(new FtqFetchReq).fromFtqEntry(entryQueue(fetchPtr(1).value))
  )

  // as in 2-prefetch, the second fetch block must have passed the point of no return
  private val rawTwoFetchValid = passedPnr(fetchPtr(1)) &&
    (fetchReq(0).size +& fetchReq(1).size) <= FetchBlockInstNum.U && // the unit of fetchReq size is half-word
    fetchReq(0).vPageNumber === fetchReq(1).vPageNumber &&
    !(hasBackendFlag && (backendFlagPtr === fetchPtr(0) || backendFlagPtr === fetchPtr(1)))

  io.toICache.toMainPipe.valid := bpuPtr(0) > fetchPtr(0) && !redirect.valid &&
    distanceBetween(fetchPtr(0), commitPtr(0)) < (FtqSize - 1).U
  io.toICache.toMainPipe.bits.req.zipWithIndex.foreach { case (req, i) =>
    req.valid         := (if (i == 0) true.B else rawTwoFetchValid)
    req.startVAddr    := fetchReq(i).startVAddr
    req.nextLineVAddr := fetchReq(i).nextLineVAddr
    req.taken         := fetchReq(i).taken
    req.endPosition   := fetchReq(i).endPosition
    req.bankSel       := fetchReq(i).bankSel
    req.ftqIdx        := fetchPtr(i)
    req.vSetIdx       := fetchReq(i).vSetIdx
    if (i == 0) {
      req.hasBackendException := backendFlagPtr === fetchPtr(i) && backendException.hasException
      req.hasSatpFlush        := backendFlagPtr === fetchPtr(i) && hasSatpFlush
    } else {
      // similar to 2-prefetch, setting these flags on i != 0 is useless, ICache/Ifu cannot handle them
      req.hasBackendException := false.B
      req.hasSatpFlush        := false.B
    }
  }

  when(io.toICache.toMainPipe.fire) {
    fetchPtr := Mux(io.fromICache.fromMainPipe.realTwoFetchValid, fetchPtr + 2.U, fetchPtr + 1.U)
  }

  // bpu override fetch/pf ptr
  private val flushFromBpu = Wire(new BpuFlushInfo)
  for (stage <- 2 to 3) {
    val redirect = if (stage == 2) prediction.bits.s2Override else prediction.bits.s3Override
    val ftqIdx   = if (stage == 2) io.fromBpu.s2FtqPtr else io.fromBpu.s3FtqPtr

    flushFromBpu.stage(stage).valid := redirect
    flushFromBpu.stage(stage).bits  := ftqIdx

    when(redirect) {
      when(pfPtr >= ftqIdx) {
        pfPtr := ftqIdx
      }
      when(fetchPtr >= ftqIdx) {
        fetchPtr := ftqIdx
      }
    }
  }
  io.toICache.flushFromBpu := flushFromBpu
  io.toIfu.flushFromBpu    := flushFromBpu

  // --------------------------------------------------------------------------------
  // Interaction with backend
  // --------------------------------------------------------------------------------

  io.toBackend.wen     := (prediction.fire || bpuS2Redirect || bpuS3Redirect) && !redirect.valid
  io.toBackend.ftqIdx  := predictionPtr.value
  io.toBackend.startPc := prediction.bits.startPc

  // --------------------------------------------------------------------------------
  // Redirect from backend and IFU
  // --------------------------------------------------------------------------------

  io.toICache.redirectFlush := redirect.valid
  when(redirect.valid) {
    val newFtqIdx = redirect.bits.newFtqIdx // redirect.newFtqIdx is a def, make it a val here to prevent dup logic
    Seq(bpuPtr, pfPtr, fetchPtr).foreach(_ := newFtqIdx)
    // nothing from newFtqIdx on has been written yet, so everything before it has passed the point of no return.
    // This is assigned after the s3 update above, so a redirect wins over it, as it does for the other pointers.
    pnrPtr := newFtqIdx
  }

  io.toIfu.redirect.valid := backendRedirect.valid
  // TODO: only valid should be needed
  io.toIfu.redirect.bits := DontCare

  io.toBpu.redirect.valid          := redirect.valid
  io.toBpu.redirect.bits.cfiPc     := getCfiPcFromOffset(GuardedPcInit(redirect.bits.pc), redirect.bits.ftqOffset)
  io.toBpu.redirect.bits.target    := redirect.bits.target
  io.toBpu.redirect.bits.taken     := redirect.bits.taken
  io.toBpu.redirect.bits.attribute := redirect.bits.attribute
  io.toBpu.redirect.bits.meta      := RegNext(metaQueueRedirect(redirectFtqIdxInAdvance.value))
  io.toBpu.redirectFromIFU         := ifuRedirect.valid
  io.toBpu.redirect.bits.debug_scIdentity.foreach { identity =>
    identity.predictionId := perfQueue(redirect.bits.ftqIdx.value).bpuPerf.bpId
    identity.startPc := GuardedPcInit(redirect.bits.pc).unGuard.toUInt
    identity.rootPc := getRealCfiPcFromOffset(
      GuardedPcInit(redirect.bits.pc).unGuard, redirect.bits.ftqOffset, redirect.bits.isRVC
    )
    identity.fromIfu := (!backendRedirect.valid && ifuRedirect.valid).asUInt
    identity.isRvc := redirect.bits.isRVC.asUInt
  }

  resolveQueue.io.backendRedirect    := backendRedirect.valid
  resolveQueue.io.backendRedirectPtr := backendRedirect.bits.ftqIdx

  // --------------------------------------------------------------------------------
  // Resolve and train BPU
  // --------------------------------------------------------------------------------

  resolveQueue.io.backendResolve := io.fromBackend.resolve
  resolveQueue.io.ifuResolve     := ifuResolve

  private val trainingBuffer = Module(new FtqTrainingBuffer(FilterRedirectedTraining))
  trainingBuffer.io.redirect.valid := backendRedirect.valid
  trainingBuffer.io.redirect.bits.ftqIdx := backendRedirect.bits.ftqIdx
  trainingBuffer.io.redirect.bits.position := getAlignedPosition(
    GuardedPcInit(backendRedirect.bits.pc), backendRedirect.bits.ftqOffset
  )._1
  trainingBuffer.io.redirect.bits.flushSelf := backendRedirect.bits.flushItself()
  trainingBuffer.io.reuse.valid := bpuEnqueue
  trainingBuffer.io.reuse.bits := predictionPtr
  trainingBuffer.io.in.valid := resolveQueue.io.bpuTrain.valid
  trainingBuffer.io.in.bits.ftqIdx := resolveQueue.io.bpuTrain.bits.ftqIdx
  resolveQueue.io.bpuTrain.ready := trainingBuffer.io.in.ready

  private val trainBranches      = resolveQueue.io.bpuTrain.bits.branches
  private val trainCompareMatrix = CompareMatrix(VecInit(trainBranches.map(_.bits.cfiPosition)))
  // All branches after the first mispredicted branch must not update the predictors.
  private val trainFirstMispredictMask = trainCompareMatrix.getLowerElementMask(
    VecInit(trainBranches.map(b => b.valid && b.bits.mispredict))
  )

  private val trainingInput = trainingBuffer.io.in.bits.train
  trainingInput.meta := metaQueueResolve(resolveQueue.io.bpuTrain.bits.ftqIdx.value)
  trainingInput.startPcVec.foreach { dup =>
    dup.zipWithIndex.foreach { case (startPc, i) =>
      if (i == 0)
        startPc := resolveQueue.io.bpuTrain.bits.startPc // do not align startPcVec.head
      else
        startPc := getAlignedPc(resolveQueue.io.bpuTrain.bits.startPc + (i << FetchBlockAlignWidth).U)
    }
  }
  trainingInput.branches.zip(trainBranches).zip(trainFirstMispredictMask).foreach {
    case ((cachedBranch, branch), mask) =>
      cachedBranch.bits := branch.bits
      cachedBranch.valid := branch.valid && mask
  }
  trainingInput.perfMeta := perfQueue(resolveQueue.io.bpuTrain.bits.ftqIdx.value).bpuPerf
  trainingInput.debug_source := resolveQueue.io.bpuTrain.bits.debug_source

  io.toBpu.train.valid := trainingBuffer.io.out.valid
  io.toBpu.train.bits := trainingBuffer.io.out.bits
  trainingBuffer.io.out.ready := io.toBpu.train.ready

  trainingBuffer.io.trace.foreach { events =>
    events.zipWithIndex.foreach { case (event, lane) =>
      val table = ChiselDB.createTable(s"FtqTrainingBoundaryTrace_$lane", new FtqTrainingBoundaryTrace, true)
      table.log(data = event.bits, en = event.valid, clock = clock, reset = reset)
    }
  }

  if (bpuParameters.scParameters.EnableScTrace) {
    val trace = Wire(new FtqTrainingRedirectTrace)
    trace.ftqValue := backendRedirect.bits.ftqIdx.value
    trace.ftqFlag := backendRedirect.bits.ftqIdx.flag.asUInt
    trace.predictionId := perfQueue(backendRedirect.bits.ftqIdx.value).bpuPerf.bpId
    trace.startPc := GuardedPcInit(backendRedirect.bits.pc).unGuard.toUInt
    trace.pc := getRealCfiPcFromOffset(
      GuardedPcInit(backendRedirect.bits.pc).unGuard, backendRedirect.bits.ftqOffset, backendRedirect.bits.isRVC
    )
    trace.position := trainingBuffer.io.redirect.bits.position
    trace.flushSelf := backendRedirect.bits.flushItself().asUInt
    trace.mispredict := backendRedirect.bits.isMisPred.asUInt
    trace.taken := backendRedirect.bits.taken.asUInt
    val table = ChiselDB.createTable("FtqTrainingRedirectTrace", new FtqTrainingRedirectTrace, true)
    table.log(data = trace, en = backendRedirect.valid, clock = clock, reset = reset)
    val reuseTrace = Wire(new FtqTrainingReuseTrace)
    reuseTrace.ftqValue := predictionPtr.value
    reuseTrace.ftqFlag := predictionPtr.flag.asUInt
    reuseTrace.startPc := prediction.bits.startPc.unGuard.toUInt
    val reuseTable = ChiselDB.createTable("FtqTrainingReuseTrace", new FtqTrainingReuseTrace, true)
    reuseTable.log(data = reuseTrace, en = bpuEnqueue, clock = clock, reset = reset)
  }

  // default next state receives s3 prediction meta
  perfQueue := s3PerfQueue

  // resolve override next state
  private val lastPerfMetas = Wire(Vec(backendParams.BrhCnt, new PerfMeta))
  io.fromBackend.resolve.zipWithIndex.foreach { case (branch, i) =>
    val ftqIdx = branch.bits.ftqIdx.value
    val lastPerfMeta = WireInit(MuxCase(
      s3PerfQueue(ftqIdx),
      (0 until i).reverse.map { j =>
        val prevBranch = io.fromBackend.resolve(j)
        (prevBranch.valid && prevBranch.bits.ftqIdx.value === ftqIdx) -> lastPerfMetas(j)
      }
    ))
    val curPerfMeta = WireInit(lastPerfMeta)

    when(branch.valid) {
      val newBranchInfo = Wire(new BranchInfo)
      newBranchInfo.fromResolve(branch.bits)

      val curOH     = UIntToOH(newBranchInfo.cfiPosition, FetchBlockInstNum)
      val validMask = UIntToMask(newBranchInfo.cfiPosition +& 1.U, FetchBlockInstNum)
      val beforeKnownMispredict =
        Mux(
          lastPerfMeta.mispredict,
          newBranchInfo.cfiPosition < lastPerfMeta.mispredictBranchInfo.cfiPosition,
          true.B
        )

      when(beforeKnownMispredict) {
        curPerfMeta.isCfi := (lastPerfMeta.isCfi.asUInt | curOH).asBools
        curPerfMeta.cfiAttr := VecInit(lastPerfMeta.cfiAttr.zipWithIndex.map { case (attr, idx) =>
          Mux(curOH(idx), newBranchInfo.attribute, attr)
        })
        when(branch.bits.mispredict) {
          curPerfMeta.mispredict           := true.B
          curPerfMeta.mispredictBranchInfo := newBranchInfo
          curPerfMeta.isCfi                := ((lastPerfMeta.isCfi.asUInt | curOH) & validMask).asBools
        }
      }
      perfQueue(ftqIdx) := curPerfMeta
    }
    lastPerfMetas(i) := curPerfMeta
  }

  when(backendRedirect.valid && backendRedirect.bits.attribute.isNone) {
    val redirectFtqIdx = backendRedirect.bits.ftqIdx.value
    val newNonCfiInfo  = Wire(new NonCfiInfo)
    newNonCfiInfo.hasRedirect := true.B
    newNonCfiInfo.cfiPosition :=
      getAlignedPosition(GuardedPcInit(backendRedirect.bits.pc), backendRedirect.bits.ftqOffset)._1
    when(
      !s3PerfQueue(redirectFtqIdx).nonCfiInfo.hasRedirect ||
        newNonCfiInfo.cfiPosition < s3PerfQueue(redirectFtqIdx).nonCfiInfo.cfiPosition
    ) {
      perfQueue(redirectFtqIdx).nonCfiInfo := newNonCfiInfo
    }
  }

  // --------------------------------------------------------------------------------
  // Commit and train BPU
  // --------------------------------------------------------------------------------

  // Backend may send commit for on entry multiple times, but the entry is actually committed when it is committed for
  // the first time. The rest of the commits can be ignored.
  private val robCommitPtr = DataHoldBypass(
    io.fromBackend.commit.bits,
    FtqPtr(true.B, (FtqSize - 1).U),
    io.fromBackend.commit.valid
  )
  private val commit = commitPtr <= robCommitPtr
  when(commit) {
    commitPtr := commitPtr + 1.U
  }

  when(redirect.valid) {
    metaQueueCommit(redirect.bits.ftqIdx.value).attribute.rasAction := redirect.bits.attribute.rasAction
  }

  io.toBpu.commit.valid     := commit
  io.toBpu.commit.bits.meta := metaQueueCommit(commitPtr(0).value)

  // --------------------------------------------------------------------------------
  // Performance monitoring
  // --------------------------------------------------------------------------------
  private val redirectPerfMeta = perfQueue(backendRedirect.bits.ftqIdx.value).bpuPerf
  private val redirectCfiOffset = getAlignedPosition(
    GuardedPcInit(redirect.bits.pc),
    redirect.bits.ftqOffset
  )._1
  private val perf_backendRedirectBranchInfo = Wire(new BranchInfo)
  perf_backendRedirectBranchInfo.target      := GuardedPcInit(backendRedirect.bits.target).unGuard
  perf_backendRedirectBranchInfo.taken       := backendRedirect.bits.taken
  perf_backendRedirectBranchInfo.cfiPosition := redirectCfiOffset
  perf_backendRedirectBranchInfo.attribute   := backendRedirect.bits.attribute
  perf_backendRedirectBranchInfo.mispredict  := backendRedirect.bits.isMisPred
  perf_backendRedirectBranchInfo.debug_realCfiPc.foreach(_ := DontCare)
  private val perf_backendRedirectBlame = BlameBpuSource(
    backendRedirect.valid,
    redirectPerfMeta,
    perf_backendRedirectBranchInfo
  )

  private val commitPerfMeta = perfQueue(commitPtr(0).value)

  // Topdown analysis
  io.topdownOverride.valid := backendRedirect.valid || ifuRedirect.valid
  io.topdownOverride.bits.reason := Mux(
    backendRedirect.valid,
    MuxCase( // backend redirect
      TopDownCounters.OtherRedirectBubble.id.U,
      Seq(
        backendRedirect.bits.debugIsCtrl -> Mux1H(
          Seq(
            (BlameBpuSource.BlameType.BTB, TopDownCounters.BTBMissBubble.id.U),
            (BlameBpuSource.BlameType.RAS, TopDownCounters.RASMissBubble.id.U),
            (BlameBpuSource.BlameType.TAGE, TopDownCounters.TAGEMissBubble.id.U),
            (BlameBpuSource.BlameType.ITTAGE, TopDownCounters.ITTAGEMissBubble.id.U),
            (BlameBpuSource.BlameType.SC, TopDownCounters.SCMissBubble.id.U)
          ).map { case (blameType, counterType) =>
            (perf_backendRedirectBlame === blameType) -> counterType
          }
        ),
        backendRedirect.bits.debugIsMemVio -> TopDownCounters.MemVioRedirectBubble.id.U
      )
    ),
    Mux( // ifu redirect
      ifuRedirect.bits.isMisPred,
      // precheck redirect
      Mux(
        ifuRedirect.bits.attribute.isReturn,
        TopDownCounters.RASMissBubble.id.U, // return mispred, FIXME: can be a BTBMiss?
        TopDownCounters.BTBMissBubble.id.U  // notCfiTaken, invalidTaken, direct mispred
      ),
      // uncache redirect, attribute to OtherRedirect
      TopDownCounters.OtherRedirectBubble.id.U
    )
  )
  io.topdownOverride.bits.isIfuRedirect := ifuRedirect.valid && !backendRedirect.valid // prevent overriding ibuf

  private val topdownPipe = Module(new TopDownPipeline(1))
  topdownPipe.io.in := io.fromBpu.topdown
  topdownPipe.setReason(
    0,
    Seq(
      (
        flushFromBpu.shouldFlushByStage2(fetchPtr(0), true.B) ||
          flushFromBpu.shouldFlushByStage3(fetchPtr(0), true.B)
      )                                                                    -> TopDownCounters.OverrideBubble,
      (!(distanceBetween(bpuPtr(0), commitPtr(0)) < FtqSize.U))            -> TopDownCounters.FtqFullStall,
      (pfPtr(0) === fetchPtr(0) && bpTrainStallCnt >= BpTrainStallLimit.U) -> TopDownCounters.FtqUpdateBubble
    )
  )
  topdownPipe.setReason(Seq(
    io.topdownOverride.valid -> io.topdownOverride.bits.reason
  ))
  io.toICache.toMainPipe.bits.topdown := topdownPipe.io.out

  // Hardware performance monitors
  val perfEvents: Seq[(String, UInt)] = Seq()
  generatePerfEvent()

  // XSPerfCounters
  XSPerfSeqAccumulate(
    "squash_cycles_bp_wrong_redirect",
    backendRedirect.valid && backendRedirect.bits.isMisPred,
    Seq(
      ("wrong_taken", redirect.bits.taken =/= redirectPerfMeta.bpPred.taken),
      ("wrong_position", redirectCfiOffset =/= redirectPerfMeta.bpPred.cfiPosition),
      ("wrong_attribute", !(redirect.bits.attribute === redirectPerfMeta.bpPred.attribute)),
      ("wrong_target", redirect.bits.target =/= redirectPerfMeta.bpPred.target.toUInt)
    ),
    withPriority = true
  )

  XSPerfSeqAccumulate(
    "squash_cycles_bp_wrong_redirect_wrong_target",
    backendRedirect.valid && backendRedirect.bits.isMisPred &&
      redirect.bits.taken === redirectPerfMeta.bpPred.taken &&
      redirectCfiOffset === redirectPerfMeta.bpPred.cfiPosition &&
      redirect.bits.attribute === redirectPerfMeta.bpPred.attribute &&
      redirect.bits.target =/= redirectPerfMeta.bpPred.target.toUInt,
    Seq(
      ("conditional", redirect.bits.attribute.isConditional),
      ("direct", redirect.bits.attribute.isDirect),
      ("indirect", redirect.bits.attribute.isIndirect),
      ("indirect_ret_call", redirect.bits.attribute.isReturnAndCall && redirect.bits.attribute.isIndirect)
    )
  )

  private val perf_mispredS1SourceVec = BpuPredictionSource.Stage1.getValidSeq(redirectPerfMeta.bpSource.s1Source)
  private val perf_mispredS2SourceVec = BpuPredictionSource.Stage2.getValidSeq(redirectPerfMeta.bpSource.s2Source)
  private val perf_mispredS3SourceVec = BpuPredictionSource.Stage3.getValidSeq(redirectPerfMeta.bpSource.s3Source)

  XSPerfSeqAccumulate(
    "resolve_branch_mispredicts_s1_source",
    backendRedirect.valid && backendRedirect.bits.isMisPred &&
      !redirectPerfMeta.bpSource.s2Override && !redirectPerfMeta.bpSource.s3Override,
    perf_mispredS1SourceVec
  )

  XSPerfSeqAccumulate(
    "resolve_branch_mispredicts_s2_source",
    backendRedirect.valid && backendRedirect.bits.isMisPred &&
      redirectPerfMeta.bpSource.s2Override && !redirectPerfMeta.bpSource.s3Override,
    perf_mispredS2SourceVec
  )
  XSPerfSeqAccumulate(
    "resolve_branch_mispredicts_s3_source",
    backendRedirect.valid && backendRedirect.bits.isMisPred && redirectPerfMeta.bpSource.s3Override,
    perf_mispredS3SourceVec
  )
  XSPerfAccumulate("resolve_redirects", backendRedirect.valid)
  XSPerfAccumulate("resolve_branch_mispredicts", backendRedirect.valid && backendRedirect.bits.isMisPred)
  XSPerfAccumulate("resolve_other_redirects", backendRedirect.valid && !backendRedirect.bits.isMisPred)

  // Commit-time statistics, should be correct-path only
  XSPerfSeqAccumulate(
    "commit_branch",
    commit,
    Seq(
      ("num", true.B, PopCount(commitPerfMeta.isCfi)),
      ("mispredicts", true.B, commitPerfMeta.mispredict)
    )
  )

  private def PerfNumCfiWithAttr(
      perfMeta: PerfMeta,
      withAttr: BranchAttribute => Bool
  ): UInt =
    PopCount(perfMeta.isCfi zip perfMeta.cfiAttr map { case (v, attr) => v && withAttr(attr) })

  XSPerfSeqAccumulate(
    "commit_branch_type",
    commit,
    Seq(
      ("conditional", true.B, PerfNumCfiWithAttr(commitPerfMeta, attr => attr.isConditional)),
      ("direct", true.B, PerfNumCfiWithAttr(commitPerfMeta, attr => attr.isDirect)),
      ("indirect", true.B, PerfNumCfiWithAttr(commitPerfMeta, attr => attr.isIndirect)),
      (
        "indirect_retcall",
        true.B,
        PerfNumCfiWithAttr(commitPerfMeta, attr => attr.isReturnAndCall && attr.isIndirect)
      ),
      ("call", true.B, PerfNumCfiWithAttr(commitPerfMeta, attr => attr.isCall)),
      ("ret", true.B, PerfNumCfiWithAttr(commitPerfMeta, attr => attr.isReturn))
    )
  )

  private val perf_commitHasMispredict = commit && commitPerfMeta.mispredict
  private val perf_commitHasMispredictConditional =
    perf_commitHasMispredict && commitPerfMeta.mispredictBranchInfo.attribute.isConditional
  private val perf_commitHasEarlierNonCfiRedirect =
    perf_commitHasMispredict &&
      commitPerfMeta.nonCfiInfo.hasRedirect &&
      commitPerfMeta.nonCfiInfo.cfiPosition < commitPerfMeta.mispredictBranchInfo.cfiPosition
  private val perf_commitHasBpuMispredict =
    perf_commitHasMispredict && !perf_commitHasEarlierNonCfiRedirect
  XSPerfSeqAccumulate(
    "commit_branch_mispredicts_s1_mispred_s1_source",
    perf_commitHasMispredict &&
      !commitPerfMeta.bpuPerf.bpSource.s2Override && !commitPerfMeta.bpuPerf.bpSource.s3Override,
    BpuPredictionSource.Stage1.getValidSeq(commitPerfMeta.bpuPerf.bpSource.s1Source)
  )
  XSPerfSeqAccumulate(
    "commit_branch_mispredicts_s2_mispred_s2_source",
    perf_commitHasMispredict &&
      commitPerfMeta.bpuPerf.bpSource.s2Override && !commitPerfMeta.bpuPerf.bpSource.s3Override,
    BpuPredictionSource.Stage2.getValidSeq(commitPerfMeta.bpuPerf.bpSource.s2Source)
  )
  XSPerfSeqAccumulate(
    "commit_branch_mispredicts_s1_source",
    perf_commitHasMispredict,
    BpuPredictionSource.Stage1.getValidSeq(commitPerfMeta.bpuPerf.bpSource.s1Source)
  )
  XSPerfSeqAccumulate(
    "commit_branch_mispredicts_s2_source",
    perf_commitHasMispredict,
    BpuPredictionSource.Stage2.getValidSeq(commitPerfMeta.bpuPerf.bpSource.s2Source)
  )
  XSPerfSeqAccumulate(
    "commit_branch_mispredicts_s3_source",
    perf_commitHasMispredict,
    BpuPredictionSource.Stage3.getValidSeq(commitPerfMeta.bpuPerf.bpSource.s3Source)
  )
  XSPerfSeqAccumulate(
    "commit_branch_mispredicts_reason",
    perf_commitHasBpuMispredict,
    BlameBpuSource.BlameType.getValidSeq(BlameBpuSource(
      perf_commitHasMispredict,
      commitPerfMeta.bpuPerf,
      commitPerfMeta.mispredictBranchInfo
    ))
  )
  XSPerfAccumulate(
    "commit_branch_mispredicts_reason_non_cfi_redirect",
    perf_commitHasEarlierNonCfiRedirect
  )
  XSPerfSeqAccumulate(
    "commit_conditional_branch_mispredicts_reason",
    perf_commitHasMispredictConditional,
    BlameBpuSource.BlameType.getValidSeq(BlameBpuSource(
      perf_commitHasMispredictConditional,
      commitPerfMeta.bpuPerf,
      commitPerfMeta.mispredictBranchInfo
    ))
  )

  private val mispredictAttr = commitPerfMeta.mispredictBranchInfo.attribute
  XSPerfSeqAccumulate(
    "commit_branch_mispredicts_type",
    perf_commitHasMispredict,
    Seq(
      ("conditional", mispredictAttr.isConditional),
      ("direct", mispredictAttr.isDirect),
      ("indirect", mispredictAttr.isIndirect),
      ("indirect_retcall", mispredictAttr.isReturnAndCall && mispredictAttr.isIndirect),
      ("call", mispredictAttr.isCall),
      ("ret", mispredictAttr.isReturn)
    )
  )

  XSPerfSeqRolling(
    "rolling_commit_mispredict",
    perf_commitHasMispredict,
    Seq(
      ("conditional", mispredictAttr.isConditional),
      ("direct", mispredictAttr.isDirect),
      ("indirect", mispredictAttr.isIndirect),
      ("indirect_retcall", mispredictAttr.isReturnAndCall && mispredictAttr.isIndirect),
      ("call", mispredictAttr.isCall),
      ("ret", mispredictAttr.isReturn)
    ),
    10000,
    clock,
    reset
  )

  XSPerfRolling("rolling_ifu_redirect", io.fromIfu.wbRedirect.valid, 10000, clock, reset)

  XSPerfHistogram(
    "distance_between_bpu_commit",
    distanceBetween(bpuPtr(0), commitPtr(0)),
    true.B,
    0,
    FtqSize + 1
  )
  XSPerfHistogram(
    "distance_between_ifu_commit",
    distanceBetween(fetchPtr(0), commitPtr(0)),
    true.B,
    0,
    FtqSize + 1
  )
  XSPerfHistogram(
    "distance_between_bpu_ifu",
    distanceBetween(bpuPtr(0), fetchPtr(0)),
    true.B,
    0,
    FtqSize + 1
  )
  XSPerfAccumulate(
    "total_commits",
    commit
  )
  XSPerfAccumulate(
    "total_fetch",
    io.toICache.toMainPipe.fire
  )
  XSPerfAccumulate(
    "1fetch",
    io.toICache.toMainPipe.fire && !io.fromICache.fromMainPipe.realTwoFetchValid
  )
  XSPerfAccumulate(
    "2fetch",
    io.toICache.toMainPipe.fire && io.fromICache.fromMainPipe.realTwoFetchValid
  )
  XSPerfSeqAccumulate(
    "2fetch_fail_reason",
    io.toICache.toMainPipe.fire && !io.fromICache.fromMainPipe.realTwoFetchValid,
    Seq(
      ("fb_not_passed_pnr", !passedPnr(fetchPtr(1))),
      ("fb1_exception", backendException.hasException && backendFlagPtr === fetchPtr(0)),
      ("fb2_exception", backendException.hasException && backendFlagPtr === fetchPtr(1)),
      ("total_size", (fetchReq(0).size +& fetchReq(1).size) > FetchBlockInstNum.U),
      ("page_conflict", fetchReq(0).vPageNumber =/= fetchReq(1).vPageNumber)
    ) ++ TwoFetchFailReason.getValidSeq(io.fromICache.fromMainPipe.perf_twoFetchFailReason),
    withPriority = true
  )
}
