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
import xiangshan.frontend.bpu.BpuTrain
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
  // Bpu writes one resolve meta per lookup, at the entry that lookup started from. A group's later blocks are
  // enqueued without one, so they must not be trained from whatever the index happened to hold before.
  private val metaQueueResolveValid = RegInit(VecInit.fill(FtqSize)(false.B))
  // Remember which branch the IFU supplied, so training can distinguish the original BPU miss.
  private val residualCorrections = RegInit(0.U.asTypeOf(Vec(FtqSize, Valid(new ResidualCorrection))))

  // IFU queries both blocks at predecode, after the original fetch request. Never wait for a missing meta.
  private val residualEvents = io.fromIfu.residualReq.zip(io.toIfu.residual).map { case (req, resp) =>
    val idx       = req.bits.value
    val entry     = entryQueue(idx)
    val meta      = metaQueueResolve(idx)
    val metaValid = passedPnr(req.bits) && metaQueueResolveValid(idx)
    val tage      = meta.tage.standalone
    val ittage    = meta.ittage.standalone
    val taken     = req.valid && metaValid && tage.firstTakenValid
    val uncovered = taken && !tage.mbtbHit
    val inRange   = uncovered && (tage.firstTakenPos < entry.endPosition ||
      (!entry.taken && tage.firstTakenPos === entry.endPosition))
    val hit = req.valid && metaValid && ittage.hit

    resp.brTakenPos.valid := inRange && tage.confidence.isSaturatePositive
    resp.brTakenPos.bits  := tage.firstTakenPos
    resp.jalrTarget.valid := hit && ittage.confidence.isSaturatePositive
    resp.jalrTarget.bits  := ittage.target

    Seq(
      "residual_requests"         -> req.valid,
      "residual_meta_unavailable" -> (req.valid && !metaValid),
      "residual_tage_valid"       -> taken,
      "residual_tage_mbtb_miss"   -> uncovered,
      "residual_tage_in_range"    -> inRange,
      "residual_tage_high_conf"   -> resp.brTakenPos.valid,
      "residual_ittage_hit"       -> hit,
      "residual_ittage_high_conf" -> resp.jalrTarget.valid
    )
  }
  residualEvents.transpose.foreach(events => XSPerfAccumulate(events.head._1, PopCount(events.map(_._2))))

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
  private val residualRedirect = ifuRedirect.valid && !backendRedirect.valid &&
    RegNext(io.fromIfu.wbRedirect.bits.residual, false.B)
  when(residualRedirect) {
    val ptr = ifuRedirect.bits.ftqIdx
    val correction = residualCorrections(ptr.value)
    correction.valid         := true.B
    correction.bits.flag     := ptr.flag
    correction.bits.position := getAlignedPosition(entryQueue(ptr.value).startPc, ifuRedirect.bits.ftqOffset)._1
    correction.bits.isBr     := ifuRedirect.bits.attribute.isConditional
  }
  XSPerfAccumulate("residual_br_redirect", residualRedirect && ifuRedirect.bits.attribute.isConditional)
  XSPerfAccumulate("residual_jalr_target_used", residualRedirect && ifuRedirect.bits.attribute.needIttage)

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

  // One enqueue carries up to MaxPredictionNum blocks and cannot be partially accepted, so that many entries must be
  // free before we accept one.
  private val ftqHasRoom = distanceBetween(bpuPtr(0), commitPtr(0)) <= (FtqSize - MaxPredictionNum).U

  // We limit the distance between BP and IF and stall counts of BP train so that branch update can be written back to
  // BPU
  private val bpNotRunTooFar = distanceBetween(bpuPtr(0), fetchPtr(0)) < PrefetchDepth.U &&
    bpTrainStallCnt < BpTrainStallLimit.U

  io.fromBpu.prediction.ready := ftqHasRoom && bpNotRunTooFar
  io.fromBpu.meta.ready       := true.B

  private val prediction       = io.fromBpu.prediction
  private val predictionBlocks = prediction.bits.blocks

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
  // blocks of one enqueue occupy consecutive entries starting from predictionPtr
  private val predictionPtrVec = Wire(new FtqPtrVec(MaxPredictionNum))
  predictionPtrVec := predictionPtr

  when(prediction.bits.s3Override) {
    bpuPtr := io.fromBpu.s3FtqPtr + prediction.bits.numBlocks
  }.elsewhen(prediction.bits.s2Override) {
    bpuPtr := io.fromBpu.s2FtqPtr + prediction.bits.numBlocks
  }.elsewhen(bpuEnqueue) {
    bpuPtr := bpuPtr + prediction.bits.numBlocks
  }

  private val entryEnqueue = (prediction.fire || bpuS2Redirect || bpuS3Redirect) && !redirect.valid
  when(entryEnqueue) {
    predictionBlocks.zip(predictionPtrVec.ptrs).foreach { case (block, ptr) =>
      when(block.valid) {
        metaQueueResolveValid(ptr.value)  := false.B
        residualCorrections(ptr.value).valid := false.B
        entryQueue(ptr.value).startPc     := block.bits.startPc
        entryQueue(ptr.value).taken       := block.bits.taken
        entryQueue(ptr.value).endPosition := block.bits.endPosition
      }
    }
  }

  // Enqueue contract: blocks are enqueued atomically into consecutive entries with no holes, a block only exists
  // because its predecessor jumped, and it starts where its predecessor jumped to. The last property is what lets
  // consumers keep reading a block's target from its successor's startPc.
  predictionBlocks.zip(predictionBlocks.tail).zipWithIndex.foreach { case ((previous, block), i) =>
    XSError(
      prediction.valid && block.valid && !previous.valid,
      s"prediction block ${i + 1} is valid while block $i is not\n"
    )
    XSError(
      prediction.valid && block.valid && !previous.bits.taken,
      s"prediction block ${i + 1} is valid while block $i is not taken\n"
    )
    XSError(
      prediction.valid && block.valid && block.bits.startPc =/= previous.bits.target,
      s"prediction block ${i + 1} does not start at block $i's target\n"
    )
  }

  private val s3PerfQueue = WireInit(perfQueue)
  when(io.fromBpu.meta.valid) {
    val s3BpuPtr = io.fromBpu.s3FtqPtr.value
    // Recovery state belongs to every entry of a group, not just the one the lookup started from. A redirect can name
    // any of them, and rebuilds its history and return stack from what that entry records, so an entry left holding
    // whatever the index last had would recover to a state that never existed. Bpu supplies one redirect meta per
    // block, as block i's path history starts after the i taken blocks before it.
    (0 until MaxPredictionNum).foreach { i =>
      when(i.U < io.fromBpu.s3NumBlocks) {
        metaQueueRedirect((io.fromBpu.s3FtqPtr + i.U).value) := io.fromBpu.meta.bits.redirectMeta(i)
      }
    }
    metaQueueResolve(s3BpuPtr)      := io.fromBpu.meta.bits.resolveMeta
    metaQueueResolveValid(s3BpuPtr) := true.B
    metaQueueCommit(s3BpuPtr)       := io.fromBpu.meta.bits.commitMeta

    s3PerfQueue(s3BpuPtr).bpuPerf := io.fromBpu.perfMeta
    s3PerfQueue(s3BpuPtr).isCfi.foreach(_ := false.B)
    s3PerfQueue(s3BpuPtr).mispredict             := false.B
    s3PerfQueue(s3BpuPtr).nonCfiInfo.hasRedirect := false.B
    s3PerfQueue(s3BpuPtr).nonCfiInfo.cfiPosition := 0.U
  }

  // The group sitting in s3 always leaves s3 in the next cycle, whether or not it overrides, and an override writes
  // its final prediction straight into Ftq instead of sending it around the Bpu pipeline again. So by the next cycle
  // every entry it occupies has passed the point of no return, and pnrPtr can be advanced past all of them.
  // A redirect resets pnrPtr along with the other pointers, see the redirect section below.
  when(io.fromBpu.meta.valid) {
    pnrPtr := io.fromBpu.s3FtqPtr + io.fromBpu.s3NumBlocks
  }

  // The entry in s3 can still be overridden, so pnrPtr must never have passed it. In steady state pnrPtr equals
  // s3FtqPtr, so this also catches pnrPtr being advanced too far.
  XSError(
    io.fromBpu.meta.valid && pnrPtr > io.fromBpu.s3FtqPtr,
    "pnrPtr passed the entry that is still in Bpu s3\n"
  )

  resolveQueue.io.bpuEnqueue    := VecInit(predictionBlocks.map(block => bpuEnqueue && block.valid))
  resolveQueue.io.bpuEnqueuePtr := predictionPtrVec.ptrs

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

  private val pfDistance    = distanceBetween(pfPtr(0), fetchPtr(0))
  private val pfConfig      = ftqParameters.adaptivePrefetch
  private val pfLimit       = WireDefault(0.U(log2Ceil(pfConfig.DistanceHigh + 1).W))
  private val fdipAvailable = bpuPtr(0) > pfPtr(0) && !redirect.valid
  private val fdipOverridden = (bpuS2Redirect && pfPtr >= io.fromBpu.s2FtqPtr) ||
    (bpuS3Redirect && pfPtr >= io.fromBpu.s3FtqPtr)
  // A limit change must not retract a pending FDIP request under ICache backpressure.
  private val pendingFdip = RegNext(
    io.toICache.toPrefetch.valid && !io.toICache.toPrefetch.ready && prefetchQueue.io.deq.bits.numFdip.orR &&
      !redirect.valid && !fdipOverridden,
    false.B
  )
  // A saturated residual target is only a hint: keep the middle distance even on an MBTB miss.
  // Never wait for S3 metadata. A second FB must not bypass the same check through dual FDIP.
  private val pfMeta = pfPtr.ptrs.map(ptr => metaQueueResolve(ptr.value))
  private val pfMetaValid = pfPtr.ptrs.map(ptr => passedPnr(ptr) && metaQueueResolveValid(ptr.value))
  private val strongIttage = pfMeta.map { meta =>
    val ittage = meta.ittage.standalone
    ittage.hit && ittage.confidence.isSaturatePositive
  }
  private val localRisk = pfMeta.indices.map(i => pfMetaValid(i) && strongIttage(i) && !pfMeta(i).mbtbOutputHit)
  private val pauseFdip    = pfLimit.orR && pfDistance >= pfLimit && !pendingFdip
  private val localEnabled = pfConfig.Enable.B && !pendingFdip && !fdipOverridden
  private val pauseIttage  = localEnabled && pfDistance >= pfConfig.DistanceMid.U && localRisk(0)
  private val allowFdip    = fdipAvailable && !pauseFdip && !pauseIttage
  prefetchQueue.io.fdip.deferSecond := localEnabled && pfDistance >= (pfConfig.DistanceMid - 1).U && localRisk(1)

  prefetchQueue.io.fdip.entries.zipWithIndex.foreach { case (qPort, i) =>
    qPort.bits := entryQueue(pfPtr(i).value)
    if (i == 0) {
      qPort.valid := allowFdip
    } else {
      qPort.valid := allowFdip &&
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
  prefetchQueue.io.fdip.distance := pfDistance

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

  io.toBackend.wen     := VecInit(predictionBlocks.map(block => entryEnqueue && block.valid))
  io.toBackend.ftqIdx  := VecInit(predictionPtrVec.ptrs.map(_.value))
  io.toBackend.startPc := VecInit(predictionBlocks.map(_.bits.startPc))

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
  // TraceRTL rewinds the trace to the redirecting instruction.
  if (env.TraceRTLMode) io.toIfu.redirect.bits := backendRedirect.bits

  io.toBpu.redirect.valid          := redirect.valid
  io.toBpu.redirect.bits.cfiPc     := getCfiPcFromOffset(GuardedPcInit(redirect.bits.pc), redirect.bits.ftqOffset)
  io.toBpu.redirect.bits.target    := redirect.bits.target
  io.toBpu.redirect.bits.taken     := redirect.bits.taken
  io.toBpu.redirect.bits.attribute := redirect.bits.attribute
  io.toBpu.redirect.bits.meta      := RegNext(metaQueueRedirect(redirectFtqIdxInAdvance.value))
  io.toBpu.redirectFromIFU         := ifuRedirect.valid

  resolveQueue.io.backendRedirect    := backendRedirect.valid
  resolveQueue.io.backendRedirectPtr := backendRedirect.bits.ftqIdx

  // --------------------------------------------------------------------------------
  // Resolve and train BPU
  // --------------------------------------------------------------------------------

  resolveQueue.io.backendResolve := io.fromBackend.resolve
  resolveQueue.io.ifuResolve     := ifuResolve

  private val trainCache      = RegInit(0.U.asTypeOf(Valid(new BpuTrain)))
  private val trainIndexCache = RegInit(0.U.asTypeOf(new FtqPtr))

  resolveQueue.io.bpuTrain.ready := !trainCache.valid || io.toBpu.train.fire

  private val flushTrainCache =
    backendRedirect.valid && trainCache.valid && trainIndexCache > backendRedirect.bits.ftqIdx

  private val trainPtr           = resolveQueue.io.bpuTrain.bits.ftqIdx
  private val trainCorrection    = residualCorrections(trainPtr.value)
  private val correctedBlock     = trainCorrection.valid && trainCorrection.bits.flag === trainPtr.flag
  private val trainBranches      = resolveQueue.io.bpuTrain.bits.branches
  private val trainCompareMatrix = CompareMatrix(VecInit(trainBranches.map(_.bits.cfiPosition)))
  // All branches after the first mispredicted branch must not update the predictors.
  private val trainFirstMispredictMask = trainCompareMatrix.getLowerElementMask(
    VecInit(trainBranches.map(b => b.valid && b.bits.mispredict))
  )
  // The IFU terminated the block at the correction, even when no backend redirect was needed.
  private val trainValidMask = trainBranches.zip(trainFirstMispredictMask).map { case (branch, onPath) =>
    branch.valid && onPath && (!correctedBlock || branch.bits.cfiPosition <= trainCorrection.bits.position)
  }

  when(flushTrainCache) {
    trainCache.valid := false.B
  }.elsewhen(resolveQueue.io.bpuTrain.fire) {
    // Due to timing considerations, resolve queue does not flush resolves in the first cycle of a redirect. As a
    // result, these resolves may be enqueued and flushed in the next cycle. However, they may also be dequeued in the
    // next cycle without being flushed in time. Therefore, the redirect is propagated one cycle later here to prevent
    // this case.
    val needFlush = backendRedirect.valid && resolveQueue.io.bpuTrain.bits.ftqIdx > backendRedirect.bits.ftqIdx ||
      RegNext(backendRedirect.valid) && resolveQueue.io.bpuTrain.bits.ftqIdx > RegNext(backendRedirect.bits.ftqIdx)

    // An entry Bpu never wrote a resolve meta for has nothing to train the predictors with. With a single block per
    // enqueue every entry starts a lookup of its own, so there is no such entry to filter out.
    val trainHasMeta =
      if (MaxPredictionNum == 1) true.B
      else metaQueueResolveValid(resolveQueue.io.bpuTrain.bits.ftqIdx.value)

    trainCache.valid     := !needFlush && trainHasMeta && trainValidMask.reduce(_ || _)
    trainCache.bits.meta := metaQueueResolve(resolveQueue.io.bpuTrain.bits.ftqIdx.value)
    trainCache.bits.startPcVec.foreach { dup =>
      dup.zipWithIndex.foreach { case (startPc, i) =>
        if (i == 0)
          startPc := resolveQueue.io.bpuTrain.bits.startPc // do not align startPcVec.head
        else
          startPc := getAlignedPc(resolveQueue.io.bpuTrain.bits.startPc + (i << FetchBlockAlignWidth).U)
      }
    }
    // Keep backend mispredictions intact through path filtering. At a residual correction the BPU
    // originally fell through this position, so only a real taken outcome is a BPU miss.
    trainCache.bits.branches.zip(trainBranches).zip(trainValidMask).foreach {
      case ((cachedBranch, branch), mask) =>
        cachedBranch.bits  := branch.bits
        cachedBranch.valid := mask
        when(mask && correctedBlock && trainCorrection.bits.matches(branch.bits)) {
          cachedBranch.bits.mispredict := branch.bits.taken
        }
    }
    trainCache.bits.perfMeta     := perfQueue(resolveQueue.io.bpuTrain.bits.ftqIdx.value).bpuPerf
    trainCache.bits.debug_source := resolveQueue.io.bpuTrain.bits.debug_source
    trainIndexCache              := resolveQueue.io.bpuTrain.bits.ftqIdx
  }.elsewhen(io.toBpu.train.fire) {
    trainCache.valid := false.B
  }

  io.toBpu.train.valid := trainCache.valid && !flushTrainCache
  io.toBpu.train.bits  := trainCache.bits
  XSError(
    io.toBpu.train.fire && PopCount(trainCache.bits.branches.map(b => b.valid && b.bits.mispredict)) > 1.U,
    "Multiple BPU training misses in one FTQ block\n"
  )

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

  if (pfConfig.Enable) {
    val control = Module(new AdaptivePrefetch(pfConfig))
    control.io.s3Override.valid := io.fromBpu.meta.valid && !redirect.valid
    control.io.s3Override.bits  := bpuS3Redirect
    control.io.miss             := io.fromICache.fdipMiss

    // Count a backend control-flow redirect once, only if its FB survives to commit.
    // Clear every newly allocated slot, including secondary blocks in a prediction group.
    val mispredicted = RegInit(VecInit.fill(FtqSize)(false.B))
    when(entryEnqueue) {
      predictionBlocks.zip(predictionPtrVec.ptrs).foreach { case (block, ptr) =>
        when(block.valid) { mispredicted(ptr.value) := false.B }
      }
    }
    when(backendRedirect.valid && backendRedirect.bits.isMisPred && !backendRedirect.bits.attribute.isNone) {
      mispredicted(backendRedirect.bits.ftqIdx.value) := true.B
    }
    control.io.redirect.valid := commit
    control.io.redirect.bits  := mispredicted(commitPtr(0).value)
    pfLimit                   := control.io.limit

    val paused = fdipAvailable && pauseFdip
    XSPerfAccumulate("pf_control_pause_low", paused && pfLimit === pfConfig.DistanceLow.U)
    XSPerfAccumulate("pf_control_pause_mid", paused && pfLimit === pfConfig.DistanceMid.U)
    XSPerfAccumulate("pf_control_pause_high", paused && pfLimit === pfConfig.DistanceHigh.U)
    XSPerfAccumulate(
      "pf_control_pause_effective",
      paused && io.toICache.toPrefetch.ready && !io.toICache.toPrefetch.valid && !fdipOverridden
    )
    XSPerfHistogram("pf_control_distance_hist", pfDistance, true.B, 0, FtqSize + 1)

    // Count each metadata-ready head once, even if it stalls or a software prefetch wins.
    val headReady = fdipAvailable && !fdipOverridden && pfMetaValid(0)
    val advanced  = io.toICache.toPrefetch.fire && prefetchQueue.io.deq.bits.numFdip.orR
    val counted   = RegNext(headReady && !advanced, false.B)
    val sample    = headReady && !counted
    XSPerfAccumulate("pf_ittage_hit", sample && pfMeta(0).ittage.standalone.hit)
    XSPerfAccumulate("pf_ittage_high_conf", sample && strongIttage(0))
    XSPerfAccumulate("pf_ittage_high_conf_mbtb_miss", sample && localRisk(0))
    val localOnly = fdipAvailable && pauseIttage && !pauseFdip
    val localCounted = RegInit(false.B)
    when(advanced || redirect.valid || fdipOverridden) {
      localCounted := false.B
    }.elsewhen(localOnly) {
      localCounted := true.B
    }
    XSPerfAccumulate("pf_pause_ittage_only_heads", localOnly && !localCounted)
    XSPerfAccumulate("pf_pause_ittage", fdipAvailable && pauseIttage)
    XSPerfAccumulate("pf_pause_ittage_only", localOnly)
    XSPerfAccumulate(
      "pf_pause_ittage_effective",
      localOnly && io.toICache.toPrefetch.ready && !io.toICache.toPrefetch.valid
    )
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

  // Count only corrections reached on the committed path. perfQueue uses the backend's
  // actual direction/target check, independently of the BPU training bit above.
  private val committedCorrection = residualCorrections(commitPtr(0).value)
  private val correctionPos = committedCorrection.bits.position
  private val correctionReached = commit && committedCorrection.valid &&
    committedCorrection.bits.flag === commitPtr(0).flag && commitPerfMeta.isCfi(correctionPos) &&
    (!commitPerfMeta.nonCfiInfo.hasRedirect || commitPerfMeta.nonCfiInfo.cfiPosition > correctionPos) &&
    (!commitPerfMeta.mispredict || commitPerfMeta.mispredictBranchInfo.cfiPosition >= correctionPos)
  private val correctionWrong = commitPerfMeta.mispredict &&
    commitPerfMeta.mispredictBranchInfo.cfiPosition === correctionPos
  private val correctionAttr = commitPerfMeta.cfiAttr(correctionPos)
  private val verifiedBr = correctionReached && committedCorrection.bits.isBr && correctionAttr.isConditional
  private val verifiedJalr = correctionReached && !committedCorrection.bits.isBr && correctionAttr.needIttage
  XSPerfAccumulate("residual_br_correct", verifiedBr && !correctionWrong)
  XSPerfAccumulate("residual_br_wrong", verifiedBr && correctionWrong)
  XSPerfAccumulate("residual_jalr_correct", verifiedJalr && !correctionWrong)
  XSPerfAccumulate("residual_jalr_wrong", verifiedJalr && correctionWrong)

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
      !ftqHasRoom                                                          -> TopDownCounters.FtqFullStall,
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

  // A group's later blocks are enqueued without Bpu meta of their own, so their perf meta describes whichever block
  // last held the index. Attributing a mispredict from one would blame a prediction that was never made.
  private val perf_commitHasMispredict =
    commit && commitPerfMeta.mispredict && metaQueueResolveValid(commitPtr(0).value)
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
