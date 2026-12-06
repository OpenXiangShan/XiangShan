// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.ftq

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.frontend.bpu.BpuTrain

class FtqTrainingEntry(implicit p: Parameters) extends FtqBundle {
  val ftqIdx = new FtqPtr
  val train = new BpuTrain
}

class TrainingRedirectBoundary(implicit p: Parameters) extends FtqBundle {
  val ftqIdx = new FtqPtr
  val position = UInt(CfiPositionWidth.W)
  val flushSelf = Bool()
}

/** UInt leaves retain the ChiselDB encoding contract. Stage 0 accepts a queue
  * batch; stage 1 consumes or discards the cached batch. Neither is a SRAM write.
  */
class FtqTrainingBoundaryTrace(implicit p: Parameters) extends FtqBundle {
  val stage = UInt(1.W)
  val ftqValue = UInt(FtqPtr.width.W)
  val ftqFlag = UInt(1.W)
  val predictionId = UInt(XLEN.W)
  val startPc = UInt(VAddrBits.W)
  val seqNum = UInt(64.W)
  val pc = UInt(VAddrBits.W)
  val pcValid = UInt(1.W)
  val position = UInt(CfiPositionWidth.W)
  val conditional = UInt(1.W)
  val scCandidate = UInt(1.W)
  val taken = UInt(1.W)
  val mispredict = UInt(1.W)
  val savedValid = UInt(1.W)
  val savedPosition = UInt(CfiPositionWidth.W)
  val savedFlushSelf = UInt(1.W)
  val currentValid = UInt(1.W)
  val currentPosition = UInt(CfiPositionWidth.W)
  val currentFlushSelf = UInt(1.W)
  val reused = UInt(1.W)
  val legacyFlush = UInt(1.W)
  val boundaryAllowed = UInt(1.W)
  val filterEnabled = UInt(1.W)
  val kept = UInt(1.W)
}

class FtqTrainingRedirectTrace(implicit p: Parameters) extends FtqBundle {
  val ftqValue = UInt(FtqPtr.width.W)
  val ftqFlag = UInt(1.W)
  val predictionId = UInt(XLEN.W)
  val startPc = UInt(VAddrBits.W)
  val pc = UInt(VAddrBits.W)
  val position = UInt(CfiPositionWidth.W)
  val flushSelf = UInt(1.W)
  val mispredict = UInt(1.W)
  val taken = UInt(1.W)
}

class FtqTrainingReuseTrace(implicit p: Parameters) extends FtqBundle {
  val ftqValue = UInt(FtqPtr.width.W)
  val ftqFlag = UInt(1.W)
  val startPc = UInt(VAddrBits.W)
}

/** The production one-entry FTQ training cache, including the legacy pointer
  * flushes. A redirect cutoff is checked at both acceptance and delivery so a
  * batch held under backpressure cannot escape a later same-FTQ redirect.
  */
class FtqTrainingBuffer(filterRedirected: Boolean)(implicit p: Parameters) extends FtqModule {
  private val traceEnabled = frontendParameters.bpuParameters.scParameters.EnableScTrace
  println(s"FTQ FilterRedirectedTraining=$filterRedirected")
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new FtqTrainingEntry))
    val out = Decoupled(new BpuTrain)
    val redirect = Input(Valid(new TrainingRedirectBoundary))
    val reuse = Input(Valid(new FtqPtr))
    val trace = Option.when(traceEnabled)(Output(Vec(2 * ResolveEntryBranchNumber, Valid(new FtqTrainingBoundaryTrace))))
  })

  private val cache = RegInit(0.U.asTypeOf(Valid(new FtqTrainingEntry)))
  private val previousRedirectValid = RegNext(io.redirect.valid, false.B)
  private val previousRedirectPtr = RegEnable(io.redirect.bits.ftqIdx, io.redirect.valid)
  private val flushCache = io.redirect.valid && cache.valid && cache.bits.ftqIdx > io.redirect.bits.ftqIdx
  private val flushIncoming = io.redirect.valid && io.in.bits.ftqIdx > io.redirect.bits.ftqIdx ||
    previousRedirectValid && io.in.bits.ftqIdx > previousRedirectPtr

  private val requests = Seq(io.in.bits, cache.bits)
  private val originalMasks = requests.map(entry => VecInit(entry.train.branches.map(_.valid)))
  private val boundaryMasks = WireDefault(VecInit.fill(2)(VecInit.fill(ResolveEntryBranchNumber)(true.B)))
  private val savedMatches = WireDefault(VecInit.fill(2)(false.B))
  private val currentMatches = WireDefault(VecInit.fill(2)(false.B))
  private val reused = WireDefault(VecInit.fill(2)(false.B))
  private val savedPositions = WireDefault(VecInit.fill(2)(0.U(CfiPositionWidth.W)))
  private val savedFlushSelf = WireDefault(VecInit.fill(2)(false.B))

  if (filterRedirected || traceEnabled) {
    val valid = RegInit(VecInit.fill(FtqSize)(false.B))
    val flags = RegInit(VecInit.fill(FtqSize)(false.B))
    val positions = RegInit(VecInit.fill(FtqSize)(0.U(CfiPositionWidth.W)))
    val flushSelf = RegInit(VecInit.fill(FtqSize)(false.B))

    // Reuse invalidates the old slot even when a redirect rewinds to the same
    // pointer value/flag. Old cache and dequeue payloads are rejected this cycle.
    when(io.reuse.valid) { valid(io.reuse.bits.value) := false.B }
    when(io.redirect.valid) {
      val slot = io.redirect.bits.ftqIdx.value
      val oldMatches = valid(slot) && flags(slot) === io.redirect.bits.ftqIdx.flag &&
        !(io.reuse.valid && io.reuse.bits.value === slot)
      val oldIsEarlier = positions(slot) < io.redirect.bits.position
      val equalPosition = positions(slot) === io.redirect.bits.position
      valid(slot) := true.B
      flags(slot) := io.redirect.bits.ftqIdx.flag
      positions(slot) := Mux(oldMatches && oldIsEarlier, positions(slot), io.redirect.bits.position)
      flushSelf(slot) := Mux(oldMatches && oldIsEarlier, flushSelf(slot),
        io.redirect.bits.flushSelf || oldMatches && equalPosition && flushSelf(slot))
    }

    requests.zipWithIndex.foreach { case (entry, stage) =>
      val slot = entry.ftqIdx.value
      reused(stage) := io.reuse.valid && io.reuse.bits.value === slot
      savedMatches(stage) := valid(slot) && flags(slot) === entry.ftqIdx.flag && !reused(stage)
      currentMatches(stage) := io.redirect.valid && io.redirect.bits.ftqIdx === entry.ftqIdx
      savedPositions(stage) := positions(slot)
      savedFlushSelf(stage) := flushSelf(slot)
      entry.train.branches.zipWithIndex.foreach { case (branch, lane) =>
        val position = branch.bits.cfiPosition
        val savedAllows = position < positions(slot) || position === positions(slot) && !flushSelf(slot)
        val currentAllows = position < io.redirect.bits.position ||
          position === io.redirect.bits.position && !io.redirect.bits.flushSelf
        boundaryMasks(stage)(lane) := !reused(stage) &&
          (!savedMatches(stage) || savedAllows) && (!currentMatches(stage) || currentAllows)
      }
    }
  }

  private val masks = originalMasks.zipWithIndex.map { case (original, stage) =>
    VecInit(original.zip(boundaryMasks(stage)).map { case (valid, allowed) =>
      if (filterRedirected) valid && allowed else valid
    })
  }
  private val dropCache = if (filterRedirected) cache.valid && !masks(1).asUInt.orR else false.B
  io.out.valid := cache.valid && !flushCache && !dropCache
  io.out.bits := cache.bits.train
  io.out.bits.branches.zip(masks(1)).foreach { case (branch, keep) => branch.valid := keep }
  // A fully masked batch is consumed internally, including under output stalls.
  io.in.ready := (!cache.valid || io.out.fire || dropCache) && !flushCache

  when(flushCache) {
    cache.valid := false.B
  }.elsewhen(io.in.fire) {
    cache.valid := !flushIncoming && (if (filterRedirected) masks.head.asUInt.orR else true.B)
    cache.bits := io.in.bits
    cache.bits.train.branches.zip(masks.head).foreach { case (branch, keep) => branch.valid := keep }
  }.elsewhen(io.out.fire || dropCache) {
    cache.valid := false.B
  }

  io.trace.foreach { traces =>
    requests.zipWithIndex.foreach { case (entry, stage) =>
      val consumed = if (stage == 0) io.in.fire else cache.valid && (io.out.fire || flushCache || dropCache)
      val legacyFlush = if (stage == 0) flushIncoming else flushCache
      entry.train.branches.zipWithIndex.foreach { case (branch, lane) =>
        val trace = traces(stage * ResolveEntryBranchNumber + lane)
        // All cache deliveries are retained so a later SC T1 record can be
        // distinguished from a payload delivered before redirect acceptance.
        trace.valid := consumed && branch.valid &&
          ((stage == 1).B || savedMatches(stage) || currentMatches(stage) || reused(stage) || legacyFlush)
        trace.bits.stage := stage.U
        trace.bits.ftqValue := entry.ftqIdx.value
        trace.bits.ftqFlag := entry.ftqIdx.flag.asUInt
        trace.bits.predictionId := entry.train.perfMeta.bpId
        trace.bits.startPc := entry.train.startPc.toUInt
        trace.bits.seqNum := branch.bits.debug_scSeqNum.get
        trace.bits.pc := branch.bits.debug_realCfiPc.getOrElse(0.U)
        trace.bits.pcValid := branch.bits.debug_realCfiPc.isDefined.B
        trace.bits.position := branch.bits.cfiPosition
        trace.bits.conditional := branch.bits.attribute.isConditional.asUInt
        trace.bits.scCandidate := (branch.bits.attribute.isConditional &&
          entry.train.meta.mbtb.entries.flatten.map(_.hit(branch.bits)).reduce(_ || _)).asUInt
        trace.bits.taken := branch.bits.taken.asUInt
        trace.bits.mispredict := branch.bits.mispredict.asUInt
        trace.bits.savedValid := savedMatches(stage).asUInt
        trace.bits.savedPosition := savedPositions(stage)
        trace.bits.savedFlushSelf := savedFlushSelf(stage).asUInt
        trace.bits.currentValid := currentMatches(stage).asUInt
        trace.bits.currentPosition := io.redirect.bits.position
        trace.bits.currentFlushSelf := io.redirect.bits.flushSelf.asUInt
        trace.bits.reused := reused(stage).asUInt
        trace.bits.legacyFlush := legacyFlush.asUInt
        trace.bits.boundaryAllowed := boundaryMasks(stage)(lane).asUInt
        trace.bits.filterEnabled := filterRedirected.B.asUInt
        trace.bits.kept := (masks(stage)(lane) && !legacyFlush).asUInt
      }
    }
  }
}
