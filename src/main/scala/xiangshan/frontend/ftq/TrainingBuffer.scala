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

/** The production one-entry FTQ training cache, including the legacy pointer
  * flushes. A redirect cutoff is checked at both acceptance and delivery so a
  * batch held under backpressure cannot escape a later same-FTQ redirect.
  */
class FtqTrainingBuffer(filterRedirected: Boolean)(implicit p: Parameters) extends FtqModule {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new FtqTrainingEntry))
    val out = Decoupled(new BpuTrain)
    val redirect = Input(Valid(new TrainingRedirectBoundary))
    val reuse = Input(Valid(new FtqPtr))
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

  if (filterRedirected) {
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
      val reused = io.reuse.valid && io.reuse.bits.value === slot
      val savedMatches = valid(slot) && flags(slot) === entry.ftqIdx.flag && !reused
      val currentMatches = io.redirect.valid && io.redirect.bits.ftqIdx === entry.ftqIdx
      entry.train.branches.zipWithIndex.foreach { case (branch, lane) =>
        val position = branch.bits.cfiPosition
        val savedAllows = position < positions(slot) || position === positions(slot) && !flushSelf(slot)
        val currentAllows = position < io.redirect.bits.position ||
          position === io.redirect.bits.position && !io.redirect.bits.flushSelf
        boundaryMasks(stage)(lane) := !reused &&
          (!savedMatches || savedAllows) && (!currentMatches || currentAllows)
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
}
