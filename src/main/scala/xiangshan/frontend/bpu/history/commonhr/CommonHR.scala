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

package xiangshan.frontend.bpu.history.commonhr

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSError
import xiangshan.frontend.bpu.Prediction
import xiangshan.frontend.bpu.StageCtrl

class CommonHR(implicit p: Parameters) extends CommonHRModule with Helpers {
  class CommonHRIO extends CommonHRBundle {
    val stageCtrl:      StageCtrl           = Input(new StageCtrl)
    val s1Update:       S1Update            = Input(new S1Update)
    val s2Override:     Bool                = Input(Bool())
    val s2Update:       BlockUpdate         = Input(new BlockUpdate)
    val s3Override:     Bool                = Input(Bool())
    val s3Update:       PredictionUpdate    = Input(new PredictionUpdate)
    val redirect:       CommonHRRedirect    = Input(new CommonHRRedirect)
    val s0_imli:        UInt                = Output(UInt(ImliHistoryLength.W))
    val s0_commonHR:    CommonHREntry       = Output(new CommonHREntry)
    val s3DedupHitMask: Vec[Bool]           = Output(Vec(NumBtbResultEntries, Bool()))
    val s3NumNotTakenBefore: UInt = Output(UInt(NumNotTakenBeforeWidth.W))
    val s3ResolveMeta:  CommonHRResolveMeta = Output(new CommonHRResolveMeta)
  }
  val io = IO(new CommonHRIO)

  private val s0_fire = io.stageCtrl.s0_fire
  private val s1_fire = io.stageCtrl.s1_fire
  private val s2_fire = io.stageCtrl.s2_fire
  private val initial = WireInit(0.U.asTypeOf(new CommonHRResolveMeta))
  initial.valid := true.B
  private val history = RegInit(initial)

  // Carry the pre-history of each lookup to both override and FTQ training.
  private val s0 = Wire(new CommonHRResolveMeta)
  private val s1 = RegEnable(s0, s0_fire)
  private val s2 = RegEnable(s1, s1_fire)
  private val s3 = RegEnable(s2, s2_fire)

  private def nextImli(old: UInt, takenBackward: Bool): UInt =
    Mux(takenBackward, Mux(old.andR, old, old + 1.U), 0.U)

  private def predict(old: CommonHRResolveMeta, update: PredictionUpdate, numEarlier: UInt): CommonHRResolveMeta = {
    val pred     = update.prediction
    val include  = pred.taken && pred.attribute.isConditional
    val backward = isBackwardBranch(getCfiPcFromPosition(update.startPc, pred.cfiPosition), pred.target.unGuard)
    val next     = Wire(new CommonHRResolveMeta)
    next.valid := true.B
    next.ghr   := appendHistory(old.ghr, numEarlier, include, true.B)
    next.bw    := appendHistory(old.bw, numEarlier, include, backward)
    next.imli  := nextImli(old.imli, include && backward)
    next
  }

  // Compute the ABTB prefixes in parallel with first-taken selection, including fall-through.
  private val early = io.s1Update
  private val abtbHits = dedupHitPositions(early.abtbCondHitMask, early.abtbPositions)
  private val abtbPrefixes = early.abtbPositions.map { boundary =>
    PopCount(early.abtbPositions.zip(abtbHits).map { case (pos, hit) => hit && pos < boundary })
  }
  private val abtbCount = Mux1H(
    early.abtbFirstTakenOH.toSeq :+ !early.prediction.taken,
    abtbPrefixes :+ PopCount(abtbHits)
  )
  private val s1_count = Mux(early.useAbtb, abtbCount, early.ubtbNumNotTaken)

  // Only an actual override replaces the S1 estimate with the MBTB/VBTB prefix.
  private def countEarlier(pred: Prediction, positions: Vec[UInt], hits: Vec[Bool]): UInt =
    PopCount(positions.zip(hits).map { case (pos, hit) => hit && (!pred.taken || pos < pred.cfiPosition) })

  private val s2_hits      = dedupHitPositions(io.s2Update.condHitMask, io.s2Update.positions)
  private val s3_hits      = RegEnable(s2_hits, s2_fire)
  private val s3_positions = RegEnable(io.s2Update.positions, s2_fire)
  private val s2_count     = countEarlier(io.s2Update.prediction, io.s2Update.positions, s2_hits)
  private val s3_count     = countEarlier(io.s3Update.prediction, s3_positions, s3_hits)
  private val s1_next      = predict(s1, early, s1_count)
  private val s2_next      = predict(s2, io.s2Update, s2_count)
  private val s3_next      = predict(s3, io.s3Update, s3_count)

  // R0 keeps IMLI on its original path. Global/BW lookups are skipped in both R0 and R1.
  private val redirect = io.redirect
  private val r0 = WireInit(0.U.asTypeOf(new CommonHRResolveMeta))
  r0.imli := nextImli(
    redirect.meta.imli,
    redirect.taken && redirect.attribute.isConditional && isBackwardBranch(redirect.cfiPc, redirect.target)
  )
  private val r1_valid = RegNext(redirect.valid, false.B)
  private val r1       = RegEnable(redirect, redirect.valid)
  private val earlier  = r1.meta.position.zip(r1.meta.hitMask).map { case (pos, hit) => hit && pos < r1.cfiPosition }
  private val include  = r1.attribute.isConditional && !r1.flushItself
  private val backward = isBackwardBranch(r1.cfiPc, r1.target)
  private val recovered = WireInit(s1)
  recovered.ghr := appendHistory(r1.meta.ghr, PopCount(earlier), include, r1.taken)
  recovered.bw  := appendHistory(r1.meta.bw, PopCount(earlier), include, r1.taken && backward)

  // Match the next-PC priority. Keep the R1 recovery cone off the SC SRAM address path.
  s0 := MuxCase(
    history,
    Seq(
      redirect.valid -> r0,
      io.s3Override  -> s3_next,
      io.s2Override  -> s2_next,
      s1_fire        -> s1_next
    )
  )
  s0.valid := !redirect.valid && !r1_valid
  history := s0

  // Repair A (the R0 lookup) and advance past A exactly once for B (the R1 lookup).
  // Both snapshots retain valid=false for training. A stall keeps A in S1 until it fires.
  when(r1_valid && !redirect.valid) {
    val afterFirst = predict(recovered, early, s1_count)
    history := Mux(s1_fire, afterFirst, recovered)
    when(s1_fire) {
      s2 := recovered
      s1 := afterFirst
      s1.valid := false.B
    }.otherwise {
      s1 := recovered
    }
  }

  io.s0_commonHR.valid   := s0.valid
  io.s0_commonHR.ghr     := s0.ghr
  io.s0_commonHR.bw      := s0.bw
  io.s0_imli             := s0.imli
  io.s3ResolveMeta       := s3
  io.s3DedupHitMask      := s3_hits
  io.s3NumNotTakenBefore := s3_count

  if (EnableCommitGHistDiff) {
    // Replay surviving blocks with the prefix chosen by the last stage that redirected the PC.
    val s2_prefix = RegEnable(s1_count, s1_fire)
    val s3_prefix = RegEnable(Mux(io.s2Override, s2_count, s2_prefix), s2_fire)
    val count     = Mux(io.s3Override, s3_count, s3_prefix)
    val expectedGhr = RegInit(0.U(GhrHistoryLength.W))
    val expectedBw  = RegInit(0.U(BWHistoryLength.W))
    XSError(
      io.stageCtrl.s3_fire && !redirect.valid && (s3.ghr =/= expectedGhr || s3.bw =/= expectedBw),
      "SC speculative history mismatch"
    )
    when(r1_valid && !redirect.valid) {
      val shift = PopCount(earlier :+ include)
      val taken = include && r1.taken
      expectedGhr := (r1.meta.ghr << shift) | taken
      expectedBw  := (r1.meta.bw << shift) | (taken && backward)
    }.elsewhen(io.stageCtrl.s3_fire && !redirect.valid) {
      val pred = io.s3Update.prediction
      val taken = pred.taken && pred.attribute.isConditional
      val pc = getCfiPcFromPosition(io.s3Update.startPc, pred.cfiPosition)
      val shift = count +& taken
      expectedGhr := (expectedGhr << shift) | taken
      expectedBw  := (expectedBw << shift) | (taken && isBackwardBranch(pc, pred.target.unGuard))
    }
  }
}
