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
import xiangshan.frontend.bpu.StageCtrl

class CommonHR(implicit p: Parameters) extends CommonHRModule with Helpers {
  class CommonHRIO extends CommonHRBundle {
    val stageCtrl:      StageCtrl           = Input(new StageCtrl)
    val s1Update:       BlockUpdate         = Input(new BlockUpdate)
    val s2Override:     Bool                = Input(Bool())
    val s2Update:       BlockUpdate         = Input(new BlockUpdate)
    val s3Override:     Bool                = Input(Bool())
    val s3Update:       PredictionUpdate    = Input(new PredictionUpdate)
    val redirect:       CommonHRRedirect    = Input(new CommonHRRedirect)
    val s0_imli:        UInt                = Output(UInt(ImliHistoryLength.W))
    val s0_commonHR:    CommonHREntry       = Output(new CommonHREntry)
    val s3DedupHitMask: Vec[Bool]           = Output(Vec(NumBtbResultEntries, Bool()))
    val s3ResolveMeta:  CommonHRResolveMeta = Output(new CommonHRResolveMeta)
  }
  val io = IO(new CommonHRIO)

  // Snapshot exactly what SC read. An override replaces the younger lookup
  // using the overriding block's pre-history, never the speculative tail.
  private val s0_fire = io.stageCtrl.s0_fire
  private val s1_fire = io.stageCtrl.s1_fire
  private val s2_fire = io.stageCtrl.s2_fire
  private val s0      = Wire(new CommonHRResolveMeta)
  private val s1      = RegEnable(s0, s0_fire)
  private val s2      = RegEnable(s1, s1_fire)
  private val s3      = RegEnable(s2, s2_fire)
  private val initial = WireInit(0.U.asTypeOf(new CommonHRResolveMeta))
  initial.valid := true.B
  private val history = RegInit(initial)

  private def advance(
      ghr:        UInt,
      bw:         UInt,
      imli:       UInt,
      numEarlier: UInt,
      include:    Bool,
      taken:      Bool,
      backward:   Bool,
      imliTaken:  Bool
  ): CommonHRResolveMeta = {
    val next = Wire(new CommonHRResolveMeta)
    next.valid := true.B
    next.ghr   := appendHistory(ghr, numEarlier, include, taken)
    next.bw    := appendHistory(bw, numEarlier, include, taken && backward)
    next.imli  := Mux(imliTaken, Mux(imli.andR, imli, imli + 1.U), 0.U)
    next
  }

  private def predict(
      old:       CommonHRResolveMeta,
      update:    PredictionUpdate,
      positions: Vec[UInt],
      hits:      Vec[Bool]
  ): CommonHRResolveMeta = {
    val pred = update.prediction
    // A fall-through consumes every conditional hit. A taken jump consumes
    // only earlier hits. A taken conditional also appends itself (even on a BTB miss).
    val earlier  = positions.zip(hits).map { case (pos, hit) => hit && (!pred.taken || pos < pred.cfiPosition) }
    val include  = pred.taken && pred.attribute.isConditional
    val backward = isBackwardBranch(getCfiPcFromPosition(update.startPc, pred.cfiPosition), pred.target.unGuard)
    advance(old.ghr, old.bw, old.imli, PopCount(earlier), include, pred.taken, backward, include && backward)
  }

  private val s1_hits      = dedupHitPositions(io.s1Update.condHitMask, io.s1Update.positions)
  private val s2_hits      = dedupHitPositions(io.s2Update.condHitMask, io.s2Update.positions)
  private val s3_hits      = RegEnable(s2_hits, s2_fire)
  private val s3_positions = RegEnable(io.s2Update.positions, s2_fire)
  private val s1_next      = predict(s1, io.s1Update, io.s1Update.positions, s1_hits)
  private val s2_next      = predict(s2, io.s2Update, io.s2Update.positions, s2_hits)
  private val s3_next      = predict(s3, io.s3Update, s3_positions, s3_hits)

  // Rebuild the surviving prefix in R0, including a previously unseen CFI
  // only if it survives. Keep IMLI's existing redirect semantics.
  private val redirect = io.redirect
  private val meta     = redirect.meta
  private val earlier  = meta.position.zip(meta.hitMask).map { case (pos, hit) => hit && pos < redirect.cfiPosition }
  private val include  = redirect.attribute.isConditional && !redirect.flushItself
  private val backward = isBackwardBranch(redirect.cfiPc, redirect.target)
  private val recovered = advance(
    meta.ghr,
    meta.bw,
    meta.imli,
    PopCount(earlier),
    include,
    redirect.taken,
    backward,
    redirect.taken && backward && redirect.attribute.isConditional
  )

  // Match the next-PC priority. A stalled S1 cannot shift history twice.
  s0 := MuxCase(
    history,
    Seq(
      redirect.valid -> recovered,
      io.s3Override  -> s3_next,
      io.s2Override  -> s2_next,
      s1_fire        -> s1_next
    )
  )
  history              := s0
  io.s0_commonHR.valid := s0.valid
  io.s0_commonHR.ghr   := s0.ghr
  io.s0_commonHR.bw    := s0.bw
  io.s0_imli           := s0.imli
  io.s3ResolveMeta     := s3
  io.s3DedupHitMask    := s3_hits

  if (EnableCommitGHistDiff) {
    // Replay only surviving blocks at S3, independently of S1/S2 speculation.
    val expectedGhr = RegInit(0.U(GhrHistoryLength.W))
    val expectedBw  = RegInit(0.U(BWHistoryLength.W))
    val shift       = PopCount(earlier :+ include)
    val taken       = include && redirect.taken
    XSError(
      io.stageCtrl.s3_fire && !redirect.valid && (!s3.valid || s3.ghr =/= expectedGhr || s3.bw =/= expectedBw),
      "SC speculative history mismatch"
    )
    when(redirect.valid) {
      expectedGhr := (meta.ghr << shift) | taken
      expectedBw  := (meta.bw << shift) | (taken && backward)
    }.elsewhen(io.stageCtrl.s3_fire) {
      expectedGhr := s3_next.ghr
      expectedBw  := s3_next.bw
    }
  }
}
