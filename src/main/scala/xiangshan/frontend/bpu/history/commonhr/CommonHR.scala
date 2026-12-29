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
    val s1Update:       PredictionUpdate    = Input(new PredictionUpdate)
    val s2Override:     Bool                = Input(Bool())
    val s2Update:       BlockUpdate         = Input(new BlockUpdate)
    val s2FirstTakenOH: Vec[Bool]           = Input(Vec(NumBtbResultEntries, Bool()))
    val s3Override:     Bool                = Input(Bool())
    val s3Update:       PredictionUpdate    = Input(new PredictionUpdate)
    val s3FirstTakenOH: Vec[Bool]           = Input(Vec(NumBtbResultEntries, Bool()))
    val redirect:       CommonHRRedirect    = Input(new CommonHRRedirect)
    val s0_imli:        UInt                = Output(UInt(ImliHistoryLength.W))
    val s0_commonHR:    CommonHREntry       = Output(new CommonHREntry)
    val s3DedupHitMask: Vec[Bool]           = Output(Vec(NumBtbResultEntries, Bool()))
    val s3RedirectHR:   CommonHREntry       = Output(new CommonHREntry)
    val s3ResolveMeta:  CommonHRResolveMeta = Output(new CommonHRResolveMeta)
  }
  val io = IO(new CommonHRIO)

  private val s0_fire  = io.stageCtrl.s0_fire
  private val s1_fire  = io.stageCtrl.s1_fire
  private val s2_fire  = io.stageCtrl.s2_fire
  private val redirect = io.redirect
  private val r1_valid = RegNext(redirect.valid, false.B)
  private val r1       = RegEnable(redirect, redirect.valid)

  // SC trains with the history actually used at S0. An older block may advance
  // GHR/BW between this lookup and this block's own S2 update.
  private val s0 = Wire(new CommonHRResolveMeta)
  private val s1 = RegEnable(s0, s0_fire)
  private val s2 = RegEnable(s1, s1_fire)
  private val s3 = RegEnable(s2, s2_fire)
  io.s3ResolveMeta := s3

  private def nextImli(old: UInt, takenBackward: Bool): UInt =
    Mux(takenBackward, Mux(old.andR, old, old + 1.U), 0.U)

  private def predictImli(old: UInt, update: PredictionUpdate): UInt = {
    val pred     = update.prediction
    val backward = isBackwardBranch(getCfiPcFromPosition(update.startPc, pred.cfiPosition), pred.target.unGuard)
    nextImli(old, pred.taken && pred.attribute.isConditional && backward)
  }

  // IMLI advances at S1 and can recover immediately on a redirect.
  private val imli = RegInit(0.U(ImliHistoryLength.W))
  private val redirectImli = nextImli(
    redirect.meta.imli,
    redirect.taken && redirect.attribute.isConditional && isBackwardBranch(redirect.cfiPc, redirect.target)
  )
  s0.imli := MuxCase(
    imli,
    Seq(
      redirect.valid -> redirectImli,
      io.s3Override  -> predictImli(s3.imli, io.s3Update),
      io.s2Override  -> predictImli(s2.imli, io.s2Update),
      s1_fire        -> predictImli(s1.imli, io.s1Update)
    )
  )
  imli       := s0.imli
  io.s0_imli := s0.imli

  // Build each possible post-block history from the same pre-S2 checkpoint.
  // Only the one-hot selection depends on FastTAGE or the final S3 direction.
  private val initial = WireInit(0.U.asTypeOf(new CommonHREntry))
  initial.valid := true.B
  private val history = RegInit(initial)
  private val block   = io.s2Update
  private val hits    = dedupHitPositions(block.condHitMask, block.positions)

  private def advance(numEarlier: UInt, takenCond: Bool, backward: Bool): CommonHREntry = {
    val next = Wire(new CommonHREntry)
    next.valid := true.B
    next.ghr   := appendHistory(history.ghr, numEarlier, takenCond, true.B)
    next.bw    := appendHistory(history.bw, numEarlier, takenCond, backward)
    next
  }

  private val takenCandidates = block.positions.zipWithIndex.map { case (pos, i) =>
    val earlier = PopCount(block.positions.zip(hits).map { case (other, hit) => hit && other < pos })
    val cfiPc   = getCfiPcFromPosition(block.startPc, pos)
    advance(earlier, block.condHitMask(i), isBackwardBranch(cfiPc, block.targets(i)))
  }
  private val fallThrough  = advance(PopCount(hits), false.B, false.B)
  private val s2Candidates = VecInit(takenCandidates :+ fallThrough)
  private val s3Candidates = RegEnable(s2Candidates, s2_fire)
  private val s2Next       = Mux1H(io.s2FirstTakenOH.toSeq :+ !block.prediction.taken, s2Candidates)
  private val s3Next       = Mux1H(io.s3FirstTakenOH.toSeq :+ !io.s3Update.prediction.taken, s3Candidates)

  // Redirect replays the surviving prefix from the pre-S2 checkpoint.
  private val s3PreHistory = RegEnable(history, s2_fire)
  private val s3Hits       = RegEnable(hits, s2_fire)
  io.s3RedirectHR   := s3PreHistory
  io.s3DedupHitMask := s3Hits

  private val earlier  = r1.meta.position.zip(r1.meta.hitMask).map { case (pos, hit) => hit && pos < r1.cfiPosition }
  private val include  = r1.attribute.isConditional && !r1.flushItself
  private val backward = isBackwardBranch(r1.cfiPc, r1.target)
  private val recovered = Wire(new CommonHREntry)
  recovered.valid := true.B
  recovered.ghr   := appendHistory(r1.meta.ghr, PopCount(earlier), include, r1.taken)
  recovered.bw    := appendHistory(r1.meta.bw, PopCount(earlier), include, r1.taken && backward)

  // A surviving S2 advances even during an S0 stall. An S3 override replaces
  // its own speculative update and discards the younger S2 block.
  private val lookup = Mux(io.s3Override, s3Next, Mux(s2_fire, s2Next, history))
  when(!redirect.valid) {
    history := Mux(r1_valid, recovered, lookup)
  }

  // R0/R1 skip Global/BW. The first redirected block reaches S2 at R2 at the earliest.
  s0.valid             := !redirect.valid && !r1_valid
  s0.ghr               := lookup.ghr
  s0.bw                := lookup.bw
  io.s0_commonHR.valid := s0.valid
  io.s0_commonHR.ghr   := s0.ghr
  io.s0_commonHR.bw    := s0.bw

  if (EnableCommitGHistDiff) {
    // Replay final predictions independently of the candidate selection.
    val s3Positions = RegEnable(block.positions, s2_fire)
    val expectedGhr = RegInit(0.U(GhrHistoryLength.W))
    val expectedBw  = RegInit(0.U(BWHistoryLength.W))
    XSError(
      io.stageCtrl.s3_fire && !redirect.valid &&
        (s3PreHistory.ghr =/= expectedGhr || s3PreHistory.bw =/= expectedBw),
      "SC speculative history mismatch"
    )
    when(r1_valid && !redirect.valid) {
      val shift = PopCount(earlier :+ include)
      val taken = include && r1.taken
      expectedGhr := (r1.meta.ghr << shift) | taken
      expectedBw  := (r1.meta.bw << shift) | (taken && backward)
    }.elsewhen(io.stageCtrl.s3_fire && !redirect.valid) {
      val pred   = io.s3Update.prediction
      val taken  = pred.taken && pred.attribute.isConditional
      val pc     = getCfiPcFromPosition(io.s3Update.startPc, pred.cfiPosition)
      val prefix = s3Positions.zip(s3Hits).map { case (pos, hit) => hit && (!pred.taken || pos < pred.cfiPosition) }
      val shift  = PopCount(prefix :+ taken)
      expectedGhr := (expectedGhr << shift) | taken
      expectedBw  := (expectedBw << shift) | (taken && isBackwardBranch(pc, pred.target.unGuard))
    }
  }
}
