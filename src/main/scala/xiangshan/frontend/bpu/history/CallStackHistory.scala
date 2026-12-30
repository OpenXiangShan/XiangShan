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

package xiangshan.frontend.bpu.history

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xiangshan.frontend.bpu.BpuBundle
import xiangshan.frontend.bpu.BpuModule
import xiangshan.frontend.bpu.BranchAttribute
import xiangshan.frontend.bpu.Prediction
import xiangshan.frontend.bpu.StageCtrl
import xiangshan.frontend.bpu.history.commonhr.CommonHRRedirect
import xiangshan.frontend.bpu.history.commonhr.Helpers

class CshSnapshot extends Bundle {
  val frames = Vec(6, UInt(32.W))
  val top    = UInt(3.W)
  def current: UInt = frames(top)
}

// Unlike the RAS, recursive calls always allocate a new frame, even on wraparound.
class CallStackHistory(implicit p: Parameters) extends BpuModule with Helpers {
  class CshIO extends BpuBundle {
    val stageCtrl        = Input(new StageCtrl)
    val s2Prediction     = Input(new Prediction)
    val s3Prediction     = Input(new Prediction)
    val s2CondHits       = Input(Vec(NumBtbResultEntries, Bool()))
    val s2Positions      = Input(Vec(NumBtbResultEntries, UInt(CfiPositionWidth.W)))
    val s3Override       = Input(Bool())
    val redirect         = Input(new CommonHRRedirect)
    val redirectSnapshot = Input(new CshSnapshot)
    val s0History        = Output(UInt(32.W))
    val s3Snapshot       = Output(new CshSnapshot)
  }
  val io = IO(new CshIO)

  private def advance(
      old:     CshSnapshot,
      earlier: UInt,
      include: Bool,
      taken:   Bool,
      attr:    BranchAttribute
  ): CshSnapshot = {
    val next = WireInit(old)
    val jump = include && taken && (attr.isDirect || attr.isIndirect)
    val pop  = jump && attr.hasPop
    val push = jump && attr.hasPush
    // Append one zero per earlier conditional, then the surviving conditional
    // outcome or a one for a taken unconditional. PopAndPush replaces the top.
    next.frames(old.top) := appendHistory(old.current, earlier, include && attr.isConditional || jump, taken)
    when(push && !pop) {
      next.top := Mux(old.top === 5.U, 0.U, old.top + 1.U)
    }.elsewhen(pop && !push) {
      next.top := Mux(old.top === 0.U, 5.U, old.top - 1.U)
    }
    when(push) {
      next.frames(next.top) := 0.U
    }
    next
  }

  private def predict(old: CshSnapshot, pred: Prediction, positions: Vec[UInt], hits: Vec[Bool]): CshSnapshot = {
    val earlier = positions.zip(hits).map { case (pos, hit) => hit && (!pred.taken || pos < pred.cfiPosition) }
    advance(old, PopCount(earlier), pred.taken, pred.taken, pred.attribute)
  }

  private val ctrl    = io.stageCtrl
  private val history = RegInit(0.U.asTypeOf(new CshSnapshot))
  private val s0      = Wire(new CshSnapshot)
  // When A is in S2, B is in S1 and C looks up the state after A.
  // Capture A's full pre-block stack for recovery, never its lagged lookup.
  private val s3          = RegEnable(history, ctrl.s2_fire)
  private val s2Hits      = dedupHitPositions(io.s2CondHits, io.s2Positions)
  private val s3Hits      = RegEnable(s2Hits, ctrl.s2_fire)
  private val s3Positions = RegEnable(io.s2Positions, ctrl.s2_fire)
  private val s2Next      = predict(history, io.s2Prediction, io.s2Positions, s2Hits)
  private val s3Next      = predict(s3, io.s3Prediction, s3Positions, s3Hits)

  private val r         = io.redirect
  private val earlier   = r.meta.position.zip(r.meta.hitMask).map { case (pos, hit) => hit && pos < r.cfiPosition }
  private val recovered = advance(io.redirectSnapshot, PopCount(earlier), !r.flushItself, r.taken, r.attribute)

  // S2 always applies the block, including overrides. S3 replaces it on
  // correction. Redirect replays only surviving events and wins over both.
  s0 := MuxCase(
    history,
    Seq(
      r.valid       -> recovered,
      io.s3Override -> s3Next,
      ctrl.s2_fire  -> s2Next
    )
  )
  history       := s0
  io.s0History  := s0.current
  io.s3Snapshot := s3

  private val taken = ctrl.s3_fire && !r.valid && io.s3Prediction.taken
  private val attr  = io.s3Prediction.attribute
  XSPerfAccumulate("csh_call", taken && attr.isCall)
  XSPerfAccumulate("csh_return", taken && attr.isReturn)
  XSPerfAccumulate("csh_pop_and_push", taken && attr.isReturnAndCall)
  XSPerfAccumulate("csh_redirect", r.valid)
  XSPerfAccumulate("csh_redirect_pop_and_push", r.valid && !r.flushItself && r.taken && r.attribute.isReturnAndCall)
  XSPerfAccumulate("csh_s3_override", !r.valid && io.s3Override)
}
