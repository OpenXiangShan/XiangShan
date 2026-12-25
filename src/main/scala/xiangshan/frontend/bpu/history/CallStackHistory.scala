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
  val frames = Vec(8, UInt(47.W))
  val top    = UInt(3.W)
  def current: UInt = frames(top)
}

// Unlike the RAS, recursive calls always allocate a new frame, even on wraparound.
class CallStackHistory(implicit p: Parameters) extends BpuModule with Helpers {
  class CshIO extends BpuBundle {
    val stageCtrl        = Input(new StageCtrl)
    val s1Prediction     = Input(new Prediction)
    val s2Prediction     = Input(new Prediction)
    val s3Prediction     = Input(new Prediction)
    val s1CondHits       = Input(Vec(NumBtbResultEntries, Bool()))
    val s1Positions      = Input(Vec(NumBtbResultEntries, UInt(CfiPositionWidth.W)))
    val s2Override       = Input(Bool())
    val s3Override       = Input(Bool())
    val redirect         = Input(new CommonHRRedirect)
    val redirectSnapshot = Input(new CshSnapshot)
    val s0History        = Output(UInt(47.W))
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
    next.top             := old.top - pop.asUInt + push.asUInt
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
  private val s1      = RegEnable(s0, ctrl.s0_fire)
  private val s2      = RegEnable(s1, ctrl.s1_fire)
  private val s3      = RegEnable(s2, ctrl.s2_fire)

  // Use the same filtered MBTB and victim entries for all three predictions.
  // This counts fall-throughs even if no later stage changes the next PC.
  private val s1Hits      = dedupHitPositions(io.s1CondHits, io.s1Positions)
  private val s2Hits      = RegEnable(s1Hits, ctrl.s1_fire)
  private val s3Hits      = RegEnable(s2Hits, ctrl.s2_fire)
  private val s2Positions = RegEnable(io.s1Positions, ctrl.s1_fire)
  private val s3Positions = RegEnable(s2Positions, ctrl.s2_fire)
  private val s1Next      = predict(s1, io.s1Prediction, io.s1Positions, s1Hits)
  private val s2Next      = predict(s2, io.s2Prediction, s2Positions, s2Hits)
  private val s3Next      = predict(s3, io.s3Prediction, s3Positions, s3Hits)

  private val r         = io.redirect
  private val earlier   = r.meta.position.zip(r.meta.hitMask).map { case (pos, hit) => hit && pos < r.cfiPosition }
  private val recovered = advance(io.redirectSnapshot, PopCount(earlier), !r.flushItself, r.taken, r.attribute)

  // An override discards all younger updates. Rebuild from the overriding
  // block's pre-lookup state, including when S3 reverts an S2 override.
  s0 := MuxCase(
    history,
    Seq(
      r.valid       -> recovered,
      io.s3Override -> s3Next,
      io.s2Override -> s2Next,
      ctrl.s1_fire  -> s1Next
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
  XSPerfAccumulate("csh_s2_override", !r.valid && !io.s3Override && io.s2Override)
  XSPerfAccumulate("csh_s3_override", !r.valid && io.s3Override)
}
