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

package xiangshan.frontend.ifu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSDebug
import utils.PrintTriggerInfo
import xiangshan.FrontendTdataDistributeIO
import xiangshan.MatchTriggerIO
import xiangshan.TriggerAction
import xiangshan.backend.fu.NewCSR.TriggerUtil
import xiangshan.backend.fu.util.SdtrigExt

// IFU trigger pre-marks instructions that may be executed.
// Actual triggering is determined by the backend (pre-match stage).
class FrontendTrigger(implicit p: Parameters) extends IfuModule with SdtrigExt with IfuHelper {
  class FrontendTriggerIO(implicit p: Parameters) extends IfuBundle {
    val frontendTrigger: FrontendTdataDistributeIO = Input(new FrontendTdataDistributeIO)
    val req:             Valid[FrontendTriggerReq] = Input(Valid(new FrontendTriggerReq))
    // One cycle after a valid request; held until the next request.
    val triggered: Vec[UInt] = Output(Vec(IBufferEnqueueWidth, TriggerAction()))
  }
  val io: FrontendTriggerIO = IO(new FrontendTriggerIO)

  // Currently, FrontendTrigger supports pc match only.
  private val tdataVec = RegInit(VecInit(Seq.fill(TriggerNum)(0.U.asTypeOf(new MatchTriggerIO))))
  when(io.frontendTrigger.tUpdate.valid) {
    tdataVec(io.frontendTrigger.tUpdate.bits.addr) := io.frontendTrigger.tUpdate.bits.tdata
  }
  private val triggerEnableVec =
    RegInit(VecInit(Seq.fill(TriggerNum)(false.B))) // From CSR, controlled by priv mode, etc.
  triggerEnableVec := io.frontendTrigger.tEnableVec
  XSDebug(triggerEnableVec.asUInt.orR, "Debug Mode: At least one frontend trigger is enabled\n")

  for (i <- 0 until TriggerNum) { PrintTriggerInfo(triggerEnableVec(i), tdataVec(i)) }

  private val debugMode            = io.frontendTrigger.debugMode
  private val triggerCanRaiseBpExp = io.frontendTrigger.triggerCanRaiseBpExp

  private val req = io.req.bits
  private val firstHighCmpVec =
    VecInit((0 until TriggerNum).map(j => frontendTriggerHighCmp(req.fetchBlock(0), tdataVec(j).tdata2)))
  private val secondHighCmpVec =
    VecInit((0 until TriggerNum).map(j => frontendTriggerHighCmp(req.fetchBlock(1), tdataVec(j).tdata2)))

  private val triggerHitVec = Wire(Vec(IBufferEnqueueWidth, Vec(TriggerNum, Bool())))
  for (j <- 0 until TriggerNum) {
    val hitVec = frontendTriggerCmpConsecutive(
      req.instr,
      tdataVec(j).tdata2,
      firstHighCmpVec(j),
      secondHighCmpVec(j),
      tdataVec(j).matchType,
      triggerEnableVec(j)
    )
    for (i <- 0 until IBufferEnqueueWidth) {
      triggerHitVec(i)(j) := hitVec(i) && !tdataVec(j).select && !debugMode
    }
  }

  private val prevEndHalfHitVec = VecInit((0 until TriggerNum).map { j =>
    val hit = TriggerCmp(
      req.prevEndHalfRviInfo.bits.pc.toUInt,
      tdataVec(j).tdata2,
      tdataVec(j).matchType,
      triggerEnableVec(j)
    )
    hit && !tdataVec(j).select && !debugMode
  })
  for (i <- 0 until IfuAlignWidth) {
    when(req.prevEndHalfRviInfo.valid && req.shiftNum === i.U) {
      triggerHitVec(i) := prevEndHalfHitVec
    }
  }

  private val tdataVecNext             = RegEnable(tdataVec, io.req.valid)
  private val triggerHitVecNext        = RegEnable(triggerHitVec, io.req.valid)
  private val triggerCanRaiseBpExpNext = RegEnable(triggerCanRaiseBpExp, io.req.valid)
  private val triggerTimingVecNext     = VecInit(tdataVecNext.map(_.timing))
  private val triggerChainVecNext      = VecInit(tdataVecNext.map(_.chain))
  for (i <- 0 until IBufferEnqueueWidth) {
    val triggerCanFireVec = Wire(Vec(TriggerNum, Bool()))
    TriggerCheckCanFire(TriggerNum, triggerCanFireVec, triggerHitVecNext(i), triggerTimingVecNext, triggerChainVecNext)

    val actionVec     = VecInit(tdataVecNext.map(_.action))
    val triggerAction = Wire(TriggerAction())
    TriggerUtil.triggerActionGen(triggerAction, triggerCanFireVec, actionVec, triggerCanRaiseBpExpNext)

    // Priority may select last when no trigger fire.
    io.triggered(i) := triggerAction
    XSDebug(
      triggerCanFireVec.asUInt.orR,
      p"Debug Mode: Predecode Inst No. $i has trigger action vec ${triggerCanFireVec.asUInt.orR}\n"
    )
  }
}
