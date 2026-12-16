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
    val frontendTrigger:       FrontendTdataDistributeIO = Input(new FrontendTdataDistributeIO)
    val triggered:             Vec[UInt]                 = Output(Vec(IBufferEnqueueWidth, TriggerAction()))
    val s1_fire:               Bool                      = Input(Bool())
    val s1_fetchBlock:         Vec[FetchBlock]           = Input(Vec(FetchPorts, new FetchBlock))
    val s1_instr:              Vec[Instruction]          = Input(Vec(IBufferEnqueueWidth, new Instruction))
    val s1_prevEndHalfRviInfo: Valid[EndHalfRviInfo]     = Input(Valid(new EndHalfRviInfo))
    val s1_shiftNum:           UInt                      = Input(UInt(log2Ceil(IfuAlignWidth).W))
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

  private val s1_firstHighCmpVec =
    VecInit((0 until TriggerNum).map(j => frontendTriggerHighCmp(io.s1_fetchBlock(0), tdataVec(j).tdata2)))
  private val s1_secondHighCmpVec =
    VecInit((0 until TriggerNum).map(j => frontendTriggerHighCmp(io.s1_fetchBlock(1), tdataVec(j).tdata2)))

  private val s1_triggerHitVec = Wire(Vec(IBufferEnqueueWidth, Vec(TriggerNum, Bool())))
  for (j <- 0 until TriggerNum) {
    val hitVec = frontendTriggerCmpConsecutive(
      io.s1_instr,
      tdataVec(j).tdata2,
      s1_firstHighCmpVec(j),
      s1_secondHighCmpVec(j),
      tdataVec(j).matchType,
      triggerEnableVec(j)
    )
    for (i <- 0 until IBufferEnqueueWidth) {
      s1_triggerHitVec(i)(j) := hitVec(i) && !tdataVec(j).select && !debugMode
    }
  }

  private val s1_prevEndHalfHitVec = VecInit((0 until TriggerNum).map { j =>
    val hit = TriggerCmp(
      io.s1_prevEndHalfRviInfo.bits.pc.toUInt,
      tdataVec(j).tdata2,
      tdataVec(j).matchType,
      triggerEnableVec(j)
    )
    hit && !tdataVec(j).select && !debugMode
  })
  for (i <- 0 until IfuAlignWidth) {
    when(io.s1_prevEndHalfRviInfo.valid && io.s1_shiftNum === i.U) {
      s1_triggerHitVec(i) := s1_prevEndHalfHitVec
    }
  }

  private val s2_tdataVec             = RegEnable(tdataVec, io.s1_fire)
  private val s2_triggerHitVec        = RegEnable(s1_triggerHitVec, io.s1_fire)
  private val s2_triggerCanRaiseBpExp = RegEnable(triggerCanRaiseBpExp, io.s1_fire)
  private val s2_triggerTimingVec     = VecInit(s2_tdataVec.map(_.timing))
  private val s2_triggerChainVec      = VecInit(s2_tdataVec.map(_.chain))
  for (i <- 0 until IBufferEnqueueWidth) {
    val triggerCanFireVec = Wire(Vec(TriggerNum, Bool()))
    TriggerCheckCanFire(TriggerNum, triggerCanFireVec, s2_triggerHitVec(i), s2_triggerTimingVec, s2_triggerChainVec)

    val actionVec     = VecInit(s2_tdataVec.map(_.action))
    val triggerAction = Wire(TriggerAction())
    TriggerUtil.triggerActionGen(triggerAction, triggerCanFireVec, actionVec, s2_triggerCanRaiseBpExp)

    // Priority may select last when no trigger fire.
    io.triggered(i) := triggerAction
    XSDebug(
      triggerCanFireVec.asUInt.orR,
      p"Debug Mode: Predecode Inst No. $i has trigger action vec ${triggerCanFireVec.asUInt.orR}\n"
    )
  }
}
