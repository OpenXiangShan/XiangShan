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

package xiangshan.frontend.bpu.sc

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.XSCoreParamsKey
import xiangshan.frontend.Pc
import xiangshan.frontend.bpu.SaturateCounter
import xiangshan.frontend.bpu.SaturateCounterFactory
import xiangshan.frontend.bpu.SaturateCounterInit
import xiangshan.frontend.bpu.SignedSaturateCounter
import xiangshan.frontend.bpu.SignedSaturateCounterFactory
import xiangshan.frontend.bpu.WriteReqBundle
import xiangshan.frontend.bpu.history.commonhr.CommonHREntry

object Counter extends SignedSaturateCounterFactory {
  def width(implicit p: Parameters): Int =
    p(XSCoreParamsKey).frontendParameters.bpuParameters.scParameters.CtrWidth
}

object ThresholdCounter extends SaturateCounterFactory {
  def width(implicit p: Parameters): Int =
    p(XSCoreParamsKey).frontendParameters.bpuParameters.scParameters.ThresholdWidth

  def Init(implicit p: Parameters): SaturateCounter =
    SaturateCounterInit(width, p(XSCoreParamsKey).frontendParameters.bpuParameters.scParameters.ThresholdInit)
}

class ScEntry(implicit p: Parameters) extends ScBundle {
  val ctr: SignedSaturateCounter = Counter()
}

/** Prediction-time state carried to the SC training trace. */
class ScPredictionState(implicit p: Parameters) extends ScBundle with HasScParameters {
  val startPc: UInt = UInt(VAddrBits.W)
  val commonHRValid: Bool = Bool()
  val imliHistory: UInt = UInt(ImliHistoryLength.W)
  val branchHit:    Bool = Bool()
  val providerValid: Bool = Bool()
  val providerTaken: Bool = Bool()
  // Normalize XiangShan's unsigned 3-bit TAGE counter to the signed [-4, 3] encoding.
  val providerCtr: UInt = UInt((TageTakenCtrWidth + 1).W)
  val tageTaken: Bool = Bool()
  val confidenceHigh: Bool = Bool()
  val confidenceMid:  Bool = Bool()
  val confidenceLow:  Bool = Bool()

  // ChiselDB schema extraction requires UInt leaves. Store sign-extended two's
  // complement values and decode them as signed 32-bit integers during analysis.
  val pathPercsum:   UInt = UInt(32.W)
  val globalPercsum: UInt = UInt(32.W)
  val bwPercsum:     UInt = UInt(32.W)
  val imliPercsum:   UInt = UInt(32.W)
  val biasPercsum:   UInt = UInt(32.W)
  val totalSum:      UInt = UInt(32.W)
  val pathCtr:   Vec[UInt] = Vec(NumPathTables, UInt(CtrWidth.W))
  val globalCtr: Vec[UInt] = Vec(NumGlobalTables, UInt(CtrWidth.W))
  val bwCtr:     Vec[UInt] = Vec(NumBWTables, UInt(CtrWidth.W))
  val imliCtr:   UInt = UInt(CtrWidth.W)
  val biasCtr:   UInt = UInt(CtrWidth.W)

  val rawThreshold:   UInt = UInt(ThresholdWidth.W)
  val totalThreshold: UInt = UInt(ThresholdWidth.W)
  val gateValid:      Bool = Bool()
  val effectiveGate:  UInt = UInt(ThresholdWidth.W)
  val margin:         UInt = UInt(33.W)

  val bankMask:   UInt = UInt(NumBanks.W)
  val wayIdx:     UInt = UInt(log2Ceil(NumWays).W)
  val biasWayIdx: UInt = UInt(log2Ceil(BiasTableNumWays).W)
  val pathIdx: MixedVec[UInt] = MixedVec(PathTableInfos.map(info => UInt(log2Ceil(info.NumSets).W)))
  val globalIdx: MixedVec[UInt] = MixedVec(GlobalTableInfos.map(info => UInt(log2Ceil(info.NumSets).W)))
  val bwIdx: MixedVec[UInt] = MixedVec(BackwardTableInfos.map(info => UInt(log2Ceil(info.NumSets).W)))
  val imliIdx: UInt = UInt(log2Ceil(ImliTableInfo.NumSets).W)
  val biasIdx: UInt = UInt(log2Ceil(BiasTableInfo.NumSets).W)
}

class ScTableSramWriteReq(val numSets: Int, val numWays: Int)(implicit p: Parameters) extends WriteReqBundle
    with HasScParameters {
  val setIdx:           UInt              = UInt(log2Ceil(numSets).W)
  override val wayMask: Option[Vec[Bool]] = Some(Vec(numWays, Bool()))
  override val wayData: Option[Vec[UInt]] = Some(Vec(numWays, UInt((new ScEntry).getWidth.W)))

}

class ScTableReq(val numSets: Int, val numWays: Int)(implicit p: Parameters) extends ScBundle {
  val setIdx:   UInt = UInt(log2Ceil(numSets).W)
  val bankMask: UInt = UInt(NumBanks.W)
}

/** Physical table events, separate from prediction and training-computation snapshots. */
class ScTableWriteTrace(numSets: Int, numWays: Int)(implicit p: Parameters) extends ScBundle with HasScParameters {
  val bank: UInt = UInt(log2Ceil(NumBanks).W)
  val full: Bool = Bool()
  val fullMiss: Bool = Bool()
  val readBlockedDrain: Bool = Bool()
  val update: Valid[ScTableSramWriteReq] = Valid(new ScTableSramWriteReq(numSets, numWays))
  val drain: Valid[ScTableSramWriteReq] = Valid(new ScTableSramWriteReq(numSets, numWays))
  val discarded: Valid[ScTableSramWriteReq] = Valid(new ScTableSramWriteReq(numSets, numWays))
}

class ScTableTrain(val numSets: Int, val numWays: Int)(implicit p: Parameters) extends ScBundle {
  val valid:    Bool         = Bool()
  val setIdx:   UInt         = UInt(log2Ceil(numSets).W)
  val bankMask: UInt         = UInt(NumBanks.W)
  val wayMask:  Vec[Bool]    = Vec(numWays, Bool())
  val entryVec: Vec[ScEntry] = Vec(numWays, new ScEntry())
}

class ScMeta(implicit p: Parameters) extends ScBundle with HasScParameters {
  val scPred: Vec[Bool] = Vec(NumBtbResultEntries, Bool())
  // Unlike TAGE meta's hasProvider, this includes prediction-time MBTB validity and TAGE enable.
  val tagePredValid: Vec[Bool] = Vec(NumBtbResultEntries, Bool())
  val useScPred:     Vec[Bool] = Vec(NumBtbResultEntries, Bool())
  val sumAboveThres: Vec[Bool] = Vec(NumBtbResultEntries, Bool())
  // Retain the original front-end read filter when only selection is scaled.
  // Normal configurations keep the original metadata shape.
  val trainingUseScPred: Option[Vec[Bool]] =
    Option.when(SelectionThresholdScale != 1)(Vec(NumBtbResultEntries, Bool()))

  // for debug
  val debug_scPathTakenVec:   Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_scGlobalTakenVec: Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_scBWTakenVec:     Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_scImliTakenVec:   Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_scBiasTakenVec:   Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_predPathIdx: Option[MixedVec[UInt]] =
    Some(MixedVec(PathTableInfos.map(info => UInt(log2Ceil(info.NumSets).W))))
  val debug_predGlobalIdx: Option[MixedVec[UInt]] =
    Some(MixedVec(GlobalTableInfos.map(info => UInt(log2Ceil(info.NumSets).W))))
  val debug_predBWIdx: Option[MixedVec[UInt]] =
    Some(MixedVec(BackwardTableInfos.map(info => UInt(log2Ceil(info.NumSets).W))))
  val debug_predImliIdx: Option[UInt] = Some(UInt(log2Ceil(ImliTableInfo.NumSets).W))
  val debug_predBiasIdx: Option[UInt] = Some(UInt(log2Ceil(BiasTableInfo.NumSets).W))
  // Keep the larger numeric snapshot out of normal builds; debug configurations carry it
  // with the prediction so training can emit the exact state that produced the decision.
  val debug_predictionState: Option[Vec[ScPredictionState]] =
    if (EnableScTrace) Some(Vec(NumBtbResultEntries, new ScPredictionState)) else None
}

class ScConditionalBranchTrace(implicit p: Parameters) extends ScBundle with HasScParameters {
  private def ScEntryWidth = (new ScEntry).getWidth
  val startPc: Pc   = Pc()
  val cfiPc:   UInt = UInt(VAddrBits.W)
  val predictionId: UInt = UInt(XLEN.W)
  val predictionSlot: UInt = UInt(log2Ceil(NumBtbResultEntries).W)
  val seqNum: UInt = UInt(64.W)
  // tage provider info
  val providerValid: Bool = Bool()
  val providerTaken: Bool = Bool()
  val providerCtr:   UInt = UInt(TageTakenCtrWidth.W)
  // sc resp
  val trainReadValid: Bool = Bool()
  val trainCommonHRValid: Bool = Bool()
  val trainPathIdx: MixedVec[UInt] = MixedVec(PathTableInfos.map(info => UInt(log2Ceil(info.NumSets).W)))
  val trainGlobalIdx: MixedVec[UInt] = MixedVec(GlobalTableInfos.map(info => UInt(log2Ceil(info.NumSets).W)))
  val trainBWIdx: MixedVec[UInt] = MixedVec(BackwardTableInfos.map(info => UInt(log2Ceil(info.NumSets).W)))
  val trainImliIdx: UInt = UInt(log2Ceil(ImliTableInfo.NumSets).W)
  val trainBiasIdx: UInt = UInt(log2Ceil(BiasTableInfo.NumSets).W)
  val pathResp:   Vec[UInt] = Vec(NumPathTables, UInt(ScEntryWidth.W))
  val globalResp: Vec[UInt] = Vec(NumGlobalTables, UInt(ScEntryWidth.W))
  val bwResp:     Vec[UInt] = Vec(NumBWTables, UInt(ScEntryWidth.W))
  val imliResp:   UInt      = UInt(ScEntryWidth.W)
  val biasResp:   UInt      = UInt(ScEntryWidth.W)
  val pathAfter:   Vec[UInt] = Vec(NumPathTables, UInt(ScEntryWidth.W))
  val globalAfter: Vec[UInt] = Vec(NumGlobalTables, UInt(ScEntryWidth.W))
  val bwAfter:     Vec[UInt] = Vec(NumBWTables, UInt(ScEntryWidth.W))
  val imliAfter:   UInt      = UInt(ScEntryWidth.W)
  val biasAfter:   UInt      = UInt(ScEntryWidth.W)
  val thresholdBefore: UInt = UInt(ThresholdWidth.W)
  val thresholdAfter:  UInt = UInt(ThresholdWidth.W)
  // sc pred
  val sumAboveThres: Bool = Bool()
  val scPred:        Bool = Bool()
  val useSc:         Bool = Bool()

  // Trace every matched conditional branch, including candidates filtered before a write.
  val candidate:  Bool = Bool()
  val eligible:   Bool = Bool()
  val writeValid: Bool = Bool()
  val updateEligible: Bool = Bool()
  val updateApplied:  Bool = Bool()
  val predictionState: Option[ScPredictionState] =
    if (EnableScTrace) Some(new ScPredictionState) else None

  // actual
  val actualTaken: Bool = Bool()
  val mispredict:  Bool = Bool()

  val scCorrectTageWrong:   Bool = Bool()
  val scWrongTageCorrect:   Bool = Bool()
  val scCorrectTageCorrect: Bool = Bool()
  val scWrongTageWrong:     Bool = Bool()
  val scWrong:              Bool = Bool()
  val scCorrect:            Bool = Bool()
}
