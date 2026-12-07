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
import xiangshan.frontend.bpu.SignedSaturateCounter
import xiangshan.frontend.bpu.SignedSaturateCounterFactory
import xiangshan.frontend.bpu.WriteReqBundle
import xiangshan.frontend.bpu.history.commonhr.CommonHREntry

object Counter extends SignedSaturateCounterFactory {
  def width(implicit p: Parameters): Int =
    p(XSCoreParamsKey).frontendParameters.bpuParameters.scParameters.MaxCtrWidth
}

class ScEntry(implicit p: Parameters) extends ScBundle {
  val ctr: SignedSaturateCounter = Counter()
}

class ScTableConfig(implicit p: Parameters) extends ScBundle {
  val numSetsLog2: UInt = UInt(ActiveNumSetsLog2Width.W)
  // Active path history length. Only the path tables use this field; the other tables keep
  // their compile-time history length and drive this with a constant.
  val historyLength: UInt = UInt(ActiveHistoryLengthWidth.W)
}

class ScConstantinConfig(implicit p: Parameters) extends ScBundle {
  // Per-table active set count. SRAMs are sized to MaxNumSets.
  val pathTableConfigs:   Vec[ScTableConfig] = Vec(NumPathTables, new ScTableConfig)
  val globalTableConfigs: Vec[ScTableConfig] = Vec(NumGlobalTables, new ScTableConfig)
  val bwTableConfigs:     Vec[ScTableConfig] = Vec(NumBWTables, new ScTableConfig)
  val imliTableConfig:    ScTableConfig      = new ScTableConfig
  val biasTableConfig:    ScTableConfig      = new ScTableConfig
  // Global active knobs. Counters are stored at MaxCtrWidth and saturated at ctrWidth.
  val ctrWidth:      UInt = UInt(ActiveCtrWidthWidth.W)
  val thresholdInit: UInt = UInt(ThresholdWidth.W)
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

  // for debug
  val debug_scPathTakenVec:   Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_scGlobalTakenVec: Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_scBWTakenVec:     Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_scImliTakenVec:   Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_scBiasTakenVec:   Option[Vec[Bool]] = Some(Vec(NumBtbResultEntries, Bool()))
  val debug_predPathIdx: Option[MixedVec[UInt]] =
    Some(MixedVec(PathTableInfos.map(_ => UInt(MaxSetIdxWidth.W))))
  val debug_predGlobalIdx: Option[MixedVec[UInt]] =
    Some(MixedVec(GlobalTableInfos.map(_ => UInt(MaxSetIdxWidth.W))))
  val debug_predBWIdx: Option[MixedVec[UInt]] =
    Some(MixedVec(BackwardTableInfos.map(_ => UInt(MaxSetIdxWidth.W))))
  val debug_predImliIdx: Option[UInt] = Some(UInt(MaxSetIdxWidth.W))
  val debug_predBiasIdx: Option[UInt] = Some(UInt(MaxSetIdxWidth.W))
}

class ScConditionalBranchTrace(implicit p: Parameters) extends ScBundle with HasScParameters {
  private def ScEntryWidth = (new ScEntry).getWidth
  val startPc: Pc   = Pc()
  val cfiPc:   UInt = UInt(VAddrBits.W)
  // tage provider info
  val providerValid: Bool = Bool()
  val providerTaken: Bool = Bool()
  val providerCtr:   UInt = UInt(TageTakenCtrWidth.W)
  // sc resp
  val pathResp:   Vec[UInt] = Vec(NumPathTables, UInt(ScEntryWidth.W))
  val globalResp: Vec[UInt] = Vec(NumGlobalTables, UInt(ScEntryWidth.W))
  val biasResp:   UInt      = UInt(ScEntryWidth.W)
  // sc pred
  val sumAboveThres: Bool = Bool()
  val scPred:        Bool = Bool()
  val useSc:         Bool = Bool()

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
