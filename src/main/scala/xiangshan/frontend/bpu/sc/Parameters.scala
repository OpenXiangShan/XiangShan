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

import chisel3.util._
import scala.math.min
import xiangshan.frontend.bpu.HasBpuParameters
import xiangshan.frontend.bpu.ScTableInfo

case class ScParameters(
    PathTableInfos: Seq[ScTableInfo] = Seq(
      new ScTableInfo(128, 8),
      new ScTableInfo(128, 16)
    ),
    GlobalTableInfos: Seq[ScTableInfo] = Seq(
      new ScTableInfo(128, 8),
      new ScTableInfo(128, 16)
    ),
    BackwardTableInfos: Seq[ScTableInfo] = Seq(
      new ScTableInfo(128, 4),
      new ScTableInfo(128, 8)
    ),
    ImliTableInfo:       ScTableInfo = new ScTableInfo(128, 8),
    BiasTableInfo:       ScTableInfo = new ScTableInfo(128, 0),
    NumWays:             Int = 8,
    BiasUseTageBitWidth: Int = 2,    // use tage_taken as index bits
    PathEnable:          Boolean = true,
    GlobalEnable:        Boolean = true,
    BWEnable:            Boolean = true,
    ImliEnable:          Boolean = true,
    BiasEnable:          Boolean = true,
    CtrWidth:            Int = 6,
    ThresholdWidth:      Int = 13,
    ThresholdInit:       Int = 1130, // magic number,greater than min and less than max
    NumBanks:            Int = 2,
    WriteBufferSize:     Int = 4,
    // GEM5-style training gate: abs(sum) < rawThreshold/16, independent of TAGE confidence.
    UniformTrainingThreshold: Boolean = false,
    EnableScTrace:       Boolean = false,
    ReuseDrainedWriteBufferEntry: Boolean = false,
    ForwardDrainedWriteBufferEntry: Boolean = false,
    // Scale only the selection raw threshold; training retains its native gate.
    SelectionThresholdScale: Int = 1,
    // Apply the selection scale only at medium/weak TAGE confidence.
    SelectionScaleOnlyMidWeak: Boolean = false,
    // Isolated experiment: avoid a training read with no eligible update.
    FilterUnneededTrainingReads: Boolean = false
) {}

trait HasScParameters extends HasBpuParameters {
  def scParameters: ScParameters = bpuParameters.scParameters

  def PathEnable:   Boolean = scParameters.PathEnable
  def GlobalEnable: Boolean = scParameters.GlobalEnable
  def BWEnable:     Boolean = scParameters.BWEnable
  def ImliEnable:   Boolean = scParameters.ImliEnable
  def BiasEnable:   Boolean = scParameters.BiasEnable

  def TageTakenCtrWidth: Int = bpuParameters.tageParameters.TakenCtrWidth
  def CtrWidth:          Int = scParameters.CtrWidth
  def NumWays:           Int = scParameters.NumWays
  def NumBanks:          Int = scParameters.NumBanks
  def BankWidth:         Int = log2Ceil(NumBanks)
  def ThresholdWidth:    Int = scParameters.ThresholdWidth

  def PathTableInfos: Seq[ScTableInfo] = scParameters.PathTableInfos
  def NumPathTables:  Int              = PathTableInfos.length

  def GlobalTableInfos: Seq[ScTableInfo] = scParameters.GlobalTableInfos
  def NumGlobalTables:  Int              = GlobalTableInfos.length

  def ImliTableInfo: ScTableInfo = scParameters.ImliTableInfo
  def NumImliTable:  Int         = 1

  def BiasTableInfo:       ScTableInfo = scParameters.BiasTableInfo
  def BiasUseTageBitWidth: Int         = scParameters.BiasUseTageBitWidth
  def BiasTableNumWays:    Int         = NumWays << BiasUseTageBitWidth // add tage_taken bits as wayIdx
  def NumBiasTable:        Int         = 1

  def BackwardTableInfos: Seq[ScTableInfo] = scParameters.BackwardTableInfos
  def NumBWTables:        Int              = BackwardTableInfos.length

  // If tage LowConf, the totalSum should be at least NumTables + 5, Threshold should be (NumTables + 5) << 6(threshold >> 3 + lowConf threshold >> 3)
  // The value of ctr saturation is 63.
  // If all ctrs are saturated, the corresponding Threshold should be (NumTables * 63) << 4(threshold >> 3 + highConf threshold >> 1)
  def NumTables:     Int = NumPathTables + NumGlobalTables + NumBiasTable + NumBWTables + NumImliTable
  def MinThreshold:  Int = (NumTables + 5) << 6
  def MaxThreshold:  Int = min((NumTables * 63) << 4, (1 << ThresholdWidth) - 1)
  def ThresholdInit: Int = scParameters.ThresholdInit
  require(
    ThresholdInit >= MinThreshold && ThresholdInit <= MaxThreshold,
    s"ThresholdInit($ThresholdInit) should be in [$MinThreshold, $MaxThreshold]"
  )

  def ShiftBits:       Int = FetchBlockAlignWidth - BankWidth - instOffsetBits
  def WriteBufferSize: Int = scParameters.WriteBufferSize

  def EnableScTrace: Boolean = scParameters.EnableScTrace
  def ReuseDrainedWriteBufferEntry: Boolean = scParameters.ReuseDrainedWriteBufferEntry
  def ForwardDrainedWriteBufferEntry: Boolean = scParameters.ForwardDrainedWriteBufferEntry
  def UniformTrainingThreshold: Boolean = scParameters.UniformTrainingThreshold
  def SelectionThresholdScale: Int = scParameters.SelectionThresholdScale
  def SelectionScaleOnlyMidWeak: Boolean = scParameters.SelectionScaleOnlyMidWeak
  def FilterUnneededTrainingReads: Boolean = scParameters.FilterUnneededTrainingReads

  require(Set(1, 2).contains(SelectionThresholdScale), "SC selection threshold scale must be 1 or 2")
  require(!SelectionScaleOnlyMidWeak || SelectionThresholdScale == 2,
    "Medium/weak-only selection requires scale 2 and native training")
  require(SelectionThresholdScale == 1 || !UniformTrainingThreshold,
    "The isolated conservative-selection experiment retains native training")
  require(!FilterUnneededTrainingReads || (!UniformTrainingThreshold && SelectionThresholdScale == 1),
    "The isolated training-read filter retains native training and selection")

  require(NumWays > 0 && isPow2(NumWays), s"SC NumWays($NumWays) must be a positive power of two")
}
