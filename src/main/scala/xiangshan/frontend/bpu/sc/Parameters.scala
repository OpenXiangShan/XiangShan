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
    ImliTableInfo:         ScTableInfo = new ScTableInfo(128, 8),
    BiasTableInfo:         ScTableInfo = new ScTableInfo(128, 0),
    NumWays:               Int = 8,
    BiasUseTageBitWidth:   Int = 2, // use tage_taken as index bits
    PathEnable:            Boolean = true,
    GlobalEnable:          Boolean = true,
    BWEnable:              Boolean = true,
    ImliEnable:            Boolean = true,
    BiasEnable:            Boolean = true,
    CtrWidth:              Int = 6,
    ThresholdInit:         Int = 1130,
    NumBanks:              Int = 2,
    WriteBufferSize:       Int = 4,
    EnableScTrace:         Boolean = false,
    OverrideChooserEnable: Boolean = true
) {
  // Include one bias and one IMLI table. Each signed counter contributes 2 * ctr + 1.
  val NumTables:      Int = PathTableInfos.size + GlobalTableInfos.size + BackwardTableInfos.size + 2
  val MaxThreshold:   Int = (NumTables * ((1 << CtrWidth) - 1)) << 4 // threshold >> 3, high confidence >> 1
  val ThresholdWidth: Int = log2Ceil(MaxThreshold + 1)
}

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

  def BiasTableInfo:       ScTableInfo = scParameters.BiasTableInfo
  def BiasUseTageBitWidth: Int         = scParameters.BiasUseTageBitWidth
  def BiasTableNumWays:    Int         = NumWays << BiasUseTageBitWidth // add tage_taken bits as wayIdx

  def BackwardTableInfos: Seq[ScTableInfo] = scParameters.BackwardTableInfos
  def NumBWTables:        Int              = BackwardTableInfos.length

  def OverrideChooserEnable: Boolean = scParameters.OverrideChooserEnable
  def ChooserIdxWidth:       Int     = 3 + log2Ceil(NumWays)
  def NumTables:             Int     = scParameters.NumTables
  // With the chooser disabled, retain the original low-confidence floor.
  def MinThreshold:  Int = if (OverrideChooserEnable) 0 else (NumTables + 5) << 6
  def MaxThreshold:  Int = scParameters.MaxThreshold
  def ThresholdInit: Int = scParameters.ThresholdInit
  require(
    ThresholdInit >= MinThreshold && ThresholdInit <= MaxThreshold,
    s"ThresholdInit($ThresholdInit) should be in [$MinThreshold, $MaxThreshold]"
  )

  def ShiftBits:       Int = FetchBlockAlignWidth - BankWidth - instOffsetBits
  def WriteBufferSize: Int = scParameters.WriteBufferSize

  def EnableScTrace: Boolean = scParameters.EnableScTrace

  require(NumWays > 0 && isPow2(NumWays), s"SC NumWays($NumWays) must be a positive power of two")
}
