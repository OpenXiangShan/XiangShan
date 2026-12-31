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
      new ScTableInfo(256, 8),
      new ScTableInfo(256, 16)
    ),
    GlobalTableInfos: Seq[ScTableInfo] = Seq(
      new ScTableInfo(256, 8),
      new ScTableInfo(256, 16)
    ),
    BackwardTableInfos: Seq[ScTableInfo] = Seq(
      new ScTableInfo(256, 4),
      new ScTableInfo(256, 8)
    ),
    ImliTableInfo:         ScTableInfo = new ScTableInfo(256, 8),
    BiasTableInfo:         ScTableInfo = new ScTableInfo(256, 0),
    NumWays:               Int = 8,
    BiasUseTageBitWidth:   Int = 2,    // use tage_taken as index bits
    PathEnable:            Boolean = true,
    GlobalEnable:          Boolean = true,
    BWEnable:              Boolean = true,
    ImliEnable:            Boolean = true,
    LocalEnable:           Boolean = true,
    LocalForwardEntries:   Int = 8,
    CshEnable:             Boolean = true,
    BiasEnable:            Boolean = true,
    CtrWidth:              Int = 6,
    OverrideChooserEnable: Boolean = true,
    ThresholdInit:         Int = 1130, // magic number,greater than min and less than max
    NumBanks:              Int = 2,
    WriteBufferSize:       Int = 4,
    EnableScTrace:         Boolean = false
) {
  val CshTableInfos: Seq[ScTableInfo] =
    if (CshEnable) Seq(
      new ScTableInfo(128, 47),
      new ScTableInfo(128, 31),
      new ScTableInfo(128, 18),
      new ScTableInfo(64, 10),
      new ScTableInfo(64, 5)
    )
    else Seq.empty

  val LocalTableInfos: Seq[ScTableInfo] =
    if (LocalEnable) Seq(4, 10, 20, 36).map(length => new ScTableInfo(512, length))
    else Seq.empty

  // CL256 uses the measured threshold range independently of chooser vetoes.
  // Without Local, retain the previous chooser-dependent policy.
  private val baseTables = PathTableInfos.size + GlobalTableInfos.size + BackwardTableInfos.size + 2
  val NumTables          = baseTables + CshTableInfos.size + LocalTableInfos.size
  val MinThreshold       = if (LocalEnable) 832 else if (OverrideChooserEnable) 0 else (baseTables + 5) << 6
  val MaxThreshold       = if (LocalEnable) 26208 else (NumTables * ((1 << CtrWidth) - 1)) << 4
  val ThresholdWidth     = log2Ceil(MaxThreshold + 1)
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
  def NumImliTable:  Int         = 1

  def BiasTableInfo:       ScTableInfo = scParameters.BiasTableInfo
  def BiasUseTageBitWidth: Int         = scParameters.BiasUseTageBitWidth
  def BiasTableNumWays:    Int         = NumWays << BiasUseTageBitWidth // add tage_taken bits as wayIdx
  def NumBiasTable:        Int         = 1

  def BackwardTableInfos: Seq[ScTableInfo] = scParameters.BackwardTableInfos
  def NumBWTables:        Int              = BackwardTableInfos.length

  def LocalEnable:           Boolean          = scParameters.LocalEnable
  def LocalTableInfos:       Seq[ScTableInfo] = scParameters.LocalTableInfos
  def CshEnable:             Boolean          = scParameters.CshEnable
  def OverrideChooserEnable: Boolean          = scParameters.OverrideChooserEnable
  def CshTableInfos:         Seq[ScTableInfo] = scParameters.CshTableInfos
  def NumTables:             Int              = scParameters.NumTables
  def TotalPercsumWidth:     Int              = CtrWidth + 1 + log2Ceil(NumTables)
  def MinThreshold:          Int              = scParameters.MinThreshold
  def MaxThreshold:          Int              = scParameters.MaxThreshold
  def ThresholdInit:         Int              = scParameters.ThresholdInit
  require(
    ThresholdInit >= MinThreshold && ThresholdInit <= MaxThreshold,
    s"ThresholdInit($ThresholdInit) should be in [$MinThreshold, $MaxThreshold]"
  )

  def ShiftBits:       Int = FetchBlockAlignWidth - BankWidth - instOffsetBits
  def WriteBufferSize: Int = scParameters.WriteBufferSize

  def EnableScTrace: Boolean = scParameters.EnableScTrace

  require(NumWays > 0 && isPow2(NumWays), s"SC NumWays($NumWays) must be a positive power of two")
}
