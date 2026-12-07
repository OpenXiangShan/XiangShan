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
    ImliTableInfo: ScTableInfo = new ScTableInfo(256, 8),
    BiasTableInfo: ScTableInfo = new ScTableInfo(256, 0),
    NumWays:       Int = 8,
    // Runtime design-space-exploration (DSE) bounds for each table's set count.
    // Physical SRAMs are sized to MaxNumSets; Constantin selects an active sub-configuration.
    MinNumSetsLog2: Int = 4,
    MaxNumSetsLog2: Int = 8,
    // Runtime design-space-exploration (DSE) options for the path tables' history length.
    // Every path table maintains a folded history for each option; Constantin selects the active one.
    // The live-history tables (global/bw/imli) need no candidate list: they fold the raw history
    // on the fly, so any length in [0, physical width] is selectable.
    PathHistoryLengths:  Seq[Int] = Seq(4, 6, 8, 16, 24),
    BiasUseTageBitWidth: Int = 2, // use tage_taken as index bits
    PathEnable:          Boolean = true,
    GlobalEnable:        Boolean = true,
    BWEnable:            Boolean = true,
    ImliEnable:          Boolean = true,
    BiasEnable:          Boolean = true,
    // Runtime design-space-exploration (DSE) bounds for the signed SC counter width.
    // Physical SRAMs are sized to MaxCtrWidth; Constantin selects an active width.
    CtrWidth:        Int = 6,    // default active counter width
    MinCtrWidth:     Int = 2,
    MaxCtrWidth:     Int = 8,
    ThresholdWidth:  Int = 20,   // must fit: MaxCtrWidth + ceil(log2(NumTables)) + high-confidence weight
    ThresholdInit:   Int = 1130, // default active threshold init; can be tuned by DSE
    NumBanks:        Int = 2,
    WriteBufferSize: Int = 4,
    EnableScTrace:   Boolean = false
) {
  private def numSetsLog2(info: ScTableInfo): Int = log2Ceil(info.NumSets)
  private val allTableInfos: Seq[ScTableInfo] =
    PathTableInfos ++ GlobalTableInfos ++ BackwardTableInfos ++ Seq(ImliTableInfo, BiasTableInfo)
  require(MinNumSetsLog2 > 0, s"MinNumSetsLog2($MinNumSetsLog2) must be > 0")
  require(
    MaxNumSetsLog2 >= MinNumSetsLog2,
    s"MaxNumSetsLog2($MaxNumSetsLog2) must be >= MinNumSetsLog2($MinNumSetsLog2)"
  )
  require(
    allTableInfos.forall(info => numSetsLog2(info) >= MinNumSetsLog2 && numSetsLog2(info) <= MaxNumSetsLog2),
    s"SC table NumSetsLog2 must be within [$MinNumSetsLog2, $MaxNumSetsLog2]"
  )
  require(PathHistoryLengths.nonEmpty, "SC PathHistoryLengths must not be empty")
  require(PathHistoryLengths.forall(_ > 0), s"SC PathHistoryLengths($PathHistoryLengths) must all be > 0")
  require(
    PathHistoryLengths.distinct.length == PathHistoryLengths.length,
    s"SC PathHistoryLengths($PathHistoryLengths) must not contain duplicates"
  )
  require(
    PathTableInfos.forall(info => PathHistoryLengths.contains(info.HistoryLength)),
    s"SC path table default HistoryLength must be one of PathHistoryLengths($PathHistoryLengths)"
  )

  require(MinCtrWidth >= 2, s"MinCtrWidth($MinCtrWidth) must be >= 2 for a signed saturating counter")
  require(
    MaxCtrWidth >= MinCtrWidth,
    s"MaxCtrWidth($MaxCtrWidth) must be >= MinCtrWidth($MinCtrWidth)"
  )
  require(
    CtrWidth >= MinCtrWidth && CtrWidth <= MaxCtrWidth,
    s"default CtrWidth($CtrWidth) must be within [$MinCtrWidth, $MaxCtrWidth]"
  )
}

trait HasScParameters extends HasBpuParameters {
  def scParameters: ScParameters = bpuParameters.scParameters

  def PathEnable:   Boolean = scParameters.PathEnable
  def GlobalEnable: Boolean = scParameters.GlobalEnable
  def BWEnable:     Boolean = scParameters.BWEnable
  def ImliEnable:   Boolean = scParameters.ImliEnable
  def BiasEnable:   Boolean = scParameters.BiasEnable

  def TageTakenCtrWidth: Int = bpuParameters.tageParameters.TakenCtrWidth
  // Physical counter width. The active width is selected at runtime by Constantin.
  def PhysicalCtrWidth:    Int = scParameters.MaxCtrWidth
  def MinCtrWidth:         Int = scParameters.MinCtrWidth
  def MaxCtrWidth:         Int = scParameters.MaxCtrWidth
  def ActiveCtrWidthWidth: Int = log2Ceil(MaxCtrWidth + 1)
  def NumWays:             Int = scParameters.NumWays
  def NumBanks:            Int = scParameters.NumBanks
  def BankWidth:           Int = log2Ceil(NumBanks)
  def ThresholdWidth:      Int = scParameters.ThresholdWidth

  def MinNumSetsLog2:         Int      = scParameters.MinNumSetsLog2
  def MaxNumSetsLog2:         Int      = scParameters.MaxNumSetsLog2
  def MinNumSets:             Int      = 1 << MinNumSetsLog2
  def MaxNumSets:             Int      = 1 << MaxNumSetsLog2
  def MaxSetIdxWidth:         Int      = MaxNumSetsLog2
  def ActiveNumSetsLog2Width: Int      = log2Ceil(MaxNumSetsLog2 + 1)
  def SupportedNumSetsLog2:   Seq[Int] = MinNumSetsLog2 to MaxNumSetsLog2

  // Path tables need a discrete candidate list because the PHR pre-computes folded histories.
  // The live-history tables instead select any length up to their physical history width.
  def PathSupportedHistoryLengths: Seq[Int] = scParameters.PathHistoryLengths
  def MinPathHistoryLength:        Int      = PathSupportedHistoryLengths.min
  def MaxPathHistoryLength:        Int      = PathSupportedHistoryLengths.max
  // The ScTableConfig field must be wide enough for every family.
  def MaxSupportedHistoryLength: Int =
    Seq(MaxPathHistoryLength, GhrHistoryLength, BWHistoryLength, ImliHistoryLength).max
  def ActiveHistoryLengthWidth: Int = log2Ceil(MaxSupportedHistoryLength + 1)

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

  // A ctr's percsum is Cat(ctr, 1), so a width-W signed ctr saturates at (1 << W) - 1.
  // The threshold is largest at the highest TAGE confidence, where the percsum is compared against threshold >> 1.
  def NumTables:                    Int = NumPathTables + NumGlobalTables + NumBiasTable + NumBWTables + NumImliTable
  def MaxCtrPercsum:                Int = (1 << MaxCtrWidth) - 1
  def HighConfidenceThresholdShift: Int = 4
  def LowConfidenceThresholdShift:  Int = 6
  def MinThreshold:                 Int = (NumTables + 5) << LowConfidenceThresholdShift
  // Worst case over all supported counter widths, used only for compile-time sizing.
  def MaxThresholdAtMaxCtrWidth: Int = (NumTables * MaxCtrPercsum) << HighConfidenceThresholdShift
  def ThresholdInit:             Int = scParameters.ThresholdInit
  require(
    MaxThresholdAtMaxCtrWidth <= (1 << ThresholdWidth) - 1,
    s"ThresholdWidth($ThresholdWidth) is too small to hold the maximum threshold $MaxThresholdAtMaxCtrWidth; " +
      s"it must account for MaxCtrWidth($MaxCtrWidth), NumTables($NumTables) and the confidence weights"
  )
  require(
    ThresholdInit >= MinThreshold && ThresholdInit <= MaxThresholdAtMaxCtrWidth,
    s"ThresholdInit($ThresholdInit) should be in [$MinThreshold, $MaxThresholdAtMaxCtrWidth]"
  )

  def ShiftBits:       Int = FetchBlockAlignWidth - BankWidth - instOffsetBits
  def WriteBufferSize: Int = scParameters.WriteBufferSize

  def EnableScTrace: Boolean = scParameters.EnableScTrace

  require(NumWays > 0 && isPow2(NumWays), s"SC NumWays($NumWays) must be a positive power of two")
}
