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

package xiangshan.frontend.bpu.mbtb

import chisel3.util._
import xiangshan.frontend.bpu.HasBpuParameters

case class MainBtbParameters(
    // Default active number of entries; can be overridden at runtime by Constantin.
    NumEntries: Int = 8192,
    // Runtime design-space-exploration (DSE) bounds for the number of entries.
    // Physical SRAMs are sized to MaxNumEntries; Constantin selects an active sub-configuration.
    MinNumEntries: Int = 512,
    MaxNumEntries: Int = 8192,
    NumWay:        Int = 4,
    // Lowest level banks used to resolve read-write conflicts and reduce SRAM power, each bank is a physical SRAM
    NumInternalBanks: Int = 4,
    // NumAlignBanks is determined by top-level FetchBlockSize and FetchBlockAlignSize, not adjustable in mbtb
    WriteBufferSize: Int = 4,
    Replacer:        String = "Lru", // "Lru" or "Plru"
    // Entry config
    // Default active tag width; can be overridden at runtime by Constantin.
    TagWidth: Int = 16,
    // Runtime design-space-exploration (DSE) bounds for the tag width.
    // Physical SRAMs are sized to MaxTagWidth; Constantin selects an active width.
    MinTagWidth:     Int = 8,
    MaxTagWidth:     Int = 16,
    EnableTargetFix: Boolean = true,
    TargetWidth:     Int = 20, // 2B aligned
    TakenCntWidth:   Int = 2,
    // Mbtb write trace
    EnableMainbtbTrace: Boolean = false,
    // Vbtb
    NumVictimBtbEntries: Int = 32, // 16 entries per align bank
    VictimBtbReplacer:   String = "plru"
) {}

trait HasMainBtbParameters extends HasBpuParameters {
  def mbtbParameters: MainBtbParameters = bpuParameters.mbtbParameters

  def NumEntries:       Int    = mbtbParameters.NumEntries
  def MinNumEntries:    Int    = mbtbParameters.MinNumEntries
  def MaxNumEntries:    Int    = mbtbParameters.MaxNumEntries
  def NumWay:           Int    = mbtbParameters.NumWay
  def NumInternalBanks: Int    = mbtbParameters.NumInternalBanks
  def WriteBufferSize:  Int    = mbtbParameters.WriteBufferSize
  def Replacer:         String = mbtbParameters.Replacer

  def NumAlignBanks: Int = FetchBlockSize / FetchBlockAlignSize

  // Number of entries per set (one row per align bank / internal bank / way).
  private def NumEntriesPerSet: Int = NumWay * NumInternalBanks * NumAlignBanks

  // NumSets is the number of sets in one bank, a bank corresponds to a physical SRAM.
  // Physical SRAMs are always sized for the maximum supported number of entries.
  def NumSets:                Int = MaxNumEntries / NumEntriesPerSet
  def MinNumSets:             Int = MinNumEntries / NumEntriesPerSet
  def MaxNumSets:             Int = NumSets
  def DefaultNumSets:         Int = NumEntries / NumEntriesPerSet
  def MinNumSetsLog2:         Int = log2Ceil(MinNumSets)
  def MaxNumSetsLog2:         Int = log2Ceil(MaxNumSets)
  def DefaultNumSetsLog2:     Int = log2Ceil(DefaultNumSets)
  def ActiveNumSetsLog2Width: Int = log2Ceil(MaxNumSetsLog2 + 1)

  def SetIdxLen:          Int = log2Ceil(NumSets)
  def InternalBankIdxLen: Int = log2Ceil(NumInternalBanks)
  def AlignBankIdxLen:    Int = log2Ceil(NumAlignBanks)

  require(MinNumEntries > 0, s"MinNumEntries($MinNumEntries) must be > 0")
  require(
    MaxNumEntries >= MinNumEntries,
    s"MaxNumEntries($MaxNumEntries) must be >= MinNumEntries($MinNumEntries)"
  )
  require(
    NumEntries >= MinNumEntries && NumEntries <= MaxNumEntries,
    s"default NumEntries($NumEntries) must be within [$MinNumEntries, $MaxNumEntries]"
  )
  require(
    Seq(MinNumEntries, NumEntries, MaxNumEntries).forall(_ % NumEntriesPerSet == 0),
    s"Min/Default/Max NumEntries must be divisible by NumEntriesPerSet($NumEntriesPerSet)"
  )
  require(
    Seq(MinNumSets, DefaultNumSets, MaxNumSets).forall(x => isPow2(x)),
    s"Min/Default/Max NumSets must be powers of two " +
      s"($MinNumSets, $DefaultNumSets, $MaxNumSets)"
  )
  require(MinNumSetsLog2 > 0, s"MinNumSetsLog2($MinNumSetsLog2) must be > 0")

  // Entry config
  // Physical tag width. The active width is selected at runtime by Constantin.
  def TagWidth:        Int = mbtbParameters.MaxTagWidth
  def MinTagWidth:     Int = mbtbParameters.MinTagWidth
  def MaxTagWidth:     Int = mbtbParameters.MaxTagWidth
  def DefaultTagWidth: Int = mbtbParameters.TagWidth

  def ActiveTagWidthWidth: Int      = log2Ceil(MaxTagWidth + 1)
  def SupportedTagWidths:  Seq[Int] = MinTagWidth to MaxTagWidth

  def TargetWidth:     Int     = mbtbParameters.TargetWidth
  def EnableTargetFix: Boolean = mbtbParameters.EnableTargetFix
  def TakenCntWidth:   Int     = mbtbParameters.TakenCntWidth

  require(MinTagWidth >= 1, s"MinTagWidth($MinTagWidth) must be >= 1")
  require(MaxTagWidth >= MinTagWidth, s"MaxTagWidth($MaxTagWidth) must be >= MinTagWidth($MinTagWidth)")
  require(
    DefaultTagWidth >= MinTagWidth && DefaultTagWidth <= MaxTagWidth,
    s"default TagWidth($DefaultTagWidth) must be within [$MinTagWidth, $MaxTagWidth]"
  )
  // The runtime DSE values are capped by the physical RTL sizes above. The physical tag
  // field starts after the maximum set index and must fit inside the virtual address.
  private def TagFieldEnd: Int =
    FetchBlockAlignWidth + AlignBankIdxLen + InternalBankIdxLen + SetIdxLen + MaxTagWidth
  require(
    TagFieldEnd <= VAddrBits,
    s"MBTB MaxTagWidth($MaxTagWidth) with MaxNumSets($MaxNumSets) needs $TagFieldEnd address bits, " +
      s"which exceeds VAddrBits($VAddrBits)"
  )

  // Used in any aligned-addr-indexed predictor, indicates the position relative to the aligned start addr
  def CfiAlignedPositionWidth: Int = CfiPositionWidth - AlignBankIdxLen

  def EnableMainbtbTrace: Boolean = mbtbParameters.EnableMainbtbTrace

  // Victim Btb
  def NumVictimBtbEntries:     Int    = mbtbParameters.NumVictimBtbEntries
  def NumVictimBtbWays:        Int    = NumVictimBtbEntries / NumAlignBanks
  def VictimBtbReplacerPolicy: String = mbtbParameters.VictimBtbReplacer

  require(
    NumVictimBtbEntries % NumAlignBanks == 0,
    "VBTB entries must be evenly distributed across align banks"
  )
  require(NumVictimBtbWays > 0)
}
