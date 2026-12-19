// Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.frontend.bpu.ptage

import chisel3.util._
import xiangshan.frontend.bpu.FoldedHistoryInfo
import xiangshan.frontend.bpu.HasBpuParameters

// default pTAGE parameters, do not change here, use top-level xiangshan/Parameters.scala
case class PtageParameters(
    NumBanks: Int = 4,
    NumSets:  Int = 256,
    TagWidth: Int = 8,
    // low bits of a block's next pc kept in the entry. Read straight out and concatenated with the current pc's upper
    // bits, so the fast loop never pays for an adder; a target reaching beyond this range cannot be a pTAGE entry.
    NextPcLowWidth:  Int = 11,
    CounterWidth:    Int = 2,
    WriteBufferSize: Int = 4,
    // How many refused allocations it takes to clear every useful mark. A mark protects an entry from being taken,
    // and nothing else ever takes it away, so without this the tables fill with protected entries and allocation has
    // nowhere left to go. Counting up on a refusal and down on a success measures sustained pressure rather than a
    // run of bad luck.
    UsefulResetThreshold: Int = 256,
    // How many times in a row a pair must come out right before its second block is put out. The count saturates
    // here, as in XS-GEM5's PairTAGE.
    PairConfThreshold: Int = 10,
    // One table per history span, each indexed by the folded history of its own span, which is what makes the
    // geometric-history structure of TAGE. The path history maintains a fold per span at each width a table reads.
    Spans: Seq[Int] = Seq(8, 20, 40)
) {
  require(Spans.nonEmpty, "pTAGE needs at least one table")
  require(Spans.forall(_ > 0), "every history span must be > 0")
  require(isPow2(NumBanks), "pTAGE banks are selected by pc bits, so the count must be a power of two")
  require(isPow2(NumSets), "pTAGE sets are selected by a folded history XOR, so the count must be a power of two")
  require(CounterWidth > 1, "a direction counter needs a strength bit as well as a direction bit")
  require(isPow2(UsefulResetThreshold), "the useful reset fires when its saturating counter is full")
  require(PairConfThreshold > 0, "a pair must come out right at least once before its second block is put out")

  // The folds a lookup reads: its set index, and the two tag widths a tag compare needs. The path history maintains
  // exactly this set on pTAGE's behalf, so the two stay configured together.
  def FoldedHistoryInfos: Set[FoldedHistoryInfo] = {
    val setIdxWidth = log2Ceil(NumSets)
    Spans.flatMap { span =>
      Seq(
        new FoldedHistoryInfo(span, math.min(span, setIdxWidth)),
        new FoldedHistoryInfo(span, math.min(span, TagWidth)),
        new FoldedHistoryInfo(span, math.min(span, TagWidth - 1))
      )
    }.toSet
  }
}

trait HasPtageParameters extends HasBpuParameters {
  def ptageParameters: PtageParameters = bpuParameters.ptageParameters

  def NumBanks:             Int = ptageParameters.NumBanks
  def NumSets:              Int = ptageParameters.NumSets
  def TagWidth:             Int = ptageParameters.TagWidth
  def NextPcLowWidth:       Int = ptageParameters.NextPcLowWidth
  def CounterWidth:         Int = ptageParameters.CounterWidth
  def WriteBufferSize:      Int = ptageParameters.WriteBufferSize
  def UsefulResetThreshold: Int = ptageParameters.UsefulResetThreshold
  def PairConfThreshold:    Int = ptageParameters.PairConfThreshold
  def PairConfWidth:        Int = log2Ceil(PairConfThreshold + 1)

  def Spans:      Seq[Int] = ptageParameters.Spans
  def NumTables:  Int      = Spans.length
  def NumEntries: Int      = NumTables * NumBanks * NumSets

  def SetIdxWidth:  Int = log2Ceil(NumSets)
  def BankIdxWidth: Int = log2Ceil(NumBanks)
}
