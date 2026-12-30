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

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.XSCoreParamsKey
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.bpu.BranchAttribute
import xiangshan.frontend.bpu.Prediction
import xiangshan.frontend.bpu.SaturateCounter
import xiangshan.frontend.bpu.SaturateCounterFactory
import xiangshan.frontend.bpu.WriteReqBundle

object PtageCounter extends SaturateCounterFactory {
  def width(implicit p: Parameters): Int =
    p(XSCoreParamsKey).frontendParameters.bpuParameters.ptageParameters.CounterWidth
}

object PtageUsefulResetCounter extends SaturateCounterFactory {
  def width(implicit p: Parameters): Int =
    log2Ceil(p(XSCoreParamsKey).frontendParameters.bpuParameters.ptageParameters.UsefulResetThreshold)
}

/** One block of a prediction group: where it leaves, and where it goes next. */
class PtageBlock(implicit p: Parameters) extends PtageBundle {
  val cfiPosition: UInt            = UInt(CfiPositionWidth.W)
  val attribute:   BranchAttribute = new BranchAttribute
  val counter:     SaturateCounter = PtageCounter()
  // low bits of this block's next pc, read out and used directly as an index with no adder in the way
  val nextPcLow: UInt = UInt(NextPcLowWidth.W)

  def taken: Bool = counter.isPositive
}

/** One pTAGE entry holds a whole prediction group.
  *
  * Keyed by the previous group's start pc together with the folded path history, an entry answers "what comes after
  * that", which is what lets a single read produce both blocks. The second block's start is not stored, because it is
  * by construction the first block's next pc; training is what keeps that true, and any entry reached through a tag
  * alias is caught by the high-level predictor for its first block and by a redirect for its second.
  *
  * Size at the default parameters (compressed instructions on, 64-byte fetch block):
  * {{{
  *   PtageEntry       bits  set by
  *   valid               1
  *   tag                 8  TagWidth
  *   p1                 26  PtageBlock
  *   p2                 26  PtageBlock
  *   p2Valid             1
  *   ---------------------
  *   total              62  held in the table's sram
  *
  *   PtageBlock       bits  set by
  *   cfiPosition         5  CfiPositionWidth: 32 two-byte slots in a 64-byte fetch block
  *   attribute           4  BranchAttribute: branch type 2, return-stack action 2
  *   counter             2  CounterWidth
  *   nextPcLow          15  NextPcLowWidth
  *   ---------------------
  *   total              26
  * }}}
  *
  * Two more fields per entry are kept in flops next to the tables, since they are written from places the entry's
  * own write port does not reach: the useful mark (1 bit) and the pair confidence (PairConfWidth, 4 bits to count up
  * to a PairConfThreshold of 10). An entry is therefore 67 bits of state, 62 of them in sram.
  *
  * Capacity: one table per history span (8, 20, 40), each split into 4 banks of 256 direct-mapped sets, gives
  * 3 x 4 x 256 = 3072 entries.
  * {{{
  *   sram    12 macros of 256 x 62   3072 x 62 = 190,464 bits   23.25 KiB
  *   flops                           3072 x  5 =  15,360 bits    1.88 KiB
  *   total                                       205,824 bits   25.13 KiB
  * }}}
  *
  * The second block occupies its 26 bits whether or not p2Valid is set, so an entry that holds a single block leaves
  * 26 of its 62 sram bits unused.
  */
class PtageEntry(implicit p: Parameters) extends PtageBundle {
  val valid: Bool = Bool()
  val tag:   UInt = UInt(TagWidth.W)

  val p1:      PtageBlock = new PtageBlock
  val p2:      PtageBlock = new PtageBlock
  val p2Valid: Bool       = Bool()
}

/** pTAGE's answer for one prediction cycle: one block, two on a 2-taken hit, or none at all. */
class PtagePrediction(implicit p: Parameters) extends PtageBundle {
  // each block already decoded into the shape every other predictor hands the top level
  val blocks: Vec[Valid[Prediction]] = Vec(2, Valid(new Prediction))
}

/** What training needs to know about the lookup that produced a prediction.
  *
  * Carried down the predictor pipeline rather than recomputed, because pTAGE indexes on the *previous* group's start
  * pc and history: re-deriving an index at training time would have to reproduce a context that has since moved on,
  * and any drift would train a different entry than the one that predicted.
  */
class PtageMeta(implicit p: Parameters) extends PtageBundle {
  val setIdx:  Vec[UInt] = Vec(NumTables, UInt(SetIdxWidth.W))
  val tag:     Vec[UInt] = Vec(NumTables, UInt(TagWidth.W))
  val bankIdx: UInt      = UInt(BankIdxWidth.W)
  // the indexed entries' useful marks, which allocation passes over; may be stale, which costs allocation quality but
  // never correctness
  val usefulVec: Vec[Bool] = Vec(NumTables, Bool())
  // the indexed entries' valid bits, counted to tell an allocation that took an empty entry from one that took a live one
  val validVec: Vec[Bool] = Vec(NumTables, Bool())
  // whether the provider said something the next-longest hit did not; a mark is only earned in that case
  val providerDiffersFromAlt: Bool        = Bool()
  val provider:               Valid[UInt] = Valid(UInt(log2Ceil(NumTables).W))
  // The provider's blocks as they were read, so training need not read the table again to know what it is
  // correcting, and a write that learns nothing new about the second block can put it back unchanged.
  val p1:      PtageBlock = new PtageBlock
  val p2:      PtageBlock = new PtageBlock
  val p2Valid: Bool       = Bool()
  // how many times in a row the stored second block has turned out right
  val p2Conf: UInt = UInt(PairConfWidth.W)
  // Whether the lookup was keyed by the group that really precedes this one on the current path. A lookup still in
  // flight when a redirect or an override arrives is not, so it neither predicts nor trains. This is the warm-up that
  // indexing a group ahead costs.
  val entangled: Bool = Bool()
}

/** A verified group, held back one training event so the group that follows it can become its second block.
  *
  * This is what lets a pair be learned without ever having been predicted as one, which matters because otherwise
  * second blocks could only ever be learned where they already existed.
  */
class PtagePendingGroup(implicit p: Parameters) extends PtageBundle {
  val meta:        PtageMeta       = new PtageMeta
  val cfiPosition: UInt            = UInt(CfiPositionWidth.W)
  val attribute:   BranchAttribute = new BranchAttribute
  val nextPc:      PrunedAddr      = PrunedAddr(VAddrBits)
  val taken:       Bool            = Bool()
  // whether this group already carried its own second block, which decides if a successor can still be expected
  val hasSecondBlock: Bool = Bool()
}

/** Which entry put out a group's second block and how sure it was, carried with the block until it resolves.
  *
  * The backend is the only place that learns whether an unverified second block was right, so this is what lets the
  * entry's confidence be updated from there, and what lets the outcome be counted by the confidence it was put out at.
  */
class PtagePairTag(implicit p: Parameters) extends PtageBundle {
  val table:   UInt = UInt(log2Ceil(NumTables).W)
  val bankIdx: UInt = UInt(BankIdxWidth.W)
  val setIdx:  UInt = UInt(SetIdxWidth.W)
  val conf:    UInt = UInt(PairConfWidth.W)
}

class PtagePairOutcome(implicit p: Parameters) extends PtageBundle {
  val tag:     PtagePairTag = new PtagePairTag
  val correct: Bool         = Bool()
}

/** A pending write to one table's bank, registered so the decision and the write land in different cycles. */
class PtageTrainWrite(implicit p: Parameters) extends PtageBundle {
  val table:  UInt       = UInt(log2Ceil(NumTables).W)
  val bank:   UInt       = UInt(BankIdxWidth.W)
  val setIdx: UInt       = UInt(SetIdxWidth.W)
  val entry:  PtageEntry = new PtageEntry
  // the group is installed afresh, so the place loses the useful mark it held
  val fresh:      Bool = Bool()
  val markEarned: Bool = Bool()
  // the pair confidence to store with the entry, when this write sets it
  val conf: Valid[UInt] = Valid(UInt(PairConfWidth.W))
}

class BankReadReq(implicit p: Parameters) extends PtageBundle {
  val setIdx: UInt = UInt(SetIdxWidth.W)
}

class BankReadResp(implicit p: Parameters) extends PtageBundle {
  val entry: PtageEntry = new PtageEntry
}

class BankWriteReq(implicit p: Parameters) extends WriteReqBundle with HasPtageParameters {
  val setIdx: UInt       = UInt(SetIdxWidth.W)
  val entry:  PtageEntry = new PtageEntry

  override def tag: Option[UInt] = Some(entry.tag)
}
