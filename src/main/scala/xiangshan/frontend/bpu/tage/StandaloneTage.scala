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

package xiangshan.frontend.bpu.tage

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.frontend.Pc
import xiangshan.frontend.bpu.CompareMatrix
import xiangshan.frontend.bpu.HalfAlignHelper
import xiangshan.frontend.bpu.Prediction

class StandaloneTageResult(implicit p: Parameters) extends TageBundle {
  private val countWidth = log2Ceil(TableInfos.map(_.NumWays).sum + 1)

  val startPc        = Pc()
  val hasHit         = Bool()
  val hitEntryCount  = UInt(countWidth.W)
  val uniquePosCount = UInt(countWidth.W)
  val takenPosCount  = UInt(countWidth.W)

  // Fields following firstTakenValid describe only the earliest taken provider.
  val firstTakenValid   = Bool()
  val firstTakenPos     = UInt(CfiPositionWidth.W)
  val providerTableIdx  = UInt(TableIdxWidth.W)
  val providerWayIdx    = UInt(MaxWayIdxWidth.W)
  val providerTakenCtr  = TakenCounter()
  val providerUsefulCtr = UsefulCounter()
  val samePosHitCount   = UInt(log2Ceil(NumTables + 1).W)
  val samePosTakenCount = UInt(log2Ceil(NumTables + 1).W)
  val mbtbHit           = Bool()
  val mbtbIsCond        = Bool()
  val mbtbTaken         = Bool()
}

trait StandaloneTage extends HasTageParameters with HalfAlignHelper {
  protected def observeTage(
      startPc:  Pc,
      tagDiffs: Vec[Vec[UInt]],
      readResp: Vec[TableReadResp],
      branches: Vec[Valid[Prediction]]
  ): StandaloneTageResult = {
    require(TagWidth > CfiPositionWidth)
    val result = Wire(new StandaloneTageResult)
    result.startPc := startPc

    // Match fastTakenVec priority: longest history first, then lowest way index.
    val slots     = TableInfos.indices.reverse.flatMap(t => (0 until TableInfos(t).NumWays).map(w => (t, w)))
    val positions = VecInit(slots.map { case (t, w) => tagDiffs(t)(w)(CfiPositionWidth - 1, 0) })
    // Positions are relative to the aligned block, so drop earlier slots before selecting the first taken branch.
    val startOffset = getAlignedInstOffset(startPc)
    val hits = slots.zip(positions).map { case ((t, w), pos) =>
      readResp(t).entries(w).valid && pos >= startOffset && !tagDiffs(t)(w)(TagWidth - 1, CfiPositionWidth).orR
    }
    val counters = slots.map { case (t, w) => readResp(t).entries(w).takenCtr }
    // A higher-priority not-taken provider must also suppress lower-priority taken hits.
    val providers = slots.indices.map { i =>
      val shadowed = (0 until i).map(j => hits(j) && positions(j) === positions(i)).foldLeft(false.B)(_ || _)
      hits(i) && !shadowed
    }
    val taken   = VecInit(providers.zip(counters).map { case (provider, ctr) => provider && ctr.isPositive })
    val firstOH = CompareMatrix(positions).getLeastElementOH(taken)
    result.hasHit            := hits.reduce(_ || _)
    result.hitEntryCount     := PopCount(hits)
    result.uniquePosCount    := PopCount(providers)
    result.takenPosCount     := PopCount(taken)
    result.firstTakenValid   := taken.asUInt.orR
    result.firstTakenPos     := Mux1H(firstOH, positions)
    result.providerTableIdx  := Mux1H(firstOH, slots.map(_._1.U(TableIdxWidth.W)))
    result.providerWayIdx    := Mux1H(firstOH, slots.map(_._2.U(MaxWayIdxWidth.W)))
    result.providerTakenCtr  := Mux1H(firstOH, counters)
    result.providerUsefulCtr := Mux1H(firstOH, slots.map { case (t, w) => readResp(t).usefulCtrs(w) })

    // Count each matching table once, including the provider's own table.
    val agreement = TableInfos.indices.map { t =>
      val ways    = slots.indices.filter(i => slots(i)._1 == t)
      val matches = ways.map(i => result.firstTakenValid && hits(i) && positions(i) === result.firstTakenPos)
      val wayOH   = PriorityEncoderOH(VecInit(matches).asUInt)
      (wayOH.orR, Mux1H(wayOH, ways.map(i => counters(i).isPositive)))
    }
    result.samePosHitCount   := PopCount(agreement.map(_._1))
    result.samePosTakenCount := PopCount(agreement.map(_._2))

    // Only observe the S2 MainBTB/VictimBTB outputs after independent selection.
    val matches = branches.map(b => b.valid && b.bits.cfiPosition === result.firstTakenPos)
    val matchOH = PriorityEncoderOH(VecInit(matches).asUInt)
    result.mbtbHit    := result.firstTakenValid && matchOH.orR
    result.mbtbIsCond := result.mbtbHit && Mux1H(matchOH, branches.map(_.bits.attribute.isConditional))
    result.mbtbTaken  := result.mbtbHit && Mux1H(matchOH, branches.map(_.bits.taken))
    result
  }
}
