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

import chisel3._
import chisel3.util._
import utils.AddrField
import xiangshan.HasXSParameter
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.bpu.CrossPageHelper
import xiangshan.frontend.bpu.HalfAlignHelper
import xiangshan.frontend.bpu.TargetFixHelper

trait Helpers extends HasMainBtbParameters
    with HasXSParameter with TargetFixHelper with HalfAlignHelper with CrossPageHelper {

  val addrFields = AddrField(
    Seq(
      ("alignOffset", FetchBlockAlignWidth),
      ("alignBankIdx", AlignBankIdxLen),
      ("internalBankIdx", InternalBankIdxLen),
      ("setIdx", SetIdxLen),
      ("tag", TagWidth)
    ),
    maxWidth = Option(VAddrBits),
    extraFields = Seq(
      ("replacerSetIdx", FetchBlockSizeWidth, SetIdxLen),
      ("targetLower", instOffsetBits, TargetWidth),
      ("position", instOffsetBits, CfiAlignedPositionWidth),
      ("cfiPosition", instOffsetBits, CfiPositionWidth)
    )
  )

  def getSetIndex(pc: PrunedAddr): UInt =
    addrFields.extract("setIdx", pc)

  def getReplacerSetIndex(pc: PrunedAddr): UInt =
    addrFields.extract("replacerSetIdx", pc)

  def getAlignBankIndex(pc: PrunedAddr): UInt =
    addrFields.extract("alignBankIdx", pc)

  def getAlignBankIndexFromPosition(cfiPosition: UInt): UInt =
    addrFields.extractFrom("cfiPosition", "alignBankIdx", cfiPosition)

  def getTargetUpper(pc: PrunedAddr): UInt =
    pc(pc.length - 1, addrFields.getEnd("targetLower") + 1)

  def getTargetLowerBits(target: PrunedAddr): UInt =
    addrFields.extract("targetLower", target)

  def getInternalBankIndex(pc: PrunedAddr): UInt =
    addrFields.extract("internalBankIdx", pc)

  def getTag(pc: PrunedAddr): UInt =
    addrFields.extract("tag", pc)

  def getVictimBtbRawHitMask(entries: IndexedSeq[VictimBtbEntry], pc: PrunedAddr): Vec[Bool] = {
    val internalBankIdx = getInternalBankIndex(pc)
    val setIdx          = getSetIndex(pc)
    val tag             = getTag(pc)

    VecInit(entries.map { e =>
      e.entry.valid && e.internalBankIdx === internalBankIdx && e.setIdx === setIdx && e.entry.tag === tag
    })
  }

  // detect multi-hit, return a mask indicating which way has multi-hit
  def detectMultiHit(hitMask: IndexedSeq[Bool], position: IndexedSeq[UInt]): UInt = {
    require(hitMask.length == position.length)
    require(hitMask.length >= 2)
    val multiHitMask = VecInit(Seq.fill(NumWay)(false.B))
    for {
      i <- 0 until NumWay
      j <- i + 1 until NumWay
    } {
      val bothHit      = hitMask(i) && hitMask(j)
      val samePosition = position(i) === position(j)
      when(bothHit && samePosition) {
        multiHitMask(j) := true.B
      }
    }
    PriorityEncoderOH(multiHitMask.asUInt)
  }
}

object BypassAndHold {
  // Each call shares one register between S0 bypass data and the held S1 SRAM response.
  // Only prediction reads advance it, so snapshot reads cannot disturb a stalled prediction.
  def apply[T <: Data](
      s0_readValid:  Bool,
      s0_bypassHit:  Bool,
      s0_bypassData: T,
      s1_sramData:   T
  ): T = {
    val s1_useSram = RegNext(s0_readValid && !s0_bypassHit, false.B)
    val s1_data    = Reg(chiselTypeOf(s0_bypassData))
    when(s0_readValid && s0_bypassHit) {
      s1_data := s0_bypassData
    }.elsewhen(s1_useSram) {
      s1_data := s1_sramData
    }
    Mux(s1_useSram, s1_sramData, s1_data)
  }
}
