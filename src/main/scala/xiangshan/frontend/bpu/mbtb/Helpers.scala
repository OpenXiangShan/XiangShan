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
import utility.Constantin
import utils.AddrField
import xiangshan.HasXSParameter
import xiangshan.XSCoreParamsKey
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.bpu.CrossPageHelper
import xiangshan.frontend.bpu.HalfAlignHelper
import xiangshan.frontend.bpu.TargetFixHelper

trait Helpers extends HasMainBtbParameters
    with HasXSParameter with TargetFixHelper with HalfAlignHelper with CrossPageHelper {

  /* *** Runtime DSE configuration ***
   * Physical tables are sized for the largest supported configuration. At the start of a
   * run Constantin selects the active set count, which then stays constant. The helpers
   * below clamp the requested count and mask all set indices to that active count.
   */

  private def clamp(value: UInt, min: Int, max: Int): UInt =
    Mux(value < min.U, min.U, Mux(value > max.U, max.U, value))

  // Generate the Constantin record that selects the active MBTB configuration at runtime.
  def generateConstantinConfig(): MainBtbConstantinConfig = {
    val hartId = p(XSCoreParamsKey).HartId
    val config = Wire(new MainBtbConstantinConfig)
    config.numSetsLog2 := Constantin.createRecord(
      s"mbtbNumSetsLog2_${hartId}",
      initValue = DefaultNumSetsLog2
    )(config.numSetsLog2.getWidth - 1, 0)
    config.tagWidth := Constantin.createRecord(
      s"mbtbTagWidth_${hartId}",
      initValue = DefaultTagWidth
    )(config.tagWidth.getWidth - 1, 0)
    config
  }

  def getActiveNumSetsLog2(requestedNumSetsLog2: UInt): UInt =
    clamp(requestedNumSetsLog2, MinNumSetsLog2, MaxNumSetsLog2)

  def getActiveNumSets(requestedNumSetsLog2: UInt): UInt =
    UIntToOH(getActiveNumSetsLog2(requestedNumSetsLog2), MaxNumSetsLog2 + 1)

  def maskSetIndex(setIdx: UInt, requestedNumSetsLog2: UInt): UInt =
    setIdx & (getActiveNumSets(requestedNumSetsLog2) - 1.U)(SetIdxLen - 1, 0)

  def getActiveTagWidth(requestedTagWidth: UInt): UInt =
    clamp(requestedTagWidth, MinTagWidth, MaxTagWidth)

  def getActiveTagMask(requestedTagWidth: UInt): UInt =
    ((1.U((TagWidth + 1).W) << getActiveTagWidth(requestedTagWidth)) - 1.U)(TagWidth - 1, 0)

  // Fail fast on unsupported DSE points instead of silently producing wrong indices.
  def checkActiveConfig(config: MainBtbConstantinConfig, fire: Bool): Unit = when(fire) {
    assert(
      config.numSetsLog2 >= MinNumSetsLog2.U && config.numSetsLog2 <= MaxNumSetsLog2.U,
      s"MBTB active set count log2 must be between $MinNumSetsLog2 and $MaxNumSetsLog2"
    )
    assert(
      config.tagWidth >= MinTagWidth.U && config.tagWidth <= MaxTagWidth.U,
      s"MBTB active tag width must be between $MinTagWidth and $MaxTagWidth"
    )
  }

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

  def getSetIndex(pc: PrunedAddr, requestedNumSetsLog2: UInt): UInt =
    maskSetIndex(addrFields.extract("setIdx", pc), requestedNumSetsLog2)

  def getReplacerSetIndex(pc: PrunedAddr, requestedNumSetsLog2: UInt): UInt =
    maskSetIndex(addrFields.extract("replacerSetIdx", pc), requestedNumSetsLog2)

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

  // The tag window starts right after the active set index, so the set-index bits that
  // are masked out at runtime are folded back into the tag instead of aliasing.
  def getPcTag(pc: PrunedAddr, requestedNumSetsLog2: UInt): UInt = {
    val tagLowBit = (addrFields.getStart("tag") - SetIdxLen).U + getActiveNumSetsLog2(requestedNumSetsLog2)
    (pc.toUInt >> tagLowBit)(TagWidth - 1, 0)
  }

  def getTag(pc: PrunedAddr, requestedNumSetsLog2: UInt, requestedTagWidth: UInt): UInt =
    getPcTag(pc, requestedNumSetsLog2) & getActiveTagMask(requestedTagWidth)

  def getVictimBtbRawHitMask(
      entries:              IndexedSeq[VictimBtbEntry],
      pc:                   PrunedAddr,
      requestedNumSetsLog2: UInt,
      requestedTagWidth:    UInt
  ): Vec[Bool] = {
    val internalBankIdx = getInternalBankIndex(pc)
    val setIdx          = getSetIndex(pc, requestedNumSetsLog2)
    val tag             = getTag(pc, requestedNumSetsLog2, requestedTagWidth)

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
