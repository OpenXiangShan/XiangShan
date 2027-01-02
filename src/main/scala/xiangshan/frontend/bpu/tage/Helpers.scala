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
import utils.AddrField
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.bpu.TageTableInfo
import xiangshan.frontend.bpu.history.phr.PhrAllFoldedHistories

trait TopHelper extends HasTageParameters {
  def getFoldedHist(allFoldedPathHist: PhrAllFoldedHistories): Vec[TageFoldedHist] =
    VecInit(TableInfos.map { implicit tableInfo =>
      val tageFoldedHist = tableInfo.getTageFoldedHistoryInfo(TagWidth).map { histInfo =>
        allFoldedPathHist.getHistWithInfo(histInfo).foldedHist
      }
      val indexHist  = tageFoldedHist.head.pad(SetIdxWidth + BankIdxWidth)
      val foldedHist = Wire(new TageFoldedHist)
      foldedHist.forBankIdx := indexHist(BankIdxWidth - 1, 0)
      foldedHist.forSetIdx  := indexHist(SetIdxWidth + BankIdxWidth - 1, BankIdxWidth)
      foldedHist.forTag(0)  := tageFoldedHist(1)
      foldedHist.forTag(1)  := Cat(tageFoldedHist(2), 0.U(1.W))
      foldedHist
    })

  def getLongestHistTableOH(hitTableMask: Seq[Bool]): Seq[Bool] =
    PriorityEncoderOH(hitTableMask.reverse).reverse

  // Return a mask of tables probed when scanning from shortest to longest history
  // until the allocation budget (1 or 2 entries) is filled, or all tables if fewer are available.
  def getAllocProbedTableMask(canAllocMask: UInt, allowTwo: Bool): UInt = {
    // Clearing the lowest set bit leaves the 2nd allocatable table as the new lowest set bit.
    val afterFirstAlloc = canAllocMask & (canAllocMask - 1.U)
    val stopTableMask   = Mux(allowTwo, afterFirstAlloc, canAllocMask)
    // Bits [0..k] are 1 where k is the lowest set bit of stopTableMask, or all 1s when stopTableMask is 0.
    stopTableMask ^ (stopTableMask - 1.U)
  }
}

trait TableHelper extends TopHelper {
  // varies between different tables
  implicit val info: TageTableInfo

  val addrFields = AddrField(
    Seq(
      ("instOffset", instOffsetBits),
      ("bankIdx", BankIdxWidth),
      ("setIdx", SetIdxWidth),
      ("tag", TagWidth)
    ),
    maxWidth = Option(VAddrBits)
  )

  def getBankIndex(pc: PrunedAddr, hist: UInt): UInt =
    addrFields.extract("bankIdx", pc) ^ hist

  def getSetIndex(pc: PrunedAddr, hist: UInt): UInt =
    addrFields.extract("setIdx", pc) ^ hist

  def getRawTag(pc: PrunedAddr, hist: Vec[UInt]): UInt =
    addrFields.extract("tag", pc) ^ hist(0) ^ hist(1)

  def getTag(pc: PrunedAddr, hist: Vec[UInt], position: UInt): UInt =
    addrFields.extract("tag", pc) ^ hist(0) ^ hist(1) ^ position
}
