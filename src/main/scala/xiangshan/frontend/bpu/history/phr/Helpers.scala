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

package xiangshan.frontend.bpu.history.phr

import chisel3._
import chisel3.util._
import scala.math.min
import utility.ParallelXOR
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.PrunedAddrInit
import xiangshan.frontend.bpu.FoldedHistoryInfo
import xiangshan.frontend.bpu.HalfAlignHelper
import xiangshan.frontend.bpu.PhrHelper

trait Helpers extends HasPhrParameters with HalfAlignHelper with PhrHelper {
  // folded History
  def circularShiftLeft(src: UInt, shamt: Int): UInt = {
    val srcLen     = src.getWidth
    val srcDoubled = Cat(src, src)
    val shifted    = srcDoubled(srcLen * 2 - 1 - shamt, srcLen - shamt)
    shifted
  }

  // do xors for several bitsets at specified bits
  def bitsetsXor(info: FoldedHistoryInfo, bitsets: Seq[Seq[(Int, Bool)]]): UInt = {
    val res = Wire(Vec(info.FoldedLength, Bool()))
    // println(f"num bitsets: ${bitsets.length}")
    // println(f"bitsets $bitsets")
    val resArr = Array.fill(info.FoldedLength)(List[Bool]())
    for (bs <- bitsets) {
      for ((n, b) <- bs) {
        resArr(n) = b :: resArr(n)
      }
    }
    // println(f"${resArr.mkString}")
    // println(f"histLen: ${this.len}, foldedLen: $folded_len")
    for (i <- 0 until info.FoldedLength) {
      // println(f"bit[$i], ${resArr(i).mkString}")
      if (resArr(i).isEmpty) {
        println(f"[error] bits $i is not assigned in folded hist update logic! $info")
      }
      res(i) := resArr(i).foldLeft(false.B)(_ ^ _)
    }
    res.asUInt
  }

  def pathHash(pc: PrunedAddr, target: PrunedAddr): UInt = {
    val hash = Cat(pc(9, 1), 0.U(4.W)) ^ target(16, 2) // magic numbers
    hash(PathHashWidth - 1, 0)
  }

  def getPathHashComponents(pc: PrunedAddr, target: PrunedAddr): (UInt, UInt) = {
    val hash      = pathHash(pc, target)
    val shiftBits = hash(Shamt - 1, 0)
    val hashHigh  = hash(PathHashWidth - 1, Shamt)
    (shiftBits, hashHigh)
  }

  def computeFoldedHash(hashBits: UInt, compLen: Int)(histLen: Int): UInt =
    if (histLen > 0 && PathHashWidth >= histLen) {
      val effectiveBit = hashBits(histLen - 1, 0)
      val nChunks      = (histLen + compLen - 1) / compLen
      val histChunks   = (0 until nChunks) map { i => effectiveBit(min((i + 1) * compLen, histLen) - 1, i * compLen) }
      ParallelXOR(histChunks)
    } else if (histLen > 0 && PathHashWidth < histLen) {
      val nChunks    = (PathHashWidth + compLen - 1) / compLen
      val histChunks = (0 until nChunks) map { i => hashBits(min((i + 1) * compLen, PathHashWidth) - 1, i * compLen) }
      ParallelXOR(histChunks)
    } else 0.U

  def getUpdatePtrs(data: PhrUpdateData, hashHigh: UInt): PhrUpdateResult = {
    val updateResult = WireInit(0.U.asTypeOf(new PhrUpdateResult))
    when(data.valid) {
      updateResult.phrPtr     := data.phrMeta.phrPtr
      updateResult.phrLowBits := data.phrMeta.phrLowBits
      when(data.taken) {
        updateResult.phrPtr     := data.phrMeta.phrPtr - Shamt.U
        updateResult.phrLowBits := hashHigh ^ data.phrMeta.phrLowBits
      }
    }
    updateResult
  }

  // Shift one more block's path hash into a running hash: the older bits move up by Shamt, the new hash lands below.
  def shiftInHash(acc: UInt, hash: UInt, width: Int): UInt =
    ((acc << Shamt).asUInt ^ hash)(width - 1, 0)

  // The part of a group hash that numTaken taken blocks reach: one whole path hash, plus one Shamt per further block.
  def groupHashUpTo(groupHash: UInt, numTaken: Int): UInt =
    if (numTaken == 0) 0.U else groupHash(PathHashWidth + (numTaken - 1) * Shamt - 1, 0)

  // A window after numTaken taken blocks: shifted by one Shamt per block, with the group hash XORed over its newest bits.
  def advanceWindow(base: UInt, groupHash: UInt, numTaken: Int, width: Int): UInt =
    ((base << (numTaken * Shamt)).asUInt ^ groupHashUpTo(groupHash, numTaken))(width - 1, 0)

  // advanceWindow for a runtime count of taken blocks, given one-hot over 0 to MaxPredictionNum
  def advanceWindow(base: UInt, groupHash: UInt, numTakenOH: Seq[Bool], width: Int): UInt =
    Mux1H(numTakenOH, numTakenOH.indices.map(n => advanceWindow(base, groupHash, n, width)))

  /** Advance every folded history by numTaken taken blocks, as advanceWindow advances the window it folds.
    *
    * Folding is linear over XOR, so the window's shift and the group hash fold separately and combine at the end. That
    * is what lets one step carry several blocks: their path hashes sit at different offsets within the group hash,
    * which a single hash-high argument could not express. oldestBits(i) holds the bits that leave
    * baseFoldedPhr.hist(i)'s span.
    */
  def foldGroup(
      baseFoldedPhr: PhrAllFoldedHistories,
      oldestBits:    Seq[Vec[Bool]],
      groupHash:     UInt,
      numTaken:      Int
  ): PhrAllFoldedHistories =
    if (numTaken == 0) baseFoldedPhr
    else {
      val res = Wire(chiselTypeOf(baseFoldedPhr))
      for (i <- baseFoldedPhr.hist.indices) {
        val h       = baseFoldedPhr.hist(i)
        val num     = numTaken * Shamt
        val shifted = h.update(oldestBits(i), num, 0.U(num.W), 0.U(PathHashHighWidth.W)).foldedHist
        // bits past the span are dropped: they leave the window as they arrive
        val bits = groupHashUpTo(groupHash, numTaken)
        res.hist(i).foldedHist :=
          shifted ^ computeFoldedHist(bits, h.info.FoldedLength)(min(bits.getWidth, h.info.HistoryLength))
      }
      res
    }

  // foldGroup for a runtime count of taken blocks, given one-hot over 0 to MaxPredictionNum
  def foldGroup(
      baseFoldedPhr: PhrAllFoldedHistories,
      oldestBits:    Seq[Vec[Bool]],
      groupHash:     UInt,
      numTakenOH:    Seq[Bool]
  ): PhrAllFoldedHistories =
    Mux1H(numTakenOH, numTakenOH.indices.map(n => foldGroup(baseFoldedPhr, oldestBits, groupHash, n)))

  def computeAllFoldedPhr(hist: UInt): PhrAllFoldedHistories = {
    val foldedPhr = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
    AllFoldedHistoryInfo.foreach { info =>
      foldedPhr.getHistWithInfo(info).foldedHist :=
        computeFoldedHist(hist, info.FoldedLength)(info.HistoryLength)
    }
    foldedPhr
  }

  def getNextFoldedPhr(
      data:          PhrUpdateData,
      baseFoldedPhr: PhrAllFoldedHistories,
      basePhr:       UInt,
      hashHigh:      UInt,
      shiftBits:     UInt
  ): PhrAllFoldedHistories = {
    val nextFoldedPhr = WireInit(baseFoldedPhr)

    when(data.taken) {
      nextFoldedPhr := baseFoldedPhr.update(
        VecInit(basePhr.asBools),
        data.phrMeta.phrPtr,
        hashHigh,
        Shamt,
        shiftBits
      )
    }
    nextFoldedPhr
  }

  def getNextFoldedPhr(
      data:          PhrUpdateData,
      oldestBits:    PhrAllFoldedHistoryOldestBits,
      baseFoldedPhr: PhrAllFoldedHistories,
      hashHigh:      UInt,
      shiftBits:     UInt
  ): PhrAllFoldedHistories = {
    val nextFoldedPhr = WireInit(baseFoldedPhr)
    when(data.taken) {
      nextFoldedPhr := baseFoldedPhr.update(oldestBits, hashHigh, Shamt, shiftBits)
    }
    nextFoldedPhr
  }
}
