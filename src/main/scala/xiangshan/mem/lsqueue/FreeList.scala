/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/
package xiangshan.mem

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import utility._
import xiangshan._

class BitMapFreeList(size: Int, allocWidth: Int)(implicit p: Parameters)
  extends XSModule with HasCircularQueuePtrHelper {
  require(allocWidth > 0 && size >= allocWidth)
  private val indexWidth = log2Ceil(size)
  private val countWidth = log2Ceil(allocWidth + 1)
  private val windowSize = 2 * allocWidth

  val io = IO(new Bundle {
    val freeBitmap = Input(UInt(size.W))
    val allocateCount = Input(UInt(countWidth.W))
    val allocateSlot = Output(Vec(allocWidth, UInt(indexWidth.W)))
    val canAllocate = Output(Vec(allocWidth, Bool()))
  })

  // Keep up to 2W free indices in a FIFO, using the head/tail scheme of the original LRQ freelist.
  // The window starts full. Every cached index remains reserved until it is actually allocated.
  val allocateWindow = RegInit(VecInit(Seq.tabulate(windowSize)(index => index.U(indexWidth.W))))
  class WindowPtr extends CircularQueuePtr[WindowPtr](windowSize)
  val headPtr = RegInit(0.U.asTypeOf(new WindowPtr))
  val tailPtr = RegInit({
    val ptr = WireInit(0.U.asTypeOf(new WindowPtr))
    ptr.flag := true.B
    ptr
  })
  val windowCount = RegInit(windowSize.U(log2Ceil(windowSize + 1).W))
  val reservedMask = RegInit(((BigInt(1) << windowSize) - 1).U(size.W))
  val readPtrs = (0 until windowSize).map(rank => headPtr + rank.U)
  val readWindow = VecInit((0 until windowSize).map(rank => allocateWindow(readPtrs(rank).value)))
  val candidates = VecInit((0 until allocWidth).map(rank => readWindow(rank)))
  val candidateValid = VecInit((0 until allocWidth).map(rank => windowCount > rank.U)).asUInt
  for (rank <- 0 until allocWidth) {
    io.allocateSlot(rank) := candidates(rank)
    io.canAllocate(rank) := candidateValid(rank)
  }

  // Mask every cached entry, including those behind the visible W-wide window. The registered mask
  // removes the index-decoding dependency from the start of the W-saturated prefix selection.
  // A newly released entry participates immediately; there is no extra bitmap pipeline stage.
  val refillBitmap = io.freeBitmap & ~reservedMask

  // L and R are the counts encoded by left and right. Bit k-1 means "at least k".
  // result(k-1) = (R >= k) || (L >= k) || (L >= i && R >= k-i for some 0 < i < k)
  private def mergeCounts(left: UInt, right: UInt): UInt = {
    def hasAtLeast(count: UInt, n: Int): Bool = count(n - 1)

    VecInit((1 to allocWidth).map { k =>
      val oneSide = hasAtLeast(left, k) || hasAtLeast(right, k)
      val bothSides = (1 until k).map { i =>
        hasAtLeast(left, i) && hasAtLeast(right, k - i)
      }
      bothSides.foldLeft(oneSide)(_ || _)
    }).asUInt
  }

  // Kogge-Stone inclusive prefix scan. Each level combines adjacent ranges of
  // length 1, 2, 4, ... using only results from the previous level.
  private object ParallelPrefix {
    def apply[T](xs: Seq[T], func: (T, T) => T): Seq[T] = {
      def loop(row: IndexedSeq[T], stride: Int): IndexedSeq[T] = {
        if (stride >= row.size) {
          row
        } else {
          val next = row.indices.map { i =>
            if (i < stride) row(i) else func(row(i - stride), row(i))
          }
          loop(next, stride * 2)
        }
      }
      loop(xs.toIndexedSeq, 1)
    }
  }

  // For W = 3, each column holds one 3-bit thermometer code. Entry 0 is on the right.
  // Shift a copy of the previous row left by stride entries, filling with 000.
  // Apply mergeCounts down each column. The rightmost stride entries pass through unchanged.
  //
  //   entry index       7    6    5    4    3    2    1    0
  //   refillBitmap      1    1    0    0    1    0    1    0
  //
  //   s0              001  001  000  000  001  000  001  000
  //   s0 << 1         001  000  000  001  000  001  000  000
  //   merge -> s1     011  001  000  001  001  001  001  000
  //
  //   s1              011  001  000  001  001  001  001  000
  //   s1 << 2         000  001  001  001  001  000  000  000
  //   merge -> s2     011  011  001  011  011  001  001  000
  //
  //   s2              011  011  001  011  011  001  001  000
  //   s2 << 4         011  001  001  000  000  000  000  000
  //   merge -> s3     111  111  011  011  011  001  001  000
  //
  // In the last step, entry 6 merges s2(6) = 011 with s2(2) = 001 to get s3(6) = 111.
  val initialCounts = Wire(Vec(size, UInt(allocWidth.W)))
  for (entry <- 0 until size) {
    initialCounts(entry) := refillBitmap(entry)
  }
  val prefixCounts = ParallelPrefix(initialCounts.toSeq, mergeCounts)

  // Read s3 from entry 0 to entry 7. Bits 0, 1 and 2 first become set at entries 1, 3 and 6
  // respectively. Entry 7 adds no new threshold.
  val refillSlotOH = VecInit((0 until allocWidth).map { rank =>
    val selected = VecInit((0 until size).map { entry =>
      val reachedBefore = if (entry == 0) false.B else prefixCounts(entry - 1)(rank)
      prefixCounts(entry)(rank) && !reachedBefore
    })
    selected.asUInt
  })

  // Refill only space available at the START of this cycle, independently of the late allocateCount.
  // W=3 example: [0,1,2,3,4,5] consumes 3 with no refill, leaving [3,4,5]. Next cycle
  // it can consume those 3 and append [6,7,8] together, sustaining 3 allocations per cycle.
  // With an empty window, an entry seen free this cycle is written at the edge and visible next cycle.
  val refillReq = VecInit((0 until allocWidth).map { rank =>
    prefixCounts.last(rank) && windowCount < (windowSize - rank).U
  })
  val refillCount = PopCount(refillReq)
  for (rank <- 0 until allocWidth) {
    val writePtr = tailPtr + rank.U
    when (refillReq(rank)) {
      allocateWindow(writePtr.value) := OHToUInt(refillSlotOH(rank))
    }
  }
  headPtr := headPtr + io.allocateCount
  tailPtr := tailPtr + refillCount
  windowCount := windowCount + refillCount - io.allocateCount

  val allocatedMask = (0 until allocWidth).map { rank =>
    Mux(io.allocateCount > rank.U, UIntToOH(candidates(rank), size), 0.U(size.W))
  }.reduce(_ | _)
  val refillMask = (0 until allocWidth).map { rank =>
    Mux(refillReq(rank), refillSlotOH(rank), 0.U(size.W))
  }.reduce(_ | _)
  reservedMask := (reservedMask & ~allocatedMask) | refillMask

  // Check all cached entries, since duplicates hidden behind the output window are equally invalid.
  val cachedMask = (0 until windowSize).map { rank =>
    Mux(windowCount > rank.U, UIntToOH(readWindow(rank), size), 0.U(size.W))
  }.reduce(_ | _)
  XSError(((candidateValid >> 1) & ~candidateValid).orR, "Freelist candidate valid mask must be contiguous from bit 0")
  XSError(io.allocateCount > PopCount(candidateValid), "Freelist allocation exceeds prepared candidates")
  XSError(windowCount > windowSize.U, "Freelist window count exceeds capacity")
  XSError(distanceBetween(tailPtr, headPtr) =/= windowCount, "Freelist window pointers disagree with count")
  XSError((reservedMask & ~io.freeBitmap).orR, "Freelist cached entry refers to an allocated entry")
  XSError(cachedMask =/= reservedMask, "Freelist reservation bitmap disagrees with cached entries")
  XSError(PopCount(cachedMask) =/= windowCount, "Freelist cached entries are duplicated or out of range")
}
