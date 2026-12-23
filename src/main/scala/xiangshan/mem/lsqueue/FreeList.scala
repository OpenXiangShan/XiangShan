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
import utils._
import utility._
import xiangshan._

class FreeList(size: Int, allocWidth: Int, freeWidth: Int, enablePreAlloc: Boolean = false, moduleName: String = "")(implicit p: Parameters) extends XSModule
  with HasCircularQueuePtrHelper
  with HasPerfEvents
{
  val io = IO(new Bundle() {
    val allocateReq = Input(Vec(allocWidth, Bool()))
    val allocateSlot = Output(Vec(allocWidth, UInt()))
    val canAllocate = Output(Vec(allocWidth, Bool()))
    val doAllocate = Input(Vec(allocWidth, Bool()))

    val free = Input(UInt(size.W))

    val validCount = Output(UInt())
    val empty = Output(Bool())
  })

  println(s"FreeList: $moduleName, size " + size)

  val freeList = RegInit(VecInit(
    // originally {0, 1, ..., size - 1} are free.
    Seq.tabulate(size)(i => i.U(log2Up(size).W))
  ))

  class FreeListPtr extends CircularQueuePtr[FreeListPtr](size)
  object FreeListPtr {
    def apply(f: Boolean, v: Int): FreeListPtr = {
      val ptr = Wire(new FreeListPtr)
      ptr.flag := f.B
      ptr.value := v.U
      ptr
    }
  }

  val headPtr  = RegInit(FreeListPtr(false, 0))
  val headPtrNext = Wire(new FreeListPtr)
  val tailPtr = RegInit(FreeListPtr(true, 0))
  val tailPtrNext = Wire(new FreeListPtr)

  // legality check
  def getRemBits(input: UInt)(rem: Int): UInt = {
    VecInit((0 until size / freeWidth).map(i => { input(freeWidth * i + rem) })).asUInt
  }

  // free logic
  val freeMask = RegInit(0.U(size.W))
  val freeSelMask = Wire(UInt(size.W))
  val freeSelMaskVec = Wire(Vec(freeWidth, UInt(size.W)))

  // update freeMask
  require((size % freeWidth) == 0)
  freeSelMask := freeSelMaskVec.reduce(_|_)
  freeMask := (io.free | freeMask) & ~freeSelMask

  val remFreeSelMaskVec = VecInit(Seq.tabulate(freeWidth)(rem => getRemBits((freeMask & ~freeSelMask))(rem)))
  val remFreeSelIndexOHVec = VecInit(Seq.tabulate(freeWidth)(fport => {
    val highIndexOH = PriorityEncoderOH(remFreeSelMaskVec(fport))
    val freeIndexOHVec = Wire(Vec(size, Bool()))
    freeIndexOHVec.foreach(e => e := false.B)
    for (i <- 0 until size / freeWidth) {
      freeIndexOHVec(i * freeWidth + fport) := highIndexOH(i)
    }
    freeIndexOHVec.asUInt
  }))

  val freeReq = GatedRegNext(VecInit(remFreeSelMaskVec.map(_.asUInt.orR)))
  val freeSlotOH = GatedRegNext(remFreeSelIndexOHVec)
  val doFree = freeReq.asUInt.orR

  for (i <- 0 until freeWidth) {
    val offset = PopCount(freeReq.take(i))
    val enqPtr = tailPtr + offset

    when (freeReq(i)) {
      freeList(enqPtr.value) := OHToUInt(freeSlotOH(i))
    }

    freeSelMaskVec(i) := Mux(freeReq(i), freeSlotOH(i), 0.U)
  }

  tailPtrNext := tailPtr + PopCount(freeReq)
  tailPtr := Mux(doFree, tailPtrNext, tailPtr)

  // allocate
  val doAllocate = io.doAllocate.asUInt.orR
  val numAllocate = PopCount(io.doAllocate)
  val freeSlotCnt = RegInit(size.U(log2Up(size + 1).W))

  for (i <- 0 until allocWidth) {
    val offset = PopCount(io.allocateReq.take(i))

    if (enablePreAlloc) {
      val deqPtr = headPtr + numAllocate + offset
      io.canAllocate(i) := RegEnable(isBefore(deqPtr, tailPtr), enablePreAlloc.B)
      io.allocateSlot(i) := RegEnable(freeList(deqPtr.value), enablePreAlloc.B)
    } else {
      val deqPtr = headPtr + offset
      io.canAllocate(i) := isBefore(deqPtr, tailPtr)
      io.allocateSlot(i) := freeList(deqPtr.value)
    }

  }

  headPtrNext := headPtr + numAllocate
  headPtr := Mux(doAllocate, headPtrNext, headPtr)
  freeSlotCnt := distanceBetween(tailPtrNext, headPtrNext)

  io.empty := freeSlotCnt === 0.U
  io.validCount := size.U - freeSlotCnt

  XSPerfAccumulate("empty", io.empty)
  val perfEvents: Seq[(String, UInt)] = Seq(
    ("empty", io.empty)
  )
  generatePerfEvent()

  // unique check
  val enableFreeListCheck = false
  if (enableFreeListCheck) {
    val differentFlag = tailPtr.flag ^ headPtr.flag
    val headMask = UIntToMask(headPtr.value, size)
    val tailMask = UIntToMask(tailPtr.value, size)
    val validMask1 = Mux(differentFlag, ~tailMask, tailMask ^ headMask)
    val validMask2 = Mux(differentFlag, headMask, 0.U(size.W))
    val validMask = ~(validMask1 | validMask2)
    for (i <- 0 until size) {
      for (j <- i+1 until size) {
        if (i != j) {
          XSError(validMask(i) && validMask(j) && freeList(i) === freeList(j),s"Found same entry in free list! (i=$i j=$j)\n")
        }
      }
    }
  }

  // end
}

class BitMapFreeList(size: Int, allocWidth: Int)(implicit p: Parameters)
  extends XSModule with HasCircularQueuePtrHelper {
  private val indexWidth = log2Ceil(size)
  private val countWidth = log2Ceil(allocWidth + 1)
  private val windowSize = 2 * allocWidth
  require(allocWidth > 0 && size >= windowSize)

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
  val prefixCounts = Seq.fill(log2Ceil(size) + 1)(Wire(Vec(size, UInt(countWidth.W))))
  for (entry <- 0 until size) {
    prefixCounts.head(entry) := refillBitmap(entry)
  }
  for (stage <- 0 until log2Ceil(size)) {
    val stride = 1 << stage
    for (entry <- 0 until size) {
      if (entry < stride) {
        prefixCounts(stage + 1)(entry) := prefixCounts(stage)(entry)
      } else {
        val sum = prefixCounts(stage)(entry) +& prefixCounts(stage)(entry - stride)
        prefixCounts(stage + 1)(entry) := Mux(sum > allocWidth.U, allocWidth.U, sum)
      }
    }
  }
  val refillSlotOH = VecInit((0 until allocWidth).map { rank =>
    val selected = VecInit((0 until size).map { entry =>
      val precedingCount = if (entry == 0) 0.U else prefixCounts.last(entry - 1)
      refillBitmap(entry) && precedingCount === rank.U
    })
    selected.asUInt
  })

  // Refill only space available at the START of this cycle, independently of the late allocateCount.
  // W=3 example: [0,1,2,3,4,5] consumes 3 with no refill, leaving [3,4,5]. Next cycle
  // it can consume those 3 and append [6,7,8] together, sustaining 3 allocations per cycle.
  // With an empty window, an entry seen free this cycle is written at the edge and visible next cycle.
  val refillReq = VecInit((0 until allocWidth).map { rank =>
    prefixCounts.last.last > rank.U && windowCount < (windowSize - rank).U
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
