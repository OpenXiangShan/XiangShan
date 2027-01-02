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

package xiangshan.backend.rename.freelist

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import xiangshan._
import xiangshan.backend.rename._
import utils._
import utility._


class StdFreeList(
  freeListSize     : Int,
  initFreePhyReg  : Int,
  regType          : RegType,
  commitWidth      : Int,
  debugNumLogicRegs: Int = 32,
  checkArchFreeListFull: Boolean = true,
)(implicit p: Parameters) extends BaseFreeList(freeListSize, commitWidth, debugNumLogicRegs) with HasPerfEvents {

  val freeList = RegInit(VecInit(Seq.tabulate(freeListSize)( i => (i + initFreePhyReg).U(PhyRegIdxWidth.W) )))
  val tailPtr = RegInit(FreeListPtr(true, 0)) // tailPtr in the last cycle (need to add freeReqReg)
  val tailPtrNext = Wire(new FreeListPtr) // this is the real tailPtr

  //
  // free committed instructions' `old_pdest` reg
  //
  // First pack this cycle's freed tags by rank. Decode each possible
  // tail offset in parallel, including wraparound for non-power-of-two lists.
  val freeCount = PopCount(io.freeReq)
  val freeRank = (0 until commitWidth).map(i => PopCount(io.freeReq.take(i)))
  val packedFree = (0 until commitWidth).map { rank =>
    Mux1H((rank until commitWidth).map(i => (io.freeReq(i) && freeRank(i) === rank.U) -> io.freePhyReg(i)))
  }
  for (i <- 0 until freeListSize) {
    val writeSel = (0 until commitWidth).map { rank =>
      tailPtr.value === Math.floorMod(i - rank, freeListSize).U && freeCount > rank.U
    }
    when(writeSel.reduce(_ || _)) {
      freeList(i) := Mux1H(writeSel, packedFree)
    }
  }
  for (i <- 0 until commitWidth) {
    XSDebug(io.freeReq(i), p"req#$i free physical reg: ${io.freePhyReg(i)}\n")
  }

  tailPtrNext := tailPtr + freeCount
  tailPtr := tailPtrNext

  //
  // allocate new physical registers for instructions at rename stage
  //
  val freeRegCnt = Wire(UInt()) // number of free registers after this edge
  val freeRegCntReg = RegNext(freeRegCnt, freeListSize.U)
  val numRequested = PopCount(io.allocateReq)
  // Include physical registers freed in this cycle in canAllocate.
  // Precompute availability for each request count [0, RenameWidth] from
  // registered freeRegCntReg and io.freeReq in parallel with numRequested.
  val freeRegCntGe = VecInit((0 to RenameWidth).map(r => freeRegCntReg >= r.U))
  val freeRegCntOH = VecInit((0 until RenameWidth).map(c => freeRegCntReg === c.U))
  val freeCountGe = VecInit((0 to RenameWidth).map { m =>
    if (m > commitWidth) false.B else freeCount >= m.U
  })
  val availGe = VecInit((0 to RenameWidth).map { req =>
    if (req == 0) {
      true.B
    } else {
      freeRegCntGe(req) || VecInit((0 until req).map(c => freeRegCntOH(c) && freeCountGe(req - c))).asUInt.orR
    }
  })
  io.canAllocate := availGe(numRequested)
  XSDebug(p"freeRegCnt: $freeRegCnt\n")

  val freeListVec = Wire(Vec(freeListSize, Vec(RenameWidth, UInt(PhyRegIdxWidth.W))))
  for (i <- 0 until freeListSize) {
    for (j <- 0 until RenameWidth) {
      if (i + j > (freeListSize - 1)) {
        freeListVec(i)(j) := freeList(i + j - freeListSize)
      } else {
        freeListVec(i)(j) := freeList(i + j)
      }
    }
  }

  val freeListCandidates = Mux1H(headPtrOHVec(0), freeListVec)
  // Bypass same-cycle freed tags into candidate slots [freeRegCntReg, RenameWidth)
  // in parallel with the freeListVec Mux1H. The freed tags are still written into
  // freeList at [tailPtr, tailPtr + freeCount) so snapshot/redirect rollback stays exact.
  val rankWidth = log2Up((RenameWidth max commitWidth) max 2)
  val freeRegCntLow = freeRegCntReg.pad(rankWidth)(rankWidth - 1, 0)
  val phyRegCandidates = Wire(Vec(RenameWidth, UInt(PhyRegIdxWidth.W)))
  for (j <- 0 until RenameWidth) {
    val useBypass = !freeRegCntGe(j + 1)
    val bypassCandidate = if (j == 0) {
      packedFree.head
    } else {
      val needRank = j.U(rankWidth.W) - freeRegCntLow
      val bypassSel = (0 until commitWidth).map { i =>
        io.freeReq(i) && (freeRank(i) === needRank)
      }
      Mux1H(bypassSel, io.freePhyReg)
    }
    phyRegCandidates(j) := Mux(useBypass, bypassCandidate, freeListCandidates(j))
  }

  for (i <- 0 until RenameWidth) {
    io.allocatePhyReg(i) := (if (i == 0) {
                               phyRegCandidates(0)
                             } else {
                               VecInit(phyRegCandidates.take(i + 1))(PopCount(io.allocateReq.take(i)))
                             })
    XSDebug(p"req:${io.allocateReq(i)} canAllocate:${io.canAllocate} pdest:${io.allocatePhyReg(i)}\n")
  }
  val doCommit = io.commit.doCommit
  val archAlloc = io.commit.archAlloc
  val numArchAllocate = PopCount(archAlloc)
  val archHeadPtrNew  = archHeadPtr + numArchAllocate
  val archHeadPtrNext = Mux(doCommit, archHeadPtrNew, archHeadPtr)
  archHeadPtr := archHeadPtrNext

  val isWalkAlloc = io.walk && io.doAllocate
  val isNormalAlloc = io.canAllocate && io.doAllocate
  val isAllocate = isWalkAlloc || isNormalAlloc
  val numAllocate = Mux(io.walk, PopCount(io.walkReq), numRequested)
  val headPtrAllocate = Mux(lastCycleRedirect, redirectedHeadPtr, headPtr + numAllocate)
  val headPtrOHAllocate = Mux(lastCycleRedirect, redirectedHeadPtrOH, headPtrOHVec(numAllocate))

  // priority: (1) exception and flushPipe; (2) walking; (3) mis-prediction; (4) normal dequeue
  // Mask speculative headPtr/freeRegCnt updates on the cycle immediately after io.redirect
  // (prevCycleRedirect): ROB registers RAB/VTypeBuffer commits by 1 cycle, so a superseded
  // recovery's residual walk beat may still arrive here before lastCycleRedirect restores headPtr.
  val realDoAllocate = !io.redirect && !prevCycleRedirect && isAllocate
  val available = distanceBetween(tailPtrNext, headPtr)
  freeRegCnt := Mux(realDoAllocate,
    Mux(lastCycleRedirect, distanceBetween(tailPtrNext, redirectedHeadPtr), available - numAllocate),
    available)
  headPtr := Mux(realDoAllocate, headPtrAllocate, headPtr)
  headPtrOH := Mux(realDoAllocate, headPtrOHAllocate, headPtrOH)

  XSDebug(p"head:$headPtr tail:$tailPtrNext\n")

  if (checkArchFreeListFull) {
    XSError(!isFull(tailPtrNext, archHeadPtr), s"${regType}ArchFreeList should always be full\n")
  }
  XSError(
    freeRegCntReg =/= distanceBetween(tailPtr, headPtr),
    p"${regType}FreeList wrong freeRegCntReg: $freeRegCntReg vs distance ${distanceBetween(tailPtr, headPtr)}\n"
  )
  XSError(
    io.canAllocate =/= (available >= numRequested),
    p"${regType}FreeList wrong canAllocate: ${io.canAllocate} vs available $available >= numRequested $numRequested\n"
  )

  val enableFreeListCheck = false
  if (enableFreeListCheck) {
    for (i <- 0 until freeListSize) {
      for (j <- i+1 until freeListSize) {
        XSError(freeList(i) === freeList(j), s"Found same entry in free list! (i=$i j=$j)\n")
      }
    }
  }

  val normalAllocCycle = !io.redirect && !prevCycleRedirect && !io.walk && !lastCycleRedirect
  val isBypassAlloc = realDoAllocate && !io.walk && !lastCycleRedirect && freeRegCntReg < numRequested
  XSPerfAccumulate("utilization", numRequested)
  XSPerfAccumulate("allocation_blocked_cycle", !io.canAllocate)
  XSPerfAccumulate("can_alloc_wrong", normalAllocCycle && !io.canAllocate && freeRegCnt >= numRequested)
  XSPerfAccumulate("free_bypass_alloc_cycle", isBypassAlloc)
  XSPerfAccumulate("free_bypass_alloc_count", Mux(isBypassAlloc, numRequested - freeRegCntLow, 0.U))

  val perfEvents = Seq(
    ("std_freelist_1_4_valid", freeRegCntReg <  (freeListSize / 4).U                                            ),
    ("std_freelist_2_4_valid", freeRegCntReg >= (freeListSize / 4).U && freeRegCntReg < (freeListSize / 2).U    ),
    ("std_freelist_3_4_valid", freeRegCntReg >= (freeListSize / 2).U && freeRegCntReg < (freeListSize * 3 / 4).U),
    ("std_freelist_4_4_valid", freeRegCntReg >= (freeListSize * 3 / 4).U                                        )
  )

  QueuePerf(size = freeListSize, utilization = freeRegCntReg, full = freeRegCntReg === 0.U)

  generatePerfEvent()
}
