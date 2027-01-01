// Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.frontend.icache

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.CircularQueuePtr
import utility.HasCircularQueuePtrHelper
import utility.XSError
import utility.XSPerfAccumulate
import utility.XSPerfHistogram
import utility.XSPerfSeqAccumulate

class ICacheWayLookup(implicit p: Parameters) extends ICacheModule
    with ICacheMissUpdateHelper
    with HasCircularQueuePtrHelper {

  class ICacheWayLookupIO(implicit p: Parameters) extends ICacheBundle {
    val flush:        Bool         = Input(Bool())

    val toMainPipe:   DecoupledIO[WayLookupToMainPipeBundle] = DecoupledIO(new WayLookupToMainPipeBundle)
    val fromMainPipe: MainPipeToWayLookupBundle              = Input(new MainPipeToWayLookupBundle)

    val write: Vec[DecoupledIO[WayLookupWriteBundle]] = Vec(FetchPorts, Flipped(DecoupledIO(new WayLookupWriteBundle)))

    val update: Valid[MissRespBundle] = Flipped(ValidIO(new MissRespBundle))

    val perf: WayLookupPerfInfo = Output(new WayLookupPerfInfo)
  }

  val io: ICacheWayLookupIO = IO(new ICacheWayLookupIO)

  class ICacheWayLookupPtr extends CircularQueuePtr[ICacheWayLookupPtr](PrefetchDepth)
  private object ICacheWayLookupPtr {
    def apply(f: Bool, v: UInt): ICacheWayLookupPtr = {
      val ptr = Wire(new ICacheWayLookupPtr)
      ptr.flag  := f
      ptr.value := v
      ptr
    }
  }

  private val entries  = RegInit(VecInit(Seq.fill(PrefetchDepth)(0.U.asTypeOf(new WayLookupEntry))))
  private val readPtr  = RegInit(ICacheWayLookupPtr(false.B, 0.U))
  private val writePtr = RegInit(ICacheWayLookupPtr(false.B, 0.U))

  private val empty = readPtr === writePtr

  private val numValidEntries = distanceBetween(writePtr, readPtr)
  private val numFreeEntries  = PrefetchDepth.U - numValidEntries

  // A write can only target free slots. A late BP3 cancellation only
  // needs to suppress the pointer and exception updates for this group.
  private val enqueue = io.write.head.fire && !io.write.head.bits.cancel
  when(io.flush) {
    writePtr.value := 0.U
    writePtr.flag  := false.B
  }.elsewhen(enqueue) {
    // FetchPorts must be 1 or 2, and last.fire is depend on head.fire
    val enqCnt = Mux(io.write.last.fire, FetchPorts.U, 1.U)
    writePtr := writePtr + enqCnt
  }

  when(io.flush) {
    readPtr.value := 0.U
    readPtr.flag  := false.B
  }.elsewhen(io.toMainPipe.fire) {
    val deqCnt = Mux(io.fromMainPipe.realTwoFetchValid, 2.U, 1.U)
    readPtr := readPtr + deqCnt
  }

  // we can store only the first exception encountered, as exceptions must trigger a redirection (and thus a flush)
  private val exceptionEntry = RegInit(0.U.asTypeOf(Valid(new WayLookupExceptionEntry)))
  private val exceptionPtr   = RegInit(ICacheWayLookupPtr(false.B, 0.U))

  when(io.flush) {
    exceptionEntry.valid := false.B
  }

  /* *** update *** */
  private val entryUpdate = VecInit(entries.map { entry =>
    (0 until PortNumber).map { i =>
      val (updated, newInfo) = updateMetaInfo(
        io.update,
        entry.vSetIdx(i),
        entry.pTag,
        entry.getMetaInfo(i)
      )
      when(updated) {
        entry.updateMetaInfo(i, newInfo)
      }
      updated
    }.reduce(_ || _)
  })
  // if the entry is being updated, we should not read it (i.e. read.valid should be false)
  private val updateStall = VecInit((0 until MaxFetchReqNum).map(i => entryUpdate((readPtr + i.U).value)))

  /* *** read *** */
  private val canDeq    = !empty && !updateStall(0)
  private val canDeqTwo = numValidEntries > 1.U && !updateStall(0) && !updateStall(1)

  private val fetchReqEntry = VecInit((0 until MaxFetchReqNum).map(i => entries((readPtr + i.U).value)))
  private val fetchReqExceptionEntry = VecInit((0 until MaxFetchReqNum).map { i =>
    Mux(
      exceptionEntry.valid && exceptionPtr === (readPtr + i.U),
      exceptionEntry.bits,
      0.U.asTypeOf(new WayLookupExceptionEntry)
    )
  })

  io.toMainPipe.valid := canDeq && !io.flush
  io.toMainPipe.bits.wayLookupInfo.zipWithIndex.foreach { case (info, i) =>
    info.valid               := (if (i == 0) true.B else canDeqTwo)
    info.bits.entry          := fetchReqEntry(i)
    info.bits.exceptionEntry := fetchReqExceptionEntry(i)
  }

  /**
    ******************************************************************************
    * write
    ******************************************************************************
    */
  // stall write if there is an exceptions to save power (i.e. wait for flush)
  // this will stall the prefetch pipe
  // also we disallow only 1 ready, to simplify PrefetchPipe
  io.write.foreach(_.ready := numFreeEntries >= FetchPorts.U && !exceptionEntry.valid)
  when(io.write.head.fire) {
    entries(writePtr.value) := io.write.head.bits.entry
    if (FetchPorts > 1) {
      when(io.write.last.fire) {
        entries(writePtr.value + 1.U) := io.write.last.bits.entry
      }
    }
    // ftq/prefetchPipe ensure fetch blocks has the same exception, here we can consider only .head
    when(!io.write.head.bits.cancel && io.write.head.bits.itlbException.hasException) {
      exceptionEntry.valid := true.B
      exceptionEntry.bits  := io.write.head.bits.exceptionEntry
      exceptionPtr         := writePtr
    }
  }
  // the second port (if FetchPorts == 2) must fire together with the first port
  XSError(io.write.last.fire && !io.write.head.fire, "2-prefetch port fire without first port fire")

  /* *** perf *** */
  // tell ICache top if queue is empty
  io.perf.empty := empty

  // perf counter
  // occupancy
  XSPerfHistogram(
    "occupiedEntryCnt",
    distanceBetween(writePtr, readPtr),
    true.B,
    0,
    PrefetchDepth
  )
  XSPerfAccumulate("write", enqueue)
  XSPerfAccumulate("empty_when_write", empty && enqueue)
  // exception stall cycles
  XSPerfAccumulate("waitingForExceptionRead", exceptionEntry.valid && !empty)
  XSPerfAccumulate("waitingForExceptionFlush", exceptionEntry.valid && empty)
}
