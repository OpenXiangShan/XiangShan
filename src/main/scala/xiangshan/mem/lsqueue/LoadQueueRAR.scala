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

import org.chipsalliance.cde.config._
import chisel3._
import chisel3.util._
import utility._
import xiangshan._
import xiangshan.backend.rob.RobPtr
import xiangshan.mem.Bundles._
import xiangshan.cache._

trait LoadQueueRARParameters extends HasXSParameter {
  val PAddrHashBits = 16
  val LineOffsetBits = 6

  private val LowHashBits = (PAddrHashBits - LineOffsetBits) / 2
  private val HighHashBits = PAddrHashBits - LowHashBits

  // Keep the original RAR cache-line hash for CAM queries, merges and releases.
  protected def hashLineAddress(paddr: UInt): UInt = {
    val lowHashInputs = Seq.tabulate(LowHashBits) { bit =>
      Seq(LineOffsetBits + bit, PAddrHashBits - 1 - bit)
    }
    val highHashInputs = Seq.tabulate(HighHashBits) { bit =>
      Seq.tabulate(4)(group => LineOffsetBits + bit + group * HighHashBits).filter(_ < PAddrBits)
    }
    VecInit((lowHashInputs ++ highHashInputs).map(inputs => inputs.map(bit => paddr(bit)).reduce(_ ^ _))).asUInt
  }

  def debugEn(implicit p: Parameters): Boolean = {
    val debugOpts = p(DebugOptionsKey)
    debugOpts.EnableDifftest || debugOpts.FullBasicDiff
  }
}

class LoadQueueEntryQueryBundle(implicit p: Parameters) extends XSBundle with LoadQueueRARParameters {
  val paddrHash = UInt(PAddrHashBits.W)
  val robIdx = new RobPtr
}

class LoadQueueRARWriteBundle(implicit p: Parameters) extends XSBundle with LoadQueueRARParameters {
  val robUpper = new RobPtr
  val lqUpper = new LqPtr
  val paddrHash = UInt(PAddrHashBits.W)
  val released = Bool()
}

class LoadQueueRARAllocateResult(implicit p: Parameters) extends XSBundle with LoadQueueRARParameters {
  val target = UInt(log2Ceil(LoadQueueRARSize).W)
  val robUpper = new RobPtr
  val lqUpper = new LqPtr
  val paddrHash = UInt(PAddrHashBits.W)
  val released = Bool()
}

class LoadQueueRAREntryInfo(implicit p: Parameters) extends XSBundle with LoadQueueRARParameters {
  val reserved = Bool()
  val allocated = Bool()
  val recovering = Bool()
  val robUpper = new RobPtr
  val lqUpper = new LqPtr
  val paddrHash = UInt(PAddrHashBits.W)
  val released = Bool()
  val shared = Bool()
}

class LoadQueueRAREntry(implicit p: Parameters) extends XSModule
  with LoadQueueRARParameters
  with HasCircularQueuePtrHelper {
  val io = IO(new Bundle {
    val redirect = Flipped(Valid(new Redirect))
    val ldWbPtr = Input(new LqPtr)
    val robPendingPtr = Input(new RobPtr)
    val release = Flipped(Valid(UInt(PAddrHashBits.W)))

    // Reserve a free slot in S1, before the physical address is available in S2.
    val s1Reserve = Flipped(Valid(new RobPtr))

    // Explicitly return an unused/cancelled reservation; otherwise reserved holds.
    val releaseReservation = Input(Bool())
    val canMerge = Output(Bool())

    // One write per final target, after S3/S4 cancellation and youngest-writer selection.
    val write = Flipped(Valid(new LoadQueueRARWriteBundle))

    val info = Output(new LoadQueueRAREntryInfo)
    val inserted = Output(Bool())
    val recover = Output(Bool())
    val retireByRob = Output(Bool())
  })

  // A reservation belongs to one in-flight request; only allocated entries participate in queries.
  private val reserved   = RegInit(false.B)
  private val allocated  = RegInit(false.B)

  // A redirect truncated a shared entry; use the ROB boundary for conservative retirement.
  private val recovering = RegInit(false.B)
  private val robUpper   = Reg(new RobPtr)
  private val lqUpper    = Reg(new LqPtr)
  private val paddrHash  = Reg(UInt(PAddrHashBits.W))

  // The tracked cache line has been released; NC loads also initialize this flag to true.
  private val released   = RegInit(false.B)

  // Multiple loads have been merged into this entry.
  private val shared     = Reg(Bool())

  private val write = io.write.bits
  private val writeValid = io.write.valid
  private val insert = writeValid && !allocated
  private val writeIsYounger = write.robUpper.isAfterSlot(robUpper)

  // Normal entries retire by LQ; recovering entries retire by ROB.
  // Retirement takes precedence over redirect recovery when both occur in the same cycle.
  private val flushed = robUpper.needFlush(io.redirect)
  private val retiredByLq = !isBefore(io.ldWbPtr, lqUpper) && !recovering
  private val retireByRob = robUpper.isNotAfterSlot(io.robPendingPtr) && recovering
  private val retire = allocated && (retiredByLq || retireByRob)
  private val flush = allocated && flushed && !shared
  private val recover = allocated && flushed && shared && !retire

  // Recovering entries may merge, but a target flushed or retired this cycle may not.
  io.canMerge := allocated && !flushed && !retire

  // Allocation starts at S1; writeValid or an explicit return consumes the reservation.
  when (io.s1Reserve.valid) {
    reserved := true.B
  }.elsewhen (writeValid || io.releaseReservation) {
    reserved := false.B
  }

  when (writeValid) {
    allocated := true.B
  }.elsewhen (retire || flush) {
    allocated := false.B
  }

  // A younger merged load supplies a valid LQ boundary and ends conservative ROB recovery.
  when (recover) {
    recovering := true.B
  }.elsewhen (writeValid && (!allocated || writeIsYounger) || retire || flush) {
    recovering := false.B
  }

  // Record reservation ownership first, then maintain the youngest represented ROB boundary.
  when (io.s1Reserve.valid) {
    robUpper := io.s1Reserve.bits
  }.elsewhen (recover) {
    robUpper := io.redirect.bits.robIdx
  }.elsewhen (writeValid && (!allocated || writeIsYounger)) {
    robUpper := write.robUpper
  }

  // Recovery's LQ boundary may belong to a flushed member; a younger ROB member replaces it.
  // The LQ comparison also covers distinct loads sharing the same ROB slot.
  when (writeValid && (!allocated || writeIsYounger || isAfter(write.lqUpper, lqUpper))) {
    lqUpper := write.lqUpper
  }

  // Merges preserve the address. New entries have one member; writes to live entries make them shared.
  when (insert) {
    paddrHash := write.paddrHash
  }

  when (writeValid) {
    shared := allocated
  }

  // The pipeline captures releases for in-flight requests; the entry handles live-row broadcasts.
  private val liveEntryReleaseHit = io.release.valid && allocated && !retire && !flush && paddrHash === io.release.bits
  private val markReleased = RegNext(liveEntryReleaseHit, false.B)

  // Preserve a live entry's history on merge, but discard stale marks when initializing a free slot.
  when (writeValid) {
    released := write.released || allocated && (released || markReleased)
  }.elsewhen (markReleased) {
    released := true.B
  }

  io.info.reserved := reserved
  io.info.allocated := allocated
  io.info.recovering := recovering
  io.info.robUpper := robUpper
  io.info.lqUpper := lqUpper
  io.info.paddrHash := paddrHash
  io.info.released := released
  io.info.shared := shared
  io.inserted := insert
  io.recover := recover
  io.retireByRob := retireByRob

  XSError(reserved && allocated || recovering && !allocated, "RAR: inconsistent entry allocation flags")
  XSError(recovering && !shared, "RAR: recovering entry must be shared")
  XSError(io.s1Reserve.valid && (reserved || allocated), "RAR: S1 must reserve a free slot")
  XSError(writeValid && !(reserved || io.canMerge),
    "RAR: write must initialize a reservation or merge into a live row")
  XSError(writeValid && io.releaseReservation, "RAR: target cannot write and cancel together")
  XSError(writeValid && allocated && write.paddrHash =/= paddrHash,
    "RAR: selected target changed its address while the group was in flight")
}

class LoadQueueRARAllocatePipeline(implicit p: Parameters) extends XSModule
  with LoadQueueRARParameters
  with HasDCacheParameters
  with HasCircularQueuePtrHelper {
  private val ports = 0 until LoadPipelineWidth
  private val slotWidth = log2Ceil(LoadQueueRARSize)
  private val countWidth = log2Ceil(LoadPipelineWidth + 1)

  val io = IO(new Bundle {
    val redirect = Flipped(Valid(new Redirect))
    val ldWbPtr = Input(new LqPtr)
    val s1Reserve = Flipped(Vec(LoadPipelineWidth, Valid(new LrqAlloc)))
    val req = Flipped(Vec(LoadPipelineWidth, Decoupled(new LoadNukeQueryReq)))
    val revokeLastCycle = Input(Vec(LoadPipelineWidth, Bool()))
    val revokeLastLastCycle = Input(Vec(LoadPipelineWidth, Bool()))
    val release = Flipped(Valid(new Release))
    val releaseHash = Input(UInt(PAddrHashBits.W))

    val entryInfo = Input(Vec(LoadQueueRARSize, new LoadQueueRAREntryInfo))
    val canMerge = Input(Vec(LoadQueueRARSize, Bool()))
    val queryTag = Input(Vec(LoadPipelineWidth, UInt(PAddrHashBits.W)))
    val queryMatch = Input(Vec(LoadPipelineWidth, UInt(LoadQueueRARSize.W)))

    val reserve = Output(Vec(LoadQueueRARSize, Valid(new RobPtr)))
    val releaseReservation = Output(UInt(LoadQueueRARSize.W))
    val write = Output(Vec(LoadPipelineWidth, Valid(new LoadQueueRARAllocateResult)))
    val perf = Output(new Bundle {
      val reserveCount = UInt(countWidth.W)
      val cancelCount = UInt(log2Ceil(3 * LoadPipelineWidth + 1).W)
      val commitCount = UInt(countWidth.W)
      val writeCount = UInt(countWidth.W)
      val reserveNackCount = UInt(countWidth.W)
      val s3Request = Vec(LoadPipelineWidth, Valid(UInt(PAddrHashBits.W)))
    })
  })

  val entryReserved = VecInit(io.entryInfo.map(_.reserved))
  val entryRobUpper = VecInit(io.entryInfo.map(_.robUpper))
  val freeMask = ~VecInit(io.entryInfo.map(e => e.reserved || e.allocated)).asUInt

  class RarReservationBundle extends Bundle {
    val slot = UInt(slotWidth.W)

    // Bit j means this request is older than port j; equal LQ pointers use port order.
    val older = Vec(LoadPipelineWidth, Bool())
  }

  class RarRequestBundle extends Bundle {
    val robIdx = new RobPtr
    val lqIdx = new LqPtr
    val tag = UInt(PAddrHashBits.W)
    val older = Vec(LoadPipelineWidth, Bool())

    // Retain the private slot as a fallback until commit or cancellation.
    val reservedSlot = UInt(slotWidth.W)
    val mergeTarget = Valid(UInt(slotWidth.W))
  }

  // S1 — reserve slots and compare the incoming ports' ages.
  val s1Request = io.s1Reserve
  val s1NeedsReservation = s1Request.map(r => r.valid && isAfter(r.bits.lqIdx, io.ldWbPtr) &&
    !r.bits.robIdx.needFlush(io.redirect))

  // Pack eligible ports onto free-list candidates, assigning a distinct slot to each request.
  val freeList = Module(new BitMapFreeList(LoadQueueRARSize, LoadPipelineWidth))
  freeList.io.freeBitmap := freeMask
  val s1Rank = Wire(Vec(LoadPipelineWidth, UInt(log2Up(LoadPipelineWidth).W)))
  val s1PipeOut = Wire(Vec(LoadPipelineWidth, Valid(new RarReservationBundle)))
  for (port <- ports) {
    s1Rank(port) := PopCount(s1NeedsReservation.take(port))
    s1PipeOut(port).valid := s1NeedsReservation(port) && freeList.io.canAllocate(s1Rank(port))
    s1PipeOut(port).bits.slot := freeList.io.allocateSlot(s1Rank(port))
    for (j <- ports) {
      val a = s1Request(port).bits
      val b = s1Request(j).bits
      // LQ allocation follows program order; equal pointers use a stable port tie-break.
      s1PipeOut(port).bits.older(j) := isBefore(a.lqIdx, b.lqIdx) ||
        (a.lqIdx === b.lqIdx && (port < j).B)
    }
  }

  // Decode each granted slot once to route reservation ownership to its entry.
  val s1Granted = VecInit(s1PipeOut.map(_.valid))
  val s1AllocateOH = s1PipeOut.map(r => Mux(r.valid, UIntToOH(r.bits.slot, LoadQueueRARSize), 0.U))
  freeList.io.allocateCount := PopCount(s1Granted)
  for (i <- 0 until LoadQueueRARSize) {
    val allocationPorts = VecInit(ports.map(port => s1AllocateOH(port)(i)))
    io.reserve(i).valid := allocationPorts.asUInt.orR
    io.reserve(i).bits := Mux1H(allocationPorts, s1Request.map(_.bits.robIdx))
  }

  // S2 — each request keeps its reservation and selects only an existing CAM row.
  val s2Reservation = VecInit(s1PipeOut.map(r => RegNextWithEnable(r)))
  val s2PipeOut = Wire(Vec(LoadPipelineWidth, Valid(new RarRequestBundle)))
  val s2Request = io.req
  val s2Tag = io.queryTag

  // Recheck LQ progress and redirects since S1 before accepting the reserved request.
  val s2NeedsEnter = s2Request.map(r => r.valid && isAfter(r.bits.lqIdx, io.ldWbPtr) &&
    !r.bits.robIdx.needFlush(io.redirect))
  val s2Accepted = VecInit(ports.map(port => s2NeedsEnter(port) && s2Reservation(port).valid))
  val mergeable = io.canMerge

  // An invalidating release in S1 already updates coherence at this load's S0.
  // Start capture in S2, using the full line address and valid data for this initial match.
  val s2Released = VecInit(s2Request.map { request =>
    val s2ReleaseHit = io.release.valid && request.bits.dataValid &&
      request.bits.paddr(PAddrBits - 1, DCacheLineOffset) === io.release.bits.paddr(PAddrBits - 1, DCacheLineOffset)
    request.bits.nc || s2ReleaseHit
  })

  for (port <- ports) {
    val request = s2Request(port)
    val reservation = s2Reservation(port)
    val pipeOut = s2PipeOut(port)

    // A request needing an entry must have a reservation, even when an existing row matches.
    request.ready := !s2NeedsEnter(port) || reservation.valid

    // Reuse the query CAM result; same-cycle misses do not merge with one another.
    val existingMatch = io.queryMatch(port) & mergeable.asUInt
    pipeOut.valid := s2Accepted(port)
    pipeOut.bits.reservedSlot := reservation.bits.slot
    pipeOut.bits.mergeTarget.valid := existingMatch.orR
    pipeOut.bits.mergeTarget.bits := PriorityEncoder(existingMatch)
    pipeOut.bits.robIdx := request.bits.robIdx
    pipeOut.bits.lqIdx := request.bits.lqIdx
    pipeOut.bits.tag := s2Tag(port)
    pipeOut.bits.older := reservation.bits.older

    XSError(s2Accepted(port) && (!entryReserved(reservation.bits.slot) ||
      !entryRobUpper(reservation.bits.slot).isSameSlot(request.bits.robIdx)),
      "RAR: S2 request does not own its S1 reservation")
  }

  // A missing, flushed or completed S2 request no longer needs its S1 reservation.
  val s2ReturnedMask = ports.map(port => Mux(s2Reservation(port).valid && !s2Accepted(port),
    UIntToOH(s2Reservation(port).bits.slot, LoadQueueRARSize), 0.U)).reduce(_ | _)

  // S3 — filter revokes and carry surviving requests to S4.
  val s3PipeIn = VecInit(s2PipeOut.map(r => RegNextWithEnable(r)))
  val s3PipeOut = Wire(Vec(LoadPipelineWidth, Valid(new RarRequestBundle)))

  // Accumulate this request's release history; S3/S4 matches use the line hash.
  val s3ReleasedFromS2 = RegNext(s2Released)
  val s3Released = VecInit(ports.map { port =>
    val s3ReleaseHit = io.release.valid && s3PipeIn(port).bits.tag === io.releaseHash
    s3ReleasedFromS2(port) || s3ReleaseHit
  })

  val s3Survives = VecInit(ports.map { port =>
    val request = s3PipeIn(port)
    request.valid && !io.revokeLastCycle(port) &&
      !request.bits.robIdx.needFlush(io.redirect) && isAfter(request.bits.lqIdx, io.ldWbPtr)
  })
  for (port <- ports) {
    s3PipeOut(port).valid := s3Survives(port)
    s3PipeOut(port).bits := s3PipeIn(port).bits
  }

  // Cancelled requests return their own slots without affecting other ports.
  val s3CancelledMask = ports.map(port => Mux(s3PipeIn(port).valid && !s3Survives(port),
    UIntToOH(s3PipeIn(port).bits.reservedSlot, LoadQueueRARSize), 0.U)).reduce(_ | _)

  // S4 — filter late revokes, recheck each target, then reduce surviving writers per target.
  val s4PipeIn = VecInit(s3PipeOut.map(r => RegNextWithEnable(r)))
  val s4PipeOut = Wire(Vec(LoadPipelineWidth, Valid(new LoadQueueRARAllocateResult)))
  val s4ReleasedFromS2S3 = RegNext(s3Released)

  val s4Survives = VecInit(ports.map { port =>
    val request = s4PipeIn(port)
    request.valid && !io.revokeLastLastCycle(port) &&
      !request.bits.robIdx.needFlush(io.redirect) && isAfter(request.bits.lqIdx, io.ldWbPtr)
  })

  // The saved target may have retired or been flushed since S2; fall back to the private slot.
  val s4Merge = VecInit(ports.map(port => s4Survives(port) && s4PipeIn(port).bits.mergeTarget.valid &&
    mergeable(s4PipeIn(port).bits.mergeTarget.bits)))
  val s4Target = VecInit(ports.map(port => Mux(s4Merge(port),
    s4PipeIn(port).bits.mergeTarget.bits, s4PipeIn(port).bits.reservedSlot)))

  for (port <- ports) {
    val request = s4PipeIn(port).bits

    // Only requests targeting an existing entry can share a final target.
    // Select its youngest surviving writer using the age comparisons saved in S1.
    val sameTargetMask = VecInit(ports.map(i => s4Survives(i) && s4Target(i) === s4Target(port))).asUInt
    val youngest = s4Survives(port) && !(request.older.asUInt & sameTargetMask).orR
    s4PipeOut(port).valid := youngest
    s4PipeOut(port).bits.target := s4Target(port)
    s4PipeOut(port).bits.robUpper := request.robIdx
    s4PipeOut(port).bits.lqUpper := request.lqIdx
    s4PipeOut(port).bits.paddrHash := request.tag

    // All surviving writers contribute release history, including those not selected to write.
    // Their tags agree, so the selected writer's S4 match also covers its peers.
    val s4ReleaseHit = io.release.valid && request.tag === io.releaseHash
    s4PipeOut(port).bits.released := (sameTargetMask & s4ReleasedFromS2S3.asUInt).orR || s4ReleaseHit

    XSError(s4Survives(port) && VecInit(ports.map(i => sameTargetMask(i) &&
      s4PipeIn(i).bits.tag =/= request.tag)).asUInt.orR, "RAR: writers to one target must have the same address")
    XSError(s4Survives(port) && PopCount(VecInit(ports.map(i => s4PipeOut(i).valid &&
      s4Target(i) === s4Target(port)))) =/= 1.U, "RAR: each surviving request must have one target writer")
  }

  // Every merged request returns its own reservation, including non-selected writers.
  val s4ReturnedMask = ports.map(port => Mux(s4PipeIn(port).valid && (!s4Survives(port) || s4Merge(port)),
    UIntToOH(s4PipeIn(port).bits.reservedSlot, LoadQueueRARSize), 0.U)).reduce(_ | _)

  // Combine reservation returns from the batches currently in S2/S3/S4.
  val returnedReservationMask = s2ReturnedMask | s3CancelledMask | s4ReturnedMask
  io.releaseReservation := returnedReservationMask
  io.write := s4PipeOut

  // Count surviving requests separately from physical writes after target reduction.
  io.perf.reserveCount := PopCount(s1Granted)
  io.perf.cancelCount := PopCount(s2Reservation.map(_.valid)) - PopCount(s2Accepted) +&
    (PopCount(s3PipeIn.map(_.valid)) - PopCount(s3Survives)) +&
    (PopCount(s4PipeIn.map(_.valid)) - PopCount(s4Survives))
  io.perf.commitCount := PopCount(s4Survives)
  io.perf.writeCount := PopCount(s4PipeOut.map(_.valid))
  io.perf.reserveNackCount := PopCount(s2NeedsEnter) - PopCount(s2Accepted)
  for (port <- ports) {
    io.perf.s3Request(port).valid := s3Survives(port)
    io.perf.s3Request(port).bits := s3PipeIn(port).bits.tag
  }
}

class LoadQueueRARQuery(implicit p: Parameters) extends XSModule with LoadQueueRARParameters {
  val io = IO(new Bundle {
    val req = Flipped(Vec(LoadPipelineWidth, Valid(new LoadQueueEntryQueryBundle)))
    val entryInfo = Input(Vec(LoadQueueRARSize, new LoadQueueRAREntryInfo))
    val matches = Output(Vec(LoadPipelineWidth, UInt(LoadQueueRARSize.W)))
    val resp = Output(Vec(LoadPipelineWidth, Valid(new LoadNukeQueryResp)))
  })

  // shortcut: NC requests in S3/S4 are not checked.
  for (port <- 0 until LoadPipelineWidth) {
    val request = io.req(port)

    // The allocation pipeline reuses these comparisons to select an existing row.
    val tableMatch = VecInit(io.entryInfo.map(_.paddrHash === request.bits.paddrHash))
    val tableViolation = VecInit(io.entryInfo.zip(tableMatch).map { case (entry, matched) =>
      matched && entry.allocated && entry.released && entry.robUpper.isAfterSlot(request.bits.robIdx)
    })

    // Register per-entry S2 results before reducing them into the S3 response.
    val s2QueryResult = Wire(Valid(UInt(LoadQueueRARSize.W)))
    s2QueryResult.valid := request.valid
    s2QueryResult.bits := tableViolation.asUInt
    val s3QueryResult = RegNextWithEnable(s2QueryResult)

    io.matches(port) := tableMatch.asUInt
    io.resp(port).valid := s3QueryResult.valid
    io.resp(port).bits.nuke := ParallelORR(s3QueryResult.bits)
  }
}

class LoadQueueRAR(implicit p: Parameters) extends XSModule
  with LoadQueueRARParameters
  with HasDCacheParameters
  with HasPerfEvents
{
  val io = IO(new Bundle() {
    // Redirect control.
    val redirect = Flipped(Valid(new Redirect))

    // S1 reservations, S2 violation queries and delayed revokes.
    val query = Vec(LoadPipelineWidth, Flipped(new LoadRARNukeQuery()))

    // Cache-line release broadcasts.
    val release = Flipped(Valid(new Release))

    // Retirement boundaries.
    val ldWbPtr = Input(new LqPtr)
    val robPendingPtr = Input(new RobPtr)

    // Queue occupancy.
    val lqFull = Output(Bool())

    val validCount = Output(UInt(log2Ceil(LoadQueueRARSize + 1).W))
  })

  println("LoadQueueRAR: size: " + LoadQueueRARSize)

  val entries = (0 until LoadQueueRARSize).map(_ => Module(new LoadQueueRAREntry))
  val entryReserved = VecInit(entries.map(_.io.info.reserved))
  val entryAllocated = VecInit(entries.map(_.io.info.allocated))
  val entryRecovering = VecInit(entries.map(_.io.info.recovering))
  val entryRobUpper = VecInit(entries.map(_.io.info.robUpper))
  val entryLqUpper = VecInit(entries.map(_.io.info.lqUpper))
  val entryPaddrHash = VecInit(entries.map(_.io.info.paddrHash))
  val entryReleased = VecInit(entries.map(_.io.info.released))
  val entryShared = VecInit(entries.map(_.io.info.shared))
  val freeMask = ~(entryReserved.asUInt | entryAllocated.asUInt)

  // Keep the per-entry snapshot visible at the queue level in waveforms.
  if (debugEn) {
    dontTouch(entryReserved)
    dontTouch(entryAllocated)
    dontTouch(entryRecovering)
    dontTouch(entryRobUpper)
    dontTouch(entryLqUpper)
    dontTouch(entryPaddrHash)
    dontTouch(entryReleased)
    dontTouch(entryShared)
  }

  val allocatePipeline = Module(new LoadQueueRARAllocatePipeline)
  val query = Module(new LoadQueueRARQuery)
  val entryInfo = VecInit(entries.map(_.io.info))

  // Share address hashes between violation queries, merge selection and release matching.
  val queryTag = VecInit(io.query.map(q => hashLineAddress(q.req.bits.paddr)))
  val releasePaddrHash = hashLineAddress(io.release.bits.paddr)

  // Decode each final target once; the pipeline guarantees at most one writer per entry.
  val writeData = Wire(Vec(LoadPipelineWidth, new LoadQueueRARWriteBundle))
  val writeOH = allocatePipeline.io.write.map(w => Mux(w.valid,
    UIntToOH(w.bits.target, LoadQueueRARSize), 0.U))

  allocatePipeline.io.redirect := io.redirect
  allocatePipeline.io.ldWbPtr := io.ldWbPtr
  allocatePipeline.io.entryInfo := entryInfo
  allocatePipeline.io.canMerge := VecInit(entries.map(_.io.canMerge))
  allocatePipeline.io.release := io.release
  allocatePipeline.io.releaseHash := releasePaddrHash
  allocatePipeline.io.queryTag := queryTag
  allocatePipeline.io.queryMatch := query.io.matches
  query.io.entryInfo := entryInfo

  for (port <- 0 until LoadPipelineWidth) {
    allocatePipeline.io.s1Reserve(port) := io.query(port).s1Reserve
    allocatePipeline.io.req(port) <> io.query(port).req
    allocatePipeline.io.revokeLastCycle(port) := io.query(port).revokeLastCycle
    allocatePipeline.io.revokeLastLastCycle(port) := io.query(port).revokeLastLastCycle

    query.io.req(port).valid := io.query(port).req.valid
    query.io.req(port).bits.paddrHash := queryTag(port)
    query.io.req(port).bits.robIdx := io.query(port).req.bits.robIdx
    io.query(port).resp := query.io.resp(port)

    val write = allocatePipeline.io.write(port)
    writeData(port).robUpper := write.bits.robUpper
    writeData(port).lqUpper := write.bits.lqUpper
    writeData(port).paddrHash := write.bits.paddrHash
    writeData(port).released := write.bits.released
  }

  // Route reservation ownership, explicit returns and final writes independently.
  for ((entry, i) <- entries.zipWithIndex) {
    entry.io.redirect := io.redirect
    entry.io.ldWbPtr := io.ldWbPtr
    entry.io.robPendingPtr := io.robPendingPtr
    entry.io.release.valid := io.release.valid
    entry.io.release.bits := releasePaddrHash

    entry.io.s1Reserve := allocatePipeline.io.reserve(i)
    entry.io.releaseReservation := allocatePipeline.io.releaseReservation(i)

    val writingGroups = VecInit(writeOH.map(_(i)))
    entry.io.write.valid := writingGroups.asUInt.orR
    entry.io.write.bits := Mux1H(writingGroups, writeData)

    XSError(PopCount(writingGroups) > 1.U, "RAR: multiple writers remained for the same target")
  }

  val allocatedCount = PopCount(entryAllocated)
  val freeCount = PopCount(freeMask)
  io.lqFull := freeCount < (2 * LoadPipelineWidth).U
  io.validCount := allocatedCount

  val queryFireCount = PopCount(io.query.map(_.req.fire))
  val ldLdViolationCount = PopCount(io.query.map(q => q.resp.valid && q.resp.bits.nuke))
  val insertCount = PopCount(entries.map(_.io.inserted))
  val commitCount = allocatePipeline.io.perf.commitCount
  val writerCount = allocatePipeline.io.perf.writeCount

  QueuePerf(LoadQueueRARSize, allocatedCount, allocatedCount > (LoadQueueRARSize - LoadPipelineWidth).U)
  XSPerfAccumulate("enq", queryFireCount)
  XSPerfAccumulate("ld_ld_violation", ldLdViolationCount)
  XSPerfAccumulate("reserve", allocatePipeline.io.perf.reserveCount)
  XSPerfAccumulate("cancel", allocatePipeline.io.perf.cancelCount)
  XSPerfAccumulate("insert", insertCount)
  XSPerfAccumulate("merge_existing", writerCount - insertCount)
  XSPerfAccumulate("merge_peer", commitCount - writerCount)
  XSPerfAccumulate("merge_saved_high", Mux(freeCount <= (LoadQueueRARSize / 4).U, commitCount - insertCount, 0.U))
  XSPerfAccumulate("reserve_nack", allocatePipeline.io.perf.reserveNackCount)
  XSPerfAccumulate("pending_release_hit", PopCount(allocatePipeline.io.perf.s3Request.map(r =>
    r.valid && io.release.valid && r.bits === releasePaddrHash)))
  XSPerfAccumulate("merged_redirect", PopCount(entries.map(_.io.recover)))
  XSPerfAccumulate("retire_by_rob", PopCount(entries.map(_.io.retireByRob)))

  val perfEvents: Seq[(String, UInt)] = Seq(
    ("enq", queryFireCount),
    ("ld_ld_violation", ldLdViolationCount)
  )
  generatePerfEvent()
}
