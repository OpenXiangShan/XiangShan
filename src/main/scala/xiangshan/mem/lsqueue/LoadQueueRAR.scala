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

  // Compare the incoming request with the selected live entry in S4.
  val robIsYounger = Bool()
  val lqIsYounger = Bool()
}

class LoadQueueRARAllocateResult(implicit p: Parameters) extends XSBundle with LoadQueueRARParameters {
  // Zero means no write; otherwise the one-hot value selects one row.
  val targetOH = UInt(LoadQueueRARSize.W)
  val data = new LoadQueueRARWriteBundle
}

class LoadQueueRAREntryInfo(implicit p: Parameters) extends XSBundle with LoadQueueRARParameters {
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

    val canMerge = Output(Bool())

    // The parent selects one port with the entry's target one-hot before this interface.
    val write = Flipped(Valid(new LoadQueueRARWriteBundle))

    val info = Output(new LoadQueueRAREntryInfo)
    val recoverEntry = Output(Bool())
    val retireByRob = Output(Bool())
  })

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
  private val isInsert = writeValid && !allocated

  // Normal entries retire by LQ; recovering entries retire by ROB.
  // Retirement takes precedence over redirect recovery when both occur in the same cycle.
  private val robUpperFlushed = robUpper.needFlush(io.redirect)
  private val retireByLq = !isBefore(io.ldWbPtr, lqUpper) && !recovering
  private val retireByRob = robUpper.isNotAfterSlot(io.robPendingPtr) && recovering
  private val retireEntry = allocated && (retireByLq || retireByRob)
  // A flushed single-member entry has no surviving load to track, so it can be freed immediately.
  private val discardEntry = allocated && robUpperFlushed && !shared
  // A flushed shared entry may still represent an older surviving member. Keep it allocated,
  // replace its ROB boundary with the redirect boundary, and retire it conservatively by ROB.
  private val recoverEntry = allocated && robUpperFlushed && shared && !retireEntry

  // Recovering entries may merge, but a target flushed or retired this cycle may not.
  io.canMerge := allocated && !robUpperFlushed && !retireEntry

  when (writeValid) {
    allocated := true.B
  }.elsewhen (retireEntry || discardEntry) {
    allocated := false.B
  }

  // A younger merged load supplies a valid LQ boundary and ends conservative ROB recovery.
  when (recoverEntry) {
    recovering := true.B
  }.elsewhen (writeValid && (!allocated || write.robIsYounger) || retireEntry || discardEntry) {
    recovering := false.B
  }

  // Track the youngest represented load or the redirect boundary during recovery.
  when (recoverEntry) {
    robUpper := io.redirect.bits.robIdx
  }.elsewhen (writeValid && (!allocated || write.robIsYounger)) {
    robUpper := write.robUpper
  }

  // Recovery's LQ boundary may belong to a flushed member; a younger ROB member replaces it.
  // The LQ comparison also covers distinct loads sharing the same ROB slot.
  when (writeValid && (!allocated || write.robIsYounger || write.lqIsYounger)) {
    lqUpper := write.lqUpper
  }

  // Merges preserve the address. New entries have one member; writes to live entries make them shared.
  when (isInsert) {
    paddrHash := write.paddrHash
  }

  when (writeValid) {
    shared := allocated
  }

  // The pipeline captures releases for in-flight requests; the entry handles live-row broadcasts.
  private val liveEntryReleaseHit =
    io.release.valid && allocated && !retireEntry && !discardEntry && paddrHash === io.release.bits
  private val markReleased = RegNext(liveEntryReleaseHit, false.B)

  // Preserve a live entry's history on merge, but discard stale marks when initializing a free slot.
  when (writeValid) {
    released := write.released || allocated && (released || markReleased)
  }.elsewhen (markReleased) {
    released := true.B
  }

  io.info.allocated := allocated
  io.info.recovering := recovering
  io.info.robUpper := robUpper
  io.info.lqUpper := lqUpper
  io.info.paddrHash := paddrHash
  io.info.released := released
  io.info.shared := shared
  io.recoverEntry := recoverEntry
  io.retireByRob := retireByRob

  XSError(recovering && !(allocated && shared), "RAR: recovering entry must be allocated and shared")
  XSError(writeValid && allocated && write.paddrHash =/= paddrHash,
    "RAR: selected target changed its address while the request was in flight")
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
    val s1Reserve = Flipped(Vec(LoadPipelineWidth, Valid(new RarReserveReq)))
    val req = Flipped(Vec(LoadPipelineWidth, Decoupled(new LoadNukeQueryReq)))
    val revokeLastCycle = Input(Vec(LoadPipelineWidth, Bool()))
    val revokeLastLastCycle = Input(Vec(LoadPipelineWidth, Bool()))
    val release = Flipped(Valid(new Release))
    val releasePaddrHash = Input(UInt(PAddrHashBits.W))

    val allocated = Input(UInt(LoadQueueRARSize.W))
    val canMerge = Input(Vec(LoadQueueRARSize, Bool()))
    val entryRobUpper = Input(Vec(LoadQueueRARSize, new RobPtr))
    val entryLqUpper = Input(Vec(LoadQueueRARSize, new LqPtr))
    val queryPaddrHash = Input(Vec(LoadPipelineWidth, UInt(PAddrHashBits.W)))
    val queryMatch = Input(Vec(LoadPipelineWidth, UInt(LoadQueueRARSize.W)))

    val reserved = Output(UInt(LoadQueueRARSize.W))
    val freeMask = Output(UInt(LoadQueueRARSize.W))
    val write = Output(Vec(LoadPipelineWidth, new LoadQueueRARAllocateResult))
    val perf = Output(new Bundle {
      val reserveCount = UInt(countWidth.W)
      val cancelCount = UInt(log2Ceil(3 * LoadPipelineWidth + 1).W)
      // Surviving S4 requests, before same-target requests reduce to one physical write.
      val commitCount = UInt(countWidth.W)
      val writeCount = UInt(countWidth.W)
      val reserveNackCount = UInt(countWidth.W)
      val insertCount = UInt(countWidth.W)
      val pendingReleaseHitCount = UInt(countWidth.W)
    })
  })

  // Each in-flight request owns one private slot until cancellation or the end of S4.
  val reserved = RegInit(0.U(LoadQueueRARSize.W))
  io.reserved := reserved
  io.freeMask := ~(reserved | io.allocated)

  class RarReservationBundle extends Bundle {
    val reservedSlot = UInt(slotWidth.W)

    // Bit j means port j is younger than this request. Equal LQ pointers use port order.
    val youngerMask = Vec(LoadPipelineWidth, Bool())
  }

  class RarRequestBundle extends Bundle {
    val robIdx = new RobPtr
    val lqIdx = new LqPtr
    val paddrHash = UInt(PAddrHashBits.W)
    val released = Bool()
    val youngerMask = Vec(LoadPipelineWidth, Bool())

    // Retain the private slot as a fallback until commit or cancellation.
    val reservedSlot = UInt(slotWidth.W)
    // S2 keeps the complete match bitmap. S3 reduces it to one-hot and registers it for S4.
    val mergeMask = UInt(LoadQueueRARSize.W)
  }

  private def survives(request: Valid[RarRequestBundle], revoke: Bool): Bool =
    request.valid && !revoke && !request.bits.robIdx.needFlush(io.redirect) &&
      isAfter(request.bits.lqIdx, io.ldWbPtr)

  private def reservationMask(slots: Seq[UInt], selected: Seq[Bool]): UInt =
    ports.map(port => Mux(selected(port), UIntToOH(slots(port), LoadQueueRARSize), 0.U)).reduce(_ | _)

  // S1 — LoadUnit already excludes requests killed by this cycle's redirect.
  val s1NeedsReservation = io.s1Reserve.map(r => r.valid && isAfter(r.bits.lqIdx, io.ldWbPtr))

  // Pack eligible ports onto free-list candidates, assigning a distinct slot to each request.
  val freeList = Module(new BitMapFreeList(LoadQueueRARSize, LoadPipelineWidth))
  freeList.io.freeBitmap := io.freeMask
  val s1Rank = Wire(Vec(LoadPipelineWidth, UInt(log2Up(LoadPipelineWidth).W)))
  val s1PipeOut = Wire(Vec(LoadPipelineWidth, Valid(new RarReservationBundle)))
  for (port <- ports) {
    s1Rank(port) := PopCount(s1NeedsReservation.take(port))
    s1PipeOut(port).valid := s1NeedsReservation(port) && freeList.io.canAllocate(s1Rank(port))
    s1PipeOut(port).bits.reservedSlot := freeList.io.allocateSlot(s1Rank(port))
    for (j <- ports) {
      val a = io.s1Reserve(port).bits
      val b = io.s1Reserve(j).bits
      // LQ allocation follows program order; equal pointers use a stable port tie-break.
      s1PipeOut(port).bits.youngerMask(j) := isBefore(a.lqIdx, b.lqIdx) ||
        (a.lqIdx === b.lqIdx && (port < j).B)
    }
  }

  val s1Granted = VecInit(s1PipeOut.map(_.valid))
  val s1ReserveMask = reservationMask(s1PipeOut.map(_.bits.reservedSlot), s1Granted)
  freeList.io.allocateCount := PopCount(s1Granted)

  // S2 — each request keeps its reservation and selects only an existing CAM row.
  val s2Reservation = VecInit(s1PipeOut.map(r => RegNextWithEnable(r)))
  val s2PipeOut = Wire(Vec(LoadPipelineWidth, Valid(new RarRequestBundle)))
  val s2Request = io.req
  // Recheck LQ progress and redirects since S1 before accepting the reserved request.
  val s2NeedsEnter = s2Request.map(r => r.valid && isAfter(r.bits.lqIdx, io.ldWbPtr) &&
    !r.bits.robIdx.needFlush(io.redirect))
  // This denotes requests entering RAR tracking, not Decoupled fire by itself.
  val s2Accepted = VecInit(ports.map(port => s2NeedsEnter(port) && s2Reservation(port).valid))
  val mergeable = io.canMerge

  // An invalidating release in S1 already updates coherence at this load's S0.
  // Start capture in S2, using the full line address and valid data for this initial match.
  val s2ReleaseHit = VecInit(s2Request.map { request =>
    request.bits.dataValid && io.release.valid &&
      request.bits.paddr(PAddrBits - 1, DCacheLineOffset) === io.release.bits.paddr(PAddrBits - 1, DCacheLineOffset)
  })

  for (port <- ports) {
    val request = s2Request(port)
    val reservation = s2Reservation(port)
    val pipeOut = s2PipeOut(port)

    // A request needing an entry must have a reservation, even when an existing row matches.
    request.ready := !s2NeedsEnter(port) || reservation.valid

    // Reuse the query CAM result; same-cycle misses do not merge with one another.
    // Keep the full bitmap through S2 so the candidate encoder is not on this register path.
    val existingMatch = io.queryMatch(port) & mergeable.asUInt
    pipeOut.valid := s2Accepted(port)
    pipeOut.bits.reservedSlot := reservation.bits.reservedSlot
    pipeOut.bits.mergeMask := existingMatch
    pipeOut.bits.robIdx := request.bits.robIdx
    pipeOut.bits.lqIdx := request.bits.lqIdx
    pipeOut.bits.paddrHash := io.queryPaddrHash(port)
    pipeOut.bits.released := request.bits.nc || s2ReleaseHit(port)
    pipeOut.bits.youngerMask := reservation.bits.youngerMask

    // Only the assertion needs the identity of the request that received this port's grant.
    val owner = RegEnable(io.s1Reserve(port).bits, s1Granted(port))
    XSError(s2Accepted(port) && (!reserved(reservation.bits.reservedSlot) ||
      !owner.robIdx.isSameSlot(request.bits.robIdx) || owner.lqIdx =/= request.bits.lqIdx),
      "RAR: S2 request does not own its S1 reservation")
  }

  // A missing, flushed or completed S2 request no longer needs its S1 reservation.
  val s2Cancelled = ports.map(port => s2Reservation(port).valid && !s2Accepted(port))
  val s2ReturnedMask = reservationMask(s2Reservation.map(_.bits.reservedSlot), s2Cancelled)

  // S3 — filter revokes and carry surviving requests to S4.
  val s3PipeIn = VecInit(s2PipeOut.map(r => RegNextWithEnable(r)))
  val s3PipeOut = Wire(Vec(LoadPipelineWidth, Valid(new RarRequestBundle)))

  // Accumulate this request's release history; S3/S4 matches use the line hash.
  val s3ReleaseHit = s3PipeIn.map(r => io.release.valid && r.bits.paddrHash === io.releasePaddrHash)

  val s3Survives = VecInit(ports.map(port => survives(s3PipeIn(port), io.revokeLastCycle(port))))
  for (port <- ports) {
    val mask = s3PipeIn(port).bits.mergeMask
    s3PipeOut(port).valid := s3Survives(port)
    s3PipeOut(port).bits := s3PipeIn(port).bits
    s3PipeOut(port).bits.released := s3PipeIn(port).bits.released || s3ReleaseHit(port)
    s3PipeOut(port).bits.mergeMask := Mux(mask.orR,
      UIntToOH(ParallelPriorityEncoder(mask), LoadQueueRARSize), 0.U)
  }

  // Cancelled requests return their own slots without affecting other ports.
  val s3Cancelled = ports.map(port => s3PipeIn(port).valid && !s3Survives(port))
  val s3ReturnedMask = reservationMask(s3PipeIn.map(_.bits.reservedSlot), s3Cancelled)

  // S4 — filter late revokes, recheck each target, then reduce surviving writers per target.
  val s4PipeIn = VecInit(s3PipeOut.map(r => RegNextWithEnable(r)))
  val s4PipeOut = Wire(Vec(LoadPipelineWidth, new LoadQueueRARAllocateResult))
  val s4Survives = VecInit(ports.map(port => survives(s4PipeIn(port), io.revokeLastLastCycle(port))))

  // S4 holds one-hot candidates. Masking the canMerge bitmap avoids a dynamic index read
  // and preserves the candidate for same-group age and release reduction.
  val s4MergeTargetOH = s4PipeIn.map(r => r.bits.mergeMask & mergeable.asUInt)
  val s4CanMerge = s4MergeTargetOH.map(_.orR)
  val s4MergeRequest = VecInit(ports.map(port => s4Survives(port) && s4CanMerge(port)))
  val s4InsertRequest = VecInit(ports.map(port => s4Survives(port) && !s4CanMerge(port)))
  val s4InsertTargetOH = ports.map(port => UIntToOH(s4PipeIn(port).bits.reservedSlot, LoadQueueRARSize))
  val s4SameCandidateMask = ports.map(port => VecInit(ports.map(i =>
    s4Survives(i) &&
      (s4PipeIn(port).bits.mergeMask & s4PipeIn(i).bits.mergeMask).orR)).asUInt)
  val s4MergeWinner = Wire(Vec(LoadPipelineWidth, Bool()))

  for (port <- ports) {
    val request = s4PipeIn(port).bits

    // Candidate age selection stays parallel to the live canMerge mask.
    s4MergeWinner(port) := s4Survives(port) &&
      !(request.youngerMask.asUInt & s4SameCandidateMask(port)).orR
    val data = s4PipeOut(port).data
    data.robUpper := request.robIdx
    data.lqUpper := request.lqIdx
    data.paddrHash := request.paddrHash
    // The registered candidate performs the age comparison independently of canMerge.
    // A fallback to the private reserved slot ignores this comparison result.
    val selectedRobUpper = Mux1H(request.mergeMask.asBools, io.entryRobUpper)
    val selectedLqUpper = Mux1H(request.mergeMask.asBools, io.entryLqUpper)
    data.robIsYounger := request.robIdx.isAfterSlot(selectedRobUpper)
    data.lqIsYounger := isAfter(request.lqIdx, selectedLqUpper)

    // All surviving writers contribute release history, including those not selected to write.
    // Their tags agree, so the selected writer's S4 match also covers its peers.
    val s4ReleaseHit = io.release.valid && request.paddrHash === io.releasePaddrHash
    val mergeGroupMask = s4SameCandidateMask(port) & s4MergeRequest.asUInt
    val peerRelease = (s4SameCandidateMask(port) & VecInit(s4PipeIn.map(_.bits.released)).asUInt).orR
    data.released := request.released || s4ReleaseHit || (s4CanMerge(port) && peerRelease)

    val requestTargetOH = Mux(s4CanMerge(port), s4MergeTargetOH(port), s4InsertTargetOH(port))
    s4PipeOut(port).targetOH :=
      (Fill(LoadQueueRARSize, s4MergeWinner(port)) & s4MergeTargetOH(port)) |
      (Fill(LoadQueueRARSize, s4InsertRequest(port)) & s4InsertTargetOH(port))

    XSError(s4Survives(port) && VecInit(ports.map(i => mergeGroupMask(i) &&
      s4PipeIn(i).bits.paddrHash =/= request.paddrHash)).asUInt.orR,
      "RAR: writers to one target must have the same address")
    XSError(s4Survives(port) && PopCount(VecInit(ports.map(i =>
      s4PipeOut(i).targetOH === requestTargetOH))) =/= 1.U,
      "RAR: each surviving request must have one target writer")
  }

  // All S4 reservations end here. An insert sets allocated on the same edge.
  // s4Cancelled counts only late revoke, redirect flush, or LQ completion. Surviving requests
  // also return their private reservation here after writing or merging into the final target.
  val s4Cancelled = ports.map(port => s4PipeIn(port).valid && !s4Survives(port))
  val s4DoneMask = reservationMask(s4PipeIn.map(_.bits.reservedSlot), s4PipeIn.map(_.valid))
  val clearMask = s2ReturnedMask | s3ReturnedMask | s4DoneMask
  reserved := (reserved & ~clearMask) | s1ReserveMask

  val s2InFlightMask = reservationMask(s2Reservation.map(_.bits.reservedSlot), s2Reservation.map(_.valid))
  val s3InFlightMask = reservationMask(s3PipeIn.map(_.bits.reservedSlot), s3PipeIn.map(_.valid))
  val inFlightMask = s2InFlightMask | s3InFlightMask | s4DoneMask
  val inFlightCount = PopCount(s2Reservation.map(_.valid) ++ s3PipeIn.map(_.valid) ++ s4PipeIn.map(_.valid))

  XSError((reserved & io.allocated).orR, "RAR: reserved and allocated slots must be disjoint")
  XSError((s1ReserveMask & ~io.freeMask).orR, "RAR: S1 must reserve a free slot")
  XSError((clearMask & ~reserved).orR, "RAR: clearing a slot without a reservation")
  XSError(reserved =/= inFlightMask || PopCount(reserved) =/= inFlightCount,
    "RAR: each in-flight request must own a unique reserved slot")
  XSError(s4Survives.asUInt =/= (s4MergeRequest.asUInt | s4InsertRequest.asUInt),
    "RAR: each surviving S4 request must insert or merge")
  io.write := s4PipeOut

  // Count surviving requests separately from physical writes after target reduction.
  io.perf.reserveCount := PopCount(s1Granted)
  io.perf.cancelCount := PopCount(s2Cancelled ++ s3Cancelled ++ s4Cancelled)
  io.perf.commitCount := PopCount(s4Survives)
  io.perf.writeCount := PopCount(s4PipeOut.map(_.targetOH.orR))
  io.perf.reserveNackCount := PopCount(s2NeedsEnter) - PopCount(s2Accepted)
  io.perf.insertCount := PopCount(s4InsertRequest)
  io.perf.pendingReleaseHitCount := PopCount(ports.map(port => s3Survives(port) && s3ReleaseHit(port)))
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
  private val LowHashBits = (PAddrHashBits - DCacheLineOffset) / 2
  private val HighHashBits = PAddrHashBits - LowHashBits

  // Keep the original RAR cache-line hash for queries, merges and releases.
  private def hashLineAddress(paddr: UInt): UInt = {
    val lowHashInputs = Seq.tabulate(LowHashBits) { bit =>
      Seq(DCacheLineOffset + bit, PAddrHashBits - 1 - bit)
    }
    val highHashInputs = Seq.tabulate(HighHashBits) { bit =>
      Seq.tabulate(4)(group => DCacheLineOffset + bit + group * HighHashBits).filter(_ < PAddrBits)
    }
    VecInit((lowHashInputs ++ highHashInputs).map(inputs => inputs.map(bit => paddr(bit)).reduce(_ ^ _))).asUInt
  }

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
  val allocatePipeline = Module(new LoadQueueRARAllocatePipeline)
  val query = Module(new LoadQueueRARQuery)
  val entryInfo = VecInit(entries.map(_.io.info))
  val entryAllocated = VecInit(entryInfo.map(_.allocated))

  // Keep the per-entry snapshot visible at the queue level in waveforms.
  if (debugEn) {
    val entryReserved = VecInit(allocatePipeline.io.reserved.asBools)
    val entryRecovering = VecInit(entryInfo.map(_.recovering))
    val entryRobUpper = VecInit(entryInfo.map(_.robUpper))
    val entryLqUpper = VecInit(entryInfo.map(_.lqUpper))
    val entryPaddrHash = VecInit(entryInfo.map(_.paddrHash))
    val entryReleased = VecInit(entryInfo.map(_.released))
    val entryShared = VecInit(entryInfo.map(_.shared))
    dontTouch(entryReserved)
    dontTouch(entryAllocated)
    dontTouch(entryRecovering)
    dontTouch(entryRobUpper)
    dontTouch(entryLqUpper)
    dontTouch(entryPaddrHash)
    dontTouch(entryReleased)
    dontTouch(entryShared)
  }

  // Share address hashes between violation queries, merge selection and release matching.
  val queryPaddrHash = VecInit(io.query.map(q => hashLineAddress(q.req.bits.paddr)))
  val releasePaddrHash = hashLineAddress(io.release.bits.paddr)

  allocatePipeline.io.redirect := io.redirect
  allocatePipeline.io.ldWbPtr := io.ldWbPtr
  allocatePipeline.io.allocated := entryAllocated.asUInt
  allocatePipeline.io.canMerge := VecInit(entries.map(_.io.canMerge))
  allocatePipeline.io.entryRobUpper := VecInit(entryInfo.map(_.robUpper))
  allocatePipeline.io.entryLqUpper := VecInit(entryInfo.map(_.lqUpper))
  allocatePipeline.io.release := io.release
  allocatePipeline.io.releasePaddrHash := releasePaddrHash
  allocatePipeline.io.queryPaddrHash := queryPaddrHash
  allocatePipeline.io.queryMatch := query.io.matches
  query.io.entryInfo := entryInfo

  for (port <- 0 until LoadPipelineWidth) {
    allocatePipeline.io.s1Reserve(port) := io.query(port).s1Reserve
    allocatePipeline.io.req(port) <> io.query(port).req
    allocatePipeline.io.revokeLastCycle(port) := io.query(port).revokeLastCycle
    allocatePipeline.io.revokeLastLastCycle(port) := io.query(port).revokeLastLastCycle

    query.io.req(port).valid := io.query(port).req.valid
    query.io.req(port).bits.paddrHash := queryPaddrHash(port)
    query.io.req(port).bits.robIdx := io.query(port).req.bits.robIdx
    io.query(port).resp := query.io.resp(port)
  }

  // Each entry selects one final port with its target one-hot.
  for ((entry, i) <- entries.zipWithIndex) {
    entry.io.redirect := io.redirect
    entry.io.ldWbPtr := io.ldWbPtr
    entry.io.robPendingPtr := io.robPendingPtr
    entry.io.release.valid := io.release.valid
    entry.io.release.bits := releasePaddrHash

    val writingPorts = VecInit(allocatePipeline.io.write.map(_.targetOH(i)))
    entry.io.write.valid := writingPorts.asUInt.orR
    entry.io.write.bits := Mux1H(writingPorts, allocatePipeline.io.write.map(_.data))

    XSError(PopCount(writingPorts) > 1.U, "RAR: multiple writers remained for the same target")
    XSError(entry.io.write.valid && !(allocatePipeline.io.reserved(i) || entry.io.canMerge),
      "RAR: write must initialize a reservation or merge into a live row")
  }

  val allocatedCount = PopCount(entryAllocated)
  val freeCount = PopCount(allocatePipeline.io.freeMask)
  io.lqFull := freeCount < (2 * LoadPipelineWidth).U
  io.validCount := allocatedCount

  val queryFireCount = PopCount(io.query.map(_.req.fire))
  val ldLdViolationCount = PopCount(io.query.map(q => q.resp.valid && q.resp.bits.nuke))
  val insertCount = allocatePipeline.io.perf.insertCount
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
  XSPerfAccumulate("pending_release_hit", allocatePipeline.io.perf.pendingReleaseHitCount)
  XSPerfAccumulate("merged_redirect", PopCount(entries.map(_.io.recoverEntry)))
  XSPerfAccumulate("retire_by_rob", PopCount(entries.map(_.io.retireByRob)))

  val perfEvents: Seq[(String, UInt)] = Seq(
    ("enq", queryFireCount),
    ("ld_ld_violation", ldLdViolationCount)
  )
  generatePerfEvent()
}
