package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.temporal.TPPolicy._

/** Short reference into the bounded probe-eligibility table.  The table keeps
  * the full Record/Confidence identity; requests, MSHRs and resident owners
  * only carry this compact reference.  Generation advances whenever a slot is
  * reused, so a late event from an older owner cannot consume a newer one.
  */
private[xiangshan] class TPProbeRef extends Bundle {
  val valid = Bool()
  val slot = UInt(probeSlotBits.W)
  val generation = UInt(probeGenerationBits.W)
}

/** Identity carried from the Meta reply through native admission.  The full
  * identity is stored only in the eight-slot eligibility table.
  */
private[xiangshan] class TPProbeOwnerIdentity extends Bundle {
  val issueProbe = Bool()
  val token = UInt(probeTokenBits.W)
  val conf = new TPConfIdentity
  val record = new TPRecordRef
}

private[xiangshan] class TPProbeTerminal extends Bundle {
  val ref = new TPProbeRef
  val timely = Bool()
}

/** One-way events from the cache. The FIFO carries only the short ref.
  * The engine looks up the frozen identity once, at Confidence writeback.
  */
private[xiangshan] class TPProbeL1Ports extends Bundle {
  val clear = Input(Bool())
  val sent = Input(Vec(probeSentPorts, Valid(new TPProbeRef)))
  val terminal = Input(Vec(probeTerminalPorts, Valid(new TPProbeTerminal)))
  val release = Input(Vec(probeFeedbackReleasePorts, Valid(new TPProbeRef)))

}

/** One record-replacement or Confidence-allocation invalidation.  Record
  * events carry the newly installed generation; Confidence events carry the
  * newly allocated physical identity.
  */
private[xiangshan] class TPProbeInvalidationEvent extends Bundle {
  val isRecord = Bool()
  val record = new TPRecordRef
  val conf = new TPConfIdentity
}

private[xiangshan] class TPProbeEligibilityStats extends Bundle {
  val allocated = UInt(32.W)
  val sent = UInt(32.W)
  val full = UInt(32.W)
  val rejected = UInt(32.W)
  val duplicate = UInt(32.W)
  val invalidated = UInt(32.W)
  val released = UInt(32.W)
  val cleared = UInt(32.W)
  val consumed = UInt(32.W)
  val writtenBack = UInt(32.W)
  val identityMismatch = UInt(32.W)
  val eligible = UInt(32.W)
  val occupancy = UInt(log2Ceil(probeEligibilitySlots + 1).W)
  val peakOccupancy = UInt(log2Ceil(probeEligibilitySlots + 1).W)
}

/** Bounded probe-recovery eligibility table (v5.5).
  *
  * All state transitions are computed in parallel per slot.  The priority is
  * clear/invalidation, release, first terminal, sent, and finally allocation
  * into a slot that was already free at the start of the cycle.  A full table
  * never overwrites an existing owner.  The first exact terminal consumes the
  * entry even when it is unsent, late or untimely; a later sent notification
  * therefore cannot recreate a consumed probe.
  */
private[xiangshan] class TPProbeEligibility(
  slots: Int = probeEligibilitySlots,
  sentPorts: Int = probeSentPorts,
  terminalPorts: Int = probeTerminalPorts,
  releasePorts: Int = probeReleasePorts,
  invalidationPorts: Int = confUpdatePorts + 1,
  generationBits: Int = probeGenerationBits
) extends Module {
  require(generationBits > 0 && generationBits <= probeGenerationBits)
  require(slots >= 1 && slots <= (1 << probeSlotBits))
  require(sentPorts >= 0 && terminalPorts >= 0 && releasePorts >= 0 && invalidationPorts >= 0)

  val io = IO(new Bundle {
    val allocate = Flipped(Valid(new TPProbeOwnerIdentity))
    val allocateRef = Output(new TPProbeRef)
    val sent = Flipped(Vec(sentPorts, Valid(new TPProbeRef)))
    val terminal = Flipped(Vec(terminalPorts, Valid(new TPProbeTerminal)))
    val release = Flipped(Vec(releasePorts, Valid(new TPProbeRef)))
    val invalidate = Flipped(Vec(invalidationPorts, Valid(new TPProbeInvalidationEvent)))
    val clear = Input(Bool())
    val lookup = Flipped(Valid(new TPProbeRef))
    val lookupHit = Output(Bool())
    val lookupEligible = Output(Bool())
    val lookupOwner = Output(new TPProbeOwnerIdentity)
    val consume = Flipped(Valid(new TPProbeRef))
    val terminalHit = Output(Vec(terminalPorts, Bool()))
    val terminalEligible = Output(Vec(terminalPorts, Bool()))
    val terminalOwner = Output(Vec(terminalPorts, new TPProbeOwnerIdentity))
    val stats = Output(new TPProbeEligibilityStats)
  })

  private class Entry extends Bundle {
    val valid = Bool()
    val revoked = Bool()
    val sent = Bool()
    val terminal = Bool()
    val terminalTimely = Bool()
    val generation = UInt(probeGenerationBits.W)
    val owner = new TPProbeOwnerIdentity
  }

  private val emptyOwner = 0.U.asTypeOf(new TPProbeOwnerIdentity)
  private val entries = RegInit(VecInit.fill(slots)(0.U.asTypeOf(new Entry)))

  private def any(xs: Seq[Bool]): Bool =
    if (xs.isEmpty) false.B else xs.reduce(_ || _)

  private def satIncrement(value: UInt, amount: UInt): UInt = {
    val width = value.getWidth
    val sum = value +& amount
    Mux(sum(width), Fill(width, true.B), sum(width - 1, 0))
  }

  private def recordEqual(a: TPRecordRef, b: TPRecordRef): Bool =
    a.slot === b.slot && a.generation === b.generation

  private def confEqual(a: TPConfIdentity, b: TPConfIdentity): Bool =
    a.valid === b.valid && a.set === b.set && a.way === b.way &&
      a.generation === b.generation && a.wrapEpoch === b.wrapEpoch

  private def ownerEqual(a: TPProbeOwnerIdentity, b: TPProbeOwnerIdentity): Bool =
    a.issueProbe && b.issueProbe && a.token === b.token &&
      confEqual(a.conf, b.conf) && recordEqual(a.record, b.record)

  private def refMatches(ref: TPProbeRef, index: Int, entry: Entry): Bool =
    ref.valid && ref.slot === index.U(probeSlotBits.W) &&
      ref.generation === entry.generation

  private def invalidatesIdentity(evValid: Bool, ev: TPProbeInvalidationEvent,
                                  owner: TPProbeOwnerIdentity): Bool = {
    val recordKill = evValid && ev.isRecord && owner.issueProbe &&
      owner.record.slot === ev.record.slot &&
      owner.record.generation =/= ev.record.generation
    val confKill = evValid && !ev.isRecord && owner.issueProbe && owner.conf.valid &&
      owner.conf.set === ev.conf.set && owner.conf.way === ev.conf.way &&
      (owner.conf.generation =/= ev.conf.generation ||
        owner.conf.wrapEpoch =/= ev.conf.wrapEpoch)
    recordKill || confKill
  }

  // Invalidation, release and clear are all computed from the registered
  // entries.  No event path feeds back into an earlier event path.
  private val killedByClear = VecInit((0 until slots).map(i =>
    io.clear && entries(i).valid))
  private val killedByInvalidation = VecInit((0 until slots).map { i =>
    any((0 until invalidationPorts).map(p =>
      entries(i).valid && !entries(i).revoked && (!entries(i).terminal || !io.invalidate(p).bits.isRecord) &&
        invalidatesIdentity(io.invalidate(p).valid,
        io.invalidate(p).bits, entries(i).owner)))
  })
  private val killedBeforeRelease = VecInit((0 until slots).map(i =>
    killedByClear(i) || entries(i).revoked || killedByInvalidation(i)))

  private val releaseExact = Wire(Vec(slots, Vec(releasePorts, Bool())))
  private val releasedSlot = Wire(Vec(slots, Bool()))
  private val consumedSlot = Wire(Vec(slots, Bool()))
  for (i <- 0 until slots) {
    for (p <- 0 until releasePorts) {
      releaseExact(i)(p) := entries(i).valid && !io.clear &&
        io.release(p).valid && refMatches(io.release(p).bits, i, entries(i))
    }
    releasedSlot(i) := any((0 until releasePorts).map(p => releaseExact(i)(p)))
    consumedSlot(i) := entries(i).valid && entries(i).terminal &&
      io.consume.valid && refMatches(io.consume.bits, i, entries(i))
  }

  private val terminalExact = Wire(Vec(slots, Vec(terminalPorts, Bool())))
  private val terminalFirst = Wire(Vec(slots, Vec(terminalPorts, Bool())))
  private val sentExact = Wire(Vec(slots, Vec(sentPorts, Bool())))
  for (i <- 0 until slots) {
    val alive = entries(i).valid && !killedBeforeRelease(i) && !releasedSlot(i) &&
      !consumedSlot(i)
    for (p <- 0 until terminalPorts) {
      terminalExact(i)(p) := alive && !entries(i).terminal && io.terminal(p).valid &&
        refMatches(io.terminal(p).bits.ref, i, entries(i))
    }
    for (p <- 0 until sentPorts) {
      sentExact(i)(p) := alive && !entries(i).terminal && io.sent(p).valid &&
        refMatches(io.sent(p).bits, i, entries(i))
    }
  }
  for (i <- 0 until slots) {
    for (p <- 0 until terminalPorts) {
      val earlier = any((0 until p).map(q => terminalExact(i)(q)))
      terminalFirst(i)(p) := terminalExact(i)(p) && !earlier
    }
  }

  private val sentSeen = VecInit((0 until slots).map { i =>
    entries(i).sent || any((0 until sentPorts).map(p => sentExact(i)(p)))
  })
  private val sentFirstMark = VecInit((0 until slots).map { i =>
    entries(i).valid && !killedBeforeRelease(i) && !releasedSlot(i) &&
      !consumedSlot(i) && !entries(i).terminal &&
      !entries(i).sent && any((0 until sentPorts).map(p => sentExact(i)(p)))
  })
  private val terminalConsumed = VecInit((0 until slots).map { i =>
    any((0 until terminalPorts).map(p => terminalFirst(i)(p)))
  })
  private val terminalTimelySeen = VecInit((0 until slots).map { i =>
    any((0 until terminalPorts).map(p => terminalFirst(i)(p) && io.terminal(p).bits.timely))
  })

  // Per-slot next state.  Generation is preserved on release/consume so the
  // next allocation advances it rather than reusing the old reference.
  private val next = Wire(Vec(slots, new Entry))
  for (i <- 0 until slots) {
    // A revoked short reference can still be present in a cache line for an
    // unbounded time. Quarantine that slot until its last owner goes away.
    val revoked = entries(i).revoked || killedByInvalidation(i)
    val lastOwner = io.terminal.map(t => t.valid && refMatches(t.bits.ref, i, entries(i))).foldLeft(false.B)(_ || _)
    val killed = killedByClear(i) || (revoked && lastOwner && !entries(i).terminal) ||
      releasedSlot(i) || consumedSlot(i)
    next(i) := entries(i)
    next(i).revoked := revoked && !killed
    when(killed) {
      next(i).valid := false.B
      next(i).sent := false.B
      next(i).terminal := false.B
      next(i).terminalTimely := false.B
      next(i).owner := emptyOwner
    }.otherwise {
      next(i).valid := entries(i).valid
      next(i).sent := Mux(entries(i).valid, sentSeen(i), false.B)
      next(i).terminal := entries(i).terminal || terminalConsumed(i)
      next(i).terminalTimely := Mux(terminalConsumed(i), terminalTimelySeen(i), entries(i).terminalTimely)
      next(i).owner := entries(i).owner
    }
  }

  // Allocation only observes slots that were free before this edge.  This
  // makes a full table drop only the optional eligibility and avoids a
  // combinational allocation path through terminal/release.
  private val allocateBits = io.allocate.bits
  private val allocateEligible = io.allocate.valid && allocateBits.issueProbe && allocateBits.conf.valid
  private val allocateInvalidated = any((0 until invalidationPorts).map(p =>
    invalidatesIdentity(io.invalidate(p).valid, io.invalidate(p).bits, allocateBits)))
  private val sameOwner = any((0 until slots).map(i =>
    entries(i).valid && ownerEqual(entries(i).owner, allocateBits)))
  private val sameToken = any((0 until slots).map(i =>
    entries(i).valid && entries(i).owner.issueProbe &&
      entries(i).owner.token === allocateBits.token && !ownerEqual(entries(i).owner, allocateBits)))
  private val freeMask = VecInit((0 until slots).map(i => !entries(i).valid)).asUInt
  private val hasFree = freeMask.orR
  private val freeIndex = if (slots == 1) 0.U else PriorityEncoder(freeMask)
  private val canAllocate = allocateEligible && !io.clear && !allocateInvalidated &&
    !sameOwner && !sameToken
  private val allocateNow = canAllocate && hasFree
  private val fullAllocation = canAllocate && !hasFree
  private val duplicateAllocation = io.allocate.valid && !io.clear &&
    !allocateInvalidated && sameOwner
  private val rejectedAllocation = io.allocate.valid && !io.clear &&
    (!allocateEligible || allocateInvalidated || sameToken)
  private val allocatedGeneration = (entries(freeIndex).generation + 1.U)(generationBits - 1, 0)

  for (i <- 0 until slots) {
    when(allocateNow && freeIndex === i.U(probeSlotBits.W)) {
      next(i).valid := true.B
      next(i).sent := false.B
      next(i).terminal := false.B
      next(i).terminalTimely := false.B
      next(i).revoked := false.B
      next(i).generation := allocatedGeneration
      next(i).owner := allocateBits
    }
  }

  io.allocateRef.valid := allocateNow
  io.allocateRef.slot := Mux(allocateNow, freeIndex, 0.U(probeSlotBits.W))
  io.allocateRef.generation := Mux(allocateNow, allocatedGeneration, 0.U(probeGenerationBits.W))

  // Lookup is used when a terminal event reaches Confidence writeback.  The
  // slot stays allocated in the terminal-pending state until this lookup is
  // consumed or an independent release clears it, so ABA cannot inherit the
  // original bonus.
  private val lookupMatch = VecInit((0 until slots).map(i =>
    entries(i).valid && entries(i).terminal && io.lookup.valid &&
      refMatches(io.lookup.bits, i, entries(i))))
  io.lookupHit := lookupMatch.asUInt.orR
  io.lookupEligible := any((0 until slots).map(i =>
    lookupMatch(i) && !entries(i).revoked && entries(i).sent && entries(i).terminalTimely))
  val lookupSnapshot = WireInit(0.U.asTypeOf(new TPProbeOwnerIdentity))
  for (i <- 0 until slots) {
    when(lookupMatch(i)) { lookupSnapshot := entries(i).owner }
  }
  io.lookupOwner := lookupSnapshot

  for (p <- 0 until terminalPorts) {
    val hit = any((0 until slots).map(i => terminalFirst(i)(p)))
    val eligible = any((0 until slots).map(i =>
      terminalFirst(i)(p) && sentSeen(i) && io.terminal(p).bits.timely))
    io.terminalHit(p) := hit
    io.terminalEligible(p) := eligible
    val snapshot = WireInit(0.U.asTypeOf(new TPProbeOwnerIdentity))
    for (i <- 0 until slots) {
      when(terminalFirst(i)(p)) { snapshot := entries(i).owner }
    }
    io.terminalOwner(p) := snapshot
  }

  private val terminalMismatch = VecInit((0 until terminalPorts).map { p =>
    val ref = io.terminal(p).bits.ref
    val slotValid = any((0 until slots).map(i =>
      ref.valid && ref.slot === i.U(probeSlotBits.W) && entries(i).valid))
    val slotMatch = any((0 until slots).map(i =>
      ref.valid && ref.slot === i.U(probeSlotBits.W) && entries(i).valid &&
        ref.generation === entries(i).generation))
    io.terminal(p).valid && ref.valid && slotValid && !slotMatch
  })

  private val occupancyNext = PopCount(next.map(_.valid))
  private val allocated = RegInit(0.U(32.W))
  private val sent = RegInit(0.U(32.W))
  private val full = RegInit(0.U(32.W))
  private val rejected = RegInit(0.U(32.W))
  private val duplicate = RegInit(0.U(32.W))
  private val invalidated = RegInit(0.U(32.W))
  private val released = RegInit(0.U(32.W))
  private val cleared = RegInit(0.U(32.W))
  private val consumed = RegInit(0.U(32.W))
  private val writtenBack = RegInit(0.U(32.W))
  private val identityMismatch = RegInit(0.U(32.W))
  private val eligible = RegInit(0.U(32.W))
  private val peak = RegInit(0.U(log2Ceil(probeEligibilitySlots + 1).W))

  when(allocateNow) { allocated := satIncrement(allocated, 1.U) }
  when(sentFirstMark.asUInt.orR) { sent := satIncrement(sent, PopCount(sentFirstMark)) }
  when(fullAllocation) { full := satIncrement(full, 1.U) }
  when(rejectedAllocation) { rejected := satIncrement(rejected, 1.U) }
  when(duplicateAllocation) { duplicate := satIncrement(duplicate, 1.U) }
  when(killedByInvalidation.asUInt.orR) {
    invalidated := satIncrement(invalidated, PopCount(killedByInvalidation))
  }
  when(releasedSlot.asUInt.orR) { released := satIncrement(released, PopCount(releasedSlot)) }
  when(killedByClear.asUInt.orR) { cleared := satIncrement(cleared, PopCount(killedByClear)) }
  when(terminalConsumed.asUInt.orR) { consumed := satIncrement(consumed, PopCount(terminalConsumed)) }
  when(consumedSlot.asUInt.orR) { writtenBack := satIncrement(writtenBack, PopCount(consumedSlot)) }
  when(terminalMismatch.asUInt.orR) {
    identityMismatch := satIncrement(identityMismatch, PopCount(terminalMismatch))
  }
  when(io.terminalEligible.asUInt.orR) {
    eligible := satIncrement(eligible, PopCount(io.terminalEligible))
  }
  when(occupancyNext > peak) { peak := occupancyNext }

  entries := next

  io.stats.allocated := allocated
  io.stats.sent := sent
  io.stats.full := full
  io.stats.rejected := rejected
  io.stats.duplicate := duplicate
  io.stats.invalidated := invalidated
  io.stats.released := released
  io.stats.cleared := cleared
  io.stats.consumed := consumed
  io.stats.writtenBack := writtenBack
  io.stats.identityMismatch := identityMismatch
  io.stats.eligible := eligible
  io.stats.occupancy := PopCount(entries.map(_.valid))
  io.stats.peakOccupancy := peak
}
