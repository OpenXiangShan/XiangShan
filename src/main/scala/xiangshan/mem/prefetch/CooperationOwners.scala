package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xiangshan.mem.prefetch.lldp._
import xiangshan.mem.prefetch.temporal._

private[prefetch] object CooperationPolicy {
  val ownerSlots = 16
  val hint = 0.U(3.W)
  val field = 1.U(3.W)
  val edge = 2.U(3.W)
  val shortcut = 3.U(3.W)
  val training = 4.U(3.W)

  def hash(row: UInt, kind: UInt, reverse: Bool = false.B): UInt =
    ((row * 13.U) ^ (kind * 5.U) ^ Mux(reverse, 11.U, 0.U))(2, 0)

  def control(row: UInt, kind: UInt, reverse: Bool = false.B): UInt =
    hash(row, Mux(kind === shortcut, field, kind), reverse)
}

private[prefetch] class CooperationRef extends Bundle {
  val kind = UInt(3.W)
  val row = UInt(6.W)
  val reverse = Bool()
  val lane = Bool()
  // Only meaningful for Hint. The shared controls keep their original 3-bit
  // index and never compare against this field.
  val hintGeneration = UInt(15.W)
  def isHint: Bool = kind === CooperationPolicy.hint
  def index: UInt = CooperationPolicy.control(row, kind, reverse)
}

private[prefetch] class CooperationTraining(lineBits: Int, aliasBits: Int) extends Bundle {
  val row = UInt(6.W)
  val field = UInt(9.W)
  val origin = UInt(lineBits.W)
  val target = new TPLine(lineBits, aliasBits)
}

private[prefetch] class CooperationFeedback(pcBits: Int) extends Bundle {
  val ref = new CooperationRef
  val timely = Bool()
  val reader = UInt(pcBits.W)
}

/** A slot is bound before translation. Only an actual AcquireBlock can train
  * a shortcut or start the useful/late lifetime. The sequence survives flushes
  * so that an old translation or MainPipe result cannot claim a recycled slot.
  */
private[prefetch] class CooperationOwners(implicit p: Parameters) extends PrefetchModule {
  import CooperationPolicy._
  private val lineBits = PAddrBits - blockOffBits
  private val aliasBits = cacheParams.aliasBitsOpt.getOrElse(1)
  private val slots = ownerSlots
  val io = IO(new Bundle {
    val active = Input(Bool())
    val wrap = Input(Bool())
    val pause = Input(Bool())
    val cache = Input(new CooperationCacheEvents)
    val invalidate = Flipped(Valid(UInt(6.W)))
    val kill = Flipped(Valid(UInt(3.W)))
    val bind = Flipped(Valid(new LLDPBinding(lineBits)))
    val grant = Valid(UInt(12.W))
    val issue = Flipped(Valid(new CooperationRef))
    // One LLDP drop port plus the five TP sender release ports.
    val drop = Flipped(Vec(6, Valid(UInt(12.W))))
    val train = Valid(new CooperationTraining(lineBits, aliasBits))
    // Hint and shared controls have independent write ports and therefore
    // independent feedback channels. Same-table collisions are reported
    // separately and the losing owner is still settled and released.
    val hintFeedback = Valid(new CooperationFeedback(VAddrBits))
    val hintRewards = Output(Vec(slots, Valid(new HintSettleRequest)))
    val sharedFeedback = Valid(new CooperationFeedback(VAddrBits))
    val hintFeedbackCollision = Output(Bool())
    val hintFeedbackDropped = Output(UInt(log2Ceil(slots + 1).W))
    val sharedFeedbackCollision = Output(Bool())
    val sharedFeedbackDropped = Output(UInt(log2Ceil(slots + 1).W))
    val peek = Decoupled(new TPPeek(lineBits, VAddrBits))
    val tpSend = Valid(UInt(lineBits.W))
    val edgeSent = Output(UInt(log2Ceil(cfg.numMemChannels + 1).W))
    val otherSent = Output(Bool())
  })

  private val cache = io.cache
  private val resp = cache.result.bits
  private val respLine = resp.paddr >> blockOffBits
  private val allocated = cache.result.valid && resp.allocated
  private val install = cache.install
  private def reallocated(id: UInt): Bool = cache.alloc.map(e => e.valid && e.bits === id).reduce(_ || _)

  // Remember the origin of native requests as well. An LLDP request can
  // trigger a non-mutating TP lookup even if no training slot was free.
  private class Origin extends Bundle {
    val isTP = Bool()
    val consumer = UInt(VAddrBits.W)
    val line = UInt(lineBits.W)
  }
  private val origins = Reg(Vec(cfg.nMissEntries, new Origin))
  private val present = RegInit(VecInit.fill(cfg.nMissEntries)(false.B))
  private val incoming = Wire(new Origin)
  incoming.isTP := resp.isTP
  incoming.consumer := Mux(!resp.depth, resp.consumer, 0.U)
  incoming.line := respLine
  for (a <- cache.alloc) { when(a.valid) { present(a.bits) := false.B } }
  when(allocated) {
    origins(resp.mshr) := incoming
    present(resp.mshr) := true.B
  }
  when(install.valid) { present(install.bits.mshr) := false.B }

  private val sends = cache.sent.map { sent =>
    val id = sent.bits.mshr
    val bypass = allocated && resp.mshr === id
    val source = Mux(bypass, incoming, origins(id))
    val matches = sent.valid && (bypass || (present(id) && !reallocated(id))) &&
      source.line === (sent.bits.paddr >> blockOffBits)
    when(matches) { present(id) := false.B }
    val event = Wire(Valid(new Origin))
    event.valid := matches && io.active
    event.bits := source
    event
  }
  private val tpSends = sends.map(s => s.valid && s.bits.isTP)
  io.tpSend.valid := tpSends.reduce(_ || _)
  io.tpSend.bits := PriorityMux(tpSends, sends.map(_.bits.line))
  private val lookups = (sends.map(s => s.valid && !io.wrap && !s.bits.isTP && s.bits.consumer.orR) :+
    (cache.result.valid && resp.cacheHit && !resp.isTP && incoming.consumer.orR))
  private val sources = sends.map(_.bits) :+ incoming
  private val peekDepth = 4
  private val peeks = Module(new Queue(chiselTypeOf(io.peek.bits), peekDepth, hasFlush = true))
  // Peeks already queued or admitted while sending is paused are an ordered
  // stale prefix. They still reach TPEngine for lookup/cooperation, but must
  // not acquire post-resume send eligibility.
  private val stalePeeks = RegInit(0.U(log2Ceil(peekDepth + 1).W))
  private val nextPeekCount = peeks.io.count + peeks.io.enq.fire - peeks.io.deq.fire
  peeks.io.flush.get := !io.active || io.wrap
  peeks.io.enq.valid := io.active && !io.wrap && lookups.reduce(_ || _)
  peeks.io.enq.bits.pc := PriorityMux(lookups, sources.map(_.consumer))
  peeks.io.enq.bits.line := PriorityMux(lookups, sources.map(_.line))
  peeks.io.enq.bits.resident := !lookups.init.reduce(_ || _)
  peeks.io.enq.bits.stale := io.pause
  io.peek <> peeks.io.deq
  io.peek.valid := peeks.io.deq.valid && io.active && !io.wrap
  io.peek.bits.stale := peeks.io.deq.bits.stale || stalePeeks.orR || io.pause
  when(!io.active || io.wrap) {
    stalePeeks := 0.U
  }.elsewhen(io.pause) {
    stalePeeks := nextPeekCount
  }.elsewhen(peeks.io.deq.fire && stalePeeks.orR) {
    stalePeeks := stalePeeks - 1.U
  }
  assert(stalePeeks <= peeks.io.count)

  private class Owner extends Bundle {
    val ref = new CooperationRef
    val live = Bool()
    val fieldCode = UInt(9.W)
    // A training slot stores the producer line. Other slots store the target.
    val line = UInt(lineBits.W)
    val mshr = UInt(log2Ceil(cfg.nMissEntries).W)
    val set = UInt(idxBits.W)
    val way = UInt(nWays.W)
    val inFlight = Bool()
    val sent = Bool()
    val waiting = Bool()
    val settled = Bool()
    val filled = Bool()
  }
  private val owners = Reg(Vec(slots, new Owner))
  private val valid = RegInit(VecInit.fill(slots)(false.B))
  private val free = PriorityEncoder(~valid.asUInt)
  private val generation = RegInit(VecInit.fill(slots)(0.U(8.W)))
  private val nextGeneration = generation(free) + 1.U
  io.grant.valid := io.active && !io.wrap && !valid.asUInt.andR
  io.grant.bits := Cat(nextGeneration, free)
  private val binding = io.bind.valid && io.grant.valid
  // A TP candidate can be permanently rejected by the shared sender on the
  // same cycle that this free slot is granted.  The drop carries the newly
  // granted tag, which is not yet present in `valid`, so match it explicitly
  // instead of leaking the slot until the table fills.  A binding owns the
  // same grant and must not be suppressed by a stale drop carrying that tag.
  private val grantDropHit = io.drop.map(d => d.valid && d.bits === io.grant.bits).reduce(_ || _)
  private val grantDropped = io.active && io.grant.valid && !io.bind.valid && grantDropHit
  // Burn the rejected tag as well as leaving the slot free.  This keeps a
  // delayed stale drop from matching a later allocation with the same tag.
  when(grantDropped) { generation(free) := nextGeneration }
  when(binding || io.issue.valid) {
    assert(io.grant.valid && !(binding && io.issue.valid) && !grantDropped)
    val entry = owners(free)
    valid(free) := true.B
    entry := 0.U.asTypeOf(entry)
    generation(free) := nextGeneration
    entry.live := true.B
    entry.ref := io.issue.bits
    when(binding) {
      entry.ref.kind := Mux(io.bind.bits.training, training, field)
      entry.ref.row := io.bind.bits.row
      entry.ref.reverse := false.B
      entry.ref.lane := io.bind.bits.lane
      entry.fieldCode := io.bind.bits.field
      entry.line := io.bind.bits.origin
    }
  }

  private val trains = Wire(Vec(slots, Valid(chiselTypeOf(io.train.bits))))
  private val rewards = Wire(Vec(slots, Valid(chiselTypeOf(io.sharedFeedback.bits))))
  private val edgeSends = Wire(Vec(slots, Bool()))
  private val otherSends = Wire(Vec(slots, Bool()))
  private val late = Wire(Vec(slots, Bool()))
  private val issued = Wire(Vec(slots, Bool()))
  private val filled = Wire(Vec(slots, Bool()))
  private val duplicates = Wire(Vec(slots, Bool()))
  private val unused = Wire(Vec(slots, Bool()))
  for ((o, i) <- owners.zipWithIndex) {
    val tag = Cat(generation(i), i.U(4.W))
    val learn = o.ref.kind === training
    val rowGone = io.invalidate.valid && io.invalidate.bits === o.ref.row
    val accepted = valid(i) && cache.result.valid && resp.owner.valid && resp.owner.bits === tag
    val alloc = accepted && resp.allocated
    val mshr = Mux(alloc, resp.mshr, o.mshr)
    val set = Mux(alloc, addr_to_dcache_set(resp.vaddr), o.set)
    val line = Mux(alloc, respLine, o.line)
    val flight = valid(i) && (alloc || (o.inFlight && !reallocated(o.mshr)))
    val sentHere = cache.sent.zip(sends).map { case (s, event) =>
      event.valid && s.bits.mshr === mshr && (learn || event.bits.line === line)
    }
    val send = flight && !o.sent && sentHere.reduce(_ || _)
    val sent = send || o.sent
    val fill = flight && install.valid && install.bits.mshr === mshr
    val readable = install.bits.readable && (install.bits.paddr >> blockOffBits) === line &&
      addr_to_dcache_set(install.bits.vaddr) === set
    val merge = flight && cache.loads.map(l => l.valid && l.bits.missAccepted && l.bits.mshr === mshr &&
      (l.bits.paddr >> blockOffBits) === line && addr_to_dcache_set(l.bits.vaddr) === set).reduce(_ || _)
    val hits = cache.loads.map(l => l.valid && l.bits.hit && (l.bits.paddr >> blockOffBits) === o.line &&
      addr_to_dcache_set(l.bits.vaddr) === o.set && (l.bits.way & o.way).orR)
    val read = valid(i) && o.filled && hits.reduce(_ || _)
    val evicted = valid(i) && o.filled && cache.invalidate.valid &&
      cache.invalidate.bits.idx === o.set && (cache.invalidate.bits.way & o.way).orR
    val duplicate = accepted && !resp.allocated && resp.duplicate
    val drop = io.drop.map(d => d.valid && d.bits === tag).reduce(_ || _)
    val lost = o.inFlight && reallocated(o.mshr)
    val live = io.active && !io.wrap && valid(i) && !rowGone
    trains(i).valid := send && learn && live
    trains(i).bits.row := o.ref.row
    trains(i).bits.field := o.fieldCode
    trains(i).bits.origin := o.line
    trains(i).bits.target.line := PriorityMux(sentHere, sends.map(_.bits.line))
    trains(i).bits.target.alias := aliasFromSet(set)
    edgeSends(i) := send && !io.wrap && o.ref.kind === edge
    otherSends(i) := send && !io.wrap && (o.ref.kind === hint || o.ref.kind === shortcut)
    late(i) := !learn && flight && sent && !o.settled && (merge || o.waiting)
    issued(i) := send && !learn && !io.wrap
    filled(i) := fill && !learn && sent && readable
    duplicates(i) := duplicate && !learn
    unused(i) := evicted && !read
    rewards(i).valid := live && o.live && !learn && (duplicate || late(i) || read || unused(i))
    rewards(i).bits.ref := o.ref
    rewards(i).bits.timely := read
    rewards(i).bits.reader := PriorityMux(hits, cache.loads.map(_.bits.pc))

    when(valid(i)) {
      when(rowGone || (!o.ref.isHint && io.kill.valid && o.ref.index === io.kill.bits)) {
        o.live := false.B
      }
      when(alloc) {
        o.inFlight := true.B
        o.mshr := resp.mshr
        o.set := set
        when(!learn) { o.line := respLine }
      }
      when(send) { o.sent := true.B }
      when(merge) { o.waiting := true.B }
      when(late(i)) { o.settled := true.B }
      when(fill) {
        o.inFlight := false.B
        o.filled := true.B
        o.way := install.bits.way
      }
      when(drop || lost || (accepted && !alloc) || (learn && (rowGone || send)) || read || evicted ||
        (fill && (learn || !sent || !readable || o.settled || late(i)))) {
        valid(i) := false.B
      }
    }
  }
  private def aliasFromSet(set: UInt): UInt =
    if (cacheParams.aliasBitsOpt.isDefined) set(idxBits - 1, pgIdxBits - blockOffBits) else 0.U

  private val trainMask = trains.map(_.valid)
  private val scoreMask = rewards.map(_.valid)
  private val hintScoreMask = rewards.map(r => r.valid && r.bits.ref.isHint)
  private val sharedScoreMask = rewards.map(r => r.valid && !r.bits.ref.isHint)
  private val hintRewardCount = PopCount(hintScoreMask)
  private val sharedRewardCount = PopCount(sharedScoreMask)
  io.train.valid := trainMask.reduce(_ || _)
  io.train.bits := PriorityMux(trainMask, trains.map(_.bits))
  io.hintFeedback.valid := hintScoreMask.reduce(_ || _)
  io.hintFeedback.bits := PriorityMux(hintScoreMask, rewards.map(_.bits))
  for (i <- 0 until slots) {
    io.hintRewards(i).valid := hintScoreMask(i)
    io.hintRewards(i).bits.row := rewards(i).bits.ref.row
    io.hintRewards(i).bits.lane := rewards(i).bits.ref.lane
    io.hintRewards(i).bits.generation := rewards(i).bits.ref.hintGeneration
    io.hintRewards(i).bits.reward := Mux(rewards(i).bits.timely, 2.S, (-1).S)
  }
  io.sharedFeedback.valid := sharedScoreMask.reduce(_ || _)
  io.sharedFeedback.bits := PriorityMux(sharedScoreMask, rewards.map(_.bits))
  io.hintFeedbackCollision := hintRewardCount > 1.U
  io.hintFeedbackDropped := hintRewardCount - io.hintFeedback.valid.asUInt
  io.sharedFeedbackCollision := sharedRewardCount > 1.U
  io.sharedFeedbackDropped := sharedRewardCount - io.sharedFeedback.valid.asUInt
  io.edgeSent := PopCount(edgeSends)
  io.otherSent := otherSends.asUInt.orR
  when(!io.active || io.wrap) {
    valid.foreach(_ := false.B)
    present.foreach(_ := false.B)
  }
  XSPerfAccumulate("coop_owner_full", io.bind.valid && io.active && !io.grant.valid)
  XSPerfAccumulate("coop_hint_drop", PopCount(lookups) > 1.U || (peeks.io.enq.valid && !peeks.io.enq.ready))
  XSPerfAccumulate("coop_training_collision", PopCount(trainMask) > 1.U)
  XSPerfAccumulate("coop_feedback_collision", PopCount(scoreMask) > 1.U)
  XSPerfAccumulate("coop_hint_feedback_collision", io.hintFeedbackCollision)
  XSPerfAccumulate("coop_hint_feedback_dropped", io.hintFeedbackDropped)
  XSPerfAccumulate("coop_shared_feedback_collision", io.sharedFeedbackCollision)
  XSPerfAccumulate("coop_shared_feedback_dropped", io.sharedFeedbackDropped)
  XSPerfAccumulate("coop_sent", PopCount(issued))
  XSPerfAccumulate("coop_filled", PopCount(filled))
  XSPerfAccumulate("coop_duplicate", PopCount(duplicates))
  XSPerfAccumulate("coop_late", PopCount(late))
  XSPerfAccumulate("coop_unused", PopCount(unused))
}
