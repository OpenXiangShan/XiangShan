package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._

private[xiangshan] class TemporalOwner(contextBits: Int) extends Bundle {
  val pc = UInt(TemporalAddress.PcBits.W)
  val context = UInt(contextBits.W)
  val record = new TemporalRecordRef
  val wrapEpoch = UInt(32.W)
}

private[xiangshan] class TemporalFeedback(contextBits: Int) extends Bundle {
  val owner = new TemporalOwner(contextBits)
  val sent = Bool()
  val useful = Bool()
  val timely = Bool()
  val legacyUseful = Bool()
  val legacyTimely = Bool()
  val adjustRecord = Bool()
  val priority = UInt(2.W)
}

private[prefetch] class TemporalRole(pcBits: Int, contextBits: Int) extends Bundle {
  val pc = UInt(pcBits.W)
  val context = UInt(contextBits.W)
  val roles = UInt(2.W)
}

private[prefetch] class TemporalCandidate(lineBits: Int, aliasBits: Int, contextBits: Int) extends Bundle {
  val target = new TemporalLine(lineBits, aliasBits)
  val owner = new TemporalOwner(contextBits)
}

private[prefetch] class TemporalEngine(
  lineBits: Int,
  aliasBits: Int,
  virtualPcBits: Int,
  contextBits: Int,
  samplerSets: Int,
  samplerWays: Int,
  recorderSets: Int,
  confWays: Int,
  metaSets: Int = TemporalPolicy.MetaSets,
  metaWays: Int = TemporalPolicy.MetaWays,
  compactSlots: Int = TemporalPolicy.CompactSlots,
  fullSlots: Int = TemporalPolicy.FullSlots
) extends Module {
  import TemporalAddress._
  import TemporalPolicy._

  val io = IO(new Bundle {
    val load = Flipped(Decoupled(new Bundle {
      val pc = UInt(virtualPcBits.W)
      val context = UInt(contextBits.W)
      val kind = UInt(2.W)
      val target = new TemporalLine(lineBits, aliasBits)
    }))
    val role = Flipped(Decoupled(new TemporalRole(virtualPcBits, contextBits)))
    val feedback = Flipped(Decoupled(new TemporalFeedback(contextBits)))
    val candidate = Decoupled(new TemporalCandidate(lineBits, aliasBits, contextBits))
    val flush = Input(Bool())
    val generationWrap = Decoupled(UInt(15.W))
    val trainPair = Output(Bool())
    val metaHit = Output(Bool())
    val install = Output(Bool())
    val bypass = Output(Bool())
    val staleFeedback = Output(Bool())
  })

  private val training = Module(new TemporalTraining(lineBits, aliasBits, samplerSets, samplerWays))
  private val recorder = Module(new TemporalRecorder(recorderSets, lineBits, aliasBits))
  private val meta = Module(new TemporalMeta(lineBits, aliasBits, metaSets, metaWays, compactSlots, fullSlots))
  private val conf = Module(new TemporalConfidence(confWays))

  private object Work extends ChiselEnum {
    val Load, Mark, Install, Feedback, Touch, Charge = Value
  }
  private class Transaction extends Bundle {
    val work = Work()
    val holdsSet = Bool()
    val context = UInt(contextBits.W)
    val record = chiselTypeOf(recorder.io.record.bits)
    val target = new TemporalLine(lineBits, aliasBits)
    val effects = new TemporalFeedback(contextBits)
    val issued = UInt(log2Ceil(RecordLength + 1).W)
  }
  private class Query extends Bundle {
    val txn = new Transaction
    val bypassSampler = Bool()
    val lowIssue = Bool()
    val wrapEpoch = UInt(32.W)
  }
  private class Replay extends Bundle {
    val record = chiselTypeOf(recorder.io.record.bits)
    val reference = new TemporalRecordRef
    val context = UInt(contextBits.W)
    val wrapEpoch = UInt(32.W)
  }
  private class Hit extends Bundle {
    val snapshot = new Replay
    val replay = Bool()
  }

  private val commands = Module(new Queue(new Query, CommandQueueDepth))
  private val tags = Module(new Queue(new Transaction, EventQueueDepth))
  private val responses = Module(new Queue(new Query, EventQueueDepth))
  private val hits = Module(new Queue(new Hit, EventQueueDepth))
  private val replays = Module(new Queue(new Replay, EventQueueDepth))
  private val trainFIFO = Module(new Queue(chiselTypeOf(training.io.load.bits), EventQueueDepth))
  private val roles = Queue(io.role, EventQueueDepth)
  private val feedback = Queue(io.feedback, EventQueueDepth)
  private val installs = Queue(recorder.io.record, ResultQueueDepth)
  private val arb = Module(new RRArbiter(new Transaction, 6))
  for (port <- arb.io.in) {
    port.valid := false.B
    port.bits := 0.U.asTypeOf(port.bits)
  }

  // A load holds its Conf set through Meta and the resulting Touch/Issued.
  // Different sets overlap. This also orders replacement effects on colliding PCs.
  private val confSets = TemporalConfidence.Sets
  private def confSet(pc: UInt): UInt = placementPC(pc)(log2Ceil(confSets) - 1, 0)
  private val reserved = RegInit(0.U(confSets.W))
  private val issueProbe = RegInit(0.U(ProbeCounterBits.W))
  private val metaProbe = RegInit(0.U(ProbeCounterBits.W))
  private val wrapEpoch = RegInit(0.U(WrapEpochBits.W))
  io.generationWrap <> meta.io.generationWrap
  when(io.generationWrap.fire) { wrapEpoch := wrapEpoch + 1.U }

  // Reserve command capacity *before* issuing Conf. Consequently a Meta or
  // sender stall cannot strand a completion (Touch/Issued) behind a Conf reply.
  private val creditsUsed = RegInit(0.U(log2Ceil(commands.entries + 1).W))
  private val hasCredit = creditsUsed < commands.entries.U
  private def primary[T <: Data](port: Int, in: DecoupledIO[T], pc: UInt,
    work: Work.Type, needsCredit: Boolean): Transaction = {
    val grant = arb.io.in(port)
    val eligible = !reserved(confSet(pc)) && (if (needsCredit) hasCredit else true.B)
    grant.valid := in.valid && eligible
    in.ready := grant.ready && eligible
    grant.bits.work := work
    grant.bits.record.pc := pc
    grant.bits
  }

  // A younger query must see any record produced by an older load in its
  // Recorder set, including an installation caused by evicting the other PC.
  private val maxPending = commands.entries
  private val pendingWidth = log2Ceil(maxPending + 1)
  private val pendingTraining = RegInit(VecInit.fill(recorderSets)(0.U(pendingWidth.W)))
  private val hazardBits = 1 << triggerHashBits
  private val possibleTriggers = Reg(Vec(recorderSets, UInt(hazardBits.W)))
  private def trainingSet(pc: UInt): UInt = pc(log2Ceil(recorderSets) - 1, 0)
  private val loadPC = pcHash(io.load.bits.pc)
  private val loadSet = trainingSet(loadPC)
  private val loadHash = triggerHash(io.load.bits.target.line)
  // Cache the last input of independent Recorder sets. An alias evicts the
  // hint and forces a wait until the first sample of the new batch retires.
  private val historyEntries = math.min(recorderSets, 1 << log2Ceil(maxPending))
  private val historyIndex = loadSet(log2Ceil(historyEntries) - 1, 0)
  private class InputHistory extends Bundle {
    val pcTag = UInt((PcBits - log2Ceil(historyEntries)).W)
    val lineHash = UInt(triggerHashBits.W)
  }
  private val history = Reg(Vec(historyEntries, new InputHistory))
  private val historyValid = RegInit(VecInit.fill(historyEntries)(false.B))
  private val historyTag = loadPC(PcBits - 1, log2Ceil(historyEntries))
  private val previousHash = history(historyIndex).lineHash
  private val sameStream = historyValid(historyIndex) && history(historyIndex).pcTag === historyTag
  when(io.load.fire) {
    historyValid(historyIndex) := true.B
    history(historyIndex).pcTag := historyTag
    history(historyIndex).lineHash := loadHash
  }
  recorder.io.probeSet := loadSet
  private val existing = recorder.io.partialTriggers.map { tag =>
    Mux(tag.valid, UIntToOH(tag.bits, hazardBits), 0.U)
  }.reduce(_ | _)
  private val occupied = pendingTraining(loadSet).orR
  private val canOverlap = sameStream && !possibleTriggers(loadSet)(loadHash) &&
    pendingTraining(loadSet) < maxPending.U
  private val orderedLoad = Wire(Decoupled(chiselTypeOf(io.load.bits)))
  // Retire old Conf reservations and account for candidates already handed off.
  private val draining = RegInit(false.B)
  when(io.flush) { draining := reserved.orR }
    .elsewhen(!reserved.orR) { draining := false.B }
  private val cancelReplay = io.flush || draining
  private val setReady = (!occupied || canOverlap) && !cancelReplay
  orderedLoad.valid := io.load.valid && setReady
  orderedLoad.bits := io.load.bits
  io.load.ready := orderedLoad.ready && setReady
  private val load = primary(0, orderedLoad, loadPC, Work.Load, true)
  load.context := orderedLoad.bits.context
  private val pendingInstalls = RegInit(0.U(log2Ceil(commands.entries + responses.entries + 1).W))
  meta.io.earlyPC := load.record.pc
  meta.io.earlyTrigger := io.load.bits.target.line
  // A certainly empty directory set cannot cause a later Touch or Issued.
  // Older uncommitted installations may invalidate this negative observation.
  load.holdsSet := meta.io.setPopulated || pendingInstalls.orR
  load.record.trigger := io.load.bits.target.line
  load.record.kind := io.load.bits.kind
  load.target := io.load.bits.target
  private val mark = primary(1, roles, pcHash(roles.bits.pc), Work.Mark, false)
  mark.record.roles := roles.bits.roles
  private val install = primary(2, installs, installs.bits.pc, Work.Install, true)
  install.record := installs.bits
  private val event = primary(3, feedback, feedback.bits.owner.pc, Work.Feedback, true)
  event.effects := feedback.bits

  // A hit always touches Conf. If replaying, hand the snapshot to the sender
  // on the same transfer. The sender needs neither Meta nor a training slot.
  private val hit = hits.io.deq
  private val touch = arb.io.in(4)
  private val sendHit = hit.bits.replay && !cancelReplay
  private val canTouch = !sendHit || replays.io.enq.ready
  touch.valid := hit.valid && canTouch
  touch.bits.work := Work.Touch
  touch.bits.record := hit.bits.snapshot.record
  hit.ready := touch.ready && canTouch
  replays.io.enq.valid := hit.fire && sendHit
  replays.io.enq.bits := hit.bits.snapshot

  private val replay = replays.io.deq
  private val sent = RegInit(0.U(log2Ceil(RecordLength + 1).W))
  private val index = RegInit(0.U(log2Ceil(RecordLength).W))
  private val record = replay.bits.record
  private val target = record.targets(index)
  private val skip = cancelReplay || target.line === record.trigger
  private val charges = Module(new Queue(new Bundle {
    val pc = UInt(PcBits.W)
    val count = chiselTypeOf(sent)
  }, ResultQueueDepth))
  private val last = cancelReplay || (index +& 1.U) === record.length
  private val senderReady = !last || charges.io.enq.ready
  io.candidate.valid := replay.valid && !skip && senderReady
  io.candidate.bits.target := target
  io.candidate.bits.owner.pc := record.pc
  io.candidate.bits.owner.context := replay.bits.context
  io.candidate.bits.owner.record := replay.bits.reference
  io.candidate.bits.owner.wrapEpoch := replay.bits.wrapEpoch
  private val advance = replay.valid && senderReady && (skip || io.candidate.ready)
  replay.ready := last && senderReady && (skip || io.candidate.ready)
  private val accepted = sent + io.candidate.fire
  when(advance) {
    sent := Mux(last, 0.U, accepted)
    index := Mux(last, 0.U, index + 1.U)
  }
  charges.io.enq.valid := replay.fire && accepted.orR
  charges.io.enq.bits.pc := record.pc
  charges.io.enq.bits.count := accepted
  private val charge = arb.io.in(5)
  charge.valid := charges.io.deq.valid
  charges.io.deq.ready := charge.ready
  charge.bits.work := Work.Charge
  charge.bits.record.pc := charges.io.deq.bits.pc
  charge.bits.issued := charges.io.deq.bits.count

  private val s0 = arb.io.out
  conf.io.request.valid := s0.valid && tags.io.enq.ready
  s0.ready := conf.io.request.ready && tags.io.enq.ready
  tags.io.enq.valid := s0.fire
  tags.io.enq.bits := s0.bits
  private val cmd = conf.io.request.bits
  cmd.pc := s0.bits.record.pc
  cmd.roles := s0.bits.record.roles
  cmd.op := MuxLookup(s0.bits.work, TemporalConfOp.Lookup)(Seq(
    Work.Mark -> TemporalConfOp.Mark, Work.Install -> TemporalConfOp.Touch,
    Work.Feedback -> TemporalConfOp.Feedback, Work.Touch -> TemporalConfOp.Touch,
    Work.Charge -> TemporalConfOp.Issued))
  cmd.issued := s0.bits.issued
  cmd.legacyUseful := s0.bits.effects.legacyUseful
  cmd.legacyTimely := s0.bits.effects.legacyTimely
  cmd.sent := s0.bits.effects.sent
  cmd.useful := s0.bits.effects.useful
  cmd.timely := s0.bits.effects.timely

  private val s2 = tags.io.deq
  private val result = conf.io.response.bits
  private val op = s2.bits.work
  private val lowMeta = result.meta < 32.U
  private val goMeta = op === Work.Load || (op === Work.Install && (!lowMeta || metaProbe.andR)) ||
    (op === Work.Feedback && s2.bits.effects.adjustRecord)
  conf.io.response.ready := s2.valid
  s2.ready := conf.io.response.valid
  commands.io.enq.valid := s2.fire && goMeta
  commands.io.enq.bits.wrapEpoch := wrapEpoch
  commands.io.enq.bits.txn := s2.bits
  when(op === Work.Load) { commands.io.enq.bits.txn.record.roles := result.roles }
  commands.io.enq.bits.bypassSampler := result.canBypassSampler
  commands.io.enq.bits.lowIssue := result.issue < 32.U
  when(commands.io.enq.valid) { assert(commands.io.enq.ready) }
  when(s2.fire && op === Work.Install && lowMeta) { metaProbe := metaProbe + 1.U }

  private val s3 = commands.io.deq
  private val txn = s3.bits.txn
  private val query = txn.work === Work.Load
  private val staleEpoch = txn.work === Work.Feedback && txn.effects.owner.wrapEpoch =/= wrapEpoch
  // A low-issue hit advances one shared probe counter. Wait for the previous
  // low-issue result before deciding whether to fetch another payload.
  private val lowPending = RegInit(false.B)
  private val probeReady = !query || !s3.bits.lowIssue || !lowPending
  private val canIssue = responses.io.enq.ready && probeReady && !io.generationWrap.valid
  meta.io.request.valid := s3.valid && canIssue && !staleEpoch
  s3.ready := !io.generationWrap.valid && (staleEpoch || (canIssue && meta.io.request.ready))
  meta.io.request.bits.record := txn.record
  meta.io.request.bits.reference := txn.effects.owner.record
  meta.io.request.bits.priority := txn.effects.priority
  meta.io.request.bits.allowReplay := !s3.bits.lowIssue || issueProbe.andR
  meta.io.request.bits.op := Mux(query, TemporalMetaOp.Query,
    Mux(txn.work === Work.Install, TemporalMetaOp.Install, TemporalMetaOp.Feedback))
  responses.io.enq.valid := meta.io.request.fire
  responses.io.enq.bits := s3.bits
  responses.io.enq.bits.wrapEpoch := wrapEpoch

  private val takesCredit = io.load.fire || installs.fire || feedback.fire
  private val dropsCredit = s2.fire && !goMeta && (op === Work.Install || op === Work.Feedback)
  creditsUsed := creditsUsed + takesCredit - dropsCredit - s3.fire
  assert(creditsUsed <= commands.entries.U)

  private val s4 = responses.io.deq
  private val reply = meta.io.response
  private val isLoad = s4.bits.txn.work === Work.Load
  private val needsHit = isLoad && reply.bits.hit
  private val canFinish = (!isLoad || trainFIFO.io.enq.ready) && (!needsHit || hits.io.enq.ready)
  reply.ready := s4.valid && canFinish
  s4.ready := reply.valid && canFinish

  when(s4.fire && isLoad && s4.bits.lowIssue) {
    lowPending := false.B
    when(reply.bits.hit) { issueProbe := issueProbe + 1.U }
  }
  when(meta.io.request.fire && query && s3.bits.lowIssue) { lowPending := true.B }
  trainFIFO.io.enq.valid := reply.fire && isLoad
  trainFIFO.io.enq.bits.pc := s4.bits.txn.record.pc
  trainFIFO.io.enq.bits.target := s4.bits.txn.target
  trainFIFO.io.enq.bits.kind := s4.bits.txn.record.kind
  trainFIFO.io.enq.bits.roles := s4.bits.txn.record.roles
  trainFIFO.io.enq.bits.bypassSampler := s4.bits.bypassSampler
  hits.io.enq.valid := reply.fire && needsHit
  hits.io.enq.bits.replay := reply.bits.success
  hits.io.enq.bits.snapshot.record := reply.bits.record
  hits.io.enq.bits.snapshot.reference := reply.bits.reference
  hits.io.enq.bits.snapshot.context := s4.bits.txn.context
  hits.io.enq.bits.snapshot.wrapEpoch := s4.bits.wrapEpoch
  training.io.load <> trainFIFO.io.deq
  recorder.io.pair <> training.io.pair

  private val installRejected = s2.fire && op === Work.Install && !goMeta
  private val installFinished = reply.fire && s4.bits.txn.work === Work.Install
  pendingInstalls := pendingInstalls + installs.fire - installRejected - installFinished
  assert(pendingInstalls <= (commands.entries + responses.entries).U)
  when(reply.fire && needsHit) { assert(s4.bits.txn.holdsSet) }

  private def trainingMask(valid: Bool, pc: UInt): UInt =
    Mux(valid, UIntToOH(trainingSet(pc), recorderSets), 0.U)
  private val completions = Seq(
    trainingMask(training.io.filterMiss.valid, training.io.filterMiss.bits),
    trainingMask(training.io.samplerDiscard.valid, training.io.samplerDiscard.bits),
    trainingMask(recorder.io.committedPair.valid, recorder.io.committedPair.bits),
    trainingMask(installRejected, s2.bits.record.pc),
    trainingMask(installFinished, s4.bits.txn.record.pc))
  private val newLoad = trainingMask(io.load.fire, loadPC)
  for (set <- 0 until recorderSets) {
    val done = PopCount(completions.map(_(set)))
    when(newLoad(set) || done.orR) {
      assert(pendingTraining(set) >= done)
      pendingTraining(set) := pendingTraining(set) + newLoad(set) - done
    }
  }
  // At an empty boundary an older trigger either already belongs to a
  // Recorder way or comes from Filter.last. Consecutive inputs to the
  // same PC can introduce only previously accepted lines as new bases.
  // Start conservatively after switching PCs until that first sample retires.
  when(io.load.fire) {
    val seed = Mux(sameStream, existing | UIntToOH(previousHash, hazardBits), Fill(hazardBits, true.B))
    possibleTriggers(loadSet) := Mux(occupied, possibleTriggers(loadSet), seed) | UIntToOH(loadHash, hazardBits)
  }

  private def mask(fire: Bool, pc: UInt): UInt = Mux(fire, UIntToOH(confSet(pc), confSets), 0.U)
  private val release = mask(reply.fire && isLoad && s4.bits.txn.holdsSet && !reply.bits.hit, s4.bits.txn.record.pc) |
    mask(hit.fire && !sendHit, hit.bits.snapshot.record.pc) |
    mask(charge.fire, charge.bits.record.pc) | mask(replay.fire && !accepted.orR, record.pc)
  assert((release & ~reserved) === 0.U)
  reserved := (reserved & ~release) | mask(io.load.fire && load.holdsSet, load.record.pc)
  io.trainPair := training.io.pair.fire
  io.bypass := training.io.bypass
  io.metaHit := reply.fire && needsHit
  io.install := reply.fire && s4.bits.txn.work === Work.Install && reply.bits.success
  io.staleFeedback := reply.fire && s4.bits.txn.work === Work.Feedback && !reply.bits.success
}
