package xiangshan.mem.prefetch.temporal

import xiangshan.mem.prefetch.lldp.LldpDependencePCs
import xiangshan.mem.prefetch.temporal.TemporalPolicy._
import chisel3._
import chisel3.util._

private[xiangshan] class TemporalOwner(contextBits: Int) extends Bundle {
  val context = UInt(contextBits.W)
  val pc = UInt(TemporalAddress.PcBits.W)
  val record = new TemporalRecordRef
  val wrapEpoch = UInt(WrapEpochBits.W)
}

private[xiangshan] class TemporalFeedback(contextBits: Int) extends Bundle {
  val owner = new TemporalOwner(contextBits)
  val sent = Bool()
  val useful = Bool()
  val timely = Bool()
  val legacyUseful = Bool()
  val legacyTimely = Bool()
  val adjustRecord = Bool()
  val priority = UInt(replacementBits.W)
}

private[prefetch] class TemporalCandidate(lineBits: Int, aliasBits: Int, contextBits: Int) extends Bundle {
  val target = new TemporalLine(lineBits, aliasBits)
  val owner = new TemporalOwner(contextBits)
}

private[prefetch] class TemporalEngine(
  lineBits: Int,
  aliasBits: Int,
  virtualPCBits: Int,
  contextBits: Int,
  samplerSets: Int,
  samplerWays: Int,
  recorderSets: Int,
  confWays: Int,
  metaSets: Int = MetaSets,
  metaWays: Int = MetaWays,
  compactSlots: Int = CompactSlots,
  fullSlots: Int = FullSlots,
  sameCycleMetaCommit: Boolean = true,
  recorderQueueDepth: Int = 0,
  metaReqQueueDepth: Int = defaultMetaReqQueueDepth,
  replacementPolicy: TemporalMetaReplacement = TemporalMetaReplacement.default
) extends Module {
  import TemporalAddress._

  val io = IO(new Bundle {
    val load = Flipped(Decoupled(new Bundle {
      val pc = UInt(virtualPCBits.W)
      val context = UInt(contextBits.W)
      val kind = UInt(KindBits.W)
      val target = new TemporalLine(lineBits, aliasBits)
    }))
    val dependenceFromLLDP = Flipped(Decoupled(new LldpDependencePCs(virtualPCBits)))
    val feedbackFromL1 = Flipped(Decoupled(new TemporalFeedback(contextBits)))
    val candidate = Decoupled(new TemporalCandidate(lineBits, aliasBits, contextBits))
    val flush = Input(Bool())
    val generationWrap = Decoupled(UInt(DirectorySlotBits.W))
    val trainPair = Output(Bool())
    val metaHit = Output(Bool())
    val install = Output(Bool())
    val bypass = Output(Bool())
    val staleFeedback = Output(Bool())
    val querySpaceBlocked = Output(Bool())
    val issuedMiss = Output(UInt(log2Ceil(TemporalConfidence.updatePorts + 1).W))
  })

  private val training = Module(new TemporalTraining(lineBits, aliasBits, samplerSets, samplerWays))
  private val recorder = Module(new TemporalRecorder(recorderSets, lineBits, aliasBits))
  private val meta = Module(new TemporalMeta(lineBits, aliasBits, metaSets, metaWays, compactSlots, fullSlots,
    sameCycleMetaCommit, replacementPolicy))
  private val conf = Module(new TemporalConfidence(confWays))

  private class MetaCommand extends Bundle {
    val context = UInt(contextBits.W)
    val op = TemporalMetaOp()
    val record = new TemporalRecord(lineBits, aliasBits, PcBits)
    val recordRef = new TemporalRecordRef
    val priority = UInt(replacementBits.W)
    val feedbackEpoch = UInt(WrapEpochBits.W)
    val installConfidence = TemporalInstallConfidence()
    val lowIssue = Bool()
  }
  private class LoadQuery extends Bundle {
    val context = UInt(contextBits.W)
    val pc = UInt(PcBits.W)
    val trigger = UInt(lineBits.W)
    val kind = UInt(KindBits.W)
    val roles = UInt(RoleBits.W)
    val lowIssue = Bool()
  }
  private class MetaPending extends Bundle {
    val context = UInt(contextBits.W)
    val op = TemporalMetaOp()
    val pc = UInt(PcBits.W)
    val lowIssue = Bool()
    val wrapEpoch = UInt(WrapEpochBits.W)
  }
  private class Replay extends Bundle {
    val context = UInt(contextBits.W)
    val record = new TemporalRecord(lineBits, aliasBits, PcBits)
    val recordRef = new TemporalRecordRef
    val wrapEpoch = UInt(WrapEpochBits.W)
  }
  private class Hit extends Bundle {
    val snapshot = new Replay
    val replay = Bool()
  }

  private val pendingQueryQueue = Module(new Queue(new LoadQuery, pendingQueryQueueDepth, pipe = true))
  private val metaReqQueue = Module(new Queue(new MetaCommand, metaReqQueueDepth, pipe = true))
  private val metaReqSeqRespQueue = Module(new Queue(new MetaPending, EventQueueDepth))
  private val potentialPrefetchQueue = Module(new Queue(new Hit, EventQueueDepth))
  private val qualifiedPrefetchQueue = Module(new Queue(new Replay, EventQueueDepth))
  private val trainQueue = Module(new Queue(new TemporalTrainingLoad(lineBits, aliasBits), EventQueueDepth, pipe = true))
  private val feedbackQueue = Queue(io.feedbackFromL1, EventQueueDepth)
  private val recordToMetaQueue = Queue(recorder.io.recordToEngine, ResultQueueDepth)
  private val feedbackRRPV = replacementPolicy == TemporalMetaReplacement.FeedbackRRPV

  private val issueProbe = RegInit(0.U(ProbeCounterBits.W))
  private val metaProbe = RegInit(0.U(ProbeCounterBits.W))
  private val wrapEpoch = RegInit(0.U(WrapEpochBits.W))
  io.generationWrap <> meta.io.generationWrapToEngine
  when(io.generationWrap.fire) { wrapEpoch := wrapEpoch + 1.U }

  // A flush cancels sending immediately. Wait for the previously accepted
  // queries and replay queues to drain before admitting a new load.
  private val queryResponse = Wire(Bool())
  private val maxPendingQueries = pendingQueryQueue.entries + metaReqQueue.entries + metaReqSeqRespQueue.entries
  private val pendingQueries = RegInit(0.U(log2Ceil(maxPendingQueries + 1).W))
  when(io.load.fire || queryResponse) {
    pendingQueries := pendingQueries + io.load.fire - queryResponse
  }
  when(queryResponse) { assert(pendingQueries.orR) }
  assert(pendingQueries <= maxPendingQueries.U + 1.U)
  private val draining = RegInit(false.B)
  private val cancelReplay = io.flush || draining
  private val drainOutstanding = pendingQueries.orR || pendingQueryQueue.io.deq.valid ||
    metaReqSeqRespQueue.io.count.orR || potentialPrefetchQueue.io.count.orR ||
    qualifiedPrefetchQueue.io.count.orR
  when(io.flush) { draining := true.B }
    .elsewhen(!drainOutstanding) { draining := false.B }

  // A younger lookup must see a related record produced by an earlier load,
  // including a record evicted from the other way of the same Recorder set.
  private val maxPending = maxPendingTrainingPerSet
  private val pendingWidth = log2Ceil(maxPending + 1)
  private val pendingTraining = RegInit(VecInit.fill(recorderSets)(0.U(pendingWidth.W)))
  private val hazardBits = 1 << triggerHashBits
  private val possibleTriggers = Reg(Vec(recorderSets, UInt(hazardBits.W)))
  private def trainingSet(pc: UInt): UInt = pc(log2Ceil(recorderSets) - 1, 0)
  private val loadPC = pcHash(io.load.bits.pc)
  private val loadSet = trainingSet(loadPC)
  private val loadHash = triggerHash(io.load.bits.target.line)
  private val historyEntries = math.min(recorderSets, 1 << log2Ceil(maxPending))
  private val historyIndex = loadSet(log2Ceil(historyEntries) - 1, 0)
  private class InputHistory extends Bundle {
    val tagPC = UInt((PcBits - log2Ceil(historyEntries)).W)
    val lineHash = UInt(triggerHashBits.W)
  }
  private val history = Reg(Vec(historyEntries, new InputHistory))
  private val historyValid = RegInit(VecInit.fill(historyEntries)(false.B))
  private val historyTag = loadPC(PcBits - 1, log2Ceil(historyEntries))
  private val previousHash = history(historyIndex).lineHash
  private val sameStream = historyValid(historyIndex) && history(historyIndex).tagPC === historyTag
  recorder.io.probeSetFromEngine := loadSet
  private val recorderTriggers = recorder.io.partialTriggersToEngine.map { tag =>
    Mux(tag.valid, UIntToOH(tag.bits, hazardBits), 0.U)
  }.reduce(_ | _)
  private val trainingPending = pendingTraining(loadSet).orR
  private val canOverlap = sameStream && !possibleTriggers(loadSet)(loadHash) &&
    pendingTraining(loadSet) < maxPending.U

  // An admission snapshots both paths together. Training is independent
  // of Meta once the load has been accepted.
  private val trainInput = trainQueue.io.enq
  private val queryInput = pendingQueryQueue.io.enq
  private val recordToInstall = recordToMetaQueue
  conf.io.lookupPCFromEngine(0) := loadPC
  conf.io.lookupPCFromEngine(1) := recordToInstall.bits.pc
  private val loadConfidence = conf.io.lookupToEngine(0)
  private val installConfidence = conf.io.lookupToEngine(1)
  private val loadAllowed = (!trainingPending || canOverlap) && !cancelReplay
  private val loadEligible = io.load.valid && loadAllowed
  io.load.ready := loadAllowed && trainInput.ready && queryInput.ready
  io.querySpaceBlocked := loadEligible && trainInput.ready && !queryInput.ready
  trainInput.valid := loadEligible && queryInput.ready
  trainInput.bits.pc := loadPC
  trainInput.bits.kind := io.load.bits.kind
  trainInput.bits.roles := loadConfidence.roles
  trainInput.bits.target := io.load.bits.target
  trainInput.bits.bypassSampler := loadConfidence.canBypassSampler
  queryInput.valid := loadEligible && trainInput.ready
  queryInput.bits.context := io.load.bits.context
  queryInput.bits.pc := loadPC
  queryInput.bits.trigger := io.load.bits.target.line
  queryInput.bits.kind := io.load.bits.kind
  queryInput.bits.roles := loadConfidence.roles
  queryInput.bits.lowIssue := loadConfidence.issue < InitialScore.U
  assert(io.load.fire === trainInput.fire && io.load.fire === queryInput.fire)

  private val metaArbiter = Module(new RRArbiter(new MetaCommand, if (feedbackRRPV) 3 else 2))
  for (port <- metaArbiter.io.in) {
    port.bits := 0.U.asTypeOf(port.bits)
  }
  metaReqQueue.io.enq <> metaArbiter.io.out
  private val queuedQuery = pendingQueryQueue.io.deq
  private val queryCommand = metaArbiter.io.in(0)
  queryCommand.valid := queuedQuery.valid
  queuedQuery.ready := queryCommand.ready
  queryCommand.bits.context := queuedQuery.bits.context
  queryCommand.bits.op := TemporalMetaOp.Query
  queryCommand.bits.record.pc := queuedQuery.bits.pc
  queryCommand.bits.record.trigger := queuedQuery.bits.trigger
  queryCommand.bits.record.kind := queuedQuery.bits.kind
  queryCommand.bits.record.roles := queuedQuery.bits.roles
  queryCommand.bits.lowIssue := queuedQuery.bits.lowIssue

  // Count the queries already waiting when this record reaches the head.
  // This orders its own load before installation, even with Meta stalled.
  // The Recorder fence rejects younger loads whose query must see this install.
  private val installHeadSeen = RegInit(false.B)
  private val queriesBeforeInstall = Reg(UInt(log2Ceil(pendingQueryQueue.entries + 1).W))
  private val olderQueries = Mux(installHeadSeen, queriesBeforeInstall, pendingQueryQueue.io.count)
  private val installCommand = metaArbiter.io.in(1)
  private val lowMetaScore = installConfidence.meta < InitialScore.U
  private val shouldInstall = !lowMetaScore || metaProbe.andR
  installCommand.valid := recordToInstall.valid && shouldInstall && !olderQueries.orR
  installCommand.bits.op := TemporalMetaOp.Install
  installCommand.bits.record := recordToInstall.bits
  installCommand.bits.installConfidence := installConfidence.installConfidence
  recordToInstall.ready := !shouldInstall || (!olderQueries.orR && installCommand.ready)
  when(recordToInstall.fire) {
    installHeadSeen := false.B
    when(lowMetaScore) { metaProbe := metaProbe + 1.U }
  }.elsewhen(recordToInstall.valid) {
    installHeadSeen := true.B
    queriesBeforeInstall := olderQueries - (olderQueries.orR && queuedQuery.fire)
  }

  // The feedback-driven directory operation is elaborated only for the
  // reference policy. All policies still apply the feedback to Confidence.
  private val feedbackPC = feedbackQueue.bits.owner.pc
  if (feedbackRRPV) {
    val feedbackCommand = metaArbiter.io.in(2)
    feedbackCommand.valid := feedbackQueue.valid && feedbackQueue.bits.adjustRecord
    feedbackQueue.ready := !feedbackQueue.bits.adjustRecord || feedbackCommand.ready
    feedbackCommand.bits.op := TemporalMetaOp.Feedback
    feedbackCommand.bits.record.pc := feedbackPC
    feedbackCommand.bits.recordRef := feedbackQueue.bits.owner.record
    feedbackCommand.bits.priority := feedbackQueue.bits.priority
    feedbackCommand.bits.feedbackEpoch := feedbackQueue.bits.owner.wrapEpoch
  } else {
    feedbackQueue.ready := true.B
  }

  // Match Meta replies in order and sample the low-score probe on issue.
  private val command = metaReqQueue.io.deq
  private val query = command.bits.op === TemporalMetaOp.Query
  private val staleEpoch = feedbackRRPV.B &&
    command.bits.op === TemporalMetaOp.Feedback && command.bits.feedbackEpoch =/= wrapEpoch
  private val lowPending = RegInit(false.B)
  private val probeReady = !query || !command.bits.lowIssue || !lowPending
  private val canIssue = metaReqSeqRespQueue.io.enq.ready && probeReady && !io.generationWrap.valid
  private val request = meta.io.requestFromEngine
  request.valid := command.valid && canIssue && !staleEpoch
  command.ready := !io.generationWrap.valid && (staleEpoch || (canIssue && request.ready))
  request.bits.op := command.bits.op
  request.bits.record := command.bits.record
  request.bits.recordRef := command.bits.recordRef
  request.bits.priority := command.bits.priority
  request.bits.installConfidence := command.bits.installConfidence
  request.bits.allowReplay := !cancelReplay && (!command.bits.lowIssue || issueProbe.andR)
  metaReqSeqRespQueue.io.enq.valid := request.fire
  metaReqSeqRespQueue.io.enq.bits.context := command.bits.context
  metaReqSeqRespQueue.io.enq.bits.op := command.bits.op
  metaReqSeqRespQueue.io.enq.bits.pc := command.bits.record.pc
  metaReqSeqRespQueue.io.enq.bits.lowIssue := command.bits.lowIssue
  metaReqSeqRespQueue.io.enq.bits.wrapEpoch := wrapEpoch

  private val pending = metaReqSeqRespQueue.io.deq
  private val reply = meta.io.responseToEngine
  private val loadReply = pending.bits.op === TemporalMetaOp.Query
  private val needsHit = loadReply && reply.bits.hit
  private val canFinish = !needsHit || potentialPrefetchQueue.io.enq.ready
  reply.ready := pending.valid && canFinish
  pending.ready := reply.valid && canFinish
  queryResponse := reply.fire && loadReply
  potentialPrefetchQueue.io.enq.valid := reply.fire && needsHit
  potentialPrefetchQueue.io.enq.bits.replay := reply.bits.success
  potentialPrefetchQueue.io.enq.bits.snapshot.context := pending.bits.context
  potentialPrefetchQueue.io.enq.bits.snapshot.record := reply.bits.record
  potentialPrefetchQueue.io.enq.bits.snapshot.recordRef := reply.bits.recordRef
  potentialPrefetchQueue.io.enq.bits.snapshot.wrapEpoch := pending.bits.wrapEpoch

  when(queryResponse && pending.bits.lowIssue) {
    lowPending := false.B
    when(reply.bits.hit) { issueProbe := issueProbe + 1.U }
  }
  when(request.fire && query && command.bits.lowIssue) { lowPending := true.B }

  training.io.loadFromEngine <> trainQueue.io.deq
  if (recorderQueueDepth > 0) {
    val pairToRecorderQueue = Queue(training.io.pairToRecorder, recorderQueueDepth, pipe = true, flow = true)
    recorder.io.pairFromTraining <> pairToRecorderQueue
  } else {
    recorder.io.pairFromTraining <> training.io.pairToRecorder
  }

  // Touch every hit. A replayed hit also starts the sender, which charges
  // the number of candidates accepted at its output.
  private val hit = potentialPrefetchQueue.io.deq
  private val sendHit = hit.bits.replay && !cancelReplay
  hit.ready := !sendHit || qualifiedPrefetchQueue.io.enq.ready
  qualifiedPrefetchQueue.io.enq.valid := hit.valid && sendHit
  qualifiedPrefetchQueue.io.enq.bits := hit.bits.snapshot

  private val replay = qualifiedPrefetchQueue.io.deq
  private val sent = RegInit(0.U(log2Ceil(RecordLength + 1).W))
  private val index = RegInit(0.U(log2Ceil(RecordLength).W))
  private val record = replay.bits.record
  private val target = record.targets(index)
  private val skip = cancelReplay || target.line === record.trigger
  private val last = cancelReplay || (index +& 1.U) === record.length
  private val advanceSender = replay.valid && (skip || io.candidate.ready)
  private val accepted = sent + io.candidate.fire
  io.candidate.valid := replay.valid && !skip
  io.candidate.bits.target := target
  io.candidate.bits.owner.context := replay.bits.context
  io.candidate.bits.owner.pc := record.pc
  io.candidate.bits.owner.record := replay.bits.recordRef
  io.candidate.bits.owner.wrapEpoch := replay.bits.wrapEpoch
  replay.ready := last && (skip || io.candidate.ready)
  when(advanceSender) {
    sent := Mux(last, 0.U, accepted)
    index := Mux(last, 0.U, index + 1.U)
  }

  // The Conf ports have no shared ready. Fixed port order gives a
  // deterministic update when several events touch the same set.
  private val dependence = io.dependenceFromLLDP
  dependence.ready := true.B
  private val producerPC = pcHash(dependence.bits.producerPC)
  private val consumerPC = pcHash(dependence.bits.consumerPC)
  private val sameDependencePC = producerPC === consumerPC
  private def updateConfidence(port: Int, valid: Bool, pc: UInt, op: TemporalConfOp.Type): TemporalConfUpdate = {
    val update = conf.io.updateFromEngine(port)
    update.valid := valid
    update.bits := 0.U.asTypeOf(update.bits)
    update.bits.pc := pc
    update.bits.op := op
    update.bits
  }
  updateConfidence(0, dependence.fire, producerPC, TemporalConfOp.Mark).roles :=
    Mux(sameDependencePC, bothRoles.U, producerRole.U)
  updateConfidence(1, dependence.fire && !sameDependencePC, consumerPC, TemporalConfOp.Mark).roles := consumerRole.U
  updateConfidence(2, recordToInstall.fire, recordToInstall.bits.pc, TemporalConfOp.Touch)
  updateConfidence(3, hit.fire, hit.bits.snapshot.record.pc, TemporalConfOp.Touch)
  updateConfidence(4, replay.fire && accepted.orR, record.pc, TemporalConfOp.Issued).issued := accepted
  private val feedbackUpdate = updateConfidence(5, feedbackQueue.fire, feedbackPC, TemporalConfOp.Feedback)
  feedbackUpdate.legacyUseful := feedbackQueue.bits.legacyUseful
  feedbackUpdate.legacyTimely := feedbackQueue.bits.legacyTimely
  feedbackUpdate.sent := feedbackQueue.bits.sent
  feedbackUpdate.useful := feedbackQueue.bits.useful
  feedbackUpdate.timely := feedbackQueue.bits.timely
  io.issuedMiss := conf.io.issuedMissToEngine

  // Close the Recorder fence when a load finishes without a record or
  // when its record is rejected or fully installed.
  private val installRejected = recordToInstall.fire && !shouldInstall
  private val installFinished = reply.fire && pending.bits.op === TemporalMetaOp.Install

  private def trainingMask(valid: Bool, pc: UInt): UInt =
    Mux(valid, UIntToOH(trainingSet(pc), recorderSets), 0.U)
  private val filterMiss = training.io.filterMissToEngine
  private val samplerDiscard = training.io.samplerDiscardToEngine
  private val pairCommitted = recorder.io.committedPairToEngine
  private val completions = Seq(
    trainingMask(filterMiss.valid, filterMiss.bits),
    trainingMask(samplerDiscard.valid, samplerDiscard.bits),
    trainingMask(pairCommitted.valid, pairCommitted.bits),
    trainingMask(installRejected, recordToInstall.bits.pc),
    trainingMask(installFinished, pending.bits.pc))
  private val newLoad = trainingMask(io.load.fire, loadPC)
  for (set <- 0 until recorderSets) {
    val done = PopCount(completions.map(_(set)))
    when(newLoad(set) || done.orR) {
      assert(pendingTraining(set) >= done)
      pendingTraining(set) := pendingTraining(set) + newLoad(set) - done
    }
  }

  // A new stream can have an unknown Filter.last. Serialize its first
  // sample, then track possible trigger hashes for later loads of that PC.
  when(io.load.fire) {
    val seed = Mux(sameStream, recorderTriggers | UIntToOH(previousHash, hazardBits), Fill(hazardBits, true.B))
    possibleTriggers(loadSet) := Mux(trainingPending, possibleTriggers(loadSet), seed) | UIntToOH(loadHash, hazardBits)
    historyValid(historyIndex) := true.B
    history(historyIndex).tagPC := historyTag
    history(historyIndex).lineHash := loadHash
  }

  io.trainPair := training.io.pairToRecorder.fire
  io.bypass := training.io.bypassToEngine
  io.metaHit := reply.fire && needsHit
  io.install := installFinished && reply.bits.success
  io.staleFeedback := reply.fire && pending.bits.op === TemporalMetaOp.Feedback && !reply.bits.success
}
