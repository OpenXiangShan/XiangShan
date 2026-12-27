package xiangshan.mem.prefetch.temporal

import xiangshan.mem.prefetch.lldp.LLDPDependencePCs
import xiangshan.mem.prefetch.temporal.TPPolicy._
import chisel3._
import chisel3.util._
import utility.ReplacementPolicy

private[xiangshan] class TPOwner extends Bundle {
  val pc = UInt(TPAddress.hashedPCBits.W)
  val record = new TPRecordRef
  val wrapEpoch = UInt(wrapEpochBits.W)
  val probeRef = new TPProbeRef
}

private[xiangshan] class TPFeedback extends Bundle {
  val owner = new TPOwner
  val sent = Bool()
  val useful = Bool()
  val timely = Bool()
  val legacyUseful = Bool()
  val legacyTimely = Bool()
  val adjustRecord = Bool()
  val priority = UInt(replacementBits.W)
  val probeTerminal = Bool()
}

private[prefetch] class TPCandidate(lineBits: Int, aliasBits: Int, cooperation: Boolean = false) extends Bundle {
  val target = new TPLine(lineBits, aliasBits)
  val owner = new TPOwner
  val toL2 = Bool()
  val coopOwner = Option.when(cooperation)(Valid(UInt(12.W)))
}

private[prefetch] class TPEngine(
  lineBits: Int,
  aliasBits: Int,
  virtualPCBits: Int,
  samplerSets: Int,
  samplerWays: Int,
  recorderSets: Int,
  confWays: Int,
  metaSets: Int = defaultMetaSets,
  metaWays: Int = defaultMetaWays,
  compactSlots: Int = defaultCompactSlots,
  fullSlots: Int = defaultFullSlots,
  sameCycleMetaCommit: Boolean = true,
  recorderQueueDepth: Int = 0,
  metaReqQueueDepth: Int = defaultMetaReqQueueDepth,
  replacementPolicy: TPMetaReplacement = TPMetaReplacement.default,
  cooperation: Boolean = false,
  probeSlots: Int = probeEligibilitySlots,
  enableProbeCredit: Boolean = true,
  withTier: Boolean = false,
  observeTraffic: Boolean = false
) extends Module {
  import TPAddress._

  val io = IO(new Bundle {
    val tailTier = Option.when(withTier)(Input(UInt(2.W)))
    val load = Flipped(Decoupled(new Bundle {
      val pc = UInt(virtualPCBits.W)
      val kind = UInt(kindBits.W)
      val target = new TPLine(lineBits, aliasBits)
      val stale = Bool()
      val joint = Option.when(cooperation)(new TPJointDemand)
    }))
    val jointEnable = Input(Bool())
    val peek = Option.when(cooperation)(Flipped(Decoupled(new TPPeek(lineBits, virtualPCBits))))
    val result = Option.when(cooperation)(Valid(new TPJointResult(lineBits, aliasBits, virtualPCBits)))
    val resultEligible = Output(Bool())
    val roleless = Output(new TPRolelessStats)
    val dependenceFromLLDP = Flipped(Decoupled(new LLDPDependencePCs(virtualPCBits)))
    val feedbackFromL1 = Flipped(Decoupled(new TPFeedback))
    val candidate = Decoupled(new TPCandidate(lineBits, aliasBits, cooperation))
    val candidateRejected = Input(Bool())
    val probe = new TPProbeL1Ports
    val senderProbeRelease = Flipped(Vec(probeSenderReleasePorts, Valid(new TPProbeRef)))
    val probeStats = Output(new TPProbeEligibilityStats)
    val probeScore = Output(UInt(scoreBits.W))
    val traffic = Option.when(observeTraffic)(Output(UInt(8.W)))
    val creditStats = Output(new TPConfProbeStats)
    val flush = Input(Bool())
    val pause = Input(Bool())
    val generationWrap = Decoupled(UInt(directorySlotBits.W))
    val trainPair = Output(Bool())
    val metaHit = Output(Bool())
    val install = Output(Bool())
    val bypass = Output(Bool())
    val staleFeedback = Output(Bool())
    val querySpaceBlocked = Output(Bool())
    val issuedMiss = Output(UInt(log2Ceil(TPConfidence.updatePorts + 1).W))
  })

  private val training = Module(new TPTraining(lineBits, aliasBits, samplerSets, samplerWays))
  private val recorder = Module(new TPRecorder(recorderSets, lineBits, aliasBits))
  private val meta = Module(new TPMeta(lineBits, aliasBits, metaSets, metaWays, compactSlots, fullSlots,
    sameCycleMetaCommit, replacementPolicy))
  private val conf = Module(new TPConfidence(confWays))
  private val probeEligibility = Module(new TPProbeEligibility(slots = probeSlots))

  private val maxPendingQueries = pendingQueryQueueDepth + metaReqQueueDepth + eventQueueDepth

  private class MetaCommand extends Bundle {
    val op = TPMetaOp()
    val record = new TPRecord(lineBits, aliasBits, hashedPCBits)
    val ref = new TPRecordRef
    val priority = UInt(replacementBits.W)
    val feedbackEpoch = UInt(wrapEpochBits.W)
    val installConfidence = TPInstallConfidence()
    val lowIssue = Bool()
    val probeConf = new TPConfIdentity
    val degree = UInt(degreeBits.W)
    val readForCooperation = Bool()
    val stale = Bool()
  }
  private class LoadQuery extends Bundle {
    val pc = UInt(hashedPCBits.W)
    val trigger = UInt(lineBits.W)
    val kind = UInt(kindBits.W)
    val roles = UInt(roleBits.W)
    val lowIssue = Bool()
    val probeConf = new TPConfIdentity
    val degree = UInt(degreeBits.W)
    val peek = Bool()
    val readForCooperation = Bool()
    val stale = Bool()
  }
  private class MetaPending extends Bundle {
    val op = TPMetaOp()
    val pc = UInt(hashedPCBits.W)
    val lowIssue = Bool()
    val probeRequested = Bool()
    val probeToken = UInt(probeTokenBits.W)
    val probeConf = new TPConfIdentity
    val degree = UInt(degreeBits.W)
    val allowReplay = Bool()
    val wrapEpoch = UInt(wrapEpochBits.W)
    val stale = Bool()
  }
  private class Hit extends Bundle {
    val snapshot = new TPReplayGroup(lineBits, aliasBits)
    val replay = Bool()
  }

  private val pendingQueryQueue = Module(new Queue(new LoadQuery, pendingQueryQueueDepth, pipe = true))
  private val metaReqQueue = Module(new Queue(new MetaCommand, metaReqQueueDepth, pipe = true))
  private val metaReqSeqRespQueue = Module(new Queue(new MetaPending, eventQueueDepth))
  // Keep hits draining even during backoff so every hit still touches the
  // confidence table.  A FIFO watermark invalidates only replay eligibility.
  private val potentialPrefetchQueue = Module(new Queue(new Hit, eventQueueDepth))
  private val qualifiedPrefetchQueue = Module(new Queue(new TPReplayGroup(lineBits, aliasBits),
    eventQueueDepth, hasFlush = true))
  private val trainQueue = Module(new Queue(new TPTrainingLoad(lineBits, aliasBits), eventQueueDepth, pipe = true))
  private val feedbackQueue = Queue(io.feedbackFromL1, eventQueueDepth)
  private val recordToMetaQueue = Queue(recorder.io.recordToEngine, resultQueueDepth)
  private val feedbackRRPV = replacementPolicy == TPMetaReplacement.FeedbackRRPV

  private val lowHitCount = RegInit(0.U(probeCounterBits.W))
  private val probeTokenCounter = RegInit(0.U(probeTokenBits.W))
  private val metaProbe = RegInit(0.U(probeCounterBits.W))
  private val wrapEpoch = RegInit(0.U(wrapEpochBits.W))
  io.generationWrap <> meta.io.generationWrapToEngine
  when(io.generationWrap.fire) { wrapEpoch := wrapEpoch + 1.U }

  // Follow each in-flight snapshot across every FIFO boundary, including
  // same-cycle replacements. The fences invalidate optional credit only.
  private val recordReplacement = meta.io.installedReplacementToEngine
  private val allocations = conf.io.allocationEvents
  private val staleLoadConf = TPProbeFence.conf(pendingQueryQueue, pendingQueryQueue.io.enq.bits.probeConf, allocations)
  private val staleCommandConf = TPProbeFence.conf(metaReqQueue, metaReqQueue.io.enq.bits.probeConf, allocations)
  private val stalePendingConf = TPProbeFence.conf(metaReqSeqRespQueue, metaReqSeqRespQueue.io.enq.bits.probeConf, allocations)
  private val hitSnapshot = potentialPrefetchQueue.io.enq.bits.snapshot
  private val staleHitConf = TPProbeFence.conf(potentialPrefetchQueue, hitSnapshot.probe.conf, allocations)
  private val staleHitRecord = TPProbeFence.record(potentialPrefetchQueue, hitSnapshot.ref, recordReplacement)
  private val replaySnapshot = qualifiedPrefetchQueue.io.enq.bits
  private val staleReplayConf = TPProbeFence.conf(qualifiedPrefetchQueue, replaySnapshot.probe.conf, allocations)
  private val staleReplayRecord = TPProbeFence.record(qualifiedPrefetchQueue, replaySnapshot.ref, recordReplacement)

  // A flush cancels sending immediately. Wait for the previously accepted
  // queries and replay queues to drain before admitting a new load.
  private val queryResponse = Wire(Bool())
  private val queryAccepted = pendingQueryQueue.io.enq.fire
  private val queryIssued = Wire(Bool())
  private val pendingQueries = RegInit(0.U(log2Ceil(maxPendingQueries + 1).W))
  private val unissuedQueries = RegInit(0.U(log2Ceil(maxPendingQueries + 1).W))
  // Queries and their Meta responses are strictly ordered. Count the prefix
  // admitted before or during the last pause; per-query stale bits carry that
  // prefix and any stale upstream queue entries through the pipelines.
  private val staleResponses = RegInit(0.U(log2Ceil(maxPendingQueries + 1).W))
  private val staleIssues = RegInit(0.U(log2Ceil(maxPendingQueries + 1).W))
  private val nextPendingQueries = pendingQueries + queryAccepted - queryResponse
  private val nextUnissuedQueries = unissuedQueries + queryAccepted - queryIssued
  when(io.pause) {
    staleResponses := nextPendingQueries
    staleIssues := nextUnissuedQueries
  }.otherwise {
    when(queryResponse && staleResponses.orR) { staleResponses := staleResponses - 1.U }
    when(queryIssued && staleIssues.orR) { staleIssues := staleIssues - 1.U }
  }
  when(queryAccepted || queryResponse) { pendingQueries := nextPendingQueries }
  when(queryAccepted || queryIssued) { unissuedQueries := nextUnissuedQueries }
  when(queryResponse) { assert(pendingQueries.orR) }
  when(queryIssued) { assert(unissuedQueries.orR) }
  assert(pendingQueries <= maxPendingQueries.U + 1.U)
  assert(unissuedQueries <= maxPendingQueries.U + 1.U)
  assert(staleResponses <= pendingQueries)
  assert(staleIssues <= unissuedQueries)
  private val draining = RegInit(false.B)
  private val cancelReplay = io.flush || draining
  // Accuracy backoff cancels only sending. Keep accepting loads, training,
  // updating confidence and returning demand metadata for LLDP field replay.
  private val cancelSend = cancelReplay || io.pause
  private val drainOutstanding = pendingQueries.orR || pendingQueryQueue.io.deq.valid ||
    metaReqSeqRespQueue.io.count.orR || potentialPrefetchQueue.io.count.orR ||
    qualifiedPrefetchQueue.io.count.orR
  when(io.flush) { draining := true.B }
    .elsewhen(!drainOutstanding) { draining := false.B }
  private val replayWindow = !io.pause && !cancelReplay

  // A younger lookup must see a related record produced by an earlier load,
  // including a record evicted from the other way of the same Recorder set.
  private val maxPending = maxPendingTrainingPerSet
  private val pendingWidth = log2Ceil(maxPending + 1)
  private val pendingTraining = RegInit(VecInit.fill(recorderSets)(0.U(pendingWidth.W)))
  private val hazardBits = 1 << triggerHashBits
  private val possibleTriggers = Reg(Vec(recorderSets, UInt(hazardBits.W)))
  private def trainingSet(pc: UInt): UInt = pc(log2Ceil(recorderSets) - 1, 0)
  private val loadPC = hashPC(io.load.bits.pc)
  private val loadSet = trainingSet(loadPC)
  private val loadHash = triggerHash(io.load.bits.target.line)
  private val historyEntries = math.min(recorderSets, 1 << log2Ceil(maxPending))
  private class InputHistory extends Bundle {
    val tagPC = UInt(hashedPCBits.W)
    val lineHash = UInt(triggerHashBits.W)
  }
  private val history = Reg(Vec(historyEntries, new InputHistory))
  private val historyValid = RegInit(VecInit.fill(historyEntries)(false.B))
  private val historyHits = VecInit(history.zip(historyValid).map { case (entry, present) =>
    present && entry.tagPC === loadPC
  })
  private val sameStream = historyHits.asUInt.orR
  private val historyReplacement = ReplacementPolicy.fromString("plru", historyEntries)
  private val historyEmpty = ~historyValid.asUInt
  private val historyIndex = Mux(sameStream, OHToUInt(historyHits),
    Mux(historyEmpty.orR, PriorityEncoder(historyEmpty), historyReplacement.way))
  private val previousHash = Mux1H(historyHits, history.map(_.lineHash))
  recorder.io.probeSetFromEngine := loadSet
  private val recorderTriggers = recorder.io.partialTriggersToEngine.map { tag =>
    Mux(tag.valid, UIntToOH(tag.bits, hazardBits), 0.U)
  }.reduce(_ | _)
  private val trainingPending = pendingTraining(loadSet).orR
  private val canOverlap = sameStream && !possibleTriggers(loadSet)(loadHash) &&
    pendingTraining(loadSet) < maxPending.U

  // All demand samples query Meta. Only loads admitted by the training gate
  // create a Recorder fence or change the Filter's endpoint history.
  private val trainInput = trainQueue.io.enq
  private val queryInput = pendingQueryQueue.io.enq
  private val recordToInstall = recordToMetaQueue
  conf.io.lookupPCFromEngine(0) := loadPC
  conf.io.lookupPCFromEngine(1) := recordToInstall.bits.pc
  private val loadConfidence = conf.io.lookupToEngine(0)
  private val installConfidence = conf.io.lookupToEngine(1)
  private val jointEnable = cooperation.B && io.jointEnable
  private val skipTraining = if (cooperation) {
    val roleless = Module(new TPRoleless)
    roleless.io.enable := jointEnable
    roleless.io.hit := !io.load.bits.joint.get.miss
    roleless.io.conf := loadConfidence
    roleless.io.accepted := io.load.fire
    io.roleless := roleless.io.stats
    roleless.io.skip
  } else {
    io.roleless := 0.U.asTypeOf(io.roleless)
    false.B
  }
  private val trainReady = skipTraining || trainInput.ready
  private val loadAllowed = (!trainingPending || canOverlap) && !cancelReplay
  private val loadEligible = io.load.valid && loadAllowed

  // Share the ordered Query path with read-only LLDP hints. A peek never
  // participates in the training, confidence or native replay pipelines.
  private val selectPeek = io.peek.map { peek =>
    val preferPeek = RegInit(false.B)
    val grant = jointEnable && !cancelReplay && (preferPeek || !loadEligible || !trainReady)
    peek.ready := grant && queryInput.ready
    when(queryAccepted) { preferPeek := !peek.fire }
    grant && peek.valid
  }.getOrElse(false.B)
  io.load.ready := loadAllowed && trainReady && queryInput.ready && !selectPeek
  io.querySpaceBlocked := loadEligible && trainReady && !queryInput.ready
  trainInput.valid := loadEligible && queryInput.ready && !selectPeek && !skipTraining
  trainInput.bits.pc := loadPC
  trainInput.bits.kind := io.load.bits.kind
  trainInput.bits.roles := loadConfidence.roles
  trainInput.bits.target := io.load.bits.target
  trainInput.bits.bypassSampler := loadConfidence.canBypassSampler
  // Epochs count every observed demand, including sampled-out hits.
  private val acceptedLoads = RegInit(0.U(sampleCountBits.W))
  private val nextAcceptedLoads = acceptedLoads + 1.U
  trainInput.bits.epoch := nextAcceptedLoads(sampleCountBits - 1, epochIntervalBits)
  when(io.load.fire) { acceptedLoads := nextAcceptedLoads }
  queryInput.valid := selectPeek || (loadEligible && trainReady)
  queryInput.bits.pc := loadPC
  queryInput.bits.trigger := io.load.bits.target.line
  queryInput.bits.kind := io.load.bits.kind
  queryInput.bits.roles := loadConfidence.roles
  queryInput.bits.lowIssue := !selectPeek && loadConfidence.issue < initialScore.U
  queryInput.bits.probeConf := loadConfidence.conf
  queryInput.bits.degree := Mux(selectPeek, 0.U, loadConfidence.degree)
  queryInput.bits.peek := selectPeek
  queryInput.bits.readForCooperation := jointEnable && !selectPeek &&
    io.load.bits.joint.map(demand => demand.miss && demand.fieldValid).getOrElse(false.B)
  private val peekStale = io.peek.map(_.bits.stale).getOrElse(false.B)
  queryInput.bits.stale := io.pause || Mux(selectPeek, peekStale, io.load.bits.stale)
  assert((io.load.fire && !skipTraining) === trainInput.fire)
  assert((io.load.fire || selectPeek && queryInput.ready) === queryAccepted)

  // The command path hashes the PC. Carry the original PC and demand data
  // in order alongside the queries, without duplicating them on installs.
  private val contexts = io.peek.map { peek =>
    val queue = Module(new Queue(new TPJointContext(aliasBits, virtualPCBits), maxPendingQueries, pipe = true))
    val demand = io.load.bits.joint.get
    when(selectPeek) {
      queryInput.bits.pc := hashPC(peek.bits.pc)
      queryInput.bits.trigger := peek.bits.line
      queryInput.bits.roles := 0.U
      queryInput.bits.kind := 0.U
      queryInput.bits.probeConf := 0.U.asTypeOf(new TPConfIdentity)
    }
    queue.io.enq.valid := queryAccepted
    queue.io.enq.bits.pc := Mux(selectPeek, peek.bits.pc, io.load.bits.pc)
    queue.io.enq.bits.alias := io.load.bits.target.alias
    queue.io.enq.bits.resident := selectPeek && peek.bits.resident
    queue.io.enq.bits.miss := !selectPeek && demand.miss
    queue.io.enq.bits.producer := !selectPeek && loadConfidence.roles(0)
    queue.io.enq.bits.field := demand.field
    queue.io.enq.bits.fieldValid := !selectPeek && demand.fieldValid
    queue.io.enq.bits.tpData.valid := !selectPeek && demand.tpData.valid
    queue.io.enq.bits.tpData.bits := demand.tpData.bits
    queue.io.deq.ready := queryResponse
    when(queryAccepted) { assert(queue.io.enq.ready) }
    when(queryResponse) { assert(queue.io.deq.valid) }
    queue.io.deq.bits
  }

  private val metaArbiter = Module(new RRArbiter(new MetaCommand, if (feedbackRRPV) 3 else 2))
  for (port <- metaArbiter.io.in) {
    port.bits := 0.U.asTypeOf(port.bits)
  }
  metaReqQueue.io.enq <> metaArbiter.io.out
  private val queuedQuery = pendingQueryQueue.io.deq
  private val queryCommand = metaArbiter.io.in(0)
  queryCommand.valid := queuedQuery.valid
  queuedQuery.ready := queryCommand.ready
  queryCommand.bits.op := Mux(queuedQuery.bits.peek, TPMetaOp.Peek, TPMetaOp.Query)
  queryCommand.bits.record.pc := queuedQuery.bits.pc
  queryCommand.bits.record.trigger := queuedQuery.bits.trigger
  queryCommand.bits.record.kind := queuedQuery.bits.kind
  queryCommand.bits.record.roles := queuedQuery.bits.roles
  queryCommand.bits.lowIssue := queuedQuery.bits.lowIssue
  queryCommand.bits.probeConf := queuedQuery.bits.probeConf
  when(staleLoadConf) { queryCommand.bits.probeConf.valid := false.B }
  queryCommand.bits.degree := queuedQuery.bits.degree
  queryCommand.bits.readForCooperation := queuedQuery.bits.readForCooperation
  queryCommand.bits.stale := queuedQuery.bits.stale

  // Count the queries already waiting when this record reaches the head.
  // This orders its own load before installation, even with Meta stalled.
  // The Recorder fence rejects younger loads whose query must see this install.
  private val installHeadSeen = RegInit(false.B)
  private val queriesBeforeInstall = Reg(UInt(log2Ceil(pendingQueryQueue.entries + 1).W))
  private val olderQueries = Mux(installHeadSeen, queriesBeforeInstall, pendingQueryQueue.io.count)
  private val installCommand = metaArbiter.io.in(1)
  private val lowMetaScore = installConfidence.meta < initialScore.U
  private val shouldInstall = !lowMetaScore || metaProbe.andR
  installCommand.valid := recordToInstall.valid && shouldInstall && !olderQueries.orR
  installCommand.bits.op := TPMetaOp.Install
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
    feedbackCommand.bits.op := TPMetaOp.Feedback
    feedbackCommand.bits.record.pc := feedbackPC
    feedbackCommand.bits.ref := feedbackQueue.bits.owner.record
    feedbackCommand.bits.priority := feedbackQueue.bits.priority
    feedbackCommand.bits.feedbackEpoch := feedbackQueue.bits.owner.wrapEpoch
  } else {
    feedbackQueue.ready := true.B
  }

  // Match Meta replies in order and sample the low-score probe on issue.
  private val command = metaReqQueue.io.deq
  private val query = command.bits.op === TPMetaOp.Query
  private val commandStale = command.bits.stale || staleIssues.orR || io.pause
  private val staleEpoch = feedbackRRPV.B &&
    command.bits.op === TPMetaOp.Feedback && command.bits.feedbackEpoch =/= wrapEpoch
  private val lowPending = RegInit(false.B)
  private val probeReady = !query || !command.bits.lowIssue || !lowPending
  private val canIssue = metaReqSeqRespQueue.io.enq.ready && probeReady && !io.generationWrap.valid
  private val request = meta.io.requestFromEngine
  request.valid := command.valid && canIssue && !staleEpoch
  command.ready := !io.generationWrap.valid && (staleEpoch || (canIssue && request.ready))
  request.bits.op := command.bits.op
  request.bits.record := command.bits.record
  request.bits.ref := command.bits.ref
  request.bits.priority := command.bits.priority
  request.bits.installConfidence := command.bits.installConfidence
  // TPMeta uses allowReplay as permission to fetch the payload. Replay
  // eligibility is tracked separately so pause never suppresses required
  // Peek/cooperation reads, while old queries cannot resume sending.
  private val allowReplay = query && replayWindow && !commandStale &&
    (!command.bits.lowIssue || lowHitCount.andR)
  private val probeRequested = query && command.bits.lowIssue && allowReplay
  private val effectiveDegree = Mux(!allowReplay, 0.U,
    Mux(command.bits.lowIssue, 1.U, command.bits.degree))
  private val readPayload = !cancelReplay &&
    (command.bits.op === TPMetaOp.Peek || command.bits.readForCooperation || allowReplay)
  request.bits.allowReplay := readPayload
  metaReqSeqRespQueue.io.enq.valid := request.fire
  metaReqSeqRespQueue.io.enq.bits.op := command.bits.op
  metaReqSeqRespQueue.io.enq.bits.pc := command.bits.record.pc
  metaReqSeqRespQueue.io.enq.bits.lowIssue := command.bits.lowIssue
  metaReqSeqRespQueue.io.enq.bits.probeRequested := probeRequested
  metaReqSeqRespQueue.io.enq.bits.probeToken := probeTokenCounter
  metaReqSeqRespQueue.io.enq.bits.probeConf := command.bits.probeConf
  when(staleCommandConf) { metaReqSeqRespQueue.io.enq.bits.probeConf.valid := false.B }
  metaReqSeqRespQueue.io.enq.bits.degree := effectiveDegree
  metaReqSeqRespQueue.io.enq.bits.allowReplay := allowReplay
  metaReqSeqRespQueue.io.enq.bits.wrapEpoch := wrapEpoch
  metaReqSeqRespQueue.io.enq.bits.stale := commandStale
  queryIssued := request.fire && TPMetaOp.isRead(command.bits.op)
  when(request.fire && probeRequested) {
    probeTokenCounter := probeTokenCounter + 1.U
  }

  private val pending = metaReqSeqRespQueue.io.deq
  private val reply = meta.io.responseToEngine
  private val loadReply = pending.bits.op === TPMetaOp.Query
  private val needsHit = loadReply && reply.bits.hit
  private val canFinish = !needsHit || potentialPrefetchQueue.io.enq.ready
  reply.ready := pending.valid && canFinish
  pending.ready := reply.valid && canFinish
  queryResponse := reply.fire && TPMetaOp.isRead(pending.bits.op)
  private val responseStale = pending.bits.stale || staleResponses.orR || io.pause
  private val responseReplayEligible = replayWindow && !responseStale
  private val nativeReplay = loadReply && reply.bits.success && pending.bits.allowReplay &&
    responseReplayEligible
  private val issuedProbe = pending.bits.probeRequested && nativeReplay
  io.resultEligible := queryResponse && jointEnable && responseReplayEligible
  io.result.foreach { result =>
    val ctx = contexts.get
    result.valid := queryResponse && !cancelReplay && jointEnable
    result.bits.pc := ctx.pc
    result.bits.line := reply.bits.record.trigger
    result.bits.alias := ctx.alias
    result.bits.peek := pending.bits.op === TPMetaOp.Peek
    result.bits.resident := ctx.resident
    result.bits.miss := ctx.miss
    result.bits.producer := ctx.producer
    result.bits.field := ctx.field
    result.bits.fieldValid := ctx.fieldValid
    result.bits.tpData := ctx.tpData
    result.bits.hit := reply.bits.hit
    result.bits.replay := nativeReplay
    result.bits.length := Mux(reply.bits.success, reply.bits.record.length, 0.U)
    result.bits.targets := reply.bits.record.targets
  }
  potentialPrefetchQueue.io.enq.valid := reply.fire && needsHit
  potentialPrefetchQueue.io.enq.bits.replay := nativeReplay
  potentialPrefetchQueue.io.enq.bits.snapshot.record := reply.bits.record
  potentialPrefetchQueue.io.enq.bits.snapshot.ref := reply.bits.ref
  potentialPrefetchQueue.io.enq.bits.snapshot.wrapEpoch := pending.bits.wrapEpoch
  potentialPrefetchQueue.io.enq.bits.snapshot.degree := pending.bits.degree
  potentialPrefetchQueue.io.enq.bits.snapshot.probe.issueProbe := issuedProbe
  potentialPrefetchQueue.io.enq.bits.snapshot.probe.token := pending.bits.probeToken
  potentialPrefetchQueue.io.enq.bits.snapshot.probe.conf := pending.bits.probeConf
  potentialPrefetchQueue.io.enq.bits.snapshot.probe.record := reply.bits.ref
  when(stalePendingConf || meta.io.responseReplaced) { hitSnapshot.probe.conf.valid := false.B }

  when(queryResponse && pending.bits.lowIssue) {
    lowPending := false.B
    when(reply.bits.hit) { lowHitCount := lowHitCount + 1.U }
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
  private val staleHits = RegInit(0.U(log2Ceil(eventQueueDepth + 1).W))
  private val nextHitCount = potentialPrefetchQueue.io.count +
    potentialPrefetchQueue.io.enq.fire - hit.fire
  when(io.pause || io.flush) {
    staleHits := nextHitCount
  }.elsewhen(hit.fire && staleHits.orR) {
    staleHits := staleHits - 1.U
  }
  assert(staleHits <= potentialPrefetchQueue.io.count)
  private val sendHit = hit.valid && hit.bits.replay && !cancelSend && !staleHits.orR
  hit.ready := !sendHit || qualifiedPrefetchQueue.io.enq.ready
  qualifiedPrefetchQueue.io.enq.valid := hit.valid && sendHit
  qualifiedPrefetchQueue.io.enq.bits := hit.bits.snapshot
  when(staleHitConf || staleHitRecord) { replaySnapshot.probe.conf.valid := false.B }
  qualifiedPrefetchQueue.io.flush.get := io.pause || io.flush

  private val replayRouter = Module(new TPReplayRouter(
    lineBits, aliasBits, checkWidth = 1, cooperation = cooperation, withTier = withTier))
  replayRouter.io.tailTier.foreach(_ := io.tailTier.get)
  replayRouter.io.replay <> qualifiedPrefetchQueue.io.deq
  private val replayCandidate = replayRouter.io.candidate
  private val replayProbe = replayRouter.io.probe
  replayCandidate.ready := io.candidate.ready
  replayRouter.io.candidateRejected := io.candidateRejected
  replayRouter.io.pause := io.pause
  replayRouter.io.flush := io.flush
  replayRouter.io.stale := cancelSend

  // Native admission is the only point that allocates a bounded eligibility
  // slot.  A full table drops only the optional extra reward; it never
  // backpressures the candidate stream.
  private val admitProbe = replayCandidate.valid && io.candidate.ready &&
    !io.candidateRejected && !replayCandidate.bits.toL2 && replayProbe.issueProbe &&
    replayProbe.conf.valid && !staleReplayConf && !staleReplayRecord
  probeEligibility.io.allocate.valid := admitProbe && enableProbeCredit.B
  probeEligibility.io.allocate.bits := replayProbe
  probeEligibility.io.sent <> io.probe.sent
  probeEligibility.io.terminal <> io.probe.terminal
  for (port <- 0 until probeFeedbackReleasePorts) {
    probeEligibility.io.release(port) := io.probe.release(port)
  }
  for (port <- 0 until probeSenderReleasePorts) {
    probeEligibility.io.release(probeFeedbackReleasePorts + port) := io.senderProbeRelease(port)
  }
  private val terminalRef = feedbackQueue.bits.owner.probeRef
  probeEligibility.io.lookup.valid := feedbackQueue.fire && feedbackQueue.bits.probeTerminal && terminalRef.valid
  probeEligibility.io.lookup.bits := terminalRef
  probeEligibility.io.consume := probeEligibility.io.lookup
  probeEligibility.io.clear := io.flush || io.probe.clear
  io.probeStats := probeEligibility.io.stats
  io.creditStats := conf.io.probeStats
  io.probeScore := loadConfidence.issue
  for (port <- 0 until confUpdatePorts) {
    probeEligibility.io.invalidate(port).valid := conf.io.allocationEvents(port).valid
    probeEligibility.io.invalidate(port).bits.isRecord := false.B
    probeEligibility.io.invalidate(port).bits.record := 0.U.asTypeOf(new TPRecordRef)
    probeEligibility.io.invalidate(port).bits.conf := conf.io.allocationEvents(port).bits
  }
  probeEligibility.io.invalidate(confUpdatePorts).valid := recordReplacement.valid
  probeEligibility.io.invalidate(confUpdatePorts).bits.isRecord := true.B
  probeEligibility.io.invalidate(confUpdatePorts).bits.record := recordReplacement.bits
  probeEligibility.io.invalidate(confUpdatePorts).bits.conf :=
    0.U.asTypeOf(new TPConfIdentity)

  io.candidate.valid := replayCandidate.valid
  io.candidate.bits := replayCandidate.bits
  io.candidate.bits.owner.probeRef := probeEligibility.io.allocateRef
  private val settleGroup = replayRouter.io.settle
  private val groupL1Charge = replayRouter.io.l1Charge
  private val replayRecord = qualifiedPrefetchQueue.io.deq.bits.record

  // The Conf ports have no shared ready. Fixed port order gives a
  // deterministic update when several events touch the same set.
  private val dependence = io.dependenceFromLLDP
  dependence.ready := true.B
  private val producerPC = hashPC(dependence.bits.producerPC)
  private val consumerPC = hashPC(dependence.bits.consumerPC)
  private val sameDependencePC = producerPC === consumerPC
  private def updateConfidence(port: Int, valid: Bool, pc: UInt, op: TPConfOp.Type): TPConfUpdate = {
    val update = conf.io.updateFromEngine(port)
    update.valid := valid
    update.bits := 0.U.asTypeOf(update.bits)
    update.bits.pc := pc
    update.bits.op := op
    update.bits
  }
  updateConfidence(0, dependence.fire, producerPC, TPConfOp.Mark).roles :=
    Mux(sameDependencePC, bothRoles.U, producerRole.U)
  updateConfidence(1, dependence.fire && !sameDependencePC, consumerPC, TPConfOp.Mark).roles := consumerRole.U
  updateConfidence(2, recordToInstall.fire, recordToInstall.bits.pc, TPConfOp.Touch)
  updateConfidence(3, hit.fire, hit.bits.snapshot.record.pc, TPConfOp.Touch)
  updateConfidence(4, settleGroup && groupL1Charge.orR, replayRecord.pc, TPConfOp.Issued).issued := groupL1Charge
  private val feedbackUpdate = updateConfidence(5, feedbackQueue.fire, feedbackPC, TPConfOp.Feedback)
  feedbackUpdate.legacyUseful := feedbackQueue.bits.legacyUseful
  feedbackUpdate.legacyTimely := feedbackQueue.bits.legacyTimely
  feedbackUpdate.sent := feedbackQueue.bits.sent
  feedbackUpdate.useful := feedbackQueue.bits.useful
  feedbackUpdate.timely := feedbackQueue.bits.timely
  feedbackUpdate.probeBonus := probeEligibility.io.lookupEligible && !io.flush && !io.probe.clear
  feedbackUpdate.expectedConf := probeEligibility.io.lookupOwner.conf
  io.issuedMiss := conf.io.issuedMissToEngine

  // Close the Recorder fence when a load finishes without a record or
  // when its record is rejected or fully installed.
  private val installRejected = recordToInstall.fire && !shouldInstall
  private val installFinished = reply.fire && pending.bits.op === TPMetaOp.Install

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
  private val newLoad = trainingMask(trainInput.fire, loadPC)
  for (set <- 0 until recorderSets) {
    val done = PopCount(completions.map(_(set)))
    when(newLoad(set) || done.orR) {
      assert(pendingTraining(set) >= done)
      pendingTraining(set) := pendingTraining(set) + newLoad(set) - done
    }
  }

  // A new stream can have an unknown Filter.last. Serialize its first
  // sample, then track possible trigger hashes for later loads of that PC.
  when(trainInput.fire) {
    val seed = Mux(sameStream, recorderTriggers | UIntToOH(previousHash, hazardBits), Fill(hazardBits, true.B))
    // Another PC may already own this set's active fence. Include this
    // stream's prior endpoint before permitting its younger lookups.
    possibleTriggers(loadSet) := Mux(trainingPending, possibleTriggers(loadSet), 0.U) |
      seed | UIntToOH(loadHash, hazardBits)
    historyValid(historyIndex) := true.B
    history(historyIndex).tagPC := loadPC
    historyReplacement.access(historyIndex)
    assert(PopCount(historyHits) <= 1.U)
    history(historyIndex).lineHash := loadHash
  }

  io.traffic.foreach(_ := Cat(io.candidate.valid && !io.candidate.ready,
    hit.valid && !hit.ready, request.valid && !request.ready, training.io.loadFromEngine.fire,
    loadEligible && trainReady && queryInput.ready && selectPeek, io.querySpaceBlocked,
    loadEligible && !trainReady, io.load.valid && trainingPending && !canOverlap))
  io.trainPair := training.io.pairToRecorder.fire
  io.bypass := training.io.bypassToEngine
  io.metaHit := reply.fire && needsHit
  io.install := installFinished && reply.bits.success
  io.staleFeedback := reply.fire && pending.bits.op === TPMetaOp.Feedback && !reply.bits.success
}
