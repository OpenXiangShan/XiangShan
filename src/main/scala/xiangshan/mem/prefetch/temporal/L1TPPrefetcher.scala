package xiangshan.mem.prefetch.temporal

import xiangshan.mem.prefetch.temporal.TPPolicy._
import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.{MemReqSource, XSPerfAccumulate}
import xiangshan.Redirect
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.backend.rob.RobPtr
import xiangshan.cache.mmu.{TlbCmd, TlbRequestIO}
import xiangshan.mem.{L1PrefetchReq, LqPtr}
import xiangshan.mem.prefetch.lldp.LLDPDependencePCs
import xiangshan.mem.prefetch.{L2PrefetchReq, PrefetchBundle, PrefetchModule, PrefetcherParams}

case class L1TPParams(
  samplerSets: Int = 32,
  samplerWays: Int = 8,
  recorderSets: Int = 16,
  confWays: Int = 4,
  learnTail: Boolean = true,
  enableProbeCredit: Boolean = true
) extends PrefetcherParams {
  override def name: String = "L1Temporal"
}

class L1TPLoad(implicit p: Parameters) extends PrefetchBundle {
  val robIdx = new RobPtr
  val lqIdx = new LqPtr
  val pc = UInt(VAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
  val paddr = UInt(PAddrBits.W)
  val miss = Bool()
  val kind = UInt(kindBits.W)
  val mshr = Option.when(hasL1LLDP)(UInt(log2Up(cfg.nMissEntries).W))
  val tpData = Option.when(hasL1Cooperation)(Valid(UInt(64.W)))
  val field = Option.when(hasL1Cooperation)(Valid(UInt(9.W)))
  val missAccepted = Option.when(hasL1LLDP)(Bool())
}

class L1TPPrefetcher(
  params: L1TPParams,
  withPause: Boolean = false,
  l2Available: Boolean = true,
  withTier: Boolean = false
)(implicit p: Parameters) extends PrefetchModule {

  private val lineBits = PAddrBits - blockOffBits
  private val aliasBits = cacheParams.aliasBitsOpt.getOrElse(1)

  val io = IO(new Bundle {
    val tailTier = Option.when(withTier)(Input(UInt(2.W)))
    val enable = Input(Bool())
    val pause = Input(Bool())
    val translationFlush = Input(Bool())
    val redirect = Flipped(Valid(new Redirect))
    val allocate = Flipped(Vec(LSQEnqWidth, Valid(new LqPtr)))
    val load = Flipped(Vec(LD_TRAIN_WIDTH, Valid(new L1TPLoad)))
    val dependenceFromLLDP = Flipped(Decoupled(new LLDPDependencePCs(VAddrBits)))
    val joint = Option.when(hasL1Cooperation)(new TPJointIO(lineBits, aliasBits, VAddrBits, withPause))
    val feedback = Flipped(Decoupled(new TPFeedback))
    val tlb = new TlbRequestIO(nRespDups = 2)
    val pmp = Flipped(new PMPRespBundle)
    val request = Decoupled(new L1PrefetchReq)
    val l2Request = Decoupled(new L2PrefetchReq)
    val probe = new TPProbeL1Ports
  })

  private val engine = Module(new TPEngine(
    lineBits, aliasBits, VAddrBits,
    params.samplerSets, params.samplerWays, params.recorderSets, params.confWays,
    cooperation = hasL1Cooperation, enableProbeCredit = params.enableProbeCredit, withTier = withTier
  ))
  engine.io.tailTier.foreach(_ := io.tailTier.get)
  engine.io.dependenceFromLLDP <> io.dependenceFromLLDP
  engine.io.feedbackFromL1 <> io.feedback
  engine.io.generationWrap.ready := true.B
  private val sender = Module(new TPSender(l2Available))
  engine.io.probe.clear := io.probe.clear
  engine.io.probe.sent := io.probe.sent
  engine.io.probe.terminal := io.probe.terminal
  engine.io.probe.release := io.probe.release
  engine.io.senderProbeRelease <> sender.io.probeRelease

  // Clearing on LQ allocation also covers a redirect that reuses the same wrapped pointer.
  private val seen = RegInit(VecInit.fill(VirtualLoadQueueSize)(false.B))
  private val sampleOrderBits = log2Ceil(2 * LD_TRAIN_WIDTH * loadQueueDepth)
  private class OrderedLoad extends Bundle {
    val load = new L1TPLoad
    val order = UInt(sampleOrderBits.W)
  }
  private val loadLaneQueues = Seq.fill(LD_TRAIN_WIDTH)(
    Module(new Queue(new OrderedLoad, loadQueueDepth, hasFlush = true)))
  private[temporal] val loadFIFOFull = VecInit(loadLaneQueues.map(queue => !queue.io.enq.ready))
  private val nextSampleOrder = RegInit(0.U(sampleOrderBits.W))
  private val sample = Wire(Decoupled(new L1TPLoad))
  private val flushSamples = io.translationFlush || !io.enable
  private val headAges = VecInit(loadLaneQueues.map(queue => nextSampleOrder - queue.io.deq.bits.order))
  private val oldestHeads = VecInit(loadLaneQueues.zipWithIndex.map { case (queue, lane) =>
    queue.io.deq.valid && !loadLaneQueues.zipWithIndex.filter(_._2 != lane).map { case (other, index) =>
      other.io.deq.valid && headAges(index) > headAges(lane)
    }.foldLeft(false.B)(_ || _)
  })
  sample.valid := oldestHeads.asUInt.orR
  sample.bits := Mux1H(oldestHeads, loadLaneQueues.map(_.io.deq.bits.load))
  // Each lane queue has an ordered stale prefix. Only the external pause
  // boundary poisons queued entries; post-resume sender draining must not
  // suppress newly admitted loads.
  private val staleLoads = RegInit(VecInit.fill(LD_TRAIN_WIDTH)(
    0.U(log2Ceil(loadQueueDepth + 1).W)))
  private val nextLoadCount = loadLaneQueues.map(queue =>
    queue.io.count + queue.io.enq.fire - queue.io.deq.fire)
  private val sampleStale = Mux1H(oldestHeads, staleLoads.map(_.orR))
  private val enqLoads = loadLaneQueues.map(_.io.enq.fire)
  private val nextLoadOrder = nextSampleOrder + PopCount(enqLoads)
  when(flushSamples) {
    seen.foreach(_ := false.B)
    nextSampleOrder := 0.U
    staleLoads.foreach(_ := 0.U)
  }.otherwise {
    when(enqLoads.reduce(_ || _)) { nextSampleOrder := nextLoadOrder }
    for (lane <- 0 until LD_TRAIN_WIDTH) {
      when(io.pause) {
        staleLoads(lane) := nextLoadCount(lane)
      }.elsewhen(loadLaneQueues(lane).io.deq.fire && staleLoads(lane).orR) {
        staleLoads(lane) := staleLoads(lane) - 1.U
      }
      assert(staleLoads(lane) <= loadLaneQueues(lane).io.count)
    }
  }

  for (alloc <- io.allocate) {
    when(alloc.valid) {
      seen(alloc.bits.value) := false.B
    }
  }
  for ((queue, lane) <- loadLaneQueues.zipWithIndex) {
    val load = io.load(lane)
    val alreadyQueued = loadLaneQueues.take(lane).zip(io.load.take(lane)).map { case (older, other) =>
      older.io.enq.fire && other.bits.lqIdx.asUInt === load.bits.lqIdx.asUInt
    }.foldLeft(false.B)(_ || _)
    queue.io.flush.get := flushSamples
    queue.io.enq.valid := load.valid && !flushSamples && !seen(load.bits.lqIdx.value) && !alreadyQueued
    queue.io.enq.bits.load := load.bits
    queue.io.enq.bits.order := nextSampleOrder + PopCount(loadLaneQueues.take(lane).map(_.io.enq.fire))
    queue.io.deq.ready := sample.ready && oldestHeads(lane)
    when(queue.io.enq.fire) {
      seen(load.bits.lqIdx.value) := true.B
    }
    XSPerfAccumulate(s"tp_load_queue_full_$lane", queue.io.enq.valid && loadFIFOFull(lane))
  }

  engine.io.load.valid := sample.valid && !flushSamples
  engine.io.load.bits.pc := sample.bits.pc
  engine.io.load.bits.kind := sample.bits.kind
  engine.io.load.bits.target.line := sample.bits.paddr >> blockOffBits
  engine.io.load.bits.target.alias := get_alias(sample.bits.vaddr)
  engine.io.load.bits.stale := sampleStale
  sample.ready := engine.io.load.ready && !flushSamples
  // A demand load is presented to TPEngine until ready, so sample.valid can
  // remain high under backpressure.  Arm one cancel pulse per distinct
  // sample without making cancel combinational on sample.fire.
  private val cancelArmed = RegInit(true.B)
  private val cancelPulse = sample.valid && cancelArmed && !flushSamples
  when(flushSamples) {
    cancelArmed := true.B
  }.elsewhen(sample.fire) {
    cancelArmed := true.B
  }.elsewhen(sample.valid) {
    cancelArmed := false.B
  }
  engine.io.jointEnable := io.joint.map(_.enable).getOrElse(false.B)
  io.joint.foreach { joint =>
    val demand = engine.io.load.bits.joint.get
    demand.miss := sample.bits.miss
    demand.fieldValid := sample.bits.field.get.valid
    demand.field := sample.bits.field.get.bits
    demand.tpData := sample.bits.tpData.get
    if (withPause) {
      engine.io.peek.get <> joint.peek
    } else {
      engine.io.peek.get.valid := joint.peek.valid
      engine.io.peek.get.bits.pc := joint.peek.bits.pc
      engine.io.peek.get.bits.line := joint.peek.bits.line
      engine.io.peek.get.bits.resident := joint.peek.bits.resident
      engine.io.peek.get.bits.stale := false.B
      joint.peek.ready := engine.io.peek.get.ready
    }
    joint.result := engine.io.result.get
    joint.resultEligible.foreach(_ := engine.io.resultEligible)
    val stats = engine.io.roleless
    XSPerfAccumulate("tp_roleless_trials", stats.trials)
    XSPerfAccumulate("tp_roleless_protected", stats.protectedHit)
    XSPerfAccumulate("tp_roleless_restored", stats.restored)
    XSPerfAccumulate("tp_roleless_sampled", stats.sampled)
    XSPerfAccumulate("tp_roleless_skipped", stats.skipped)
  }

  engine.io.flush := io.translationFlush || !io.enable
  // An error can also invalidate every cache-side owner. Drop references
  // still queued for permission or send before allowing a new allocation.
  sender.io.flush := engine.io.flush || io.probe.clear
  sender.io.pause := io.pause
  engine.io.pause := (if (withPause) io.pause else sender.io.paused)
  io.joint.foreach(_.paused.foreach(_ := io.pause))
  sender.io.native <> engine.io.candidate
  engine.io.candidateRejected := sender.io.nativeRejected
  sender.io.cancel.valid := cancelPulse
  sender.io.cancel.bits := sample.bits.paddr >> blockOffBits
  io.joint.foreach { joint =>
    sender.io.joint.get.candidate <> joint.candidate
    joint.drop := sender.io.joint.get.drop
  }
  io.tlb <> sender.io.tlb
  sender.io.pmp := io.pmp
  io.request <> sender.io.request
  io.l2Request <> sender.io.l2Request

  // Monitor deltas only. A saturated counter stops contributing events and
  // can never exert backpressure on a probe or on ordinary training.
  private def countProbe(name: String, total: UInt): Unit =
    XSPerfAccumulate("tp_probe_" + name, total - RegNext(total, 0.U))
  engine.io.probeStats.elements.foreach {
    case (name, total: UInt) if total.getWidth == 32 => countProbe(name, total)
    case _ =>
  }
  engine.io.creditStats.elements.foreach {
    case (name, total: UInt) => countProbe("credit_" + name, total)
    case _ =>
  }
  XSPerfAccumulate("tp_query_space_blocked", engine.io.querySpaceBlocked)
  XSPerfAccumulate("tp_issued_conf_miss", engine.io.issuedMiss)
  XSPerfAccumulate("tp_dependence", engine.io.dependenceFromLLDP.fire)
  XSPerfAccumulate("tp_observe", engine.io.load.fire)
  XSPerfAccumulate("tp_pair", engine.io.trainPair)
  XSPerfAccumulate("tp_install", engine.io.install)
  XSPerfAccumulate("tp_meta_hit", engine.io.metaHit)
  XSPerfAccumulate("tp_bypass", engine.io.bypass)
  XSPerfAccumulate("tp_candidate", engine.io.candidate.fire)
  XSPerfAccumulate("tp_l1_fire", io.request.fire)
}

private[prefetch] class TPQueuedCandidate(
  lineBits: Int,
  aliasBits: Int,
  cooperation: Boolean
) extends Bundle {
  val candidate = new TPCandidate(lineBits, aliasBits, cooperation)
  // Cycles from the next clock edge until an L1D candidate may issue.  This
  // bounded countdown replaces an absolute cycle timestamp and cannot wrap.
  val readyDelay = UInt(8.W)
}

/** A FIFO that can remove one matching physical line while preserving order.
  * Duplicate filtering in TPSender keeps at most one candidate per line in
  * the shared pipeline, so one cancel port is sufficient per queue.
  */
private[prefetch] class TPCompactQueue(
  entries: Int,
  cooperation: Boolean
)(implicit p: Parameters) extends PrefetchModule {
  private val lineBits = PAddrBits - blockOffBits
  private val aliasBits = cacheParams.aliasBitsOpt.getOrElse(1)
  private def entryType = new TPQueuedCandidate(lineBits, aliasBits, cooperation)
  val io = IO(new Bundle {
    val enq = Flipped(Decoupled(entryType))
    val deq = Decoupled(entryType)
    val flush = Input(Bool())
    val cancel = Flipped(Valid(UInt(lineBits.W)))
    val cancelMatched = Output(Bool())
    val cancelled = Output(Valid(UInt(12.W)))
    val cancelledProbe = Output(Valid(new TPProbeRef))
    val lookup = Input(UInt(lineBits.W))
    val contains = Output(Bool())
    val count = Output(UInt(log2Ceil(entries + 1).W))
  })

  private val countReg = RegInit(0.U(log2Ceil(entries + 1).W))
  private val mem = Reg(Vec(entries, entryType))
  private val zeroEntry = 0.U.asTypeOf(entryType)
  private def decay(delay: UInt): UInt = Mux(delay.orR, delay - 1.U, 0.U)
  private val cancelHit = VecInit((0 until entries).map { i =>
    io.cancel.valid && i.U < countReg && mem(i).candidate.target.line === io.cancel.bits
  })
  private val cancelAny = cancelHit.asUInt.orR
  private val cancelIndex = PriorityEncoder(cancelHit.asUInt)

  // A cancellation stalls the ordinary head only for this cycle. This keeps
  // one queue removal and one owner release per cycle deterministic.
  io.deq.valid := !io.flush && countReg.orR && !cancelAny
  io.deq.bits := mem(0)
  private val deqFire = io.deq.fire
  private val postRemoveCount = countReg - deqFire.asUInt - cancelAny.asUInt
  io.enq.ready := !io.flush && postRemoveCount < entries.U
  private val enqFire = io.enq.fire

  // Age every resident entry once per cycle.  A new enqueue is written after
  // this aging point with its already-adjusted delay.
  private val aged = Wire(Vec(entries, entryType))
  for (i <- 0 until entries) {
    aged(i) := mem(i)
    aged(i).readyDelay := decay(mem(i).readyDelay)
  }
  private val postDeq = Wire(Vec(entries, entryType))
  private val postCancel = Wire(Vec(entries, entryType))
  for (i <- 0 until entries) {
    if (i + 1 < entries) {
      postDeq(i) := Mux(deqFire, aged(i + 1), aged(i))
    } else {
      postDeq(i) := aged(i)
    }
  }
  private val adjustedCancelIndex = cancelIndex - deqFire.asUInt
  for (i <- 0 until entries) {
    if (i + 1 < entries) {
      postCancel(i) := Mux(cancelAny && i.U >= adjustedCancelIndex, postDeq(i + 1), postDeq(i))
    } else {
      postCancel(i) := postDeq(i)
    }
  }

  when(io.flush) {
    countReg := 0.U
    mem.foreach(_ := zeroEntry)
  }.otherwise {
    countReg := postRemoveCount + enqFire.asUInt
    for (i <- 0 until entries) {
      mem(i) := Mux(enqFire && i.U === postRemoveCount, io.enq.bits, postCancel(i))
    }
  }

  io.count := countReg
  io.cancelMatched := !io.flush && cancelAny
  io.contains := !io.flush && VecInit((0 until entries).map { i =>
    i.U < countReg && mem(i).candidate.target.line === io.lookup
  }).asUInt.orR
  io.cancelled.valid := false.B
  io.cancelled.bits := 0.U
  io.cancelledProbe.valid := false.B
  io.cancelledProbe.bits := 0.U.asTypeOf(new TPProbeRef)
  when(!io.flush && cancelAny && mem(cancelIndex).candidate.owner.probeRef.valid) {
    io.cancelledProbe.valid := true.B
    io.cancelledProbe.bits := mem(cancelIndex).candidate.owner.probeRef
  }
  if (cooperation) {
    when(!io.flush && cancelAny && mem(cancelIndex).candidate.coopOwner.get.valid) {
      io.cancelled.valid := true.B
      io.cancelled.bits := mem(cancelIndex).candidate.coopOwner.get.bits
    }
  }
}

/** Shared physical request path for native and cooperative TP candidates.
  * L1D candidates reserve `nextSend`, TPL2 candidates do not. Both share the
  * actual output issue gap and the same permission/ordering pipeline.
  */
private[prefetch] class TPSender(l2Available: Boolean = true)(implicit p: Parameters) extends PrefetchModule {
  private val lineBits = PAddrBits - blockOffBits
  private val aliasBits = cacheParams.aliasBitsOpt.getOrElse(1)
  private def candidateType = new TPCandidate(lineBits, aliasBits, hasL1Cooperation)
  val io = IO(new Bundle {
    val flush = Input(Bool())
    val pause = Input(Bool())
    val paused = Output(Bool())
    val cancel = Flipped(Valid(UInt(lineBits.W)))
    val native = Flipped(Decoupled(candidateType))
    val nativeRejected = Output(Bool())
    val joint = Option.when(hasL1Cooperation)(new TPJointSendIO(lineBits, aliasBits))
    val tlb = new TlbRequestIO(nRespDups = 2)
    val pmp = Flipped(new PMPRespBundle)
    val request = Decoupled(new L1PrefetchReq)
    val l2Request = Decoupled(new L2PrefetchReq)
    val probeRelease = Output(Vec(8, Valid(new TPProbeRef)))
  })

  private val candidateQueue = Module(new TPCompactQueue(candidateQueueDepth, hasL1Cooperation))
  private val sendQueue = Module(new TPCompactQueue(resultQueueDepth, hasL1Cooperation))
  candidateQueue.io.flush := io.flush
  sendQueue.io.flush := io.flush
  private val candidate = candidateQueue.io.deq
  private val outgoing = sendQueue.io.deq
  private val candidateBits = candidate.bits.candidate
  private val outgoingBits = outgoing.bits.candidate

  // Drain on backoff so every cooperative candidate returns its owner
  // exactly once, even if the monitor is overridden. The send queue drains
  // before the candidate queue, preserving the established release order.
  private val draining = RegInit(false.B)
  private val paused = io.pause || draining
  io.paused := paused
  draining := paused && !io.flush && (candidate.valid || outgoing.valid)
  private val active = !io.flush
  private val sending = active && !paused

  private val (selected, selectedIsNative) = if (hasL1Cooperation) {
    val arb = Module(new RRArbiter(candidateType, 2))
    val joint = io.joint.get.candidate
    arb.io.in(0).valid := io.native.valid
    arb.io.in(0).bits := io.native.bits
    io.native.ready := arb.io.in(0).ready
    arb.io.in(1).valid := joint.valid
    arb.io.in(1).bits := 0.U.asTypeOf(arb.io.in(1).bits)
    arb.io.in(1).bits.target := joint.bits.target
    arb.io.in(1).bits.toL2 := false.B
    arb.io.in(1).bits.coopOwner.get.valid := true.B
    arb.io.in(1).bits.coopOwner.get.bits := joint.bits.id
    joint.ready := arb.io.in(1).ready
    (arb.io.out, arb.io.chosen === 0.U)
  } else {
    (io.native, true.B)
  }

  private def coopValid(candidate: TPCandidate): Bool =
    if (hasL1Cooperation) candidate.coopOwner.get.valid else false.B
  private def coopBits(candidate: TPCandidate): UInt =
    if (hasL1Cooperation) candidate.coopOwner.get.bits else 0.U(12.W)

  private val selectedLine = selected.bits.target.line
  private val selectedPaddr = Cat(selectedLine, 0.U(blockOffBits.W))
  private val selectedInMemory = PmemRanges.map(_.cover(selectedPaddr)).reduce(_ || _)
  private def decayDelay(delay: UInt): UInt = Mux(delay.orR, delay - 1.U, 0.U)

  // `l1Wait` reserves L1D send opportunities without being advanced by TPL2.
  // It is a bounded saturating reservation rather than an absolute timestamp:
  // cancellations and rejects can accumulate reservations while fewer than 20
  // entries are actually resident, so the 8-bit ceiling is an explicit
  // implementation simplification and must not be read as an exact in-flight
  // bound. The shared issueGap below still enforces the real four-cycle gap.
  private val l1Wait = RegInit(0.U(8.W))
  private val selectedWait = Mux(selected.bits.toL2, 0.U(8.W), l1Wait)
  private val selectedReadyDelay = Mux(selectedWait.orR, selectedWait - 1.U, 0.U(8.W))

  private val cancelActive = active && !paused && io.cancel.valid
  candidateQueue.io.cancel.valid := cancelActive
  candidateQueue.io.cancel.bits := io.cancel.bits
  sendQueue.io.cancel.valid := cancelActive
  sendQueue.io.cancel.bits := io.cancel.bits
  candidateQueue.io.lookup := selectedLine
  sendQueue.io.lookup := selectedLine

  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_entry = RegInit(0.U.asTypeOf(candidate.bits))
  private val s1_candidate = s1_entry.candidate
  when(io.tlb.req.fire) {
    s1_entry := candidate.bits
    // The dequeue cycle also consumes one reservation cycle.
    s1_entry.readyDelay := decayDelay(candidate.bits.readyDelay)
  }.elsewhen(s1_valid) {
    s1_entry.readyDelay := decayDelay(s1_entry.readyDelay)
  }
  private val s1_canceled = RegInit(false.B)
  private val s1_response = s1_valid && io.tlb.resp.fire
  private val s1_exception = io.tlb.resp.bits.excp.head
  private val s1_denied = io.tlb.resp.bits.miss || s1_exception.pf.ld ||
    s1_exception.af.ld || s1_exception.gpf.ld
  private val s1MatchCancel = s1_valid && !s1_canceled && cancelActive &&
    s1_candidate.target.line === io.cancel.bits
  private val s1Drop = s1_valid && !s1_canceled &&
    (paused || s1MatchCancel || (s1_response && s1_denied))

  private val s2_valid = Wire(Bool())
  private val s2_entry = RegInit(0.U.asTypeOf(s1_entry))
  private val s2_candidate = s2_entry.candidate
  when(s1_response) {
    s2_entry := s1_entry
    s2_entry.readyDelay := decayDelay(s1_entry.readyDelay)
  }
  private val s2_denied = io.pmp.ld || io.pmp.mmio
  private val s2MatchCancel = s2_valid && cancelActive &&
    s2_candidate.target.line === io.cancel.bits
  private val s2Drop = s2_valid && (paused || s2MatchCancel || s2_denied)

  private val reservedSlots = sendQueue.io.count +& s1_valid +& s2_valid
  assert(reservedSlots <= TPPolicy.resultQueueDepth.U)
  private val candidatePaddr = Cat(candidateBits.target.line, 0.U(blockOffBits.W))
  private val candidateInMemory = PmemRanges.map(_.cover(candidatePaddr)).reduce(_ || _)
  private val candidateOutOfRange = candidate.valid && !candidateInMemory

  io.tlb.req.valid := sending && candidate.valid && candidateInMemory &&
    !s1_valid && reservedSlots < TPPolicy.resultQueueDepth.U
  io.tlb.req.bits := 0.U.asTypeOf(io.tlb.req.bits)
  io.tlb.req.bits.cmd := TlbCmd.read
  io.tlb.req.bits.size := 3.U
  io.tlb.req.bits.isPrefetch := true.B
  io.tlb.req.bits.no_translate := io.tlb.req.valid
  io.tlb.req.bits.pmp_addr := Cat(
    Mux(s1_valid, s1_candidate.target.line, candidateBits.target.line),
    0.U(blockOffBits.W))
  io.tlb.req_kill := false.B
  io.tlb.resp.ready := true.B

  s1_nextValid := io.tlb.req.fire || (s1_valid && !s1_response)
  when(!active || (s1_valid && (paused || s1MatchCancel))) {
    s1_canceled := true.B
  }.elsewhen(io.tlb.req.fire) {
    s1_canceled := false.B
  }
  s2_valid := RegNext(s1_response && !s1_denied && !s1_canceled &&
    !s1MatchCancel && sending, false.B)

  private val selectedDuplicate = candidateQueue.io.contains || sendQueue.io.contains ||
    (s1_valid && s1_candidate.target.line === selectedLine) ||
    (s2_valid && s2_candidate.target.line === selectedLine)
  private val selectedL2Unavailable = if (l2Available) false.B else selected.bits.toL2
  private val selectedPermanentReject = sending && selected.valid &&
    (!selectedInMemory || selectedL2Unavailable || selectedDuplicate ||
      (cancelActive && selectedLine === io.cancel.bits))

  candidateQueue.io.enq.valid := selected.valid && sending && !selectedPermanentReject
  candidateQueue.io.enq.bits.candidate := selected.bits
  candidateQueue.io.enq.bits.readyDelay := selectedReadyDelay
  selected.ready := active && !paused &&
    (selectedPermanentReject || candidateQueue.io.enq.ready)
  io.nativeRejected := selected.fire && selectedIsNative && selectedPermanentReject
  when(l1Wait.orR) { l1Wait := l1Wait - 1.U }
  when(candidateQueue.io.enq.fire && !selected.bits.toL2) {
    l1Wait := Mux(l1Wait >= 253.U, 255.U, l1Wait + 3.U)
  }

  // A paused sender drains the send queue before the candidate queue. This
  // preserves FIFO release order and matches the established monitor trace.
  candidate.ready := active && (
    (paused && !outgoing.valid && candidate.valid) ||
      (!paused && (candidateOutOfRange || io.tlb.req.fire)))

  sendQueue.io.enq.valid := sending && s2_valid && !s2MatchCancel && !s2_denied
  sendQueue.io.enq.bits := s2_entry
  // Reservation time advances through the permission pipeline too, so a long
  // TLB/PMP stall cannot leave an already-expired item waiting again.
  sendQueue.io.enq.bits.readyDelay := decayDelay(s2_entry.readyDelay)
  when(sendQueue.io.enq.valid) { assert(sendQueue.io.enq.ready) }

  private val outgoingIsL2 = outgoingBits.toL2
  private val outgoingL1Ready = outgoingIsL2 || outgoing.bits.readyDelay === 0.U
  private val issueGap = RegInit(0.U(2.W))
  private val outgoingIssueReady = sending && issueGap === 0.U && outgoingL1Ready
  private val paddr = Cat(outgoingBits.target.line, 0.U(blockOffBits.W))
  private val vaddr = if (cacheParams.aliasBitsOpt.isDefined) {
    Cat(0.U((VAddrBits - pgIdxBits - aliasBits).W),
      outgoingBits.target.alias, paddr(pgIdxBits - 1, 0))
  } else {
    paddr.pad(VAddrBits)
  }

  io.request.valid := outgoing.valid && !outgoingIsL2 && outgoingIssueReady
  io.request.bits.paddr := paddr
  io.request.bits.vaddr := vaddr
  io.request.bits.confidence := 0.U
  io.request.bits.is_store := false.B
  io.request.bits.pf_source.value := L1_HW_PREFETCH_TEMPORAL
  io.request.bits.temporalOwner.get := outgoingBits.owner
  io.joint.foreach(_ => io.request.bits.coopOwner.get := outgoingBits.coopOwner.get)
  io.request.bits.triggerForLLDP.foreach(trigger => trigger := 0.U.asTypeOf(trigger))

  io.l2Request.valid := outgoing.valid && outgoingIsL2 && outgoingIssueReady
  io.l2Request.bits.addr := paddr
  io.l2Request.bits.source := MemReqSource.Prefetch2L2TPL2.id.U

  private val outgoingTargetReady = Mux(outgoingIsL2, io.l2Request.ready, io.request.ready)
  outgoing.ready := active && (paused || (outgoingIssueReady && outgoingTargetReady))
  private val sendFire = io.request.fire || io.l2Request.fire
  when(sendFire) {
    issueGap := 3.U
  }.elsewhen(issueGap.orR) {
    // The gap is defined by elapsed cycles. Pause neither creates a new gap
    // nor freezes an interval that is already running.
    issueGap := issueGap - 1.U
  }

  private val candidateQueueDrop = candidateQueue.io.cancelled.valid ||
    (candidate.fire && (paused || candidateOutOfRange))
  private val candidateQueueDropTag = Mux(candidateQueue.io.cancelled.valid,
    candidateQueue.io.cancelled.bits, coopBits(candidateBits))
  private val candidateQueueOwnerValid = candidateQueue.io.cancelled.valid || coopValid(candidateBits)
  private val sendQueueDrop = sendQueue.io.cancelled.valid || (outgoing.fire && paused)
  private val sendQueueDropTag = Mux(sendQueue.io.cancelled.valid,
    sendQueue.io.cancelled.bits, coopBits(outgoingBits))
  private val sendQueueOwnerValid = sendQueue.io.cancelled.valid || coopValid(outgoingBits)
  private val selectedJointDrop = selected.fire && !selectedIsNative && selectedPermanentReject
  private val selectedDemandCancel = selected.fire && cancelActive && selectedLine === io.cancel.bits

  // Every native probe admitted into the sender leaves through exactly one of
  // these termination points.  The table clear handles a whole-domain flush;
  // pause, cancel, range, TLB and PMP drops release their own short reference.
  for (port <- io.probeRelease) {
    port.valid := false.B
    port.bits := 0.U.asTypeOf(new TPProbeRef)
  }
  private val probeDrops = Seq(
    (candidateQueue.io.cancelledProbe.valid, candidateQueue.io.cancelledProbe.bits),
    (candidate.fire && (paused || candidateOutOfRange), candidateBits.owner.probeRef),
    (sendQueue.io.cancelledProbe.valid, sendQueue.io.cancelledProbe.bits),
    (outgoing.fire && paused, outgoingBits.owner.probeRef),
    (s1Drop, s1_candidate.owner.probeRef),
    (s2Drop, s2_candidate.owner.probeRef),
    (selected.fire && selectedPermanentReject, selected.bits.owner.probeRef)
  )
  for (((drop, ref), port) <- probeDrops.zip(io.probeRelease)) {
    port.valid := active && drop && ref.valid
    port.bits := ref
  }

  io.joint.foreach { joint =>
    val drops = Seq(
      (candidateQueueDrop, candidateQueueDropTag, candidateQueueOwnerValid),
      (sendQueueDrop, sendQueueDropTag, sendQueueOwnerValid),
      (s1Drop, coopBits(s1_candidate), coopValid(s1_candidate)),
      (s2Drop, coopBits(s2_candidate), coopValid(s2_candidate)),
      (selectedJointDrop, coopBits(selected.bits), coopValid(selected.bits))
    )
    for ((port, (drop, tag, ownerValid)) <- joint.drop.zip(drops)) {
      port.valid := active && drop && ownerValid
      port.bits := tag
    }
  }

  XSPerfAccumulate("tp_candidate_drop", selected.fire && selectedPermanentReject)
  XSPerfAccumulate("tp_pmp_drop", s2_valid && s2_denied)
  XSPerfAccumulate("tp_l2_transfer", io.l2Request.fire)
  XSPerfAccumulate("tp_demand_cancel", candidateQueue.io.cancelMatched ||
    sendQueue.io.cancelMatched || selectedDemandCancel || s1MatchCancel || s2MatchCancel)
  XSPerfAccumulate("tp_backoff_drop", PopCount(Seq(outgoing.fire && paused,
    candidate.fire && paused, s1Drop && paused, s2Drop && paused)))
}
