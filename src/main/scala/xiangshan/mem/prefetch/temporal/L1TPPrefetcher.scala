package xiangshan.mem.prefetch.temporal

import xiangshan.mem.prefetch.temporal.TPPolicy._
import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xiangshan.Redirect
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.backend.rob.RobPtr
import xiangshan.cache.mmu.{TlbCmd, TlbRequestIO}
import xiangshan.mem.{L1PrefetchReq, LqPtr}
import xiangshan.mem.prefetch.lldp.LLDPDependencePCs
import xiangshan.mem.prefetch.{PrefetchBundle, PrefetchModule, PrefetcherParams}

case class L1TPParams(
  samplerSets: Int = 32,
  samplerWays: Int = 8,
  recorderSets: Int = 16,
  confWays: Int = 4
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

class L1TPPrefetcher(params: L1TPParams, withPause: Boolean = false)(implicit p: Parameters) extends PrefetchModule {

  private val lineBits = PAddrBits - blockOffBits
  private val aliasBits = cacheParams.aliasBitsOpt.getOrElse(1)

  val io = IO(new Bundle {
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
  })

  private val engine = Module(new TPEngine(
    lineBits, aliasBits, VAddrBits,
    params.samplerSets, params.samplerWays, params.recorderSets, params.confWays,
    cooperation = hasL1Cooperation
  ))
  engine.io.dependenceFromLLDP <> io.dependenceFromLLDP
  engine.io.feedbackFromL1 <> io.feedback
  engine.io.generationWrap.ready := true.B
  private val sender = Module(new TPSender)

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
  sender.io.flush := engine.io.flush
  sender.io.pause := io.pause
  engine.io.pause := (if (withPause) io.pause else sender.io.paused)
  io.joint.foreach(_.paused.foreach(_ := io.pause))
  sender.io.native <> engine.io.candidate
  io.joint.foreach { joint =>
    sender.io.joint.get.candidate <> joint.candidate
    joint.drop := sender.io.joint.get.drop
  }
  io.tlb <> sender.io.tlb
  sender.io.pmp := io.pmp
  io.request <> sender.io.request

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

/** Shared physical request path for native and cooperative TP candidates. */
private[prefetch] class TPSender(implicit p: Parameters) extends PrefetchModule {
  private val lineBits = PAddrBits - blockOffBits
  private val aliasBits = cacheParams.aliasBitsOpt.getOrElse(1)
  private def candidateType = new TPCandidate(lineBits, aliasBits, hasL1Cooperation)
  val io = IO(new Bundle {
    val flush = Input(Bool())
    val pause = Input(Bool())
    val paused = Output(Bool())
    val native = Flipped(Decoupled(candidateType))
    val joint = Option.when(hasL1Cooperation)(new TPJointSendIO(lineBits, aliasBits))
    val tlb = new TlbRequestIO(nRespDups = 2)
    val pmp = Flipped(new PMPRespBundle)
    val request = Decoupled(new L1PrefetchReq)
  })

  private val candidateQueue = Module(new Queue(candidateType, candidateQueueDepth, hasFlush = true))
  private val sendQueue = Module(new Queue(candidateType, resultQueueDepth, pipe = true, hasFlush = true))
  candidateQueue.io.flush.get := io.flush
  sendQueue.io.flush.get := io.flush
  private val candidate = candidateQueue.io.deq
  private val outgoing = sendQueue.io.deq
  // Drain on backoff so every cooperative candidate returns its owner
  // exactly once, even if the monitor is overridden.
  private val draining = RegInit(false.B)
  private val paused = io.pause || draining
  io.paused := paused
  draining := paused && !io.flush && (candidate.valid || outgoing.valid)
  private val active = !io.flush
  private val sending = active && !paused
  private val selected = if (hasL1Cooperation) {
    val arb = Module(new RRArbiter(candidateType, 2))
    val joint = io.joint.get.candidate
    arb.io.in(0) <> io.native
    arb.io.in(1).valid := joint.valid
    arb.io.in(1).bits.target := joint.bits.target
    arb.io.in(1).bits.owner := 0.U.asTypeOf(new TPOwner)
    arb.io.in(1).bits.coopOwner.get.valid := true.B
    arb.io.in(1).bits.coopOwner.get.bits := joint.bits.id
    joint.ready := arb.io.in(1).ready
    arb.io.out
  } else {
    io.native
  }
  candidateQueue.io.enq.valid := selected.valid && sending
  candidateQueue.io.enq.bits := selected.bits
  selected.ready := candidateQueue.io.enq.ready && sending
  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_candidate = RegEnable(candidate.bits, io.tlb.req.fire)
  private val s1_canceled = RegInit(false.B)
  private val s2_valid = Wire(Bool())
  private val reservedSlots = sendQueue.io.count +& s1_valid +& s2_valid
  private val candidatePaddr = Cat(candidate.bits.target.line, 0.U(blockOffBits.W))
  private val inMemory = PmemRanges.map(_.cover(candidatePaddr)).reduce(_ || _)
  private val discard = !sending || !inMemory

  // Reserve a send slot before issuing the sole outstanding permission request.
  // The request payload remains stable through the DTLB and its following PMP cycle.
  io.tlb.req.valid := candidate.valid && !discard && !s1_valid && reservedSlots < sendQueue.entries.U
  io.tlb.req.bits := 0.U.asTypeOf(io.tlb.req.bits)
  io.tlb.req.bits.cmd := TlbCmd.read
  io.tlb.req.bits.size := 3.U
  io.tlb.req.bits.isPrefetch := true.B
  io.tlb.req.bits.no_translate := io.tlb.req.valid
  io.tlb.req.bits.pmp_addr := Cat(s1_candidate.target.line, 0.U(blockOffBits.W))
  io.tlb.req_kill := false.B
  io.tlb.resp.ready := true.B
  // Drain the send queue first, sharing one drop port with the candidate queue.
  private val dropOutgoing = paused && outgoing.valid
  candidate.ready := (discard && !dropOutgoing) || io.tlb.req.fire
  private val s1_response = s1_valid && io.tlb.resp.fire
  private val s1_exception = io.tlb.resp.bits.excp.head
  private val s1_denied = io.tlb.resp.bits.miss || s1_exception.pf.ld || s1_exception.af.ld || s1_exception.gpf.ld
  s1_nextValid := io.tlb.req.fire || (s1_valid && !s1_response)
  when(s1_valid && !sending) { s1_canceled := true.B }
  when(io.tlb.req.fire) { s1_canceled := false.B }

  s2_valid := RegNext(s1_response && !s1_denied && !s1_canceled && sending, false.B)
  private val s2_candidate = RegEnable(s1_candidate, s1_response)
  private val s2_denied = io.pmp.ld || io.pmp.mmio
  sendQueue.io.enq.valid := s2_valid && sending && !s2_denied
  sendQueue.io.enq.bits := s2_candidate
  when(sendQueue.io.enq.valid) { assert(sendQueue.io.enq.ready) }

  private val paddr = Cat(outgoing.bits.target.line, 0.U(blockOffBits.W))
  private val vaddr = if (cacheParams.aliasBitsOpt.isDefined) {
    Cat(0.U((VAddrBits - pgIdxBits - aliasBits).W), outgoing.bits.target.alias, paddr(pgIdxBits - 1, 0))
  } else {
    paddr.pad(VAddrBits)
  }
  io.request.valid := outgoing.valid && sending
  outgoing.ready := active && (paused || io.request.ready)
  io.request.bits.paddr := paddr
  io.request.bits.vaddr := vaddr
  io.request.bits.confidence := 0.U
  io.request.bits.is_store := false.B
  io.request.bits.pf_source.value := L1_HW_PREFETCH_TEMPORAL
  io.request.bits.temporalOwner.get := outgoing.bits.owner
  io.joint.foreach { joint =>
    io.request.bits.coopOwner.get := outgoing.bits.coopOwner.get
    val rejected = Seq(
      (dropOutgoing || (candidate.fire && discard), Mux(dropOutgoing, outgoing.bits, candidate.bits)),
      (s1_valid && !s1_canceled && (paused || (s1_response && s1_denied)), s1_candidate),
      (s2_valid && (paused || s2_denied), s2_candidate)
    )
    for ((drop, (denied, owner)) <- joint.drop.zip(rejected)) {
      drop.valid := active && denied && owner.coopOwner.get.valid
      drop.bits := owner.coopOwner.get.bits
    }
  }
  io.request.bits.triggerForLLDP.foreach(trigger => trigger := 0.U.asTypeOf(trigger))

  XSPerfAccumulate("tp_candidate_drop", candidate.fire && discard)
  XSPerfAccumulate("tp_pmp_drop", s2_valid && s2_denied)
  XSPerfAccumulate("tp_backoff_drop", PopCount(Seq(dropOutgoing, paused && candidate.fire,
    paused && s1_valid && !s1_canceled, paused && s2_valid)))
}
