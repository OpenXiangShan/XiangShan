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

class L1TPPrefetcher(params: L1TPParams)(implicit p: Parameters) extends PrefetchModule {

  private val lineBits = PAddrBits - blockOffBits
  private val aliasBits = cacheParams.aliasBitsOpt.getOrElse(1)
  private val candidateType = new TPCandidate(lineBits, aliasBits, hasL1Cooperation)

  val io = IO(new Bundle {
    val enable = Input(Bool())
    val translationFlush = Input(Bool())
    val redirect = Flipped(Valid(new Redirect))
    val allocate = Flipped(Vec(LSQEnqWidth, Valid(new LqPtr)))
    val load = Flipped(Vec(LD_TRAIN_WIDTH, Valid(new L1TPLoad)))
    val dependenceFromLLDP = Flipped(Decoupled(new LLDPDependencePCs(VAddrBits)))
    val joint = Option.when(hasL1Cooperation)(new TPJointIO(lineBits, aliasBits, VAddrBits))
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
  // An accepted sequence remains live until the oldest head retires. Its
  // distance cannot exceed the total FIFO capacity, even across counter wrap.
  when(loadLaneQueues.map(_.io.enq.fire).reduce(_ || _)) {
    nextSampleOrder := nextSampleOrder + PopCount(loadLaneQueues.map(_.io.enq.fire))
  }
  when(flushSamples) {
    seen.foreach(_ := false.B)
    nextSampleOrder := 0.U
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
  sample.ready := engine.io.load.ready && !flushSamples
  engine.io.jointEnable := io.joint.map(_.enable).getOrElse(false.B)
  io.joint.foreach { joint =>
    val demand = engine.io.load.bits.joint.get
    demand.miss := sample.bits.miss
    demand.fieldValid := sample.bits.field.get.valid
    demand.field := sample.bits.field.get.bits
    demand.tpData := sample.bits.tpData.get
    engine.io.peek.get <> joint.peek
    joint.result := engine.io.result.get
    val stats = engine.io.roleless
    XSPerfAccumulate("tp_roleless_trials", stats.trials)
    XSPerfAccumulate("tp_roleless_protected", stats.protectedHit)
    XSPerfAccumulate("tp_roleless_restored", stats.restored)
    XSPerfAccumulate("tp_roleless_sampled", stats.sampled)
    XSPerfAccumulate("tp_roleless_skipped", stats.skipped)
  }

  engine.io.flush := io.translationFlush || !io.enable
  private val candidateQueue = Module(new Queue(candidateType, candidateQueueDepth, hasFlush = true))
  candidateQueue.io.flush.get := engine.io.flush
  if (hasL1Cooperation) {
    // Both kinds of physical request take the same range, DTLB and PMP checks.
    val arb = Module(new RRArbiter(candidateType, 2))
    val joint = io.joint.get.candidate
    arb.io.in(0) <> engine.io.candidate
    arb.io.in(1).valid := joint.valid
    arb.io.in(1).bits.target := joint.bits.target
    arb.io.in(1).bits.owner := 0.U.asTypeOf(new TPOwner)
    arb.io.in(1).bits.coopOwner.get.valid := true.B
    arb.io.in(1).bits.coopOwner.get.bits := joint.bits.id
    joint.ready := arb.io.in(1).ready
    candidateQueue.io.enq <> arb.io.out
  } else {
    candidateQueue.io.enq <> engine.io.candidate
  }
  private val candidate = candidateQueue.io.deq
  private val active = io.enable && !io.translationFlush
  private val sendQueue = Module(new Queue(candidateType, resultQueueDepth, pipe = true, hasFlush = true))
  sendQueue.io.flush.get := !active
  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_candidate = RegEnable(candidate.bits, io.tlb.req.fire)
  private val s1_canceled = RegInit(false.B)
  private val s2_valid = Wire(Bool())
  private val reservedSlots = sendQueue.io.count +& s1_valid +& s2_valid
  private val candidatePaddr = Cat(candidate.bits.target.line, 0.U(blockOffBits.W))
  private val inMemory = PmemRanges.map(_.cover(candidatePaddr)).reduce(_ || _)
  private val discard = !active || !inMemory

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
  candidate.ready := discard || io.tlb.req.fire
  private val s1_response = s1_valid && io.tlb.resp.fire
  private val s1_exception = io.tlb.resp.bits.excp.head
  private val s1_denied = io.tlb.resp.bits.miss || s1_exception.pf.ld || s1_exception.af.ld || s1_exception.gpf.ld
  s1_nextValid := io.tlb.req.fire || (s1_valid && !s1_response)
  when(s1_valid && !active) { s1_canceled := true.B }
  when(io.tlb.req.fire) { s1_canceled := false.B }

  s2_valid := RegNext(s1_response && !s1_denied && !s1_canceled && active, false.B)
  private val s2_candidate = RegEnable(s1_candidate, s1_response)
  private val s2_denied = io.pmp.ld || io.pmp.mmio
  sendQueue.io.enq.valid := s2_valid && active && !s2_denied
  sendQueue.io.enq.bits := s2_candidate
  when(sendQueue.io.enq.valid) { assert(sendQueue.io.enq.ready) }

  private val outgoing = sendQueue.io.deq
  private val paddr = Cat(outgoing.bits.target.line, 0.U(blockOffBits.W))
  private val vaddr = if (cacheParams.aliasBitsOpt.isDefined) {
    Cat(0.U((VAddrBits - pgIdxBits - aliasBits).W), outgoing.bits.target.alias, paddr(pgIdxBits - 1, 0))
  } else {
    paddr.pad(VAddrBits)
  }
  io.request.valid := outgoing.valid && active
  outgoing.ready := io.request.ready && active
  io.request.bits.paddr := paddr
  io.request.bits.vaddr := vaddr
  io.request.bits.confidence := 0.U
  io.request.bits.is_store := false.B
  io.request.bits.pf_source.value := L1_HW_PREFETCH_TEMPORAL
  io.request.bits.temporalOwner.get := outgoing.bits.owner
  io.joint.foreach { joint =>
    io.request.bits.coopOwner.get := outgoing.bits.coopOwner.get
    val rejected = Seq(
      (candidate.fire && discard, candidate.bits),
      (s1_response && s1_denied && !s1_canceled, s1_candidate),
      (s2_valid && s2_denied, s2_candidate)
    )
    for ((drop, (denied, owner)) <- joint.drop.zip(rejected)) {
      drop.valid := active && denied && owner.coopOwner.get.valid
      drop.bits := owner.coopOwner.get.bits
    }
  }
  io.request.bits.triggerForLLDP.foreach(trigger => trigger := 0.U.asTypeOf(trigger))

  XSPerfAccumulate("tp_query_space_blocked", engine.io.querySpaceBlocked)
  XSPerfAccumulate("tp_issued_conf_miss", engine.io.issuedMiss)
  XSPerfAccumulate("tp_dependence", engine.io.dependenceFromLLDP.fire)
  XSPerfAccumulate("tp_observe", engine.io.load.fire)
  XSPerfAccumulate("tp_pair", engine.io.trainPair)
  XSPerfAccumulate("tp_install", engine.io.install)
  XSPerfAccumulate("tp_meta_hit", engine.io.metaHit)
  XSPerfAccumulate("tp_bypass", engine.io.bypass)
  XSPerfAccumulate("tp_candidate", engine.io.candidate.fire)
  XSPerfAccumulate("tp_candidate_drop", candidate.fire && discard)
  XSPerfAccumulate("tp_pmp_drop", s2_valid && s2_denied)
  XSPerfAccumulate("tp_l1_fire", io.request.fire)
}
