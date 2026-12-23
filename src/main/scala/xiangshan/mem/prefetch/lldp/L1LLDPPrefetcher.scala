package xiangshan.mem.prefetch.lldp

import xiangshan.mem.prefetch.lldp.LLDPPolicy._
import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.{MemReqSource, XSPerfAccumulate}
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.cache.mmu.{Pbmt, TlbCmd, TlbRequestIO}
import xiangshan.mem.L1PrefetchReq
import xiangshan.mem.prefetch.{L2PrefetchReq, PrefetchModule}
import xiangshan.mem.prefetch.temporal.L1TPLoad

private[prefetch] class L1LLDPPrefetcher(implicit p: Parameters) extends PrefetchModule {

  val io = IO(new Bundle {
    val enable = Input(Bool())
    val translationFlush = Input(Bool())
    val train = Flipped(Vec(LD_TRAIN_WIDTH, Valid(new LLDPDependence(VAddrBits))))
    val demand = Flipped(Vec(LD_TRAIN_WIDTH, Valid(new Bundle {
      val load = new L1TPLoad
      val info = new LLDPLoadInfo
    })))
    val refill = Flipped(Valid(new LLDPRefill))
    val prefetch = Flipped(Valid(new LLDPPrefetchResult))
    val dependenceToTP = Decoupled(new LLDPDependencePCs(VAddrBits))
    val cooperation = Option.when(hasL1Cooperation)(new LLDPCooperation(VAddrBits, PAddrBits - blockOffBits))
    val tlb = new TlbRequestIO(nRespDups = 2)
    val pmp = Flipped(new PMPRespBundle)
    val request = Decoupled(new L1PrefetchReq)
    val l2Request = Decoupled(new L2PrefetchReq)
  })

  private val active = io.enable && !io.translationFlush
  private val scanDegree = prefetcherSeq.collectFirst { case params: L1LLDPParams => params.scanDegree }.get
  private val table = Module(new LLDPTable(VAddrBits, blockOffBits,
    cooperationLineBits = if (hasL1Cooperation) PAddrBits - blockOffBits else 0, scanDegree = scanDegree))
  table.io.flush := !active

  // Core-side training events cannot be retried. Buffer simultaneous lanes
  // before arbitrating, and count only an eligible lane's unsuccessful enqueue.
  private def bufferedLanes[T <: Data](inputs: Vec[ValidIO[T]], clear: Bool, counter: String): DecoupledIO[T] = {
    val arb = Module(new RRArbiter(chiselTypeOf(inputs.head.bits), inputs.size))
    val drops = inputs.zip(arb.io.in).map { case (sample, port) =>
      val lane = Module(new Queue(chiselTypeOf(sample.bits), laneQueueDepth, flow = true, hasFlush = true))
      lane.io.flush.get := clear
      lane.io.enq.valid := sample.valid && !clear
      lane.io.enq.bits := sample.bits
      port.valid := lane.io.deq.valid && !clear
      port.bits := lane.io.deq.bits
      lane.io.deq.ready := port.ready && !clear
      lane.io.enq.valid && !lane.io.enq.ready
    }
    XSPerfAccumulate(counter, PopCount(drops))
    arb.io.out
  }
  private val train = bufferedLanes(io.train, !active, "lldp_dependence_drop")
  table.io.train.valid := train.valid
  table.io.train.bits.dependence := train.bits
  train.ready := table.io.train.ready
  io.dependenceToTP <> table.io.dependenceToTP
  XSPerfAccumulate("lldp_dependence_commit", io.dependenceToTP.fire)

  private val demands = VecInit(io.demand.map(_.valid))
  private val demandMisses = VecInit(io.demand.map(demand => demand.valid && demand.bits.load.missAccepted.get))
  private val lookupMask = Mux(demandMisses.asUInt.orR, demandMisses, demands)
  private val lookup = PriorityMux(lookupMask, io.demand.map(_.bits))
  private val prefetch = io.prefetch.bits
  private val refill = io.refill.bits
  private val chainHit = io.refill.valid && refill.chainHit.valid
  private val prefetchLookup = io.prefetch.valid && !prefetch.dataHit
  private val demandLookup = !chainHit && (demandMisses.asUInt.orR || (demands.asUInt.orR && !prefetchLookup))
  private val trigger = Mux(chainHit, refill.chainHit.bits, prefetch.trigger)
  table.io.lookup.valid := active && (demandLookup || prefetchLookup || chainHit)
  table.io.lookup.bits.pc := Mux(demandLookup, lookup.info.pc, trigger.pc)
  table.io.lookup.bits.dataType := Mux(demandLookup, lookup.info.dataType, trigger.dataType)
  table.io.lookup.bits.offset := Mux(demandLookup, lookup.load.paddr(blockOffBits - 1, 0), trigger.offset)
  table.io.lookup.bits.source := Mux(demandLookup, LLDPValueSource.Demand,
    Mux(chainHit || prefetch.fromLLDP, LLDPValueSource.Chain, LLDPValueSource.Spatial))
  table.io.lookup.bits.depth := !demandLookup && trigger.depth

  private val lookupMSHR = Mux(demandLookup, lookup.load.mshr.get, prefetch.mshr)
  private val lookupBlock = get_block_addr(Mux(demandLookup, lookup.load.paddr, Mux(chainHit, refill.paddr, prefetch.paddr)))
  private val missForHint = !chainHit && Mux(demandLookup, lookup.load.missAccepted.get, prefetch.allocated)

  private val virtualCandidateQueue = Module(new Queue(
    chiselTypeOf(table.io.candidate.bits), candidateQueueDepth, hasFlush = true))
  virtualCandidateQueue.io.flush.get := !active
  // Scans use spare translation bandwidth and cannot fill the L1 candidate FIFO.
  private val candidate = if (scanDegree > 0) {
    val extra = Module(new Queue(chiselTypeOf(table.io.candidate.bits), candidateQueueDepth, hasFlush = true))
    extra.io.flush.get := !active
    val scan = table.io.candidate.bits.source === LLDPValueSource.Scan
    virtualCandidateQueue.io.enq.valid := table.io.candidate.valid && !scan
    virtualCandidateQueue.io.enq.bits := table.io.candidate.bits
    extra.io.enq.valid := table.io.candidate.valid && scan
    extra.io.enq.bits := table.io.candidate.bits
    table.io.candidate.ready := scan || virtualCandidateQueue.io.enq.ready
    XSPerfAccumulate("lldp_scan_candidate_drop", extra.io.enq.valid && !extra.io.enq.ready)
    XSPerfAccumulate("lldp_scan_queued", extra.io.enq.fire)
    val arb = Module(new Arbiter(chiselTypeOf(table.io.candidate.bits), 2))
    arb.io.in(0) <> virtualCandidateQueue.io.deq
    arb.io.in(1) <> extra.io.deq
    arb.io.out
  } else {
    virtualCandidateQueue.io.enq <> table.io.candidate
    virtualCandidateQueue.io.deq
  }

  // One triggering demand per MSHR. The block check prevents a recycled MSHR
  // from consuming a hint that belongs to a different refill.
  private val valid = RegInit(VecInit.fill(cfg.nMissEntries)(false.B))
  private val hints = Reg(Vec(cfg.nMissEntries, chiselTypeOf(table.io.hint.bits)))
  private val blocks = Reg(Vec(cfg.nMissEntries, UInt((PAddrBits - blockOffBits).W)))
  private val fillValid = io.refill.valid && !refill.chainHit.valid
  private val nextHint = RegEnable(table.io.hint.bits, table.io.hint.valid && missForHint)
  private val nextMshr = RegEnable(lookupMSHR, table.io.hint.valid && missForHint)
  private val nextBlock = RegEnable(lookupBlock >> blockOffBits, table.io.hint.valid && missForHint)
  private val hintEligible = RegNext(table.io.hint.valid && missForHint, false.B) && active && !valid(nextMshr)
  private val wroteHint = hintEligible && !(fillValid && nextMshr === refill.mshr)
  private val bypassHint = hintEligible && nextMshr === refill.mshr && nextBlock === (refill.paddr >> blockOffBits)
  private val refillMatches = bypassHint || (valid(refill.mshr) && blocks(refill.mshr) === (refill.paddr >> blockOffBits))
  private val hint = Mux(bypassHint, nextHint, hints(refill.mshr))
  private val refillReturnQueue = Module(new Queue(chiselTypeOf(table.io.returned.bits), eventQueueDepth, hasFlush = true))
  refillReturnQueue.io.flush.get := !active
  refillReturnQueue.io.enq.valid := active && fillValid && refill.readable && refillMatches
  refillReturnQueue.io.enq.bits.hint := hint
  private val windowBits = refillReturnQueue.io.enq.bits.bytes.getWidth
  refillReturnQueue.io.enq.bits.bytes := (refill.data >> Cat(hint.offset, 0.U(3.W)))(windowBits - 1, 0)
  refillReturnQueue.io.enq.bits.refill.foreach(_ := true.B)
  refillReturnQueue.io.enq.bits.origin.foreach(_ := refill.paddr >> blockOffBits)
  refillReturnQueue.io.enq.bits.fieldLane.foreach(lane => lane := 0.U.asTypeOf(lane))
  private val hitLookup = table.io.hint.valid && chainHit
  private val chainHitReturnQueue = Module(new Queue(chiselTypeOf(table.io.returned.bits), eventQueueDepth, hasFlush = true))
  chainHitReturnQueue.io.flush.get := !active
  private val s1_hitValid = RegNext(hitLookup && active, false.B)
  private val s1_hitHint = RegEnable(table.io.hint.bits, hitLookup)
  private val s1_hitBytes = RegEnable((refill.data >> Cat(trigger.offset, 0.U(3.W)))(63, 0), hitLookup)
  chainHitReturnQueue.io.enq.valid := active && s1_hitValid
  chainHitReturnQueue.io.enq.bits.hint := s1_hitHint
  chainHitReturnQueue.io.enq.bits.bytes := s1_hitBytes
  chainHitReturnQueue.io.enq.bits.refill.foreach(_ := false.B)
  chainHitReturnQueue.io.enq.bits.origin.foreach(_ := 0.U)
  chainHitReturnQueue.io.enq.bits.fieldLane.foreach(lane => lane := 0.U.asTypeOf(lane))

  private val returnArb = Module(new RRArbiter(chiselTypeOf(table.io.returned.bits), if (hasL1Cooperation) 3 else 2))
  returnArb.io.in(0) <> refillReturnQueue.io.deq
  returnArb.io.in(1) <> chainHitReturnQueue.io.deq
  io.cooperation.foreach { joint =>
    val rules = table.io.cooperation.get
    joint.relations := rules.relations
    joint.invalidate := rules.invalidate
    joint.bind := rules.bind
    rules.grant := joint.grant

    // The pending queue keeps the bytes from the demand itself. Mark this
    // replay as terminal so a hit or refill cannot start another LLDP chain.
    val field = joint.fieldReplay
    val port = returnArb.io.in(2)
    val code = field.bits.field
    val fits = (code(5, 0) +& (1.U(8.W) << code(7, 6))) <= 64.U
    val discard = !active || !fits
    field.ready := discard || port.ready
    port.valid := field.valid && !discard
    port.bits.hint.row := field.bits.row
    port.bits.hint.generation := 0.U
    port.bits.hint.dataType.size := code(7, 6)
    port.bits.hint.dataType.sext := code(8)
    port.bits.hint.dataType.floating := false.B
    port.bits.hint.offset := code(5, 0)
    port.bits.hint.source := LLDPValueSource.Chain
    port.bits.bytes := field.bits.bytes
    port.bits.refill.foreach(_ := false.B)
    port.bits.origin.get := 0.U
    port.bits.fieldLane.get.valid := true.B
    port.bits.fieldLane.get.bits := field.bits.lane

    XSPerfAccumulate("lldp_field_replay", port.fire && rules.bind.valid && rules.grant.valid)
    XSPerfAccumulate("lldp_field_replay_drop", field.fire && !(rules.bind.valid && rules.grant.valid && port.fire))
  }
  table.io.returned <> returnArb.io.out

  when(fillValid) {
    valid(refill.mshr) := false.B
  }
  when(wroteHint) {
    valid(nextMshr) := true.B
    hints(nextMshr) := nextHint
    blocks(nextMshr) := nextBlock
  }
  when(!active) {
    valid.foreach(_ := false.B)
  }

  private val pending = Reg(chiselTypeOf(candidate.bits))
  private val paddr = Reg(UInt(PAddrBits.W))
  private val retries = RegInit(0.U(translationRetryBits.W))
  private val killed = RegInit(false.B)
  private val idle :: translate :: waitTLB :: waitPmp :: retry :: send :: Nil = Enum(6)
  private val state = RegInit(idle)
  table.io.pendingBase := pending.baseOwner
  private val staleBase = state =/= idle && table.io.staleBase
  private val cancel = killed || !active || staleBase
  private val inMemory = PmemRanges.map(_.cover(paddr)).reduce(_ || _)

  candidate.ready := state === idle
  when(candidate.fire && active) {
    pending := candidate.bits
    retries := 0.U
    killed := false.B
    state := translate
  }
  when(state =/= idle && (!active || staleBase)) {
    killed := true.B
  }

  io.tlb.req.valid := state === translate && !cancel
  io.tlb.req.bits := 0.U.asTypeOf(io.tlb.req.bits)
  io.tlb.req.bits.fullva := pending.vaddr
  io.tlb.req.bits.vaddr := pending.vaddr(VAddrBits - 1, 0)
  io.tlb.req.bits.checkfullva := true.B
  io.tlb.req.bits.cmd := TlbCmd.read
  io.tlb.req.bits.size := pending.dataType.size
  io.tlb.req.bits.isPrefetch := true.B
  io.tlb.req_kill := false.B
  io.tlb.resp.ready := true.B
  when(state === translate) {
    when(cancel) {
      state := idle
    }.elsewhen(io.tlb.req.fire) {
      state := waitTLB
    }
  }
  private val response = io.tlb.resp.bits
  private val excp = response.excp.head
  private val badPage = excp.pf.ld || excp.af.ld || excp.gpf.ld || Pbmt.isUncache(response.pbmt.head)
  private val denied = io.pmp.ld || io.pmp.mmio || !inMemory
  when(state === waitTLB && io.tlb.resp.fire) {
    when(cancel) {
      state := idle
    }.elsewhen(response.miss) {
      state := Mux(retries.andR, idle, retry)
      retries := retries + 1.U
    }.elsewhen(badPage) {
      state := idle
    }.otherwise {
      paddr := response.paddr.head
      state := waitPmp
    }
  }
  when(state === retry) {
    state := Mux(cancel, idle, translate)
  }
  when(state === waitPmp) {
    state := Mux(denied || cancel, idle, send)
  }
  io.cooperation.foreach { joint =>
    val tag = pending.coopOwner.get
    val tlbDrop = state === waitTLB && io.tlb.resp.fire && Mux(response.miss, retries.andR, badPage)
    joint.drop.valid := tag.valid && active && !killed && (staleBase || tlbDrop || (state === waitPmp && denied))
    joint.drop.bits := tag.bits
    io.request.bits.coopOwner.get := tag
  }
  private val scan = pending.source === LLDPValueSource.Scan
  io.l2Request.valid := state === send && !cancel && scan
  io.l2Request.bits.addr := get_block_addr(paddr)
  io.l2Request.bits.source := MemReqSource.Prefetch2L2LLDPScan.id.U
  io.request.valid := state === send && !cancel && !scan
  io.request.bits.paddr := get_block_addr(paddr)
  io.request.bits.vaddr := get_block_addr(pending.vaddr(VAddrBits - 1, 0))
  io.request.bits.confidence := 0.U
  io.request.bits.is_store := false.B
  io.request.bits.pf_source.value := L1_HW_PREFETCH_LLDP
  io.request.bits.temporalOwner.foreach(_ := DontCare)
  private val nextTrigger = io.request.bits.triggerForLLDP.get
  nextTrigger.valid := true.B
  nextTrigger.bits.pc := pending.consumer
  nextTrigger.bits.offset := paddr(blockOffBits - 1, 0)
  nextTrigger.bits.dataType := pending.dataType
  nextTrigger.bits.source := pending.source.asUInt
  nextTrigger.bits.depth := pending.source === LLDPValueSource.Chain
  when(state === send && (io.request.fire || io.l2Request.fire || cancel)) {
    state := idle
  }

  XSPerfAccumulate("lldp_dependence", table.io.train.fire)
  XSPerfAccumulate("lldp_shadd_sample", table.io.train.fire && train.bits.descriptor.needsBase && train.bits.base.valid)
  XSPerfAccumulate("lldp_shadd_unpaired", table.io.train.fire && train.bits.descriptor.needsBase && !train.bits.base.valid)
  XSPerfAccumulate("lldp_shadd_stale", !scan && active && !killed && staleBase)
  XSPerfAccumulate("lldp_shadd_fire", io.request.fire && pending.baseOwner.valid)
  XSPerfAccumulate("lldp_hint", table.io.hint.valid)
  XSPerfAccumulate("lldp_refill_return", refillReturnQueue.io.enq.fire)
  XSPerfAccumulate("lldp_chain_hit_return", chainHitReturnQueue.io.enq.fire)
  XSPerfAccumulate("lldp_chain_hit_drop", chainHitReturnQueue.io.enq.valid && !chainHitReturnQueue.io.enq.ready)
  XSPerfAccumulate("lldp_refill_drop", refillReturnQueue.io.enq.valid && !refillReturnQueue.io.enq.ready)
  XSPerfAccumulate("lldp_tlb_retry", state === waitTLB && io.tlb.resp.fire && io.tlb.resp.bits.miss)
  XSPerfAccumulate("lldp_l1_fire", io.request.fire)
  table.io.scan.foreach { stats =>
    XSPerfAccumulate("lldp_scan_batches", stats.start)
    XSPerfAccumulate("lldp_scan_full", stats.full)
    XSPerfAccumulate("lldp_scan_fields", stats.field)
    XSPerfAccumulate("lldp_scan_duplicates", stats.duplicate)
    XSPerfAccumulate("lldp_scan_stale", scan && active && !killed && staleBase)
    XSPerfAccumulate("lldp_scan_tlb_drop", scan && state === waitTLB && io.tlb.resp.fire && !cancel &&
      Mux(response.miss, retries.andR, badPage))
    XSPerfAccumulate("lldp_scan_pmp_drop", scan && state === waitPmp && !cancel && denied)
    XSPerfAccumulate("lldp_scan_l2_fire", io.l2Request.fire)
  }
  XSPerfAccumulate("lldp_lookup_contention", demandLookup && prefetchLookup)
  for ((source, name) <- Seq(
    LLDPValueSource.Demand -> "demand",
    LLDPValueSource.Spatial -> "spatial",
    LLDPValueSource.Chain -> "chain"
  )) {
    XSPerfAccumulate(s"lldp_l1_fire_$name", io.request.fire && pending.source === source)
    XSPerfAccumulate(s"lldp_l1_alloc_$name", io.prefetch.valid && prefetch.allocated && prefetch.trigger.source === source.asUInt)
    XSPerfAccumulate(s"lldp_l1_merge_$name", io.prefetch.valid && prefetch.merged && prefetch.trigger.source === source.asUInt)
  }
}
