package xiangshan.mem.prefetch.lldp

import xiangshan.mem.prefetch.lldp.LLDPPolicy._
import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.cache.mmu.{Pbmt, TlbCmd, TlbRequestIO}
import xiangshan.mem.L1PrefetchReq
import xiangshan.mem.prefetch.PrefetchModule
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
    val tlb = new TlbRequestIO(nRespDups = 2)
    val pmp = Flipped(new PMPRespBundle)
    val request = Decoupled(new L1PrefetchReq)
  })

  private val active = io.enable && !io.translationFlush
  private val table = Module(new LLDPTable(VAddrBits, blockOffBits))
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
  virtualCandidateQueue.io.enq <> table.io.candidate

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
  refillReturnQueue.io.enq.bits.bytes := (refill.data >> Cat(hint.offset, 0.U(3.W)))(63, 0)
  private val hitLookup = table.io.hint.valid && chainHit
  private val chainHitReturnQueue = Module(new Queue(chiselTypeOf(table.io.returned.bits), eventQueueDepth, hasFlush = true))
  chainHitReturnQueue.io.flush.get := !active
  private val s1_hitValid = RegNext(hitLookup && active, false.B)
  private val s1_hitHint = RegEnable(table.io.hint.bits, hitLookup)
  private val s1_hitBytes = RegEnable((refill.data >> Cat(trigger.offset, 0.U(3.W)))(63, 0), hitLookup)
  chainHitReturnQueue.io.enq.valid := active && s1_hitValid
  chainHitReturnQueue.io.enq.bits.hint := s1_hitHint
  chainHitReturnQueue.io.enq.bits.bytes := s1_hitBytes

  private val returnArb = Module(new RRArbiter(chiselTypeOf(table.io.returned.bits), 2))
  returnArb.io.in(0) <> refillReturnQueue.io.deq
  returnArb.io.in(1) <> chainHitReturnQueue.io.deq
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

  private val candidate = virtualCandidateQueue.io.deq
  private val pending = Reg(chiselTypeOf(candidate.bits))
  private val paddr = Reg(UInt(PAddrBits.W))
  private val retries = RegInit(0.U(translationRetryBits.W))
  private val killed = RegInit(false.B)
  private val idle :: translate :: waitTLB :: waitPmp :: retry :: send :: Nil = Enum(6)
  private val state = RegInit(idle)
  private val cancel = killed || !active
  private val inMemory = PmemRanges.map(_.cover(paddr)).reduce(_ || _)

  candidate.ready := state === idle
  when(candidate.fire && active) {
    pending := candidate.bits
    retries := 0.U
    killed := false.B
    state := translate
  }
  when(state =/= idle && !active) {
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
  when(state === waitTLB && io.tlb.resp.fire) {
    val response = io.tlb.resp.bits
    val excp = response.excp.head
    val badPage = excp.pf.ld || excp.af.ld || excp.gpf.ld || Pbmt.isUncache(response.pbmt.head)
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
    state := Mux(io.pmp.ld || io.pmp.mmio || !inMemory || cancel, idle, send)
  }
  io.request.valid := state === send && !cancel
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
  when(state === send && (io.request.fire || cancel)) {
    state := idle
  }

  XSPerfAccumulate("lldp_dependence", table.io.train.fire)
  XSPerfAccumulate("lldp_hint", table.io.hint.valid)
  XSPerfAccumulate("lldp_refill_return", refillReturnQueue.io.enq.fire)
  XSPerfAccumulate("lldp_chain_hit_return", chainHitReturnQueue.io.enq.fire)
  XSPerfAccumulate("lldp_chain_hit_drop", chainHitReturnQueue.io.enq.valid && !chainHitReturnQueue.io.enq.ready)
  XSPerfAccumulate("lldp_refill_drop", refillReturnQueue.io.enq.valid && !refillReturnQueue.io.enq.ready)
  XSPerfAccumulate("lldp_tlb_retry", state === waitTLB && io.tlb.resp.fire && io.tlb.resp.bits.miss)
  XSPerfAccumulate("lldp_l1_fire", io.request.fire)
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
