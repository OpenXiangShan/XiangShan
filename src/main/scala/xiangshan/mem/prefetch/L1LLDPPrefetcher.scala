package xiangshan.mem.prefetch

import xiangshan.mem.prefetch.LLDPPolicy._
import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xiangshan.Redirect
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.cache.MissTrackInvalidate
import xiangshan.cache.mmu.{Pbmt, TlbCmd, TlbRequestIO}
import xiangshan.mem.L1PrefetchReq
import xiangshan.mem.prefetch.temporal.{L1TPLoad, TPRole}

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
    val invalidate = Flipped(Valid(new MissTrackInvalidate))
    val addressTrain = Flipped(Vec(LD_TRAIN_WIDTH, Valid(new LLDPAddressTrain)))
    val redirect = Flipped(Valid(new Redirect))
    val role = Decoupled(new TPRole(VAddrBits))
    val tlb = new TlbRequestIO(nRespDups = 2)
    val pmp = Flipped(new PMPRespBundle)
    val request = Decoupled(new L1PrefetchReq)
  })

  private val active = io.enable && !io.translationFlush
  private val table = Module(new LLDPTable(VAddrBits, blockOffBits))
  private val aliasBits = cacheParams.aliasBitsOpt.getOrElse(1)
  private val address = Module(new LLDPAddressPredictor(VAddrBits, PAddrBits, aliasBits))
  private val owners = Module(new LLDPAddressOwners)
  owners.io.clear := !active
  address.io.clearOwners := !active
  table.io.flush := !active
  owners.io.prefetch := io.prefetch
  owners.io.refill.bits := io.refill.bits
  owners.io.refill.valid := io.refill.valid && !io.refill.bits.chainHit.valid
  owners.io.invalidate := io.invalidate
  for ((load, demand) <- owners.io.demand.zip(io.demand)) {
    load.valid := demand.valid && active
    load.bits := demand.bits.load
  }
  address.io.feedback <> owners.io.feedback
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
  io.role <> table.io.role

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
  private val addressRule = table.io.addressRule
  address.io.lookup.valid := addressRule.valid
  address.io.lookup.bits.producer := table.io.lookup.bits.pc
  address.io.lookup.bits.consumer := addressRule.bits.consumer
  address.io.lookup.bits.producerAddress := lookupBlock | table.io.lookup.bits.offset
  address.io.lookup.bits.ruleGeneration := addressRule.bits.generation
  address.io.observe := PopCount(demands.asUInt) +& prefetchLookup +& chainHit

  private val addressTrain = bufferedLanes(io.addressTrain, !active || io.redirect.valid, "lldp_address_train_drop")
  private val addressQueue = Module(new Queue(new Bundle {
    val train = new LLDPAddressTrain
    val retries = UInt(retryBits.W)
  }, addressQueueDepth, pipe = true, hasFlush = true))
  addressQueue.io.flush.get := !active || io.redirect.valid
  private val sample = addressQueue.io.deq.bits
  table.io.addressTrainKey.producer := sample.train.producer
  table.io.addressTrainKey.consumer := sample.train.consumer
  private val generation = table.io.addressTrainGeneration
  private val retrySample = addressQueue.io.deq.valid && !generation.valid && sample.retries < retryBudget.U
  addressQueue.io.enq.valid := !addressQueue.io.flush.get && (retrySample || addressTrain.valid)
  addressQueue.io.enq.bits.train := Mux(retrySample, sample.train, addressTrain.bits)
  addressQueue.io.enq.bits.retries := Mux(retrySample, sample.retries + 1.U, 0.U)
  addressTrain.ready := addressQueue.io.enq.ready && !retrySample && !addressQueue.io.flush.get
  addressQueue.io.deq.ready := !generation.valid || address.io.train.ready
  address.io.train.valid := addressQueue.io.deq.valid && generation.valid && !addressQueue.io.flush.get
  address.io.train.bits.key.producer := sample.train.producer
  address.io.train.bits.key.consumer := sample.train.consumer
  address.io.train.bits.key.producerAddress := sample.train.producerAddress
  address.io.train.bits.key.ruleGeneration := generation.bits
  address.io.train.bits.target.paddr := sample.train.consumerAddress
  address.io.train.bits.target.alias := get_alias(sample.train.consumerVaddr)

  private class Candidate extends Bundle {
    val vaddr = UInt(64.W)
    val paddr = UInt(PAddrBits.W)
    val consumer = UInt(VAddrBits.W)
    val dataType = new LLDPDataType
    val source = LLDPValueSource()
    val addressRef = Valid(new LLDPAddressRef)
  }
  private val candidates = Module(new Queue(new Candidate, candidateQueueDepth, hasFlush = true))
  candidates.io.flush.get := !active
  private val physical = Module(new Queue(new Candidate, physicalQueueDepth, hasFlush = true))
  physical.io.flush.get := !active
  // Meta captures the synchronous row before checking the key. Carry the
  // triggering lookup through the same two edges, including consecutive hits.
  private val s1_addressValid = RegNext(address.io.lookup.fire && active, false.B)
  private val s1_addressSource = RegEnable(table.io.lookup.bits.source, address.io.lookup.fire)
  private val s1_addressConsumer = RegEnable(addressRule.bits, address.io.lookup.fire)
  private val s2_addressValid = RegNext(s1_addressValid && active, false.B)
  private val addressSource = RegEnable(s1_addressSource, s1_addressValid)
  private val addressConsumer = RegEnable(s1_addressConsumer, s1_addressValid)
  private val physicalTarget = address.io.candidate.bits.target
  physical.io.enq.valid := address.io.candidate.valid && s2_addressValid && active
  physical.io.enq.bits.paddr := physicalTarget.paddr
  physical.io.enq.bits.vaddr := (if (cacheParams.aliasBitsOpt.isDefined) {
    Cat(physicalTarget.alias, physicalTarget.paddr(pgIdxBits - 1, 0))
  } else {
    physicalTarget.paddr
  })
  physical.io.enq.bits.consumer := addressConsumer.consumer
  physical.io.enq.bits.dataType := addressConsumer.dataType
  physical.io.enq.bits.source := addressSource
  physical.io.enq.bits.addressRef.valid := true.B
  physical.io.enq.bits.addressRef.bits := address.io.candidate.bits.ref
  address.io.admit := physical.io.enq.fire

  candidates.io.enq.valid := table.io.candidate.valid
  table.io.candidate.ready := candidates.io.enq.ready
  candidates.io.enq.bits.vaddr := table.io.candidate.bits.vaddr
  candidates.io.enq.bits.paddr := DontCare
  candidates.io.enq.bits.consumer := table.io.candidate.bits.consumer
  candidates.io.enq.bits.dataType := table.io.candidate.bits.dataType
  candidates.io.enq.bits.source := table.io.candidate.bits.source
  candidates.io.enq.bits.addressRef.valid := false.B
  candidates.io.enq.bits.addressRef.bits := DontCare

  // One triggering demand per MSHR. The block check prevents a recycled MSHR
  // from consuming a hint that belongs to a different refill.
  private val valid = RegInit(VecInit.fill(cfg.nMissEntries)(false.B))
  private val hints = Reg(Vec(cfg.nMissEntries, chiselTypeOf(table.io.hint.bits)))
  private val blocks = Reg(Vec(cfg.nMissEntries, UInt((PAddrBits - blockOffBits).W)))
  private val fillValid = io.refill.valid && !refill.chainHit.valid
  private val nextHint = RegEnable(table.io.hint.bits, table.io.hint.valid && missForHint)
  private val nextMshr = RegEnable(lookupMSHR, table.io.hint.valid && missForHint)
  private val nextBlock = RegEnable(lookupBlock >> blockOffBits, table.io.hint.valid && missForHint)
  // A refill can arrive one cycle before the address predictor decides.
  // Make its hint available immediately, and cancel only the matching
  // fallback if this lookup actually admits a physical prediction.
  private val hintEligible = Wire(Bool())
  private val wroteHint = hintEligible && !(fillValid && nextMshr === refill.mshr)
  private val resolvedMshr = RegEnable(nextMshr, wroteHint)
  private val cancelHint = RegNext(wroteHint && active, false.B) && physical.io.enq.fire
  hintEligible := RegNext(table.io.hint.valid && missForHint && active, false.B) && active &&
    (!valid(nextMshr) || (cancelHint && resolvedMshr === nextMshr))
  private val bypassHint = hintEligible && nextMshr === refill.mshr && nextBlock === (refill.paddr >> blockOffBits)
  private val refillMatches = bypassHint || (valid(refill.mshr) && !(cancelHint && resolvedMshr === refill.mshr) &&
    blocks(refill.mshr) === (refill.paddr >> blockOffBits)
  )
  private val hint = Mux(bypassHint, nextHint, hints(refill.mshr))
  private val returned = Module(new Queue(chiselTypeOf(table.io.returned.bits), eventQueueDepth, hasFlush = true))
  returned.io.flush.get := !active
  private val capture = active && fillValid && refill.readable && refillMatches
  private val captured = RegNext(capture, false.B)
  private val earlyRefill = RegEnable(bypassHint, capture)
  returned.io.enq.valid := active && captured && !(earlyRefill && physical.io.enq.fire)
  returned.io.enq.bits.hint := RegEnable(hint, capture)
  returned.io.enq.bits.bytes := RegEnable((refill.data >> Cat(hint.offset, 0.U(3.W)))(63, 0), capture)
  private val hitLookup = table.io.hint.valid && chainHit
  private val hitReturns = Module(new Queue(chiselTypeOf(table.io.returned.bits), eventQueueDepth, hasFlush = true))
  hitReturns.io.flush.get := !active
  private val s1_hitValid = RegNext(hitLookup && active, false.B)
  private val s1_hitHint = RegEnable(table.io.hint.bits, hitLookup)
  private val s1_hitBytes = RegEnable((refill.data >> Cat(trigger.offset, 0.U(3.W)))(63, 0), hitLookup)
  hitReturns.io.enq.valid := active && RegNext(s1_hitValid && active, false.B) && !physical.io.enq.fire
  hitReturns.io.enq.bits.hint := RegEnable(s1_hitHint, s1_hitValid)
  hitReturns.io.enq.bits.bytes := RegEnable(s1_hitBytes, s1_hitValid)

  private val returnArb = Module(new RRArbiter(chiselTypeOf(table.io.returned.bits), 2))
  returnArb.io.in(0) <> returned.io.deq
  returnArb.io.in(1) <> hitReturns.io.deq
  table.io.returned <> returnArb.io.out

  when(cancelHint) { valid(resolvedMshr) := false.B }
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

  private val arbitrate = Module(new RRArbiter(new Candidate, 2))
  arbitrate.io.in(0) <> candidates.io.deq
  arbitrate.io.in(1) <> physical.io.deq
  private val candidate = arbitrate.io.out
  private val pending = Reg(chiselTypeOf(candidate.bits))
  private val paddr = Reg(UInt(PAddrBits.W))
  private val retries = RegInit(0.U(translationRetryBits.W))
  private val killed = RegInit(false.B)
  private val idle :: translate :: waitTLB :: waitPmp :: retry :: send :: Nil = Enum(6)
  private val state = RegInit(idle)
  private val cancel = killed || !active
  private val inMemory = PmemRanges.map(_.cover(paddr)).reduce(_ || _)
  private val staleCandidate = !active
  private val failed = WireDefault(false.B)

  candidate.ready := state === idle
  owners.io.dropped(0).valid := candidate.fire && staleCandidate && candidate.bits.addressRef.valid
  owners.io.dropped(0).bits := candidate.bits.addressRef.bits
  owners.io.dropped(1).valid := failed && pending.addressRef.valid
  owners.io.dropped(1).bits := pending.addressRef.bits
  when(candidate.fire && !staleCandidate) {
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
  io.tlb.req.bits.checkfullva := !pending.addressRef.valid
  io.tlb.req.bits.cmd := TlbCmd.read
  io.tlb.req.bits.size := pending.dataType.size
  io.tlb.req.bits.isPrefetch := true.B
  io.tlb.req.bits.no_translate := io.tlb.req.valid && pending.addressRef.valid
  io.tlb.req.bits.pmp_addr := pending.paddr
  io.tlb.req_kill := false.B
  io.tlb.resp.ready := true.B
  when(state === translate) {
    when(cancel) {
      failed := true.B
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
      failed := true.B
      state := idle
    }.elsewhen(response.miss) {
      failed := retries.andR
      state := Mux(retries.andR, idle, retry)
      retries := retries + 1.U
    }.elsewhen(badPage) {
      failed := true.B
      state := idle
    }.otherwise {
      paddr := Mux(pending.addressRef.valid, pending.paddr, response.paddr.head)
      state := waitPmp
    }
  }
  when(state === retry) {
    failed := cancel
    state := Mux(cancel, idle, translate)
  }
  when(state === waitPmp) {
    failed := io.pmp.ld || io.pmp.mmio || !inMemory || cancel
    state := Mux(failed, idle, send)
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
  nextTrigger.bits.addressRef := pending.addressRef
  when(state === send && (io.request.fire || cancel)) {
    failed := cancel
    state := idle
  }

  XSPerfAccumulate("lldp_dependence", table.io.train.fire)
  XSPerfAccumulate("lldp_hint", table.io.hint.valid)
  XSPerfAccumulate("lldp_refill_return", returned.io.enq.fire)
  XSPerfAccumulate("lldp_chain_hit_return", hitReturns.io.enq.fire)
  XSPerfAccumulate("lldp_chain_hit_drop", hitReturns.io.enq.valid && !hitReturns.io.enq.ready)
  XSPerfAccumulate("lldp_refill_drop", returned.io.enq.valid && !returned.io.enq.ready)
  XSPerfAccumulate("lldp_tlb_retry", state === waitTLB && io.tlb.resp.fire && io.tlb.resp.bits.miss)
  XSPerfAccumulate("lldp_l1_fire", io.request.fire)
  XSPerfAccumulate("lldp_lookup_contention", demandLookup && prefetchLookup)
  XSPerfAccumulate("lldp_address_lookup_drop", address.io.lookup.valid && !address.io.lookup.ready)
  XSPerfAccumulate("lldp_address_train", address.io.train.fire)
  XSPerfAccumulate("lldp_address_promoted", address.io.promoted)
  XSPerfAccumulate("lldp_address_blocked", address.io.blocked)
  for ((source, name) <- Seq(
    LLDPValueSource.Demand -> "demand",
    LLDPValueSource.Spatial -> "spatial",
    LLDPValueSource.Chain -> "chain"
  )) {
    XSPerfAccumulate(s"lldp_l1_fire_$name", io.request.fire && pending.source === source && !pending.addressRef.valid)
    XSPerfAccumulate(s"lldp_l1_address_fire_$name", io.request.fire && pending.source === source && pending.addressRef.valid)
    XSPerfAccumulate(s"lldp_l1_alloc_$name", io.prefetch.valid && prefetch.allocated && prefetch.trigger.source === source.asUInt)
    XSPerfAccumulate(s"lldp_l1_merge_$name", io.prefetch.valid && prefetch.merged && prefetch.trigger.source === source.asUInt)
  }
}
