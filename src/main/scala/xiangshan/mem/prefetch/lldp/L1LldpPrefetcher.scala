package xiangshan.mem.prefetch.lldp

import xiangshan.mem.prefetch.PrefetchModule
import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.{ChiselDB, XSPerfAccumulate}
import xiangshan.{DebugOptionsKey, XSCoreParamsKey}
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.cache.mmu.{Pbmt, TlbCmd, TlbRequestIO}
import xiangshan.mem.L1PrefetchReq
import xiangshan.mem.prefetch.temporal.{L1TemporalLoad, L1TemporalPrefetcher}

private[xiangshan] class L1LldpPrefetcher(implicit p: Parameters) extends PrefetchModule {
  import L1TemporalPrefetcher.ContextBits

  val io = IO(new Bundle {
    val enable = Input(Bool())
    val context = Input(UInt(ContextBits.W))
    val contextChanged = Input(Bool())
    val train = Flipped(Vec(LD_TRAIN_WIDTH, Valid(new LldpDependence(VAddrBits))))
    val demand = Flipped(Vec(LD_TRAIN_WIDTH, Valid(new Bundle {
      val load = new L1TemporalLoad
      val info = new LldpLoadInfo
    })))
    val refill = Flipped(Valid(new LldpRefill))
    val prefetch = Flipped(Valid(new LldpPrefetchResult))
    val prefetchHit = Flipped(Valid(new LldpPrefetchHit))
    val dependenceToTP = Decoupled(new LldpDependencePCs(VAddrBits))
    val tlb = new TlbRequestIO(nRespDups = 2)
    val pmp = Flipped(new PMPRespBundle)
    val request = Decoupled(new L1PrefetchReq)
  })

  private val active = io.enable && !io.contextChanged
  private val table = Module(new LldpTable(VAddrBits, ContextBits, blockOffBits))
  table.io.context := io.context
  table.io.clear := !active
  // Core-side training events cannot be retried. Buffer simultaneous lanes
  // before arbitrating, and count only an eligible lane's unsuccessful enqueue.
  private def bufferedLanes[T <: Data](inputs: Vec[ValidIO[T]], clear: Bool, counter: String): DecoupledIO[T] = {
    val arb = Module(new RRArbiter(chiselTypeOf(inputs.head.bits), inputs.size))
    val drops = inputs.zip(arb.io.in).map { case (sample, port) =>
      val lane = Module(new Queue(chiselTypeOf(sample.bits), LldpPolicy.LaneQueueDepth, flow = true, hasFlush = true))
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

  private val demands = VecInit(io.demand.map(_.valid))
  private val demandMisses = VecInit(io.demand.map(demand => demand.valid && demand.bits.load.missAccepted.get))
  private val lookupMask = Mux(demandMisses.asUInt.orR, demandMisses, demands)
  private val lookup = PriorityMux(lookupMask, io.demand.map(_.bits))
  private val prefetch = io.prefetch.bits
  private val refill = io.refill.bits
  private val hit = io.prefetchHit.bits
  private val hitLookup = io.prefetchHit.valid && hit.trigger.context === io.context
  private val prefetchLookup = io.prefetch.valid && !prefetch.cacheHit &&
    (prefetch.allocated || prefetch.merged) && prefetch.trigger.context === io.context
  private val demandLookup = demandMisses.asUInt.orR ||
    (demands.asUInt.orR && !prefetchLookup && !hitLookup)
  private val prefetchMissLookup = !demandLookup && prefetchLookup
  private val prefetchHitLookup = !demandLookup && !prefetchLookup && hitLookup
  private val trigger = Mux(prefetchHitLookup, hit.trigger, prefetch.trigger)
  table.io.lookup.valid := active && (demandLookup || prefetchMissLookup || prefetchHitLookup)
  table.io.lookup.bits.pc := Mux(demandLookup, lookup.info.pc, trigger.pc)
  table.io.lookup.bits.dataType := Mux(demandLookup, lookup.info.dataType, trigger.dataType)
  table.io.lookup.bits.offset := Mux(demandLookup, lookup.load.paddr(blockOffBits - 1, 0), trigger.offset)
  table.io.lookup.bits.source := Mux(demandLookup, LldpValueSource.Demand,
    Mux(prefetchHitLookup, hit.source,
      Mux(prefetch.fromLldp, LldpValueSource.Chain, LldpValueSource.Spatial)))
  table.io.lookup.bits.depth := !demandLookup && trigger.depth

  private val lookupMshr = Mux(demandLookup, lookup.load.mshr.get, prefetch.mshr)
  private val lookupBlock = Mux(demandLookup, lookup.load.paddr, prefetch.paddr) >> blockOffBits
  private val missForHint = Mux(demandLookup, lookup.load.missAccepted.get, prefetchMissLookup && prefetch.allocated)

  private class Candidate extends Bundle {
    val vaddr = UInt(64.W)
    val context = UInt(ContextBits.W)
    val consumer = UInt(VAddrBits.W)
    val dataType = new LldpDataType
    val source = LldpValueSource()
  }
  private val candidates = Module(new Queue(new Candidate, LldpPolicy.CandidateQueueDepth, hasFlush = true))
  candidates.io.flush.get := !active

  candidates.io.enq.valid := table.io.candidate.valid
  table.io.candidate.ready := candidates.io.enq.ready
  candidates.io.enq.bits.vaddr := table.io.candidate.bits.vaddr
  candidates.io.enq.bits.context := table.io.candidate.bits.context
  candidates.io.enq.bits.consumer := table.io.candidate.bits.consumer
  candidates.io.enq.bits.dataType := table.io.candidate.bits.dataType
  candidates.io.enq.bits.source := table.io.candidate.bits.source

  // One triggering demand per MSHR. The block check prevents a recycled MSHR
  // from consuming a hint that belongs to a different refill.
  private val valid = RegInit(VecInit.fill(cfg.nMissEntries)(false.B))
  private val hints = Reg(Vec(cfg.nMissEntries, chiselTypeOf(table.io.hint.bits)))
  private val blocks = Reg(Vec(cfg.nMissEntries, UInt((PAddrBits - blockOffBits).W)))
  private val contexts = Reg(Vec(cfg.nMissEntries, UInt(ContextBits.W)))
  private val fillValid = io.refill.valid
  private val nextHint = RegEnable(table.io.hint.bits, table.io.hint.valid && missForHint)
  private val nextMshr = RegEnable(lookupMshr, table.io.hint.valid && missForHint)
  private val nextBlock = RegEnable(lookupBlock, table.io.hint.valid && missForHint)
  private val nextContext = RegEnable(io.context, table.io.hint.valid && missForHint)
  private val hintEligible = RegNext(table.io.hint.valid && missForHint, false.B) && active &&
    nextContext === io.context && !valid(nextMshr)
  private val bypassHint = hintEligible && nextMshr === refill.mshr && nextBlock === (refill.paddr >> blockOffBits)
  private val refillMatches = bypassHint || (valid(refill.mshr) &&
    blocks(refill.mshr) === (refill.paddr >> blockOffBits) && contexts(refill.mshr) === io.context
  )
  private val hint = Mux(bypassHint, nextHint, hints(refill.mshr))
  private val returned = Module(new Queue(chiselTypeOf(table.io.returned.bits), LldpPolicy.ReturnQueueDepth, hasFlush = true))
  returned.io.flush.get := !active
  returned.io.enq.valid := active && fillValid && refill.readable && refillMatches
  returned.io.enq.bits.hint := hint
  returned.io.enq.bits.bytes := (refill.data >> Cat(hint.offset, 0.U(3.W)))(63, 0)
  private val hitWithBytes = table.io.hint.valid &&
    Mux(demandLookup, lookup.load.data.get.valid, prefetchHitLookup && hit.data.valid)
  private val hitReturns = Module(new Queue(chiselTypeOf(table.io.returned.bits), LldpPolicy.ReturnQueueDepth, hasFlush = true))
  hitReturns.io.flush.get := !active
  hitReturns.io.enq.valid := active && RegNext(hitWithBytes, false.B)
  hitReturns.io.enq.bits.hint := RegEnable(table.io.hint.bits, hitWithBytes)
  hitReturns.io.enq.bits.bytes := RegEnable(Mux(demandLookup, lookup.load.data.get.bits, hit.data.bits), hitWithBytes)

  private val returnArb = Module(new RRArbiter(chiselTypeOf(table.io.returned.bits), 2))
  returnArb.io.in(0) <> returned.io.deq
  returnArb.io.in(1) <> hitReturns.io.deq
  table.io.returned <> returnArb.io.out

  when(fillValid) {
    valid(refill.mshr) := false.B
  }
  when(hintEligible && !(fillValid && nextMshr === refill.mshr)) {
    valid(nextMshr) := true.B
    hints(nextMshr) := nextHint
    blocks(nextMshr) := nextBlock
    contexts(nextMshr) := nextContext
  }
  when(!active) {
    valid.foreach(_ := false.B)
  }

  private val candidate = candidates.io.deq
  private val pending = Reg(chiselTypeOf(candidate.bits))
  private val paddr = Reg(UInt(PAddrBits.W))
  private val retries = RegInit(0.U(LldpPolicy.TranslationRetryBits.W))
  private val killed = RegInit(false.B)
  private val idle :: translate :: waitTlb :: waitPmp :: retry :: send :: Nil = Enum(6)
  private val state = RegInit(idle)
  private val cancel = killed || !active || pending.context =/= io.context
  private val inMemory = PmemRanges.map(_.cover(paddr)).reduce(_ || _)
  private val staleCandidate = !active || candidate.bits.context =/= io.context

  candidate.ready := state === idle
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
  io.tlb.req.bits.checkfullva := true.B
  io.tlb.req.bits.cmd := TlbCmd.read
  io.tlb.req.bits.size := pending.dataType.size
  io.tlb.req.bits.fromHwPrefetch := true.B
  io.tlb.req_kill := false.B
  io.tlb.resp.ready := true.B
  when(state === translate) {
    when(cancel) {
      state := idle
    }.elsewhen(io.tlb.req.fire) {
      state := waitTlb
    }
  }
  when(state === waitTlb && io.tlb.resp.fire) {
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
  io.request.bits.alias := get_alias(pending.vaddr(VAddrBits - 1, 0))
  io.request.bits.confidence := 0.U
  io.request.bits.is_store := false.B
  io.request.bits.pf_source.value := L1_HW_PREFETCH_LLDP
  io.request.bits.temporalOwner.foreach(_ := DontCare)
  private val nextTrigger = io.request.bits.lldpTrigger.get
  nextTrigger.valid := true.B
  nextTrigger.bits.pc := pending.consumer
  nextTrigger.bits.context := pending.context
  nextTrigger.bits.offset := paddr(blockOffBits - 1, 0)
  nextTrigger.bits.dataType := pending.dataType
  nextTrigger.bits.source := pending.source.asUInt
  nextTrigger.bits.depth := pending.source === LldpValueSource.Chain
  when(state === send && (io.request.fire || cancel)) {
    state := idle
  }

  if (p(DebugOptionsKey).EnableChiselDB) {
    val hartId = p(XSCoreParamsKey).HartId
    val dependence = table.io.train
    val sample = dependence.bits.dependence
    // Cast signed and enum fields here, before ChiselDB builds its external module.
    val trainTrace = Wire(new Bundle {
      val producer = UInt(VAddrBits.W)
      val consumer = UInt(VAddrBits.W)
      val contextId = UInt(ContextBits.W)
      val length = UInt(2.W)
      val displacement = UInt(12.W)
      val steps = Vec(2, new Bundle {
        val op = UInt(LldpReplayOp.getWidth.W)
        val immediate = UInt(12.W)
        val word = Bool()
      })
      val consumerType = new LldpDataType
    })
    trainTrace.producer := sample.producer
    trainTrace.consumer := sample.consumer
    trainTrace.contextId := io.context
    trainTrace.length := sample.descriptor.length
    trainTrace.displacement := sample.descriptor.displacement.asUInt
    trainTrace.consumerType := sample.consumerType
    for ((out, step) <- trainTrace.steps.zip(sample.descriptor.steps)) {
      out.op := step.op.asUInt
      out.immediate := step.immediate.asUInt
      out.word := step.word
    }
    ChiselDB.createTable(s"L1DataPrefetchDependence$hartId", chiselTypeOf(trainTrace), basicDB = true)
      .log(trainTrace, dependence.fire, "LLDPTrain", clock, reset)
  }

  XSPerfAccumulate("lldp_dependence", table.io.train.fire)
  XSPerfAccumulate("lldp_dependence_commit", io.dependenceToTP.fire)
  XSPerfAccumulate("lldp_hint", table.io.hint.valid)
  XSPerfAccumulate("lldp_refill_return", returned.io.enq.fire)
  XSPerfAccumulate("lldp_hit_return", hitReturns.io.enq.fire)
  XSPerfAccumulate("lldp_hit_drop", hitReturns.io.enq.valid && !hitReturns.io.enq.ready)
  XSPerfAccumulate("lldp_refill_drop", returned.io.enq.valid && !returned.io.enq.ready)
  XSPerfAccumulate("lldp_tlb_retry", state === waitTlb && io.tlb.resp.fire && io.tlb.resp.bits.miss)
  XSPerfAccumulate("lldp_l1_fire", io.request.fire)
  XSPerfAccumulate("lldp_lookup_contention", demandLookup && prefetchLookup)
  for ((source, name) <- Seq(
    LldpValueSource.Demand -> "demand",
    LldpValueSource.Spatial -> "spatial",
    LldpValueSource.Chain -> "chain"
  )) {
    XSPerfAccumulate(s"lldp_l1_fire_$name", io.request.fire && pending.source === source)
    XSPerfAccumulate(s"lldp_l1_alloc_$name", io.prefetch.valid && prefetch.allocated && prefetch.trigger.source === source.asUInt)
    XSPerfAccumulate(s"lldp_l1_merge_$name", io.prefetch.valid && prefetch.merged && prefetch.trigger.source === source.asUInt)
  }
}
