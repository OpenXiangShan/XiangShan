package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xiangshan.cache._

private[xiangshan] class CooperationL1Result(implicit p: Parameters) extends DCacheBundle {
  val owner = Valid(UInt(12.W))
  val paddr = UInt(PAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
  val mshr = UInt(log2Up(cfg.nMissEntries).W)
  val isTP = Bool()
  val allocated = Bool()
  val cacheHit = Bool()
  val duplicate = Bool()
  val consumer = UInt(VAddrBits.W)
  val depth = Bool()
}

private[xiangshan] class TPL1Send(implicit p: Parameters) extends DCacheBundle {
  val mshr = UInt(log2Up(cfg.nMissEntries).W)
  val paddr = UInt(PAddrBits.W)
}

/** Keep simultaneous transactions visible to the shared owners, including
  * a demand merging in the same cycle as allocation or refill.
  */
private[xiangshan] class CooperationCacheEvents(implicit p: Parameters) extends DCacheBundle {
  private val mshrBits = log2Up(cfg.nMissEntries)
  val clear = Bool()
  val result = Valid(new CooperationL1Result)
  val alloc = Vec(MissReqPortCount, Valid(UInt(mshrBits.W)))
  val sent = Vec(cfg.numMemChannels, Valid(new TPL1Send))
  val install = Valid(new MissTrackResident {
    val mshr = UInt(mshrBits.W)
    val readable = Bool()
  })
  val invalidate = Valid(new MissTrackInvalidate)
  val loads = Vec(LoadPipelineWidth, Valid(new MissTrackLoadResult {
    val pc = UInt(VAddrBits.W)
    val mshr = UInt(mshrBits.W)
    val missAccepted = Bool()
  }))
}

private[xiangshan] class TPL1Result(implicit p: Parameters) extends DCacheBundle {
  val paddr = UInt(PAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
  val mshr = UInt(log2Up(cfg.nMissEntries).W)
  val cacheHit = Bool()
  val allocated = Bool()
  val merged = Bool()
  val mshrDuplicate = Bool()
  val owner = new TPOwner
  val cooperative = Option.when(hasL1Cooperation)(Bool())
}

/** Match feedback to the exact L1 MSHR and resident set/way selected by the cache. */
private[xiangshan] class TPL1Feedback(implicit p: Parameters) extends DCacheModule {
  private val mshrBits = log2Up(cfg.nMissEntries)
  private val lineBits = PAddrBits - blockOffBits
  private val residentSlots = nSets * nWays

  val io = IO(new Bundle {
    val clear = Input(Bool())
    val result = Flipped(Valid(new TPL1Result))
    val alloc = Flipped(Vec(MissReqPortCount, Valid(UInt(mshrBits.W))))
    val sent = Flipped(Vec(cfg.numMemChannels, Valid(new TPL1Send)))
    val refill = Flipped(Valid(UInt(mshrBits.W)))
    val install = Flipped(Valid(new MissTrackResident))
    val invalidate = Flipped(Valid(new MissTrackInvalidate))
    val storeHit = Flipped(Valid(new MissTrackResident))
    val loads = Flipped(Vec(LoadPipelineWidth, Valid(new MissTrackLoadResult)))
    val monitorLoad = Flipped(Vec(LoadPipelineWidth, Valid(new MissTrackResident)))
    val loadMiss = Flipped(Vec(LoadPipelineWidth, Valid(UInt(mshrBits.W))))
    val prefetchOnly = Option.when(hasL1TP)(Input(Bool()))
    val tpResident = Option.when(hasL1Cooperation)(Output(Vec(LoadPipelineWidth, Bool())))
    val feedback = Decoupled(new TPFeedback)
    val residency = Output(new TPResidencyEvents(LoadPipelineWidth))
  })

  private class ResidentOwner extends Bundle {
    val id = new TPOwner
    val line = UInt(lineBits.W)
    val sent = Bool()
    val settled = Bool()
    val late = Bool()
    val readSettled = Bool()
  }

  private class InFlightOwner extends ResidentOwner {
    val set = UInt(idxBits.W)
  }

  private val inFlight = Reg(Vec(cfg.nMissEntries, new InFlightOwner))
  private val inflightValid = RegInit(VecInit.fill(cfg.nMissEntries)(false.B))
  private val resident = Reg(Vec(residentSlots, new ResidentOwner))
  private val pureFill = Option.when(hasL1Cooperation)(Reg(Vec(residentSlots, Bool())))
  private val residentValid = RegInit(VecInit.fill(residentSlots)(false.B))
  // Accuracy accounting is deliberately separate from feedback settlement:
  // cooperative fills and store-first uses must still count as residency outcomes.
  private val monitorPending = RegInit(VecInit.fill(residentSlots)(false.B))
  private val events = scala.collection.mutable.ArrayBuffer.empty[ValidIO[TPFeedback]]

  private def slot(set: UInt, way: UInt): UInt = {
    val idx = (set * nWays.U) + OHToUInt(way)
    idx(log2Ceil(residentSlots) - 1, 0)
  }

  private def emit(valid: Bool, owner: TPOwner): TPFeedback = {
    val event = Wire(Valid(new TPFeedback))
    event.valid := valid && !io.clear
    event.bits := 0.U.asTypeOf(event.bits)
    event.bits.owner := owner
    events += event
    event.bits
  }

  for (alloc <- io.alloc) {
    when(alloc.valid) {
      inflightValid(alloc.bits) := false.B
    }
  }

  private val result = io.result.bits
  private val cooperative = result.cooperative.getOrElse(false.B)
  private val newOwner = inFlight(result.mshr)
  when(io.result.valid && result.allocated) {
    inflightValid(result.mshr) := true.B
    newOwner := 0.U.asTypeOf(newOwner)
    newOwner.id := result.owner
    newOwner.line := result.paddr >> blockOffBits
    newOwner.set := addr_to_dcache_set(result.vaddr)
    // Cooperative targets carry no native TP record. Keep their residency for
    // field replay, but leave both feedback streams to the shared owner.
    newOwner.settled := cooperative
    newOwner.readSettled := cooperative
  }
  private val duplicate = !result.cacheHit && !result.allocated && (result.merged || result.mshrDuplicate)
  emit(io.result.valid && duplicate && !cooperative, result.owner).legacyUseful := true.B
  XSPerfAccumulate("tp_cache_duplicate", io.result.valid && result.cacheHit)
  XSPerfAccumulate("tp_mshr_allocated", io.result.valid && result.allocated)
  XSPerfAccumulate("tp_mshr_duplicate", io.result.valid && duplicate)
  XSPerfAccumulate("tp_l1_rejected", io.result.valid && !result.cacheHit && !result.allocated && !duplicate)

  for ((sent, channel) <- io.sent.zipWithIndex) {
    val id = sent.bits.mshr
    val owner = inFlight(id)
    val matches = inflightValid(id) && owner.line === (sent.bits.paddr >> blockOffBits)
    val bypass = hasL1Cooperation.B && io.result.valid && result.allocated && result.mshr === id &&
      (result.paddr >> blockOffBits) === (sent.bits.paddr >> blockOffBits)
    val first = sent.valid && (bypass || (matches && !owner.sent))
    when(first) {
      owner.sent := true.B
    }
    emit(first && !Mux(bypass, cooperative, owner.readSettled), Mux(bypass, result.owner, owner.id)).sent := true.B
    XSPerfAccumulate(s"tp_l2_sent_$channel", first)
  }

  private val hitSlots = io.loads.map(load => slot(addr_to_dcache_set(load.bits.vaddr), load.bits.way))
  private val residentHits = io.loads.zip(hitSlots).zipWithIndex.map { case ((load, index), lane) =>
    val owner = resident(index)
    val hit = load.valid && load.bits.hit && load.bits.way.orR && residentValid(index) &&
      owner.line === (load.bits.paddr >> blockOffBits)
    // TP provenance survives the first load and stores that clear the cache's prefetch bit.
    io.tpResident.foreach(_(lane) := hit && owner.sent && pureFill.get(index) && !io.clear)
    hit
  }
  private val monitorSlots = io.monitorLoad.map(load =>
    slot(addr_to_dcache_set(load.bits.vaddr), load.bits.way))
  private val monitorHits = io.monitorLoad.zip(monitorSlots).map { case (load, index) =>
    val owner = resident(index)
    load.valid && load.bits.way.orR && residentValid(index) &&
      owner.line === (load.bits.paddr >> blockOffBits)
  }
  private val readHits = residentHits.zip(hitSlots).map { case (hit, index) =>
    hit && !resident(index).readSettled
  }
  private val lateHits = io.loads.zip(io.loadMiss).map { case (load, miss) =>
    val owner = inFlight(miss.bits)
    load.valid && miss.valid && inflightValid(miss.bits) &&
      owner.line === (load.bits.paddr >> blockOffBits) &&
      owner.set === addr_to_dcache_set(load.bits.vaddr) && !owner.late
  }
  private val sameCycleLate = io.loads.zip(io.loadMiss).map { case (load, miss) =>
    load.valid && miss.valid && miss.bits === result.mshr &&
      get_block_addr(load.bits.paddr) === get_block_addr(result.paddr) &&
      addr_to_dcache_set(load.bits.vaddr) === addr_to_dcache_set(result.vaddr)
  }.reduce(_ || _)
  private val allocatedLate = io.result.valid && result.allocated && sameCycleLate
  when(allocatedLate) {
    newOwner.settled := true.B
    newOwner.late := true.B
  }
  private val allocLateFeedback = emit(allocatedLate && !cooperative, result.owner)
  allocLateFeedback.legacyUseful := true.B
  allocLateFeedback.adjustRecord := true.B
  allocLateFeedback.priority := 1.U

  private val storeSlot = slot(addr_to_dcache_set(io.storeHit.bits.vaddr), io.storeHit.bits.way)
  private val storeOwner = resident(storeSlot)
  private val storeResidentHit = io.storeHit.valid && io.storeHit.bits.way.orR && residentValid(storeSlot) &&
    storeOwner.line === (io.storeHit.bits.paddr >> blockOffBits)
  private val readWithStore = readHits.zip(hitSlots).map { case (hit, index) =>
    hit && index === storeSlot
  }.reduce(_ || _)
  private val store = storeResidentHit && !storeOwner.settled && !readWithStore

  private val evictSlot = slot(io.invalidate.bits.idx, io.invalidate.bits.way)
  private val evicted = resident(evictSlot)
  private val readWithEvict = readHits.zip(hitSlots).map { case (hit, index) =>
    hit && index === evictSlot
  }.reduce(_ || _)
  private val evict = io.invalidate.valid && io.invalidate.bits.way.orR && residentValid(evictSlot)

  private val filled = inFlight(io.refill.bits)
  private val filledSet = addr_to_dcache_set(io.install.bits.vaddr)
  private val filledSlot = slot(filledSet, io.install.bits.way)
  private val lateWithFill = lateHits.zip(io.loadMiss).map { case (hit, miss) =>
    hit && miss.bits === io.refill.bits
  }.reduce(_ || _)
  private val fillMatches = io.refill.valid && io.install.valid && inflightValid(io.refill.bits) &&
    filled.line === (io.install.bits.paddr >> blockOffBits) && filled.set === filledSet
  // An install normally shares its slot with the invalidate port. Avoid
  // retiring the same old resident twice if both ports target one slot.
  private val fillReplaces = fillMatches && residentValid(filledSlot) &&
    !(evict && evictSlot === filledSlot)
  private val evictRetire = evict && monitorPending(evictSlot)
  private val fillRetire = fillReplaces && monitorPending(filledSlot)
  private def anyMonitorHit(slotIndex: UInt): Bool = monitorHits.zip(monitorSlots).map {
    case (hit, index) => hit && index === slotIndex
  }.foldLeft(false.B)(_ || _)
  private val evictHit = evictRetire && (anyMonitorHit(evictSlot) || (storeResidentHit && storeSlot === evictSlot))
  private val fillHit = fillRetire && (anyMonitorHit(filledSlot) || (storeResidentHit && storeSlot === filledSlot))
  private def retiredSlot(slotIndex: UInt): Bool =
    (evictRetire && evictSlot === slotIndex) || (fillRetire && filledSlot === slotIndex)

  private val monitorEvents = Wire(new TPResidencyEvents(LoadPipelineWidth))
  monitorEvents.events := 0.U.asTypeOf(monitorEvents.events)
  monitorEvents.events(0).valid := evictRetire && !io.clear
  monitorEvents.events(0).bits.unused := !evictHit
  monitorEvents.events(1).valid := fillRetire && !io.clear
  monitorEvents.events(1).bits.unused := !fillHit

  for (lane <- 0 until LoadPipelineWidth) {
    val index = monitorSlots(lane)
    val earlierMonitor = (0 until lane).map { i =>
      monitorHits(i) && monitorSlots(i) === index && monitorPending(index) && !retiredSlot(index)
    }.foldLeft(false.B)(_ || _)
    val monitorLoad = monitorHits(lane) && monitorPending(index) && !retiredSlot(index) && !earlierMonitor
    monitorEvents.events(lane + 2).valid := monitorLoad && !io.clear
    monitorEvents.events(lane + 2).bits.unused := false.B
    when(monitorLoad) { monitorPending(index) := false.B }
  }
  private val storeLoadHit = monitorHits.zip(monitorSlots).map { case (hit, index) =>
    hit && index === storeSlot
  }.reduce(_ || _)
  private val monitorStore = storeResidentHit && monitorPending(storeSlot) &&
    !retiredSlot(storeSlot) && !storeLoadHit
  monitorEvents.events(LoadPipelineWidth + 2).valid := monitorStore && !io.clear
  monitorEvents.events(LoadPipelineWidth + 2).bits.unused := false.B
  when(monitorStore) { monitorPending(storeSlot) := false.B }
  when(evictRetire) { monitorPending(evictSlot) := false.B }
  when(fillRetire) { monitorPending(filledSlot) := false.B }
  io.residency := monitorEvents

  for (lane <- 0 until LoadPipelineWidth) {
    val index = hitSlots(lane)
    val owner = resident(index)
    val earlierRead = (0 until lane).map(i => readHits(i) && hitSlots(i) === index).foldLeft(false.B)(_ || _)
    val read = readHits(lane) && !earlierRead
    val timely = !owner.late
    when(read) {
      owner.readSettled := true.B
      owner.settled := true.B
    }
    val feedback = emit(read, owner.id)
    feedback.useful := owner.sent
    feedback.timely := owner.sent && timely
    feedback.legacyUseful := !owner.settled
    feedback.legacyTimely := !owner.settled && timely
    feedback.adjustRecord := !owner.settled
    feedback.priority := Mux(timely, 0.U, 1.U)
    XSPerfAccumulate(s"tp_read_timely_$lane", read && timely)
    XSPerfAccumulate(s"tp_read_delayed_$lane", read && !timely)

    val miss = io.loadMiss(lane).bits
    val missOwner = inFlight(miss)
    val earlierLate = (0 until lane).map(i => lateHits(i) && io.loadMiss(i).bits === miss).foldLeft(false.B)(_ || _)
    val late = lateHits(lane) && !earlierLate
    when(late) {
      missOwner.settled := true.B
      missOwner.late := true.B
    }
    val lateFeedback = emit(late && !missOwner.settled, missOwner.id)
    lateFeedback.legacyUseful := true.B
    lateFeedback.adjustRecord := true.B
    lateFeedback.priority := 1.U
    XSPerfAccumulate(s"tp_demand_merge_$lane", late)
  }

  when(store) {
    storeOwner.settled := true.B
  }
  private val storeFeedback = emit(store, storeOwner.id)
  storeFeedback.legacyUseful := true.B
  storeFeedback.legacyTimely := true.B
  storeFeedback.adjustRecord := true.B

  when(evict) {
    residentValid(evictSlot) := false.B
    monitorPending(evictSlot) := false.B
  }
  private val unused = evict && !evicted.readSettled && !readWithEvict
  private val evictFeedback = emit(unused && !evicted.settled && !(store && storeSlot === evictSlot), evicted.id)
  evictFeedback.adjustRecord := true.B
  evictFeedback.priority := 3.U
  XSPerfAccumulate("tp_unused", unused)

  when(io.refill.valid) {
    inflightValid(io.refill.bits) := false.B
    when(fillMatches) {
      residentValid(filledSlot) := true.B
      pureFill.foreach(_(filledSlot) := io.prefetchOnly.get && !filled.late && !lateWithFill)
      val fillPrefetchOnly = io.prefetchOnly.getOrElse(true.B)
      monitorPending(filledSlot) := fillPrefetchOnly && !filled.late && !lateWithFill
      resident(filledSlot).id := filled.id
      resident(filledSlot).line := filled.line
      resident(filledSlot).sent := filled.sent
      resident(filledSlot).readSettled := filled.readSettled
      resident(filledSlot).late := filled.late || lateWithFill
      resident(filledSlot).settled := filled.settled || lateWithFill
    }
  }

  when(io.clear) {
    inflightValid.foreach(_ := false.B)
    residentValid.foreach(_ := false.B)
    monitorPending.foreach(_ := false.B)
  }

  private val arb = Module(new RRArbiter(new TPFeedback, events.size))
  for (((event, output), index) <- events.toSeq.zip(arb.io.in).zipWithIndex) {
    val l1FeedbackQueue = Module(new Queue(new TPFeedback, 8, hasFlush = true))
    l1FeedbackQueue.io.flush.get := io.clear
    l1FeedbackQueue.io.enq.valid := event.valid
    l1FeedbackQueue.io.enq.bits := event.bits
    output <> l1FeedbackQueue.io.deq
    XSPerfAccumulate(s"tp_feedback_queue_full_$index", event.valid && !l1FeedbackQueue.io.enq.ready)
  }
  io.feedback <> arb.io.out
  io.feedback.valid := arb.io.out.valid && !io.clear
}
