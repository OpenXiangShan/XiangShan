package xiangshan.mem.prefetch.lldp

import xiangshan.mem.prefetch.lldp.LLDPPolicy._
import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.{MemReqSource, XSPerfAccumulate, XSPerfHistogram}
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.cache.mmu.{Pbmt, TlbCmd, TlbRequestIO}
import xiangshan.mem.L1PrefetchReq
import xiangshan.mem.prefetch.{L2PrefetchReq, PrefetchModule}
import xiangshan.mem.prefetch.temporal.L1TPLoad

private[prefetch] class L1LLDPPrefetcher(
  generationBits: Int = ownerGenerationBits,
  epochBits: Int = ownerEpochBits,
  withTier: Boolean = false,
  l2Available: Boolean = true
)(implicit p: Parameters) extends PrefetchModule {
  private val scanDegree = if (l2Available) {
    prefetcherSeq.collectFirst { case params: L1LLDPParams => params.scanDegree }.get
  } else 0

  val io = IO(new Bundle {
    val scanTier = Option.when(withTier)(Input(UInt(2.W)))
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
  private val historyLineBits = 64 - blockOffBits
  private val lldpRowBits = log2Ceil(dependenceRows)
  private def historyLine(vaddr: UInt): UInt = vaddr(63, blockOffBits)
  private val table = Module(new LLDPTable(VAddrBits, blockOffBits,
    cooperationLineBits = if (hasL1Cooperation) PAddrBits - blockOffBits else 0, scanDegree = scanDegree,
    generationBits = generationBits, epochBits = epochBits, withTier = withTier))
  table.io.scanTier.foreach(_ := io.scanTier.get)
  table.io.flush := !active
  private val ruleWrap = table.io.ruleWrap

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
  table.io.lookup.valid := active && !ruleWrap && (demandLookup || prefetchLookup || chainHit)
  table.io.lookup.bits.pc := Mux(demandLookup, lookup.info.pc, trigger.pc)
  table.io.lookup.bits.dataType := Mux(demandLookup, lookup.info.dataType, trigger.dataType)
  table.io.lookup.bits.offset := Mux(demandLookup, lookup.load.paddr(blockOffBits - 1, 0), trigger.offset)
  table.io.lookup.bits.source := Mux(demandLookup, LLDPValueSource.Demand,
    Mux(chainHit || prefetch.fromLLDP, LLDPValueSource.Chain, LLDPValueSource.Spatial))
  table.io.lookup.bits.depth := !demandLookup && trigger.depth

  private val lookupMSHR = Mux(demandLookup, lookup.load.mshr.get, prefetch.mshr)
  private val lookupBlock = get_block_addr(Mux(demandLookup, lookup.load.paddr, Mux(chainHit, refill.paddr, prefetch.paddr)))
  private val missForHint = !chainHit && Mux(demandLookup, lookup.load.missAccepted.get, prefetch.allocated)

  // Keep the original non-flow Queue timing for primaries. With Scan enabled,
  // the same timing is reproduced by a FIFO whose stored lines form the CAM
  // used to cancel queued Scan requests.
  private val primaryQueueDepth = candidateQueueDepth
  private val primaryCandidate = Wire(Decoupled(chiselTypeOf(table.io.candidate.bits)))
  private val primaryQueueOccupancy = Wire(UInt(log2Ceil(primaryQueueDepth + 1).W))
  private val primaryQueueLineHit: UInt => Bool = if (scanDegree > 0) {
    val ptrBits = log2Ceil(primaryQueueDepth)
    val entries = Reg(Vec(primaryQueueDepth, chiselTypeOf(table.io.candidate.bits)))
    val head = RegInit(0.U(ptrBits.W))
    val tail = RegInit(0.U(ptrBits.W))
    val count = RegInit(0.U(log2Ceil(primaryQueueDepth + 1).W))
    primaryCandidate.valid := !ruleWrap && count =/= 0.U
    primaryCandidate.bits := entries(head)
    // Match chisel3.util.Queue(flow = false): ready depends only on occupancy.
    table.io.candidate.ready := count < primaryQueueDepth.U
    val enqFire = table.io.candidate.valid && table.io.candidate.ready
    val deqFire = primaryCandidate.valid && primaryCandidate.ready
    when(!active || ruleWrap) {
      head := 0.U
      tail := 0.U
      count := 0.U
    }.otherwise {
      when(enqFire) {
        entries(tail) := table.io.candidate.bits
        tail := tail + 1.U
      }
      when(deqFire) {
        head := head + 1.U
      }
      count := count + enqFire.asUInt - deqFire.asUInt
    }
    assert(count <= primaryQueueDepth.U)
    primaryQueueOccupancy := count
    (line: UInt) => {
      val hits = entries.zipWithIndex.map { case (entry, index) =>
        val distance = (index.U - head)(ptrBits - 1, 0)
        distance < count && historyLine(entry.vaddr) === line
      }
      VecInit(hits).asUInt.orR
    }
  } else {
    val virtualCandidateQueue = Module(new Queue(
      chiselTypeOf(table.io.candidate.bits), primaryQueueDepth, hasFlush = true))
    virtualCandidateQueue.io.flush.get := !active || ruleWrap
    virtualCandidateQueue.io.enq.valid := table.io.candidate.valid
    virtualCandidateQueue.io.enq.bits := table.io.candidate.bits
    table.io.candidate.ready := virtualCandidateQueue.io.enq.ready
    primaryCandidate.valid := virtualCandidateQueue.io.deq.valid && !ruleWrap
    primaryCandidate.bits := virtualCandidateQueue.io.deq.bits
    virtualCandidateQueue.io.deq.ready := primaryCandidate.ready
    primaryQueueOccupancy := virtualCandidateQueue.io.count
    (_: UInt) => false.B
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
  private val hintEligible = RegNext(table.io.hint.valid && missForHint && !ruleWrap, false.B) &&
    active && !ruleWrap && !valid(nextMshr)
  private val wroteHint = hintEligible && !(fillValid && nextMshr === refill.mshr)
  private val bypassHint = hintEligible && nextMshr === refill.mshr && nextBlock === (refill.paddr >> blockOffBits)
  private val refillMatches = !ruleWrap &&
    (bypassHint || (valid(refill.mshr) && blocks(refill.mshr) === (refill.paddr >> blockOffBits)))
  private val hint = Mux(bypassHint, nextHint, hints(refill.mshr))
  private val refillReturnQueue = Module(new Queue(chiselTypeOf(table.io.returned.bits), eventQueueDepth, hasFlush = true))
  refillReturnQueue.io.flush.get := !active || ruleWrap
  refillReturnQueue.io.enq.valid := active && !ruleWrap && fillValid && refill.readable && refillMatches
  refillReturnQueue.io.enq.bits.hint := hint
  private val windowBits = refillReturnQueue.io.enq.bits.bytes.getWidth
  refillReturnQueue.io.enq.bits.bytes := (refill.data >> Cat(hint.offset, 0.U(3.W)))(windowBits - 1, 0)
  refillReturnQueue.io.enq.bits.refill.foreach(_ := true.B)
  refillReturnQueue.io.enq.bits.origin.foreach(_ := refill.paddr >> blockOffBits)
  refillReturnQueue.io.enq.bits.fieldLane.foreach(lane => lane := 0.U.asTypeOf(lane))
  private val hitLookup = table.io.hint.valid && chainHit
  private val chainHitReturnQueue = Module(new Queue(chiselTypeOf(table.io.returned.bits), eventQueueDepth, hasFlush = true))
  chainHitReturnQueue.io.flush.get := !active || ruleWrap
  private val s1_hitValid = RegInit(false.B)
  s1_hitValid := hitLookup && active && !ruleWrap
  private val s1_hitHint = RegEnable(table.io.hint.bits, hitLookup)
  private val s1_hitBytes = RegEnable((refill.data >> Cat(trigger.offset, 0.U(3.W)))(63, 0), hitLookup)
  chainHitReturnQueue.io.enq.valid := active && !ruleWrap && s1_hitValid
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
    joint.wrap := rules.wrap
    joint.bind := rules.bind
    rules.grant := joint.grant

    // The pending queue keeps the bytes from the demand itself. Mark this
    // replay as terminal so a hit or refill cannot start another LLDP chain.
    val field = joint.fieldReplay
    val port = returnArb.io.in(2)
    val code = field.bits.field
    val fits = (code(5, 0) +& (1.U(8.W) << code(7, 6))) <= 64.U
    val discard = !active || !fits || ruleWrap
    field.ready := discard || port.ready
    port.valid := field.valid && !discard
    port.bits.hint.row := field.bits.row
    port.bits.hint.generation := 0.U
    port.bits.hint.epoch := 0.U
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
  when(!active || ruleWrap) {
    valid.foreach(_ := false.B)
    nextHint := 0.U.asTypeOf(nextHint)
    nextMshr := 0.U
    nextBlock := 0.U
    s1_hitValid := false.B
  }

  private val pending = Reg(chiselTypeOf(primaryCandidate.bits))
  private val pausedScan = Reg(chiselTypeOf(primaryCandidate.bits))
  private val pausedScanValid = RegInit(false.B)
  private val pausedScanRetries = Reg(UInt(translationRetryBits.W))
  private val paddr = Reg(UInt(PAddrBits.W))
  private val retries = RegInit(0.U(translationRetryBits.W))
  private val pendingCancelled = RegInit(false.B)
  private val idle :: translate :: waitTLB :: waitPmp :: retry :: send :: Nil = Enum(6)
  private val state = RegInit(idle)

  private val pendingLine = historyLine(pending.vaddr)
  private val pausedScanLine = historyLine(pausedScan.vaddr)
  private val primaryLine = historyLine(primaryCandidate.bits.vaddr)
  private val pendingIsScan = pending.source === LLDPValueSource.Scan
  private val activePendingIsScan = state =/= idle && pendingIsScan
  private val primaryInFsm = state =/= idle && !pendingIsScan
  private val inMemory = PmemRanges.map(_.cover(paddr)).reduce(_ || _)
  private val denied = io.pmp.ld || io.pmp.mmio || !inMemory

  private val pendingOwnerChecked =
    if (scanDegree > 0) state =/= idle else state =/= idle && pending.baseOwner.valid
  private val pausedScanOwnerChecked =
    if (scanDegree > 0) pausedScanValid else pausedScanValid && pausedScan.baseOwner.valid
  table.io.pendingBase.valid := active && Mux(state =/= idle,
    pendingOwnerChecked,
    pausedScanOwnerChecked)
  table.io.pendingBase.bits := Mux(state =/= idle,
    pending.baseOwner.bits, pausedScan.baseOwner.bits)
  private val staleBase = state =/= idle && table.io.staleBase
  private val pausedScanStale = state === idle && pausedScanValid && table.io.staleBase

  private def newPrimaryConflict(line: UInt): Bool =
    table.io.candidate.fire && historyLine(table.io.candidate.bits.vaddr) === line
  private def primaryQueueConflict(line: UInt): Bool =
    primaryQueueLineHit(line) || newPrimaryConflict(line) ||
      (primaryInFsm && pendingLine === line)
  table.io.scanEnqueueCheck.foreach { check =>
    check.primaryConflict := primaryQueueConflict(check.line)
  }

  private val scanCandidateRawValid = table.io.scanCandidate.map(_.valid).getOrElse(false.B)
  private val scanCandidate = table.io.scanCandidate
    .map(_.bits).getOrElse(0.U.asTypeOf(primaryCandidate.bits))
  private val scanCandidateValid = active && !ruleWrap && scanCandidateRawValid
  private val scanCandidateLine = historyLine(scanCandidate.vaddr)
  private val scanCandidateOwnerValid = scanCandidateValid && scanCandidate.baseOwner.valid
  private val scanRuleStale = WireDefault(false.B)
  table.io.scanCheck.foreach { check =>
    check.owner.valid := scanCandidateOwnerValid
    check.owner.bits := scanCandidate.baseOwner.bits
    scanRuleStale := scanCandidateOwnerValid && check.stale
  }

  // One centralized FIFO of successful primary lines. A single shared
  // comparison bank filters the primary head first, otherwise the Scan head.
  // Duplicates do not refresh the FIFO; Scans neither query it as an insertion
  // nor update it.
  private val historyTailBits = log2Ceil(recentPrimaryEntries)
  private val historyState = if (scanDegree > 0) {
    val lines = Reg(Vec(recentPrimaryEntries, UInt(historyLineBits.W)))
    val valid = RegInit(0.U(recentPrimaryEntries.W))
    val tail = RegInit(0.U(historyTailBits.W))
    Some((lines, valid, tail))
  } else {
    None
  }
  private val historyLookupHit = WireDefault(false.B)
  private val primaryHistoryHit = WireDefault(false.B)
  private val scanHistoryHit = WireDefault(false.B)
  historyState.foreach { case (lines, valid, _) =>
    val lookupLine = Mux(primaryCandidate.valid, primaryLine, scanCandidateLine)
    historyLookupHit := VecInit(lines.zipWithIndex.map { case (line, i) =>
      valid(i) && line === lookupLine
    }).asUInt.orR
    primaryHistoryHit := primaryCandidate.valid && historyLookupHit
    scanHistoryHit := !primaryCandidate.valid && scanCandidateValid && historyLookupHit
  }

  private val primaryWillTranslate = active && !ruleWrap && primaryCandidate.valid && !primaryHistoryHit
  private val pendingScanConflict = activePendingIsScan && newPrimaryConflict(pendingLine)
  private val pausedScanPrimaryConflict = pausedScanValid && newPrimaryConflict(pausedScanLine)
  private val pausedScanInvalid = pausedScanStale || pausedScanPrimaryConflict
  private val cancel = state =/= idle &&
    (pendingCancelled || !active || ruleWrap || staleBase || (pendingIsScan && pendingScanConflict))
  private val scanPreempt = if (scanDegree > 0) {
    active && state =/= idle && pendingIsScan &&
      (state === translate || state === retry) &&
      !cancel && primaryWillTranslate
  } else {
    false.B
  }
  private val primaryPmpSuccess = state === waitPmp && !pendingIsScan && !cancel && !denied
  historyState.foreach { case (lines, valid, tail) =>
    when(!active) {
      valid := 0.U
      tail := 0.U
    }.elsewhen(primaryPmpSuccess) {
      lines(tail) := pendingLine
      valid := valid | UIntToOH(tail, recentPrimaryEntries)
      tail := tail + 1.U
    }
  }

  private val scanConflictWithPrimary = scanCandidateValid && newPrimaryConflict(scanCandidateLine)
  private val scanFiltered = scanCandidateValid &&
    (scanRuleStale || scanHistoryHit || scanConflictWithPrimary)

  // Completed Scan translations wait here, independent of the translation FSM.
  // The buffered entry carries its LLDT owner so a same-cycle replacement or
  // flush suppresses an old-rule L2 handshake.
  private val scanSendValid = RegInit(false.B)
  private val scanSendAddr = Reg(UInt(PAddrBits.W))
  private val scanSendLine = Reg(UInt(historyLineBits.W))
  private val scanSendBaseOwner = Reg(Valid(new LLDPBaseOwner(lldpRowBits, generationBits, epochBits)))
  private val scanSendOwnerValid = active && !ruleWrap && scanSendValid && scanSendBaseOwner.valid
  private val scanSendStale = WireDefault(false.B)
  table.io.scanSendCheck.foreach { check =>
    check.owner.valid := scanSendOwnerValid
    check.owner.bits := scanSendBaseOwner.bits
    scanSendStale := scanSendOwnerValid && check.stale
  }
  private val scanSendPrimaryConflict = scanSendValid && newPrimaryConflict(scanSendLine)
  private val scanSendConflict = scanSendValid && (!active || ruleWrap || scanSendStale || scanSendPrimaryConflict)
  private val l2ScanFire = scanSendValid && active && !ruleWrap && !scanSendStale &&
    !scanSendPrimaryConflict && io.l2Request.ready
  private val scanSendSpace = !scanSendValid || scanSendConflict || l2ScanFire
  private val scanBufferEnq = state === waitPmp && pendingIsScan && !cancel && !denied && scanSendSpace

  when(!active || ruleWrap) {
    scanSendValid := false.B
  }.elsewhen(scanBufferEnq) {
    scanSendValid := true.B
    scanSendAddr := get_block_addr(paddr)
    scanSendLine := pendingLine
    scanSendBaseOwner := pending.baseOwner
  }.elsewhen(l2ScanFire || scanSendConflict) {
    scanSendValid := false.B
  }

  io.l2Request.valid := scanSendValid && !scanSendConflict
  io.l2Request.bits.addr := scanSendAddr
  io.l2Request.bits.source := MemReqSource.Prefetch2L2LLDPScan.id.U

  private val response = io.tlb.resp.bits
  private val excp = response.excp.head
  private val badPage = excp.pf.ld || excp.af.ld || excp.gpf.ld || Pbmt.isUncache(response.pbmt.head)
  private val tlbTerminalDrop = state === waitTLB && io.tlb.resp.fire &&
    Mux(response.miss, retries.andR, badPage)

  private val fsmDropValid = WireDefault(false.B)
  private val fsmDropBits = WireDefault(0.U(12.W))
  io.cooperation.foreach { _ =>
    val tag = pending.coopOwner.get
    fsmDropValid := tag.valid && active && !pendingCancelled &&
      (staleBase || tlbTerminalDrop || (state === waitPmp && denied))
    fsmDropBits := tag.bits
    io.request.bits.coopOwner.get := tag
  }
  private val primaryHasCoop = primaryCandidate.bits.coopOwner.map(_.valid).getOrElse(false.B)
  private val historyDropBlocked = fsmDropValid && primaryHasCoop
  private val dropPrimaryHistory = active && !ruleWrap && primaryCandidate.valid && primaryHistoryHit && !historyDropBlocked
  io.cooperation.foreach { joint =>
    val queuedTag = primaryCandidate.bits.coopOwner.get
    val historyDrop = dropPrimaryHistory && queuedTag.valid
    joint.drop.valid := active && (fsmDropValid || historyDrop)
    joint.drop.bits := Mux(fsmDropValid, fsmDropBits, queuedTag.bits)
  }

  private val canAcceptPrimary = active && !ruleWrap && state === idle && primaryCandidate.valid && !primaryHistoryHit
  private val canResumePausedScan = active && !ruleWrap && state === idle && pausedScanValid &&
    !pausedScanInvalid && !primaryCandidate.valid && scanSendSpace
  private val canAcceptScan = active && !ruleWrap && state === idle && scanCandidateValid && !scanFiltered &&
    !pausedScanValid && !primaryCandidate.valid && scanSendSpace
  primaryCandidate.ready := dropPrimaryHistory || canAcceptPrimary
  private val scanCandidatePop = scanFiltered || canAcceptScan
  table.io.scanCandidate.foreach(_.ready := scanCandidatePop)

  // Each terminal event has one stage and one priority. A stale rule wins over
  // a same-line primary conflict, and an already-attributed pending Scan is
  // not counted again by a later TLB response or PMP cycle.
  private val scanCandidateHistoryEvent =
    !scanRuleStale && !scanConflictWithPrimary && scanHistoryHit && scanCandidatePop
  private val pausedScanStaleEvent =
    active && pausedScanValid && pausedScanStale
  private val pausedScanConflictEvent =
    active && pausedScanValid && !pausedScanStale && pausedScanPrimaryConflict
  private val pendingScanStaleEvent =
    active && activePendingIsScan && !pendingCancelled && staleBase
  private val pendingScanConflictEvent =
    active && activePendingIsScan && !pendingCancelled && !staleBase && pendingScanConflict
  private val scanSendStaleEvent =
    active && scanSendValid && scanSendStale
  private val scanSendConflictEvent =
    active && scanSendValid && !scanSendStale && scanSendPrimaryConflict
  private val scanTlbDropEvent =
    active && activePendingIsScan && io.tlb.resp.fire && !cancel && tlbTerminalDrop
  private val scanPmpDropEvent =
    active && state === waitPmp && pendingIsScan && !cancel && denied
  private val scanFlushPendingEvent =
    state =/= idle && pendingIsScan && !active && !pendingCancelled
  private val scanFlushPausedEvent = pausedScanValid && !active
  private val scanFlushSendEvent = scanSendValid && !active

  when(!active || ruleWrap) {
    pausedScanValid := false.B
  }.otherwise {
    when(pausedScanInvalid) {
      pausedScanValid := false.B
    }
    when(scanPreempt) {
      assert(!pausedScanValid)
      pausedScanValid := true.B
      pausedScan := pending
      pausedScanRetries := retries
    }
  }

  when(state =/= idle && (!active || ruleWrap || staleBase || pendingScanConflict)) {
    pendingCancelled := true.B
  }

  io.tlb.req.valid := state === translate && !cancel && !scanPreempt
  io.tlb.req.bits := 0.U.asTypeOf(io.tlb.req.bits)
  io.tlb.req.bits.fullva := pending.vaddr
  io.tlb.req.bits.vaddr := pending.vaddr(VAddrBits - 1, 0)
  io.tlb.req.bits.checkfullva := true.B
  io.tlb.req.bits.cmd := TlbCmd.read
  io.tlb.req.bits.size := pending.dataType.size
  io.tlb.req.bits.isPrefetch := true.B
  io.tlb.req_kill := false.B
  io.tlb.resp.ready := true.B

  switch(state) {
    is(idle) {
      when(canAcceptPrimary) {
        pending := primaryCandidate.bits
        retries := 0.U
        pendingCancelled := false.B
        state := translate
      }.elsewhen(canResumePausedScan) {
        pending := pausedScan
        retries := pausedScanRetries
        pendingCancelled := false.B
        pausedScanValid := false.B
        state := translate
      }.elsewhen(canAcceptScan) {
        pending := scanCandidate
        retries := 0.U
        pendingCancelled := false.B
        state := translate
      }
    }
    is(translate) {
      when(cancel) {
        state := idle
      }.elsewhen(scanPreempt) {
        state := idle
      }.elsewhen(io.tlb.req.fire) {
        state := waitTLB
      }
    }
    is(waitTLB) {
      when(io.tlb.resp.fire) {
        when(cancel) {
          state := idle
        }.elsewhen(response.miss) {
          when(retries.andR) {
            state := idle
          }.otherwise {
            retries := retries + 1.U
            state := retry
          }
        }.elsewhen(badPage) {
          state := idle
        }.otherwise {
          paddr := response.paddr.head
          state := waitPmp
        }
      }
    }
    is(retry) {
      when(cancel || scanPreempt) {
        state := idle
      }.otherwise {
        state := translate
      }
    }
    is(waitPmp) {
      when(cancel || denied) {
        state := idle
      }.elsewhen(pendingIsScan) {
        assert(scanSendSpace, "Scan translation completed without a reserved send slot")
        when(scanSendSpace) {
          state := idle
        }
      }.otherwise {
        state := send
      }
    }
    is(send) {
      when(cancel || io.request.fire) {
        state := idle
      }
    }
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

  XSPerfAccumulate("lldp_dependence", table.io.train.fire)
  XSPerfAccumulate("lldp_shadd_sample", table.io.train.fire && train.bits.descriptor.needsBase && train.bits.base.valid)
  XSPerfAccumulate("lldp_shadd_unpaired", table.io.train.fire && train.bits.descriptor.needsBase && !train.bits.base.valid)
  XSPerfAccumulate("lldp_shadd_stale",
    state =/= idle && !pendingIsScan && active && !pendingCancelled && staleBase)
  XSPerfAccumulate("lldp_shadd_fire", io.request.fire && pending.baseOwner.valid)
  XSPerfAccumulate("lldp_hint", table.io.hint.valid)
  XSPerfAccumulate("lldp_refill_return", refillReturnQueue.io.enq.fire)
  XSPerfAccumulate("lldp_chain_hit_return", chainHitReturnQueue.io.enq.fire)
  XSPerfAccumulate("lldp_chain_hit_drop", chainHitReturnQueue.io.enq.valid && !chainHitReturnQueue.io.enq.ready)
  XSPerfAccumulate("lldp_refill_drop", refillReturnQueue.io.enq.valid && !refillReturnQueue.io.enq.ready)
  XSPerfAccumulate("lldp_tlb_retry", state === waitTLB && io.tlb.resp.fire && io.tlb.resp.bits.miss)
  XSPerfAccumulate("lldp_l1_fire", io.request.fire)
  XSPerfAccumulate("lldp_primary_history_filtered", dropPrimaryHistory)
  XSPerfHistogram("lldp_primary_queue_occupancy", primaryQueueOccupancy, active,
    0, primaryQueueDepth + 1, 1)
  table.io.scan.foreach { stats =>
    XSPerfAccumulate("lldp_scan_candidate_history", scanCandidateHistoryEvent)
    XSPerfAccumulate("lldp_scan_candidate_stale", stats.stale)
    XSPerfAccumulate("lldp_scan_candidate_primary_cancel", stats.primaryCancel)
    XSPerfAccumulate("lldp_scan_paused_stale", pausedScanStaleEvent)
    XSPerfAccumulate("lldp_scan_paused_primary_cancel", pausedScanConflictEvent)
    XSPerfAccumulate("lldp_scan_pending_stale", pendingScanStaleEvent)
    XSPerfAccumulate("lldp_scan_pending_primary_cancel", pendingScanConflictEvent)
    XSPerfAccumulate("lldp_scan_send_stale", scanSendStaleEvent)
    XSPerfAccumulate("lldp_scan_send_primary_cancel", scanSendConflictEvent)
    XSPerfAccumulate("lldp_scan_flush_pending", scanFlushPendingEvent)
    XSPerfAccumulate("lldp_scan_flush_paused", scanFlushPausedEvent)
    XSPerfAccumulate("lldp_scan_flush_send", scanFlushSendEvent)
    XSPerfAccumulate("lldp_scan_batches", stats.start)
    XSPerfAccumulate("lldp_scan_full", stats.full)
    XSPerfAccumulate("lldp_scan_fields", stats.field)
    XSPerfAccumulate("lldp_scan_duplicates", stats.duplicate)
    XSPerfAccumulate("lldp_scan_blocked", stats.blocked)
    XSPerfAccumulate("lldp_scan_stale_jobs", stats.staleJob)
    XSPerfAccumulate("lldp_scan_stale_exit", stats.staleExit)
    XSPerfAccumulate("lldp_scan_batch_exit", stats.batchExit)
    XSPerfAccumulate("lldp_scan_fields_accepted", stats.acceptedFields)
    XSPerfAccumulate("lldp_scan_blocked_primary", stats.blockedPrimary)
    XSPerfAccumulate("lldp_scan_flush_batches", stats.flushBatches)
    XSPerfAccumulate("lldp_scan_flush_fields", stats.flushFields)
    XSPerfAccumulate("lldp_scan_flush_unexpanded", stats.flushUnexpanded)
    XSPerfAccumulate("lldp_scan_flush_reserved", stats.flushReserved)
    XSPerfAccumulate("lldp_scan_flush_queued", stats.flushQueued)
    XSPerfAccumulate("lldp_scan_tlb_drop", scanTlbDropEvent)
    XSPerfAccumulate("lldp_scan_pmp_drop", scanPmpDropEvent)
    XSPerfAccumulate("lldp_scan_l2_fire", io.l2Request.fire)
    XSPerfHistogram("lldp_scan_batch_occupancy", stats.batchesOccupied, active,
      0, scanQueueDepth + 1, 1)
    XSPerfHistogram("lldp_scan_reserved_fields", stats.fieldsReserved, active,
      0, candidateQueueDepth + 1, 1)
    XSPerfHistogram("lldp_scan_stale_reserved_fields", stats.staleReserved, active,
      0, candidateQueueDepth + 1, 1)
    XSPerfHistogram("lldp_scan_unexpanded_fields", stats.fieldsUnexpanded, active,
      0, scanQueueDepth * scanDegree + 1, 1)
    XSPerfHistogram("lldp_scan_output_occupancy", stats.scansQueued, active,
      0, candidateQueueDepth + 1, 1)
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
