package xiangshan.mem.prefetch.lldp

import xiangshan.mem.prefetch.lldp.LLDPPolicy._
import chisel3._
import chisel3.util._
import utility.ReplacementPolicy

private[xiangshan] class LLDPDataType extends Bundle {
  val size = UInt(2.W)
  val sext = Bool()
  val floating = Bool()
}

private[xiangshan] class LLDPDependence(inputPCBits: Int) extends Bundle {
  val producer = UInt(inputPCBits.W)
  val consumer = UInt(inputPCBits.W)
  val descriptor = new LLDPReplayDescriptor
  val consumerType = new LLDPDataType
  val base = Valid(UInt(64.W))
}

private[prefetch] class LLDPDependencePCs(inputPCBits: Int) extends Bundle {
  val producerPC = UInt(inputPCBits.W)
  val consumerPC = UInt(inputPCBits.W)
}

private[xiangshan] object LLDPValueSource extends ChiselEnum {
  val Demand, Spatial, Chain, Scan = Value
}

private[prefetch] class LLDPValueHint(
  rowBits: Int, generationBits: Int, offsetBits: Int,
  epochBits: Int = ownerEpochBits
) extends Bundle {
  val row = UInt(rowBits.W)
  val generation = UInt(generationBits.W)
  val epoch = UInt(epochBits.W)
  val dataType = new LLDPDataType
  val offset = UInt(offsetBits.W)
  val source = LLDPValueSource()
}

/** Scaled candidates may outlive a change of base while stalled in translation. */
private[prefetch] class LLDPBaseOwner(
  rowBits: Int, generationBits: Int = ownerGenerationBits,
  epochBits: Int = ownerEpochBits
) extends Bundle {
  val row = UInt(rowBits.W)
  val generation = UInt(generationBits.W)
  val epoch = UInt(epochBits.W)
}

private[prefetch] class LLDPCandidate(
  inputPCBits: Int, rowBits: Int, cooperate: Boolean,
  generationBits: Int = ownerGenerationBits, epochBits: Int = ownerEpochBits
) extends Bundle {
  val vaddr = UInt(64.W)
  val consumer = UInt(inputPCBits.W)
  val dataType = new LLDPDataType
  val source = LLDPValueSource()
  val baseOwner = Valid(new LLDPBaseOwner(rowBits, generationBits, epochBits))
  val coopOwner = Option.when(cooperate)(Valid(UInt(12.W)))
}

private[prefetch] class LLDPTable(
  inputPCBits: Int, offsetBits: Int = 6, rows: Int = dependenceRows, cooperationLineBits: Int = 0,
  scanDegree: Int = 0, generationBits: Int = ownerGenerationBits,
  epochBits: Int = ownerEpochBits, withTier: Boolean = false
)
    extends Module {
  require(rows >= 2 && isPow2(rows))
  require(generationBits > 0 && epochBits > 0)
  private val cooperate = cooperationLineBits > 0
  require(!cooperate || (rows == dependenceRows && offsetBits == 6))
  private val rowBits = log2Ceil(rows)
  private val scanEnabled = scanDegree > 0
  private val windowBits = math.min(64 * (scanDegree + 1), 8 << offsetBits)
  private val scanOutputDepth = candidateQueueDepth
  private val scanBatchIdBits = log2Ceil(scanBatchSlots)
  private val scanFieldCountBits = math.max(1, log2Ceil(scanDegree + 1))
  private val scanUnexpandedBits = math.max(1, log2Ceil(scanQueueDepth * scanDegree + 1))
  private val scanRemainingBits =
    math.max(1, log2Ceil(scanQueueDepth * scanDegree + scanOutputDepth + 1))

  val io = IO(new Bundle {
    val flush = Input(Bool())
    val ruleWrap = Output(Bool())
    val train = Flipped(Decoupled(new Bundle {
      val dependence = new LLDPDependence(inputPCBits)
    }))
    val dependenceToTP = Decoupled(new LLDPDependencePCs(inputPCBits))
    val lookup = Flipped(Valid(new Bundle {
      val pc = UInt(inputPCBits.W)
      val dataType = new LLDPDataType
      val offset = UInt(offsetBits.W)
      val source = LLDPValueSource()
      val depth = Bool()
    }))
    val hint = Valid(new LLDPValueHint(rowBits, generationBits, offsetBits, epochBits))
    val returned = Flipped(Decoupled(new Bundle {
      val hint = new LLDPValueHint(rowBits, generationBits, offsetBits, epochBits)
      val bytes = UInt(windowBits.W)
      val refill = Option.when(scanEnabled)(Bool())
      val origin = Option.when(cooperate)(UInt(cooperationLineBits.W))
      val fieldLane = Option.when(cooperate)(Valid(Bool()))
    }))
    val cooperation = Option.when(cooperate)(new LLDPTableCooperation(inputPCBits, cooperationLineBits))
    val pendingBase = Flipped(Valid(new LLDPBaseOwner(rowBits, generationBits, epochBits)))
    val staleBase = Output(Bool())
    val scanTier = Option.when(scanEnabled && withTier)(Input(UInt(2.W)))
    val scan = Option.when(scanEnabled)(Output(new Bundle {
      val start = Bool()
      val full = Bool()
      val field = Bool()
      val duplicate = Bool()
      val stale = Bool()
      val blocked = Bool()
      val staleJob = UInt(scanFieldCountBits.W)
      val staleExit = Bool()
      val batchExit = Bool()
      val acceptedFields = UInt(scanFieldCountBits.W)
      val blockedPrimary = Bool()
      val primaryCancel = UInt(log2Ceil(scanOutputDepth + 1).W)
      val batchesOccupied = UInt(log2Ceil(scanQueueDepth + 1).W)
      val fieldsReserved = UInt(log2Ceil(scanOutputDepth + 1).W)
      val staleReserved = UInt(log2Ceil(scanOutputDepth + 1).W)
      val fieldsUnexpanded = UInt(scanUnexpandedBits.W)
      val scansQueued = UInt(log2Ceil(scanOutputDepth + 1).W)
      val flushBatches = UInt(log2Ceil(scanQueueDepth + 1).W)
      val flushFields = UInt(scanRemainingBits.W)
      val flushUnexpanded = UInt(scanUnexpandedBits.W)
      val flushReserved = UInt(log2Ceil(scanOutputDepth + 1).W)
      val flushQueued = UInt(log2Ceil(scanOutputDepth + 1).W)
    }))
    val candidate = Decoupled(new LLDPCandidate(
      inputPCBits, rowBits, cooperate, generationBits, epochBits))
    val scanCandidate = Option.when(scanEnabled)(
      Decoupled(new LLDPCandidate(
        inputPCBits, rowBits, cooperate, generationBits, epochBits)))
    val scanCheck = Option.when(scanEnabled)(new Bundle {
      val owner = Flipped(Valid(new LLDPBaseOwner(rowBits, generationBits, epochBits)))
      val stale = Output(Bool())
    })
    val scanSendCheck = Option.when(scanEnabled)(new Bundle {
      val owner = Flipped(Valid(new LLDPBaseOwner(rowBits, generationBits, epochBits)))
      val stale = Output(Bool())
    })
    val scanEnqueueCheck = Option.when(scanEnabled)(new Bundle {
      val line = Output(UInt((64 - offsetBits).W))
      val primaryConflict = Input(Bool())
    })
  })

  private class Entry extends Bundle {
    val dependence = new LLDPDependence(inputPCBits)
  }

  require(initialProducerConfidence >= producerThreshold,
    "Every valid LLDT producer must satisfy the fixed producer threshold")

  private class Confidence extends Bundle {
    val consumerConf = UInt(confidenceBits.W)
    val offsetConf = UInt(confidenceBits.W)
    val baseConf = UInt(log2Ceil(baseThreshold + 1).W)
  }

  private val rowsValid = RegInit(0.U(rows.W))
  private val entries = Reg(Vec(rows, new Entry))
  private val confidence = Reg(Vec(rows, new Confidence))
  // Keep rule generations in explicitly reset registers.  A full-width wrap
  // flushes every in-flight rule reference in one cycle; the row itself stays
  // usable and subsequent requests train and prefetch normally.
  private val rowGeneration = RegInit(VecInit.fill(rows)(0.U(generationBits.W)))
  private val rowEpoch = RegInit(VecInit.fill(rows)(0.U(epochBits.W)))
  private val replace = ReplacementPolicy.fromString("plru", rows)
  private val dependenceTrainQueue = Module(new Queue(chiselTypeOf(io.train.bits), dependenceQueueDepth, hasFlush = true))
  dependenceTrainQueue.io.flush.get := io.flush
  dependenceTrainQueue.io.enq <> io.train

  // One role handshake covers both PCs and commits the corresponding rule.
  // The training queue absorbs bursts at the only producer of notifications.
  private val dependenceTrain = dependenceTrainQueue.io.deq
  io.dependenceToTP.valid := dependenceTrain.valid && !io.flush
  io.dependenceToTP.bits.producerPC := dependenceTrain.bits.dependence.producer
  io.dependenceToTP.bits.consumerPC := dependenceTrain.bits.dependence.consumer
  dependenceTrain.ready := io.dependenceToTP.ready && !io.flush

  private def matches(pc: UInt): UInt = VecInit(entries.zipWithIndex.map { case (entry, index) =>
    rowsValid(index) && entry.dependence.producer === pc
  }).asUInt

  private def increase(value: UInt): UInt = value + !value.andR

  private val sample = dependenceTrain.bits
  private val trainHits = matches(sample.dependence.producer)
  private val trainHit = trainHits.orR
  private val trainRow = Mux(trainHit, OHToUInt(trainHits),
    Mux(rowsValid.andR, replace.way, PriorityEncoder(~rowsValid)))
  private val trainOld = entries(trainRow)
  private val trainConfidence = confidence(trainRow)
  private val sameConsumer = trainHit && trainOld.dependence.consumer === sample.dependence.consumer
  private val sameOffset = trainOld.dependence.descriptor.displacement === sample.dependence.descriptor.displacement
  private val dep = sample.dependence
  private val previousDep = trainOld.dependence
  private val sameRule = sameConsumer && previousDep.descriptor.asUInt === dep.descriptor.asUInt &&
    previousDep.consumerType.asUInt === dep.consumerType.asUInt
  private val scaled = dep.descriptor.needsBase
  private val changedBase = scaled && dep.base.valid && previousDep.base.valid && previousDep.base.bits =/= dep.base.bits
  private val changed = !sameRule || changedBase
  // Scan candidates retain their row/generation across translation and L2
  // buffering. With Scan enabled, any actual rule edit must therefore start a
  // new generation, including non-scaled descriptors and consumer-type edits.
  // Keep the original degree-zero generation policy unchanged.
  private val newGeneration =
    if (scanEnabled) !sameConsumer || changed
    else !sameConsumer || (changed && (scaled || previousDep.descriptor.needsBase))
  private def replacing(row: UInt): Bool = dependenceTrain.fire && newGeneration && trainRow === row
  private val rowNextGeneration = rowGeneration(trainRow) + 1.U
  private val rowNextEpoch = Mux(rowGeneration(trainRow).andR,
    rowEpoch(trainRow) + 1.U, rowEpoch(trainRow))
  private val rowFullWrap = rowGeneration(trainRow).andR && rowEpoch(trainRow).andR
  private val rowAdvance = dependenceTrain.fire && newGeneration
  private val ruleWrap = rowAdvance && rowFullWrap
  io.ruleWrap := ruleWrap

  private def qualified(row: UInt, entry: Entry, conf: Confidence): Bool =
    conf.consumerConf >= consumerThreshold.U && conf.offsetConf >= consumerThreshold.U &&
      entry.dependence.descriptor.length.orR &&
      (!entry.dependence.descriptor.needsBase || (entry.dependence.base.valid && conf.baseConf >= baseThreshold.U))

  private def ownerStale(owner: LLDPBaseOwner): Bool =
    ruleWrap || replacing(owner.row) || !rowsValid(owner.row) ||
      rowGeneration(owner.row) =/= owner.generation ||
      rowEpoch(owner.row) =/= owner.epoch

  private val pending = io.pendingBase.bits
  io.staleBase := io.pendingBase.valid && ownerStale(pending)
  io.scanCheck.foreach { check =>
    val owner = check.owner.bits
    check.stale := check.owner.valid && ownerStale(owner)
  }
  io.scanSendCheck.foreach { check =>
    val owner = check.owner.bits
    check.stale := check.owner.valid && ownerStale(owner)
  }

  io.cooperation.foreach { joint =>
    joint.invalidate.valid := dependenceTrain.fire &&
      ((rowsValid(trainRow) && changed) || ruleWrap)
    joint.invalidate.bits := trainRow
    joint.wrap := ruleWrap
    for ((relation, i) <- joint.relations.zipWithIndex) {
      val dep = entries(i).dependence
      relation.valid := rowsValid(i) && dep.producer.orR && dep.consumer.orR &&
        dep.producer =/= dep.consumer &&
        !(joint.invalidate.valid && trainRow === i.U)
      relation.bits.producerPC := dep.producer
      relation.bits.consumerPC := dep.consumer
      relation.bits.current := qualified(i.U, entries(i), confidence(i))
    }
  }
  when(dependenceTrain.fire) {
    val entry = entries(trainRow)
    entry.dependence := sample.dependence
    trainConfidence.consumerConf := Mux(sameConsumer, increase(trainConfidence.consumerConf), 1.U)
    trainConfidence.offsetConf := Mux(!sameConsumer, 1.U,
      Mux(sameOffset, increase(trainConfidence.offsetConf), trainConfidence.offsetConf - trainConfidence.offsetConf.orR))
    // A missing writeback provides no evidence either way. Still train PC roles.
    when(scaled && dep.base.valid) {
      trainConfidence.baseConf := Mux(changed || !previousDep.base.valid, 1.U, increase(trainConfidence.baseConf))
    }.elsewhen(scaled && sameRule) {
      entry.dependence.base := previousDep.base
    }.otherwise {
      entry.dependence.base.valid := false.B
      trainConfidence.baseConf := 0.U
    }
    when(rowAdvance) {
      rowGeneration(trainRow) := rowNextGeneration
      rowEpoch(trainRow) := rowNextEpoch
    }
    when(!trainHit) {
      rowsValid := rowsValid | UIntToOH(trainRow, rows)
    }
  }

  when(io.flush) {
    // Never reuse a learned virtual base across address spaces.
    rowsValid := rowsValid & ~VecInit(entries.map(_.dependence.descriptor.needsBase)).asUInt
  }

  private val lookup = io.lookup.bits
  private val lookupHits = matches(lookup.pc)
  private val lookupRow = OHToUInt(lookupHits)
  private val dataFits = (lookup.offset +& (1.U(8.W) << lookup.dataType.size)) <= (1 << offsetBits).U
  private val depthFits = lookup.source =/= LLDPValueSource.Chain || !lookup.depth
  io.hint.valid := io.lookup.valid && lookupHits.orR && !io.flush && !replacing(lookupRow) &&
    !ruleWrap &&
    dataFits && depthFits && !lookup.dataType.floating
  io.hint.bits.row := lookupRow
  io.hint.bits.generation := rowGeneration(lookupRow)
  io.hint.bits.epoch := rowEpoch(lookupRow)
  io.hint.bits.dataType := lookup.dataType
  io.hint.bits.offset := lookup.offset
  io.hint.bits.source := lookup.source

  private val lookupTouch = io.lookup.valid && lookupHits.orR && depthFits
  when(dependenceTrain.fire || lookupTouch) {
    replace.access(Mux(dependenceTrain.fire, trainRow, lookupRow))
  }

  private class ReplayOwner extends Bundle {
    val consumer = UInt(inputPCBits.W)
    val dataType = new LLDPDataType
    val source = LLDPValueSource()
    val baseOwner = Valid(new LLDPBaseOwner(rowBits, generationBits, epochBits))
    val coopOwner = Option.when(cooperate)(Valid(UInt(12.W)))
    val batchId = Option.when(scanEnabled)(UInt(scanBatchIdBits.W))
    // On the primary this marks a new batch, on a scan it marks its last field.
    val inspectOnly = Bool()
    val boundary = Bool()
  }
  private val replay = Module(new LLDPReplay((new ReplayOwner).getWidth))
  replay.io.flush := io.flush || ruleWrap
  private val hint = io.returned.bits.hint
  private val returnedEntry = entries(hint.row)
  private val returnedConfidence = confidence(hint.row)
  private val field = io.returned.bits.fieldLane.map(_.valid).getOrElse(false.B)
  private val invalidating = io.cooperation.map(j => j.invalidate.valid && j.invalidate.bits === hint.row)
    .getOrElse(false.B)
  // Field replays come directly from the shared pending slots. An invalidation
  // kills a slot before it can be accepted, including on this very cycle.
  private val current = rowsValid(hint.row) && !replacing(hint.row) && !io.flush && !ruleWrap &&
    Mux(field, !invalidating,
      rowGeneration(hint.row) === hint.generation && rowEpoch(hint.row) === hint.epoch)
  private val replayable = current && qualified(hint.row, returnedEntry, returnedConfidence) &&
    !hint.dataType.floating
  io.returned.ready := !replayable || replay.io.input.ready
  private val granted = io.cooperation.map(_.grant.valid).getOrElse(false.B)
  private val native = Wire(chiselTypeOf(replay.io.input.bits))
  private val nativeValid = io.returned.valid && replayable && (!field || granted)
  private val scanBatchId = WireDefault(0.U(scanBatchIdBits.W))
  native.bytes := io.returned.bits.bytes(63, 0)
  native.size := hint.dataType.size
  native.sext := hint.dataType.sext
  native.floating := hint.dataType.floating
  private val owner = Wire(new ReplayOwner)
  owner.inspectOnly := false.B
  owner.boundary := false.B
  owner.consumer := returnedEntry.dependence.consumer
  owner.dataType := returnedEntry.dependence.consumerType
  owner.source := hint.source
  owner.batchId.foreach(_ := scanBatchId)
  owner.baseOwner.valid := returnedEntry.dependence.descriptor.needsBase
  owner.baseOwner.bits.row := hint.row
  owner.baseOwner.bits.generation := rowGeneration(hint.row)
  owner.baseOwner.bits.epoch := rowEpoch(hint.row)
  io.cooperation.foreach { joint =>
    // Only demand-derived LLDP sends can teach a field. When all owners are
    // busy keep the native request, but drop an untrackable cooperative one.
    joint.bind.valid := io.returned.fire && replayable && !invalidating && !io.flush && !ruleWrap &&
      (hint.source === LLDPValueSource.Demand || field)
    joint.bind.bits.training := !field
    joint.bind.bits.row := hint.row
    joint.bind.bits.field := Cat(hint.dataType.sext, hint.dataType.size, hint.offset)
    joint.bind.bits.origin := io.returned.bits.origin.get
    joint.bind.bits.lane := io.returned.bits.fieldLane.get.bits
    owner.coopOwner.get.valid := joint.bind.valid && joint.grant.valid
    owner.coopOwner.get.bits := joint.grant.bits
  }
  native.source := owner.asUInt
  native.descriptor := returnedEntry.dependence.descriptor
  native.base := returnedEntry.dependence.base.bits
  replay.io.input.valid := nativeValid
  replay.io.input.bits := native

  private val replayOwner = replay.io.output.bits.source.asTypeOf(new ReplayOwner)
  private val replayIsScan = replayOwner.source === LLDPValueSource.Scan
  private val replayLine = replay.io.output.bits.vaddr(63, offsetBits)

  private val duplicate = WireDefault(false.B)
  io.scan.foreach { stats =>
    val out = replay.io.output
    val clearPipeline = io.flush || ruleWrap

    // Snapshot the rule once. Only full refills with a qualified native replay
    // may supply adjacent fields. A full FIFO never stalls the primary.
    val jobs = Module(new Queue(new Bundle {
      val input = chiselTypeOf(native)
      val upper = UInt((windowBits - 64).W)
      val sampleOnly = Bool()
      val count = UInt(log2Ceil(scanDegree + 1).W)
    }, scanQueueDepth, hasFlush = true))
    jobs.io.flush.get := clearPipeline

    // Each outstanding batch has a stable ID across the replay pipeline. A
    // stale, unexpanded job can therefore be released immediately; a primary
    // that is still in flight is tagged as dropped and consumed without
    // reserving a scan dedup slot.
    val outstanding = RegInit(0.U(log2Ceil(scanQueueDepth + 1).W))
    val unexpanded = RegInit(0.U(scanUnexpandedBits.W))
    val batchActive = RegInit(VecInit(Seq.fill(scanBatchSlots)(false.B)))
    val batchDropped = RegInit(VecInit(Seq.fill(scanBatchSlots)(false.B)))
    val batchPrimaryArrived = RegInit(VecInit(Seq.fill(scanBatchSlots)(false.B)))
    val batchInFlight =
      RegInit(VecInit(Seq.fill(scanBatchSlots)(0.U(scanFieldCountBits.W))))
    val batchPrimaryLines = Reg(Vec(scanBatchSlots, UInt((64 - offsetBits).W)))
    val nextBatchId = RegInit(0.U(scanBatchIdBits.W))
    val batchBusy = VecInit(batchActive.zip(batchDropped).map { case (active, dropped) =>
      active || dropped
    }).asUInt
    val nextBatchFree = !batchBusy(nextBatchId)
    scanBatchId := nextBatchId

    // Custom scan FIFO with a per-slot cancellation bit. This lets a primary
    // acceptance cancel any same-line scan behind a blocked head, and lets a
    // same-cycle scan enqueue inherit that cancellation.
    val scanFifoPtrBits = log2Ceil(scanOutputDepth)
    val scanFifoEntries = Reg(Vec(scanOutputDepth, chiselTypeOf(io.scanCandidate.get.bits)))
    val scanFifoCancelled = RegInit(VecInit(Seq.fill(scanOutputDepth)(false.B)))
    val scanFifoHead = RegInit(0.U(scanFifoPtrBits.W))
    val scanFifoTail = RegInit(0.U(scanFifoPtrBits.W))
    val scanFifoCount = RegInit(0.U(log2Ceil(scanOutputDepth + 1).W))
    val reserved = RegInit(0.U(log2Ceil(scanOutputDepth + 1).W))
    val reservedStale = RegInit(0.U(log2Ceil(scanOutputDepth + 1).W))
    val occupied = scanFifoCount +& reserved
    assert(occupied <= scanOutputDepth.U)
    assert(reserved <= scanOutputDepth.U)
    assert(reservedStale <= reserved)
    assert(scanFifoCount <= scanOutputDepth.U)
    val hasSpace = occupied < scanOutputDepth.U

    def scanFifoOccupied(index: Int): Bool = {
      val distance = (index.U - scanFifoHead)(scanFifoPtrBits - 1, 0)
      distance < scanFifoCount
    }

    val fields = ((1 << offsetBits).U - hint.offset) >> hint.dataType.size
    val eligible = io.returned.fire && nativeValid && io.returned.bits.refill.get && !field && fields > 1.U
    val room = outstanding < scanQueueDepth.U && nextBatchFree && jobs.io.enq.ready
    val opportunity = eligible && room && !clearPipeline
    val available = Mux(fields > scanDegree.U, scanDegree.U, fields - 1.U)
    val (planned, sampleOnly) = io.scanTier.map(tier =>
      xiangshan.mem.prefetch.L2HintBudget.scan(tier, opportunity, available))
      .getOrElse((Mux(available > 4.U, 4.U, available), false.B))
    jobs.io.enq.valid := eligible && outstanding < scanQueueDepth.U && nextBatchFree && planned.orR && !clearPipeline
    jobs.io.enq.bits.sampleOnly := sampleOnly
    jobs.io.enq.bits.input := native
    jobs.io.enq.bits.upper := io.returned.bits.bytes(windowBits - 1, 64)
    jobs.io.enq.bits.count := planned
    owner.boundary := jobs.io.enq.fire
    stats.start := jobs.io.enq.fire
    stats.full := eligible && !room && !clearPipeline

    // Use idle replay slots for the oldest batch. The stride is the
    // producer width and the degree counts fields, including duplicates.
    val job = jobs.io.deq.bits
    val jobOwner = job.input.source.asTypeOf(new ReplayOwner).baseOwner
    val jobBatchId = job.input.source.asTypeOf(new ReplayOwner).batchId.get
    val step = RegInit(1.U(log2Ceil(scanDegree + 1).W))
    val last = step === job.count
    val jobStale = jobs.io.deq.valid && ownerStale(jobOwner.bits) && !clearPipeline
    val remainingJobFields =
      (job.count - step +& 1.U)(scanFieldCountBits - 1, 0)
    val staleJobFields =
      (remainingJobFields +& batchInFlight(jobBatchId))(scanFieldCountBits - 1, 0)
    val scanOwner = WireDefault(job.input.source.asTypeOf(new ReplayOwner))
    scanOwner.source := LLDPValueSource.Scan
    scanOwner.boundary := last
    scanOwner.inspectOnly := job.sampleOnly && !last
    // A batch may wait behind native work long enough for its row to be reused.
    scanOwner.baseOwner.valid := true.B
    scanOwner.coopOwner.foreach(_.valid := false.B)
    val scanFire = !nativeValid && jobs.io.deq.valid && replay.io.input.ready &&
      hasSpace && !clearPipeline && !jobStale
    when(scanFire) {
      assert(reserved < scanOutputDepth.U)
    }
    jobs.io.deq.ready := (scanFire && last) || jobStale
    when(scanFire) {
      val shift = Cat(step << job.input.size, 0.U(3.W))
      replay.io.input.valid := true.B
      replay.io.input.bits := job.input
      replay.io.input.bits.bytes := (Cat(job.upper, job.input.bytes) >> shift)(63, 0)
      replay.io.input.bits.source := scanOwner.asUInt
    }
    when(clearPipeline || jobs.io.deq.fire) {
      step := 1.U
    }.elsewhen(scanFire) {
      step := step + 1.U
    }
    stats.field := scanFire
    stats.acceptedFields := Mux(jobs.io.enq.fire, jobs.io.enq.bits.count, 0.U)
    stats.blockedPrimary := jobs.io.deq.valid && nativeValid && !clearPipeline && !jobStale
    stats.blocked := !nativeValid && jobs.io.deq.valid && !hasSpace && !clearPipeline && !jobStale
    stats.staleJob := Mux(jobStale, staleJobFields, 0.U)

    // The elastic pipeline preserves order. Each primary records its line in
    // the batch slot; all later scan fields compare against that line and the
    // previous distinct lines in the same batch.
    val primaryArrival = out.fire && !replayIsScan && replayOwner.boundary
    val primaryId = replayOwner.batchId.get
    val scanExit = out.fire && replayIsScan
    val replayBatchId = replayOwner.batchId.get
    val replayDropped = batchDropped(replayBatchId)
    val scanOutStale = ownerStale(replayOwner.baseOwner.bits)
    val jobAbortSameBatch = jobStale && replayIsScan && replayBatchId === jobBatchId
    val primaryAbortSameBatch = primaryArrival && jobStale && primaryId === jobBatchId
    val primaryLive = primaryArrival && !batchDropped(primaryId) && !primaryAbortSameBatch
    val scanOutputDrop = replayDropped || jobAbortSameBatch || scanOutStale
    val staleAtExit = scanExit && scanOutStale && !replayDropped && !jobAbortSameBatch
    val batchExit = scanExit && replayOwner.boundary && batchActive(replayBatchId) &&
      !replayDropped && !jobAbortSameBatch
    when(scanExit) {
      assert(reserved =/= 0.U)
    }
    assert(!out.valid || !replayIsScan || batchPrimaryArrived(replayBatchId),
      "scan output reached replay exit before its batch primary")
    val seen = Reg(Vec(scanDegree, chiselTypeOf(replayLine)))
    val used = RegInit(0.U(scanDegree.W))
    val seenBatchValid = RegInit(false.B)
    val seenBatchId = RegInit(0.U(scanBatchIdBits.W))
    val sameSeenBatch = seenBatchValid && seenBatchId === replayBatchId
    duplicate := replayIsScan && !scanOutputDrop &&
      (replayLine === batchPrimaryLines(replayBatchId) ||
        (sameSeenBatch && VecInit(seen.zipWithIndex.map { case (addr, i) =>
          used(i) && addr === replayLine
        }).asUInt.orR))
    val seenStore = scanExit && !scanOutputDrop && !duplicate
    stats.duplicate := scanExit && !scanOutputDrop && duplicate
    stats.staleExit := staleAtExit

    val primaryEnqLine = io.candidate.bits.vaddr(63, offsetBits)
    val newlyCancelled = Wire(Vec(scanOutputDepth, Bool()))
    for (i <- 0 until scanOutputDepth) {
      val slotOccupied = scanFifoOccupied(i)
      val lineMatch = slotOccupied &&
        scanFifoEntries(i).vaddr(63, offsetBits) === primaryEnqLine
      // Cancellation wins over a lazy non-head stale check. Only the head and
      // replay exit consult the owner generation, avoiding 16 LLDT selectors.
      newlyCancelled(i) := io.candidate.fire && lineMatch && !scanFifoCancelled(i)
    }

    val scanHeadValid = scanFifoCount =/= 0.U
    val scanHeadPrimaryCancel = scanHeadValid && newlyCancelled(scanFifoHead)
    val scanHeadCancelled = scanHeadValid &&
      (scanFifoCancelled(scanFifoHead) || scanHeadPrimaryCancel)
    val scanHeadStale = scanHeadValid && !scanHeadCancelled &&
      ownerStale(scanFifoEntries(scanFifoHead).baseOwner.bits)
    io.scanCandidate.get.valid := !clearPipeline && scanHeadValid && !scanHeadCancelled
    io.scanCandidate.get.bits := scanFifoEntries(scanFifoHead)
    val scanHeadPop = !clearPipeline && scanHeadValid &&
      (scanHeadCancelled || io.scanCandidate.get.ready)
    val scanFifoEnqReady = !clearPipeline && ((scanFifoCount < scanOutputDepth.U) || scanHeadPop)
    val scanEnqValid = out.valid && replayIsScan && !replayOwner.inspectOnly && !duplicate && !scanOutputDrop && !clearPipeline
    val scanEnqFire = scanEnqValid && scanFifoEnqReady

    val scanEnqBits = Wire(chiselTypeOf(io.scanCandidate.get.bits))
    scanEnqBits.vaddr := out.bits.vaddr
    scanEnqBits.consumer := replayOwner.consumer
    scanEnqBits.dataType := replayOwner.dataType
    scanEnqBits.source := replayOwner.source
    scanEnqBits.baseOwner := replayOwner.baseOwner
    scanEnqBits.coopOwner.foreach(_ := replayOwner.coopOwner.get)

    val scanEnqPrimaryConflict = io.scanEnqueueCheck.get.primaryConflict ||
      (io.candidate.fire && replayLine === primaryEnqLine)
    val newScanCancel = scanEnqFire && scanEnqPrimaryConflict
    val cancelCount = PopCount(newlyCancelled) +& newScanCancel.asUInt
    assert(cancelCount <= scanOutputDepth.U)
    stats.primaryCancel := cancelCount(log2Ceil(scanOutputDepth + 1) - 1, 0)
    stats.stale := scanHeadStale && io.scanCandidate.get.valid && io.scanCandidate.get.ready

    val liveQueuedCount = PopCount(VecInit((0 until scanOutputDepth).map { i =>
      scanFifoOccupied(i) && !scanFifoCancelled(i) && !newlyCancelled(i)
    }))

    io.scanEnqueueCheck.get.line := replayLine
    replay.io.output.ready := Mux(replayIsScan,
      replayOwner.inspectOnly || duplicate || scanOutputDrop || scanFifoEnqReady, io.candidate.ready)
    assert(!scanEnqValid || scanFifoEnqReady, "scan output has no reserved FIFO space")

    val scanFifoCountNextWide =
      scanFifoCount +& scanEnqFire.asUInt - scanHeadPop.asUInt
    assert(!scanHeadPop || scanFifoCount =/= 0.U)
    assert(scanFifoCountNextWide <= scanOutputDepth.U)
    val scanFifoCountNext = scanFifoCountNextWide(log2Ceil(scanOutputDepth + 1) - 1, 0)
    val reservedNextWide = reserved +& scanFire.asUInt - scanExit.asUInt
    assert(reservedNextWide <= scanOutputDepth.U)
    val reservedNext = reservedNextWide(log2Ceil(scanOutputDepth + 1) - 1, 0)
    assert(scanFifoCountNext + reservedNext <= scanOutputDepth.U)

    val staleInFlightExit = scanExit && (replayDropped || jobAbortSameBatch)
    val reservedStaleNextWide = reservedStale +&
      Mux(jobStale, batchInFlight(jobBatchId), 0.U(scanFieldCountBits.W)) -
      staleInFlightExit.asUInt
    assert(reservedStaleNextWide <= scanOutputDepth.U)
    val reservedStaleNext =
      reservedStaleNextWide(log2Ceil(scanOutputDepth + 1) - 1, 0)
    assert(reservedStaleNext <= reservedNext)

    val enqueuedFields = Mux(jobs.io.enq.fire,
      jobs.io.enq.bits.count.pad(scanUnexpandedBits), 0.U(scanUnexpandedBits.W))
    val consumedFields = Mux(scanFire, 1.U(scanUnexpandedBits.W), 0.U) +
      Mux(jobStale, remainingJobFields.pad(scanUnexpandedBits), 0.U)
    assert(unexpanded >= consumedFields)
    val unexpandedNextWide = unexpanded +& enqueuedFields - consumedFields
    assert(unexpandedNextWide <= (scanQueueDepth * scanDegree).U)
    val unexpandedNext = unexpandedNextWide(scanUnexpandedBits - 1, 0)

    val batchActiveNext = WireInit(batchActive)
    val batchDroppedNext = WireInit(batchDropped)
    val batchPrimaryArrivedNext = WireInit(batchPrimaryArrived)
    when(jobs.io.enq.fire) {
      assert(!batchActive(nextBatchId) && !batchDropped(nextBatchId))
      batchActiveNext(nextBatchId) := true.B
      batchDroppedNext(nextBatchId) := false.B
      batchPrimaryArrivedNext(nextBatchId) := false.B
    }
    when(primaryArrival) {
      batchPrimaryArrivedNext(primaryId) := true.B
    }
    when(jobStale) {
      assert(batchActive(jobBatchId))
      batchActiveNext(jobBatchId) := false.B
      batchDroppedNext(jobBatchId) := true.B
    }
    when(batchExit) {
      assert(batchActive(replayBatchId))
      batchActiveNext(replayBatchId) := false.B
      batchPrimaryArrivedNext(replayBatchId) := false.B
    }

    val batchInFlightNext =
      Wire(Vec(scanBatchSlots, UInt(scanFieldCountBits.W)))
    for (i <- 0 until scanBatchSlots) {
      val inc = scanFire && jobBatchId === i.U
      val dec = scanExit && replayBatchId === i.U
      val nextWide = batchInFlight(i) +& inc.asUInt - dec.asUInt
      assert(nextWide <= scanDegree.U)
      batchInFlightNext(i) := nextWide(scanFieldCountBits - 1, 0)
      when(batchDropped(i) &&
        (batchPrimaryArrived(i) || (primaryArrival && primaryId === i.U)) &&
        batchInFlightNext(i) === 0.U) {
        batchDroppedNext(i) := false.B
        batchPrimaryArrivedNext(i) := false.B
      }
    }

    // Primaries may interleave a batch's scan fields. Keep one seen vector
    // and rebind it only when the scan batch changes; boundaries, dropped
    // batches and flush clear it so batch-ID wrap cannot leak old entries.
    val seenBatchDropped = (0 until scanBatchSlots).map { i =>
      seenBatchValid && seenBatchId === i.U && batchDropped(i) &&
        batchInFlightNext(i) === 0.U
    }.reduce(_ || _)
    when(clearPipeline) {
      used := 0.U
      seenBatchValid := false.B
    }.elsewhen(scanExit) {
      when(replayOwner.boundary || jobAbortSameBatch || batchDropped(replayBatchId)) {
        used := 0.U
        seenBatchValid := false.B
      }.elsewhen(sameSeenBatch) {
        when(seenStore) {
          seen.head := replayLine
          for (i <- 1 until scanDegree) seen(i) := seen(i - 1)
          used := (used << 1) | 1.U
        }
        seenBatchValid := true.B
      }.otherwise {
        seen.head := replayLine
        for (i <- 1 until scanDegree) seen(i) := 0.U
        used := Mux(seenStore, 1.U, 0.U)
        seenBatchValid := true.B
        seenBatchId := replayBatchId
      }
    }.elsewhen(seenBatchDropped) {
      used := 0.U
      seenBatchValid := false.B
    }

    val batchFinishes = PopCount(VecInit(Seq(batchExit, jobStale)))
    assert(outstanding >= batchFinishes)
    val outstandingNextWide =
      outstanding +& jobs.io.enq.fire.asUInt - batchFinishes
    assert(outstandingNextWide <= scanQueueDepth.U)
    val outstandingNext =
      outstandingNextWide(log2Ceil(scanQueueDepth + 1) - 1, 0)
    assert(outstandingNext === PopCount(batchActiveNext),
      "scan batch occupancy mismatch")

    val flushReserved = reserved - reservedStale
    val flushFieldTotal = Wire(UInt(scanRemainingBits.W))
    flushFieldTotal := unexpanded.pad(scanRemainingBits) +
      flushReserved.pad(scanRemainingBits) + liveQueuedCount.pad(scanRemainingBits)

    when(clearPipeline) {
      outstanding := 0.U
      unexpanded := 0.U
      reserved := 0.U
      reservedStale := 0.U
      batchActive.foreach(_ := false.B)
      batchDropped.foreach(_ := false.B)
      batchPrimaryArrived.foreach(_ := false.B)
      batchInFlight.foreach(_ := 0.U)
      nextBatchId := 0.U
      scanFifoHead := 0.U
      scanFifoTail := 0.U
      scanFifoCount := 0.U
      scanFifoCancelled.foreach(_ := false.B)
    }.otherwise {
      outstanding := outstandingNext
      unexpanded := unexpandedNext
      reserved := reservedNext
      reservedStale := reservedStaleNext
      batchActive := batchActiveNext
      batchDropped := batchDroppedNext
      batchPrimaryArrived := batchPrimaryArrivedNext
      batchInFlight := batchInFlightNext
      when(jobs.io.enq.fire) {
        nextBatchId := nextBatchId + 1.U
      }
      when(primaryLive) {
        batchPrimaryLines(primaryId) := replayLine
      }

      for (i <- 0 until scanOutputDepth) {
        when(newlyCancelled(i)) {
          scanFifoCancelled(i) := true.B
        }
      }
      when(scanHeadPop) {
        scanFifoCancelled(scanFifoHead) := false.B
        scanFifoHead := scanFifoHead + 1.U
      }
      when(scanEnqFire) {
        scanFifoEntries(scanFifoTail) := scanEnqBits
        scanFifoCancelled(scanFifoTail) := newScanCancel
        scanFifoTail := scanFifoTail + 1.U
      }
      scanFifoCount := scanFifoCountNext
    }

    stats.batchExit := batchExit
    stats.batchesOccupied := outstanding
    stats.fieldsReserved := reserved
    stats.staleReserved := reservedStale
    stats.fieldsUnexpanded := unexpanded
    stats.scansQueued := scanFifoCount
    stats.flushBatches := Mux(io.flush, outstanding, 0.U)
    stats.flushFields := Mux(io.flush, flushFieldTotal, 0.U)
    stats.flushUnexpanded := Mux(io.flush, unexpanded, 0.U)
    stats.flushReserved := Mux(io.flush, flushReserved, 0.U)
    stats.flushQueued := Mux(io.flush, liveQueuedCount, 0.U)
  }
  private val replayOwnerStale = ownerStale(replayOwner.baseOwner.bits)
  private val replayOwnerChecked = if (scanEnabled) true.B else replayOwner.baseOwner.valid
  io.candidate.valid := replay.io.output.valid && !replayIsScan &&
    !ruleWrap &&
    !(replayOwnerChecked && replayOwnerStale)
  io.candidate.bits.vaddr := replay.io.output.bits.vaddr
  io.candidate.bits.consumer := replayOwner.consumer
  io.candidate.bits.dataType := replayOwner.dataType
  io.candidate.bits.source := replayOwner.source
  io.candidate.bits.baseOwner := replayOwner.baseOwner
  io.candidate.bits.coopOwner.foreach(_ := replayOwner.coopOwner.get)
  if (!scanEnabled) {
    replay.io.output.ready := io.candidate.ready
  }
}
