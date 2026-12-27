package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import utility.ReplacementPolicy
import xiangshan.mem.prefetch.PrefetchSRAM
import xiangshan.mem.prefetch.temporal.TPPolicy._

private[prefetch] object TPMetaOp extends ChiselEnum {
  val Query, Install, Feedback, Peek = Value

  // A peek reads the payload on a hit without touching replacement state.
  def isRead(op: Type): Bool = op === Query || op === Peek
}

private[prefetch] object TPInstallConfidence extends ChiselEnum {
  val Normal, High, Low = Value
}

private[prefetch] sealed trait TPMetaReplacement
private[prefetch] object TPMetaReplacement {
  case object TreePLRU extends TPMetaReplacement
  case object ConfidenceRRPV extends TPMetaReplacement
  case object FeedbackRRPV extends TPMetaReplacement
  val default: TPMetaReplacement = TreePLRU
}

private[xiangshan] class TPRecordRef extends Bundle {
  val slot = UInt(directorySlotBits.W)
  val generation = UInt(generationBits.W)
}

/** Resolve directory misses and suppressed hits without accessing a payload bank. */
private[prefetch] class TPMeta(
  lineBits: Int,
  aliasBits: Int,
  sets: Int = defaultMetaSets,
  ways: Int = defaultMetaWays,
  compactSlots: Int = defaultCompactSlots,
  fullSlots: Int = defaultFullSlots,
  sameCycleCommit: Boolean = true,
  replacementPolicy: TPMetaReplacement = TPMetaReplacement.default,
  recordGenerationBits: Int = generationBits
) extends Module {
  import TPAddress._
  import TPMetaOp._

  require(recordGenerationBits > 0 && recordGenerationBits <= generationBits)
  require(sets > 1 && ways > 1 && isPow2(ways) && sets * ways <= (1 << directorySlotBits))
  private val setBits = log2Ceil(sets)
  private val wayBits = log2Ceil(ways)
  private val implicitBits = Integer.numberOfTrailingZeros(sets)
  private val treePLRU = replacementPolicy == TPMetaReplacement.TreePLRU
  private val confidenceRRPV = replacementPolicy == TPMetaReplacement.ConfidenceRRPV
  private val feedbackRRPV = replacementPolicy == TPMetaReplacement.FeedbackRRPV
  require(implicitBits < lineBits && implicitBits <= 10)

  val io = IO(new Bundle {
    val requestFromEngine = Flipped(Decoupled(new Bundle {
      val op = TPMetaOp()
      val record = new TPRecord(lineBits, aliasBits, hashedPCBits)
      val allowReplay = Bool()
      val ref = new TPRecordRef
      val priority = UInt(replacementBits.W)
      val installConfidence = TPInstallConfidence()
    }))
    val responseToEngine = Decoupled(new Bundle {
      val hit = Bool()
      val success = Bool()
      val record = new TPRecord(lineBits, aliasBits, hashedPCBits)
      val ref = new TPRecordRef
    })
    val generationWrapToEngine = Decoupled(UInt(directorySlotBits.W))
    // Emitted only when an install actually changes the directory entry.
    // In-place payload reuse keeps the generation and must not invalidate a
    // probe that still refers to the same record.
    val responseReplaced = Output(Bool())
    val installedReplacementToEngine = Output(Valid(new TPRecordRef))
  })

  private class Entry extends Bundle {
    val pc = UInt(hashedPCBits.W)
    val tag = UInt((lineBits - implicitBits).W)
    val roles = UInt(roleBits.W)
    val kind = UInt(kindBits.W)
    val payload = new TPPoolRef
    val generation = UInt(generationBits.W)
    val rrpv = Option.when(!treePLRU)(UInt(replacementBits.W))
  }

  private val pools = Module(new TPRecordPools(lineBits, aliasBits, compactSlots, fullSlots))
  private val directory = Module(new PrefetchSRAM(new Entry, set = sets, way = ways))
  private val valid = RegInit(VecInit.fill(sets)(0.U(ways.W)))
  private val treeReplacement = Option.when(treePLRU)(ReplacementPolicy.fromString("setplru", ways, sets))
  private val responseQueue = Module(new Queue(chiselTypeOf(io.responseToEngine.bits), resultQueueDepth))
  io.responseToEngine <> responseQueue.io.deq
  io.responseReplaced := TPProbeFence.record(responseQueue, responseQueue.io.enq.bits.ref,
    io.installedReplacementToEngine)

  private class DirectoryRead extends Bundle {
    val request = chiselTypeOf(io.requestFromEngine.bits)
    val set = UInt(setBits.W)
    val row = Vec(ways, new Entry)
  }
  private val directoryReadQueue = Module(new Queue(new DirectoryRead, 2, flow = true))
  private val s1_directoryReturn = RegNext(io.requestFromEngine.fire, false.B)
  private val s2_busy = Wire(Bool())
  private val responseBusy = Wire(Bool())
  private val mutationFinished = Wire(Bool())
  private val mutationSet = Wire(UInt(setBits.W))
  private val mutationSlots = directoryReadQueue.entries + 2
  private val mutationValid = RegInit(VecInit.fill(mutationSlots)(false.B))
  private val mutationSets = Reg(Vec(mutationSlots, UInt(setBits.W)))

  // s0 issues the directory read. A mutation excludes younger reads of
  // its own set until directory and payload state have both been published.
  private val s0_request = io.requestFromEngine.bits
  private val s0_keySet = (metaHash(s0_request.record.pc, s0_request.record.trigger) % sets.U)(setBits - 1, 0)
  private val s0_set = if (feedbackRRPV) Mux(s0_request.op === Feedback,
    (s0_request.ref.slot >> wayBits)(setBits - 1, 0), s0_keySet) else s0_keySet
  // The return can go directly to comparison. Reserve space for the
  // outstanding read so acceptance depends only on queue occupancy.
  private val s0_readCreditsUsed = directoryReadQueue.io.count +& s1_directoryReturn
  private val s0_sameMutation = VecInit(mutationValid.zip(mutationSets).map { case (present, set) =>
    present && set === s0_set
  }).asUInt.orR
  private val mutationEmpty = ~mutationValid.asUInt
  // Feedback references carry a global wrap epoch sampled on Query acceptance.
  // Keep this policy's younger Queries behind every directory mutation.
  private val s0_mutationBlocked = if (feedbackRRPV) mutationValid.asUInt.orR else s0_sameMutation
  private val s0_eligible = s0_readCreditsUsed < directoryReadQueue.entries.U && !s0_mutationBlocked &&
    (isRead(s0_request.op) || mutationEmpty.orR)
  private val s0_valid = io.requestFromEngine.fire

  directory.io.r(io.requestFromEngine.valid && s0_eligible, s0_set)
  io.requestFromEngine.ready := s0_eligible && directory.io.r.req.ready
  when(mutationFinished) {
    val retiring = VecInit(mutationValid.zip(mutationSets).map { case (present, set) =>
      present && set === mutationSet
    })
    assert(PopCount(retiring) === 1.U)
    for (slot <- 0 until mutationSlots) {
      when(retiring(slot)) { mutationValid(slot) := false.B }
    }
  }
  when(s0_valid && !isRead(s0_request.op)) {
    assert(mutationEmpty.orR)
    val slot = PriorityEncoder(mutationEmpty)
    mutationValid(slot) := true.B
    mutationSets(slot) := s0_set
  }
  when(s0_valid && s0_request.op === Feedback) {
    assert(feedbackRRPV.B)
    assert(s0_request.ref.slot < (sets * ways).U)
  }

  // s1 selects the way from the returning row or the oldest saved row.
  directoryReadQueue.io.enq.valid := s1_directoryReturn
  directoryReadQueue.io.enq.bits.request := RegEnable(s0_request, s0_valid)
  directoryReadQueue.io.enq.bits.set := RegEnable(s0_set, s0_valid)
  directoryReadQueue.io.enq.bits.row := directory.io.r.resp.data
  when(s1_directoryReturn) { assert(directoryReadQueue.io.enq.ready) }
  private val s1_read = directoryReadQueue.io.deq
  private val s1_valid = s1_read.valid
  private val s1_request = s1_read.bits.request
  private val s1_set = s1_read.bits.set
  private val s1_row = s1_read.bits.row
  private val s1_key = s1_request.record
  private val s1_tag = s1_key.trigger(lineBits - 1, implicitBits)
  private val s1_validWays = valid(s1_set)
  private val s1_hits = VecInit(s1_row.zipWithIndex.map { case (entry, i) =>
    s1_validWays(i) && entry.pc === s1_key.pc && entry.tag === s1_tag
  })
  private val s1_hit = s1_hits.asUInt.orR
  private val s1_empty = ~s1_validWays
  private val s1_maxPriority = Option.when(!treePLRU) {
    s1_row.map(_.rrpv.get).reduce((a, b) => Mux(a >= b, a, b))
  }
  private val s1_victim = treeReplacement.map(_.way(s1_set)).getOrElse {
    PriorityEncoder(VecInit(s1_row.map(_.rrpv.get === s1_maxPriority.get)).asUInt)
  }
  private val s1_keyWay = Mux(s1_hit, OHToUInt(s1_hits),
    Mux(s1_empty.orR, PriorityEncoder(s1_empty), s1_victim))
  private val s1_way = if (feedbackRRPV) Mux(s1_request.op === Feedback,
    s1_request.ref.slot(wayBits - 1, 0), s1_keyWay) else s1_keyWay
  private val s1_entry = s1_row(s1_way)
  private val s1_present = s1_validWays(s1_way)
  private val s1_readPayload = s1_hit &&
    (s1_request.op === Install || (isRead(s1_request.op) && s1_request.allowReplay))
  private val s1_current = feedbackRRPV.B && s1_present && s1_request.ref.generation === s1_entry.generation
  private val s1_slow = s1_readPayload || s1_request.op === Install || (s1_request.op === Feedback && s1_current)
  private val s1_fastValid = s1_valid && !responseBusy && !s1_slow
  private val s1_poolRead = s1_valid && !s2_busy && s1_readPayload
  private val s1_advance = s1_valid && !s2_busy && s1_slow && (!s1_readPayload || pools.io.requestFromMeta.ready)
  private val s1_result = WireDefault(0.U.asTypeOf(io.responseToEngine.bits))
  private val s1_aging = !treePLRU.B && s1_request.op === Install && !s1_hit && !s1_empty.orR
  private val s1_preparedRow = WireInit(s1_row)

  s1_read.ready := s1_advance || (s1_fastValid && responseQueue.io.enq.ready)
  private val s1_retire = s1_read.fire
  s1_result.record := s1_key
  s1_result.ref.slot := Cat(s1_set, s1_way)
  s1_result.ref.generation := Mux(s1_present, s1_entry.generation, 0.U)
  s1_result.hit := s1_hit && s1_request.op =/= Feedback
  s1_result.success := s1_request.op === Feedback && s1_current
  when(s1_readPayload) {
    s1_result.record.roles := s1_entry.roles | s1_key.roles
    s1_result.record.kind := s1_entry.kind
  }
  if (!treePLRU) {
    when(s1_aging) {
      for (i <- 0 until ways) {
        s1_preparedRow(i).rrpv.get := s1_row(i).rrpv.get + (oldestPriority.U - s1_maxPriority.get)
      }
    }
  }
  when(!s1_present) {
    s1_preparedRow(s1_way).payload.slot := TPPoolRef.invalidSlot.U
    s1_preparedRow(s1_way).generation := 0.U
  }
  if (feedbackRRPV) {
    when(s1_request.op === Feedback) { s1_preparedRow(s1_way).rrpv.get := s1_request.priority }
  }
  when(s1_retire && s1_request.op =/= Feedback) { assert(PopCount(s1_hits) <= 1.U) }

  // s2 holds the directory transaction during payload fetch, allocation
  // and generation wrap. Its lifetime also orders the responses.
  private val s2_nextValid = Wire(Bool())
  private val s2_valid = RegNext(s2_nextValid, false.B)
  private val s2_request = RegEnable(s1_request, s1_advance)
  private val s2_set = RegEnable(s1_set, s1_advance)
  private val s2_way = RegEnable(s1_way, s1_advance)
  private val s2_row = RegEnable(s1_preparedRow, s1_advance)
  private val s2_entry = s2_row(s2_way)
  private val s2_aging = RegEnable(s1_aging, s1_advance)
  private val s2_result = RegEnable(s1_result, s1_advance)
  private val s2_install = s2_request.op === Install
  private val s2_query = isRead(s2_request.op)
  private val s2_poolResult = pools.io.resultToMeta
  private val s2_nextOldPending = Wire(Bool())
  private val s2_oldPending = RegNext(s2_nextOldPending, false.B)
  private val s2_nextAllocate = Wire(Bool())
  private val s2_allocate = RegNext(s2_nextAllocate, false.B)
  private val s2_nextAllocationPending = Wire(Bool())
  private val s2_allocationPending = RegNext(s2_nextAllocationPending, false.B)
  private val s2_oldReturned = s2_oldPending && s2_poolResult.fire
  private val s2_allocationAccepted = s2_allocate && pools.io.requestFromMeta.fire
  private val s2_allocationReturned = s2_allocationPending && s2_poolResult.fire
  private val s2_sameTargets = s2_poolResult.bits.targets.zip(s2_request.record.targets).zipWithIndex.map {
    case ((previous, replacement), i) => i.U >= s2_request.record.length || previous.line === replacement.line
  }.reduce(_ && _)
  private val s2_samePayload = RegEnable(s2_poolResult.bits.ref.length === s2_request.record.length &&
    s2_sameTargets, s2_oldReturned && s2_install)
  private val s2_hadPayload = RegEnable(s1_readPayload, s1_advance)
  private val s2_sameRecord = s2_hadPayload && s2_samePayload
  private val s2_sameSequence = Option.when(confidenceRRPV) {
    val sameAliases = s2_poolResult.bits.targets.zip(s2_request.record.targets).zipWithIndex.map {
      case ((previous, replacement), i) => i.U >= s2_request.record.length || previous.alias === replacement.alias
    }.reduce(_ && _)
    s2_sameRecord && RegEnable(sameAliases, s2_oldReturned && s2_install)
  }

  // The split evaluation uses the same banks and queues. The mutation
  // fence hides the pool update until the directory write.
  private val s2_retireAllocation = Wire(Bool())
  private val (s2_allocationReady, s2_allocationOK, s2_allocation) = if (sameCycleCommit) {
    (s2_allocationPending && s2_poolResult.valid, s2_poolResult.bits.success, s2_poolResult.bits.ref)
  } else {
    val s2_nextPrepared = Wire(Bool())
    val s2_prepared = RegNext(s2_nextPrepared, false.B)
    val s2_savedAllocation = RegEnable(s2_poolResult.bits.ref, s2_allocationReturned)
    val s2_savedSuccess = RegEnable(s2_poolResult.bits.success, s2_allocationReturned)
    s2_nextPrepared := s2_allocationReturned || (s2_prepared && !s2_retireAllocation)
    (s2_prepared, s2_savedSuccess, s2_savedAllocation)
  }
  private val s2_needsWrap = s2_allocationReady && s2_allocationOK && !s2_sameRecord && s2_entry.generation(recordGenerationBits - 1, 0).andR
  private val s2_nextWrapReported = Wire(Bool())
  private val s2_wrapReported = RegNext(s2_nextWrapReported, false.B)
  private val s2_wrapReady = !s2_needsWrap || s2_wrapReported || io.generationWrapToEngine.fire
  private val s2_finish = s2_valid && Mux(s2_install, s2_allocationReady && s2_wrapReady,
    !s2_query || (s2_oldPending && s2_poolResult.valid))
  private val s2_retire = s2_finish && responseQueue.io.enq.ready
  private val s2_installed = s2_install && s2_allocationOK
  private val s2_directoryWrite = s2_retire && (s2_installed ||
    (feedbackRRPV.B && (s2_request.op === Feedback || (s2_install && s2_aging))))
  private val s2_writeRow = WireInit(s2_row)

  responseBusy := s2_valid
  s2_busy := s2_valid && !(s2_retire && s2_query)
  s2_nextValid := s1_advance || (s2_valid && !s2_retire)
  s2_nextOldPending := (s1_advance && s1_readPayload) || (s2_oldPending && !s2_oldReturned)
  s2_nextAllocate := (s1_advance && s1_request.op === Install && !s1_readPayload) ||
    (s2_oldReturned && s2_install) || (s2_allocate && !s2_allocationAccepted)
  s2_nextAllocationPending := s2_allocationAccepted || (s2_allocationPending && !s2_allocationReturned)
  s2_retireAllocation := s2_retire && s2_install
  s2_nextWrapReported := !s2_retire && (s2_wrapReported || io.generationWrapToEngine.fire)
  mutationFinished := (s1_retire && !s1_slow && s1_request.op === Feedback) || (s2_retire && !s2_query)
  mutationSet := Mux(s2_valid, s2_set, s1_set)

  val poolRecord = Mux(s2_allocate, s2_request.record, s1_key)
  pools.io.requestFromMeta.valid := s1_poolRead || s2_allocate
  pools.io.requestFromMeta.bits.install := s2_allocate
  pools.io.requestFromMeta.bits.previous := Mux(s2_allocate, s2_entry.payload, s1_entry.payload)
  pools.io.requestFromMeta.bits.trigger := poolRecord.trigger
  pools.io.requestFromMeta.bits.length := poolRecord.length
  pools.io.requestFromMeta.bits.targets := poolRecord.targets
  s2_poolResult.ready := (s2_oldPending && (s2_install || responseQueue.io.enq.ready)) ||
    (s2_allocationPending && (if (sameCycleCommit) s2_retire else true.B))

  // Deliver a wrap before or on the installation edge.
  io.generationWrapToEngine.valid := s2_valid && s2_install && s2_needsWrap && !s2_wrapReported
  io.generationWrapToEngine.bits := s2_result.ref.slot
  io.installedReplacementToEngine.valid := s2_retire && s2_install &&
    s2_allocationOK && !s2_sameRecord
  io.installedReplacementToEngine.bits.slot := s2_result.ref.slot
  io.installedReplacementToEngine.bits.generation := (s2_entry.generation + 1.U)(recordGenerationBits - 1, 0)
  when(s2_install && s2_allocationReady && s2_allocationOK) {
    val entry = s2_writeRow(s2_way)
    entry.pc := s2_request.record.pc
    entry.tag := s2_request.record.trigger(lineBits - 1, implicitBits)
    entry.roles := s2_request.record.roles
    entry.kind := s2_request.record.kind
    entry.payload := s2_allocation
    when(!s2_sameRecord) {
      entry.generation := (s2_entry.generation + 1.U)(recordGenerationBits - 1, 0)
    }
    if (feedbackRRPV) {
      when(!s2_sameRecord) { entry.rrpv.get := insertionPriority.U }
    }
    if (confidenceRRPV) {
      val basePriority = Mux(!s2_hadPayload, insertionPriority.U, Mux(s2_sameSequence.get, 0.U, 1.U))
      entry.rrpv.get := MuxLookup(s2_request.installConfidence.asUInt, basePriority)(Seq(
        TPInstallConfidence.High.asUInt -> (basePriority - basePriority.orR),
        TPInstallConfidence.Low.asUInt -> (basePriority + (basePriority =/= oldestPriority.U))
      ))
    }
    when(s2_retire) { valid(s2_set) := valid(s2_set) | UIntToOH(s2_way, ways) }
  }
  directory.io.w(s2_directoryWrite, s2_writeRow, s2_set, Fill(ways, true.B))
  when(s2_directoryWrite) { assert(directory.io.w.req.ready) }
  if (sameCycleCommit) {
    when(s2_retire && s2_install && s2_allocationOK) { assert(s2_allocationReturned && s2_directoryWrite) }
  }

  // Touch a directory hit even if replay is suppressed, and touch an
  // installed way only once the directory and payload have committed.
  treeReplacement.foreach { tree =>
    val queryTouch = s1_retire && s1_request.op === Query && s1_hit
    val installTouch = s2_retire && s2_installed
    assert(!(queryTouch && installTouch))
    when(queryTouch || installTouch) {
      tree.access(Mux(installTouch, s2_set, s1_set), Mux(installTouch, s2_way, s1_way))
    }
  }

  responseQueue.io.enq.valid := s1_fastValid || s2_finish
  responseQueue.io.enq.bits := Mux(s2_finish, s2_result, s1_result)
  when(s2_finish && s2_query) {
    responseQueue.io.enq.bits.success := true.B
    responseQueue.io.enq.bits.record.length := s2_poolResult.bits.ref.length
    responseQueue.io.enq.bits.record.targets := s2_poolResult.bits.targets
  }
  when(s2_finish && s2_install) {
    responseQueue.io.enq.bits.success := s2_allocationOK
    when(s2_allocationOK && !s2_sameRecord) {
      responseQueue.io.enq.bits.ref.generation := (s2_entry.generation + 1.U)(recordGenerationBits - 1, 0)
    }
  }
}
