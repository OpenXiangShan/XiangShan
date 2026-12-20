package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._

case class IcpJournalParameters(
  entries: Int = 512,
  robEntries: Int = 160,
  generationBits: Int = 8,
  executePorts: Int = 6
) {
  require(isPow2(entries) && entries >= 16)
  require(robEntries >= 8 && generationBits > 0 && executePorts > 0)
  val indexBits = log2Ceil(entries)
  val countBits = log2Ceil(entries + 1)
  val robBits = log2Ceil(robEntries)
}

class IcpJournalIdentity(c: IcpJournalParameters) extends Bundle {
  val index = UInt(c.indexBits.W)
  val generation = UInt(c.generationBits.W)
}

class IcpJournalProbe(c: IcpJournalParameters) extends Bundle {
  val tail = UInt(c.indexBits.W)
  val generation = UInt(c.generationBits.W)
}

object IcpJournalCollision {
  def mask(probe: IcpJournalProbe, identities: Seq[(Bool, IcpJournalIdentity)]): UInt = {
    VecInit((0 until 8).map { offset =>
      identities.map { case (valid, identity) =>
        val index = (probe.tail + offset.U)(probe.tail.getWidth - 1, 0)
        valid && identity.generation === probe.generation && identity.index === index
      }.foldLeft(false.B)(_ || _)
    }).asUInt
  }
}

class IcpJournalPosition(c: IcpJournalParameters) extends Bundle {
  val entry = UInt(c.robBits.W)
  val flag = Bool()
  val former = Bool()

  def sameSlot(that: IcpJournalPosition): Bool =
    entry === that.entry && flag === that.flag && former === that.former
}

class IcpJournalRedirect(c: IcpJournalParameters) extends Bundle {
  val position = new IcpJournalPosition(c)
  val flushSelf = Bool()
}

class IcpJournalDescriptor extends Bundle {
  val pc = UInt(64.W)
  val instruction = new IcpInstruction
  val source = Vec(2, UInt(8.W))
  val sourceValid = Vec(2, Bool())
  val logicalDestination = UInt(5.W)
  val destination = UInt(8.W)
  val destinationWrite = Bool()
  val move = Bool()
  val compressed = Bool()
  val needPair = Bool()
}

class IcpJournalRename(c: IcpJournalParameters) extends Bundle {
  val position = new IcpJournalPosition(c)
  val slotMask = UInt(8.W)
  val first = Bool()
  val last = Bool()
  val fusionHead = Bool()
  val descriptor = new IcpJournalDescriptor
}

class IcpJournalCommit(c: IcpJournalParameters) extends Bundle {
  val position = new IcpJournalPosition(c)
  val paired = Bool()
  val architecturalCount = UInt(4.W)
}

class IcpJournalExecute(c: IcpJournalParameters) extends Bundle {
  val identity = new IcpJournalIdentity(c)
  val value = Vec(2, UInt(64.W))
}

class IcpJournalDirectory(c: IcpJournalParameters) extends Bundle {
  val valid = Bool()
  val flag = Bool()
  val first = new IcpJournalIdentity(c)
  val count = UInt(4.W)
  val gaps = UInt(9.W)
}

class IcpJournalValue(c: IcpJournalParameters) extends Bundle {
  val valid = Bool()
  val identity = new IcpJournalIdentity(c)
  val data = UInt(128.W)
}

class IcpJournalRead(c: IcpJournalParameters) extends Bundle {
  val identity = new IcpJournalIdentity(c)
  val gap = Bool()
  val destination = UInt(3.W)
  val needPair = Bool()
  val mode = UInt(2.W)
  val value = UInt(128.W)
  val context = UInt(8.W)
}

class IcpJournalSnapshot extends Bundle {
  val descriptor = new IcpJournalDescriptor
  val value = Vec(2, UInt(64.W))
  val pairValid = Bool()
  val gap = Bool()
  val context = UInt(8.W)
}

class IcpJournalCoreIO(c: IcpJournalParameters) extends Bundle {
  val begin = Input(Vec(c.executePorts, Valid(new IcpJournalIdentity(c))))
  val execute = Input(Vec(c.executePorts, Valid(new IcpJournalExecute(c))))
  val probe = Output(new IcpJournalProbe(c))
  val collisionMask = Input(UInt(8.W))
  val enable = Input(Bool())
  val context = Input(UInt(8.W))
  val contextFlush = Input(Bool())
  val learningReady = Output(Bool())
  val retire = Decoupled(new IcpRetireGroup)
}

/** Observes rename, execution and architectural retirement without backpressuring the core. */
class IcpJournal(c: IcpJournalParameters = IcpJournalParameters()) extends Module {
  val io = IO(new Bundle {
    val rename = Input(Vec(8, Valid(new IcpJournalRename(c))))
    val assigned = Output(Vec(8, Valid(new IcpJournalIdentity(c))))
    val commit = Input(Vec(8, Valid(new IcpJournalCommit(c))))
    val begin = Input(Vec(c.executePorts, Valid(new IcpJournalIdentity(c))))
    val execute = Input(Vec(c.executePorts, Valid(new IcpJournalExecute(c))))
    val redirect = Input(Valid(new IcpJournalRedirect(c)))
    val collisionMask = Input(UInt(8.W))
    val tail = Output(UInt(c.indexBits.W))
    val nextGeneration = Output(UInt(c.generationBits.W))
    val enable = Input(Bool())
    val context = Input(UInt(8.W))
    val contextFlush = Input(Bool())
    val learningReady = Output(Bool())
    val retire = Decoupled(new IcpRetireGroup)
    val live = Output(UInt(c.countBits.W))
    val held = Output(UInt(c.countBits.W))
    val queued = Output(UInt(4.W))
    val returning = Output(UInt(4.W))
    val allocated = Output(UInt(64.W))
    val delivered = Output(UInt(64.W))
    val droppedInstructions = Output(UInt(64.W))
    val droppedValues = Output(UInt(64.W))
    val lateExecutions = Output(UInt(64.W))
    val integrityErrors = Output(UInt(64.W))
  })

  def indexAfter(base: UInt, distance: UInt): UInt = (base + distance)(c.indexBits - 1, 0)
  def inRange(index: UInt, base: UInt, length: UInt): Bool =
    (index - base)(c.indexBits - 1, 0) < length
  def sameIdentity(left: IcpJournalIdentity, right: IcpJournalIdentity): Bool =
    left.index === right.index && left.generation === right.generation

  val clear = io.contextFlush || !io.enable
  val armed = RegInit(false.B)
  io.learningReady := armed && io.enable && !clear
  val head = RegInit(0.U(c.indexBits.W))
  val tail = RegInit(0.U(c.indexBits.W))
  val nextGeneration = RegInit(0.U(c.generationBits.W))
  val liveCount = RegInit(0.U(c.countBits.W))
  val holdCount = RegInit(0.U(c.countBits.W))
  val committedPending = RegInit(0.U(c.countBits.W))
  val gapBefore = Reg(UInt(c.entries.W))
  val freshCount = RegInit(0.U(7.W))
  val directCount = RegInit(0.U(4.W))
  val live = RegInit(VecInit(Seq.fill(c.entries)(false.B)))
  val generation = Reg(Vec(c.entries, UInt(c.generationBits.W)))
  val needPair = Reg(Vec(c.entries, Bool()))
  val valueValid = RegInit(VecInit(Seq.fill(c.entries)(false.B)))
  val directory = RegInit(0.U.asTypeOf(Vec(c.robEntries * 2, new IcpJournalDirectory(c))))
  val descriptors = Seq.fill(8)(SyncReadMem(c.entries / 8, UInt(128.W)))
  val values = Seq.fill(8)(SyncReadMem(c.entries / 8, UInt(128.W)))
  val writes = RegInit(0.U.asTypeOf(Vec(8, Vec(2, new IcpJournalValue(c)))))

  val snapshots = Reg(Vec(8, new IcpJournalSnapshot))
  val queueHead = RegInit(0.U(3.W))
  val queueCount = RegInit(0.U(4.W))
  val readCount = RegInit(0.U(4.W))
  val reads = Reg(Vec(8, new IcpJournalRead(c)))
  val locked = RegInit(false.B)
  val lockedCount = Reg(UInt(4.W))
  val pendingGap = RegInit(false.B)
  val mapped = RegInit(VecInit(Seq.fill(32)(false.B)))
  val mapping = Reg(Vec(32, UInt(8.W)))

  val allocated = RegInit(0.U(64.W))
  val delivered = RegInit(0.U(64.W))
  val droppedInstructions = RegInit(0.U(64.W))
  val droppedValues = RegInit(0.U(64.W))
  val lateExecutions = RegInit(0.U(64.W))
  val integrityErrors = RegInit(0.U(64.W))
  io.tail := tail
  io.nextGeneration := nextGeneration
  io.live := liveCount
  io.held := holdCount
  io.queued := queueCount
  io.returning := readCount
  io.allocated := allocated
  io.delivered := delivered
  io.droppedInstructions := droppedInstructions
  io.droppedValues := droppedValues
  io.lateExecutions := lateExecutions
  io.integrityErrors := integrityErrors

  // C2 uses a committed shadow map. Later C1 returns cannot enlarge a stalled group.
  val offeredCount = Mux(locked, lockedCount, queueCount)
  io.retire.valid := queueCount.orR && !clear
  io.retire.bits := 0.U.asTypeOf(io.retire.bits)
  io.retire.bits.context := Mux(io.retire.valid, snapshots(queueHead).context, io.context)
  var previousMapped = mapped
  var previousMapping = mapping
  for (lane <- 0 until 8) {
    val active = io.retire.valid && lane.U < offeredCount
    val snapshot = snapshots((queueHead + lane.U)(2, 0))
    val descriptor = snapshot.descriptor
    val beforeMapped = WireInit(previousMapped)
    val afterMapped = WireInit(beforeMapped)
    val afterMapping = WireInit(previousMapping)
    when(active && snapshot.gap) { beforeMapped := VecInit(Seq.fill(32)(false.B)) }
    val destinationWrite = active && descriptor.destinationWrite && descriptor.logicalDestination.orR
    val oldKnown = beforeMapped(descriptor.logicalDestination)
    val oldPhysical = previousMapping(descriptor.logicalDestination)
    when(destinationWrite) {
      afterMapped(descriptor.logicalDestination) := true.B
      afterMapping(descriptor.logicalDestination) := descriptor.destination
    }
    afterMapped(0) := false.B
    val hasAlias = (1 until 32).map(index => afterMapped(index) && afterMapping(index) === oldPhysical).reduce(_ || _)
    val record = io.retire.bits.records(lane)
    when(active) {
      record.valid := true.B
      record.pc := descriptor.pc
      record.instruction := descriptor.instruction
      record.source := descriptor.source
      record.sourceValid := descriptor.sourceValid
      record.value := snapshot.value
      record.valueValid := VecInit(Seq.fill(2)(descriptor.needPair && snapshot.pairValid))
      record.destination := Mux(destinationWrite, descriptor.destination, 0.U)
      record.destinationValid := destinationWrite && descriptor.destination.orR
      record.released := Mux(destinationWrite && oldKnown && oldPhysical.orR && !hasAlias, oldPhysical, 0.U)
      record.releasedValid := destinationWrite && oldKnown && oldPhysical.orR && !hasAlias
      record.move := descriptor.move
      record.gap := snapshot.gap
    }
    previousMapped = afterMapped
    previousMapping = afterMapping
  }
  val dequeued = Mux(io.retire.fire, offeredCount, 0.U)
  when(io.retire.fire) {
    mapped := previousMapped
    mapping := previousMapping
    queueHead := queueHead + offeredCount
    locked := false.B
    delivered := delivered + offeredCount
  }.elsewhen(io.retire.valid && !locked) {
    locked := true.B
    lockedCount := offeredCount
  }

  // C0 expands committed slots and drains retained records before newly committed records.
  val commitActive = io.enable && armed && !clear && !io.redirect.valid
  val slotActive = Wire(Vec(16, Bool()))
  val slotMatches = Wire(Vec(16, Bool()))
  val slotDirectory = Wire(Vec(16, new IcpJournalDirectory(c)))
  val slotAddress = Wire(Vec(16, UInt(log2Ceil(c.robEntries * 2).W)))
  val prefixes = Wire(Vec(17, UInt(c.countBits.W)))
  prefixes(0) := 0.U
  for (slot <- 0 until 16) {
    val commit = io.commit(slot / 2)
    slotAddress(slot) := Cat(commit.bits.position.entry, (slot % 2).U(1.W))
    slotActive(slot) := commitActive && commit.valid && (if (slot % 2 == 0) true.B else commit.bits.paired)
    slotDirectory(slot) := directory(slotAddress(slot))
    slotMatches(slot) := slotActive(slot) && slotDirectory(slot).valid &&
      slotDirectory(slot).flag === commit.bits.position.flag
    prefixes(slot + 1) := prefixes(slot) + Mux(slotMatches(slot), slotDirectory(slot).count, 0.U)
  }
  val committedCount = prefixes(16)
  val credit = 8.U(6.W) - queueCount - readCount + dequeued
  val pendingReadCount = Mux(committedPending > credit, credit, committedPending)
  val directCredit = credit - pendingReadCount
  val directReadCount = Mux(committedCount > directCredit, directCredit, committedCount)
  val selectedCount = (pendingReadCount + directReadCount)(3, 0)
  val readBase = indexAfter(head, 0.U - committedPending)
  val positionErrors = (0 until 16).map { slot =>
    slotMatches(slot) && slotDirectory(slot).count.orR &&
      slotDirectory(slot).first.index =/= indexAfter(head, prefixes(slot))
  }

  val killed = Wire(Vec(c.robEntries * 2, Bool()))
  for (slot <- 0 until c.robEntries * 2) {
    val entry = (slot / 2).U(c.robBits.W)
    val former = (slot % 2 == 0).B
    val position = io.redirect.bits.position
    val sameEntry = directory(slot).flag === position.flag && entry === position.entry
    val afterEntry = (directory(slot).flag ^ position.flag) ^ (entry > position.entry)
    val afterSlot = afterEntry || (sameEntry && !former && position.former)
    val sameSlot = sameEntry && former === position.former
    killed(slot) := directory(slot).valid && io.redirect.valid &&
      (afterSlot || (sameSlot && io.redirect.bits.flushSelf)) && !clear
  }
  val killedCount = (0 until c.robEntries * 2).foldLeft(0.U(c.countBits.W)) { (sum, slot) =>
    sum + Mux(killed(slot), directory(slot).count, 0.U)
  }
  val recover = !clear && armed &&
    (positionErrors.reduce(_ || _) || committedCount +& killedCount > liveCount)
  val readSize = Mux(recover, 0.U, selectedCount)
  val maximumCommit = 64
  val slotGaps = (0 until 16).map { slot =>
    val saved = VecInit((0 to 8).map(index => index.U <= slotDirectory(slot).count &&
      slotDirectory(slot).gaps(index))).asUInt
    val local = Mux(slotMatches(slot), saved, Mux(slotActive(slot), 1.U, 0.U))
    (local.pad(maximumCommit + 1) << prefixes(slot).pad(7)(6, 0))(maximumCommit, 0)
  }
  val commitGaps = slotGaps.foldLeft(Cat(0.U(maximumCommit.W), pendingGap))(_ | _)
  val anyCommit = slotActive.asUInt.orR
  when(anyCommit) {
    pendingGap := commitGaps(committedCount.pad(7)(6, 0))
    val architecturalCount = io.commit.map(commit => Mux(commit.valid, commit.bits.architecturalCount, 0.U))
      .foldLeft(0.U(8.W))(_ + _)
    assert(architecturalCount >= committedCount)
    assert(committedCount <= maximumCommit.U)
    droppedInstructions := droppedInstructions + architecturalCount - committedCount
  }
  def rotateFromHead(bits: UInt): UInt = {
    val bitmap = bits.pad(c.entries)(c.entries - 1, 0)
    (Cat(bitmap, bitmap) << head)(2 * c.entries - 1, c.entries)
  }
  val deferredMask = rotateFromHead(VecInit((0 until maximumCommit).map(rank =>
    rank.U >= directReadCount && rank.U < committedCount)).asUInt)
  val deferredGaps = rotateFromHead(commitGaps(maximumCommit - 1, 0))
  when(!clear && !recover && committedCount > directReadCount) {
    gapBefore := (gapBefore & ~deferredMask) | (deferredGaps & deferredMask)
  }

  val retiring = Wire(Vec(c.entries, Bool()))
  val reclaiming = Wire(Vec(c.entries, Bool()))
  for (index <- 0 until c.entries) {
    val commitRank = (index.U(c.indexBits.W) - head)(c.indexBits - 1, 0)
    val slots = (0 until 16).map(slot => slotMatches(slot) && prefixes(slot) <= commitRank &&
      commitRank < prefixes(slot + 1))
    when(commitRank < committedCount && !recover) {
      assert(live(index))
      assert(generation(index) === Mux1H(slots, slotDirectory.map(_.first.generation)))
    }
    retiring(index) := inRange(index.U(c.indexBits.W), readBase, readSize) && !recover
    reclaiming(index) := inRange(index.U(c.indexBits.W), indexAfter(tail, 0.U - killedCount), killedCount)
  }

  // Rename allocates a contiguous prefix. Fusion and split gaps keep their slot position.
  val free = c.entries.U(c.countBits.W) - liveCount - committedPending - holdCount
  val allocationPrefix = Wire(Vec(9, UInt(4.W)))
  val allocationStopped = Wire(Vec(9, Bool()))
  val entryConflict = Wire(Vec(8, Bool()))
  allocationPrefix(0) := 0.U
  allocationStopped(0) := false.B
  for (lane <- 0 until 8) {
    val event = io.rename(lane)
    val entry = event.bits.position.entry
    val former = directory(Cat(entry, 0.U(1.W)))
    val latter = directory(Cat(entry, 1.U(1.W)))
    val target = directory(Cat(entry, !event.bits.position.former))
    entryConflict(lane) := (former.valid && former.flag =/= event.bits.position.flag) ||
      (latter.valid && latter.flag =/= event.bits.position.flag) || target.valid
    val eligible = event.valid && event.bits.first && event.bits.last && !event.bits.fusionHead
    val unavailable = allocationPrefix(lane) >= free || io.collisionMask(allocationPrefix(lane)(2, 0))
    val allowed = io.enable && armed && !clear && !recover && !io.redirect.valid
    val assigned = allowed && eligible && !entryConflict(lane) && !allocationStopped(lane) && !unavailable
    io.assigned(lane).valid := assigned
    io.assigned(lane).bits.index := indexAfter(tail, allocationPrefix(lane))
    io.assigned(lane).bits.generation := nextGeneration
    allocationPrefix(lane + 1) := allocationPrefix(lane) + assigned
    allocationStopped(lane + 1) := allocationStopped(lane) || (allowed && eligible && unavailable)
    when(event.valid && allowed) {
      assert(event.bits.position.entry < c.robEntries.U)
      assert(event.bits.slotMask(lane))
      for (other <- 0 until 8) {
        // Split continuations retain the ROB slot while CompressUnit gives
        // each uop its own mask. Only architectural heads own directory groups.
        when(event.bits.first && io.rename(other).valid && io.rename(other).bits.first) {
          assert(event.bits.slotMask(other) === event.bits.position.sameSlot(io.rename(other).bits.position))
        }
      }
    }
  }
  val allocatedCount = allocationPrefix(8)

  for (slot <- 0 until c.robEntries * 2) {
    val committing = (0 until 16).map(index => slotMatches(index) && slotAddress(index) === slot.U).reduce(_ || _)
    when(committing || killed(slot)) { directory(slot).valid := false.B }
  }
  for (lane <- 0 until 8) {
    val event = io.rename(lane)
    val members = io.rename.map(other => other.valid && other.bits.first &&
      other.bits.position.sameSlot(event.bits.position))
    val owner = event.valid && event.bits.first && !(0 until lane).map(index => members(index)).foldLeft(false.B)(_ || _)
    val valid = owner && io.enable && armed && !clear && !recover && !io.redirect.valid && !entryConflict(lane)
    val saved = VecInit((0 until 8).map(index => members(index) && io.assigned(index).valid))
    val first = PriorityEncoder(saved)
    val gaps = Wire(Vec(9, Bool()))
    for (position <- 0 to 8) {
      gaps(position) := (0 until 8).map { index =>
        val before = PopCount(saved.take(index))
        members(index) && !io.assigned(index).valid && before === position.U
      }.reduce(_ || _)
    }
    when(valid) {
      val slot = directory(Cat(event.bits.position.entry, !event.bits.position.former))
      slot.valid := true.B
      slot.flag := event.bits.position.flag
      slot.first := io.assigned(first).bits
      slot.count := PopCount(saved)
      slot.gaps := gaps.asUInt
    }
  }

  def acceptsExecution(identity: IcpJournalIdentity): Bool = {
    val index = identity.index
    val pending = inRange(index, readBase, committedPending)
    val fresh = inRange(index, indexAfter(head, 0.U - freshCount), freshCount)
    val current = live(index) && generation(index) === identity.generation && needPair(index) &&
      (!pending || fresh) && !reclaiming(index)
    val directReturn = (0 until 8).map(rank => rank.U < readCount &&
      rank.U >= readCount - directCount && reads(rank).needPair &&
      sameIdentity(reads(rank).identity, identity)).reduce(_ || _)
    !clear && !recover && (current || directReturn)
  }
  val acceptedBegins = VecInit(io.begin.map(event => event.valid && acceptsExecution(event.bits)))
  val acceptedExecutions = VecInit(io.execute.map(event => event.valid && acceptsExecution(event.bits.identity)))
  val nextValueValid = WireInit(valueValid)
  val executeLive = Wire(Vec(c.executePorts, Bool()))
  for (port <- 0 until c.executePorts) {
    val event = io.execute(port)
    val index = event.bits.identity.index
    executeLive(port) := acceptedExecutions(port) && live(index) && generation(index) === event.bits.identity.generation &&
      needPair(index) && !retiring(index) && !reclaiming(index) && !clear && !recover
  }
  def begins(identity: IcpJournalIdentity): Bool =
    io.begin.zipWithIndex.map { case (event, port) =>
      acceptedBegins(port) && sameIdentity(event.bits, identity)
    }.reduce(_ || _)
  def executions(identity: IcpJournalIdentity): Vec[Bool] = VecInit(io.execute.zipWithIndex.map { case (event, port) =>
    acceptedExecutions(port) && sameIdentity(event.bits.identity, identity)
  })
  def newestValue(matches: Vec[Bool]): UInt = {
    val selected = PriorityEncoder(Reverse(matches.asUInt))
    VecInit(io.execute.map(_.bits.value.asUInt).reverse)(selected)
  }

  val c0 = Wire(Vec(8, new IcpJournalRead(c)))
  for (rank <- 0 until 8) {
    val index = indexAfter(readBase, rank.U)
    c0(rank) := 0.U.asTypeOf(c0(rank))
    c0(rank).identity.index := index
    c0(rank).identity.generation := generation(index)
    c0(rank).gap := Mux(rank.U < pendingReadCount, gapBefore(index),
      commitGaps((rank.U - pendingReadCount).pad(7)(6, 0)))
    c0(rank).destination := (queueHead + queueCount + readCount + rank.U)(2, 0)
    c0(rank).needPair := needPair(index)
    c0(rank).context := io.context
    val execution = executions(c0(rank).identity)
    val queuedWrites = writes(index(2, 0))
    val queuedMatches = VecInit(queuedWrites.map(value => value.valid && sameIdentity(value.identity, c0(rank).identity)))
    when(needPair(index) && !begins(c0(rank).identity)) {
      when(execution.asUInt.orR) {
        c0(rank).mode := 1.U
        c0(rank).value := newestValue(execution)
      }.elsewhen(queuedMatches.asUInt.orR) {
        c0(rank).mode := 1.U
        c0(rank).value := Mux1H(queuedMatches, queuedWrites.map(_.data))
      }.elsewhen(valueValid(index)) {
        c0(rank).mode := 2.U
      }
    }
    when(rank.U < readSize) {
      assert(live(index))
      assert(generation(index) === c0(rank).identity.generation)
    }
    reads(rank) := c0(rank)
  }

  val descriptorReturn = Wire(Vec(8, UInt(128.W)))
  val valueReturn = Wire(Vec(8, UInt(128.W)))
  val droppedPerBank = Wire(Vec(8, UInt(4.W)))
  val bankWrite = Wire(Vec(8, Valid(new IcpJournalIdentity(c))))
  for (bank <- 0 until 8) {
    val readHits = (0 until 8).map(rank => rank.U < readSize && c0(rank).identity.index(2, 0) === bank.U)
    val readAddress = Mux1H(readHits, c0.map(_.identity.index(c.indexBits - 1, 3)))
    val valueRead = (0 until 8).map(rank => readHits(rank) && c0(rank).mode === 2.U).reduce(_ || _)
    descriptorReturn(bank) := descriptors(bank).read(readAddress, readHits.reduce(_ || _) && !clear)
    valueReturn(bank) := values(bank).read(readAddress, valueRead && !clear)
    val allocationHits = io.assigned.map(event => event.valid && event.bits.index(2, 0) === bank.U)
    val allocationAddress = Mux1H(allocationHits, io.assigned.map(_.bits.index(c.indexBits - 1, 3)))
    when(allocationHits.reduce(_ || _)) {
      assert(!(readHits.reduce(_ || _) && allocationAddress === readAddress))
      descriptors(bank).write(allocationAddress, Mux1H(allocationHits, io.rename.map(_.bits.descriptor.asUInt.pad(128))))
    }

    // Superseded, retired and rolled-back values leave the two-entry bank queue first.
    val candidates = Wire(Vec(2 + c.executePorts, new IcpJournalValue(c)))
    for (position <- 0 until 2) {
      val old = writes(bank)(position)
      val index = old.identity.index
      candidates(position) := old
      candidates(position).valid := old.valid && live(index) && generation(index) === old.identity.generation &&
        !retiring(index) && !reclaiming(index) && !begins(old.identity) && !executions(old.identity).asUInt.orR &&
        !clear && !recover
    }
    for (port <- 0 until c.executePorts) {
      val event = io.execute(port)
      val superseded = ((port + 1) until c.executePorts).map(other =>
        acceptedExecutions(other) && sameIdentity(io.execute(other).bits.identity, event.bits.identity)
      ).foldLeft(false.B)(_ || _)
      val candidate = candidates(2 + port)
      candidate.identity := event.bits.identity
      candidate.data := event.bits.value.asUInt
      candidate.valid := executeLive(port) && event.bits.identity.index(2, 0) === bank.U &&
        !begins(event.bits.identity) && !superseded
    }
    val any = candidates.map(_.valid).reduce(_ || _)
    val oldest = PriorityEncoder(VecInit(candidates.map(_.valid)))
    val writeAddress = candidates(oldest).identity.index(c.indexBits - 1, 3)
    val writeAllowed = any && !(valueRead && readAddress === writeAddress)
    bankWrite(bank).valid := writeAllowed
    bankWrite(bank).bits := candidates(oldest).identity
    when(any) { assert(writeAllowed) }
    when(writeAllowed) {
      values(bank).write(writeAddress, candidates(oldest).data)
    }
    for (position <- 0 until 2) {
      val matches = candidates.indices.map(index => candidates(index).valid &&
        PopCount(candidates.take(index).map(_.valid)) === position.U(2.W) + writeAllowed)
      writes(bank)(position) := Mux1H(matches, candidates)
      writes(bank)(position).valid := matches.reduce(_ || _)
    }
    val candidateCount = PopCount(candidates.map(_.valid))
    droppedPerBank(bank) := Mux(candidateCount > 2.U + writeAllowed,
      candidateCount - 2.U - writeAllowed, 0.U)
  }

  // Invalidations dominate obsolete RAM values. The chosen current bank write is restored below.
  for (index <- 0 until c.entries) {
    val begin = io.begin.zipWithIndex.map { case (event, port) => acceptedBegins(port) &&
      event.bits.index === index.U && event.bits.generation === generation(index)
    }.reduce(_ || _)
    val execute = io.execute.zipWithIndex.map { case (event, port) => acceptedExecutions(port) &&
      event.bits.identity.index === index.U && event.bits.identity.generation === generation(index)
    }.reduce(_ || _)
    when(retiring(index) || reclaiming(index) || begin || execute) {
      nextValueValid(index) := false.B
    }
    when(retiring(index) || reclaiming(index)) { live(index) := false.B }
  }
  // Restore validity for the current identity actually selected by each bank's write port.
  for (bank <- 0 until 8) {
    when(bankWrite(bank).valid) {
      nextValueValid(bankWrite(bank).bits.index) := true.B
    }
  }

  for (lane <- 0 until 8) {
    when(io.assigned(lane).valid) {
      val identity = io.assigned(lane).bits
      live(identity.index) := true.B
      generation(identity.index) := identity.generation
      needPair(identity.index) := io.rename(lane).bits.descriptor.needPair
      nextValueValid(identity.index) := false.B
    }
  }
  valueValid := nextValueValid

  // C1 snapshots SRAM returns and the newest matching execution, then releases read protection.
  for (rank <- 0 until 8) {
    val token = reads(rank)
    val execution = executions(token.identity)
    val bank = token.identity.index(2, 0)
    val cancelled = begins(token.identity)
    val data = Mux(execution.asUInt.orR, newestValue(execution),
      Mux(token.mode === 1.U, token.value, valueReturn(bank)))
    when(rank.U < readCount && !clear) {
      val snapshot = snapshots(token.destination)
      snapshot.descriptor := descriptorReturn(bank).asTypeOf(new IcpJournalDescriptor)
      val pairValid = token.needPair && !cancelled && (execution.asUInt.orR || token.mode.orR)
      snapshot.value := Mux(pairValid, data, 0.U).asTypeOf(Vec(2, UInt(64.W)))
      snapshot.pairValid := pairValid
      snapshot.gap := token.gap
      snapshot.context := token.context
    }
  }
  val late = io.execute.indices.map(port => io.execute(port).valid && !acceptedExecutions(port))
  lateExecutions := lateExecutions + PopCount(late)
  droppedValues := droppedValues + droppedPerBank.foldLeft(0.U(8.W))(_ + _)
  queueCount := queueCount + readCount - dequeued
  readCount := readSize
  holdCount := readSize
  committedPending := committedPending + committedCount - readSize
  freshCount := committedCount - directReadCount
  directCount := directReadCount
  head := indexAfter(head, committedCount)
  tail := indexAfter(indexAfter(tail, 0.U - killedCount), allocatedCount)
  liveCount := liveCount + allocatedCount - committedCount - killedCount
  when(allocatedCount.orR) {
    allocated := allocated + allocatedCount
    nextGeneration := nextGeneration + 1.U
  }
  when(io.enable && io.commit.map(_.valid).reduce(_ || _) && !io.redirect.valid) { armed := true.B }

  when(recover) {
    integrityErrors := integrityErrors + 1.U
    head := 0.U
    tail := 0.U
    liveCount := 0.U
    committedPending := 0.U
    freshCount := 0.U
    directCount := 0.U
    live := VecInit(Seq.fill(c.entries)(false.B))
    valueValid := VecInit(Seq.fill(c.entries)(false.B))
    directory := 0.U.asTypeOf(directory)
    writes := 0.U.asTypeOf(writes)
    pendingGap := true.B
  }
  when(clear) {
    armed := false.B
    head := 0.U
    tail := 0.U
    liveCount := 0.U
    holdCount := 0.U
    committedPending := 0.U
    freshCount := 0.U
    directCount := 0.U
    live := VecInit(Seq.fill(c.entries)(false.B))
    valueValid := VecInit(Seq.fill(c.entries)(false.B))
    directory := 0.U.asTypeOf(directory)
    writes := 0.U.asTypeOf(writes)
    queueHead := 0.U
    queueCount := 0.U
    readCount := 0.U
    locked := false.B
    pendingGap := false.B
    mapped := VecInit(Seq.fill(32)(false.B))
  }

  val directoryCount = directory.foldLeft(0.U(c.countBits.W)) { (sum, slot) =>
    sum + Mux(slot.valid, slot.count, 0.U)
  }
  when(!clear) {
    assert(directoryCount === liveCount)
    assert(tail === indexAfter(head, liveCount))
    assert((liveCount +& committedPending) +& holdCount <= c.entries.U)
    assert(PopCount(live) === liveCount +& committedPending)
    assert(holdCount === readCount)
    assert(queueCount +& readCount <= 8.U)
    assert(!locked || lockedCount <= queueCount)
    assert(!recover)
  }
}
