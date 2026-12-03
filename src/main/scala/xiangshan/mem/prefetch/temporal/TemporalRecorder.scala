package xiangshan.mem.prefetch.temporal

import xiangshan.mem.prefetch.temporal.TemporalPolicy._
import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.PrefetchSRAM

private[prefetch] object TemporalAddress {
  val PcBits = 22
  val RecordLength = 12
  private val pcHashShift = 13
  val triggerHashBits = log2Ceil(RecordLength)
  def triggerHash(line: UInt): UInt = {
    val chunks = line.asBools.grouped(triggerHashBits).map(bits => VecInit(bits).asUInt.pad(triggerHashBits))
    chunks.reduce(_ ^ _)
  }

  def pcHash(pc: UInt): UInt = {
    val halfword = pc >> 1
    val folded = (halfword ^ (halfword >> PcBits) ^ (halfword >> (2 * PcBits))).pad(PcBits)(PcBits - 1, 0)
    folded ^ (folded >> 11) ^ Cat(folded(PcBits - pcHashShift - 1, 0), 0.U(pcHashShift.W)) ^ (folded >> 5)
  }

  def placementPC(pc: UInt): UInt = pc ^ (pc >> 7) ^ (pc >> 13)

  def metaHash(pc: UInt, trigger: UInt): UInt =
    trigger ^ (trigger >> 10) ^ (trigger >> 20) ^ (trigger >> 30) ^ (pc << 5) ^ (pc >> 6)
}

private[prefetch] class TemporalLine(lineBits: Int, aliasBits: Int) extends Bundle {
  val line = UInt(lineBits.W)
  val alias = UInt(aliasBits.W)
}

private[prefetch] class TemporalPair(lineBits: Int, aliasBits: Int) extends Bundle {
  val pc = UInt(TemporalAddress.PcBits.W)
  val roles = UInt(RoleBits.W)
  val kind = UInt(KindBits.W)
  val base = new TemporalLine(lineBits, aliasBits)
  val target = new TemporalLine(lineBits, aliasBits)
}

private[prefetch] class TemporalRecord(lineBits: Int, aliasBits: Int, inputPCBits: Int)
    extends Bundle {
  val pc = UInt(inputPCBits.W)
  val roles = UInt(RoleBits.W)
  val kind = UInt(KindBits.W)
  val trigger = UInt(lineBits.W)
  val length = UInt(log2Ceil(TemporalAddress.RecordLength + 1).W)
  val targets = Vec(TemporalAddress.RecordLength, new TemporalLine(lineBits, aliasBits))
}

/** A pair reads the Recorder in s0, compares the row in s1 and commits in s2. */
private[prefetch] class TemporalRecorder(sets: Int, lineBits: Int, aliasBits: Int)
    extends Module {
  import TemporalAddress._

  require(sets >= 2 && isPow2(sets))
  private val setBits = log2Ceil(sets)
  require(setBits < PcBits)
  private val tagBits = PcBits - setBits
  private val ways = 2

  val io = IO(new Bundle {
    val pairFromTraining = Flipped(Decoupled(new TemporalPair(lineBits, aliasBits)))
    val probeSetFromEngine = Input(UInt(setBits.W))
    val partialTriggersToEngine = Output(Vec(ways, Valid(UInt(triggerHashBits.W))))
    val committedPairToEngine = Valid(UInt(PcBits.W))
    val recordToEngine = Decoupled(new TemporalRecord(lineBits, aliasBits, PcBits))
  })

  private val recorderTable = Module(new PrefetchSRAM(new TemporalRecord(lineBits, aliasBits, tagBits),
    set = sets, way = ways))
  private val valid = RegInit(VecInit(Seq.fill(sets)(0.U(ways.W))))
  private val victim = RegInit(VecInit(Seq.fill(sets)(false.B)))

  // The Engine sees compact trigger hashes for its ordering check.
  private val triggerTags = Reg(Vec(sets, Vec(ways, UInt(triggerHashBits.W))))
  for (way <- 0 until ways) {
    io.partialTriggersToEngine(way).valid := valid(io.probeSetFromEngine)(way)
    io.partialTriggersToEngine(way).bits := triggerTags(io.probeSetFromEngine)(way)
  }

  private val s1_ready = Wire(Bool())
  private val s2_ready = Wire(Bool())
  private val s0_sameSetPending = Wire(Bool())

  // s0 accepts a pair with the SRAM read. An older write takes priority.
  private val s0_pair = io.pairFromTraining.bits
  private val s0_set = s0_pair.pc(setBits - 1, 0)
  private val s0_eligible = s1_ready && !s0_sameSetPending
  private val s0_valid = io.pairFromTraining.fire

  recorderTable.io.r(io.pairFromTraining.valid && s0_eligible, s0_set)
  io.pairFromTraining.ready := s0_eligible && recorderTable.io.r.req.ready

  // s1 selects the way and checks each endpoint against the original record.
  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_advance = s1_valid && s2_ready
  private val s1_pair = RegEnable(s0_pair, s0_valid)
  private val s1_set = RegEnable(s0_set, s0_valid)
  private val s1_tag = s1_pair.pc(PcBits - 1, setBits)
  private val s1_return = RegNext(s0_valid, false.B)
  private val s1_savedRow = RegEnable(recorderTable.io.r.resp.data, s1_return && !s1_advance)
  private val s1_row = Mux(s1_return, recorderTable.io.r.resp.data, s1_savedRow)
  private val s1_hits = VecInit((0 until ways).map { way =>
    valid(s1_set)(way) && s1_row(way).pc === s1_tag
  })
  private val s1_hit = s1_hits.asUInt.orR
  private val s1_way = Mux(s1_hit, s1_hits(1), valid(s1_set)(0) && (!valid(s1_set)(1) || victim(s1_set)))
  private val s1_previousRecord = s1_row(s1_way)
  private val s1_addBase = !(0 until RecordLength).map { i =>
    i.U < s1_previousRecord.length && s1_previousRecord.targets(i).line === s1_pair.base.line
  }.reduce(_ || _)
  private val s1_addTarget = !(0 until RecordLength).map { i =>
    i.U < s1_previousRecord.length && s1_previousRecord.targets(i).line === s1_pair.target.line
  }.reduce(_ || _)
  private val s1_evict = !s1_hit && valid(s1_set)(s1_way) && s1_previousRecord.length >= MinimumRecordLength.U

  s1_ready := !s1_valid || s1_advance
  s1_nextValid := s0_valid || (s1_valid && !s1_advance)
  when(s1_advance) { assert(PopCount(s1_hits) <= 1.U) }

  // s2 appends the endpoints or starts a new record. Table state and the
  // corresponding notification commit together after the receiver is ready.
  private val s2_nextValid = Wire(Bool())
  private val s2_valid = RegNext(s2_nextValid, false.B)
  private val s2_pair = RegEnable(s1_pair, s1_advance)
  private val s2_set = RegEnable(s1_set, s1_advance)
  private val s2_way = RegEnable(s1_way, s1_advance)
  private val s2_hit = RegEnable(s1_hit, s1_advance)
  private val s2_previousRecord = RegEnable(s1_previousRecord, s1_advance)
  private val s2_addBase = RegEnable(s1_addBase, s1_advance)
  private val s2_addTarget = RegEnable(s1_addTarget, s1_advance)
  private val s2_evict = RegEnable(s1_evict, s1_advance)
  private val s2_appendBase = s2_addBase && s2_previousRecord.length < RecordLength.U
  private val s2_afterBase = s2_previousRecord.length + s2_appendBase
  private val s2_appendTarget = s2_addTarget && s2_afterBase < RecordLength.U
  private val s2_length = s2_afterBase + s2_appendTarget
  private val s2_full = s2_length === RecordLength.U
  private val s2_carry = s2_appendBase && !s2_appendTarget && s2_addTarget &&
    s2_previousRecord.length === (RecordLength - 1).U
  private val s2_appended = WireInit(s2_previousRecord)
  private val s2_start = WireDefault(0.U.asTypeOf(s2_previousRecord))
  private val s2_continuation = WireInit(s2_start)
  private val s2_complete = s2_hit && s2_full
  private val s2_emit = s2_evict || s2_complete
  private val s2_retire = s2_valid && (!s2_emit || io.recordToEngine.ready)

  s2_ready := !s2_valid || s2_retire
  s2_nextValid := s1_advance || (s2_valid && !s2_retire)
  s0_sameSetPending := (s1_valid && s1_set === s0_set) || (s2_valid && s2_set === s0_set)
  s2_appended.roles := s2_previousRecord.roles | s2_pair.roles
  s2_appended.length := s2_length
  for (i <- 0 until RecordLength) {
    when(s2_appendBase && s2_previousRecord.length === i.U) {
      s2_appended.targets(i) := s2_pair.base
    }
    when(s2_appendTarget && s2_afterBase === i.U) {
      s2_appended.targets(i) := s2_pair.target
    }
  }

  s2_start.pc := s2_pair.pc(PcBits - 1, setBits)
  s2_start.roles := s2_pair.roles
  s2_start.kind := s2_pair.kind
  s2_start.trigger := s2_pair.base.line
  s2_start.length := 1.U
  s2_start.targets.head := s2_pair.target
  s2_continuation.roles := s2_appended.roles
  s2_continuation.kind := s2_previousRecord.kind

  private val s2_nextRecord = Mux(!s2_hit, s2_start, Mux(s2_full && s2_carry, s2_continuation, s2_appended))
  private val s2_selected = UIntToOH(s2_way, ways)
  recorderTable.io.w(s2_retire, s2_nextRecord, s2_set, s2_selected)
  when(s2_retire) {
    assert(recorderTable.io.w.req.ready)
    valid(s2_set) := Mux(s2_complete && !s2_carry, valid(s2_set) & ~s2_selected, valid(s2_set) | s2_selected)
    triggerTags(s2_set)(s2_way) := triggerHash(s2_nextRecord.trigger)
    victim(s2_set) := !s2_way
  }

  private val s2_finished = Mux(s2_complete, s2_appended, s2_previousRecord)
  io.recordToEngine.valid := s2_valid && s2_emit
  io.recordToEngine.bits := s2_finished
  io.recordToEngine.bits.pc := Cat(s2_finished.pc, s2_set)
  io.committedPairToEngine.valid := s2_retire && !s2_emit
  io.committedPairToEngine.bits := s2_pair.pc
}
