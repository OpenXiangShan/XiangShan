package xiangshan.mem.prefetch.temporal

import xiangshan.mem.prefetch.temporal.TPPolicy._
import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.PrefetchTableRead
import xiangshan.mem.prefetch.PrefetchSRAM

private[prefetch] object TPAddress {
  val hashedPCBits = 22
  val maxRecordLength = 12
  val triggerHashBits = log2Ceil(maxRecordLength)
  def triggerHash(line: UInt): UInt = {
    val chunks = line.asBools.grouped(triggerHashBits).map(bits => VecInit(bits).asUInt.pad(triggerHashBits))
    chunks.reduce(_ ^ _)
  }

  def hashPC(pc: UInt): UInt = {
    val halfword = pc >> 1
    val folded = (halfword ^ (halfword >> hashedPCBits) ^ (halfword >> (2 * hashedPCBits))).pad(hashedPCBits)(hashedPCBits - 1, 0)
    folded ^ (folded >> 11) ^ Cat(folded(8, 0), 0.U(13.W)) ^ (folded >> 5)
  }

  def placementPC(pc: UInt): UInt = pc ^ (pc >> 7) ^ (pc >> 13)

  def metaHash(pc: UInt, trigger: UInt): UInt =
    trigger ^ (trigger >> 10) ^ (trigger >> 20) ^ (trigger >> 30) ^ (pc << 5) ^ (pc >> 6)
}

private[prefetch] class TPLine(lineBits: Int, aliasBits: Int) extends Bundle {
  val line = UInt(lineBits.W)
  val alias = UInt(aliasBits.W)
}

private[prefetch] class TPPair(lineBits: Int, aliasBits: Int) extends Bundle {
  val pc = UInt(TPAddress.hashedPCBits.W)
  val roles = UInt(roleBits.W)
  val kind = UInt(kindBits.W)
  val base = new TPLine(lineBits, aliasBits)
  val target = new TPLine(lineBits, aliasBits)
}

private[prefetch] class TPRecord(lineBits: Int, aliasBits: Int, inputPCBits: Int)
    extends Bundle {
  val pc = UInt(inputPCBits.W)
  val roles = UInt(roleBits.W)
  val kind = UInt(kindBits.W)
  val trigger = UInt(lineBits.W)
  val length = UInt(log2Ceil(TPAddress.maxRecordLength + 1).W)
  val targets = Vec(TPAddress.maxRecordLength, new TPLine(lineBits, aliasBits))
}

/** gem5 v3.4.2 Recorder. One synchronous row access at a time, with one completed record held for Meta. */
private[prefetch] class TPRecorder(sets: Int, lineBits: Int, aliasBits: Int)
    extends Module {
  import TPAddress._

  require(sets >= 2 && isPow2(sets))
  private val setBits = log2Ceil(sets)
  require(setBits < hashedPCBits)
  private val tagBits = hashedPCBits - setBits

  val io = IO(new Bundle {
    val pair = Flipped(Decoupled(new TPPair(lineBits, aliasBits)))
    val probeSet = Input(UInt(setBits.W))
    val partialTriggers = Output(Vec(2, Valid(UInt(triggerHashBits.W))))
    val committedPair = Valid(UInt(hashedPCBits.W))
    val record = Decoupled(new TPRecord(lineBits, aliasBits, hashedPCBits))
  })

  private val rows = Module(new PrefetchSRAM(new TPRecord(lineBits, aliasBits, tagBits),
    set = sets, way = 2))
  private val valid = RegInit(VecInit(Seq.fill(sets)(0.U(2.W))))
  // Compact copies track only possible trigger addresses; the payload and
  // replacement policy still use the SRAM row. Hash collisions only stall.
  private val triggerTags = Reg(Vec(sets, Vec(2, UInt(triggerHashBits.W))))
  for (way <- 0 until 2) {
    io.partialTriggers(way).valid := valid(io.probeSet)(way)
    io.partialTriggers(way).bits := triggerTags(io.probeSet)(way)
  }
  private val victim = RegInit(VecInit(Seq.fill(sets)(false.B)))

  private val readPipe = Module(new PrefetchTableRead(setBits,
    Vec(2, new TPRecord(lineBits, aliasBits, tagBits))))
  private val s1_valid = readPipe.io.result.valid
  private val s0_pair = RegEnable(io.pair.bits, io.pair.fire)
  private val s1_pair = RegEnable(s0_pair, readPipe.io.advance)
  private val s2_nextValid = Wire(Bool())
  private val s2_valid = RegNext(s2_nextValid, false.B)
  private val s2_ready = !s2_valid || io.record.ready
  private val set = s1_pair.pc(setBits - 1, 0)
  private val tag = s1_pair.pc(hashedPCBits - 1, setBits)

  rows.io.r(readPipe.io.port.valid, readPipe.io.port.bits)
  readPipe.io.port.ready := rows.io.r.req.ready
  readPipe.io.raw := rows.io.r.resp.data
  private val read = readPipe.io.result.bits
  io.record.valid := s2_valid

  private val hits = VecInit((0 until 2).map { way =>
    valid(set)(way) && read(way).pc === tag
  })
  private val hit = hits.asUInt.orR
  private val way = Mux(hit, hits(1), valid(set)(0) && (!valid(set)(1) || victim(set)))
  private val previousRecord = Mux(way, read(1), read(0))

  private val addBase = !(0 until maxRecordLength).map { i =>
    i.U < previousRecord.length && previousRecord.targets(i).line === s1_pair.base.line
  }.reduce(_ || _)
  private val addTarget = !(0 until maxRecordLength).map { i =>
    i.U < previousRecord.length && previousRecord.targets(i).line === s1_pair.target.line
  }.reduce(_ || _)
  private val appendBase = addBase && previousRecord.length < maxRecordLength.U
  private val afterBase = previousRecord.length + appendBase
  private val appendTarget = addTarget && afterBase < maxRecordLength.U
  private val full = afterBase + appendTarget === maxRecordLength.U
  private val carry = appendBase && !appendTarget && addTarget && previousRecord.length === (maxRecordLength - 1).U

  private val appended = WireInit(previousRecord)
  appended.roles := previousRecord.roles | s1_pair.roles
  appended.length := afterBase + appendTarget
  for (i <- 0 until maxRecordLength) {
    when(appendBase && previousRecord.length === i.U) {
      appended.targets(i) := s1_pair.base
    }
    when(appendTarget && afterBase === i.U) {
      appended.targets(i) := s1_pair.target
    }
  }

  private val start = WireDefault(0.U.asTypeOf(previousRecord))
  start.pc := tag
  start.roles := s1_pair.roles
  start.kind := s1_pair.kind
  start.trigger := s1_pair.base.line
  start.length := 1.U
  start.targets.head := s1_pair.target

  private val continuation = WireInit(start)
  continuation.roles := appended.roles
  continuation.kind := previousRecord.kind
  private val nextRecord = Mux(!hit, start, Mux(full && carry, continuation, appended))


  private val evict = !hit && valid(set)(way) && previousRecord.length >= minimumRecordLength.U
  private val complete = hit && full
  private val s1_emit = evict || complete
  private val s1_retire = s1_valid && (!s1_emit || s2_ready)
  io.committedPair.valid := s1_retire && !s1_emit
  io.committedPair.bits := s1_pair.pc
  readPipe.io.request.valid := io.pair.valid
  readPipe.io.request.bits := io.pair.bits.pc(setBits - 1, 0)
  io.pair.ready := readPipe.io.request.ready
  readPipe.io.fetch := true.B
  readPipe.io.mayWrite := true.B
  readPipe.io.result.ready := s1_retire
  readPipe.io.write := s1_retire
  s2_nextValid := (s1_retire && s1_emit) || (s2_valid && !io.record.ready)
  rows.io.w(s1_retire, nextRecord, set, UIntToOH(way, 2))
  assert(!(rows.io.r.req.fire && rows.io.w.req.fire))
  when(s1_retire) {
    assert(rows.io.w.req.ready)
    assert(PopCount(hits) <= 1.U)
    val selected = UIntToOH(way, 2)
    valid(set) := Mux(!hit || !full || carry, valid(set) | selected, valid(set) & ~selected)
    triggerTags(set)(way) := triggerHash(nextRecord.trigger)
    victim(set) := !way
  }
  private val finished = Mux(complete, appended, previousRecord)
  private val result = Wire(chiselTypeOf(io.record.bits))
  result := finished
  result.pc := Cat(finished.pc, set)
  io.record.bits := RegEnable(result, s1_retire && s1_emit)
}
