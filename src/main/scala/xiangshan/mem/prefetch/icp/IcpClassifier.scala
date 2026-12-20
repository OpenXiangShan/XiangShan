package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._

class IcpAccess extends xscache.icp.IcpCacheAccess

class IcpCandidateUpdate extends Bundle {
  val pc = UInt(64.W)
  val level = Bool()
  val context = UInt(8.W)
  val epoch = UInt(32.W)
  val successor = Bool()
  val friendly = Bool()
  val last = Bool()
}

class IcpSample(counterBits: Int) extends Bundle {
  val valid = Bool()
  val pc = UInt(64.W)
  val hits = UInt(counterBits.W)
  val misses = UInt(counterBits.W)
  val age = UInt(2.W)
}

/** Two independently clocked event windows, each using the four-entry sample in gem5. */
class IcpClassifier(epochLength: Int = 4096, minMisses: Int = 8) extends Module {
  require(epochLength > 0 && minMisses > 0)
  private val counterBits = log2Ceil(epochLength + 1)
  val io = IO(new Bundle {
    val access = Flipped(Decoupled(new IcpAccess))
    val candidates = Decoupled(new IcpCandidateUpdate)
    val flush = Input(Bool())
    val completed = Output(Vec(2, UInt(32.W)))
  })

  val samples = RegInit(0.U.asTypeOf(Vec(2, Vec(4, new IcpSample(counterBits)))))
  val events = RegInit(VecInit(Seq.fill(2)(0.U(counterBits.W))))
  val epochs = RegInit(VecInit(Seq.fill(2)(0.U(32.W))))
  val pending = RegInit(VecInit(Seq.fill(2)(false.B)))
  val context = Reg(Vec(2, UInt(8.W)))
  val snapshot = Reg(Vec(2, Vec(4, new IcpSample(counterBits))))
  val cursor = RegInit(VecInit(Seq.fill(2)(0.U(3.W))))
  val level = io.access.bits.level.asUInt
  val old = samples(level)
  val hits = VecInit(old.map(sample => sample.valid && sample.pc === io.access.bits.pc))
  val empty = VecInit(old.map(sample => !sample.valid))
  val oldest = PriorityEncoder(VecInit(old.map(_.age === 0.U)))
  val hit = hits.asUInt.orR
  val selected = Mux(hit, PriorityEncoder(hits), Mux(empty.asUInt.orR, PriorityEncoder(empty), oldest))
  val updated = WireInit(old)

  for (slot <- 0 until 4) {
    when(slot.U === selected) {
      updated(slot).valid := true.B
      updated(slot).pc := io.access.bits.pc
      updated(slot).hits := Mux(hit, old(slot).hits, 0.U) + io.access.bits.firstBasicHit.asUInt
      updated(slot).misses := Mux(hit, old(slot).misses, 0.U) + io.access.bits.miss.asUInt
      updated(slot).age := 3.U
    }.elsewhen(old(slot).valid && old(slot).age > Mux(hit, old(selected).age, 0.U)) {
      updated(slot).age := old(slot).age - 1.U
    }
  }

  io.access.ready := !pending(level) && !io.flush
  when(io.access.fire && (io.access.bits.miss || io.access.bits.firstBasicHit)) {
    assert(!(io.access.bits.miss && io.access.bits.firstBasicHit))
    samples(level) := updated
    events(level) := events(level) + 1.U
    when(events(level) === (epochLength - 1).U) {
      snapshot(level) := updated
      samples(level) := 0.U.asTypeOf(old)
      events(level) := 0.U
      epochs(level) := epochs(level) + 1.U
      context(level) := io.access.bits.context
      pending(level) := true.B
      cursor(level) := 0.U
    }
  }

  // Emit all eligible PCs. Four samples and top=4 make separate ranking unnecessary.
  val outputActive = RegInit(false.B)
  val outputLevel = RegInit(0.U(1.W))
  when(!outputActive && pending.asUInt.orR) {
    outputActive := true.B
    outputLevel := Mux(pending(0), 0.U, 1.U)
  }
  val eligible = VecInit(snapshot(outputLevel).map { sample =>
    sample.valid && (sample.misses >= minMisses.U ||
      sample.hits * 10.U >= sample.hits +& sample.misses)
  })
  val remaining = eligible.asUInt & ("b1111".U << cursor(outputLevel))(3, 0)
  val outputSlot = PriorityEncoder(remaining)
  val selectedSample = snapshot(outputLevel)(outputSlot)
  val more = (remaining & ~(1.U(4.W) << outputSlot)).orR
  io.candidates.valid := outputActive && !io.flush
  io.candidates.bits.pc := Mux(remaining.orR, selectedSample.pc, 0.U)
  io.candidates.bits.level := outputLevel.asBool
  io.candidates.bits.context := context(outputLevel)
  io.candidates.bits.epoch := epochs(outputLevel)
  io.candidates.bits.successor := remaining.orR && selectedSample.misses >= minMisses.U
  io.candidates.bits.friendly := remaining.orR &&
    selectedSample.hits * 10.U >= selectedSample.hits +& selectedSample.misses
  io.candidates.bits.last := !more
  io.completed := epochs
  when(io.candidates.fire) {
    cursor(outputLevel) := outputSlot +& 1.U
    when(!more) {
      pending(outputLevel) := false.B
      outputActive := false.B
    }
  }
  when(io.flush) {
    samples := 0.U.asTypeOf(samples)
    events := 0.U.asTypeOf(events)
    epochs := 0.U.asTypeOf(epochs)
    pending := 0.U.asTypeOf(pending)
    cursor := 0.U.asTypeOf(cursor)
    outputActive := false.B
  }
}
