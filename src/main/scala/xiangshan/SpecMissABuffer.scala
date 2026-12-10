package xiangshan

import chisel3._
import chisel3.util._

class SpecMissBufferedA[T <: Data](gen: T, nOwners: Int, idBits: Int) extends Bundle {
  val data = gen.cloneType
  val speculative = Bool()
  val committed = Bool()
  val owner = UInt(math.max(1, log2Ceil(nOwners)).W)
  val id = UInt(idBits.W)
}

class SpecMissABuffer[T <: Data](gen: T, depth: Int, nOwners: Int, idBits: Int) extends Module {
  require(depth >= 2)
  require(nOwners >= 1)

  val io = IO(new Bundle {
    val enq = Flipped(Decoupled(new SpecMissBufferedA(gen, nOwners, idBits)))
    val deq = Decoupled(gen.cloneType)
    // Existing head origin, used only to count actual speculative A handshakes.
    val deq_speculative = Output(Bool())
    val resolve = Input(Vec(nOwners, Valid(new Bundle {
      val id = UInt(idBits.W)
      val commit = Bool()
    })))
  })

  val entries = Reg(Vec(depth, new SpecMissBufferedA(gen, nOwners, idBits)))
  val count = RegInit(0.U(log2Ceil(depth + 1).W))
  val occupied = VecInit((0 until depth).map(i => i.U < count))
  // Compare each owner's resolution directly, without selecting it before the ID comparison.
  val resolveMatches = VecInit((0 until depth).map { i =>
    val waiting = occupied(i) && entries(i).speculative && !entries(i).committed
    VecInit((0 until nOwners).map { w =>
      waiting && entries(i).owner === w.U && io.resolve(w).valid &&
        entries(i).id === io.resolve(w).bits.id
    })
  })
  val resolved = VecInit(resolveMatches.map(_.asUInt.orR))
  val canceled = VecInit((0 until depth).map(i =>
    VecInit((0 until nOwners).map(w => resolveMatches(i)(w) && !io.resolve(w).bits.commit)).asUInt.orR))

  val headCommittedNow = VecInit((0 until nOwners).map(w =>
    resolveMatches(0)(w) && io.resolve(w).bits.commit)).asUInt.orR
  io.deq.valid := count =/= 0.U && (!entries(0).speculative || entries(0).committed || headCommittedNow)
  io.deq.bits := entries(0).data
  io.deq_speculative := entries(0).speculative
  io.enq.ready := count < depth.U

  val keep = VecInit((0 until depth).map { i =>
    occupied(i) && !canceled(i) && !((i == 0).B && io.deq.fire)
  })
  val surviving = PopCount(keep)
  // A kept entry's rank is the number of kept entries before it.
  val survivorRanks = VecInit((0 until depth).map(i => PopCount(keep.take(i))))
  val updatedEntries = Wire(Vec(depth, chiselTypeOf(entries(0))))
  updatedEntries := entries
  for (i <- 0 until depth) {
    when(resolved(i)) {
      updatedEntries(i).committed := true.B
    }
  }

  val nextEntries = Wire(Vec(depth, chiselTypeOf(entries(0))))
  nextEntries := entries
  for (i <- 0 until depth) {
    val keptHere = VecInit((0 until depth).map(j => keep(j) && survivorRanks(j) === i.U))
    when(io.enq.fire && surviving === i.U) {
      nextEntries(i) := io.enq.bits
    }.elsewhen(keptHere.asUInt.orR) {
      nextEntries(i) := Mux1H(keptHere, updatedEntries)
    }
  }
  entries := nextEntries
  count := surviving + io.enq.fire.asUInt
}
