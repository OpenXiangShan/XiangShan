package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._

/** Four entries per observer preserve local lane order and the oldest sampled head. */
class IcpAccessQueue(widths: Seq[Int]) extends Module {
  require(widths.nonEmpty && widths.forall(width => width >= 1 && width <= 2))
  private val sources = widths.length
  private val ownerBits = log2Ceil(sources).max(1)
  val io = IO(new Bundle {
    val in = Input(MixedVec(widths.map(width => Vec(width, Valid(new IcpAccess)))))
    val out = Decoupled(new IcpAccess)
    val dropped = Output(Vec(sources, UInt(64.W)))
  })
  val entries = Reg(Vec(sources, Vec(4, new IcpAccess)))
  val count = RegInit(VecInit(Seq.fill(sources)(0.U(3.W))))
  val drops = RegInit(VecInit(Seq.fill(sources)(0.U(64.W))))
  io.dropped := drops
  val locked = RegInit(false.B)
  val owner = Reg(UInt(ownerBits.W))
  var selected = 0.U(ownerBits.W)
  var found = false.B
  for (source <- 0 until sources) {
    val earlier = (entries(source)(0).timestamp - entries(selected)(0).timestamp).asSInt < 0.S
    val choose = count(source).orR && (!found || earlier)
    selected = Mux(choose, source.U, selected)
    found = found || count(source).orR
  }
  val chosen = Mux(locked, owner, selected)
  io.out.valid := count(chosen).orR
  io.out.bits := entries(chosen)(0)
  when(io.out.valid && !io.out.ready && !locked) {
    locked := true.B
    owner := chosen
  }
  when(io.out.fire) { locked := false.B }

  for (source <- 0 until sources) {
    val pop = io.out.fire && chosen === source.U
    val remaining = count(source) - pop
    when(pop) {
      for (index <- 0 until 3) { entries(source)(index) := entries(source)(index + 1) }
    }
    var inserted = 0.U(3.W)
    val rejected = Wire(Vec(widths(source), Bool()))
    for (lane <- 0 until widths(source)) {
      val input = io.in(source)(lane)
      val position = remaining + inserted
      val accept = input.valid && position < 4.U
      when(accept) { entries(source)(position(1, 0)) := input.bits }
      rejected(lane) := input.valid && !accept
      inserted = inserted + accept
    }
    count(source) := remaining + inserted
    drops(source) := drops(source) + PopCount(rejected)
    assert(count(source) <= 4.U)
  }
}
