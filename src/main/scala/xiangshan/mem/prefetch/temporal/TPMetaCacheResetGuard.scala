package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import xscache.tpmeta.TPMetaCachePort

/** Drain the last transaction when the hart resets independently of its Cache. */
class TPMetaCacheResetGuard(port: TPMetaCachePort) extends Module {
  val io = IO(new Bundle {
    val hartReset = Input(Bool())
    val hart = port.cloneType
    val cache = Flipped(port.cloneType)
  })

  private val pending = RegInit(false.B)
  private val draining = RegInit(false.B)
  private val isolated = io.hartReset || draining

  io.cache.request.valid := io.hart.request.valid && !isolated
  io.cache.request.bits := io.hart.request.bits
  io.hart.request.ready := io.cache.request.ready && !isolated
  io.hart.result.valid := io.cache.result.valid && !isolated
  io.hart.result.bits := io.cache.result.bits
  io.cache.result.ready := io.hart.result.ready || isolated
  io.hart.eviction.zip(io.cache.eviction).foreach { case (hart, cache) =>
    hart.valid := cache.valid && !isolated
    hart.bits := cache.bits
    cache.ready := hart.ready || isolated
  }

  when(io.cache.request.fire || io.cache.result.fire) { pending := io.cache.request.fire }
  when(io.cache.result.fire) {
    draining := false.B
    assert(pending)
  }.elsewhen(io.hartReset && pending) {
    draining := true.B
  }
  when(io.cache.request.fire) { assert(!pending || io.cache.result.fire) }
}
