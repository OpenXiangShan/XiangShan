package xiangshan

import chisel3._
import chisel3.util._

class SpecMissABuffer[T <: Data](gen: T, depth: Int, earlyA: Boolean = false) extends Module {
  require(depth >= 2)

  val io = IO(new Bundle {
    val enq = Flipped(Decoupled(new Bundle {
      val data = gen.cloneType
      val speculative = Bool()
    }))
    // In-order decisions for speculative requests still in the data FIFO.
    val decision = Flipped(Valid(Bool()))
    val deq = Decoupled(gen.cloneType)
    val deq_speculative = Output(Bool())
    val pending = Output(Bool())
  })

  val head = Queue(io.enq, depth)
  val decisions = Module(new Queue(Bool(), depth, flow = true))
  decisions.io.enq.valid := io.decision.valid
  decisions.io.enq.bits := io.decision.bits
  assert(!decisions.io.enq.valid || decisions.io.enq.ready)
  val result = decisions.io.deq

  val specHead = head.valid && head.bits.speculative
  io.pending := specHead && !result.valid
  val dropHead = specHead && result.valid && !result.bits
  io.deq.valid := head.valid && !dropHead && (earlyA.B || !io.pending)
  io.deq.bits := head.bits.data
  io.deq_speculative := head.bits.speculative

  head.ready := io.deq.fire || dropHead
  result.ready := head.fire && head.bits.speculative
}
