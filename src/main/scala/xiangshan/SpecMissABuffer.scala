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
    // At T+2 the fabric returns a decision only if the T request is still queued.
    val decision = Flipped(Valid(Bool()))
    val deq = Decoupled(gen.cloneType)
    val deq_speculative = Output(Bool())
    val pending = Output(Bool())
  })

  // Bit 0 marks exactly the states that can drive A when previews are enabled.
  val empty :: ordinary :: resolving :: preview :: canceled :: committed :: Nil = Enum(6)
  val state = RegInit(VecInit(Seq.fill(depth)(empty)))
  val data = Reg(Vec(depth, gen.cloneType))
  val enqPtr = Counter(depth)
  val deqPtr = Counter(depth)
  val head = state(deqPtr.value)

  // Each bank accepts at most one request per cycle. Age all speculative slots,
  // including those behind another request, so exactly the T entry resolves at T+2.
  assert(io.decision.valid === state.map(_ === resolving).reduce(_ || _))
  for (slot <- state) {
    when(slot === preview) {
      slot := resolving
    }.elsewhen(slot === resolving && io.decision.valid) {
      slot := Mux(io.decision.bits, committed, canceled)
    }
  }

  io.enq.ready := state(enqPtr.value) === empty
  when(io.enq.fire) {
    data(enqPtr.value) := io.enq.bits.data
    state(enqPtr.value) := Mux(io.enq.bits.speculative, preview, ordinary)
    enqPtr.inc()
  }

  // With early A, only T+1 can preview. A stalled request retries from registered
  // state at T+3. Without previews, keep the original T+2 confirmed handoff.
  val resolvingHead = head === resolving && io.decision.valid
  io.pending := head === preview
  io.deq.valid := {
    if (earlyA) head(0)
    else head === ordinary || head === committed || resolvingHead && io.decision.bits
  }
  io.deq.bits := data(deqPtr.value)
  io.deq_speculative := head =/= empty && head =/= ordinary

  // A successful preview leaves no slot to resolve. Its decision goes to L2 S2.
  val dropHead = head === canceled || (resolvingHead && !io.decision.bits)
  when(io.deq.fire || dropHead) {
    state(deqPtr.value) := empty
    deqPtr.inc()
  }
}
