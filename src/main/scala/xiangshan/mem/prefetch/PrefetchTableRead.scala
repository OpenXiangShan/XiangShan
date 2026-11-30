package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._

/** Reserve a synchronous read return before issuing it. Only the registered
  * s1 row drives the consumer, including the SRAM writeback decision.
  */
private[prefetch] class PrefetchTableRead[T <: Data](setBits: Int, row: T) extends Module {
  val io = IO(new Bundle {
    val request = Flipped(Decoupled(UInt(setBits.W)))
    val fetch = Input(Bool())
    val mayWrite = Input(Bool())
    val port = Decoupled(UInt(setBits.W))
    val raw = Input(row.cloneType)
    val advance = Output(Bool())
    val result = Decoupled(row.cloneType)
    val resultSet = Output(UInt(setBits.W))
    val write = Input(Bool())
  })

  private val s0_nextValid = Wire(Bool())
  private val s0_valid = RegNext(s0_nextValid, false.B)
  private val s0_set = RegEnable(io.request.bits, io.request.fire)
  private val s0_mayWrite = RegEnable(io.mayWrite && io.fetch, io.request.fire)
  private val s1_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s1_ready = !s1_valid || io.result.ready
  private val s0_fire = s0_valid && s1_ready
  private val s0_ready = !s0_valid || s0_fire
  private val s1_set = RegEnable(s0_set, s0_fire)
  private val s1_mayWrite = RegEnable(s0_mayWrite, s0_fire)

  // Only issue a younger same-set read once its possible writer has retired.
  private val samePending = s0_valid && s0_mayWrite && io.request.bits === s0_set
  private val sameResult = s1_valid && s1_mayWrite && io.request.bits === s1_set &&
    (!io.result.ready || io.write)
  private val eligible = s0_ready && !(io.fetch && (samePending || sameResult))
  io.port.valid := io.request.valid && eligible && io.fetch
  io.port.bits := io.request.bits
  io.request.ready := eligible && (!io.fetch || io.port.ready)
  s0_nextValid := io.request.fire || (s0_valid && !s0_fire)
  s1_nextValid := s0_fire || (s1_valid && !io.result.ready)

  // A synchronous read can return while its destination is stalled.
  private val s0_fresh = RegNext(io.port.fire, false.B)
  private val s0_saved = RegEnable(io.raw, s0_fresh)
  private val s0_row = WireInit(s0_saved)
  when(s0_fresh) { s0_row := io.raw }
  io.result.bits := RegEnable(s0_row, s0_fire)
  io.result.valid := s1_valid
  io.resultSet := s1_set
  io.advance := s0_fire
  when(io.write) { assert(io.result.fire && s1_mayWrite) }
}
