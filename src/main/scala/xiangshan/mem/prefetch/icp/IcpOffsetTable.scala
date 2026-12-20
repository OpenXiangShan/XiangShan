package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._

object IcpOffsetOp {
  val allocate = 0.U(2.W)
  val observe = 1.U(2.W)
  val query = 2.U(2.W)
  val invalidate = 3.U(2.W)
}

class IcpOffsetRequest extends Bundle {
  val operation = UInt(2.W)
  val pc = UInt(64.W)
  val level = Bool()
  val offset = UInt(6.W)
  val lgSize = UInt(2.W)
  val resetCounts = Bool()
  val context = UInt(8.W)
  val requestId = UInt(8.W)
}

class IcpOffsetResult extends Bundle {
  val context = UInt(8.W)
  val requestId = UInt(8.W)
  val hit = Bool()
  val mask = UInt(64.W)
  val cancelled = Bool()
}

class IcpOffsetDirectory extends Bundle {
  val pc = UInt(64.W)
  val level = Bool()
  val valid = Bool()
  val age = UInt(5.W)
}

/** The 32 offset distributions are independent of the 32 PC graph rows. */
class IcpOffsetTable extends Module {
  val io = IO(new Bundle {
    val request = Flipped(Decoupled(new IcpOffsetRequest))
    val result = Decoupled(new IcpOffsetResult)
    val context = Input(UInt(8.W))
    val flush = Input(Bool())
  })
  val directory = RegInit(0.U.asTypeOf(Vec(32, new IcpOffsetDirectory)))
  val counts = SyncReadMem(32, Vec(64, UInt(4.W)))
  val idle :: read :: respond :: Nil = Enum(3)
  val state = RegInit(idle)
  val request = Reg(new IcpOffsetRequest)
  val selected = Reg(UInt(5.W))
  val wasHit = Reg(Bool())
  val cancelled = Reg(Bool())
  val result = Reg(new IcpOffsetResult)
  val matches = VecInit(directory.map(entry => entry.valid &&
    entry.pc === io.request.bits.pc && entry.level === io.request.bits.level))
  val empty = VecInit(directory.map(entry => !entry.valid))
  val hit = matches.asUInt.orR
  val oldest = PriorityEncoder(VecInit(directory.map(_.age === 0.U)))
  val choice = Mux(hit, PriorityEncoder(matches), Mux(empty.asUInt.orR, PriorityEncoder(empty), oldest))
  io.request.ready := state === idle && !io.flush
  io.result.valid := state === respond
  io.result.bits := result
  val oldCounts = counts.read(choice, io.request.fire)
  when(io.request.fire) {
    request := io.request.bits
    selected := choice
    wasHit := hit
    cancelled := io.request.bits.context =/= io.context
    state := read
  }
  when(state === read) {
    result.context := request.context
    result.requestId := request.requestId
    result.hit := wasHit && !cancelled && request.context === io.context
    result.cancelled := io.flush || cancelled || request.context =/= io.context
    result.mask := 0.U
    state := respond
    when(!io.flush && !cancelled && request.context === io.context) {
      val allocate = request.operation === IcpOffsetOp.allocate
      val observe = request.operation === IcpOffsetOp.observe && wasHit
      val clear = allocate && (!wasHit || request.resetCounts)
      val updated = Wire(Vec(64, UInt(4.W)))
      val decay = oldCounts(request.offset) === 15.U
      for (offset <- 0 until 64) {
        val decayed = Mux(decay, oldCounts(offset) >> 1, oldCounts(offset))
        updated(offset) := Mux(clear, 0.U,
          decayed + (observe && request.offset === offset.U).asUInt)
      }
      when(clear || observe) { counts.write(selected, updated) }
      when(allocate || observe) {
        for (slot <- 0 until 32) {
          when(slot.U === selected) {
            directory(slot).valid := true.B
            directory(slot).pc := request.pc
            directory(slot).level := request.level
            directory(slot).age := 31.U
          }.elsewhen(directory(slot).valid &&
            directory(slot).age > Mux(wasHit, directory(selected).age, 0.U)) {
            directory(slot).age := directory(slot).age - 1.U
          }
        }
      }
      when(request.operation === IcpOffsetOp.invalidate && wasHit) {
        directory(selected).valid := false.B
      }
      when(request.operation === IcpOffsetOp.query && wasHit) {
        val total = oldCounts.reduce(_ +& _)
        val mask = VecInit((0 until 64).map { offset =>
          oldCounts(offset) * 10.U > total &&
            offset.U(7.W) +& (1.U(7.W) << request.lgSize) <= 64.U
        })
        result.mask := mask.asUInt
      }
    }
  }
  when(io.result.fire) { state := idle }
  when(io.flush) { directory.foreach(_.valid := false.B) }
}
