package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._

class IcpSourceKey extends Bundle {
  val pc = UInt(64.W)
  val operand = Bool()
}

class IcpSourceObservation extends Bundle {
  val pc = UInt(64.W)
  val context = UInt(8.W)
  val value = Vec(2, UInt(64.W))
  val valueValid = Vec(2, Bool())
}

class IcpSourceQuery extends IcpSourceKey {
  val context = UInt(8.W)
  val transaction = UInt(8.W)
  val requestId = UInt(8.W)
}

class IcpSourceResult extends Bundle {
  val context = UInt(8.W)
  val transaction = UInt(8.W)
  val requestId = UInt(8.W)
  val hit = Bool()
  val confident = Bool()
  val value = UInt(64.W)
}

class IcpSourceEntry extends IcpSourceKey {
  val valid = Bool()
  val seen = Bool()
  val confident = Bool()
  val value = UInt(64.W)
  val age = UInt(3.W)
}

/** Eight external operands, updated in retirement order before answering a new query. */
class IcpSourceTable extends Module {
  val io = IO(new Bundle {
    val allocate = Flipped(Decoupled(new IcpSourceKey))
    val observe = Input(Vec(8, Valid(new IcpSourceObservation)))
    val query = Flipped(Decoupled(new IcpSourceQuery))
    val result = Decoupled(new IcpSourceResult)
    val context = Input(UInt(8.W))
    val flush = Input(Bool())
  })

  val entries = RegInit(0.U.asTypeOf(Vec(8, new IcpSourceEntry)))
  val afterAllocate = WireInit(entries)
  val allocationHits = VecInit(entries.map(entry => entry.valid &&
    entry.pc === io.allocate.bits.pc && entry.operand === io.allocate.bits.operand))
  val invalid = VecInit(entries.map(entry => !entry.valid))
  val oldest = PriorityEncoder(VecInit(entries.map(_.age === 0.U)))
  val hit = allocationHits.asUInt.orR
  val chosen = Mux(hit, PriorityEncoder(allocationHits), Mux(invalid.asUInt.orR, PriorityEncoder(invalid), oldest))
  io.allocate.ready := !io.flush
  when(io.allocate.fire) {
    for (index <- 0 until 8) {
      when(index.U === chosen) {
        afterAllocate(index).pc := io.allocate.bits.pc
        afterAllocate(index).operand := io.allocate.bits.operand
        afterAllocate(index).valid := true.B
        afterAllocate(index).age := 7.U
        when(!hit) {
          afterAllocate(index).seen := false.B
          afterAllocate(index).confident := false.B
          afterAllocate(index).value := 0.U
        }
      }.elsewhen(entries(index).valid && entries(index).age > Mux(hit, entries(chosen).age, 0.U)) {
        afterAllocate(index).age := entries(index).age - 1.U
      }
    }
  }

  var previous = afterAllocate
  for (lane <- 0 until 8; operand <- 0 until 2) {
    val next = WireInit(previous)
    val observation = io.observe(lane)
    val matches = VecInit(previous.map(entry => entry.valid &&
      entry.pc === observation.bits.pc && entry.operand === (operand == 1).B))
    val observedIndex = PriorityEncoder(matches)
    when(observation.valid && observation.bits.context === io.context && !io.flush && matches.asUInt.orR) {
      for (index <- 0 until 8) {
        when(index.U === observedIndex) {
          next(index).seen := observation.bits.valueValid(operand)
          next(index).confident := observation.bits.valueValid(operand) && previous(index).seen &&
            previous(index).value === observation.bits.value(operand)
          when(observation.bits.valueValid(operand)) {
            next(index).value := observation.bits.value(operand)
            next(index).age := 7.U
          }
        }.elsewhen(observation.bits.valueValid(operand) && previous(index).valid &&
          previous(index).age > previous(observedIndex).age) {
          next(index).age := previous(index).age - 1.U
        }
      }
    }
    previous = next
  }
  entries := Mux(io.flush, 0.U.asTypeOf(entries), previous)

  val responseValid = RegInit(false.B)
  val response = Reg(new IcpSourceResult)
  val queryHits = VecInit(previous.map(entry => entry.valid &&
    entry.pc === io.query.bits.pc && entry.operand === io.query.bits.operand))
  val queryHit = queryHits.asUInt.orR && io.query.bits.context === io.context
  val value = previous(PriorityEncoder(queryHits))
  io.query.ready := (!responseValid || io.result.ready) && !io.flush
  io.result.valid := responseValid
  io.result.bits := response
  when(io.result.fire) { responseValid := false.B }
  when(io.query.fire) {
    responseValid := true.B
    response.context := io.query.bits.context
    response.transaction := io.query.bits.transaction
    response.requestId := io.query.bits.requestId
    response.hit := queryHit
    response.confident := queryHit && value.confident
    response.value := Mux(queryHit, value.value, 0.U)
  }
}
