package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._

class IcpReplayOrigin extends Bundle {
  val level = Bool()
  val demand = Bool()
  val context = UInt(8.W)
  val transaction = UInt(8.W)
}

class IcpReplaySeed extends Bundle {
  val edges = Vec(2, new IcpGraphEdge)
  val value = UInt(64.W)
  val origin = new IcpReplayOrigin
}

class IcpPrediction extends Bundle {
  val address = UInt(64.W)
  val pc = UInt(64.W)
  val lgSize = UInt(2.W)
  val destination = UInt(2.W)
  val origin = new IcpReplayOrigin
}

class IcpReplayEntry extends Bundle {
  val edge = new IcpGraphEdge
  val value = UInt(64.W)
  val origin = new IcpReplayOrigin
  val depth = UInt(5.W)
}

/** Two physical edge slots feed a bounded FIFO in their original slot order. */
class IcpReplay extends Module {
  val io = IO(new Bundle {
    val seed = Flipped(Decoupled(new IcpReplaySeed))
    val graph = Decoupled(new IcpGraphQuery)
    val graphResult = Flipped(Decoupled(new IcpGraphResult))
    val source = Decoupled(new IcpSourceQuery)
    val sourceResult = Flipped(Decoupled(new IcpSourceResult))
    val candidate = Decoupled(new IcpPrediction)
    val context = Input(UInt(8.W))
    val transaction = Input(UInt(8.W))
    val flush = Input(Bool())
    val dropped = Output(UInt(64.W))
    val noConfidence = Output(UInt(64.W))
  })
  val entries = Reg(Vec(64, new IcpReplayEntry))
  val head = RegInit(0.U(6.W))
  val tail = RegInit(0.U(6.W))
  val count = RegInit(0.U(7.W))
  val idle :: sendSource :: waitSource :: execute :: sendGraph :: waitGraph :: enqueue :: emit :: Nil = Enum(8)
  val state = RegInit(idle)
  val active = Reg(new IcpReplayEntry)
  val nextEdges = Reg(Vec(2, new IcpGraphEdge))
  val computedValue = Reg(UInt(64.W))
  val externalValue = Reg(UInt(64.W))
  val cancelled = RegInit(false.B)
  val requestId = RegInit(0.U(8.W))
  val dropped = RegInit(0.U(64.W))
  val noConfidence = RegInit(0.U(64.W))
  io.dropped := dropped
  io.noConfidence := noConfidence

  val pop = state === idle && count.orR && !io.flush
  when(pop) {
    active := entries(head)
    head := head + 1.U
    requestId := requestId + 1.U
    cancelled := false.B
    state := Mux(entries(head).edge.external, sendSource, execute)
  }

  io.seed.ready := state =/= enqueue && !io.flush
  val seedCurrent = io.seed.bits.origin.context === io.context &&
    io.seed.bits.origin.transaction === io.transaction
  val insertingReplay = state === enqueue
  val incomingEdges = Mux(insertingReplay, nextEdges, io.seed.bits.edges)
  val incomingValue = Mux(insertingReplay, computedValue, io.seed.bits.value)
  val incomingOrigin = Mux(insertingReplay, active.origin, io.seed.bits.origin)
  val incomingDepth = Mux(insertingReplay, active.depth + 1.U, 1.U)
  val inserting = !io.flush && Mux(insertingReplay, !cancelled, io.seed.fire && seedCurrent)
  val wanted = Wire(Vec(2, Bool()))
  val accepted = Wire(Vec(2, Bool()))
  val available = 64.U(8.W) - count + pop.asUInt
  for (slot <- 0 until 2) {
    wanted(slot) := inserting && incomingDepth < 16.U && incomingEdges(slot).valid &&
      incomingEdges(slot).level === incomingOrigin.level
  }
  accepted(0) := wanted(0) && available.orR
  accepted(1) := wanted(1) && available > accepted(0).asUInt
  for (slot <- 0 until 2) {
    when(accepted(slot)) {
      val position = if (slot == 0) tail else (tail + accepted(0).asUInt)(5, 0)
      entries(position).edge := incomingEdges(slot)
      entries(position).value := incomingValue
      entries(position).origin := incomingOrigin
      entries(position).depth := incomingDepth
    }
  }
  val acceptedCount = PopCount(accepted)
  count := count - pop.asUInt + acceptedCount
  tail := tail + acceptedCount
  dropped := dropped + (PopCount(wanted) - acceptedCount)
  when(insertingReplay) { state := idle }

  io.source.valid := state === sendSource
  io.source.bits.pc := active.edge.pc
  io.source.bits.operand := !active.edge.inputIndex
  io.source.bits.context := active.origin.context
  io.source.bits.transaction := active.origin.transaction
  io.source.bits.requestId := requestId
  io.sourceResult.ready := state === waitSource
  when(io.source.fire) { state := waitSource }
  when(io.sourceResult.fire) {
    val matching = io.sourceResult.bits.context === active.origin.context &&
      io.sourceResult.bits.transaction === active.origin.transaction &&
      io.sourceResult.bits.requestId === requestId
    assert(matching, "ICP replay external-source response identity mismatch")
    when(cancelled || io.flush) {
      state := idle
    }.elsewhen(!io.sourceResult.bits.hit || !io.sourceResult.bits.confident) {
      noConfidence := noConfidence + 1.U
      state := idle
    }.otherwise {
      externalValue := io.sourceResult.bits.value
      state := execute
    }
  }

  val alu = Module(new IcpExecute)
  alu.io.instruction := active.edge.instruction
  alu.io.value := active.value
  alu.io.inputIndex := active.edge.inputIndex
  alu.io.external := active.edge.external
  alu.io.externalValue := externalValue
  alu.io.externalConfident := true.B
  when(state === execute) {
    computedValue := alu.io.valueOut
    when(cancelled || io.flush || !alu.io.valid) { state := idle }
      .elsewhen(alu.io.isLoad) { state := emit }
      .otherwise { state := sendGraph }
  }

  io.graph.valid := state === sendGraph
  io.graph.bits.pc := active.edge.pc
  io.graph.bits.tag := 0.U
  io.graph.bits.matchTag := false.B
  io.graph.bits.level := active.origin.level
  io.graph.bits.context := active.origin.context
  io.graph.bits.transaction := active.origin.transaction
  io.graph.bits.requestId := requestId
  io.graphResult.ready := state === waitGraph
  when(io.graph.fire) { state := waitGraph }
  when(io.graphResult.fire) {
    assert(io.graphResult.bits.context === active.origin.context &&
      io.graphResult.bits.transaction === active.origin.transaction &&
      io.graphResult.bits.requestId === requestId, "ICP replay graph response identity mismatch")
    nextEdges := io.graphResult.bits.row.edges
    state := Mux(cancelled || io.flush || !io.graphResult.bits.hit, idle, enqueue)
  }

  io.candidate.valid := state === emit
  io.candidate.bits.address := computedValue
  io.candidate.bits.pc := active.edge.pc
  io.candidate.bits.lgSize := active.edge.instruction.lgSize
  io.candidate.bits.origin := active.origin
  io.candidate.bits.destination := Mux(active.origin.demand, 2.U, active.origin.level.asUInt)
  when(io.candidate.fire) { state := idle }
  when(io.flush) {
    head := 0.U
    tail := 0.U
    count := 0.U
    cancelled := true.B
  }
}
