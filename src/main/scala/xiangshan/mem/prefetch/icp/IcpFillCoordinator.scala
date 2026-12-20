package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._
import xscache.icp._

class IcpFillContext extends Bundle {
  val valid = Bool()
  val cancelled = Bool()
  val generation = UInt(8.W)
  val descriptor = new IcpFillDescriptor
  val edges = Vec(2, new IcpGraphEdge)
}

/** Eight contexts retain graph snapshots until the matching local target terminates. */
class IcpFillCoordinator extends Module {
  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(new IcpFillDescriptor))
    val graph = Decoupled(new IcpGraphQuery)
    val graphResult = Flipped(Decoupled(new IcpGraphResult))
    val offset = Decoupled(new IcpOffsetRequest)
    val offsetResult = Flipped(Decoupled(new IcpOffsetResult))
    val extract = Decoupled(new IcpExtract)
    val value = Flipped(Decoupled(new IcpExtractedValue))
    val seed = Decoupled(new IcpReplaySeed)
    val context = Input(UInt(8.W))
    val transaction = Input(UInt(8.W))
    val flush = Input(Bool())
    val querying = Output(Bool())
    val active = Output(UInt(4.W))
    val aliases = Output(UInt(64.W))
    val rejectedValues = Output(UInt(64.W))
  })

  val contexts = RegInit(0.U.asTypeOf(Vec(8, new IcpFillContext)))
  val idle :: sendGraph :: waitGraph :: sendOffset :: waitOffset :: sendExtract :: Nil = Enum(6)
  val state = RegInit(idle)
  val selected = Reg(UInt(3.W))
  val root = Reg(new IcpGraphRow)
  val extraction = Reg(new IcpExtract)
  val aliasCount = RegInit(0.U(64.W))
  val rejected = RegInit(0.U(64.W))
  io.active := PopCount(contexts.map(_.valid))
  io.querying := state =/= idle
  io.aliases := aliasCount
  io.rejectedValues := rejected

  val free = VecInit(contexts.map(entry => !entry.valid))
  val allocation = PriorityEncoder(free)
  io.descriptor.ready := state === idle && free.asUInt.orR && !io.flush
  when(io.descriptor.fire) {
    selected := allocation
    contexts(allocation).valid := true.B
    contexts(allocation).cancelled := io.descriptor.bits.cancelled ||
      io.descriptor.bits.token.context =/= io.context ||
      io.descriptor.bits.token.transaction =/= io.transaction
    contexts(allocation).generation := contexts(allocation).generation + 1.U
    contexts(allocation).descriptor := io.descriptor.bits
    contexts(allocation).edges := 0.U.asTypeOf(contexts(allocation).edges)
    state := sendGraph
  }

  val active = contexts(selected)
  val descriptor = active.descriptor
  val level = descriptor.token.source =/= 0.U
  val current = !active.cancelled && !io.flush &&
    descriptor.token.context === io.context && descriptor.token.transaction === io.transaction
  io.graph.valid := state === sendGraph
  io.graph.bits.pc := 0.U
  io.graph.bits.tag := descriptor.pcTag
  io.graph.bits.matchTag := true.B
  io.graph.bits.level := level
  io.graph.bits.context := descriptor.token.context
  io.graph.bits.transaction := descriptor.token.transaction
  io.graph.bits.requestId := selected
  io.graphResult.ready := state === waitGraph
  when(io.graph.fire) { state := waitGraph }
  when(io.graphResult.fire) {
    assert(io.graphResult.bits.context === descriptor.token.context &&
      io.graphResult.bits.transaction === descriptor.token.transaction &&
      io.graphResult.bits.requestId === selected, "ICP fill graph response identity mismatch")
    val result = io.graphResult.bits
    val usable = current && descriptor.valid && result.hit && result.row.root(level) &&
      result.row.load.op === IcpOp.load
    val demandUsable = usable && descriptor.demand && descriptor.sizeValid &&
      descriptor.lgSize === result.row.load.lgSize &&
      descriptor.offset +& (1.U(7.W) << result.row.load.lgSize) <= 64.U
    root := result.row
    contexts(selected).edges := Mux(usable, result.row.edges, 0.U.asTypeOf(result.row.edges))
    extraction := 0.U.asTypeOf(extraction)
    extraction.token := descriptor.token
    extraction.contextId := selected
    extraction.contextGeneration := active.generation
    extraction.lgSize := result.row.load.lgSize
    extraction.signed := result.row.load.signedLoad
    extraction.cancel := !current
    extraction.mask := Mux(demandUsable, UIntToOH(descriptor.offset, 64), 0.U)
    state := Mux(usable && !descriptor.demand && result.row.friendly(level), sendOffset, sendExtract)
    when(result.alias) { aliasCount := aliasCount + 1.U }
  }

  io.offset.valid := state === sendOffset
  io.offset.bits := 0.U.asTypeOf(io.offset.bits)
  io.offset.bits.operation := IcpOffsetOp.query
  io.offset.bits.pc := root.pc
  io.offset.bits.level := level
  io.offset.bits.lgSize := root.load.lgSize
  io.offset.bits.context := descriptor.token.context
  io.offset.bits.requestId := selected
  io.offsetResult.ready := state === waitOffset
  when(io.offset.fire) { state := waitOffset }
  when(io.offsetResult.fire) {
    assert(io.offsetResult.bits.context === descriptor.token.context &&
      io.offsetResult.bits.requestId === selected, "ICP fill offset response identity mismatch")
    extraction.mask := Mux(current && io.offsetResult.bits.hit && !io.offsetResult.bits.cancelled,
      io.offsetResult.bits.mask, 0.U)
    extraction.cancel := !current || io.offsetResult.bits.cancelled
    state := sendExtract
  }
  io.extract.valid := state === sendExtract
  io.extract.bits := extraction
  when(io.extract.fire) { state := idle }

  val returned = contexts(io.value.bits.contextId)
  val matching = returned.valid && returned.generation === io.value.bits.contextGeneration &&
    returned.descriptor.token.asUInt === io.value.bits.token.asUInt
  val validValue = matching && !returned.cancelled && !io.flush && !io.value.bits.cancelled &&
    io.value.bits.valueValid && io.value.bits.token.context === io.context &&
    io.value.bits.token.transaction === io.transaction
  val seeds = Module(new Queue(new IcpReplaySeed, 2))
  seeds.io.enq.valid := io.value.valid && validValue
  seeds.io.enq.bits.edges := returned.edges
  seeds.io.enq.bits.value := io.value.bits.value
  seeds.io.enq.bits.origin.level := io.value.bits.token.source =/= 0.U
  seeds.io.enq.bits.origin.demand := returned.descriptor.demand
  seeds.io.enq.bits.origin.context := io.value.bits.token.context
  seeds.io.enq.bits.origin.transaction := io.value.bits.token.transaction
  io.value.ready := !validValue || seeds.io.enq.ready
  io.seed <> seeds.io.deq
  when(io.value.fire) {
    when(!matching) { rejected := rejected + 1.U }
    when(matching && io.value.bits.last) { contexts(io.value.bits.contextId).valid := false.B }
  }
  when(io.flush) {
    contexts.foreach(entry => when(entry.valid) { entry.cancelled := true.B })
  }
}
