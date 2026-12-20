package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._
import xscache.icp._

class IcpBackendPort extends Bundle {
  val enable = Input(Bool())
  val context = Input(UInt(8.W))
  val learningFlush = Input(Bool())
  val learningReady = Output(Bool())
  val candidates = Flipped(Decoupled(new IcpCandidateUpdate))
  val install = Decoupled(new IcpInstallEdge)
  val installed = Flipped(Decoupled(new IcpInstallResult))
  val sourceAllocate = Flipped(Decoupled(new IcpSourceKey))
  val source = Flipped(Decoupled(new IcpSourceQuery))
  val sourceResult = Decoupled(new IcpSourceResult)
}

/** Memory-side learning and replay, sharing graph and offset ports by accepted transaction. */
class IcpEngine(epochLength: Int = 4096, minMisses: Int = 8) extends Module {
  val io = IO(new Bundle {
    val access = Flipped(Decoupled(new IcpAccess))
    val candidates = Decoupled(new IcpCandidateUpdate)
    val install = Flipped(Decoupled(new IcpInstallEdge))
    val installed = Decoupled(new IcpInstallResult)
    val sourceAllocate = Decoupled(new IcpSourceKey)
    val source = Decoupled(new IcpSourceQuery)
    val sourceResult = Flipped(Decoupled(new IcpSourceResult))
    val descriptor = Flipped(Decoupled(new IcpFillDescriptor))
    val extract = Decoupled(new IcpExtract)
    val value = Flipped(Decoupled(new IcpExtractedValue))
    val prediction = Decoupled(new IcpPrediction)
    val context = Input(UInt(8.W))
    val transaction = Input(UInt(8.W))
    val learningFlush = Input(Bool())
    val requestFlush = Input(Bool())
    val activeFills = Output(UInt(4.W))
    val installedEdges = Output(UInt(64.W))
    val replayDrops = Output(UInt(64.W))
  })

  val classifier = Module(new IcpClassifier(epochLength, minMisses))
  val graph = Module(new IcpGraph)
  val offsets = Module(new IcpOffsetTable)
  val fills = Module(new IcpFillCoordinator)
  val replay = Module(new IcpReplay)
  val flushRequests = io.learningFlush || io.requestFlush
  classifier.io.flush := io.learningFlush
  graph.io.flush := io.learningFlush
  graph.io.context := io.context
  offsets.io.flush := io.learningFlush
  offsets.io.context := io.context
  fills.io.flush := flushRequests
  fills.io.context := io.context
  fills.io.transaction := io.transaction
  replay.io.flush := flushRequests
  replay.io.context := io.context
  replay.io.transaction := io.transaction
  io.candidates <> classifier.io.candidates
  io.sourceAllocate <> graph.io.source
  io.source <> replay.io.source
  replay.io.sourceResult <> io.sourceResult
  io.extract <> fills.io.extract
  fills.io.value <> io.value
  replay.io.seed <> fills.io.seed
  io.prediction <> replay.io.candidate
  io.activeFills := fills.io.active
  io.installedEdges := graph.io.installedEdges
  io.replayDrops := replay.io.dropped

  val accessIdle :: accessQuery :: accessWait :: accessOffset :: accessOffsetWait :: Nil = Enum(5)
  val accessState = RegInit(accessIdle)
  val access = Reg(new IcpAccess)
  val accessCancelled = RegInit(false.B)
  val batch = RegInit(false.B)
  val installing = batch || io.install.valid
  val accessCurrent = access.context === io.context && access.transaction === io.transaction &&
    !accessCancelled && !flushRequests

  // Finish offset users that already own a graph snapshot before changing root attributes.
  graph.io.install.valid := io.install.valid && !fills.io.querying && accessState === accessIdle
  graph.io.install.bits := io.install.bits
  io.install.ready := graph.io.install.ready && !fills.io.querying && accessState === accessIdle
  io.installed <> graph.io.installed
  when(io.install.fire && io.install.bits.context === io.context) { batch := true.B }
  when(io.installed.fire && io.installed.bits.last && !io.installed.bits.cancelled) { batch := false.B }
  when(io.learningFlush) { batch := false.B }

  fills.io.descriptor.valid := io.descriptor.valid && !installing
  fills.io.descriptor.bits := io.descriptor.bits
  io.descriptor.ready := fills.io.descriptor.ready && !installing
  val inputCurrent = io.access.bits.context === io.context && io.access.bits.transaction === io.transaction
  classifier.io.access.valid := io.access.valid && accessState === accessIdle && !installing &&
    inputCurrent && !flushRequests
  classifier.io.access.bits := io.access.bits
  io.access.ready := accessState === accessIdle && !installing && !flushRequests &&
    (!inputCurrent || classifier.io.access.ready)
  when(io.access.fire && inputCurrent) {
    access := io.access.bits
    accessCancelled := false.B
    accessState := accessQuery
  }

  val graphArbiter = Module(new RRArbiter(new IcpGraphQuery, 3))
  graphArbiter.io.in(0) <> fills.io.graph
  graphArbiter.io.in(1) <> replay.io.graph
  val accessQueryPort = graphArbiter.io.in(2)
  accessQueryPort.valid := accessState === accessQuery
  accessQueryPort.bits := 0.U.asTypeOf(accessQueryPort.bits)
  accessQueryPort.bits.pc := access.pc
  accessQueryPort.bits.level := access.level
  accessQueryPort.bits.context := access.context
  accessQueryPort.bits.transaction := access.transaction
  when(accessQueryPort.fire) { accessState := accessWait }
  graph.io.query <> graphArbiter.io.out
  val graphOwner = Reg(UInt(2.W))
  when(graph.io.query.fire) { graphOwner := graphArbiter.io.chosen }
  fills.io.graphResult.valid := graph.io.result.valid && graphOwner === 0.U
  fills.io.graphResult.bits := graph.io.result.bits
  replay.io.graphResult.valid := graph.io.result.valid && graphOwner === 1.U
  replay.io.graphResult.bits := graph.io.result.bits
  graph.io.result.ready := MuxLookup(graphOwner, accessState === accessWait)(Seq(
    0.U -> fills.io.graphResult.ready, 1.U -> replay.io.graphResult.ready
  ))
  when(graph.io.result.fire && graphOwner === 2.U) {
    val row = graph.io.result.bits.row
    accessState := Mux(accessCurrent && graph.io.result.bits.hit && row.root(access.level) &&
      row.friendly(access.level), accessOffset, accessIdle)
  }

  val offsetArbiter = Module(new RRArbiter(new IcpOffsetRequest, 3))
  offsetArbiter.io.in(0) <> graph.io.offset
  offsetArbiter.io.in(1) <> fills.io.offset
  val accessOffsetPort = offsetArbiter.io.in(2)
  accessOffsetPort.valid := accessState === accessOffset
  accessOffsetPort.bits := 0.U.asTypeOf(accessOffsetPort.bits)
  accessOffsetPort.bits.operation := Mux(accessCurrent, IcpOffsetOp.observe, IcpOffsetOp.query)
  accessOffsetPort.bits.pc := access.pc
  accessOffsetPort.bits.level := access.level
  accessOffsetPort.bits.offset := access.offset
  accessOffsetPort.bits.context := access.context
  when(accessOffsetPort.fire) { accessState := accessOffsetWait }
  offsets.io.request <> offsetArbiter.io.out
  val offsetOwner = Reg(UInt(2.W))
  when(offsets.io.request.fire) { offsetOwner := offsetArbiter.io.chosen }
  graph.io.offsetResult.valid := offsets.io.result.valid && offsetOwner === 0.U
  graph.io.offsetResult.bits := offsets.io.result.bits
  fills.io.offsetResult.valid := offsets.io.result.valid && offsetOwner === 1.U
  fills.io.offsetResult.bits := offsets.io.result.bits
  offsets.io.result.ready := MuxLookup(offsetOwner, accessState === accessOffsetWait)(Seq(
    0.U -> graph.io.offsetResult.ready, 1.U -> fills.io.offsetResult.ready
  ))
  when(offsets.io.result.fire && offsetOwner === 2.U) { accessState := accessIdle }
  when(flushRequests) { accessCancelled := true.B }
}
