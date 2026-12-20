package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._

object IcpPcTag {
  def apply(pc: UInt): UInt = xscache.icp.IcpPcTag(pc)
}

class IcpGraphEdge extends Bundle {
  val valid = Bool()
  val level = Bool()
  val pc = UInt(64.W)
  val instruction = new IcpInstruction
  val inputIndex = Bool()
  val external = Bool()
  val count = UInt(8.W)
  val age = UInt(64.W)
}

class IcpGraphRow extends Bundle {
  val valid = Bool()
  val pc = UInt(64.W)
  val load = new IcpInstruction
  val root = Vec(2, Bool())
  val friendly = Vec(2, Bool())
  val edges = Vec(2, new IcpGraphEdge)
  val age = UInt(64.W)
}

class IcpInstallEdge extends Bundle {
  val context = UInt(8.W)
  val treeId = UInt(8.W)
  val sequence = UInt(4.W)
  val first = Bool()
  val last = Bool()
  val level = Bool()
  val fromPc = UInt(64.W)
  val fromInstruction = new IcpInstruction
  val fromFriendly = Bool()
  val toPc = UInt(64.W)
  val toInstruction = new IcpInstruction
  val inputIndex = Bool()
  val external = Bool()
}

class IcpInstallResult extends Bundle {
  val context = UInt(8.W)
  val treeId = UInt(8.W)
  val sequence = UInt(4.W)
  val last = Bool()
  val cancelled = Bool()
}

class IcpGraphQuery extends Bundle {
  val pc = UInt(64.W)
  val tag = UInt(10.W)
  val matchTag = Bool()
  val level = Bool()
  val context = UInt(8.W)
  val transaction = UInt(8.W)
  val requestId = UInt(8.W)
}

class IcpGraphResult extends Bundle {
  val context = UInt(8.W)
  val transaction = UInt(8.W)
  val requestId = UInt(8.W)
  val hit = Bool()
  val alias = Bool()
  val row = new IcpGraphRow
}

/** Install batches exclude new readers until their offset and external-source updates finish. */
class IcpGraph extends Module {
  val io = IO(new Bundle {
    val install = Flipped(Decoupled(new IcpInstallEdge))
    val installed = Decoupled(new IcpInstallResult)
    val query = Flipped(Decoupled(new IcpGraphQuery))
    val result = Decoupled(new IcpGraphResult)
    val offset = Decoupled(new IcpOffsetRequest)
    val offsetResult = Flipped(Decoupled(new IcpOffsetResult))
    val source = Decoupled(new IcpSourceKey)
    val context = Input(UInt(8.W))
    val flush = Input(Bool())
    val installedEdges = Output(UInt(64.W))
    val replacements = Output(UInt(64.W))
  })
  val rows = RegInit(0.U.asTypeOf(Vec(32, new IcpGraphRow)))
  val clockCounter = RegInit(1.U(64.W))
  val edgeCount = RegInit(0.U(64.W))
  val replacementCount = RegInit(0.U(64.W))
  io.installedEdges := edgeCount
  io.replacements := replacementCount
  val idle :: updateOffsets :: waitOffset :: updateSource :: replyInstall :: replyQuery :: Nil = Enum(6)
  val state = RegInit(idle)
  val batch = RegInit(false.B)
  val cancelled = RegInit(false.B)
  val installation = Reg(new IcpInstallEdge)
  val installationResult = Reg(new IcpInstallResult)
  val queryResult = Reg(new IcpGraphResult)
  val offsetPending = RegInit(VecInit(Seq.fill(2)(false.B)))
  val offsetRequests = Reg(Vec(2, new IcpOffsetRequest))
  val offsetIndex = PriorityEncoder(offsetPending)

  io.install.ready := state === idle && !io.flush
  io.query.ready := state === idle && !batch && !io.install.valid && !io.flush
  io.installed.valid := state === replyInstall
  io.installed.bits := installationResult
  io.result.valid := state === replyQuery
  io.result.bits := queryResult
  io.offset.valid := state === updateOffsets && offsetPending.asUInt.orR && !cancelled && !io.flush
  io.offset.bits := offsetRequests(offsetIndex)
  io.offsetResult.ready := state === waitOffset
  io.source.valid := state === updateSource && installation.external && !cancelled && !io.flush
  io.source.bits.pc := installation.toPc
  io.source.bits.operand := !installation.inputIndex

  val input = io.install.bits
  val rowMatches = VecInit(rows.map(row => row.valid && row.pc === input.fromPc))
  val emptyRows = VecInit(rows.map(row => !row.valid))
  val oldestRow = rows.zipWithIndex.map { case (row, index) => (row.age, index.U(5.W)) }
    .reduceLeft { (left, right) =>
      (Mux(right._1 < left._1, right._1, left._1), Mux(right._1 < left._1, right._2, left._2))
    }._2
  val rowHit = rowMatches.asUInt.orR
  val selectedRow = Mux(rowHit, PriorityEncoder(rowMatches),
    Mux(emptyRows.asUInt.orR, PriorityEncoder(emptyRows), oldestRow))
  val oldRow = Mux(rowHit, rows(selectedRow), 0.U.asTypeOf(new IcpGraphRow))
  val edgeMatches = VecInit(oldRow.edges.map(edge => edge.valid && edge.level === input.level &&
    edge.pc === input.toPc && edge.instruction.asUInt === input.toInstruction.asUInt &&
    edge.inputIndex === input.inputIndex && edge.external === input.external))
  val edgeHit = edgeMatches.asUInt.orR
  val edgeOneOlder = oldRow.edges(1).count < oldRow.edges(0).count ||
    (oldRow.edges(1).count === oldRow.edges(0).count && oldRow.edges(1).age < oldRow.edges(0).age)
  val selectedEdge = Mux(edgeHit, PriorityEncoder(edgeMatches), edgeOneOlder.asUInt)
  val previousEdge = oldRow.edges(selectedEdge)
  val newRow = WireInit(oldRow)
  newRow.valid := true.B
  newRow.pc := input.fromPc
  newRow.age := clockCounter
  val isLoad = input.fromInstruction.op === IcpOp.load
  when(isLoad) {
    newRow.load := input.fromInstruction
    newRow.root(input.level) := true.B
    newRow.friendly(input.level) := input.fromFriendly
  }
  val removeOldLevel = !edgeHit && previousEdge.valid && previousEdge.level =/= input.level &&
    !(oldRow.edges(!selectedEdge.asBool).valid &&
      oldRow.edges(!selectedEdge.asBool).level === previousEdge.level)
  when(removeOldLevel) {
    newRow.root(previousEdge.level) := false.B
    newRow.friendly(previousEdge.level) := false.B
  }
  val newEdge = newRow.edges(selectedEdge)
  newEdge.valid := true.B
  newEdge.level := input.level
  newEdge.pc := input.toPc
  newEdge.instruction := input.toInstruction
  newEdge.inputIndex := input.inputIndex
  newEdge.external := input.external
  newEdge.count := Mux(edgeHit, Mux(previousEdge.count.andR, previousEdge.count, previousEdge.count + 1.U), 1.U)
  newEdge.age := clockCounter

  when(io.install.fire) {
    installation := input
    val current = input.context === io.context
    when(current) {
      assert(input.first === !batch, "ICP graph installation must preserve batch boundaries")
      batch := true.B
      rows(selectedRow) := newRow
      clockCounter := clockCounter + 1.U
      when(!edgeHit) { edgeCount := edgeCount + 1.U }
      when(!edgeHit && previousEdge.valid) { replacementCount := replacementCount + 1.U }
    }
    cancelled := !current
    offsetPending(0) := current && isLoad && input.fromFriendly
    offsetPending(1) := current && removeOldLevel
    offsetRequests := 0.U.asTypeOf(offsetRequests)
    offsetRequests(0).operation := IcpOffsetOp.allocate
    offsetRequests(0).pc := input.fromPc
    offsetRequests(0).level := input.level
    offsetRequests(0).resetCounts := !oldRow.friendly(input.level) ||
      oldRow.load.asUInt =/= input.fromInstruction.asUInt
    offsetRequests(0).context := input.context
    offsetRequests(0).requestId := 0.U
    offsetRequests(1).operation := IcpOffsetOp.invalidate
    offsetRequests(1).pc := input.fromPc
    offsetRequests(1).level := previousEdge.level
    offsetRequests(1).context := input.context
    offsetRequests(1).requestId := 1.U
    state := updateOffsets
  }
  when(state === updateOffsets) {
    when(!offsetPending.asUInt.orR || cancelled || io.flush) {
      offsetPending := 0.U.asTypeOf(offsetPending)
      state := updateSource
    }
    when(io.offset.fire) {
      offsetPending(offsetIndex) := false.B
      state := waitOffset
    }
  }
  when(io.offsetResult.fire) {
    assert(io.offsetResult.bits.context === installation.context)
    state := updateOffsets
  }
  when(state === updateSource && (!installation.external || cancelled || io.flush || io.source.fire)) {
    installationResult.context := installation.context
    installationResult.treeId := installation.treeId
    installationResult.sequence := installation.sequence
    installationResult.last := installation.last
    installationResult.cancelled := cancelled || io.flush
    state := replyInstall
  }
  when(io.installed.fire) {
    when(installation.last && !installationResult.cancelled) { batch := false.B }
    state := idle
  }

  val queryMatches = VecInit(rows.map { row =>
    row.valid && Mux(io.query.bits.matchTag,
      row.root(io.query.bits.level) && IcpPcTag(row.pc) === io.query.bits.tag,
      row.pc === io.query.bits.pc)
  })
  when(io.query.fire) {
    val current = io.query.bits.context === io.context
    val unique = PopCount(queryMatches) === 1.U && current
    queryResult.context := io.query.bits.context
    queryResult.transaction := io.query.bits.transaction
    queryResult.requestId := io.query.bits.requestId
    queryResult.hit := unique
    queryResult.alias := PopCount(queryMatches) > 1.U && current
    queryResult.row := Mux(unique, rows(PriorityEncoder(queryMatches)), 0.U.asTypeOf(new IcpGraphRow))
    state := replyQuery
  }
  when(io.result.fire) { state := idle }
  when(io.flush) {
    rows := 0.U.asTypeOf(rows)
    batch := false.B
    cancelled := true.B
  }
}
