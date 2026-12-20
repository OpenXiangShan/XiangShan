package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._

class IcpRetiredInstruction extends Bundle {
  val valid = Bool()
  val pc = UInt(64.W)
  val instruction = new IcpInstruction
  val source = Vec(2, UInt(8.W))
  val sourceValid = Vec(2, Bool())
  val value = Vec(2, UInt(64.W))
  val valueValid = Vec(2, Bool())
  val destination = UInt(8.W)
  val destinationValid = Bool()
  val released = UInt(8.W)
  val releasedValid = Bool()
  val move = Bool()
  val gap = Bool()
}

class IcpRetireGroup extends Bundle {
  val context = UInt(8.W)
  val records = Vec(8, new IcpRetiredInstruction)
}

class IcpLearningCandidate extends Bundle {
  val valid = Bool()
  val pc = UInt(64.W)
  val successor = Bool()
  val friendly = Bool()
  val attempts = UInt(3.W)
}

class IcpTreeNode extends Bundle {
  val pc = UInt(64.W)
  val instruction = new IcpInstruction
  val parent = UInt(4.W)
  val inputIndex = Bool()
  val external = Bool()
  val friendly = Bool()
  val reachable = Bool()
  val needed = Bool()
}

class IcpProducer extends Bundle {
  val valid = Bool()
  val physical = UInt(8.W)
  val nodeIndex = UInt(4.W)
}

class IcpTreeState extends Bundle {
  val nodes = Vec(16, new IcpTreeNode)
  val producers = Vec(16, new IcpProducer)
  val nodeCount = UInt(5.W)
  val commitCount = UInt(8.W)
  val level = Bool()
}

/** Eight retired instructions update producer identities in architectural order. */
class IcpTreeBuilder extends Module {
  val io = IO(new Bundle {
    val retire = Flipped(Decoupled(new IcpRetireGroup))
    val candidates = Flipped(Decoupled(new IcpCandidateUpdate))
    val sources = Output(Vec(8, Valid(new IcpSourceObservation)))
    val install = Decoupled(new IcpInstallEdge)
    val installed = Flipped(Decoupled(new IcpInstallResult))
    val context = Input(UInt(8.W))
    val flush = Input(Bool())
    val trees = Output(UInt(64.W))
    val limitNodes = Output(UInt(64.W))
    val limitCommits = Output(UInt(64.W))
    val droppedWhileInstalling = Output(UInt(64.W))
  })
  val candidateBanks = RegInit(0.U.asTypeOf(Vec(2, Vec(2, Vec(32, new IcpLearningCandidate)))))
  val activeBank = RegInit(VecInit(Seq.fill(2)(false.B)))
  val candidateWriteIndex = RegInit(VecInit(Seq.fill(2)(0.U(5.W))))
  val collect :: prune :: send :: waitInstall :: Nil = Enum(4)
  val state = RegInit(collect)
  val tree = RegInit(0.U.asTypeOf(new IcpTreeState))
  val group = Reg(new IcpRetireGroup)
  val groupPresent = RegInit(false.B)
  val remaining = RegInit(0.U(8.W))
  val pruneIndex = Reg(UInt(4.W))
  val installMask = Reg(UInt(16.W))
  val treeId = RegInit(0.U(8.W))
  val firstEdge = RegInit(true.B)
  val installedIndex = Reg(UInt(4.W))
  val installedLast = Reg(Bool())
  val abortAfterAck = RegInit(false.B)
  val candidatePriority = RegInit(false.B)
  val treeCount = RegInit(0.U(64.W))
  val limitNodeCount = RegInit(0.U(64.W))
  val limitCommitCount = RegInit(0.U(64.W))
  val dropped = RegInit(0.U(64.W))
  io.trees := treeCount
  io.limitNodes := limitNodeCount
  io.limitCommits := limitCommitCount
  io.droppedWhileInstalling := dropped

  val incomingGap = io.retire.valid && io.retire.bits.records.map(record => record.valid && record.gap).reduce(_ || _)
  val pendingGroupGap = groupPresent && (remaining & VecInit(group.records.map(record => record.valid && record.gap)).asUInt).orR
  val boundary = !groupPresent && state === collect && !io.flush
  io.retire.ready := !groupPresent && !io.flush &&
    !(state =/= collect && incomingGap) &&
    !(boundary && io.candidates.valid && candidatePriority)
  when(io.retire.fire && state === collect) { candidatePriority := true.B }
  for (lane <- 0 until 8) {
    val record = io.retire.bits.records(lane)
    io.sources(lane).valid := io.retire.fire && record.valid && io.retire.bits.context === io.context
    io.sources(lane).bits.pc := record.pc
    io.sources(lane).bits.context := io.retire.bits.context
    io.sources(lane).bits.value := record.value
    io.sources(lane).bits.valueValid := record.valueValid
  }
  when(io.retire.fire && io.retire.bits.context === io.context) {
    when(state === collect) {
      group := io.retire.bits
      remaining := VecInit(io.retire.bits.records.map(_.valid)).asUInt
      groupPresent := true.B
    }.otherwise {
      dropped := dropped + PopCount(io.retire.bits.records.map(_.valid))
    }
  }

  // A group holds its candidate version, including a partially consumed boundary group.
  io.candidates.ready := boundary && (!io.retire.valid || candidatePriority)
  when(io.candidates.fire) { candidatePriority := false.B }
  when(io.candidates.fire && io.candidates.bits.context === io.context) {
    val update = io.candidates.bits
    val level = update.level.asUInt
    val bank = !activeBank(level)
    val index = candidateWriteIndex(level)
    when(index === 0.U) { candidateBanks(level)(bank) := 0.U.asTypeOf(candidateBanks(level)(bank)) }
    candidateBanks(level)(bank)(index).valid := update.pc.orR
    candidateBanks(level)(bank)(index).pc := update.pc
    candidateBanks(level)(bank)(index).successor := update.successor
    candidateBanks(level)(bank)(index).friendly := update.friendly
    candidateBanks(level)(bank)(index).attempts := 0.U
    candidateWriteIndex(level) := index + 1.U
    when(update.last) {
      activeBank(level) := bank
      candidateWriteIndex(level) := 0.U
    }
  }

  var previous = tree
  var candidates = VecInit((0 until 2).map(level => candidateBanks(level)(activeBank(level))))
  var stopped: Bool = false.B
  val consumed = Wire(Vec(8, Bool()))
  val started = Wire(Vec(8, Bool()))
  val hitNodeLimit = Wire(Vec(8, Bool()))
  val hitCommitLimit = Wire(Vec(8, Bool()))
  for (lane <- 0 until 8) {
    val record = group.records(lane)
    val take = groupPresent && state === collect && remaining(lane) && !stopped && !io.flush
    consumed(lane) := take
    val before = WireInit(previous)
    when(take && record.gap) {
      before := 0.U.asTypeOf(before)
    }
    val after = WireInit(before)
    val nextCandidates = WireInit(candidates)
    val matches = (0 until 2).map(level => VecInit(candidates(level).map(entry =>
      entry.valid && entry.pc === record.pc)))
    val rootEligible = (0 until 2).map(level => matches(level).asUInt.orR &&
      candidates(level)(PriorityEncoder(matches(level))).attempts < 4.U)
    val rootLevel = !rootEligible(0)
    val rootIndex = PriorityEncoder(Mux(rootLevel, matches(1), matches(0)))
    val start = take && before.nodeCount === 0.U && record.instruction.op === IcpOp.load &&
      record.destinationValid && rootEligible.reduce(_ || _)
    started(lane) := start
    val sourceMatches = (0 until 2).map(source => VecInit(before.producers.map(producer =>
      producer.valid && record.sourceValid(source) && producer.physical === record.source(source))))
    val firstParent = sourceMatches(0).asUInt.orR
    val inputIndex = !firstParent
    val parentValid = sourceMatches.map(_.asUInt.orR).reduce(_ || _)
    val parent = before.producers(PriorityEncoder(Mux(inputIndex, sourceMatches(1), sourceMatches(0)))).nodeIndex
    val otherMatches = Mux(inputIndex, sourceMatches(0), sourceMatches(1))
    val otherSame = otherMatches.asUInt.orR &&
      before.producers(PriorityEncoder(otherMatches)).nodeIndex === parent
    val addNode = take && before.nodeCount.orR && parentValid && !record.move
    val nodeIndex = before.nodeCount(3, 0)
    val levelMatches = Mux(before.level, matches(1), matches(0))
    val candidate = candidates(before.level)(PriorityEncoder(levelMatches))
    val candidateFound = levelMatches.asUInt.orR
    when(start) {
      after := 0.U.asTypeOf(after)
      after.nodeCount := 1.U
      after.commitCount := 1.U
      after.level := rootLevel
      after.nodes(0).pc := record.pc
      after.nodes(0).instruction := record.instruction
      after.nodes(0).friendly := candidates(rootLevel)(rootIndex).friendly
      after.nodes(0).reachable := true.B
      after.producers(0).valid := true.B
      after.producers(0).physical := record.destination
      after.producers(0).nodeIndex := 0.U
      nextCandidates(rootLevel)(rootIndex).attempts := candidates(rootLevel)(rootIndex).attempts + 1.U
    }.elsewhen(take && before.nodeCount.orR) {
      after.commitCount := before.commitCount + 1.U
      when(addNode) {
        after.nodeCount := before.nodeCount + 1.U
        after.nodes(nodeIndex).pc := record.pc
        after.nodes(nodeIndex).instruction := record.instruction
        after.nodes(nodeIndex).parent := parent
        after.nodes(nodeIndex).inputIndex := inputIndex
        after.nodes(nodeIndex).external := record.instruction.op =/= IcpOp.load &&
          !record.instruction.usesImmediate && !otherSame
        after.nodes(nodeIndex).friendly := record.instruction.op === IcpOp.load &&
          candidateFound && candidate.friendly
        val reachable = before.nodes(parent).reachable && record.instruction.op =/= IcpOp.unsupported
        after.nodes(nodeIndex).reachable := reachable
        after.nodes(nodeIndex).needed := reachable && record.instruction.op === IcpOp.load &&
          candidateFound && candidate.successor
      }
      val keepProducers = WireInit(before.producers)
      for (slot <- 0 until 16) {
        when(record.releasedValid && before.producers(slot).physical === record.released) {
          keepProducers(slot).valid := false.B
        }
        when(record.destinationValid && !record.move && before.producers(slot).physical === record.destination) {
          keepProducers(slot).valid := false.B
        }
      }
      after.producers := keepProducers
      when(record.destinationValid && !record.move && addNode) {
        val free = VecInit(keepProducers.map(producer => !producer.valid))
        assert(free.asUInt.orR, "ICP tree producer table exhausted")
        val slot = PriorityEncoder(free)
        after.producers(slot).valid := true.B
        after.producers(slot).physical := record.destination
        after.producers(slot).nodeIndex := nodeIndex
      }
    }
    hitNodeLimit(lane) := take && after.nodeCount === 16.U
    hitCommitLimit(lane) := take && after.commitCount === 128.U
    stopped = stopped || hitNodeLimit(lane) || hitCommitLimit(lane)
    previous = after
    candidates = nextCandidates
  }
  when(groupPresent && state === collect && !io.flush) {
    tree := previous
    for (level <- 0 until 2) candidateBanks(level)(activeBank(level)) := candidates(level)
    val left = remaining & ~consumed.asUInt
    remaining := left
    groupPresent := left.orR
    treeCount := treeCount + PopCount(started)
    limitNodeCount := limitNodeCount + PopCount(hitNodeLimit)
    limitCommitCount := limitCommitCount + PopCount(hitCommitLimit)
    when(stopped) {
      state := prune
      pruneIndex := (previous.nodeCount - 1.U)(3, 0)
      treeId := treeId + 1.U
      firstEdge := true.B
    }
  }

  when(state === prune && !io.flush) {
    when(incomingGap || pendingGroupGap) {
      tree := 0.U.asTypeOf(tree)
      installMask := 0.U
      state := collect
    }.elsewhen(pruneIndex === 0.U) {
      val mask = VecInit(tree.nodes.map(_.needed)).asUInt & "hfffe".U
      installMask := mask
      when(mask.orR) { state := send }
        .otherwise {
          tree := 0.U.asTypeOf(tree)
          state := collect
        }
    }.otherwise {
      when(tree.nodes(pruneIndex).needed) {
        tree.nodes(tree.nodes(pruneIndex).parent).needed := true.B
      }
      pruneIndex := pruneIndex - 1.U
    }
  }

  val selected = PriorityEncoder(installMask)
  val selectedNode = tree.nodes(selected)
  val parent = tree.nodes(selectedNode.parent)
  io.install.valid := state === send
  io.install.bits.context := group.context
  io.install.bits.treeId := treeId
  io.install.bits.sequence := selected
  io.install.bits.first := firstEdge
  io.install.bits.last := PopCount(installMask) === 1.U
  io.install.bits.level := tree.level
  io.install.bits.fromPc := parent.pc
  io.install.bits.fromInstruction := parent.instruction
  io.install.bits.fromFriendly := parent.friendly
  io.install.bits.toPc := selectedNode.pc
  io.install.bits.toInstruction := selectedNode.instruction
  io.install.bits.inputIndex := selectedNode.inputIndex
  io.install.bits.external := selectedNode.external
  io.installed.ready := state === waitInstall
  when(io.install.fire) {
    installedIndex := selected
    installedLast := io.install.bits.last
    firstEdge := false.B
    state := waitInstall
  }
  when(io.installed.fire) {
    assert(io.installed.bits.context === group.context && io.installed.bits.treeId === treeId &&
      io.installed.bits.sequence === installedIndex && io.installed.bits.last === installedLast)
    val cancelled = io.installed.bits.cancelled || abortAfterAck || io.flush || group.context =/= io.context
    installMask := installMask & ~(1.U(16.W) << installedIndex)
    state := Mux(installedLast || cancelled, collect, send)
    abortAfterAck := false.B
    when(installedLast || cancelled) {
      tree := 0.U.asTypeOf(tree)
    }
  }

  when(io.flush) {
    candidateBanks := 0.U.asTypeOf(candidateBanks)
    activeBank := 0.U.asTypeOf(activeBank)
    candidateWriteIndex := 0.U.asTypeOf(candidateWriteIndex)
    groupPresent := false.B
    remaining := 0.U
    when(state =/= send && state =/= waitInstall) {
      tree := 0.U.asTypeOf(tree)
      state := collect
      abortAfterAck := false.B
    }.elsewhen(!io.installed.fire) {
      abortAfterAck := true.B
    }
  }
}
