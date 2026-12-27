package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.temporal.TPPolicy._

/** One replay group snapshot.  Keeping this bundle outside TPEngine lets the
  * original-order router be instantiated directly by focused hardware tests.
  */
private[prefetch] class TPReplayGroup(lineBits: Int, aliasBits: Int) extends Bundle {
  val record = new TPRecord(lineBits, aliasBits, TPAddress.hashedPCBits)
  val ref = new TPRecordRef
  val wrapEpoch = UInt(wrapEpochBits.W)
  val degree = UInt(degreeBits.W)
  // The complete admission identity stays out of the resident/sender path.
  // It is consumed by TPEngine when the native candidate is admitted.
  val probe = new TPProbeOwnerIdentity
}

/** Original-order replay router shared by TPEngine and width experiments.
  *
  * `checkWidth` selects how many record positions may be inspected per cycle.
  * At most one candidate is ever presented or committed.  `checkWidth = 2`
  * may skip one filtered position and present the following valid position in
  * the same cycle; if the first position is valid it remains the presented
  * candidate, so the fourth/fifth boundary cannot advance twice in one cycle.
  */
private[prefetch] class TPReplayRouter(
  lineBits: Int,
  aliasBits: Int,
  checkWidth: Int = 1,
  cooperation: Boolean = false,
  withTier: Boolean = false
) extends Module {
  require(checkWidth == 1 || checkWidth == 2,
    s"TPReplayRouter supports checkWidth 1 or 2, got $checkWidth")

  private val indexBits = log2Ceil(TPAddress.maxRecordLength)
  private val admittedBits = log2Ceil(maxReplayDegree + 1)
  private val l1Bits = log2Ceil(l1dReplayLimit + 1)
  private val tailBits = log2Ceil(l2ReplayLimit + 1)

  val io = IO(new Bundle {
    val tailTier = Option.when(withTier)(Input(UInt(2.W)))
    val replay = Flipped(Decoupled(new TPReplayGroup(lineBits, aliasBits)))
    val candidate = Decoupled(new TPCandidate(lineBits, aliasBits, cooperation))
    val probe = Output(new TPProbeOwnerIdentity)
    val candidateRejected = Input(Bool())
    val pause = Input(Bool())
    val flush = Input(Bool())
    val stale = Input(Bool())
    val settle = Output(Bool())
    val l1Charge = Output(UInt(l1Bits.W))
    val index = Output(UInt(indexBits.W))
    val admitted = Output(UInt(admittedBits.W))
    val l1Admitted = Output(UInt(l1Bits.W))
    val tailLatched = Output(Bool())
  })

  private val replay = io.replay
  private val record = replay.bits.record
  private val admitted = RegInit(0.U(admittedBits.W))
  private val l1dAdmitted = RegInit(0.U(l1Bits.W))
  private val index = RegInit(0.U(indexBits.W))
  private val tailLatched = RegInit(false.B)
  private val tailLimit = RegInit(0.U(tailBits.W))

  private def inRange(pos: UInt): Bool = pos < record.length
  private def safePos(pos: UInt): UInt = Mux(inRange(pos), pos, 0.U(indexBits.W))
  private def targetAt(pos: UInt): TPLine = record.targets(safePos(pos))
  private def duplicateAt(pos: UInt): Bool = {
    val candidateLine = targetAt(pos).line
    (0 until TPAddress.maxRecordLength).map { earlier =>
      earlier.U < pos && earlier.U < record.length &&
        record.targets(earlier).line =/= record.trigger &&
        record.targets(earlier).line === candidateLine
    }.reduce(_ || _)
  }

  private val replayStale = io.stale
  private val l2Admitted = admitted - l1dAdmitted
  private val tailRoom = Mux(replay.bits.degree > l1dReplayLimit.U,
    replay.bits.degree - l1dReplayLimit.U, 0.U(degreeBits.W))
  private val tailCap = Mux(tailLatched,
    Mux(tailLimit < tailRoom, tailLimit, tailRoom), 0.U(tailBits.W))
  private val budgetExhausted = admitted >= replay.bits.degree ||
    (tailLatched && l2Admitted >= tailCap)

  private def skipAt(pos: UInt): Bool = {
    val target = targetAt(pos)
    !inRange(pos) || replayStale || budgetExhausted ||
      target.line === record.trigger || duplicateAt(pos)
  }

  private val skip0 = skipAt(index)
  private val (found, allSkipped, chosenPos, advanceCount) = if (checkWidth == 1) {
    (!skip0, skip0, index, 1.U(2.W))
  } else {
    val next = index + 1.U
    val skip1 = skipAt(next)
    val found0 = !skip0
    val choose1 = skip0 && !skip1
    (found0 || choose1, skip0 && skip1,
      Mux(found0, index, next), Mux(found0, 1.U(2.W), 2.U(2.W)))
  }

  private val tailOpportunity = !tailLatched && replay.valid && found &&
    admitted >= l1dReplayLimit.U && replay.bits.degree > l1dReplayLimit.U && !io.pause && !io.flush
  private val newLimit = io.tailTier.map(tier =>
    xiangshan.mem.prefetch.L2HintBudget.tail(tier, tailOpportunity)).getOrElse(l2ReplayLimit.U(tailBits.W))
  private val suppressTail = tailOpportunity && !newLimit.orR
  private val candidateValid = replay.valid && found && !suppressTail
  private val candidateTarget = targetAt(chosenPos)
  private val rejected = candidateValid && io.candidate.ready && io.candidateRejected
  private val accepted = io.candidate.fire && !io.candidateRejected
  private val advanceSender = replay.valid && (allSkipped || accepted || rejected)
  private val acceptedL1 = accepted && !io.candidate.bits.toL2
  private val nextAdmitted = admitted + accepted
  private val nextL1d = l1dAdmitted + acceptedL1
  private val nextL2d = nextAdmitted - nextL1d
  private val tailLimitNext = Mux(tailLatched, tailLimit,
    Mux(tailOpportunity, newLimit, 0.U(tailBits.W)))
  private val tailCapNext = Mux(tailLatched || tailOpportunity,
    Mux(tailLimitNext < tailRoom, tailLimitNext, tailRoom), 0.U(tailBits.W))
  private val budgetExhaustedNext = nextAdmitted >= replay.bits.degree ||
    ((tailLatched || tailOpportunity) && nextL2d >= tailCapNext)
  private val nextIndex = index + advanceCount
  private val lastNow = replayStale || budgetExhausted ||
    (advanceSender && (nextIndex >= record.length || (accepted && budgetExhaustedNext)))
  private val abortGroup = replay.valid && (io.pause || io.flush)
  private val groupEnd = replay.fire && !abortGroup
  private val settleGroup = abortGroup || groupEnd

  io.candidate.valid := candidateValid
  io.candidate.bits.target := candidateTarget
  io.candidate.bits.owner.pc := record.pc
  io.candidate.bits.owner.record := replay.bits.ref
  io.candidate.bits.owner.wrapEpoch := replay.bits.wrapEpoch
  io.candidate.bits.owner.probeRef := 0.U.asTypeOf(new TPProbeRef)
  io.candidate.bits.toL2 := admitted >= l1dReplayLimit.U
  io.candidate.bits.coopOwner.foreach(owner => owner := 0.U.asTypeOf(owner))
  io.probe := Mux(candidateValid, replay.bits.probe,
    0.U.asTypeOf(new TPProbeOwnerIdentity))

  replay.ready := replay.valid && (suppressTail || (lastNow && (allSkipped || accepted || rejected)))

  when(settleGroup || io.pause || io.flush) {
    admitted := 0.U
    l1dAdmitted := 0.U
    index := 0.U
    tailLatched := false.B
    tailLimit := 0.U
  }.otherwise {
    when(advanceSender) {
      admitted := nextAdmitted
      l1dAdmitted := nextL1d
      index := nextIndex
    }
    when(tailOpportunity) {
      tailLatched := true.B
      tailLimit := newLimit
    }
  }

  io.settle := settleGroup
  io.l1Charge := l1dAdmitted + acceptedL1
  io.index := index
  io.admitted := admitted
  io.l1Admitted := l1dAdmitted
  io.tailLatched := tailLatched

  when(replay.valid) {
    assert(admitted <= replay.bits.degree)
    assert(l1dAdmitted <= l1dReplayLimit.U)
    assert(l1dAdmitted <= admitted)
    assert(admitted - l1dAdmitted <= l2ReplayLimit.U)
    assert(!(accepted && rejected))
    when(tailLatched) {
      assert(admitted >= l1dReplayLimit.U)
      assert(replay.bits.degree > l1dReplayLimit.U)
      assert(tailLimit <= l2ReplayLimit.U)
    }
  }
}
