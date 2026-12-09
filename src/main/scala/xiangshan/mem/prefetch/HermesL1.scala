package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility._
import xiangshan._

/**
  * Small POPET-style predictor used at the L1 prefetch boundary.
  *
  * L1 does not see the final LLC/DDR source of a miss.  A demand hit is an
  * immediate on-chip training label; a miss is kept in a line table until the
  * DCache refill latency or the L2 feedback path supplies the final label.
  */
class HermesL1(implicit p: Parameters) extends PrefetchModule {
  private val TableBits = 8
  private val TableSize = 1 << TableBits
  private val WeightBits = 6
  private val ScoreBits = 10
  private val PendingEntries = 16
  private val ActivationThreshold = Constantin.createRecord(
    s"hermesL1ActivationThreshold${p(XSCoreParamsKey).HartId}",
    initValue = (1 << ScoreBits) - 18
  )(ScoreBits - 1, 0).asSInt
  private val ImmediateThreshold = Constantin.createRecord(
    s"hermesL1ImmediateThreshold${p(XSCoreParamsKey).HartId}", initValue = 40
  )(ScoreBits - 1, 0).asSInt

  val io = IO(new Bundle {
    val enable = Input(Bool())
    val snPrefetchBlocked = Input(Bool())
    val snPrefetchRetry = Input(Bool())
    val snPrefetchRetryEpoch = Input(Bool())
    val retryGenerated = Output(Bool())
    val retryPending = Output(Bool())
    val train = Input(Vec(LD_TRAIN_WIDTH, ValidIO(new TrainReqBundle())))
    val l2Feedback = Input(ValidIO(new xscache.coupledL2.HermesFeedback))
    val allow = Output(Bool())
    val issue = Decoupled(new xscache.coupledL2.HermesRequest)
  })

  val weights = Seq.fill(5) {
    RegInit(VecInit(Seq.fill(TableSize)(0.S(WeightBits.W))))
  }
  val history = RegInit(VecInit(Seq.fill(4)(0.U(VAddrBits.W))))

  val pendingValid = RegInit(VecInit(Seq.fill(PendingEntries)(false.B)))
  val pendingAddr = Reg(Vec(PendingEntries, UInt(PAddrBits.W)))
  val pendingIndices = Reg(Vec(PendingEntries, Vec(5, UInt(TableBits.W))))
  val pendingScore = Reg(Vec(PendingEntries, SInt(ScoreBits.W)))
  val pendingPrediction = Reg(Vec(PendingEntries, Bool()))
  val pendingQueued = RegInit(VecInit(Seq.fill(PendingEntries)(false.B)))
  val pendingAge = Reg(Vec(PendingEntries, UInt(16.W)))
  require(dcacheParameters.blockBytes == 64)

  private val TrainingNegativeThreshold = Constantin.createRecord(
    s"hermesL1TrainingNegative${p(XSCoreParamsKey).HartId}",
    initValue = (1 << ScoreBits) - 35
  )(ScoreBits - 1, 0).asSInt
  private val TrainingPositiveThreshold = Constantin.createRecord(
    s"hermesL1TrainingPositive${p(XSCoreParamsKey).HartId}", initValue = 40
  )(ScoreBits - 1, 0).asSInt

  def lineAddr(value: UInt): UInt = {
    Cat(value(PAddrBits - 1, DCacheLineOffset), 0.U(DCacheLineOffset.W))
  }

  def fold(value: UInt): UInt = {
    value(7, 0) ^ value(15, 8) ^ value(23, 16) ^ value(31, 24)
  }

  def featureIndices(pc: UInt, vaddr: UInt): Seq[UInt] = {
    val historyFold = history.map(_.asUInt).reduce(_ ^ _)
    Seq(
      fold(pc ^ vaddr),
      fold(pc ^ (vaddr >> 6)),
      fold(pc + vaddr),
      fold((vaddr >> 6) ^ history(0)),
      fold(historyFold ^ pc)
    )
  }

  def score(indices: Seq[UInt]): SInt = {
    indices.zipWithIndex.map { case (index, table) =>
      weights(table)(index)
    }.reduce(_ +& _)
  }

  def clampWeight(value: SInt): SInt = {
    Mux(value > 15.S, 15.S(WeightBits.W),
      Mux(value < (-16).S, (-16).S(WeightBits.W), value))
  }

  val trainValid = VecInit(io.train.map(x => x.valid && !x.bits.isHwPrefetch))
  val trainAny = trainValid.asUInt.orR
  val trainIndex = PriorityEncoder(trainValid.asUInt)
  val selectedTrain = io.train(trainIndex)
  val selectedPc = selectedTrain.bits.pc
  val selectedVaddr = selectedTrain.bits.vaddr
  val selectedPaddr = selectedTrain.bits.paddr
  val selectedLineAddr = lineAddr(selectedPaddr)
  val selectedIndices = featureIndices(selectedPc, selectedVaddr)
  val selectedScore = score(selectedIndices)
  val selectedScoreNarrow = selectedScore(ScoreBits - 1, 0).asSInt
  val selectedPrediction = selectedScore > ActivationThreshold
  val selectedHit = !selectedTrain.bits.miss
  val selectedMiss = selectedTrain.bits.miss

  // The action is frozen for the current load.  A hit filters the DEFER band;
  // an L1 miss allows the request to proceed to the lower-level predictor.
  val selectedAllow = selectedScore > ImmediateThreshold ||
    (selectedScore > ActivationThreshold && selectedMiss)
  val allowReg = RegInit(true.B)
  when (trainAny) {
    allowReg := selectedAllow
    history(3) := history(2)
    history(2) := history(1)
    history(1) := history(0)
    history(0) := selectedPc
  }
  io.allow := !io.enable || allowReg
  val freePending = VecInit(pendingValid.map(valid => !valid))
  val pendingLineMatch = VecInit(pendingValid.zip(pendingAddr).map {
    case (valid, addr) => valid && addr === selectedLineAddr
  }).asUInt.orR
  // Track demand outcomes even when prediction or pressure suppresses issue.
  // Observation-only entries age out; queued requests retain their metadata.
  val trainingCandidate = io.enable && trainAny && selectedMiss && !pendingLineMatch
  val allocatePending = trainingCandidate && freePending.asUInt.orR
  val retryAttempt = Module(new SnPrefetchAttempt)
  retryAttempt.io.blocked := io.snPrefetchBlocked
  retryAttempt.io.grant := io.snPrefetchRetry
  retryAttempt.io.epoch := io.snPrefetchRetryEpoch
  val issueCandidate = allocatePending && retryAttempt.io.allow && selectedAllow
  val issueQ = Module(new Queue(new xscache.coupledL2.HermesRequest, entries = 8))
  issueQ.io.enq.valid := issueCandidate
  issueQ.io.enq.bits.addr := selectedLineAddr
  issueQ.io.enq.bits.pc := selectedPc
  issueQ.io.enq.bits.source := MemReqSource.CPULoadData.id.U
  retryAttempt.io.accepted := issueQ.io.enq.fire
  io.retryGenerated := io.snPrefetchBlocked && issueQ.io.enq.fire
  io.retryPending := issueQ.io.count =/= 0.U
  val queuedLineLive = VecInit(pendingValid.zip(pendingAddr).map {
    case (valid, addr) => valid && addr === issueQ.io.deq.bits.addr
  }).asUInt.orR
  io.issue.valid := issueQ.io.deq.valid && queuedLineLive && io.enable
  io.issue.bits := issueQ.io.deq.bits
  issueQ.io.deq.ready := io.issue.ready || !queuedLineLive || !io.enable

  val feedbackLineAddr = lineAddr(io.l2Feedback.bits.addr(PAddrBits - 1, 0))
  val pendingAddrMatchL2 = VecInit(pendingValid.zip(pendingAddr).map {
    case (valid, addr) => valid && addr === feedbackLineAddr
  })
  val l2Match = io.l2Feedback.valid && pendingAddrMatchL2.asUInt.orR

  val updateValid = WireDefault(false.B)
  val updateOffchip = WireDefault(false.B)
  val updateScore = WireDefault(selectedScoreNarrow)
  val updatePrediction = WireDefault(selectedPrediction)
  val updateIndices = Wire(Vec(5, UInt(TableBits.W)))
  updateIndices := VecInit(selectedIndices)
  val clearPending = WireDefault(false.B)
  val clearPendingIndex = WireDefault(0.U(log2Ceil(PendingEntries).W))

  when (l2Match) {
    val index = PriorityEncoder(pendingAddrMatchL2.asUInt)
    updateValid := true.B
    updateOffchip := io.l2Feedback.bits.offchip && !io.l2Feedback.bits.merged
    updateIndices := pendingIndices(index)
    updateScore := pendingScore(index)
    updatePrediction := pendingPrediction(index)
    clearPending := true.B
    clearPendingIndex := index
  }.elsewhen (trainAny && (selectedHit || (selectedMiss && pendingLineMatch))) {
    updateValid := true.B
    updateOffchip := false.B
  }

  val updateWrong = updatePrediction =/= updateOffchip
  val updateInWindow = updateScore >= TrainingNegativeThreshold &&
    updateScore <= TrainingPositiveThreshold
  val doWeightUpdate = updateValid && (updateWrong || updateInWindow)

  for (table <- 0 until 5) {
    when (doWeightUpdate) {
      val next = weights(table)(updateIndices(table)) +
        Mux(updateOffchip, 1.S(WeightBits.W), (-1).S(WeightBits.W))
      weights(table)(updateIndices(table)) := clampWeight(next)
    }
  }

  for (i <- 0 until PendingEntries) {
    when (pendingValid(i) && !pendingQueued(i)) {
      when (pendingAge(i) === 0.U) {
        pendingValid(i) := false.B
      }.otherwise {
        pendingAge(i) := pendingAge(i) - 1.U
      }
    }
    when (issueQ.io.deq.fire && pendingValid(i) && pendingAddr(i) === issueQ.io.deq.bits.addr) {
      pendingQueued(i) := false.B
    }
  }
  when (clearPending) {
    pendingValid(clearPendingIndex) := false.B
  }
  // Keep negative predictions too: a later off-chip outcome must be able to
  // correct a false negative even when no speculative request was issued.
  when (allocatePending) {
    val index = PriorityEncoder(freePending.asUInt)
    pendingValid(index) := true.B
    pendingAddr(index) := selectedLineAddr
    pendingIndices(index) := VecInit(selectedIndices)
    pendingScore(index) := selectedScoreNarrow
    pendingPrediction(index) := selectedPrediction
    pendingQueued(index) := issueQ.io.enq.fire
    pendingAge(index) := 65535.U
  }

  XSPerfAccumulate("hermes_l1_req_candidate", issueCandidate)
  XSPerfAccumulate("hermes_l1_req_enqueued", issueQ.io.enq.fire)
  XSPerfAccumulate("hermes_l1_req_queue_drop", issueCandidate && !issueQ.io.enq.ready)
  XSPerfAccumulate("hermes_l1_req_sent", io.issue.fire)
  XSPerfAccumulate("hermes_l1_req_duplicate", trainAny && selectedMiss && pendingLineMatch)
  XSPerfAccumulate("hermes_l1_pending_full", trainingCandidate && !freePending.asUInt.orR)
  XSPerfAccumulate("hermes_l1_pending_timeout", PopCount(pendingValid.indices.map(i =>
    pendingValid(i) && !pendingQueued(i) && pendingAge(i) === 0.U)))
  XSPerfAccumulate("hermes_l1_train_hit", trainAny && selectedHit)
  XSPerfAccumulate("hermes_l1_train_miss", trainAny && selectedMiss)
  XSPerfAccumulate("hermes_l1_training_label", updateValid)
  XSPerfAccumulate("hermes_l1_true_positive", updateValid && updatePrediction && updateOffchip)
  XSPerfAccumulate("hermes_l1_false_positive", updateValid && updatePrediction && !updateOffchip)
  XSPerfAccumulate("hermes_l1_true_negative", updateValid && !updatePrediction && !updateOffchip)
  XSPerfAccumulate("hermes_l1_false_negative", updateValid && !updatePrediction && updateOffchip)
  XSPerfAccumulate("hermes_l1_training_update", doWeightUpdate)
  XSPerfAccumulate("hermes_l1_training_skip", updateValid && !doWeightUpdate)
  XSPerfAccumulate("hermes_l1_l2_feedback", l2Match)
  XSPerfAccumulate("hermes_l1_prefetch_filter", io.enable && !allowReg)
}
