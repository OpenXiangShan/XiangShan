// Copyright (c) 2024-2025 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
// Copyright (c) 2020-2021 Peng Cheng Laboratory
//
// XiangShan is licensed under Mulan PSL v2.
// You can use this software according to the terms and conditions of the Mulan PSL v2.
// You may obtain a copy of Mulan PSL v2 at:
//          https://license.coscl.org.cn/MulanPSL2
//
// THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
// EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
// MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
//
// See the Mulan PSL v2 for more details.

package xiangshan.frontend.bpu

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.ChiselDB
import utility.Constantin
import utility.DelayN
import utility.XSError
import utility.XSPerfAccumulate
import utility.XSPerfHistogram
import utility.XSPerfSeqAccumulate
import utils.DuplicateInit
import xiangshan.TopDownCounters
import xiangshan.frontend.BpuToFtqIO
import xiangshan.frontend.FtqToBpuIO
import xiangshan.frontend.GuardedPc
import xiangshan.frontend.GuardedPcInit
import xiangshan.frontend.PrunedAddr
import xiangshan.frontend.TopdownOverrideBundle
import xiangshan.frontend.TopDownPipeline
import xiangshan.frontend.bpu.abtb.AheadBtb
import xiangshan.frontend.bpu.history.commonhr.CommonHR
import xiangshan.frontend.bpu.history.commonhr.CommonHRMeta
import xiangshan.frontend.bpu.history.phr.Phr
import xiangshan.frontend.bpu.history.phr.PhrAllFoldedHistories
import xiangshan.frontend.bpu.ittage.Ittage
import xiangshan.frontend.bpu.mbtb.MainBtb
import xiangshan.frontend.bpu.ptage.Ptage
import xiangshan.frontend.bpu.ras.MicroRas
import xiangshan.frontend.bpu.ras.Ras
import xiangshan.frontend.bpu.sc.Sc
import xiangshan.frontend.bpu.tage.Tage
import xiangshan.frontend.bpu.ubtb.MicroBtb
import xiangshan.frontend.bpu.utage.MicroTage
import xiangshan.frontend.bpu.utage.MicroTageMeta

class Bpu(implicit p: Parameters) extends BpuModule with HalfAlignHelper {
  class BpuIO extends Bundle {
    val ctrl:        BpuCtrl    = Input(new BpuCtrl)
    val resetVector: PrunedAddr = Input(PrunedAddr(PAddrBits))
    val fromFtq:     FtqToBpuIO = Flipped(new FtqToBpuIO)
    val toFtq:       BpuToFtqIO = new BpuToFtqIO

    val topdownOverride: Valid[TopdownOverrideBundle] = Flipped(Valid(new TopdownOverrideBundle))
  }

  val io: BpuIO = IO(new BpuIO)

  /* *** submodules *** */
  private val fallThrough = Module(new FallThroughPredictor)
  private val ubtb        = Module(new MicroBtb)
  private val abtb        = Module(new AheadBtb)
  private val utage       = Module(new MicroTage)
  private val mbtb        = Module(new MainBtb)
  private val tage        = Module(new Tage)
  private val ittage      = Module(new Ittage)
  private val sc          = Module(new Sc)
  private val ras         = Module(new Ras)
  private val phr         = Module(new Phr)
  private val commonHR    = Module(new CommonHR)
  private val uras        = Module(new MicroRas)
  private val ptage       = Module(new Ptage)

  private def predictors: Seq[BasePredictor] = Seq(
    fallThrough,
    ubtb,
    abtb,
    utage,
    uras,
    ptage,
    mbtb,
    tage,
    sc,
    ittage,
    ras
  )

  /* *** aliases *** */
  private val commit   = io.fromFtq.commit
  private val redirect = io.fromFtq.redirect

  /* *** CSR ctrl sub-predictor enable *** */
  private val csrCtrl   = DelayN(io.ctrl, 2) // delay 2 cycle for timing
  private val constCtrl = Constantin.createRecord("BpuCtrl").asTypeOf(new BpuConstCtrl)
  private val ctrl =
    if (env.EnableConstantin && !env.FPGAPlatform)
      Mux(constCtrl.use, constCtrl.ctrl, csrCtrl)
    else
      csrCtrl

  fallThrough.io.enable := true.B // fallThrough is always enabled
  utage.io.enable       := ctrl.abtbEnable
  uras.io.enable        := ctrl.rasEnable && ctrl.mbtbEnable
  ubtb.io.enable        := ctrl.ubtbEnable
  abtb.io.enable        := ctrl.abtbEnable
  mbtb.io.enable        := ctrl.mbtbEnable
  tage.io.enable        := ctrl.tageEnable && ctrl.mbtbEnable
  sc.io.enable          := ctrl.scEnable && ctrl.mbtbEnable
  ittage.io.enable      := ctrl.ittageEnable && ctrl.mbtbEnable
  ras.io.enable         := ctrl.rasEnable && ctrl.mbtbEnable
  ptage.io.enable       := true.B
  // For some reason s0 stalled, usually FTQ Full
  private val s0_stall = Wire(Bool())

  private val s0_fire = Wire(Bool())
  private val s1_fire = Wire(Bool())
  private val s2_fire = Wire(Bool())
  private val s3_fire = Wire(Bool())

  private val s1_ready = Wire(Bool())
  private val s2_ready = Wire(Bool())
  private val s3_ready = Wire(Bool())

  private val s1_flush = Wire(Bool())
  private val s2_flush = Wire(Bool())
  private val s3_flush = Wire(Bool())

  private val s1_valid = RegInit(false.B)
  private val s2_valid = RegInit(false.B)
  private val s3_valid = RegInit(false.B)

  private val s2_override = WireDefault(false.B)
  private val s3_override = WireDefault(false.B)

  // The group of blocks a stage predicts in one cycle. Everything that has to account for a whole group, the path
  // history included, reads it from here. Only the first block is predicted; the others are tied off invalid.
  private val s1_predictions = Wire(Vec(MaxPredictionNum, Valid(new Prediction)))
  private val s2_predictions = Wire(Vec(MaxPredictionNum, Valid(new Prediction)))
  private val s3_predictions = Wire(Vec(MaxPredictionNum, Valid(new Prediction)))

  private val s1_firstBlock = Wire(new Prediction)
  private val s2_firstBlock = Wire(new Prediction)
  private val s3_firstBlock = Wire(new Prediction)

  Seq(s1_predictions -> s1_firstBlock, s2_predictions -> s2_firstBlock, s3_predictions -> s3_firstBlock).foreach {
    case (predictions, toFtqFirstBlock) =>
      predictions.head.valid := true.B
      predictions.head.bits  := toFtqFirstBlock
      predictions.tail.foreach(_ := 0.U.asTypeOf(predictions.head))
  }

  private val debug_bpId = RegInit(0.U(XLEN.W))

  private val s0_startPc    = DuplicateInit(NumStartPcDuplicate, GuardedPcInit(0.U(GuardedVAddrBits.W)))
  private val s0_startPcReg = RegEnable(s0_startPc, !s0_stall)

  when(RegNext(RegNext(reset.asBool)) && !reset.asBool) {
    s0_startPcReg.foreach(_ := io.resetVector.zeroExt(GuardedVAddrBits))
  }

  private val s1_startPc = RegEnable(s0_startPc, s0_fire)
  private val s2_startPc = RegEnable(s1_startPc, s1_fire)
  private val s3_startPc = RegEnable(s2_startPc, s2_fire)

  // abtb meta won't be sent to ftq, used for abtb fast train
  private val s2_abtbMeta = RegEnable(abtb.io.meta, s1_fire)
  private val s3_abtbMeta = RegEnable(s2_abtbMeta, s2_fire)

  // pTAGE's lookup information rides the pipeline down to s3, where the verified group trains the entry it came from
  private val s2_ptageMeta = RegEnable(ptage.io.meta, s1_fire)
  private val s3_ptageMeta = RegEnable(s2_ptageMeta, s2_fire)

  // The second block, carried down so the later stages know how wide the group is. Where it starts needs no pipeline
  // of its own: it is the first block's target, which already travels down as the s1 prediction.
  private val s1_secondBlockIn = Wire(Valid(new Prediction))
  private val s2_secondBlock   = RegEnable(s1_secondBlockIn, s1_fire)
  private val s2_pairTag       = RegEnable(ptage.io.pairTag, s1_fire)
  // An override at s2 replaces the group with a single corrected block, so the second block s1 proposed dies with the
  // rest of that group and must not reach s3 still looking valid.
  private val s2_secondBlockOut = WireInit(s2_secondBlock)
  when(s2_override)(s2_secondBlockOut.valid := false.B)
  private val s3_secondBlock = RegEnable(s2_secondBlockOut, s2_fire)
  private val s3_pairTag     = RegEnable(s2_pairTag, s2_fire)

  private val s1_utageMeta     = Wire(new MicroTageMeta)
  private val s2_utageMeta     = RegEnable(s1_utageMeta, s1_fire)
  private val s2_realUtageMeta = Wire(new MicroTageMeta)
  private val s3_utageMeta     = RegEnable(s2_realUtageMeta, s2_fire)

  /* *** common inputs *** */
  private val stageCtrl = Wire(new StageCtrl)
  stageCtrl.s0_fire := s0_fire
  stageCtrl.s1_fire := s1_fire
  stageCtrl.s2_fire := s2_fire
  stageCtrl.s3_fire := s3_fire
  stageCtrl.t0_fire := io.fromFtq.train.fire

  private val train = Wire(new BpuTrain)
  train := io.fromFtq.train.bits

  private val fastTrain = Wire(Valid(new FastTrain))
  fastTrain.valid        := s3_valid
  fastTrain.bits.startPc := s3_startPc.get.unGuard
  fastTrain.bits.branch.fromPrediction(s3_firstBlock, s3_override)
  fastTrain.bits.abtbMeta  := s3_abtbMeta
  fastTrain.bits.utageMeta := s3_utageMeta
  fastTrain.bits.ptageMeta := s3_ptageMeta
  // fastTrain.bits.hasSecondBlock is assigned with the second block below, since it follows the override

  predictors.foreach { p =>
    p.io.startPc   := s0_startPc.get
    p.io.stageCtrl := stageCtrl
    // in this fromBpuTrain, we get a duplicated startPcVec, so this cannot be moved outside "predictors.foreach"
    // i.e. this is wrong: ```
    //   private val train = Wire(new Train)
    //   train.fromBpuTrain(io.fromFtq.train.bits)
    //   predictors.foreach { p => p.io.train := train }
    // ```
    p.io.train.fromBpuTrain(train)
    // fastTrain is an Option[Valid[BpuFastTrain]], we need .foreach
    p.io.fastTrain.foreach(_ := fastTrain)
  }

  Seq(abtb.io, utage.io, ptage.io).foreach { io =>
    io.redirect        := redirect.valid
    io.bpuS2Override   := s2_override
    io.bpuS3Override   := s3_override
    io.newStartPc      := s1_firstBlock.target
    io.overrideStartPc := Mux(s3_override, s3_firstBlock.target, s2_firstBlock.target)
  }

  io.fromFtq.train.ready := predictors.map(_.io.trainReady).reduce(_ && _)

  /* *** predictor specific inputs *** */
  // pTAGE is keyed on the group before the one it answers for, so it reads the same ahead-of-the-pipeline folded
  // history the other ahead-indexed predictors read.
  ptage.io.foldedHist := phr.io.oldFoldedPhr

  abtb.io.normalPathHist := phr.io.oldFoldedPhr
  abtb.io.debug_bpuS2StartPc.foreach(_ := s2_startPc.get)
  abtb.io.debug_bpuS3StartPc.foreach(_ := s3_startPc.get)

  utage.io.fromAheadBtb     := abtb.io.toMicroTage
  utage.io.normalPathHist   := phr.io.oldFoldedPhr
  utage.io.s1PathHist       := phr.io.s1_foldedPhr
  utage.io.overridePathHist := Mux(s3_override, phr.io.s3_foldedPhr, phr.io.s2_foldedPhr)

  uras.io.specIn.startPc                  := s1_startPc.get
  uras.io.specIn.cfiPosition              := s1_firstBlock.cfiPosition
  uras.io.specIn.attribute                := s1_firstBlock.attribute
  uras.io.hasRedirect                     := redirect.valid
  uras.io.s2OverrideData.valid            := s2_override
  uras.io.s2OverrideData.bits.startPc     := s2_startPc.get
  uras.io.s2OverrideData.bits.attribute   := s2_firstBlock.attribute
  uras.io.s2OverrideData.bits.cfiPosition := s2_firstBlock.cfiPosition
  uras.io.s3OverrideData.valid            := s3_override
  uras.io.s3OverrideData.bits.startPc     := s3_startPc.get.toUInt
  uras.io.s3OverrideData.bits.attribute   := s3_firstBlock.attribute
  uras.io.s3OverrideData.bits.cfiPosition := s3_firstBlock.cfiPosition
  uras.io.fullRetAddr                     := ras.io.topRetAddr

  ras.io.redirect                := redirect
  ras.io.commit                  := commit
  ras.io.specIn.valid            := s3_fire
  ras.io.specIn.bits.startPc     := s3_startPc.get.toUInt
  ras.io.specIn.bits.attribute   := s3_firstBlock.attribute
  ras.io.specIn.bits.cfiPosition := s3_firstBlock.cfiPosition

  tage.io.fromMainBtb.result             := mbtb.io.result
  tage.io.fromMainBtb.s1_positions       := mbtb.io.s1_positions
  tage.io.fromMainBtb.baseConf           := VecInit(mbtb.io.meta.entries.flatten.map(_.counter.isSaturate))
  tage.io.fromPhr.foldedPathHist         := phr.io.s0_foldedPhr
  tage.io.fromPhr.foldedPathHistForTrain := phr.io.trainFoldedPhr
  tage.io.debug_trainValid               := io.fromFtq.train.valid // for perf counters

  ittage.io.s1_foldedPhr   := phr.io.s1_foldedPhr
  ittage.io.trainFoldedPhr := phr.io.trainFoldedPhr

  sc.io.mbtbResult          := mbtb.io.result
  sc.io.providerTakenCtrs   := tage.io.toSc.providerTakenCtrVec
  sc.io.foldedPathHist      := phr.io.s0_foldedPhr
  sc.io.imli                := commonHR.io.s0_imli
  sc.io.trainFoldedPathHist := phr.io.trainFoldedPhr
  sc.io.commonHR            := commonHR.io.s0_commonHR

  s3_flush := redirect.valid
  s2_flush := s3_flush || s3_override
  s1_flush := s2_flush || s2_override

  s1_ready := s1_fire || !s1_valid || s1_flush
  s2_ready := s2_fire || !s2_valid
  s3_ready := s3_fire || !s3_valid

  private val sramResetDone = RegInit(false.B)
  when(predictors.map(_.io.sramResetDone).reduce(_ && _)) {
    sramResetDone := true.B
  }
  s0_fire := s1_ready && sramResetDone
  s1_fire := s1_valid && s2_ready && io.toFtq.prediction.ready
  s2_fire := s2_valid && s3_ready
  s3_fire := s3_valid

  when(s0_fire)(s1_valid := true.B)
    .elsewhen(s1_flush)(s1_valid := false.B)
    .elsewhen(s1_fire)(s1_valid := false.B)

  when(s2_flush)(s2_valid := false.B)
    .elsewhen(s1_fire)(s2_valid := !s1_flush)
    .elsewhen(s2_fire)(s2_valid := false.B)

  when(s3_flush)(s3_valid := false.B)
    .elsewhen(s2_fire)(s3_valid := !s2_flush)
    .elsewhen(s3_fire)(s3_valid := false.B)

  // s0_stall should be exclusive with any other PC source
  s0_stall := !(s1_valid || s2_override || s3_override || redirect.valid)

  private val s1_ubtbPrediction = Wire(new Prediction)
  private val s1_abtbPrediction = Wire(Vec(NumAheadBtbPredictionEntries, new Prediction))
  s1_ubtbPrediction := ubtb.io.prediction.bits
  s1_ubtbPrediction.target := Mux(
    ubtb.io.prediction.bits.attribute.isReturn && uras.io.specOut.isCanUse,
    uras.io.specOut.retTarget,
    ubtb.io.prediction.bits.target
  )
  for (i <- 0 until NumAheadBtbPredictionEntries) {
    s1_abtbPrediction(i) := abtb.io.result.entries(i).bits
  }

  private val s1_abtbPosition   = VecInit(s1_abtbPrediction.map(_.cfiPosition))
  private val s1_utageHitMask   = utage.io.prediction.hitVec
  private val s1_utageTakenMask = utage.io.prediction.takenVec

  private val s1_abtbTakenMask = VecInit(abtb.io.result.entries.zipWithIndex.map { case (pred, i) =>
    val isJump = pred.bits.attribute.isDirect || pred.bits.attribute.isIndirect
    val isCond = pred.bits.attribute.isConditional
    XSPerfAccumulate(
      s"abtb_attribute_mismatch_takenCtr${i}",
      pred.valid && isJump && !pred.bits.taken
    )
    XSPerfAccumulate(
      s"microTage_false_hit_way${i}",
      pred.valid && !isCond && s1_utageHitMask(i)
    )
    pred.valid && (
      isJump || (isCond && Mux(s1_utageHitMask(i), s1_utageTakenMask(i), pred.bits.taken))
    )
  })

  private val s1_compareMatrix      = CompareMatrix(s1_abtbPosition)
  private val s1_abtbFirstTakenBrOH = s1_compareMatrix.getLeastElementOH(s1_abtbTakenMask)
  private val s1_abtbFirstTakenBr   = Mux1H(s1_abtbFirstTakenBrOH, s1_abtbPrediction)
  private val s1_abtbValid          = abtb.io.result.entries.map(_.valid).reduce(_ || _)

  private val s1_abtbResult = Wire(new Prediction)
  s1_abtbResult       := s1_abtbFirstTakenBr
  s1_abtbResult.taken := s1_abtbTakenMask.reduce(_ || _)
  s1_abtbResult.target := Mux(
    s1_abtbFirstTakenBr.attribute.isReturn && uras.io.specOut.isCanUse,
    uras.io.specOut.retTarget,
    s1_abtbFirstTakenBr.target
  )
  // pTAGE's own first block. A return takes its target from the return stack, as it would from any other source.
  private val s1_ptageBlock  = ptage.io.prediction.blocks.head
  private val s1_ptageResult = WireInit(s1_ptageBlock.bits)
  when(s1_ptageBlock.bits.attribute.isReturn && uras.io.specOut.isCanUse) {
    s1_ptageResult.target := uras.io.specOut.retTarget
  }

  // pTAGE answers first. Its entry holds the whole group, so the block it names is the one the group's second block
  // was paired with, and nothing else has to agree for that pair to hold. The ahead btb and the micro tage answer
  // beneath it, for the blocks it has no entry for, and running the block out answers for the rest.
  private val s1_ptageUsable = s1_ptageBlock.valid
  s1_firstBlock := MuxCase(
    Mux(s1_abtbValid, s1_abtbResult, s1_ubtbPrediction),
    Seq(
      (s1_ptageUsable && s1_ptageResult.taken)                 -> s1_ptageResult,
      s1_ptageUsable                                           -> fallThrough.io.prediction,
      (s1_abtbValid && !s1_abtbResult.taken)                   -> fallThrough.io.prediction,
      (!s1_abtbValid && !s1_ubtbPrediction.taken)              -> fallThrough.io.prediction
    )
  )

  // The group s1 hands on. Everything that has to account for a whole group, the path history included, reads it from
  // here.
  //
  // A second block only exists behind the block it was paired with, so it is put out only when the group's first
  // block is the one pTAGE named. A group that fell through has no second block to speak of.
  private val usePtage       = s1_ptageUsable && s1_ptageResult.taken
  private val s1_secondBlock = ptage.io.prediction.blocks(1)
  // A block that moves the return stack cannot carry a successor. Every entry of a group recovers from the one
  // speculation state Ftq records for it, so a second block behind a call would read a return stack top its own
  // predecessor has already pushed past, and a return inside that block would be redirected to a stale address.
  private val s1_firstMovesRas = s1_firstBlock.attribute.hasPush || s1_firstBlock.attribute.hasPop
  // Runtime switch for measurement: with it set, every part of group prediction still runs but no second block is
  // ever offered, which separates what the machinery costs from what the second block costs.
  private val secondBlockOff =
    if (env.EnableConstantin && !env.FPGAPlatform) Constantin.createRecord("secondBlockOff")(0) else false.B
  // The second block's own exit is left to the return stack and ittage in the ordinary phase, so a pair whose
  // successor leaves by a return or an indirect call is not put out from here at all.
  private val s1_secondExitDeferred = s1_secondBlock.bits.attribute.isReturn ||
    (s1_secondBlock.bits.attribute.isIndirect && s1_secondBlock.bits.attribute.hasPush)
  private val s1_secondBlockUsable =
    !secondBlockOff && usePtage && s1_secondBlock.valid && !s1_firstMovesRas && !s1_secondExitDeferred
  XSPerfAccumulate("secondBlockTypeFiltered", s1_fire && s1_secondBlock.valid && s1_secondExitDeferred)
  // A second block buys a prediction cycle, which is only worth anything while fetch is close to running dry, and
  // costs a redirect wherever it is put out. Hold it back once enough blocks are already waiting.
  private val s1_emitSecond = s1_secondBlockUsable && io.fromFtq.secondBlockAllowed
  XSPerfAccumulate(
    "secondBlockHeldByRunAhead",
    s1_fire && s1_secondBlockUsable && !io.fromFtq.secondBlockAllowed
  )

  /* *** the funnel a second block has to pass ***
   * pTAGE holds a pair, but a pair is only offered when the first block of that pair is the block the top level chose
   * anyway, the first block does not move the return stack, and the pair survived the filters inside pTAGE. Counting
   * each refusal separately is what says whether a second block is rare because it is wrong or because it is refused.
   */
  XSPerfAccumulate("grp_s1_fire", s1_fire)
  XSPerfAccumulate("grp_ptageHasPair", s1_fire && s1_secondBlock.valid)
  XSPerfAccumulate("grp_ptageAgreesOnFirst", s1_fire && usePtage)
  XSPerfAccumulate("grp_refusedByPtageFirst", s1_fire && s1_secondBlock.valid && !usePtage)
  XSPerfAccumulate("grp_refusedByRas", s1_fire && s1_secondBlock.valid && usePtage && s1_firstMovesRas)
  XSPerfAccumulate("grp_emitSecond", s1_fire && s1_emitSecond)
  // the two blocks of an offered group must be adjacent: the second starts where the first said it was going
  XSPerfAccumulate(
    "grp_emitSecondTaken",
    s1_fire && s1_emitSecond && s1_secondBlock.bits.taken
  )
  XSPerfAccumulate(
    "grp_emitSecondNotTaken",
    s1_fire && s1_emitSecond && !s1_secondBlock.bits.taken
  )

  // The group's second block, filling the slot the first-block wiring tied off.
  s1_predictions(1).valid            := s1_emitSecond
  s1_predictions(1).bits.taken       := s1_secondBlock.bits.taken
  s1_predictions(1).bits.cfiPosition := s1_secondBlock.bits.cfiPosition
  s1_predictions(1).bits.attribute   := s1_secondBlock.bits.attribute
  s1_predictions(1).bits.target      := s1_secondBlock.bits.target
  s1_secondBlockIn                   := s1_predictions(1)

  // A group ends where its last valid block ends, so that is where the next one starts. Feeding back the first
  // block's target instead would restart at a pc this group already covered, and the entry Ftq wrote for the second
  // block would not be followed by one starting at that block's target, which is how Ftq encodes a target at all.
  private val s1_groupTarget = Mux(s1_predictions(1).valid, s1_predictions(1).bits.target, s1_firstBlock.target)

  // Where the ahead-indexed predictors pick up. They are keyed on the start of the group that follows this one, so
  // they have to be told where the whole group ends, not where its first block jumped: a group that kept a second
  // block covers past that target itself.
  Seq(abtb.io, utage.io, ptage.io).foreach { predictorIo =>
    predictorIo.redirect           := redirect.valid
    predictorIo.bpuS2Override      := s2_override
    predictorIo.bpuS3Override      := s3_override
    predictorIo.newStartPc         := s1_groupTarget
    predictorIo.overrideStartPc    := Mux(s3_override, s3_firstBlock.target, s2_firstBlock.target)
  }

  private val s1_taken = s1_firstBlock.taken
  private val useAbtb  = s1_abtbValid && s1_abtbResult.taken
  // Only the selected conditional branch can use micro-TAGE's direction.
  private val s1_abtbUseUtage = s1_abtbFirstTakenBr.attribute.isConditional &&
    Mux1H(s1_abtbFirstTakenBrOH, s1_utageHitMask)
  private val debug_s1UsePtage     = s1_taken && usePtage
  private val debug_s1UseUbtb      = s1_taken && !usePtage && !useAbtb
  private val debug_s1UseAbtb      = s1_taken && !usePtage && useAbtb && !s1_abtbUseUtage
  private val debug_s1UseAbtbUtage = s1_taken && !usePtage && useAbtb && s1_abtbUseUtage
  // Both BTB paths select the micro-RAS target for a return when it is available.
  // Check the selected S1 first block so an unused BTB return cannot claim the target.
  private val debug_s1UseUras = s1_taken && s1_firstBlock.attribute.isReturn && uras.io.specOut.isCanUse

  // What answers s1, and what the btb paths beneath pTAGE would have said where it does answer. A block pTAGE names
  // differently from the ahead btb is the interesting case: it is the one an s2 correction has to settle.
  XSPerfAccumulate("ptageAnswered", s1_fire && s1_ptageUsable)
  XSPerfAccumulate("ptageNoEntryFellBackToAbtb", s1_fire && !s1_ptageUsable && s1_abtbValid)
  XSPerfAccumulate("ptageNoEntryFellBackToUbtb", s1_fire && !s1_ptageUsable && !s1_abtbValid)
  XSPerfAccumulate("abtbWouldTake", useAbtb)
  XSPerfAccumulate(
    "ptageDiffersFromAbtb",
    s1_fire && s1_ptageUsable && s1_abtbValid &&
      (s1_ptageResult.taken =/= s1_abtbResult.taken ||
        (s1_ptageResult.taken && s1_ptageResult.target =/= s1_abtbResult.target))
  )

  s1_utageMeta := utage.io.meta.bits

  private val s2_s1Predictions = RegEnable(s1_predictions, s1_fire)
  private val s2_s1FirstBlock  = s2_s1Predictions.head.bits

  s2_realUtageMeta := s2_utageMeta
  s2_realUtageMeta.abtbResult.zipWithIndex.foreach { case (result, idx) =>
    result.valid :=
      s2_utageMeta.abtbResult(idx).valid && (s2_utageMeta.abtbResult(idx).cfiPosition <= s2_s1FirstBlock.cfiPosition)
  }

  private val s2_compareMatrix = RegEnable(CompareMatrix(mbtb.io.s1_positions), s1_fire)

  private val s2_isJumpVec = VecInit(mbtb.io.result.map {
    entry => entry.valid && (entry.bits.attribute.isDirect || entry.bits.attribute.isIndirect)
  })
  private val s2_isCondVec = VecInit(mbtb.io.result.map {
    entry => entry.valid && entry.bits.attribute.isConditional
  })

  private val s2_takenMask = VecInit(mbtb.io.result.zipWithIndex.map { case (entry, i) =>
    val isCond = s2_isCondVec(i)
    val isJump = s2_isJumpVec(i)

    val tageTakenValid = tage.io.prediction.fastTakenVec(i).valid
    val tageTaken      = tage.io.prediction.fastTakenVec(i).bits

    // tageTaken arrives last, so precompute both candidates and use it only for the final selection.
    // Substitute tageTaken = false/true into isJump || (isCond && Mux(tageTakenValid, tageTaken, entry.bits.taken)).
    val candidateIfTageNotTaken = isJump || (isCond && (!tageTakenValid && entry.bits.taken))
    val candidateIfTageTaken    = isJump || (isCond && (tageTakenValid || entry.bits.taken))

    Mux(tageTaken, candidateIfTageTaken, candidateIfTageNotTaken)
  })
  private val s2_taken = s2_takenMask.reduce(_ || _)
  // If s2_takenMask is all zero, s2_firstTakenBranchOH is also all zero.
  private val s2_firstTakenBranchOH = s2_compareMatrix.getLeastElementOH(s2_takenMask)
  private val s2_firstTakenBranch   = Mux1H(s2_firstTakenBranchOH, mbtb.io.result)

  private val s2_fallThroughPrediction = RegEnable(fallThrough.io.prediction, s1_fire)

  s2_firstBlock       := Mux(s2_taken, s2_firstTakenBranch.bits, s2_fallThroughPrediction)
  s2_firstBlock.taken := s2_taken

  // S2 does not compare targets to avoid incorrectly overriding the S1 uRAS target with the MBTB target.
  s2_override := {
    // Precompute the override assuming each candidate is the first taken branch.
    val overrideCandidates = mbtb.io.result.map { entry =>
      val takenDiff     = !s2_s1FirstBlock.taken
      val positionDiff  = entry.bits.cfiPosition =/= s2_s1FirstBlock.cfiPosition
      val attributeDiff = entry.bits.attribute =/= s2_s1FirstBlock.attribute

      s2_valid && (takenDiff || positionDiff || attributeDiff)
    }

    val notTakenOverride = s2_valid && s2_s1FirstBlock.taken

    Mux1H(
      s2_firstTakenBranchOH.toSeq :+ !s2_taken,
      overrideCandidates :+ notTakenOverride
    )
  }

  /* *** s3 prediction selection *** */
  private val s3_mbtbResult     = RegEnable(mbtb.io.result, s2_fire)
  private val s3_tagePrediction = RegEnable(tage.io.prediction, s2_fire)
  private val s3_scUsed         = RegEnable(sc.io.scUsed, s2_fire)
  private val s3_scTakenMask    = RegEnable(sc.io.scTakenMask, s2_fire)
  private val s3_compareMatrix  = RegEnable(s2_compareMatrix, s2_fire)
  private val s3_s1Predictions  = RegEnable(s2_s1Predictions, s2_fire)
  private val s3_s1FirstBlock   = s3_s1Predictions.head.bits
  private val s3_s2Override     = RegEnable(s2_override, s2_fire)
  private val s3_s2Predictions  = RegEnable(s2_predictions, s2_fire)
  private val s3_s2FirstBlock   = s3_s2Predictions.head.bits
  private val s3_isJumpVec      = RegEnable(s2_isJumpVec, s2_fire)
  private val s3_isCondVec      = RegEnable(s2_isCondVec, s2_fire)

  private val s3_s2FirstTakenBranchOH = RegEnable(s2_firstTakenBranchOH, s2_fire)

  private val s3_takenMask = VecInit(s3_mbtbResult.zipWithIndex.map { case (entry, i) =>
    val useTage   = s3_tagePrediction.takenVec(i).valid
    val tageTaken = s3_tagePrediction.takenVec(i).bits
    val useSc     = s3_scUsed(i)
    val scTaken   = s3_scTakenMask(i)

    s3_isJumpVec(i) ||
    (s3_isCondVec(i) &&
      MuxCase(
        entry.bits.taken, // default: base table
        Seq(
          useSc   -> scTaken,
          useTage -> tageTaken
        )
      ))
  })
  private val s3_taken = s3_takenMask.reduce(_ || _)

  private val s3_firstTakenBranchOH = s3_compareMatrix.getLeastElementOH(s3_takenMask)
  private val s3_firstTakenBranch   = Mux1H(s3_firstTakenBranchOH, s3_mbtbResult)
  // tage, ittage, etc.'s `hit` is gated by `enable` so no extra `&& .enable` is required,
  // but ras does not have a `hit` or `valid` output, so gate directly using `.enable`
  private val s3_useRas    = s3_firstTakenBranch.bits.attribute.isReturn && ras.io.enable
  private val s3_useIttage = s3_firstTakenBranch.bits.attribute.needIttage && ittage.io.prediction.hit

  private val s3_fallThroughPrediction = RegEnable(s2_fallThroughPrediction, s2_fire)

  // used for mainBTB replacer
  mbtb.io.s3_takenMask := s3_takenMask

  /* *** a squashed second block clears its pair ***
   * A later block has no lookup of its own, so nothing can check it before fetch and nothing trains the slow
   * predictors from it. What it can report is that it was wrong: a redirect that lands on such a block says the pair
   * it came from does not hold, and the entry loses the confidence that let it out. A pair that keeps being right is
   * never raised from here; it keeps the count the pairing path gave it.
   */
  ptage.io.pairOutcome.valid        := redirect.valid && redirect.bits.meta.laterPair.valid
  ptage.io.pairOutcome.bits.tag     := redirect.bits.meta.laterPair.bits
  ptage.io.pairOutcome.bits.correct := false.B

  XSPerfAccumulate("trainRefusedByMbtb", io.fromFtq.train.valid && !mbtb.io.trainReady)
  XSPerfAccumulate("trainRefusedByTage", io.fromFtq.train.valid && !tage.io.trainReady)

  s3_firstBlock       := Mux(s3_taken, s3_firstTakenBranch.bits, s3_fallThroughPrediction)
  s3_firstBlock.taken := s3_taken
  s3_firstBlock.target :=
    MuxCase(
      s3_fallThroughPrediction.target,
      Seq(
        (s3_taken && s3_useRas)    -> ras.io.topRetAddr,
        (s3_taken && s3_useIttage) -> ittage.io.prediction.target,
        s3_taken                   -> s3_firstTakenBranch.bits.target
      )
    )

  private val s3_targetDiff = Wire(Bool())
  private val s3_ittageTargetDiff = Mux(
    s3_s2Override,
    ittage.io.prediction.target =/= s3_s2FirstBlock.target,
    ittage.io.prediction.target =/= s3_s1FirstBlock.target
  )
  private val s3_rasTargetDiff = Mux(
    s3_s2Override,
    ras.io.topRetAddr =/= s3_s2FirstBlock.target,
    ras.io.topRetAddr =/= s3_s1FirstBlock.target
  )

  private val s3_firstBlockWrong = {
    // Precompute the override assuming each candidate is the first taken branch.
    val (targetDiffCandidates, overrideCandidates) = s3_mbtbResult.zipWithIndex.map { case (entry, i) =>
      // Also detects an S2 first block with no taken branch, whose one-hot mask is zero.
      val firstTakenBranchDiff = !s3_s2FirstTakenBranchOH(i)

      val useRas    = entry.bits.attribute.isReturn && ras.io.enable
      val useIttage = entry.bits.attribute.needIttage && ittage.io.prediction.hit

      // An S2 override already uses the MBTB target; changing candidates is detected above.
      val mbtbTargetDiff = !s3_s2Override && (entry.bits.targetLower =/= s3_s1FirstBlock.targetLower)
      val targetDiff = MuxCase(
        mbtbTargetDiff,
        Seq(
          useRas    -> s3_rasTargetDiff,
          useIttage -> s3_ittageTargetDiff
        )
      )

      (targetDiff, s3_valid && (firstTakenBranchDiff || targetDiff))
    }.unzip

    s3_targetDiff := Mux1H(
      s3_firstTakenBranchOH.toSeq :+ !s3_taken,
      targetDiffCandidates :+ false.B
    )

    val notTakenOverride = s3_valid && s3_s2FirstBlock.taken

    Mux1H(
      s3_firstTakenBranchOH.toSeq :+ !s3_taken,
      overrideCandidates :+ notTakenOverride
    )
  }

  s3_override := s3_firstBlockWrong

  // A second block dropped with its group was never vindicated, so pTAGE must not reinforce the pair.
  fastTrain.bits.hasSecondBlock := s3_secondBlock.valid && !s3_override

  private val s2_phrMeta      = RegEnable(phr.io.phrMeta, s1_fire)
  private val s3_phrMeta      = RegEnable(s2_phrMeta, s2_fire)

  private val s3_commonHRMeta = WireInit(0.U.asTypeOf(new CommonHRMeta))
  s3_commonHRMeta.ghr       := commonHR.io.s3ResolveMeta.ghr
  s3_commonHRMeta.bw        := commonHR.io.s3ResolveMeta.bw
  s3_commonHRMeta.imli      := commonHR.io.s3ResolveMeta.imli
  s3_commonHRMeta.hitMask   := commonHR.io.s3DedupHitMask
  s3_commonHRMeta.attribute := VecInit(s3_mbtbResult.map(_.bits.attribute))
  s3_commonHRMeta.position  := VecInit(s3_mbtbResult.map(_.bits.cfiPosition))

  private val s3_redirectMeta = Wire(new BpuRedirectMeta)
  s3_redirectMeta.phr          := s3_phrMeta.head
  s3_redirectMeta.commonHRMeta := s3_commonHRMeta
  s3_redirectMeta.ras          := ras.io.redirectMeta

  private val s3_resolveMeta = Wire(new BpuResolveMeta)
  s3_resolveMeta.mbtb     := RegEnable(mbtb.io.meta, s2_fire)
  s3_resolveMeta.tage     := RegEnable(tage.io.meta, s2_fire)
  s3_resolveMeta.sc       := sc.io.meta
  s3_resolveMeta.commonHR := commonHR.io.s3ResolveMeta
  s3_resolveMeta.ittage   := ittage.io.meta
  s3_resolveMeta.phr      := s3_phrMeta.head
  // s3_resolveMeta.debug_utage.foreach(_ := s3_utageMeta)
  s3_resolveMeta.utage := s3_utageMeta

  private val s3_commitMeta = Wire(new BpuCommitMeta)
  s3_commitMeta.ras       := ras.io.commitMeta
  s3_commitMeta.attribute := s3_firstBlock.attribute

  println(s"bpu redirect meta width: ${s3_redirectMeta.getWidth}")
  println(s"bpu resolve meta width: ${s3_resolveMeta.getWidth}")
  println(s"bpu commit meta width: ${s3_commitMeta.getWidth}")

  /* *** bpu to ftq io *** */
  io.toFtq.prediction.valid := s1_valid && s2_ready || s2_override || s3_override

  private val toFtqFirstBlock = io.toFtq.prediction.bits.blocks.head
  toFtqFirstBlock.valid := true.B
  when(s3_override) {
    toFtqFirstBlock.bits.fromStage(s3_startPc.get, s3_firstBlock)
  }.elsewhen(s2_override) {
    toFtqFirstBlock.bits.fromStage(s2_startPc.get, s2_firstBlock)
  }.otherwise {
    toFtqFirstBlock.bits.fromStage(s1_startPc.get, s1_firstBlock)
  }
  // The second block starts where the first jumped to, which is what lets Ftq keep reading a block's target off its
  // successor. An override replaces the group with a single corrected block, so none follows it.
  private val toFtqSecondBlock = io.toFtq.prediction.bits.blocks(1)
  toFtqSecondBlock.valid := s1_predictions(1).valid && !s2_override && !s3_override
  toFtqSecondBlock.bits.fromStage(s1_firstBlock.target, s1_predictions(1).bits)
  // Ftq holds back only the space this group needs, so tell it whether a second block is coming. Read from the group
  // rather than from the outgoing block, which an override has already collapsed.
  io.toFtq.predictionIsGroup          := s1_predictions(1).valid
  io.toFtq.prediction.bits.s2Override := s2_override
  io.toFtq.prediction.bits.s3Override := s3_override

  // used for meta enqueue and override
  private val s2_ftqPtr = RegEnable(io.fromFtq.bpuPtr, s1_fire)
  private val s3_ftqPtr = RegEnable(s2_ftqPtr, s2_fire)
  io.toFtq.s2FtqPtr := s2_ftqPtr
  io.toFtq.s3FtqPtr := s3_ftqPtr
  // An override replaces the group with a single corrected block, so only a group that survives s3 keeps its width.
  // A group is its first block plus, where there was one, its second.
  io.toFtq.s3NumBlocks := Mux(s3_override, 1.U, 1.U +& s3_secondBlock.valid.asUInt)

  io.toFtq.meta.valid := s3_valid
  // Each block carries the path history it starts from. The rest is the group's start state for every block: the
  // return stack by the rule on BpuPrediction, and CommonHR because it tracks only a group's first block.
  io.toFtq.meta.bits.redirectMeta.zipWithIndex.foreach { case (meta, i) =>
    meta           := s3_redirectMeta
    meta.phr       := s3_phrMeta(i)
    // only a later block reports a pair; the first block of a group was looked up in its own right
    meta.laterPair.valid := (i > 0).B && s3_secondBlock.valid
    meta.laterPair.bits  := s3_pairTag
  }
  io.toFtq.meta.bits.resolveMeta := s3_resolveMeta
  io.toFtq.meta.bits.commitMeta  := s3_commitMeta

  // The group whose target the group entering s1 starts at, chosen the same way s0_startPc is. A redirect leaves it
  // unknown, and an s0 that repeats its pc repeats its predecessor too.
  private val debug_s1PredecessorPc = Option.when(!env.FPGAPlatform)(RegInit(0.U.asTypeOf(Valid(GuardedPc()))))
  debug_s1PredecessorPc.foreach { predecessor =>
    when(s0_fire) {
      predecessor.valid := !redirect.valid && (s3_override || s2_override || s1_valid || predecessor.valid)
      predecessor.bits := MuxCase(
        predecessor.bits,
        Seq(
          s3_override -> s3_startPc.get,
          s2_override -> s2_startPc.get,
          s1_valid    -> s1_startPc.get
        )
      )
    }
  }
  ptage.io.debug_bpuS1PredecessorPc.zip(debug_s1PredecessorPc).foreach { case (sink, source) => sink := source }

  /* *** s0_startPc selection *** */
  s0_startPc := MuxCase(
    s0_startPcReg.get,
    Seq(
      redirect.valid -> redirect.bits.target,
      s3_override    -> s3_firstBlock.target,
      s2_override    -> s2_firstBlock.target,
      s1_valid       -> s1_groupTarget
    )
  )

  // Ftq reads a block's target off its successor's startPc, so consecutive groups have to abut exactly. A redirect or
  // an override restarts the stream somewhere else, so the check resumes only once a group has been issued since.
  private val debug_lastGroupTarget = RegEnable(s1_groupTarget, s1_fire)
  private val debug_streamAbuts     = RegInit(false.B)
  when(s1_fire)(debug_streamAbuts                                      := true.B)
  when(redirect.valid || s2_override || s3_override)(debug_streamAbuts := false.B)
  XSError(
    s1_fire && debug_streamAbuts && s1_startPc.get =/= debug_lastGroupTarget,
    "a prediction group does not start where the previous group ended\n"
  )

  private val phrBits        = WireInit(0.U(PhrHistoryLength.W))
  private val s0_foldedPhr   = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  private val s1_foldedPhr   = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  private val s2_foldedPhr   = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  private val s3_foldedPhr   = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))
  private val trainFoldedPhr = WireInit(0.U.asTypeOf(new PhrAllFoldedHistories(AllFoldedHistoryInfo)))

  private val s1_ubtbPredWithURas = WireInit(ubtb.io.prediction)
  when(s1_ubtbPredWithURas.valid && s1_ubtbPredWithURas.bits.attribute.isReturn && uras.io.specOut.isCanUse) {
    s1_ubtbPredWithURas.bits.target := uras.io.specOut.retTarget
  }

  private val s1_abtbPredWithURas = WireInit(abtb.io.result.entries)
  s1_abtbPredWithURas.foreach {
    case p => when(p.valid && p.bits.attribute.isReturn && uras.io.specOut.isCanUse) {
        p.bits.target := uras.io.specOut.retTarget
      }
  }

  phr.io.train.s0_stall         := s0_stall
  phr.io.train.stageCtrl        := stageCtrl
  phr.io.train.redirect         := redirect
  phr.io.train.s2.overrideValid := s2_override
  phr.io.train.s2.phrMeta       := s2_phrMeta.head
  phr.io.train.s2.prediction    := s2_firstBlock
  phr.io.train.s2.startPc       := s2_startPc.get.unGuard
  phr.io.train.s3.overrideValid := s3_override
  phr.io.train.s3.phrMeta       := s3_phrMeta.head
  phr.io.train.s3.prediction    := s3_firstBlock
  phr.io.train.s3.startPc       := s3_startPc.get.unGuard
  phr.io.s1Train.valid          := s1_fire
  phr.io.s1Train.startPc        := s1_startPc.get.unGuard
  phr.io.s1Train.blocks         := s1_predictions

  phr.io.commit.valid := io.fromFtq.train.fire
  phr.io.commit.bits.fromBpuTrain(train)

  s0_foldedPhr   := phr.io.s0_foldedPhr
  s1_foldedPhr   := phr.io.s1_foldedPhr
  s2_foldedPhr   := phr.io.s2_foldedPhr
  s3_foldedPhr   := phr.io.s3_foldedPhr
  trainFoldedPhr := phr.io.trainFoldedPhr
  phrBits        := phr.io.phr.asUInt

  dontTouch(phrBits)

  // ghr update
  private val s1_cfiPc = getCfiPcFromPosition(s1_startPc.get, s1_firstBlock.cfiPosition)
  private val s1_imliTaken =
    s1_firstBlock.taken && s1_firstBlock.attribute.isConditional &&
      (s1_cfiPc.addr(CompareAddrLowWidth - 1, 0) > s1_firstBlock.target.addr(CompareAddrLowWidth - 1, 0))

  commonHR.io.stageCtrl                   := stageCtrl
  commonHR.io.s0_startPc.get              := s0_startPc.get.unGuard
  commonHR.io.s1_imliTaken                := s1_imliTaken
  commonHR.io.s2Update.isOverride         := s2_override
  commonHR.io.s2Update.startPc            := s2_startPc.get.unGuard
  commonHR.io.s2Update.prediction         := s2_firstBlock
  commonHR.io.s2Update.condHitMask        := s2_isCondVec
  commonHR.io.s2Update.positions          := VecInit(mbtb.io.result.map(_.bits.cfiPosition))
  commonHR.io.s2Update.targets            := VecInit(mbtb.io.result.map(_.bits.target.unGuard))
  commonHR.io.s3Update.isOverride         := s3_override
  commonHR.io.s3Update.startPc            := s3_startPc.get.unGuard
  commonHR.io.s3Update.prediction         := s3_firstBlock
  commonHR.io.s3Update.firstTakenBranchOH := s3_firstTakenBranchOH
  commonHR.io.redirect.valid              := redirect.valid
  commonHR.io.redirect.cfiPc              := redirect.bits.cfiPc.unGuard
  commonHR.io.redirect.target             := redirect.bits.target.unGuard
  commonHR.io.redirect.taken              := redirect.bits.taken
  commonHR.io.redirect.attribute          := redirect.bits.attribute
  commonHR.io.redirect.meta               := redirect.bits.meta.commonHRMeta

  // Power-on reset
  private val powerOnResetState = RegInit(true.B)
  when(s0_fire) {
    // When BPU pipeline first time fire, we consider power-on reset is done
    powerOnResetState := false.B
  }
  XSError(
    !powerOnResetState && s0_stall && s0_startPc.head =/= s0_startPcReg.head,
    "s0_stall but s0_startPc is different from s0_startPcReg"
  )

  /* *** check abtb output *** */
  abtb.io.result.debug_startPc.foreach { debug_startPc =>
    when(io.toFtq.prediction.fire && !s1_flush && abtb.io.result.entries.map(_.valid).reduce(_ || _)) {
      assert(debug_startPc === s1_startPc.head)
    }
  }

  /* *** Debug Meta *** */
  // used for performance counters
  private val s3_firstTakenBlameSc = Mux1H(s3_firstTakenBranchOH, s3_scUsed)
  // see class BpuPredictionSource in bpu/Bundles.scala
  private val s1_predictionSource =
    MuxCase(
      BpuPredictionSource.Stage1.Fallthrough,
      Seq(
        debug_s1UsePtage -> BpuPredictionSource.Stage1.Ptage,
        debug_s1UseUbtb -> Mux(
          debug_s1UseUras,
          BpuPredictionSource.Stage1.UbtbUras,
          BpuPredictionSource.Stage1.Ubtb
        ),
        debug_s1UseAbtb -> Mux(
          debug_s1UseUras,
          BpuPredictionSource.Stage1.AbtbUras,
          BpuPredictionSource.Stage1.Abtb
        ),
        debug_s1UseAbtbUtage -> BpuPredictionSource.Stage1.AbtbUtage
      )
    )
  private val s2_tageUsed = s2_taken && s2_firstTakenBranch.bits.attribute.isConditional &&
    Mux1H(s2_firstTakenBranchOH, tage.io.prediction.fastTakenVec.map(_.valid))
  private val s2_mbtbUsed = s2_taken && !s2_tageUsed
  private val s2_predictionSource = MuxCase(
    BpuPredictionSource.Stage2.Fallthrough,
    Seq(
      s2_tageUsed -> BpuPredictionSource.Stage2.Tage,
      s2_mbtbUsed -> BpuPredictionSource.Stage2.Mbtb
    )
  )
  private val s3_predictionSource = PriorityEncoder(Seq(
    s3_taken && s3_useRas,                                                                // RAS
    s3_taken && s3_useIttage,                                                             // ITTage
    s3_taken && s3_firstTakenBranch.bits.attribute.isConditional && s3_firstTakenBlameSc, // Sc
    s3_taken && s3_firstTakenBranch.bits.attribute.isConditional,                         // Tage
    s3_taken,                                                                             // Mbtb
    true.B                                                                                // Fallthrough
  ))

  private val s2_s1PredictionSource = RegEnable(s1_predictionSource, s1_fire)
  private val s3_s1PredictionSource = RegEnable(s2_s1PredictionSource, s2_fire)
  private val s3_s2PredictionSource = RegEnable(s2_predictionSource, s2_fire)

  private val s3_perfMeta = Wire(new BpuPerfMeta)
  s3_perfMeta.startPc             := s3_startPc.head.unGuard
  s3_perfMeta.bpId                := debug_bpId
  s3_perfMeta.s1Prediction        := s3_s1FirstBlock
  s3_perfMeta.s2Prediction        := s3_s2FirstBlock
  s3_perfMeta.s3Prediction        := s3_firstBlock
  s3_perfMeta.bpSource.s1Source   := s3_s1PredictionSource
  s3_perfMeta.bpSource.s2Source   := s3_s2PredictionSource
  s3_perfMeta.bpSource.s3Source   := s3_predictionSource
  s3_perfMeta.bpSource.s2Override := s3_s2Override
  s3_perfMeta.bpSource.s3Override := s3_override
  s3_perfMeta.rasEnable           := ras.io.enable
  s3_perfMeta.mbtbMeta            := RegEnable(mbtb.io.meta, s2_fire)
  s3_perfMeta.scUsed              := s3_scUsed.asUInt

  io.toFtq.perfMeta := s3_perfMeta

  /* *** top-down *** */
  private val topdownPipe = Module(new TopDownPipeline(3))
  // BPU is the starting point of the top-down pipeline, starts with FrontendOtherCoreStall.
  // The later part of the pipeline might override to other reason (i.e. ICacheMiss).
  // At last, IBuffer will expand reason from per-fetch-block to per-instruction,
  // all valid instructions will be marked as NoStall, the reason from topdown pipeline is used only on empty slots.
  topdownPipe.io.in.reason := TopDownCounters.FrontendOtherCoreStall.id.U

  topdownPipe.setReason(1, Seq((s2_override || s3_override) -> TopDownCounters.OverrideBubble))
  topdownPipe.setReason(2, Seq(s3_override -> TopDownCounters.OverrideBubble))
  topdownPipe.setReason(Seq(io.topdownOverride.valid -> io.topdownOverride.bits.reason))
  io.toFtq.topdown := topdownPipe.io.out

  /* *** BpTrace *** */
  when(io.toFtq.meta.fire) {
    debug_bpId := debug_bpId + 1.U
  }

  private class PredictionTrace extends Bundle {
    val meta     = new BpuMeta
    val perfMeta = new BpuPerfMeta
  }

  private class TrainTrace extends Bundle {
    val train = new BpuTrain
  }

  private val predictionTable = ChiselDB.createTable("BpuPredictionTrace", new PredictionTrace, EnableBpTrace)
  private val trainTable      = ChiselDB.createTable("BpuTrainTrace", new TrainTrace, EnableBpTrace)

  private val predictionTrace = Wire(new PredictionTrace)
  predictionTrace.meta     := io.toFtq.meta.bits
  predictionTrace.perfMeta := s3_perfMeta

  private val trainTrace = Wire(new TrainTrace)
  trainTrace.train := train

  predictionTable.log(
    data = predictionTrace,
    en = io.toFtq.meta.fire,
    clock = clock,
    reset = reset
  )

  trainTable.log(
    data = trainTrace,
    en = io.fromFtq.train.fire,
    clock = clock,
    reset = reset
  )

  /* *** perf pred *** */

  private val toFtqFire        = io.toFtq.prediction.fire
  private val s1PredictionFire = toFtqFire && !s2_override && !s3_override
  XSPerfAccumulate("toFtqFire", toFtqFire)
  XSPerfAccumulate("s1PredictionFire", s1PredictionFire)

  // FTQ applies overrides even when prediction.ready is low. A global redirect
  // discards both stages' overrides, and an S3 override takes priority over S2.
  private val perf_s2Override = !redirect.valid && s2_override && !s3_override
  private val perf_s3Override = !redirect.valid && s3_override
  XSPerfAccumulate("s2Override", perf_s2Override)
  XSPerfAccumulate("s3Override", perf_s3Override)

  // S3 agrees with the original S1 first block after S2 overrode it.
  private val perf_s2OverrideRevertedToS1 =
    s3_fire && !s3_flush && s3_s2Override && s3_override && s3_firstBlock === s3_s1FirstBlock
  private val perf_s2FastTakenWrong =
    (s3_s2FirstBlock.taken ^ s3_firstBlock.taken) ||
      (s3_s2FirstBlock.taken && s3_firstBlock.taken && s3_s2FirstTakenBranchOH.asUInt =/= s3_firstTakenBranchOH.asUInt)
  XSPerfAccumulate("s2Override_revertedToS1", perf_s2OverrideRevertedToS1)
  XSPerfAccumulate("s2Override_revertedToS1_by_fastTaken", perf_s2OverrideRevertedToS1 && perf_s2FastTakenWrong)

  // one histogram per prediction block, as a histogram takes a single sample per cycle
  io.toFtq.prediction.bits.blocks.zipWithIndex.foreach { case (block, i) =>
    XSPerfHistogram(
      if (i == 0) "fetchBlockSize" else s"fetchBlockSize_$i",
      Mux(
        block.bits.taken,
        getFtqOffset(block.bits.startPc, block.bits.endPosition),
        FetchBlockInstNum.U
      ),
      toFtqFire && block.valid,
      0,
      FetchBlockInstNum + 1
    )
  }
  private def perf_blockSize(block: BpuPredictionBlock): UInt =
    Mux(block.taken, getFtqOffset(block.startPc, block.endPosition), FetchBlockInstNum.U)

  // The two blocks of a group together. A second block only widens the fetch window
  // if the pair covers more than one block would have; if instead the first block is cut short to make room, the
  // group holds the same instructions in two entries and the window has been split rather than widened.
  XSPerfHistogram(
    "fetchGroupSize",
    perf_blockSize(toFtqFirstBlock.bits) +& Mux(toFtqSecondBlock.valid, perf_blockSize(toFtqSecondBlock.bits), 0.U),
    io.toFtq.prediction.fire && toFtqFirstBlock.valid,
    0,
    2 * FetchBlockInstNum + 1
  )
  // A block that carries no instruction at all costs an entry and a prediction and returns nothing.
  XSPerfAccumulate(
    "blockFirstEmpty",
    io.toFtq.prediction.fire && toFtqFirstBlock.valid && perf_blockSize(toFtqFirstBlock.bits) === 0.U
  )
  XSPerfAccumulate(
    "blockSecondEmpty",
    io.toFtq.prediction.fire && toFtqSecondBlock.valid && perf_blockSize(toFtqSecondBlock.bits) === 0.U
  )
  // Whether an empty first block is one that a group produced, which is what separates a group cutting its own first
  // block short from a short block the predictor would have made anyway.
  XSPerfAccumulate(
    "blockFirstEmptyInGroup",
    io.toFtq.prediction.fire && toFtqSecondBlock.valid && perf_blockSize(toFtqFirstBlock.bits) === 0.U
  )
  XSPerfAccumulate("blockGroupEmitted", io.toFtq.prediction.fire && toFtqSecondBlock.valid)
  XSPerfSeqAccumulate(
    "s1_use",
    s1PredictionFire,
    Seq(
      ("ptage", debug_s1UsePtage),
      ("ubtb", debug_s1UseUbtb && !debug_s1UseUras),
      ("abtb", debug_s1UseAbtb && !debug_s1UseUras),
      ("abtb_utage", debug_s1UseAbtbUtage),
      ("ubtb_uras", debug_s1UseUbtb && debug_s1UseUras),
      ("abtb_uras", debug_s1UseAbtb && debug_s1UseUras),
      ("fallThrough", !s1_taken)
    )
  )
  XSPerfAccumulate("s3_use_ras", s3_fire && s3_taken && s3_useRas)
  XSPerfAccumulate("s3_use_ittage", s3_fire && s3_taken && !s3_useRas && s3_useIttage)
  XSPerfAccumulate("s3_use_mbtb_tage", s3_fire && s3_firstBlock.attribute.isConditional)

  XSPerfSeqAccumulate(
    "finalPred_s1",
    s3_fire && !s3_s2Override && !s3_override,
    BpuPredictionSource.Stage1.getValidSeq(s3_perfMeta.bpSource.s1Source)
  )

  XSPerfSeqAccumulate(
    "finalPred_s2",
    s3_fire && s3_s2Override && !s3_override,
    BpuPredictionSource.Stage2.getValidSeq(s3_perfMeta.bpSource.s2Source)
  )

  XSPerfSeqAccumulate(
    "finalPred_s3",
    s3_fire && s3_override,
    BpuPredictionSource.Stage3.getValidSeq(s3_perfMeta.bpSource.s3Source)
  )

  XSPerfAccumulate("s1Invalid", !s1_valid)

  // taken mismatch
  private val perf_s2TakenSourceVec = BpuPredictionSource.Stage2.getValidSeq(
    s2_predictionSource,
    exclude = Set("Fallthrough"),
    thisPrefix = "s2"
  )
  private val perf_s3TakenSourceVec = BpuPredictionSource.Stage3.getValidSeq(
    s3_perfMeta.bpSource.s3Source,
    exclude = Set("Fallthrough"),
    thisPrefix = "s3"
  )
  private val perf_s2S1TakenSourceVec = BpuPredictionSource.Stage1.getValidSeq(
    s2_s1PredictionSource,
    exclude = Set("Fallthrough"),
    thisPrefix = "s1"
  )
  private val perf_s3S2TakenSourceVec = BpuPredictionSource.Stage2.getValidSeq(
    s3_perfMeta.bpSource.s2Source,
    exclude = Set("Fallthrough"),
    thisPrefix = "s2"
  )

  XSPerfSeqAccumulate(
    "s2Override_takenMismatch_s1fall_s2taken",
    perf_s2Override && s2_taken && !s2_s1FirstBlock.taken,
    perf_s2TakenSourceVec
  )

  XSPerfSeqAccumulate(
    "s2Override_takenMismatch_s1taken_s2fall",
    perf_s2Override && !s2_taken && s2_s1FirstBlock.taken,
    perf_s2S1TakenSourceVec
  )

  XSPerfSeqAccumulate(
    "s2Override_positionMismatch",
    perf_s2Override && s2_taken && s2_s1FirstBlock.taken &&
      s2_firstBlock.cfiPosition =/= s2_s1FirstBlock.cfiPosition,
    perf_s2S1TakenSourceVec
  )

  XSPerfSeqAccumulate(
    "s2Override_attributeMismatch",
    perf_s2Override && s2_taken && s2_s1FirstBlock.taken &&
      s2_firstBlock.cfiPosition === s2_s1FirstBlock.cfiPosition &&
      !(s2_firstBlock.attribute === s2_s1FirstBlock.attribute),
    perf_s2S1TakenSourceVec
  )

  XSPerfSeqAccumulate(
    s"s3Override_takenMismatch_s2fall_s3taken",
    perf_s3Override && !s3_s2FirstBlock.taken && s3_firstBlock.taken,
    perf_s3TakenSourceVec
  )

  XSPerfSeqAccumulate(
    s"s3Override_takenMismatch_s2taken_s3fall",
    perf_s3Override && !s3_firstBlock.taken && s3_s2FirstBlock.taken,
    perf_s3S2TakenSourceVec
  )

  // position mismatch
  XSPerfSeqAccumulate(
    s"s3Override_positionMismatch",
    perf_s3Override &&
      s3_firstBlock.taken && s3_s2FirstBlock.taken &&
      s3_firstBlock.cfiPosition =/= s3_s2FirstBlock.cfiPosition,
    perf_s3S2TakenSourceVec
  )

  // attribute mismatch
  XSPerfSeqAccumulate(
    s"s3Override_attributeMismatch",
    perf_s3Override &&
      s3_firstBlock.taken && s3_s2FirstBlock.taken &&
      s3_firstBlock.cfiPosition === s3_s2FirstBlock.cfiPosition &&
      !(s3_firstBlock.attribute === s3_s2FirstBlock.attribute),
    perf_s3S2TakenSourceVec
  )

  // target mismatch
  // S2 leaves the S1 target in effect unless it overrides. Match both the
  // comparison fields and source attribution to the first block S3 replaces.
  private val perf_s3PreviousFirstBlock = Mux(s3_s2Override, s3_s2FirstBlock, s3_s1FirstBlock)
  private val perf_s3PreviousTakenSourceVec = BpuPredictionSource.Stage1.getValidSeq(
    s3_perfMeta.bpSource.s1Source,
    exclude = Set("Fallthrough"),
    thisPrefix = "s1"
  ).map { case (name, valid) =>
    name -> (!s3_s2Override && valid)
  } ++ perf_s3S2TakenSourceVec.map { case (name, valid) =>
    name -> (s3_s2Override && valid)
  }
  private val perf_fullTakenSourceVec = BpuPredictionSource.Stage3.getValidSeq(
    s3_perfMeta.bpSource.s3Source,
    thatSeq = perf_s3PreviousTakenSourceVec,
    exclude = Set("Fallthrough"),
    thisPrefix = "s3"
  )

  XSPerfSeqAccumulate(
    s"s3Override_targetMismatch",
    perf_s3Override &&
      s3_firstBlock.taken && perf_s3PreviousFirstBlock.taken &&
      s3_firstBlock.cfiPosition === perf_s3PreviousFirstBlock.cfiPosition &&
      s3_firstBlock.attribute === perf_s3PreviousFirstBlock.attribute &&
      s3_targetDiff,
    perf_fullTakenSourceVec
  )

  /* *** perf train *** */
  private val t0_mispredictBranch = train.mispredictBranch
  private val t0_mbtbMeta         = train.meta.mbtb
  private val t0_branches         = train.branches
  private val t0_mbtbHit          = t0_mbtbMeta.entries.flatten.map(_.hit(t0_mispredictBranch.bits)).reduce(_ || _)

  XSPerfSeqAccumulate(
    "train",
    io.fromFtq.train.valid,
    Seq(
      ("total", io.fromFtq.train.ready),
      ("stall", !io.fromFtq.train.ready),
      ("stall_tage", !tage.io.trainReady),
      ("stall_sc", !sc.io.trainReady),
      ("stall_ittage", !ittage.io.trainReady),
      ("stall_tage_only", !tage.io.trainReady && sc.io.trainReady && ittage.io.trainReady),
      ("stall_sc_only", tage.io.trainReady && !sc.io.trainReady && ittage.io.trainReady),
      ("stall_ittage_only", tage.io.trainReady && sc.io.trainReady && !ittage.io.trainReady)
    )
  )
  XSPerfSeqAccumulate(
    "train_branch",
    io.fromFtq.train.fire,
    Seq(
      ("total", true.B, PopCount(t0_branches.map(_.valid))),
      ("direct", true.B, PopCount(t0_branches.map(b => b.valid && b.bits.attribute.isDirect))),
      ("otherIndirect", true.B, PopCount(t0_branches.map(b => b.valid && b.bits.attribute.isOtherIndirect))),
      ("call", true.B, PopCount(t0_branches.map(b => b.valid && b.bits.attribute.isCall))),
      ("return", true.B, PopCount(t0_branches.map(b => b.valid && b.bits.attribute.isReturn))),
      ("conditional", true.B, PopCount(t0_branches.map(b => b.valid && b.bits.attribute.isConditional)))
    )
  )
  XSPerfSeqAccumulate(
    "train_mispredict",
    io.fromFtq.train.fire && t0_mispredictBranch.valid,
    Seq(
      ("total", true.B),
      ("direct", t0_mispredictBranch.bits.attribute.isDirect),
      ("otherIndirect", t0_mispredictBranch.bits.attribute.isOtherIndirect),
      ("call", t0_mispredictBranch.bits.attribute.isCall),
      ("return", t0_mispredictBranch.bits.attribute.isReturn),
      ("conditional", t0_mispredictBranch.bits.attribute.isConditional),
      ("conditional_because_mbtb_miss", t0_mispredictBranch.bits.attribute.isConditional && !t0_mbtbHit)
    )
  )
}
