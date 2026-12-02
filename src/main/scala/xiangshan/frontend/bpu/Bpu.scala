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
import utils.EnumUInt
import xiangshan.TopDownCounters
import xiangshan.frontend.BpuToFtqIO
import xiangshan.frontend.FtqToBpuIO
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

  private def predictors: Seq[BasePredictor] = Seq(
    fallThrough,
    ubtb,
    abtb,
    utage,
    uras,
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

  private val s1_prediction = Wire(new Prediction)
  private val s2_prediction = Wire(new Prediction)
  private val s3_prediction = Wire(new Prediction)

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
  fastTrain.bits.branch.fromPrediction(s3_prediction, s3_override)
  fastTrain.bits.abtbMeta  := s3_abtbMeta
  fastTrain.bits.utageMeta := s3_utageMeta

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

  Seq(abtb.io, utage.io).foreach { io =>
    io.redirect        := redirect.valid
    io.bpuS2Override   := s2_override
    io.bpuS3Override   := s3_override
    io.newStartPc      := s1_prediction.target
    io.overrideStartPc := Mux(s3_override, s3_prediction.target, s2_prediction.target)
  }

  io.fromFtq.train.ready := predictors.map(_.io.trainReady).reduce(_ && _)

  /* *** predictor specific inputs *** */
  abtb.io.normalPathHist := phr.io.oldFoldedPhr
  abtb.io.debug_bpuS2StartPc.foreach(_ := s2_startPc.get)
  abtb.io.debug_bpuS3StartPc.foreach(_ := s3_startPc.get)

  utage.io.fromAheadBtb     := abtb.io.toMicroTage
  utage.io.normalPathHist   := phr.io.oldFoldedPhr
  utage.io.s1PathHist       := phr.io.s1_foldedPhr
  utage.io.overridePathHist := Mux(s3_override, phr.io.s3_foldedPhr, phr.io.s2_foldedPhr)

  uras.io.specIn.startPc                  := s1_startPc.get
  uras.io.specIn.cfiPosition              := s1_prediction.cfiPosition
  uras.io.specIn.attribute                := s1_prediction.attribute
  uras.io.hasRedirect                     := redirect.valid
  uras.io.s2OverrideData.valid            := s2_override
  uras.io.s2OverrideData.bits.startPc     := s2_startPc.get
  uras.io.s2OverrideData.bits.attribute   := s2_prediction.attribute
  uras.io.s2OverrideData.bits.cfiPosition := s2_prediction.cfiPosition
  uras.io.s3OverrideData.valid            := s3_override
  uras.io.s3OverrideData.bits.startPc     := s3_startPc.get.toUInt
  uras.io.s3OverrideData.bits.attribute   := s3_prediction.attribute
  uras.io.s3OverrideData.bits.cfiPosition := s3_prediction.cfiPosition
  uras.io.fullRetAddr                     := ras.io.topRetAddr

  ras.io.redirect                := redirect
  ras.io.commit                  := commit
  ras.io.specIn.valid            := s3_fire
  ras.io.specIn.bits.startPc     := s3_startPc.get.toUInt
  ras.io.specIn.bits.attribute   := s3_prediction.attribute
  ras.io.specIn.bits.cfiPosition := s3_prediction.cfiPosition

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
  s1_prediction := Mux(
    s1_abtbValid,
    Mux(s1_abtbResult.taken, s1_abtbResult, fallThrough.io.prediction),
    Mux(s1_ubtbPrediction.taken, s1_ubtbPrediction, fallThrough.io.prediction)
  )

  private val s1_taken = s1_prediction.taken
  private val useAbtb  = s1_abtbValid && s1_abtbResult.taken
  // Only the selected conditional branch can use micro-TAGE's direction.
  private val s1_abtbUseUtage = s1_abtbFirstTakenBr.attribute.isConditional &&
    Mux1H(s1_abtbFirstTakenBrOH, s1_utageHitMask)
  private val debug_s1UseUbtb      = s1_taken && !useAbtb
  private val debug_s1UseAbtb      = s1_taken && useAbtb && !s1_abtbUseUtage
  private val debug_s1UseAbtbUtage = s1_taken && useAbtb && s1_abtbUseUtage
  // Both BTB paths select the micro-RAS target for a return when it is available.
  // Check the selected S1 prediction so an unused BTB return cannot claim the target.
  private val debug_s1UseUras = s1_taken && s1_prediction.attribute.isReturn && uras.io.specOut.isCanUse

  s1_utageMeta := utage.io.meta.bits

  private val s2_s1Prediction = RegEnable(s1_prediction, s1_fire)

  s2_realUtageMeta := s2_utageMeta
  s2_realUtageMeta.abtbResult.zipWithIndex.foreach { case (result, idx) =>
    result.valid :=
      s2_utageMeta.abtbResult(idx).valid && (s2_utageMeta.abtbResult(idx).cfiPosition <= s2_s1Prediction.cfiPosition)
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

  s2_prediction       := Mux(s2_taken, s2_firstTakenBranch.bits, s2_fallThroughPrediction)
  s2_prediction.taken := s2_taken

  // S2 does not compare targets to avoid incorrectly overriding the S1 uRAS target with the MBTB target.
  s2_override := {
    // Precompute the override assuming each candidate is the first taken branch.
    val overrideCandidates = mbtb.io.result.map { entry =>
      val takenDiff     = !s2_s1Prediction.taken
      val positionDiff  = entry.bits.cfiPosition =/= s2_s1Prediction.cfiPosition
      val attributeDiff = entry.bits.attribute =/= s2_s1Prediction.attribute

      s2_valid && (takenDiff || positionDiff || attributeDiff)
    }

    val notTakenOverride = s2_valid && s2_s1Prediction.taken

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
  private val s3_s1Prediction   = RegEnable(s2_s1Prediction, s2_fire)
  private val s3_s2Override     = RegEnable(s2_override, s2_fire)
  private val s3_s2Prediction   = RegEnable(s2_prediction, s2_fire)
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

  s3_prediction       := Mux(s3_taken, s3_firstTakenBranch.bits, s3_fallThroughPrediction)
  s3_prediction.taken := s3_taken
  s3_prediction.target :=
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
    ittage.io.prediction.target =/= s3_s2Prediction.target,
    ittage.io.prediction.target =/= s3_s1Prediction.target
  )
  private val s3_rasTargetDiff = Mux(
    s3_s2Override,
    ras.io.topRetAddr =/= s3_s2Prediction.target,
    ras.io.topRetAddr =/= s3_s1Prediction.target
  )

  s3_override := {
    // Precompute the override assuming each candidate is the first taken branch.
    val (targetDiffCandidates, overrideCandidates) = s3_mbtbResult.zipWithIndex.map { case (entry, i) =>
      // Also detects an S2 prediction with no taken branch, whose one-hot mask is zero.
      val firstTakenBranchDiff = !s3_s2FirstTakenBranchOH(i)

      val useRas    = entry.bits.attribute.isReturn && ras.io.enable
      val useIttage = entry.bits.attribute.needIttage && ittage.io.prediction.hit

      // An S2 override already uses the MBTB target; changing candidates is detected above.
      val mbtbTargetDiff = !s3_s2Override && (entry.bits.targetLower =/= s3_s1Prediction.targetLower)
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

    val notTakenOverride = s3_valid && s3_s2Prediction.taken

    Mux1H(
      s3_firstTakenBranchOH.toSeq :+ !s3_taken,
      overrideCandidates :+ notTakenOverride
    )
  }

  private val s2_phrMeta = RegEnable(phr.io.phrMeta, s1_fire)
  private val s3_phrMeta = RegEnable(s2_phrMeta, s2_fire)

  private val s3_commonHRMeta = WireInit(0.U.asTypeOf(new CommonHRMeta))
  s3_commonHRMeta.ghr       := commonHR.io.s3ResolveMeta.ghr
  s3_commonHRMeta.bw        := commonHR.io.s3ResolveMeta.bw
  s3_commonHRMeta.imli      := commonHR.io.s3ResolveMeta.imli
  s3_commonHRMeta.hitMask   := commonHR.io.s3DedupHitMask
  s3_commonHRMeta.attribute := VecInit(s3_mbtbResult.map(_.bits.attribute))
  s3_commonHRMeta.position  := VecInit(s3_mbtbResult.map(_.bits.cfiPosition))

  private val s3_redirectMeta = Wire(new BpuRedirectMeta)
  s3_redirectMeta.phr          := s3_phrMeta
  s3_redirectMeta.commonHRMeta := s3_commonHRMeta
  s3_redirectMeta.ras          := ras.io.redirectMeta

  private val s3_resolveMeta = Wire(new BpuResolveMeta)
  s3_resolveMeta.mbtb     := RegEnable(mbtb.io.meta, s2_fire)
  s3_resolveMeta.tage     := RegEnable(tage.io.meta, s2_fire)
  s3_resolveMeta.sc       := sc.io.meta
  s3_resolveMeta.commonHR := commonHR.io.s3ResolveMeta
  s3_resolveMeta.ittage   := ittage.io.meta
  s3_resolveMeta.phr      := s3_phrMeta
  // s3_resolveMeta.debug_utage.foreach(_ := s3_utageMeta)
  s3_resolveMeta.utage := s3_utageMeta

  private val s3_commitMeta = Wire(new BpuCommitMeta)
  s3_commitMeta.ras       := ras.io.commitMeta
  s3_commitMeta.attribute := s3_prediction.attribute

  println(s"bpu redirect meta width: ${s3_redirectMeta.getWidth}")
  println(s"bpu resolve meta width: ${s3_resolveMeta.getWidth}")
  println(s"bpu commit meta width: ${s3_commitMeta.getWidth}")

  /* *** bpu to ftq io *** */
  io.toFtq.prediction.valid := s1_valid && s2_ready || s2_override || s3_override
  when(s3_override) {
    io.toFtq.prediction.bits.fromStage(s3_startPc.get, s3_prediction)
  }.elsewhen(s2_override) {
    io.toFtq.prediction.bits.fromStage(s2_startPc.get, s2_prediction)
  }.otherwise {
    io.toFtq.prediction.bits.fromStage(s1_startPc.get, s1_prediction)
  }
  io.toFtq.prediction.bits.s2Override := s2_override
  io.toFtq.prediction.bits.s3Override := s3_override

  // used for meta enqueue and override
  private val s2_ftqPtr = RegEnable(io.fromFtq.bpuPtr, s1_fire)
  private val s3_ftqPtr = RegEnable(s2_ftqPtr, s2_fire)
  io.toFtq.s2FtqPtr := s2_ftqPtr
  io.toFtq.s3FtqPtr := s3_ftqPtr

  io.toFtq.meta.valid             := s3_valid
  io.toFtq.meta.bits.redirectMeta := s3_redirectMeta
  io.toFtq.meta.bits.resolveMeta  := s3_resolveMeta
  io.toFtq.meta.bits.commitMeta   := s3_commitMeta

  /* *** s0_startPc selection *** */
  s0_startPc := MuxCase(
    s0_startPcReg.get,
    Seq(
      redirect.valid -> redirect.bits.target,
      s3_override    -> s3_prediction.target,
      s2_override    -> s2_prediction.target,
      s1_valid       -> s1_prediction.target
    )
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
  phr.io.train.s2.phrMeta       := s2_phrMeta
  phr.io.train.s2.prediction    := s2_prediction
  phr.io.train.s2.startPc       := s2_startPc.get.unGuard
  phr.io.train.s3.overrideValid := s3_override
  phr.io.train.s3.phrMeta       := s3_phrMeta
  phr.io.train.s3.prediction    := s3_prediction
  phr.io.train.s3.startPc       := s3_startPc.get.unGuard
  phr.io.s1Train.valid          := s1_fire
  phr.io.s1Train.startPc        := s1_startPc.get.unGuard
  phr.io.s1Train.prediction     := s1_prediction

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
  private val s1_cfiPc = getCfiPcFromPosition(s1_startPc.get, s1_prediction.cfiPosition)
  private val s1_imliTaken =
    s1_prediction.taken && s1_prediction.attribute.isConditional &&
      (s1_cfiPc.addr(CompareAddrLowWidth - 1, 0) > s1_prediction.target.addr(CompareAddrLowWidth - 1, 0))

  commonHR.io.stageCtrl                   := stageCtrl
  commonHR.io.s0_startPc.get              := s0_startPc.get.unGuard
  commonHR.io.s1_imliTaken                := s1_imliTaken
  commonHR.io.s2Update.isOverride         := s2_override
  commonHR.io.s2Update.startPc            := s2_startPc.get.unGuard
  commonHR.io.s2Update.prediction         := s2_prediction
  commonHR.io.s2Update.condHitMask        := s2_isCondVec
  commonHR.io.s2Update.positions          := VecInit(mbtb.io.result.map(_.bits.cfiPosition))
  commonHR.io.s2Update.targets            := VecInit(mbtb.io.result.map(_.bits.target.unGuard))
  commonHR.io.s3Update.isOverride         := s3_override
  commonHR.io.s3Update.startPc            := s3_startPc.get.unGuard
  commonHR.io.s3Update.prediction         := s3_prediction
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
  s3_perfMeta.s1Prediction        := s3_s1Prediction
  s3_perfMeta.s2Prediction        := s3_s2Prediction
  s3_perfMeta.s3Prediction        := s3_prediction
  s3_perfMeta.bpSource.s1Source   := s3_s1PredictionSource
  s3_perfMeta.bpSource.s2Source   := s3_s2PredictionSource
  s3_perfMeta.bpSource.s3Source   := s3_predictionSource
  s3_perfMeta.bpSource.s2Override := s3_s2Override
  s3_perfMeta.bpSource.s3Override := s3_override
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

  // S3 agrees with the original S1 prediction after S2 overrode it.
  private val perf_s2OverrideRevertedToS1 =
    s3_fire && !s3_flush && s3_s2Override && s3_override && s3_prediction === s3_s1Prediction
  private val perf_s2FastTakenWrong =
    (s3_s2Prediction.taken ^ s3_prediction.taken) ||
      (s3_s2Prediction.taken && s3_prediction.taken && s3_s2FirstTakenBranchOH.asUInt =/= s3_firstTakenBranchOH.asUInt)
  XSPerfAccumulate("s2Override_revertedToS1", perf_s2OverrideRevertedToS1)
  XSPerfAccumulate("s2Override_revertedToS1_by_fastTaken", perf_s2OverrideRevertedToS1 && perf_s2FastTakenWrong)

  XSPerfHistogram(
    "fetchBlockSize",
    Mux(
      io.toFtq.prediction.bits.taken,
      getFtqOffset(io.toFtq.prediction.bits.startPc, io.toFtq.prediction.bits.endPosition),
      FetchBlockInstNum.U
    ),
    toFtqFire,
    0,
    FetchBlockInstNum + 1
  )
  XSPerfSeqAccumulate(
    "s1_use",
    s1PredictionFire,
    Seq(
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
  XSPerfAccumulate("s3_use_mbtb_tage", s3_fire && s3_prediction.attribute.isConditional)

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

  // Credit the earliest stage whose full block prediction matches the result applied to the FTQ.
  private val perf_finalPrediction   = s3_perfMeta.bpPred
  private val perf_finalBlockValid   = s3_fire && !s3_flush
  private val perf_finalMatchesS1    = s3_s1Prediction === perf_finalPrediction
  private val perf_finalMatchesS2    = s3_s2Prediction === perf_finalPrediction
  private val perf_finalBlockFirstS1 = perf_finalBlockValid && perf_finalMatchesS1
  private val perf_finalBlockFirstS2 = perf_finalBlockValid && !perf_finalMatchesS1 && perf_finalMatchesS2
  private val perf_finalBlockFirstS3 = perf_finalBlockValid && !perf_finalMatchesS1 && !perf_finalMatchesS2

  private val perf_finalFallthrough = perf_finalBlockValid && !perf_finalPrediction.taken
  XSPerfAccumulate("finalBlockPred_total", perf_finalBlockValid)
  XSPerfAccumulate("finalBlockPred_fallthrough", perf_finalFallthrough)
  XSPerfAccumulate("finalBlockPred_first_s1", perf_finalBlockFirstS1)
  XSPerfAccumulate("finalBlockPred_first_s2", perf_finalBlockFirstS2)
  XSPerfAccumulate("finalBlockPred_first_s3", perf_finalBlockFirstS3)
  XSPerfAccumulate("finalBlockPred_first_s1_Fallthrough", perf_finalBlockFirstS1 && perf_finalFallthrough)
  XSPerfAccumulate("finalBlockPred_first_s2_Fallthrough", perf_finalBlockFirstS2 && perf_finalFallthrough)
  XSPerfAccumulate("finalBlockPred_first_s3_Fallthrough", perf_finalBlockFirstS3 && perf_finalFallthrough)

  private val perf_finalTaken        = perf_finalBlockValid && perf_finalPrediction.taken
  private val perf_finalTakenFirstS1 = perf_finalBlockFirstS1 && perf_finalPrediction.taken
  private val perf_finalTakenFirstS2 = perf_finalBlockFirstS2 && perf_finalPrediction.taken
  private val perf_finalTakenFirstS3 = perf_finalBlockFirstS3 && perf_finalPrediction.taken

  XSPerfAccumulate("finalTakenPred_total", perf_finalTaken)
  XSPerfAccumulate("finalTakenPred_first_s1", perf_finalTakenFirstS1)
  XSPerfAccumulate("finalTakenPred_first_s2", perf_finalTakenFirstS2)
  XSPerfAccumulate("finalTakenPred_first_s3", perf_finalTakenFirstS3)

  XSPerfSeqAccumulate(
    "finalTakenPred_first_s1",
    perf_finalTakenFirstS1,
    BpuPredictionSource.Stage1.getValidSeq(s3_perfMeta.bpSource.s1Source, exclude = Set("Fallthrough"))
  )
  XSPerfSeqAccumulate(
    "finalTakenPred_first_s2",
    perf_finalTakenFirstS2,
    BpuPredictionSource.Stage2.getValidSeq(s3_perfMeta.bpSource.s2Source, exclude = Set("Fallthrough"))
  )
  XSPerfSeqAccumulate(
    "finalTakenPred_first_s3",
    perf_finalTakenFirstS3,
    BpuPredictionSource.Stage3.getValidSeq(s3_perfMeta.bpSource.s3Source, exclude = Set("Fallthrough"))
  )

  locally {
    def fromS1[T <: Data](result: T): T = RegEnable(RegEnable(result, s1_fire), s2_fire)

    // Keep the S1 candidates and their directions before the first-taken selection. Match them
    // to MBTB by CFI position, since the predictors have different ways and result ordering.
    val s1AbtbBranches = VecInit(abtb.io.result.entries.zipWithIndex.map { case (entry, i) =>
      val branch = WireDefault(entry)
      branch.bits.taken := s1_abtbTakenMask(i)
      branch.bits.target := Mux(
        s1_abtbFirstTakenBrOH(i) && debug_s1UseUras,
        s1_abtbResult.target,
        entry.bits.target
      )
      branch
    })
    val s1UbtbBranch = Wire(Valid(new Prediction))
    s1UbtbBranch.valid := !s1_abtbValid && s1_ubtbPrediction.taken
    s1UbtbBranch.bits  := s1_ubtbPrediction

    val s1Branches = VecInit(s1AbtbBranches.toSeq :+ s1UbtbBranch)
    val s1Sources = VecInit(s1AbtbBranches.zipWithIndex.map { case (branch, i) =>
      MuxCase(
        BpuPredictionSource.Stage1.Abtb,
        Seq(
          (s1_abtbFirstTakenBrOH(i) && debug_s1UseUras)               -> BpuPredictionSource.Stage1.AbtbUras,
          (branch.bits.attribute.isConditional && s1_utageHitMask(i)) -> BpuPredictionSource.Stage1.AbtbUtage
        )
      )
    } :+ s1_predictionSource)
    val s3S1Branches = fromS1(s1Branches)
    val s3S1Sources  = fromS1(s1Sources)
    val s3AbtbRaw    = fromS1(abtb.io.result.entries)
    // The uBTB lane has no aBTB base direction and cannot be attributed to micro-TAGE.
    val s3S1BaseTaken = (s3AbtbRaw.map(_.bits.taken) :+ false.B).reverse
    val s3S2Taken    = RegEnable(s2_takenMask, s2_fire)
    val s3S2Tage     = RegEnable(VecInit(tage.io.prediction.fastTakenVec.map(_.valid)), s2_fire)

    val s3Valid = perf_finalBlockValid
    val hitBranches = s3_mbtbResult.zipWithIndex.map { case (entry, i) =>
      // Only count the predicted path through the first taken branch (inclusive).
      val inPredictedPrefix = !s3_taken || entry.bits.cfiPosition <= s3_firstTakenBranch.bits.cfiPosition
      // Count a duplicated position once. Prefer a taken entry, then break ties as CompareMatrix does.
      val taken = s3_takenMask(i)
      val preferredDuplicate = s3_mbtbResult.zipWithIndex.filter(_._2 != i).map { case (other, j) =>
        val preferred = s3_takenMask(j) && !taken || (j > i).B && s3_takenMask(j) === taken
        other.valid && other.bits.cfiPosition === entry.bits.cfiPosition && preferred
      }
      entry.valid && inPredictedPrefix && !VecInit(preferredDuplicate).asUInt.orR
    }

    val referenceTargets = s3_mbtbResult.zip(s3_firstTakenBranchOH).map { case (entry, firstTaken) =>
      Mux(firstTaken, s3_prediction.target, entry.bits.target)
    }

    def onStagePath(pred: Prediction, position: UInt, taken: Bool): Bool =
      Mux(taken, pred.taken && position === pred.cfiPosition, !pred.taken || position < pred.cfiPosition)

    val finalTarget = perf_finalPrediction.target
    // S2 does not override on a target-only difference. A matching MBTB target is not enough
    // if S2 left a different S1 target in effect, even when S3 later selects that MBTB target.
    val s2TargetRetained = s3_s2Prediction.target === finalTarget &&
      (s3_s2Override || s3_s1Prediction.target === finalTarget)
    val s2FirstTakenUsesTage = s3_s2Prediction.attribute.isConditional &&
      Mux1H(s3_s2FirstTakenBranchOH, s3S2Tage)

    val (branchSources, directionSources) = s3_mbtbResult.zipWithIndex.map { case (entry, i) =>
      val taken          = s3_takenMask(i)
      val firstTaken     = s3_firstTakenBranchOH(i)
      val position       = entry.bits.cfiPosition
      val s1PositionHits = s3S1Branches.map(b => b.valid && b.bits.cfiPosition === position)
      val s1TakenHits    = s1PositionHits.zip(s3S1Branches).map { case (hit, b) => hit && b.bits.taken }
      val s1MatchesOH = PriorityEncoderOH(Mux(
        VecInit(s1TakenHits).asUInt.orR,
        VecInit(s1TakenHits.reverse).asUInt,
        VecInit(s1PositionHits.reverse).asUInt
      )).asBools
      val s1Branch = Mux1H(s1MatchesOH, s3S1Branches.reverse)
      val matchesS1Direction = onStagePath(s3_s1Prediction, position, taken) && s1Branch.valid &&
        s1Branch.bits.attribute === entry.bits.attribute && s1Branch.bits.taken === taken
      val matchesS2Direction = onStagePath(s3_s2Prediction, position, taken) && Mux(
        taken,
        s3_s2Prediction.attribute === entry.bits.attribute,
        !s3S2Taken(i)
      )
      val matchesS1  = matchesS1Direction && (!taken || s1Branch.bits.target === finalTarget)
      val retainedS2 = matchesS2Direction && (!taken || s2TargetRetained)
      // An applied S2 override can cut off or change this branch before S3 restores it.
      // Do not revoke S1 credit merely because another branch in the same block changed.
      val retainedS1 = matchesS1 && (!s3_s2Override || retainedS2)

      val s1Source   = Mux1H(s1MatchesOH, s3S1Sources.reverse)
      val s2UsesTage = Mux(taken, s2FirstTakenUsesTage, s3_isCondVec(i) && s3S2Tage(i))
      val s2Source   = Mux(s2UsesTage, BpuPredictionSource.Stage2.Tage, BpuPredictionSource.Stage2.Mbtb)
      val s3UsesSc   = s3_isCondVec(i) && s3_scUsed(i)
      val s3HasTage  = s3_isCondVec(i) && s3_tagePrediction.takenVec(i).valid
      val s3Source = MuxCase(
        BpuPredictionSource.Stage3.Mbtb,
        Seq(
          (firstTaken && s3_useRas)                                -> BpuPredictionSource.Stage3.Ras,
          (firstTaken && s3_useIttage)                             -> BpuPredictionSource.Stage3.ITTage,
          s3UsesSc                                                -> BpuPredictionSource.Stage3.Sc,
          s3HasTage                                               -> BpuPredictionSource.Stage3.Tage
        )
      )
      val hit = hitBranches(i)
      val retained = (
        (hit && retainedS1, s1Source),
        (hit && !retainedS1 && retainedS2, s2Source),
        (hit && !retainedS1 && !retainedS2, s3Source)
      )

      // Target changes alone do not break direction retention.
      val directionHit = hit && s3_isCondVec(i)
      val directionS1   = directionHit && matchesS1Direction && (!s3_s2Override || matchesS2Direction)
      val directionS2   = directionHit && !directionS1 && matchesS2Direction
      val directionS3   = directionHit && !directionS1 && !directionS2
      val s1UsesUbtb = s1Source === BpuPredictionSource.Stage1.Ubtb ||
        s1Source === BpuPredictionSource.Stage1.UbtbUras
      val s1UsesUtage     = s1Source === BpuPredictionSource.Stage1.AbtbUtage
      val directionS1Utage = directionS1 && s1UsesUtage
      val directionS3Sc    = directionS3 && s3UsesSc
      // Use the same S1 match as attribution, even when multiple aBTB lanes have this position.
      val utageSameAsAbtbBase = s1Branch.bits.taken === Mux1H(s1MatchesOH, s3S1BaseTaken)
      val scSameAsTage        = s3_scTakenMask(i) === s3_tagePrediction.takenVec(i).bits
      val direction = Seq(
        "total"       -> directionHit,
        "s1"          -> directionS1,
        "s1_Ubtb"     -> (directionS1 && s1UsesUbtb),
        "s1_Abtb"     -> (directionS1 && !s1UsesUbtb && !s1UsesUtage),
        "s1_Utage"    -> directionS1Utage,
        "s2"          -> directionS2,
        "s2_FastTage" -> (directionS2 && s2UsesTage),
        "s2_Mbtb"     -> (directionS2 && !s2UsesTage),
        "s3"          -> directionS3,
        "s3_Sc"       -> directionS3Sc,
        "s3_Tage"     -> (directionS3 && !s3UsesSc && s3HasTage),
        "s3_Mbtb"     -> (directionS3 && !s3UsesSc && !s3HasTage)
      )
      val directionDetails = Seq(
        "s1_Utage_sameAsAbtbBase"   -> (directionS1Utage && utageSameAsAbtbBase),
        "s1_Utage_diffFromAbtbBase" -> (directionS1Utage && !utageSameAsAbtbBase),
        "s3_Sc_sameAsTage"          -> (directionS3Sc && s3HasTage && scSameAsTage),
        "s3_Sc_diffFromTage"        -> (directionS3Sc && s3HasTage && !scSameAsTage),
        "s3_Sc_noTage"              -> (directionS3Sc && !s3HasTage)
      )
      (retained, direction ++ directionDetails)
    }.unzip

    val takenHits = hitBranches.zip(s3_takenMask).map { case (hit, taken) => hit && taken }
    val numHitBranches = PopCount(hitBranches)
    XSPerfAccumulate("mbtbHitBranch_total", Mux(s3Valid, numHitBranches, 0.U))
    XSPerfAccumulate("mbtbHitBranch_taken", Mux(s3Valid, PopCount(takenHits), 0.U))
    // Fall-through supplies the block target, not the individual branch directions.
    XSPerfAccumulate("mbtbHitBranch_inFallthroughBlock", Mux(perf_finalFallthrough, numHitBranches, 0.U))

    // Compare SC with the TAGE output used by S3 (which may have selected the alternate).
    // This measures direction changes independently of earliest-source attribution and block overrides.
    val scUsedWithTage = hitBranches.zipWithIndex.map { case (hit, i) =>
      hit && s3_isCondVec(i) && s3_scUsed(i) && s3_tagePrediction.takenVec(i).valid
    }
    val scFlippedTage = scUsedWithTage.zipWithIndex.map { case (used, i) =>
      used && (s3_scTakenMask(i) =/= s3_tagePrediction.takenVec(i).bits)
    }
    val scFlippedTageToTaken    = scFlippedTage.zip(s3_scTakenMask).map { case (flip, taken) => flip && taken }
    val scFlippedTageToNotTaken = scFlippedTage.zip(s3_scTakenMask).map { case (flip, taken) => flip && !taken }
    XSPerfAccumulate("mbtbHitBranch_scUsedWithTage", Mux(s3Valid, PopCount(scUsedWithTage), 0.U))
    XSPerfAccumulate("mbtbHitBranch_scFlippedTage", Mux(s3Valid, PopCount(scFlippedTage), 0.U))
    XSPerfAccumulate("mbtbHitBranch_scFlippedTageToTaken", Mux(s3Valid, PopCount(scFlippedTageToTaken), 0.U))
    XSPerfAccumulate("mbtbHitBranch_scFlippedTageToNotTaken", Mux(s3Valid, PopCount(scFlippedTageToNotTaken), 0.U))

    directionSources.transpose.foreach { samples =>
      XSPerfAccumulate(s"mbtbHitBranch_direction_${samples.head._1}", Mux(s3Valid, PopCount(samples.map(_._2)), 0.U))
    }

    // Compare original subpredictor outputs even when the BPU selected another source.
    val s3UbtbRaw    = fromS1(ubtb.io.prediction)
    val s3UtageRaw   = fromS1(utage.io.prediction)
    val s3UrasValid  = fromS1(uras.io.enable && uras.io.specOut.isCanUse)
    val s3UrasTarget = fromS1(uras.io.specOut.retTarget)
    // SC has a raw direction for a conditional MBTB hit with a TAGE provider, before its confidence test.
    val s3ScProviderValid = RegEnable(
      VecInit(tage.io.toSc.providerTakenCtrVec.map(p => p.valid && sc.io.enable)),
      s2_fire
    )

    val comparisons = s3_mbtbResult.zipWithIndex.map { case (entry, i) =>
      val ref         = entry.bits
      val refTaken    = s3_takenMask(i)
      val refTarget   = referenceTargets(i)
      val isCond      = s3_isCondVec(i)
      val ubtbMatches = s3UbtbRaw.valid && s3UbtbRaw.bits.cfiPosition === ref.cfiPosition
      val abtbMatches = s3AbtbRaw.map(p => p.valid && p.bits.cfiPosition === ref.cfiPosition)
      // For duplicate S1 positions use the highest lane, separately for each predictor.
      val abtbHitOH = PriorityEncoderOH(VecInit(abtbMatches.reverse).asUInt).asBools
      val abtbPred  = Mux1H(abtbHitOH, s3AbtbRaw.reverse).bits
      val abtbTaken = abtbPred.attribute.isDirect || abtbPred.attribute.isIndirect ||
        (abtbPred.attribute.isConditional && abtbPred.taken)
      val utageMatches = s3AbtbRaw.indices.map { j =>
        abtbMatches(j) && s3AbtbRaw(j).bits.attribute.isConditional && s3UtageRaw.hitVec(j)
      }
      val utageHitOH = PriorityEncoderOH(VecInit(utageMatches.reverse).asUInt).asBools
      val utageTaken = Mux1H(utageHitOH, s3UtageRaw.takenVec.reverse)
      val s1HasReturn = (ubtbMatches && s3UbtbRaw.bits.attribute.isReturn) ||
        s3AbtbRaw.indices.map(j => abtbMatches(j) && s3AbtbRaw(j).bits.attribute.isReturn).reduce(_ || _)
      val fastTage = s3_tagePrediction.fastTakenVec(i)
      val tage     = s3_tagePrediction.takenVec(i)
      val mbtbTaken = s3_isJumpVec(i) || (isCond && ref.taken)

      def branchAgrees(pred: Prediction, taken: Bool): Bool =
        pred.attribute === ref.attribute && taken === refTaken && (!refTaken || pred.target === refTarget)

      Seq(
        ("s1_Ubtb", ubtbMatches, branchAgrees(s3UbtbRaw.bits, s3UbtbRaw.bits.taken)),
        ("s1_Abtb", abtbHitOH.reduce(_ || _), branchAgrees(abtbPred, abtbTaken)),
        ("s1_Utage", isCond && utageHitOH.reduce(_ || _), utageTaken === refTaken),
        ("s1_Uras", refTaken && ref.attribute.isReturn && s1HasReturn && s3UrasValid, s3UrasTarget === refTarget),
        ("s2_FastTage", isCond && fastTage.valid, fastTage.bits === refTaken),
        ("s2_Mbtb", true.B, branchAgrees(ref, mbtbTaken)),
        ("s3_Tage", isCond && tage.valid, tage.bits === refTaken),
        ("s3_Sc", isCond && s3ScProviderValid(i), s3_scTakenMask(i) === refTaken),
        ("s3_Ras", s3_firstTakenBranchOH(i) && s3_useRas, ras.io.topRetAddr === refTarget),
        ("s3_ITTage", s3_firstTakenBranchOH(i) && s3_useIttage, ittage.io.prediction.target === refTarget)
      ).map { case (source, valid, agrees) =>
        (source, hitBranches(i) && valid, hitBranches(i) && valid && agrees)
      }
    }

    // Classify by the S3 reference attribute, including when a candidate reports a different attribute.
    val branchTypes = s3_mbtbResult.map { entry =>
      val attr = entry.bits.attribute
      Seq(
        "conditional"      -> attr.isConditional,
        "direct_call"      -> (attr.isDirect && attr.isCall),
        "direct_jump"      -> (attr.isDirect && !attr.isCall),
        "indirect_call"    -> (attr.isIndirect && attr.isCall),
        "indirect_jump"    -> attr.isOtherIndirect,
        "indirect_ret"     -> (attr.isIndirect && attr.isReturn),
        "indirect_retcall" -> (attr.isIndirect && attr.isReturnAndCall),
        "other"            -> attr.isNone
      )
    }.transpose.map(types => (types.head._1, types.map(_._2)))

    def countSamples(name: String, samples: Seq[Bool]): Unit =
      XSPerfAccumulate(name, Mux(s3Valid, PopCount(samples), 0.U))

    def filterByType(samples: Seq[Bool], mask: Seq[Bool]): Seq[Bool] =
      samples.zip(mask).map { case (selected, inType) => selected && inType }

    def countSources(stage: String, sources: EnumUInt, branches: Seq[(Bool, UInt)]): Unit = {
      val bySource = branches.map { case (retained, source) =>
        sources.getValidSeq(source, exclude = Set("Fallthrough")).map { case (name, selected) =>
          (s"_$name", retained && selected)
        }
      }.transpose.map(hits => (hits.head._1, hits.map(_._2)))
      val samplesBySuffix = ("", branches.map(_._1)) +: bySource
      samplesBySuffix.foreach { case (suffix, samples) =>
        countSamples(s"mbtbHitBranch_retained_$stage$suffix", samples)
      }
      // Split the same exclusive stage/source attribution by the S3 reference type.
      branchTypes.foreach { case (kind, mask) =>
        samplesBySuffix.foreach { case (suffix, samples) =>
          countSamples(s"mbtbHitBranch_retained_${kind}_$stage$suffix", filterByType(samples, mask))
        }
      }
    }

    countSources("s1", BpuPredictionSource.Stage1, branchSources.map(_._1))
    countSources("s2", BpuPredictionSource.Stage2, branchSources.map(_._2))
    countSources("s3", BpuPredictionSource.Stage3, branchSources.map(_._3))
    branchTypes.foreach { case (kind, mask) =>
      countSamples(s"mbtbHitBranch_type_${kind}_total", filterByType(hitBranches, mask))
    }
    comparisons.transpose.foreach { samples =>
      val predictor = samples.head._1
      val prefix    = s"mbtbHitBranch_vsS3_$predictor"
      val valid     = samples.map(_._2)
      val matched   = samples.map(_._3)
      countSamples(s"${prefix}_valid", valid)
      countSamples(s"${prefix}_match", matched)

      val applicableTypes = predictor match {
        case "s1_Utage" | "s2_FastTage" | "s3_Tage" | "s3_Sc" => Set("conditional")
        case "s1_Uras" | "s3_Ras"                            => Set("indirect_ret")
        case "s3_ITTage"                                     => Set("indirect_call", "indirect_jump")
        case _                                               => branchTypes.map(_._1).toSet
      }
      branchTypes.filter { case (kind, _) => applicableTypes(kind) }.foreach { case (kind, mask) =>
        countSamples(s"${prefix}_${kind}_valid", valid.zip(mask).map { case (v, inType) => v && inType })
        countSamples(s"${prefix}_${kind}_match", matched.zip(mask).map { case (m, inType) => m && inType })
      }
    }
  }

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
    perf_s2Override && s2_taken && !s2_s1Prediction.taken,
    perf_s2TakenSourceVec
  )

  XSPerfSeqAccumulate(
    "s2Override_takenMismatch_s1taken_s2fall",
    perf_s2Override && !s2_taken && s2_s1Prediction.taken,
    perf_s2S1TakenSourceVec
  )

  XSPerfSeqAccumulate(
    "s2Override_positionMismatch",
    perf_s2Override && s2_taken && s2_s1Prediction.taken &&
      s2_prediction.cfiPosition =/= s2_s1Prediction.cfiPosition,
    perf_s2S1TakenSourceVec
  )

  XSPerfSeqAccumulate(
    "s2Override_attributeMismatch",
    perf_s2Override && s2_taken && s2_s1Prediction.taken &&
      s2_prediction.cfiPosition === s2_s1Prediction.cfiPosition &&
      !(s2_prediction.attribute === s2_s1Prediction.attribute),
    perf_s2S1TakenSourceVec
  )

  XSPerfSeqAccumulate(
    s"s3Override_takenMismatch_s2fall_s3taken",
    perf_s3Override && !s3_s2Prediction.taken && s3_prediction.taken,
    perf_s3TakenSourceVec
  )

  XSPerfSeqAccumulate(
    s"s3Override_takenMismatch_s2taken_s3fall",
    perf_s3Override && !s3_prediction.taken && s3_s2Prediction.taken,
    perf_s3S2TakenSourceVec
  )

  // position mismatch
  XSPerfSeqAccumulate(
    s"s3Override_positionMismatch",
    perf_s3Override &&
      s3_prediction.taken && s3_s2Prediction.taken &&
      s3_prediction.cfiPosition =/= s3_s2Prediction.cfiPosition,
    perf_s3S2TakenSourceVec
  )

  // attribute mismatch
  XSPerfSeqAccumulate(
    s"s3Override_attributeMismatch",
    perf_s3Override &&
      s3_prediction.taken && s3_s2Prediction.taken &&
      s3_prediction.cfiPosition === s3_s2Prediction.cfiPosition &&
      !(s3_prediction.attribute === s3_s2Prediction.attribute),
    perf_s3S2TakenSourceVec
  )

  // target mismatch
  // S2 leaves the S1 target in effect unless it overrides. Match both the
  // comparison fields and source attribution to the prediction S3 replaces.
  private val perf_s3PreviousPrediction = Mux(s3_s2Override, s3_s2Prediction, s3_s1Prediction)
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
      s3_prediction.taken && perf_s3PreviousPrediction.taken &&
      s3_prediction.cfiPosition === perf_s3PreviousPrediction.cfiPosition &&
      s3_prediction.attribute === perf_s3PreviousPrediction.attribute &&
      s3_targetDiff,
    perf_fullTakenSourceVec
  )

  locally {
    // A stage can change the target owner only by applying a different taken branch or full target.
    def sameTakenTarget(a: Prediction, b: Prediction): Bool =
      a.taken && b.taken && a.cfiPosition === b.cfiPosition && a.target === b.target

    val fromS3 = s3_override && !sameTakenTarget(perf_s3PreviousPrediction, s3_prediction)
    val fromS2 = !fromS3 && s3_s2Override && !sameTakenTarget(s3_s1Prediction, s3_s2Prediction)
    val fromS1 = !fromS3 && !fromS2

    val s1Source   = s3_perfMeta.bpSource
    val s1UsesUras = s1Source.s1UbtbUras || s1Source.s1AbtbUras

    val targetSources = Seq(
      "s1"        -> fromS1,
      "s1_Ubtb"   -> (fromS1 && s1Source.s1Ubtb),
      "s1_Abtb"   -> (fromS1 && !s1UsesUras && !s1Source.s1Ubtb),
      "s1_Uras"   -> (fromS1 && s1UsesUras),
      "s2"        -> fromS2,
      "s2_Mbtb"   -> fromS2,
      "s3"        -> fromS3,
      "s3_Ras"    -> (fromS3 && s3_useRas),
      "s3_ITTage" -> (fromS3 && !s3_useRas && s3_useIttage),
      "s3_Mbtb"   -> (fromS3 && !s3_useRas && !s3_useIttage)
    )
    XSPerfSeqAccumulate("finalTakenPred_target", perf_finalTaken, targetSources)

    // Use the type of the taken prediction applied to the FTQ, not the type at the target's source stage.
    val conditionalTaken = perf_finalTaken && perf_finalPrediction.attribute.isConditional
    XSPerfSeqAccumulate("finalTakenPred_target_conditional", conditionalTaken, ("total" -> true.B) +: targetSources)
  }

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
      ("stall", !io.fromFtq.train.ready)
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
