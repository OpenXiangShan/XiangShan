/***************************************************************************************
 * Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
 * Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
 * Copyright (c) 2020-2021 Peng Cheng Laboratory
 *
 * XiangShan is licensed under Mulan PSL v2.
 * You can use this software according to the terms and conditions of the Mulan PSL v2.
 * You may obtain a copy of Mulan PSL v2 at:
 *          http://license.coscl.org.cn/MulanPSL2
 *
 * THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
 * EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
 * MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
 *
 * See the Mulan PSL v2 for more details.
 ***************************************************************************************/

package xiangshan.backend

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import difftest.plugin.topdown.{TopdownRobInfo, TopdownRobInfoCollect}
import utility.{XSPerfAccumulate, XSPerfLevel, XSPerfRolling}
import xiangshan._
import xiangshan.TopDownCounters._
import xiangshan.backend.Bundles.IQCancelSource
import xiangshan.backend.float.FltRegionImp
import xiangshan.backend.fu.FuType
import xiangshan.backend.vector.VecRegionImp

class RegionTopdownIQStats(iqNum: Int, maxIQSize: Int) extends Bundle {
  val validNum = Vec(iqNum, UInt(maxIQSize.U.getWidth.W))
  val enqHasIssued = Vec(iqNum, Bool())
}

class TopdownDecodeSample(implicit p: Parameters) extends XSBundle {
  private val reasonW = log2Ceil(TopDownCounters.NumStallReasons.id)
  private val cntW = DecodeWidth.U.getWidth
  val frontendReason = Vec(DecodeWidth, UInt(reasonW.W))
  val decodeBufValid0 = Bool()
  val decodeBufHasNotAccept = Bool()
  val decodeBufAcceptNum = UInt(cntW.W)
  val decodeFromFrontendHasNotAccept = Bool()
  val decodeFromFrontendAcceptNum = UInt(cntW.W)
  val inValid = Vec(DecodeWidth, Bool())
  val inReady = Vec(DecodeWidth, Bool())
  val outValid = Vec(RenameWidth, Bool())
  val outReady = Vec(RenameWidth, Bool())
  val toRenameValid = Vec(RenameWidth, Bool())
  val redirectValid = Bool()
  val redirectIsCtrl = Bool()
  val redirectIsMemVio = Bool()
  val isResumeVType = Bool()
  val fusionValid = Vec(RenameWidth - 1, Bool())
}

class TopdownRenameSample(implicit p: Parameters) extends XSBundle {
  val inValid = Vec(RenameWidth, Bool())
  val inReady = Vec(RenameWidth, Bool())
  val outReady = Vec(RenameWidth, Bool())
  val redirectValid = Bool()
  val redirectIsCtrl = Bool()
  val redirectIsMemVio = Bool()
  val recStall = Bool()
  val intFlStall = Bool()
  val fpFlStall = Bool()
  val vecFlStall = Bool()
  val vlFlStall = Bool()
}

class TopdownDispatchSample(issueQueueNum: Int)(implicit p: Parameters) extends XSBundle {
  val inValid = Vec(RenameWidth, Bool())
  val inReady = Vec(RenameWidth, Bool())
  val fired = Vec(RenameWidth, Bool())
  val fuTypes = Vec(RenameWidth, FuType())
  val uopSelIQ = Vec(RenameWidth, Vec(issueQueueNum, Bool()))
  val issueQueueStallVec = Vec(RenameWidth, Bool())
  val dispatchlsqBubbleVec = Vec(RenameWidth, Bool())
  val fromRenameFutypeNotOverIQ = Vec(RenameWidth, Bool())
  val fromRenameFutypeOvecIQEnqBandwidth = Vec(RenameWidth, Bool())
  val blockedByWaitForward = Vec(RenameWidth, Bool())
  val notBlockedByPrevious = Vec(RenameWidth, Bool())
  val isWaitForwardOrBlockBackward = Bool()
  val enqRobCanAccept = Bool()
  val lsqCanAccept = Bool()
  val lqStall = Bool()
  val sqStall = Bool()
  val redirectValid = Bool()
  val toRenameAllFire = Bool()
}

class TopdownRobSample(implicit p: Parameters) extends XSBundle {
  val entryValid = Vec(RobSize, Bool())
  val entryWritebacked = Vec(RobSize, Bool())
  val entryAlloc = Vec(RobSize, Bool())
  val entryFuType = Vec(RobSize, FuType())
  val deqPtr = UInt(log2Ceil(RobSize).W)
  val ldReason = UInt(log2Ceil(TopDownCounters.NumStallReasons.id).W)
  val robTrueCommit = UInt(64.W)
  val hasWaitForward = Bool()
  val hasBlockBackward = Bool()
}

private class RobTopdownEntry(implicit p: Parameters) extends XSBundle {
  val fuType = FuType()
  val topdownIssued = Bool()
  val topdownCanceled = Bool()
  val topdownRobHead = Bool()
  val topdownIdealIssue = Bool()
  val topdownIssueTime = UInt(XLEN.W)
  val topdownLastIssueTime = UInt(XLEN.W)
  val topdownRobHeadTime = UInt(XLEN.W)
  val topdownIdealIssueTime = UInt(XLEN.W)
  val topdownCancelSource = IQCancelSource()
  val topdownCancelTimeVec = Vec(IQCancelSource.num, UInt(XLEN.W))
  val topdownCancelTimeFixVec = Vec(IQCancelSource.num, UInt(XLEN.W))
}

/**
 * Top-down stall-reason attribution across Int/FP/Vec Regions, ROB, Rename, and Dispatch.
 * Runs entirely inside Verification.Debug so base RTL contains no TopDown DPI helpers,
 * stall-reason pipelines, or cross-block TopDown wires.
 */
object BackendTopdown {
  def apply(
    intRegion: Region,
    fpRegion: FltRegionImp,
    vecRegion: VecRegionImp,
    ctrlBlock: CtrlBlockImp,
    clock: Clock,
    reset: Reset,
  )(implicit p: Parameters): Unit = {
    import utility.VerificationLayers.tap

    val coreParams = p(XSCoreParamsKey)
    val backendParams = coreParams.backendParams
    val DecodeWidth = coreParams.DecodeWidth
    val RenameWidth = coreParams.RenameWidth
    val RobSize = coreParams.RobSize
    val reasonW = log2Ceil(TopDownCounters.NumStallReasons.id)

    val rob = tap(ctrlBlock.topdownRobSample.get)
    val decode = Wire(new TopdownDecodeSample)
    decode := tap(ctrlBlock.topdownDecodeSample.get)
    val rename = tap(ctrlBlock.topdownRenameSample.get)
    val dispatch = tap(ctrlBlock.topdownDispatchSample.get)
    val intIQStats = tap(intRegion.topdownIQStats.get)
    val fpIQStats = tap(fpRegion.topdownIQStats.get)
    val vecIQStats = tap(vecRegion.topdownIQStats.get)
    val iqInfoSource = tap(intRegion.topdownIQInfo.get) ++ tap(fpRegion.topdownIQInfo.get)
    require(
      backendParams.iqEntryNum == iqInfoSource.size,
      s"ROB TopDown IQ entries: ${backendParams.iqEntryNum}, Int + FP entries: ${iqInfoSource.size}",
    )

    // 1. ROB head stall reason
    val allRobIssueParams = backendParams.allIssueParams.filter(_.StdCnt == 0)
    val allRobExuParams = allRobIssueParams.flatMap(_.exuBlockParams)
    val sortedRobFuConfigs = allRobExuParams.flatMap(_.fuConfigs).distinct.sortBy(_.fuType.id)
    val sortedFulatency = sortedRobFuConfigs.map(_.latency.latencyVal.getOrElse(4).asUInt)
    val bypassLatency = 3.U
    val writeBackLatency = 1.U

    val robTopdown = Reg(Vec(RobSize, new RobTopdownEntry))
    val topdownRobInfoCollect = utility.VerificationLayers.module(
      new TopdownRobInfoCollect(backendParams.iqEntryNum, RobSize)
    )
    topdownRobInfoCollect.io.in.zip(iqInfoSource).foreach { case (sink, source) =>
      sink.valid := source.valid
      sink.robIdx := source.bits.robIdx.value
      sink.robFlag := source.bits.robIdx.flag
      sink.issued := source.bits.issued
      sink.cancelSource := source.bits.cancelSource
      sink.idealIssueTime := source.bits.idealIssueTime
    }
    val topdownRobCandidate = topdownRobInfoCollect.io.out

    for (i <- 0 until RobSize) {
      when(rob.entryAlloc(i)) {
        val debug = robTopdown(i)
        debug.fuType := rob.entryFuType(i)
        debug.topdownIssued := false.B
        debug.topdownCanceled := false.B
        debug.topdownRobHead := false.B
        debug.topdownIdealIssue := false.B
        debug.topdownIssueTime := 0.U
        debug.topdownLastIssueTime := 0.U
        debug.topdownRobHeadTime := 0.U
        debug.topdownIdealIssueTime := 0.U
        debug.topdownCancelSource := IQCancelSource.none
        debug.topdownCancelTimeVec.foreach(_ := 0.U)
        debug.topdownCancelTimeFixVec.foreach(_ := 0.U)
      }
      when(rob.entryValid(i)) {
        val debug = robTopdown(i)
        val hasWriteBack = rob.entryWritebacked(i)
        val isRobHead = i.U === rob.deqPtr

        val topdownIQInfoCandidate = Mux(
          topdownRobCandidate(i).valid,
          topdownRobCandidate(i),
          0.U.asTypeOf(new TopdownRobInfo),
        )
        val topdownIQInfoValid = topdownIQInfoCandidate.valid
        val topdownIQIssued = topdownIQInfoCandidate.issued
        val topdownIQIdealIssue = topdownIQInfoCandidate.idealIssueTime
        val topdownIQCancelSource = topdownIQInfoCandidate.cancelSource

        val topdownIssuedUpdate = topdownIQIssued || debug.topdownIssued
        val topdownCanceled = !topdownIQIssued && debug.topdownIssued && topdownIQInfoValid &&
          topdownIQCancelSource =/= IQCancelSource.none
        val topdownCanceledUpdate = topdownCanceled || debug.topdownCanceled
        val topdownRobHeadUpdate = isRobHead || debug.topdownRobHead
        val topdownIdealIssueUpdate = topdownIQIdealIssue || debug.topdownIdealIssue
        val topdownCancelSrcUpdate = Mux(topdownCanceled, topdownIQCancelSource, debug.topdownCancelSource)
        val topdownCancelTimeUpdate = topdownCanceled

        debug.topdownCanceled := topdownCanceledUpdate
        debug.topdownIssued := topdownIssuedUpdate
        debug.topdownRobHead := topdownRobHeadUpdate
        debug.topdownIdealIssue := topdownIdealIssueUpdate
        debug.topdownIssueTime := Mux(hasWriteBack, 0.U, debug.topdownIssueTime +& topdownIssuedUpdate)
        debug.topdownLastIssueTime := Mux(
          hasWriteBack,
          0.U,
          Mux(topdownCanceled, 0.U, debug.topdownLastIssueTime +& topdownIssuedUpdate),
        )
        debug.topdownRobHeadTime := Mux(hasWriteBack, 0.U, debug.topdownRobHeadTime +& topdownRobHeadUpdate)
        debug.topdownIdealIssueTime := Mux(
          hasWriteBack,
          0.U,
          Mux(
            topdownIQIdealIssue && !debug.topdownIdealIssue,
            1.U,
            debug.topdownIdealIssueTime +& debug.topdownIdealIssue,
          ),
        )
        debug.topdownCancelSource := topdownCancelSrcUpdate
        debug.topdownCancelTimeVec.zipWithIndex.foreach { case (cancelTime, index) =>
          val cancelMatch = topdownCancelSrcUpdate === index.asUInt
          cancelTime := Mux(
            hasWriteBack,
            0.U,
            Mux(
              topdownCanceled && cancelMatch,
              debug.topdownCancelTimeVec(index) + debug.topdownLastIssueTime + 1.U,
              debug.topdownCancelTimeVec(index) +& (cancelMatch & topdownCancelTimeUpdate),
            ),
          )
        }
      }
    }

    val deqValid = rob.entryValid(rob.deqPtr)
    val deqDebug = robTopdown(rob.deqPtr)
    val deqEntryNormalLatency = Mux1H(deqDebug.fuType, sortedFulatency) +& bypassLatency +& writeBackLatency
    val issueTime = deqDebug.topdownIssueTime
    val lastIssueTime = deqDebug.topdownLastIssueTime
    val idealIssueTime = deqDebug.topdownIdealIssueTime
    val robHeadTime = deqDebug.topdownRobHeadTime

    val headCandidate = topdownRobCandidate(rob.deqPtr)
    val headIssued = headCandidate.issued && headCandidate.valid

    when(deqValid) {
      assert(issueTime >= lastIssueTime)
      assert(issueTime <= idealIssueTime)
    }

    val waitTime = idealIssueTime - robHeadTime
    val idealWaitTime = idealIssueTime - issueTime
    val robHeadFutype = deqDebug.fuType
    val robHeadExecStall = deqValid && (lastIssueTime > deqEntryNormalLatency) && (lastIssueTime > waitTime)
    val robHeadNotIssued = deqValid && (!deqDebug.topdownIssued && !headIssued)
    val robHeadIssueCancel = deqValid && deqDebug.topdownCanceled && (issueTime > deqEntryNormalLatency)
    val robHeadIssueDelay = deqValid && (idealIssueTime > deqEntryNormalLatency) && (robHeadTime < idealWaitTime)
    val robHeadExecStallReason = MuxCase(OtherNotReadyStall.id.U, Seq(
      FuType.isAMO(robHeadFutype)     -> AtomicStall.id.U,
      FuType.isStore(robHeadFutype)   -> StoreStall.id.U,
      FuType.isLoad(robHeadFutype)    -> rob.ldReason,
      FuType.isDivSqrt(robHeadFutype) -> DivStall.id.U,
      FuType.isInt(robHeadFutype)     -> IntNotReadyStall.id.U,
      FuType.isFArith(robHeadFutype)  -> FPNotReadyStall.id.U,
    ))

    val cancelTimeVec = deqDebug.topdownCancelTimeVec
    val cancelTimeFixVec = deqDebug.topdownCancelTimeFixVec
    val fixedCancelTimeVec = cancelTimeVec.zip(cancelTimeFixVec).map { case (time, fix) =>
      Mux(time < fix, 0.U, Mux((time === fix) && time.orR, 1.U, time - fix))
    }
    val maxCancelTime = fixedCancelTimeVec.reduce((a, b) => Mux(a > b, a, b))
    val maxCancelTimeVec = VecInit(fixedCancelTimeVec.map(_ === maxCancelTime)).asUInt
    val lastMaxCancelTimeOH = Reverse(PriorityEncoderOH(Reverse(maxCancelTimeVec)))
    val lastMaxIdx = OHToUInt(lastMaxCancelTimeOH)
    val cancelTimeFixUpdateVec = VecInit(cancelTimeFixVec.zip(lastMaxCancelTimeOH.asBools).map {
      case (time, hit) => time +& hit
    })
    val cancelStallReason = MuxCase(IssueCancelStallOther.id.U, Seq(
      IQCancelSource.isog0(lastMaxIdx) -> IssueCancelStallOg0.id.U,
      IQCancelSource.isog1(lastMaxIdx) -> IssueCancelStallOg1.id.U,
      IQCancelSource.isld(lastMaxIdx)  -> IssueCancelStallLd.id.U,
      IQCancelSource.isst(lastMaxIdx)  -> IssueCancelStallSt.id.U,
    ))
    deqDebug.topdownCancelTimeFixVec := cancelTimeFixUpdateVec

    val robHeadStall = robHeadExecStall || robHeadNotIssued || robHeadIssueCancel || robHeadIssueDelay
    val robHeadStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      robHeadNotIssued   -> RobHeadNotIssued.id.U,
      robHeadExecStall   -> robHeadExecStallReason,
      robHeadIssueDelay  -> IssueDelayStall.id.U,
      robHeadIssueCancel -> cancelStallReason,
    ))

    // 2. Decode and Rename stall/bubble propagation and recovery counters
    val decodeBufReason = Reg(Vec(DecodeWidth, UInt(reasonW.W)))
    for (i <- 0 until DecodeWidth) {
      when(decode.decodeBufValid0 && decode.decodeBufHasNotAccept) {
        decodeBufReason(i) := Mux(
          decode.decodeBufAcceptNum + i.U < DecodeWidth.U,
          decodeBufReason(decode.decodeBufAcceptNum + i.U),
          BackendOtherCoreStall.id.U,
        )
      }.elsewhen(!decode.decodeBufValid0 && decode.decodeFromFrontendHasNotAccept) {
        decodeBufReason(i) := Mux(
          decode.decodeFromFrontendAcceptNum + i.U < DecodeWidth.U,
          decode.frontendReason(decode.decodeFromFrontendAcceptNum + i.U),
          BackendOtherCoreStall.id.U,
        )
      }
    }

    val decodeInReason = Mux(decode.decodeBufValid0, decodeBufReason, decode.frontendReason)
    val decodeOutFireVec = decode.outReady.zip(decode.toRenameValid).map { case (ready, valid) => ready && valid }
    val decodeOutAllFire = decodeOutFireVec.zip(decode.toRenameValid).map { case (fire, valid) => !valid || fire }.reduce(_ && _)
    val decodeOutHasValidAllFire = decode.toRenameValid.reduce(_ || _) && decodeOutAllFire
    val decodeOutValid = decode.outValid.asUInt.orR
    val frontendStall = !decode.inValid.asUInt.orR
    val frontendBubble = !decode.inValid.asUInt.andR && !frontendStall
    val decodeInputStall = !decode.inReady.head
    val decodeDebugRedirectIsCtrl = RegEnable(decode.redirectIsCtrl, decode.redirectValid)
    val decodeDebugRedirectIsMemVio = RegEnable(decode.redirectIsMemVio, decode.redirectValid)
    val decodeStageStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      (decode.isResumeVType && decodeDebugRedirectIsCtrl) -> ControlRecoveryStall.id.U,
      (decode.isResumeVType && decodeDebugRedirectIsMemVio) -> MemVioRecoveryStall.id.U,
      decode.isResumeVType -> OtherRecoveryStall.id.U,
    ))
    val decodeRedirectReason = MuxCase(OtherRedirectStall.id.U(reasonW.W), Seq(
      decode.redirectIsCtrl -> ControlRedirectStall.id.U,
      decode.redirectIsMemVio -> MemVioRedirectStall.id.U,
    ))

    val decodeOutReason = Wire(Vec(RenameWidth, UInt(reasonW.W)))
    for (i <- 0 until RenameWidth) {
      val frontendReason = Mux(
        decodeInReason(i) === NoStall.id.U,
        FrontendOtherCoreStall.id.U,
        decodeInReason(i),
      )
      val decodeBubbleStore = utility.VerificationLayers.module(new StoreBubbleReason(reasonW))
      val bufferedUopTail = frontendStall && decodeOutValid && !decode.outValid(i)
      decodeBubbleStore.io.bubbleValid := !decode.inValid(i) && (frontendBubble || bufferedUopTail)
      decodeBubbleStore.io.bubbleReason := frontendReason
      decodeBubbleStore.io.redirect := decode.redirectValid
      decodeBubbleStore.io.reasonFire := decodeOutHasValidAllFire && !decodeInputStall

      val decodeReasonPipe = utility.VerificationLayers.module(new PipelineStallReason(reasonW))
      decodeReasonPipe.io.rightFire := decodeOutFireVec(i)
      decodeReasonPipe.io.rightHasFire := decodeOutHasValidAllFire
      decodeReasonPipe.io.prePipeStall := frontendStall
      decodeReasonPipe.io.prePipeStallReason := frontendReason
      decodeReasonPipe.io.prePipeBubble := decodeBubbleStore.io.outReasonValid
      decodeReasonPipe.io.prePipeBubbleReason := decodeBubbleStore.io.outReason
      decodeReasonPipe.io.redirect := decode.redirectValid
      decodeReasonPipe.io.redirectReason := decodeRedirectReason
      decodeReasonPipe.io.currentPipeStall := decodeInputStall
      decodeReasonPipe.io.currentPipeStallReason := decodeStageStallReason
      decodeReasonPipe.io.currentPipeBubble := false.B
      decodeReasonPipe.io.currentPipeBubbleReason := NoStall.id.U

      decodeOutReason(i) := decodeReasonPipe.io.outReason
    }

    val decodeToRenameReason = WireInit(decodeOutReason)
    for (i <- 0 until RenameWidth - 1) {
      when(decode.fusionValid(i)) {
        decodeToRenameReason(i + 1) := TopDownCounters.FusionBubble.id.U
      }
    }

    val renameOutValidVec = dispatch.inValid
    val renameOutFireVec = rename.outReady.zip(renameOutValidVec).map { case (ready, valid) => ready && valid }
    val decodeStall = !rename.inValid.reduce(_ || _)
    val decodeBubble = !rename.inValid.reduce(_ && _) && !decodeStall
    val renameStageStall = !(rename.inReady.reduce(_ || _))
    val outHasValidAllFire = renameOutValidVec.reduce(_ || _) && dispatch.toRenameAllFire

    val decodeBubbleValidVec = WireInit(VecInit.fill(RenameWidth)(false.B))
    val decodeBubbleReasonVec = Wire(Vec(RenameWidth, UInt(reasonW.W)))
    for (i <- 0 until RenameWidth) {
      val bubbleStore = utility.VerificationLayers.module(new StoreBubbleReason(reasonW))
      bubbleStore.io.bubbleValid := decodeBubble && !rename.inValid(i)
      bubbleStore.io.bubbleReason := decodeToRenameReason(i)
      bubbleStore.io.redirect := rename.redirectValid
      bubbleStore.io.reasonFire := outHasValidAllFire && !renameStageStall

      decodeBubbleValidVec(i) := bubbleStore.io.outReasonValid
      decodeBubbleReasonVec(i) := bubbleStore.io.outReason
    }

    val redirectStall = rename.redirectValid
    val ctrlRedirectStall = rename.redirectIsCtrl
    val mvioRedirectStall = rename.redirectIsMemVio
    val otherRedirectStall = redirectStall && !(ctrlRedirectStall || mvioRedirectStall)
    val redirectStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      ctrlRedirectStall  -> ControlRedirectStall.id.U,
      mvioRedirectStall  -> MemVioRedirectStall.id.U,
      otherRedirectStall -> OtherRedirectStall.id.U,
    ))

    val ctrlRecStall = RegEnable(rename.redirectIsCtrl, rename.redirectValid)
    val mvioRecStall = RegEnable(rename.redirectIsMemVio, rename.redirectValid)
    val recStall = rename.recStall
    val otherRecStall = recStall && !(ctrlRecStall || mvioRecStall)
    val recStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      ctrlRecStall  -> ControlRecoveryStall.id.U,
      mvioRecStall  -> MemVioRecoveryStall.id.U,
      otherRecStall -> OtherRecoveryStall.id.U,
    ))
    XSPerfAccumulate("recovery_stall", recStall, XSPerfLevel.VERBOSE, Some(ctrlBlock.renameModule))
    XSPerfAccumulate("control_recovery_stall", ctrlRecStall && recStall, XSPerfLevel.VERBOSE, Some(ctrlBlock.renameModule))
    XSPerfAccumulate("mem_violation_recovery_stall", mvioRecStall && recStall, XSPerfLevel.VERBOSE, Some(ctrlBlock.renameModule))
    XSPerfAccumulate("other_recovery_stall", otherRecStall && recStall, XSPerfLevel.VERBOSE, Some(ctrlBlock.renameModule))

    val multiFlStall = PopCount(Cat(
      rename.intFlStall,
      rename.fpFlStall,
      rename.vecFlStall,
      rename.vlFlStall,
    )) > 1.U
    val freelistStall = rename.intFlStall || rename.fpFlStall || rename.vecFlStall || rename.vlFlStall
    val freelistStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      robHeadStall      -> robHeadStallReason,
      multiFlStall      -> MultiFlStall.id.U,
      rename.intFlStall -> IntFlStall.id.U,
      rename.fpFlStall  -> FpFlStall.id.U,
      rename.vecFlStall -> VecFlStall.id.U,
      rename.vlFlStall  -> VlFlStall.id.U,
    ))
    val renameStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      redirectStall -> redirectStallReason,
      recStall      -> recStallReason,
      freelistStall -> freelistStallReason,
    ))

    val renameOutStallReason = Wire(Vec(RenameWidth, UInt(reasonW.W)))
    for (idx <- 0 until RenameWidth) {
      val stallReasonPipe = utility.VerificationLayers.module(new PipelineStallReason(reasonW))
      stallReasonPipe.io.rightFire := renameOutFireVec(idx)
      stallReasonPipe.io.rightHasFire := outHasValidAllFire
      stallReasonPipe.io.prePipeStall := decodeStall
      stallReasonPipe.io.prePipeStallReason := decodeToRenameReason(idx)
      stallReasonPipe.io.prePipeBubble := decodeBubbleValidVec(idx)
      stallReasonPipe.io.prePipeBubbleReason := decodeBubbleReasonVec(idx)
      stallReasonPipe.io.redirect := redirectStall
      stallReasonPipe.io.redirectReason := redirectStallReason
      stallReasonPipe.io.currentPipeStall := renameStageStall
      stallReasonPipe.io.currentPipeStallReason := renameStallReason
      stallReasonPipe.io.currentPipeBubble := false.B
      stallReasonPipe.io.currentPipeBubbleReason := 0.U

      renameOutStallReason(idx) := stallReasonPipe.io.outReason
    }

    // 3. Dispatch stall/bubble attribution and TopDownCounters
    val allDispatchIssueParams = backendParams.allIssueParams.filter(x => x.StdCnt == 0 && x.VStdCnt == 0)
    val issueQueueNum = allDispatchIssueParams.size
    val maxIQSize = allDispatchIssueParams.map(_.numEntries).max + (if (coreParams.EnableDispatchIQBalanceOpt) 6 else 0)
    val iqSizeW = maxIQSize.U.getWidth

    val issueQueueSizeVec = VecInit(allDispatchIssueParams.map(param => (param.numEntries - param.numEnq).U(iqSizeW.W)))
    val issueQueueNumSeq = intIQStats.validNum.toSeq ++ fpIQStats.validNum.toSeq ++ vecIQStats.validNum.toSeq
    val issueQueueEnqHasIssuedSeq = intIQStats.enqHasIssued.toSeq ++ fpIQStats.enqHasIssued.toSeq ++ vecIQStats.enqHasIssued.toSeq
    require(issueQueueNumSeq.size == issueQueueNum, s"IQ stats size ${issueQueueNumSeq.size} != $issueQueueNum")
    val issueQueueNumVec = VecInit(issueQueueNumSeq.map(_.asTypeOf(UInt(iqSizeW.W))))
    val issueQueueEnqHasIssuedVec = VecInit(issueQueueEnqHasIssuedSeq.map(_.asBool))

    val fromRenameMapIQValidNumVec = VecInit((0 until RenameWidth).map(idx => Mux1H(dispatch.uopSelIQ(idx), issueQueueNumVec)))
    val fromRenameMapIQSizeVec = VecInit((0 until RenameWidth).map(idx => Mux1H(dispatch.uopSelIQ(idx), issueQueueSizeVec)))
    val fromRenameMapIQEnqHasIssuedVec = VecInit((0 until RenameWidth).map(idx => Mux1H(dispatch.uopSelIQ(idx), issueQueueEnqHasIssuedVec)))

    val fromRenameMapIQNotFull = VecInit((0 until RenameWidth).map { idx =>
      dispatch.inValid(idx) && (fromRenameMapIQValidNumVec(idx) <= fromRenameMapIQSizeVec(idx))
    })
    val fromRenameMapIQEnqHasIssuedNotFull = VecInit((0 until RenameWidth).map { idx =>
      fromRenameMapIQNotFull(idx) && fromRenameMapIQEnqHasIssuedVec(idx)
    })

    val fuTypes = dispatch.fuTypes
    val inValidVec = dispatch.inValid
    val inReadyVec = dispatch.inReady
    val firedVec = dispatch.fired
    val issueQueueStallVec = dispatch.issueQueueStallVec
    val dispatchlsqBubbleVec = dispatch.dispatchlsqBubbleVec
    val fromRenameFutypeNotOverIQ = dispatch.fromRenameFutypeNotOverIQ
    val fromRenameFutypeOvecIQEnqBandwidth = dispatch.fromRenameFutypeOvecIQEnqBandwidth
    val hasSpecialInst = rob.hasBlockBackward || rob.hasWaitForward

    val renameStall = !inValidVec.reduce(_ || _)
    val renameBubble = !inValidVec.reduce(_ && _) && !renameStall

    val dispatchStall = !(inReadyVec.reduce(_ || _))
    val robStall = !dispatch.isWaitForwardOrBlockBackward && !hasSpecialInst && !dispatch.enqRobCanAccept
    val lsqStall = !dispatch.lsqCanAccept
    val roblsqStall = robStall || lsqStall
    val roblsqStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      robHeadStall     -> robHeadStallReason,
      robStall         -> RobStall.id.U,
      dispatch.lqStall -> LqStall.id.U,
      dispatch.sqStall -> SqStall.id.U,
    ))

    val issueQueueStall = issueQueueStallVec(0)
    val issueQueueStallFutype = PriorityMux(issueQueueStallVec, fuTypes)
    val balanceDispatchStall = PriorityMux(issueQueueStallVec, fromRenameFutypeNotOverIQ)
    val balanceDispatchStallReason = MuxCase(OtherBalanceDispatchPolicyStall.id.U(reasonW.W), Seq(
      FuType.isAlu(issueQueueStallFutype)    -> BalanceDispatchPolicyStallAlu.id.U,
      FuType.isBJU(issueQueueStallFutype)    -> BalanceDispatchPolicyStallBrh.id.U,
      FuType.isInt(issueQueueStallFutype)    -> BalanceDispatchPolicyStallInt.id.U,
      FuType.isFArith(issueQueueStallFutype) -> BalanceDispatchPolicyStallFp.id.U,
      FuType.isVArith(issueQueueStallFutype) -> BalanceDispatchPolicyStallVec.id.U,
      FuType.isLoad(issueQueueStallFutype)   -> BalanceDispatchPolicyStallLoad.id.U,
      FuType.isStore(issueQueueStallFutype)  -> BalanceDispatchPolicyStallStore.id.U,
    ))
    val issueQueueStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      robHeadStall                          -> robHeadStallReason,
      fromRenameMapIQEnqHasIssuedNotFull(0) -> IQEnqPolicyStallIssued.id.U,
      fromRenameMapIQNotFull(0)             -> IQEnqPolicyStall.id.U,
      fromRenameFutypeNotOverIQ(0)          -> balanceDispatchStallReason,
      FuType.isAlu(issueQueueStallFutype)    -> IntIQFullStallAlu.id.U,
      FuType.isBJU(issueQueueStallFutype)    -> IntIQFullStallBrh.id.U,
      FuType.isInt(issueQueueStallFutype)    -> IntIQFullStallOther.id.U,
      FuType.isFArith(issueQueueStallFutype) -> FpIQFullStall.id.U,
      FuType.isVArith(issueQueueStallFutype) -> VecIQFullStall.id.U,
      FuType.isLoad(issueQueueStallFutype)   -> LoadIQFullStall.id.U,
      FuType.isStore(issueQueueStallFutype)  -> StoreIQFullStall.id.U,
      issueQueueStall                        -> OtherIQFullStall.id.U,
    ))

    val dispatchlsqStall = dispatchlsqBubbleVec.reduce(_ && _)
    val dispatchlsqStallFutype = PriorityMux(dispatchlsqBubbleVec, fuTypes)
    val dispatchlsqStallReason = MuxCase(NoStall.id.U(reasonW.W), Seq(
      robHeadStall                          -> robHeadStallReason,
      FuType.isLoad(dispatchlsqStallFutype) -> LqStall.id.U,
      FuType.isStore(dispatchlsqStallFutype) -> SqStall.id.U,
    ))

    val specialInstructionStall = hasSpecialInst || dispatch.blockedByWaitForward.reduce(_ || _)
    val dispatchStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      roblsqStall             -> roblsqStallReason,
      issueQueueStall         -> issueQueueStallReason,
      dispatchlsqStall        -> dispatchlsqStallReason,
      specialInstructionStall -> SpecialInsts.id.U,
    ))

    val dispatchBubble = !inReadyVec.reduce(_ && _) && !dispatchStall
    val dispatchBubbleValidReg = RegInit(VecInit.fill(RenameWidth)(false.B))
    val dispatchBubbleReasonVecReg = Reg(Vec(RenameWidth, UInt(reasonW.W)))

    val dispatchBandWidthPolicyBubble = PriorityMux(issueQueueStallVec, fromRenameFutypeOvecIQEnqBandwidth)
    val dispatchBandWidthPolicyBubbleFutype = PriorityMux(fromRenameFutypeOvecIQEnqBandwidth, fuTypes)
    val dispatchBandWidthPolicyBubbleReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
      FuType.isLoad(dispatchBandWidthPolicyBubbleFutype)  -> LoadDispatchPolicyStall.id.U,
      FuType.isStore(dispatchBandWidthPolicyBubbleFutype) -> StoreDispatchPolicyStall.id.U,
      dispatchBandWidthPolicyBubble                       -> OtherDispatchPolicyStall.id.U,
    ))

    val issueQueueEnqPolicyStallIssued = PriorityMux(issueQueueStallVec, fromRenameMapIQEnqHasIssuedNotFull)
    val issueQueueEnqPolicyStall = PriorityMux(issueQueueStallVec, fromRenameMapIQNotFull)
    val issueQueueBubbleReason = MuxCase(OtherBalanceDispatchPolicyStall.id.U(reasonW.W), Seq(
      robHeadStall                         -> robHeadStallReason,
      issueQueueEnqPolicyStallIssued       -> IQEnqPolicyStallIssued.id.U,
      issueQueueEnqPolicyStall             -> IQEnqPolicyStall.id.U,
      dispatchBandWidthPolicyBubble        -> dispatchBandWidthPolicyBubbleReason,
      balanceDispatchStall                 -> balanceDispatchStallReason,
      FuType.isAlu(issueQueueStallFutype)    -> IntIQFullStallAlu.id.U,
      FuType.isBJU(issueQueueStallFutype)    -> IntIQFullStallBrh.id.U,
      FuType.isInt(issueQueueStallFutype)    -> IntIQFullStallOther.id.U,
      FuType.isFArith(issueQueueStallFutype) -> FpIQFullStall.id.U,
      FuType.isVArith(issueQueueStallFutype) -> VecIQFullStall.id.U,
      FuType.isLoad(issueQueueStallFutype)   -> LoadIQFullStall.id.U,
      FuType.isStore(issueQueueStallFutype)  -> StoreIQFullStall.id.U,
    ))

    val dispatchlsqBubbleFutype = PriorityMux(dispatchlsqBubbleVec, fuTypes)
    val dispatchlsqBubbleReason = MuxCase(NoStall.id.U(reasonW.W), Seq(
      robHeadStall                           -> robHeadStallReason,
      FuType.isLoad(dispatchlsqBubbleFutype) -> LqStall.id.U,
      FuType.isStore(dispatchlsqBubbleFutype) -> SqStall.id.U,
    ))

    val specialInstructionBubbleVec = VecInit((dispatch.blockedByWaitForward zip dispatch.notBlockedByPrevious).map {
      case (a, b) => a | !b
    })
    val dispatchBubbleVec = VecInit(inReadyVec.map(!_))
    val allDispatchBubbleMatrix = VecInit(
      specialInstructionBubbleVec,
      VecInit(issueQueueStallVec.map(_.asBool)),
      VecInit(dispatchlsqBubbleVec.map(_.asBool)),
      dispatchBubbleVec,
    )
    val allDispatchReasonVec = VecInit(
      SpecialInsts.id.U(reasonW.W),
      issueQueueBubbleReason,
      dispatchlsqBubbleReason,
      BackendOtherCoreStall.id.U(reasonW.W),
    )

    val dispatchPriorityBubbleidx = PriorityEncoder(dispatchBubbleVec)
    val dispatchPriorityBubbleVec = allDispatchBubbleMatrix.map(bubbleVec => bubbleVec(dispatchPriorityBubbleidx))
    val dispatchPriorityBubbleReasonidx = PriorityEncoder(dispatchPriorityBubbleVec)
    val dispatchBubbleReason = allDispatchReasonVec(dispatchPriorityBubbleReasonidx)

    for (i <- 0 until RenameWidth) {
      when(dispatch.redirectValid || dispatch.toRenameAllFire) {
        dispatchBubbleValidReg(i) := false.B
        dispatchBubbleReasonVecReg(i) := NoStall.id.U
      }.elsewhen(i.asUInt < dispatchPriorityBubbleidx) {
        when(!dispatchBubbleValidReg(i)) {
          dispatchBubbleValidReg(i) := true.B
          dispatchBubbleReasonVecReg(i) := dispatchBubbleReason
        }
      }
    }

    val stallReason = Wire(Vec(RenameWidth, UInt(reasonW.W)))
    stallReason.zip(renameOutStallReason).zip(firedVec).zipWithIndex.foreach { case (((update, inReason), fire), idx) =>
      val inValid = inValidVec(idx)
      val prePipeStall = renameStall
      val prePipeStallReason = inReason
      val currentPipeStall = dispatchStall || dispatchBubble
      val currentPipeStallReason = MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
        dispatchStall  -> dispatchStallReason,
        dispatchBubble -> dispatchBubbleReason,
      ))
      val prePipeBubbleRelease = renameBubble && !inValid && (inReason =/= NoStall.id.U)
      val currentPipeBubbleRelease = !inValid && dispatchBubbleValidReg(idx)

      update := MuxCase(BackendOtherCoreStall.id.U(reasonW.W), Seq(
        fire                                                  -> NoStall.id.U,
        (prePipeStall && (prePipeStallReason =/= NoStall.id.U)) -> prePipeStallReason,
        currentPipeStall                                      -> currentPipeStallReason,
        prePipeBubbleRelease                                  -> inReason,
        currentPipeBubbleRelease                              -> dispatchBubbleReasonVecReg(idx),
      ))
    }

    TopDownCounters.values.foreach { ctr =>
      XSPerfAccumulate(
        ctr.toString(),
        PopCount(stallReason.map(_ === ctr.id.U)),
        XSPerfLevel.CRITICAL,
        Some(ctrlBlock.dispatchModule),
      )
    }

    TopDownCounters.values.foreach { ctr =>
      XSPerfRolling(
        "td_inst_" + ctr.toString(),
        PopCount(stallReason.map(_ === ctr.id.U)),
        rob.robTrueCommit,
        1000,
        clock,
        reset,
      )
    }

    val topDownRollingGranularity = 1000
    TopDownCounters.values.foreach { ctr =>
      XSPerfRolling(
        "td_cycle_" + ctr.toString(),
        PopCount(stallReason.map(_ === ctr.id.U)),
        topDownRollingGranularity,
        clock,
        reset,
      )
    }
  }
}
