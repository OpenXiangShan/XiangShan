package xiangshan.backend.vector.Decoder

import chisel3._
import chisel3.util._
import freechips.rocketchip.diplomacy.{LazyModule, LazyModuleImp}
import org.chipsalliance.cde.config.Parameters
import utility._
import xiangshan._
import xiangshan.TopDownCounters._
import xiangshan.backend.Bundles._
import xiangshan.backend.{PipelineStallReason, StoreBubbleReason}
import xiangshan.backend.decode.DecodeDebug
import xiangshan.backend.decode.isa.Extensions._
import xiangshan.backend.fu.FuType
import xiangshan.backend.fu.NewCSR.{IcountEvent, IcountResponse}
import xiangshan.backend.fu.vector.Bundles.{Vl, Vstart}
import xiangshan.backend.fu.wrapper.CSRToDecode
import xiangshan.backend.rename.RatReadPort
import xiangshan.backend.vector.Decoder.Types.DecodeSelImm
import xiangshan.backend.vector.LatDecoder
import xiangshan.ExceptionNO._
import xiangshan.tracertl.TraceRTLChoose

class DecodeStage()(implicit p: Parameters) extends LazyModule {
  override def shouldBeInlined: Boolean = false

  lazy val module = new DecodeStageImp(this)(p)
}

class DecodeStageImp(
  override val wrapper: DecodeStage
)(
  implicit p: Parameters
) extends LazyModuleImp(wrapper)
  with HasXSParameter
  with HasPerfEvents {

  import DecodeStage._

  val in = IO(new In)
  val out = IO(new Out)

  val stallReason = IO(new Bundle {
    val in = Flipped(new StallReasonIO(DecodeWidth))
    val out = new StallReasonIO(RenameWidth)
  })

  require(DecodeWidth == RenameWidth)

  // io alias
  private val outReadys = out.uop.map(_.ready)
  private val inValids  = in.mop.map(_.valid)
  private val outValids = out.uop.map(_.valid)
  private val inValid   = VecInit(inValids).asUInt.orR
  private val outValid  = VecInit(outValids).asUInt.orR

  /** Assume number of ready channels be "RenameWidth" if the first output channel is ready. If not, assume that be 0 */
  val readyCounter = Mux(outReadys.head, RenameWidth.U, 0.U)

  val decodeChannels: DecodeChannels = Module(new DecodeChannels(
    mopWidth = DecodeWidth,
    uopWidth = RenameWidth,
    numM2M4M8Channel = (8, 8, 8),
  ))

  val debug_globalCounter = RegInit(0.U(XLEN.W))

  /** whether instruction decoded are illegal */
  // Register uop fire/exception/uopBits to cut timing path before trapInstInfo output
  val uopFire_reg   = RegNext(VecInit(out.uop.map(_.fire)))
  val uopExcII_reg  = RegNext(VecInit(out.uop.map(_.bits.exceptionVec(illegalInstr))))
  val uopExcVI_reg  = RegNext(VecInit(out.uop.map(_.bits.exceptionVec(virtualInstr))))
  val uopBits_reg   = RegNext(VecInit(out.uop.map(_.bits)))

  val isIllegalInstVec = VecInit(uopFire_reg.zip(uopExcII_reg).zip(uopExcVI_reg).map {
    case ((fire, excII), excVI) => fire && (excII || excVI)
  })
  val hasIllegalInst = isIllegalInstVec.reduce(_ || _)
  val illegalInst = PriorityMuxDefault(isIllegalInstVec.zip(uopBits_reg), 0.U.asTypeOf(new DecodeOutUop))

  val illegalTrapInstInfo = Wire(chiselTypeOf(out.toCSR.trapInstInfo.bits))
  illegalTrapInstInfo := DontCare
  illegalTrapInstInfo.fromDecodedInst(illegalInst)

  val redirect_reg = RegNext(in.redirect.valid)
  out.toCSR.trapInstInfo.valid := !redirect_reg && hasIllegalInst
  out.toCSR.trapInstInfo.bits  := illegalTrapInstInfo

  val debug = Module(new DecodeDebug)
  debug.in.singleStep := in.fromCSR.singlestep
  debug.in.trapTrigger := in.fromCSR.trapTrigger
  debug.in.debugMode := in.debugMode
  debug.in.redirect := in.redirect
  debug.in.replay := in.stepReplay
  debug.in.icount := in.icount
  debug.in.dispatched := in.debugDispatched
  debug.in.commit := in.commit
  debug.in.exception := in.exception
  out.icountEvent <> debug.out.icountEvent

  // Bind to the next accepted architectural instruction before uop selection
  // and buffering, so all uops split from a memory instruction keep its hint.
  val pendingNtl = RegInit(0.U.asTypeOf(Valid(NtlType())))
  val ntlAfterSlot = Wire(Vec(DecodeWidth + 1, Valid(NtlType())))
  ntlAfterSlot(0) := pendingNtl
  for (i <- in.mop.indices) {
    val ntlHint = decodeChannels.out.ntlHints(i)
    val ctrl = decodeChannels.in.mops(i).bits.ctrl
    ctrl.isNtlHint := ntlHint.valid
    ctrl.ntl := ntlAfterSlot(i)
    ntlAfterSlot(i + 1) := ntlAfterSlot(i)
    when(in.mop(i).fire) {
      ntlAfterSlot(i + 1) := ntlHint
    }
  }
  pendingNtl := ntlAfterSlot(DecodeWidth)
  when(in.redirect.valid) {
    pendingNtl.valid := false.B
  }

  for (i <- decodeChannels.in.mops.indices) {
    val inMopBits = in.mop(i).bits

    decodeChannels.in.redirect := in.redirect.valid
    decodeChannels.in.renameCanAccept := out.uop.head.ready
    decodeChannels.in.mops(i).valid := in.mop(i).valid && debug.out.allow(i)
    debug.in.mops(i).valid := in.mop(i).valid
    debug.in.mops(i).fire := in.mop(i).fire
    debug.in.mops(i).triggerAction := inMopBits.trigger
    decodeChannels.in.mops(i).bits.info match {
      case info =>
        info.rawInst := inMopBits.instr
        info.vtype   := inMopBits.vtype
        info.fromCSR := in.fromCSR
        info.vstart  := in.vstart
    }
    decodeChannels.in.mops(i).bits.ctrl match {
      case ctrl =>
        ctrl.foldpc           := inMopBits.foldpc
        ctrl.exceptionVec     := inMopBits.exceptionVec
        ctrl.satpFlushFirstFetchFault := inMopBits.satpFlushFirstFetchFault
        ctrl.isFetchMalAddr   := inMopBits.isFetchMalAddr
        ctrl.trigger          := debug.out.triggerAction(i)
        ctrl.debugSerial      := debug.out.serial
        ctrl.isRVC            := inMopBits.isRVC
        ctrl.predTaken        := inMopBits.predTaken
        ctrl.crossPageIPFFix  := inMopBits.crossPageIPFFix
        ctrl.ftqPtr           := inMopBits.ftqPtr
        ctrl.ftqOffset        := inMopBits.ftqOffset
        ctrl.isLastInFtqEntry := inMopBits.isLastInFtqEntry
        ctrl.vtype            := inMopBits.vtype
        ctrl.oldVType         := inMopBits.specvtype
        ctrl.rawInst          := inMopBits.instr
        ctrl.tracertlInfo.foreach(_ := inMopBits.tracertlInfo.get)
        ctrl.debug.foreach(_  := inMopBits.debug.get)
    }
  }

  in.mop.zipWithIndex.foreach {
    case (mop, i) =>
      mop.ready := decodeChannels.in.mops(i).ready && debug.out.allow(i)
  }

  out.uop.zipWithIndex.foreach { case (uop, i) =>
    val coUop = decodeChannels.out.uops(i)
    val mopInfo = coUop.bits.ctrl
    val uopInfo = coUop.bits.info

    uop.valid := coUop.valid
    uop.bits match {
      case bits =>
        bits.foldpc := mopInfo.foldpc
        bits.exceptionVec extendFrom mopInfo.exceptionVec
        bits.exceptionVec(illegalInstr) := mopInfo.exceptionVec(illegalInstr) || uopInfo.exceptionII
        bits.exceptionVec(virtualInstr) := uopInfo.exceptionVI
        bits.exceptionVec(breakPoint)   := TriggerAction.isException(mopInfo.trigger)
        bits.satpFlushFirstFetchFault := mopInfo.satpFlushFirstFetchFault
        bits.isFetchMalAddr := mopInfo.isFetchMalAddr
        bits.trigger := mopInfo.trigger
        bits.debugSerial := mopInfo.debugSerial
        bits.isRVC := mopInfo.isRVC
        bits.predTaken := mopInfo.predTaken
        bits.crossPageIPFFix := mopInfo.crossPageIPFFix
        bits.ftqPtr := mopInfo.ftqPtr
        bits.ftqOffset := mopInfo.ftqOffset
        bits.isLastInFtqEntry := mopInfo.isLastInFtqEntry
        bits.instr := mopInfo.rawInst
        bits.tracertlInfo.foreach(_ := mopInfo.tracertlInfo.get)
        bits.commitType := uopInfo.commitType
        bits.srcType :=
          Seq(uopInfo.src1Ren, uopInfo.src2Ren, uopInfo.src3Ren)
            .zip(Seq(uopInfo.src1Type, uopInfo.src2Type, uopInfo.src3Type))
            .map{ case (ren, typ) => Mux(ren, typ.toSrcType, SrcType.no) }
        bits.v0Ren := uopInfo.v0Ren
        bits.lsrc := Seq(uopInfo.lsrc1, uopInfo.lsrc2, uopInfo.lsrc3)
        bits.ldest := uopInfo.ldest
        bits.fuType := uopInfo.fuType
        bits.fuOpType := uopInfo.opcode
        bits.rfWen := uopInfo.gpWen
        bits.fpWen := uopInfo.fpWen
        bits.vecWen := uopInfo.vpWen
        bits.v0Wen := uopInfo.vpWen && uopInfo.ldest === 0.U
        bits.vlWen := uopInfo.vlWen
        bits.vlRen := uopInfo.vlRen
        bits.waitForward := uopInfo.noSpec
        bits.blockBackward := uopInfo.blockBack
        bits.flushPipe := uopInfo.flushPipe
        bits.canRobCompress := uopInfo.canRobCompress
        // Simple instructions may share a high-density CROB segment. Complex
        // scalar instructions retain their own segment and observation slot.
        // Software prefetches use the load pipeline without execution writeback or redirect.
        bits.simple := uopInfo.canRobCompress && in.fromCSR.custom.highDensityRobCompressionEnable &&
          (!FuType.isLoadStore(uopInfo.fuType) || bits.isSoftPrefetch) && !FuType.isBJU(uopInfo.fuType) &&
          !FuType.isAMO(uopInfo.fuType) && !FuType.isFence(uopInfo.fuType) &&
          !FuType.isCsr(uopInfo.fuType) && !FuType.isVset(uopInfo.fuType) &&
          !uopInfo.vpWen && !uopInfo.dirtyVs
        bits.selImm := Mux(uopInfo.selImm.valid, DecodeSelImm.toSelImm(uopInfo.selImm.bits), DecodeSelImm.NO)
        bits.imm := uopInfo.imm
        bits.src12Rev := uopInfo.src12Rev
        bits.frm := uopInfo.frm
        bits.vm := uopInfo.vm
        bits.vtype := mopInfo.vtype
        bits.oldVType := mopInfo.oldVType
        bits.vlsInstr := false.B // Todo: remove
        bits.fflagsWen := uopInfo.fflagsWen
        bits.vxsatWen := uopInfo.vxsatWen
        bits.dirtyVs := uopInfo.dirtyVs
        bits.isMove := uopInfo.isMove
        bits.isNtlHint := mopInfo.isNtlHint
        bits.ntl := mopInfo.ntl
        bits.uopIdx := uopInfo.uopIdx
        bits.uopSplitType := 0.U // Todo: remove
        bits.isVset := uopInfo.isVset
        bits.firstUop := uopInfo.isFirstUop
        bits.lastUop := uopInfo.isLastUop
        bits.isJ := uopInfo.isJ
        bits.isJr := uopInfo.isJr
        bits.numWB := uopInfo.numWb +& 1.U
        bits.latency := LatDecoder(bits.fuType, bits.fuOpType)
        bits.debug.foreach{ x =>
          x.pc := mopInfo.debug.get.pc
          x.debug_seqNum.seqNum := mopInfo.debug.get.debug_seqNum.seqNum
          x.debug_seqNum.uopIdx := uopInfo.uopIdx
        }
        // TraceRTL raises every traced exception as an illegal instruction
        bits.tracertlInfo.foreach { t =>
          bits.exceptionVec := 0.U.asTypeOf(bits.exceptionVec)
          bits.exceptionVec(illegalInstr) := t.hasException
        }
    }
  }

  for (i <- out.uop.indices) {
    out.intRat(i)(0).addr := out.uop(i).bits.lsrc(0)
    out.intRat(i)(1).addr := out.uop(i).bits.lsrc(1)
    out.intRat(i).foreach(_.hold := !out.uop(i).ready)

    out.fpRat(i)(0).addr := out.uop(i).bits.lsrc(0)
    out.fpRat(i)(1).addr := out.uop(i).bits.lsrc(1)
    out.fpRat(i)(2).addr := out.uop(i).bits.lsrc(2)
    out.fpRat(i).foreach(_.hold := !out.uop(i).ready)

    out.vecRat(i)(0).addr := out.uop(i).bits.lsrc(0) // vs1
    out.vecRat(i)(1).addr := out.uop(i).bits.lsrc(1) // vs2
    out.vecRat(i)(2).addr := out.uop(i).bits.lsrc(2) // old_vd
    out.vecRat(i).foreach(_.hold := !out.uop(i).ready)

    out.vlRat(i).addr := Vl_IDX.U
    out.vlRat(i).hold := !out.uop(i).ready
  }

  out.toFrontend.canAccept := !in.redirect.valid && out.uop.head.ready
  dontTouch(out.toFrontend.canAccept)

  val inValidVec = in.mop.map(_.valid)
  val inReadyVec = in.mop.map(_.ready)
  val outFireVec = out.uop.map(_.ready).zip(in.toRenameValid).map { case (ready, valid) => ready && valid }
  val outAllFire = outFireVec.zip(in.toRenameValid).map { case (fire, valid) => !valid || fire }.reduce(_ && _)
  val outHasValidAllFire = in.toRenameValid.reduce(_ || _) && outAllFire

  val frontendStall = !inValidVec.reduce(_ || _)
  val frontendBubble = !inValidVec.reduce(_ && _) && !frontendStall
  val decodeStall = !inReadyVec.head
  val debugRedirect = RegEnable(in.redirect.bits, in.redirect.valid)
  val decodeStallReason = MuxCase(BackendOtherCoreStall.id.U, Seq(
    (in.isResumeVType && debugRedirect.debugIsCtrl) -> ControlRecoveryStall.id.U,
    (in.isResumeVType && debugRedirect.debugIsMemVio) -> MemVioRecoveryStall.id.U,
    in.isResumeVType -> OtherRecoveryStall.id.U,
  ))
  val redirectReason = MuxCase(OtherRedirectStall.id.U, Seq(
    in.redirect.bits.debugIsCtrl -> ControlRedirectStall.id.U,
    in.redirect.bits.debugIsMemVio -> MemVioRedirectStall.id.U,
  ))

  for (i <- 0 until RenameWidth) {
    val frontendReason = Mux(
      stallReason.in.reason(i) === NoStall.id.U,
      FrontendOtherCoreStall.id.U,
      stallReason.in.reason(i)
    )
    val bubbleStore = Module(new StoreBubbleReason(log2Ceil(NumStallReasons.id)))
    // A buffered UOP tail can leave output slots empty even when all MOP inputs are empty.
    val bufferedUopTail = frontendStall && outValid && !out.uop(i).valid
    bubbleStore.io.bubbleValid := !inValidVec(i) && (frontendBubble || bufferedUopTail)
    bubbleStore.io.bubbleReason := frontendReason
    bubbleStore.io.redirect := in.redirect.valid
    bubbleStore.io.reasonFire := outHasValidAllFire && !decodeStall

    val reasonPipe = Module(new PipelineStallReason(log2Ceil(NumStallReasons.id)))
    reasonPipe.io.rightFire := outFireVec(i)
    reasonPipe.io.rightHasFire := outHasValidAllFire
    reasonPipe.io.prePipeStall := frontendStall
    reasonPipe.io.prePipeStallReason := frontendReason
    reasonPipe.io.prePipeBubble := bubbleStore.io.outReasonValid
    reasonPipe.io.prePipeBubbleReason := bubbleStore.io.outReason
    reasonPipe.io.redirect := in.redirect.valid
    reasonPipe.io.redirectReason := redirectReason
    reasonPipe.io.currentPipeStall := decodeStall
    reasonPipe.io.currentPipeStallReason := decodeStallReason
    reasonPipe.io.currentPipeBubble := false.B
    reasonPipe.io.currentPipeBubbleReason := NoStall.id.U

    stallReason.out.reason(i) := reasonPipe.io.outReason
  }

  val inFires = in.mop.map(_.fire)
  val outFires = out.uop.map(_.fire)
  val recoveryFlag = RegInit(false.B)
  when (in.redirect.valid) {
    recoveryFlag := true.B
  }.elsewhen(VecInit(inFires).asUInt.orR) {
    recoveryFlag := false.B
  }

  XSPerfAccumulate("in_valid_count", PopCount(inValids))
  XSPerfAccumulate("in_fire_count", PopCount(inFires))
  XSPerfAccumulate("in_valid_not_ready_count", PopCount(in.mop.map(x => x.valid && !x.ready)))
  XSPerfAccumulate("stall_cycle", in.mop.head.valid && !in.mop.head.ready)
  XSPerfAccumulate("wait_cycle", !in.mop.head.valid && out.uop.head.ready)
  XSPerfAccumulate("inst_spec", PopCount(inFires))
  XSPerfAccumulate("recovery_bubble", recoveryFlag)

  XSPerfHistogram("in_valid_range", PopCount(inValids), true.B, 0, DecodeWidth + 1, 1)
  XSPerfHistogram("in_fire_range", PopCount(inFires), true.B, 0, DecodeWidth + 1, 1)
  XSPerfHistogram("out_valid_range", PopCount(outValids), true.B, 0, DecodeWidth + 1, 1)
  XSPerfHistogram("out_fire_range", PopCount(outFires), true.B, 0, DecodeWidth + 1, 1)

  val fusionValid = VecInit(in.fusion.map(x => GatedValidRegNext(x)))
  val inValidNotReady = in.mop.map(in => GatedValidRegNext(in.valid && !in.ready))
  val frontendStallReg = GatedValidRegNext(!in.mop.head.valid && in.mop.head.ready)
  val backendStall = GatedValidRegNext(in.mop.head.valid && !in.mop.head.ready)
  val perfEvents = Seq(
    ("decoder_fused_instr",  PopCount(fusionValid)),
    ("decoder_wait_instr",   PopCount(inValidNotReady)),
    ("decoder_stall_cycle",  inValid && !out.uop.head.ready),
    ("decoder_utilization",  PopCount(inValids)),
    ("frontend_stall_cycle", frontendStallReg),
    ("backend_stall_cycle",  backendStall),
    ("INST_SPEC",            PopCount(inFires)),
    ("RECOVERY_BUBBLE",      recoveryFlag)
  )
  generatePerfEvent()
}

object DecodeStage {
  class In(implicit p: Parameters) extends XSBundle {
    val stepReplay = Input(Bool())
    val redirect = Input(ValidIO(new Redirect))
    val isResumeVType = Input(Bool())
    val toRenameValid = Input(Vec(RenameWidth, Bool()))

    // The ready of mop means this mop is accepted by DecodeStage
    // Ready signal depends on valid
    val mop = Vec(DecodeWidth, Flipped(DecoupledIO(new DecodeInUop)))
    // from FusionDecoder
    val fusion = Vec(DecodeWidth - 1, Input(Bool()))

    // from CSR
    val fromCSR = Input(new CSRToDecode)
    val vstart = Input(Vstart())
    val debugMode = Input(Bool())
    val icount = Input(new IcountResponse)
    val debugDispatched = Input(Bool())
    val commit = Input(Bool())
    val exception = Flipped(Valid(new ExceptionInfo))
  }

  class Out(implicit p: Parameters) extends XSBundle {
    // params alias
    private val numIntRegSrc = backendParams.numIntRegSrc
    private val numIntRatPorts = numIntRegSrc
    private val numFpRegSrc = backendParams.numFpRegSrc
    private val numFpRatPorts = numFpRegSrc
    private val numVecRegSrc = backendParams.numVecRegSrc
    private val numVecRatPorts = numVecRegSrc

    // to Rename
    val uop = Vec(DecodeWidth, DecoupledIO(new DecodeOutUop))
    val icountEvent = Valid(new IcountEvent)

    // to RAT
    val intRat = Vec(RenameWidth, Vec(numIntRatPorts, Flipped(new RatReadPort(log2Ceil(IntLogicRegs)))))
    val fpRat = Vec(RenameWidth, Vec(numFpRatPorts, Flipped(new RatReadPort(log2Ceil(FpLogicRegs)))))
    val vecRat = Vec(RenameWidth, Vec(numVecRatPorts, Flipped(new RatReadPort(log2Ceil(VecLogicRegs)))))
    val vlRat = Vec(RenameWidth, Flipped(new RatReadPort(log2Ceil(VlLogicRegs))))

    val toFrontend = Output(new Bundle {
      val canAccept = Bool()
    })

    val toCSR = new Bundle {
      val trapInstInfo = ValidIO(new TrapInstInfo)
    }
  }
}
