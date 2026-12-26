package xiangshan.backend.trace

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.ZeroExt
import xiangshan.HasXSParameter
import xiangshan.frontend.ftq.FtqPtr

class TraceParams(
  val TraceGroupNum  : Int,
  val IaddrWidth     : Int,
  val PrivWidth      : Int,
  val ItypeWidth     : Int,
  val IlastsizeWidth : Int,
)

class TraceIO(implicit val p: Parameters) extends Bundle with HasXSParameter {
  val in = new Bundle {
    val fromEncoder              = Input(new FromEncoder)
    val fromRob                  = Flipped(new TraceBundle(hasIaddr = false, TraceCommitWidth, IretireWidthCommited))
    val fromRobIsSurvivingFormer = Input(Bool())
  }
  val out = new Bundle {
    val toPcMem                    = new TraceBundle(hasIaddr = false, TraceGroupNum, IretireWidthCompressed)
    val toEncoder                  = new TraceBundle(hasIaddr = false, TraceGroupNum, IretireWidthCompressed)
    val blockRobCommit             = Output(Bool())
    val oldestFtqIdx               = Output(Valid(new FtqPtr))
    val trapInFlight               = Output(Bool())
    val privChangeInFlight         = Output(Bool())
    val toEncoderIsSurvivingFormer = Output(Bool())
    val busy                       = Output(Bool())
  }
}

class Trace(implicit val p: Parameters) extends Module with HasXSParameter {
  val io = IO(new TraceIO)
  val (fromEncoder, fromRob, toPcMem, toEncoder) = (io.in.fromEncoder, io.in.fromRob, io.out.toPcMem, io.out.toEncoder)

  /**
   * stage 0: CommitInfo from rob
   */
  val blockCommit = Wire(Bool())
  io.out.blockRobCommit := blockCommit

  /**
   * stage 1: regNext(robCommitInfo)
   */
  val s1_in = fromRob
  val s1_out = WireInit(0.U.asTypeOf(s1_in))
  for (i <- s1_in.blocks.indices) {
    val s1_valid = RegInit(false.B)
    val s1_bits = RegInit(0.U.asTypeOf(s1_in.blocks(i).bits))
    when(!fromEncoder.enable) {
      s1_valid := false.B
    }.elsewhen(!blockCommit) {
      s1_valid := s1_in.blocks(i).valid
      when(s1_in.blocks(i).valid) {
        s1_bits := s1_in.blocks(i).bits
      }
    }
    s1_out.blocks(i).valid := fromEncoder.enable && s1_valid
    s1_out.blocks(i).bits := s1_bits
  }
  val s1_isSurvivingFormer = RegInit(false.B)
  val s1_hasTrap = RegInit(false.B)
  val s1_hasPrivChange = RegInit(false.B)
  when(!fromEncoder.enable) {
    s1_isSurvivingFormer := false.B
    s1_hasTrap := false.B
    s1_hasPrivChange := false.B
  }.elsewhen(!blockCommit) {
    s1_isSurvivingFormer := io.in.fromRobIsSurvivingFormer
    s1_hasTrap := VecInit(s1_in.blocks.map(b => b.valid && Itype.isTrap(b.bits.tracePipe.itype))).asUInt.orR
    s1_hasPrivChange := VecInit(
      s1_in.blocks.map(b => b.valid && Itype.isTrapOrXret(b.bits.tracePipe.itype))
    ).asUInt.orR
  }

  /**
   * stage 2: compress, s2_out(deq from traceBuffer) -> pcMem
   */
  val s2_in = s1_out
  val traceBuffer = Module(new TraceBuffer)
  traceBuffer.io.in.fromEncoder := fromEncoder
  traceBuffer.io.in.fromRob := s2_in
  traceBuffer.io.in.isSurvivingFormer := fromEncoder.enable && s1_isSurvivingFormer
  val s2_out_groups = traceBuffer.io.out.groups
  blockCommit := traceBuffer.io.out.blockCommit

  val s1ValidVec = VecInit(s1_out.blocks.map(_.valid))
  val s1HasValid = s1ValidVec.asUInt.orR
  val s1OldestFtqIdx = PriorityMux(s1ValidVec, s1_out.blocks.map(_.bits.ftqIdx.get))

  val s0ValidVec = VecInit(s1_in.blocks.map(_.valid))
  val s0HasValid = s0ValidVec.asUInt.orR
  val s0OldestFtqIdx = PriorityMux(s0ValidVec, s1_in.blocks.map(_.bits.ftqIdx.get))

  def selectOlderFtqIdx(a: (Bool, FtqPtr), b: (Bool, FtqPtr)): (Bool, FtqPtr) = {
    val pickA = a._1 && (!b._1 || (a._2 < b._2))
    (a._1 || b._1, Mux(pickA, a._2, b._2))
  }

  val bufOldestFtqIdx = traceBuffer.io.out.oldestFtqIdx
  val (anyStageValid, minOldestFtqIdx) = Seq(
    (bufOldestFtqIdx.valid, bufOldestFtqIdx.bits),
    (s1HasValid, s1OldestFtqIdx),
    (s0HasValid, s0OldestFtqIdx)
  ).reduce(selectOlderFtqIdx)
  io.out.oldestFtqIdx.valid := fromEncoder.enable && anyStageValid
  io.out.oldestFtqIdx.bits := minOldestFtqIdx

  io.out.trapInFlight := fromEncoder.enable && (s1_hasTrap || traceBuffer.io.out.trapInFlight)
  io.out.privChangeInFlight := fromEncoder.enable && (s1_hasPrivChange || traceBuffer.io.out.privChangeInFlight)

  /**
   * stage 3: groups with iaddr from pcMem(ftqidx & ftqOffset -> iaddr) -> encoder
   */
  val s3_in_groups = s2_out_groups
  toPcMem := s3_in_groups
  toEncoder.blocks.zip(s3_in_groups.blocks).foreach { case (out, in) =>
    out.valid := RegNext(in.valid, false.B) && fromEncoder.enable
    out.bits := RegEnable(in.bits, in.valid)
  }
  io.out.toEncoderIsSurvivingFormer := RegNext(traceBuffer.io.out.outIsSurvivingFormer, false.B) && fromEncoder.enable

  val s3HasValid = VecInit(toEncoder.blocks.map(_.valid)).asUInt.orR
  io.out.busy := fromEncoder.enable && (anyStageValid || s3HasValid)
}

object Trace {
  final case class TrapCsrIn(
    enable: Bool,
    s4CsrIsTrap: Bool,
    robTrapPending: Bool,
    traceTrapInFlight: Bool,
    tracePrivChangeInFlight: Bool,
    toEncoderBlock0Valid: Bool,
    toEncoderBlock0Itype: UInt,
    fromCsr: TraceCSR
  )

  final case class AlignedTrapCsr(
    priv: UInt,
    cause: UInt,
    tval: UInt,
    blockTrap: Bool
  )

  final case class TrapPcCaptureIn(
    robExceptionValid: Bool,
    robExceptionIsFormer: Bool,
    robTrapPending: Bool,
    trapFtqIdx: FtqPtr,
    trapFtqOffset: UInt,
    trapFormerFtqIdx: FtqPtr,
    trapFormerFtqOffset: UInt,
    pcMemRdataBase: UInt
  )

  final case class TrapPcBlock0In(
    valid: Bool,
    itype: UInt,
    isSurvivingFormer: Bool,
    normalPc: UInt,
    normalOffset: UInt
  )

  final case class AlignedTrapPc(
    pcMemRen: Bool,
    pcMemRaddr: UInt,
    pc: UInt,
    offset: UInt
  )

  /**
   * Align CSR trap sidebands (priv, cause, tval) with the delayed Trace pipeline.
   * Captures the trap CSR snapshot at s4_csrIsTrap (the cycle NewCSR commits the trap)
   * and holds it until the trap block exits toEncoder, while blocking subsequent traps.
   */
  def alignTrapCsr(in: TrapCsrIn): AlignedTrapCsr = {
    val traceToEncoderHasTrap = in.toEncoderBlock0Valid && Itype.isTrap(in.toEncoderBlock0Itype)
    val traceToEncoderHasTrapOrXret = in.toEncoderBlock0Valid && Itype.isTrapOrXret(in.toEncoderBlock0Itype)
    val traceHasActiveTrap = in.robTrapPending || in.traceTrapInFlight || traceToEncoderHasTrap
    val trapCsrPending = RegInit(false.B)
    val capturedTrapPriv = RegInit(0.U.asTypeOf(in.fromCsr.lastPriv))
    val capturedTrapCause = RegInit(0.U.asTypeOf(in.fromCsr.cause))
    val capturedTrapTval = RegInit(0.U.asTypeOf(in.fromCsr.tval))

    val trapCsrArrives = in.enable && in.s4CsrIsTrap && traceHasActiveTrap
    when(!in.enable) {
      trapCsrPending := false.B
    }.elsewhen(trapCsrArrives) {
      capturedTrapPriv := in.fromCsr.lastPriv
      capturedTrapCause := in.fromCsr.cause
      capturedTrapTval := in.fromCsr.tval
      trapCsrPending := !traceToEncoderHasTrap
    }.elsewhen(traceToEncoderHasTrap) {
      trapCsrPending := false.B
    }

    val blockTrap = in.enable && (
      in.tracePrivChangeInFlight || trapCsrPending || in.s4CsrIsTrap || traceToEncoderHasTrapOrXret
    )
    val tracePriv = Mux(
      trapCsrPending,
      capturedTrapPriv,
      Mux(
        trapCsrArrives || traceToEncoderHasTrapOrXret,
        in.fromCsr.lastPriv,
        in.fromCsr.currentPriv
      )
    )
    val traceCause = Mux(trapCsrPending, capturedTrapCause, in.fromCsr.cause)
    val traceTval = Mux(trapCsrPending, capturedTrapTval, in.fromCsr.tval)
    AlignedTrapCsr(priv = tracePriv, cause = traceCause, tval = traceTval, blockTrap = blockTrap)
  }

  private def captureSlotPc(
    enable: Bool,
    readReq: Bool,
    offsetIn: UInt,
    alignedBase: UInt,
    clearCond: Bool
  ): (Bool, UInt, UInt) = {
    val readDataCycle = RegInit(false.B)
    val valid = RegInit(false.B)
    val base = RegInit(0.U.asTypeOf(alignedBase))
    val offset = RegInit(0.U.asTypeOf(offsetIn))
    when(!enable) {
      readDataCycle := false.B
      valid := false.B
    }.otherwise {
      readDataCycle := readReq
      when(readReq) { offset := offsetIn }
      when(readDataCycle) {
        valid := true.B
        base := alignedBase
      }.elsewhen(clearCond) {
        valid := false.B
      }
    }
    (valid, base, offset)
  }

  /**
   * Capture exact trapping base PC + signed offset (and surviving-former base PC + offset
   * for latter-slot exceptions) by reusing the idle robFlush pcMem read port at T1 and T2,
   * directly from the recorded slot FTQ coordinates before T5 redirect can overwrite pcMem.
   */
  def alignTrapPc(enable: Bool, capture: TrapPcCaptureIn, block0: TrapPcBlock0In): AlignedTrapPc = {
    val iaddrWidth = block0.normalPc.getWidth
    val alignedBase = ZeroExt(capture.pcMemRdataBase, iaddrWidth)
    val t1ReadTrapPc = enable && capture.robExceptionValid && capture.robTrapPending
    val t2ReadFormerPcReg = RegInit(false.B)
    when(!enable) {
      t2ReadFormerPcReg := false.B
    }.otherwise {
      t2ReadFormerPcReg := t1ReadTrapPc && !capture.robExceptionIsFormer
    }
    val t2ReadFormerPc = enable && t2ReadFormerPcReg

    val traceToEncoderHasTrap = block0.valid && Itype.isTrap(block0.itype)
    val traceToEncoderHasSurvivingFormer = block0.valid && block0.isSurvivingFormer

    val (trapPcValid, trapBase, trapOffset) = captureSlotPc(
      enable, t1ReadTrapPc, capture.trapFtqOffset, alignedBase, traceToEncoderHasTrap
    )
    val (formerPcValid, formerBase, formerOffset) = captureSlotPc(
      enable, t2ReadFormerPc, capture.trapFormerFtqOffset, alignedBase,
      traceToEncoderHasSurvivingFormer || traceToEncoderHasTrap
    )

    val useCapturedTrapPc = trapPcValid && traceToEncoderHasTrap
    val useCapturedFormerPc = formerPcValid && traceToEncoderHasSurvivingFormer
    AlignedTrapPc(
      pcMemRen = t1ReadTrapPc || t2ReadFormerPc,
      pcMemRaddr = Mux(t1ReadTrapPc, capture.trapFtqIdx.value, capture.trapFormerFtqIdx.value),
      pc = Mux(useCapturedTrapPc, trapBase, Mux(useCapturedFormerPc, formerBase, block0.normalPc)),
      offset = Mux(useCapturedTrapPc, trapOffset, Mux(useCapturedFormerPc, formerOffset, block0.normalOffset))
    )
  }

  /**
   * Clamp FTQ commit notifications so pcMem entries referenced by unread commit-side
   * consumers cannot be recycled before they finish reading them. Each hold provides
   * one consumer's oldest unread FtqPtr; callers gate each hold's valid bit with their
   * own enable condition.
   */
  def clampFtqCommit(
    frontendCommit: Bool,
    robCommitFtqPtr: FtqPtr,
    holds: Seq[Valid[FtqPtr]]
  )(implicit p: Parameters): Valid[FtqPtr] = {
    val ftqSize = robCommitFtqPtr.entries
    val initFtqCommitPtr = FtqPtr(true.B, (ftqSize - 1).U)
    val latestRobCommitFtqPtr = RegInit(initFtqCommitPtr)
    val hasRobCommittedFtq = RegInit(false.B)
    val lastSentFtqCommitPtr = RegInit(initFtqCommitPtr)

    val nextLatestRobCommitFtqPtr = Mux(frontendCommit, robCommitFtqPtr, latestRobCommitFtqPtr)
    when(frontendCommit) {
      latestRobCommitFtqPtr := robCommitFtqPtr
      hasRobCommittedFtq := true.B
    }

    val clampedTarget = holds.foldLeft(nextLatestRobCommitFtqPtr) { (limit, hold) =>
      val maxCommit = hold.bits - 1.U
      Mux(hold.valid && (maxCommit < limit), maxCommit, limit)
    }
    val commitValid = (hasRobCommittedFtq || frontendCommit) && (clampedTarget > lastSentFtqCommitPtr)
    when(commitValid) {
      lastSentFtqCommitPtr := clampedTarget
    }

    val out = Wire(Valid(new FtqPtr))
    out.valid := RegNext(commitValid, false.B)
    out.bits := RegEnable(clampedTarget, initFtqCommitPtr, commitValid)
    out
  }
}
