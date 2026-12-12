package xiangshan.backend.trace

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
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
  when(!fromEncoder.enable) {
    s1_isSurvivingFormer := false.B
  }.elsewhen(!blockCommit) {
    s1_isSurvivingFormer := io.in.fromRobIsSurvivingFormer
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

  val bufOldestFtqIdx = traceBuffer.io.out.oldestFtqIdx
  io.out.oldestFtqIdx.valid := fromEncoder.enable && (bufOldestFtqIdx.valid || s1HasValid || s0HasValid)
  io.out.oldestFtqIdx.bits := MuxCase(
    s0OldestFtqIdx,
    Seq(
      bufOldestFtqIdx.valid -> bufOldestFtqIdx.bits,
      s1HasValid            -> s1OldestFtqIdx
    )
  )

  val s1HasTrap = VecInit(s1_out.blocks.map(b => b.valid && Itype.isTrap(b.bits.tracePipe.itype))).asUInt.orR
  val s1HasPrivChange = VecInit(s1_out.blocks.map(b => b.valid && Itype.isTrapOrXret(b.bits.tracePipe.itype))).asUInt.orR
  io.out.trapInFlight := fromEncoder.enable && (s1HasTrap || traceBuffer.io.out.trapInFlight)
  io.out.privChangeInFlight := fromEncoder.enable && (s1HasPrivChange || traceBuffer.io.out.privChangeInFlight)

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
  io.out.busy := fromEncoder.enable && (bufOldestFtqIdx.valid || s1HasValid || s0HasValid || s3HasValid)
}

object Trace {
  /**
   * Align CSR trap sidebands (priv, cause, tval) with the delayed Trace pipeline.
   * Captures the trap CSR snapshot at s4_csrIsTrap (the cycle NewCSR commits the trap)
   * and holds it until the trap block exits toEncoder, while blocking subsequent traps.
   */
  def alignTrapCsr(
    enable: Bool,
    s4CsrIsTrap: Bool,
    robTrapPending: Bool,
    traceTrapInFlight: Bool,
    tracePrivChangeInFlight: Bool,
    toEncoderBlock0Valid: Bool,
    toEncoderBlock0Itype: UInt,
    fromCsr: TraceCSR
  ): (UInt, UInt, UInt, Bool) = {
    val traceToEncoderHasTrap = toEncoderBlock0Valid && Itype.isTrap(toEncoderBlock0Itype)
    val traceHasActiveTrap = robTrapPending || traceTrapInFlight || traceToEncoderHasTrap
    val trapCsrPending = RegInit(false.B)
    val capturedTrapPriv = Reg(chiselTypeOf(fromCsr.lastPriv))
    val capturedTrapCause = Reg(chiselTypeOf(fromCsr.cause))
    val capturedTrapTval = Reg(chiselTypeOf(fromCsr.tval))

    val trapCsrArrives = enable && s4CsrIsTrap && traceHasActiveTrap
    when(!enable) {
      trapCsrPending := false.B
    }.elsewhen(trapCsrArrives) {
      capturedTrapPriv  := fromCsr.lastPriv
      capturedTrapCause := fromCsr.cause
      capturedTrapTval  := fromCsr.tval
      trapCsrPending := !traceToEncoderHasTrap
    }.elsewhen(traceToEncoderHasTrap) {
      trapCsrPending := false.B
    }

    val blockTrap = enable && (tracePrivChangeInFlight || trapCsrPending || s4CsrIsTrap)
    val tracePriv = Mux(
      trapCsrPending,
      capturedTrapPriv,
      Mux(
        trapCsrArrives || Itype.isTrapOrXret(toEncoderBlock0Itype),
        fromCsr.lastPriv,
        fromCsr.currentPriv
      )
    )
    val traceCause = Mux(trapCsrPending, capturedTrapCause, fromCsr.cause)
    val traceTval  = Mux(trapCsrPending, capturedTrapTval, fromCsr.tval)
    (tracePriv, traceCause, traceTval, blockTrap)
  }

  /**
   * Capture exact trapping base PC + signed offset (and surviving-former base PC + offset
   * for latter-slot exceptions) by reusing the idle robFlush pcMem read port at T1 and T2,
   * directly from the recorded slot FTQ coordinates before T5 redirect can overwrite pcMem.
   */
  def alignTrapPc(
    enable: Bool,
    robExceptionValid: Bool,
    robExceptionIsFormer: Bool,
    robTrapPending: Bool,
    trapFtqIdx: FtqPtr,
    trapFtqOffset: UInt,
    trapFormerFtqIdx: FtqPtr,
    trapFormerFtqOffset: UInt,
    pcMemRdataBase: UInt,
    toEncoderBlock0Valid: Bool,
    toEncoderBlock0Itype: UInt,
    toEncoderIsSurvivingFormer: Bool,
    normalBlock0Pc: UInt,
    normalBlock0Offset: UInt
  ): (Bool, UInt, UInt, UInt) = {
    val iaddrWidth = normalBlock0Pc.getWidth
    val offsetWidth = normalBlock0Offset.getWidth
    val t1ReadTrapPc = enable && robExceptionValid && robTrapPending
    val t2ReadTrapPc = RegInit(false.B)
    val t2ReadFormerPcReg = RegInit(false.B)
    val t2ReadFormerPc = enable && t2ReadFormerPcReg
    val t3ReadFormerPc = RegInit(false.B)

    val capturedTrapPcValid = RegInit(false.B)
    val capturedTrapBase = Reg(UInt(iaddrWidth.W))
    val capturedTrapOffset = Reg(UInt(offsetWidth.W))
    val capturedFormerPcValid = RegInit(false.B)
    val capturedFormerBase = Reg(UInt(iaddrWidth.W))
    val capturedFormerOffset = Reg(UInt(offsetWidth.W))

    val traceToEncoderHasTrap = toEncoderBlock0Valid && Itype.isTrap(toEncoderBlock0Itype)
    val traceToEncoderHasSurvivingFormer = toEncoderBlock0Valid && toEncoderIsSurvivingFormer

    when(!enable) {
      t2ReadTrapPc := false.B
      t2ReadFormerPcReg := false.B
      t3ReadFormerPc := false.B
      capturedTrapPcValid := false.B
      capturedFormerPcValid := false.B
    }.otherwise {
      t2ReadTrapPc := t1ReadTrapPc
      t2ReadFormerPcReg := t1ReadTrapPc && !robExceptionIsFormer
      t3ReadFormerPc := t2ReadFormerPc

      when(t1ReadTrapPc) {
        capturedTrapOffset := trapFtqOffset
      }
      when(t2ReadTrapPc) {
        capturedTrapPcValid := true.B
        capturedTrapBase := pcMemRdataBase.pad(iaddrWidth)(iaddrWidth - 1, 0)
      }.elsewhen(traceToEncoderHasTrap) {
        capturedTrapPcValid := false.B
      }

      when(t2ReadFormerPc) {
        capturedFormerOffset := trapFormerFtqOffset
      }
      when(t3ReadFormerPc) {
        capturedFormerPcValid := true.B
        capturedFormerBase := pcMemRdataBase.pad(iaddrWidth)(iaddrWidth - 1, 0)
      }.elsewhen(traceToEncoderHasSurvivingFormer || traceToEncoderHasTrap) {
        capturedFormerPcValid := false.B
      }
    }

    val pcMemRen = t1ReadTrapPc || t2ReadFormerPc
    val pcMemRaddr = Mux(t1ReadTrapPc, trapFtqIdx.value, trapFormerFtqIdx.value)

    val useCapturedTrapPc = capturedTrapPcValid && traceToEncoderHasTrap
    val useCapturedFormerPc = capturedFormerPcValid && traceToEncoderHasSurvivingFormer
    val outPc = Mux(useCapturedTrapPc, capturedTrapBase, Mux(useCapturedFormerPc, capturedFormerBase, normalBlock0Pc))
    val outOffset = Mux(
      useCapturedTrapPc,
      capturedTrapOffset,
      Mux(useCapturedFormerPc, capturedFormerOffset, normalBlock0Offset)
    )
    (pcMemRen, pcMemRaddr, outPc, outOffset)
  }

  /**
   * Clamp FTQ commit notifications so pcMem entries referenced by unread Trace blocks
   * cannot be recycled before Trace.toPcMem finishes reading them.
   */
  def clampFtqCommit(
    enable: Bool,
    frontendCommit: Bool,
    robCommitFtqPtr: FtqPtr,
    traceOldestFtqIdx: Valid[FtqPtr]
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

    val traceMaxCommitFtqPtr = traceOldestFtqIdx.bits - 1.U
    val clampedTarget = Mux(
      enable && traceOldestFtqIdx.valid && (traceMaxCommitFtqPtr < nextLatestRobCommitFtqPtr),
      traceMaxCommitFtqPtr,
      nextLatestRobCommitFtqPtr
    )
    val traceAdvance = (hasRobCommittedFtq || frontendCommit) && (clampedTarget > lastSentFtqCommitPtr)
    val catchupAdvance = hasRobCommittedFtq && (nextLatestRobCommitFtqPtr > lastSentFtqCommitPtr)

    val commitValid = Mux(enable, traceAdvance, frontendCommit || catchupAdvance)
    val commitBits = Mux(enable, clampedTarget, nextLatestRobCommitFtqPtr)
    when(commitValid) {
      lastSentFtqCommitPtr := commitBits
    }

    val out = Wire(Valid(new FtqPtr))
    out.valid := RegNext(commitValid, false.B)
    out.bits := RegEnable(commitBits, commitValid)
    out
  }
}
