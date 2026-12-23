package xiangshan.mem.prefetch.lldp

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan._
import xiangshan.backend.Bundles.{DynInst, NewExuInput}
import xiangshan.backend.rob.RobPtr
import xiangshan.mem.LqPtr
import xiangshan.mem.prefetch.lldp.LLDPPolicy._

/** Provenance carried by a real wakeup. Length zero still identifies a dependency. */
private[xiangshan] class LLDPWakeup(implicit p: Parameters) extends XSBundle {
  val valid = Bool()
  val producerPC = UInt(VAddrBits.W)
  val producerLq = new LqPtr
  val producerRob = new RobPtr
  val length = UInt(descriptorLengthBits.W)
  val steps = Vec(maxReplayOperations, new LLDPReplayStep)
}

private[xiangshan] object LLDPWakeup {
  // The FTQ offset and the LDU PC identify the final instruction parcel.
  // Keep the subtraction at full PC width for loads straddling fetch blocks.
  def instructionPC(endPC: UInt, isRVC: Bool, hasC: Boolean): UInt =
    if (hasC) Mux(isRVC, endPC, endPC - 2.U) else endPC

  def fromLoad(uop: DynInst)(implicit p: Parameters): LLDPWakeup =
    loadRoot(instructionPC(uop.pc, uop.isRVC, uop.HasCExtension), uop.robIdx, uop.lqIdx, uop.fuType, uop.fuOpType,
      uop.rfWen && uop.pdest.orR, uop.fpWen, !uop.vecWen && !uop.hasException)

  def fromLoadIssue(uop: NewExuInput)(implicit p: Parameters): LLDPWakeup = {
    val endPC = uop.data.pc.get + (uop.ctrl.ftqOffset.get << uop.instOffsetBits)
    loadRoot(instructionPC(endPC, uop.ctrl.isRVC.get, uop.HasCExtension), uop.robIdx, uop.lqIdx.get,
      uop.ctrl.fuType, uop.ctrl.fuOpType,
      uop.ctrl.rfWen.getOrElse(false.B) && uop.toRF.pdest.orR, uop.ctrl.fpWen.getOrElse(false.B),
      !uop.ctrl.vecWen.getOrElse(false.B))
  }

  private def loadRoot(pc: UInt, robIdx: RobPtr, lqIdx: LqPtr, fuType: UInt, opcode: UInt,
    integer: Bool, floating: Bool, scalar: Bool)(implicit p: Parameters): LLDPWakeup = {
    val out = WireDefault(0.U.asTypeOf(new LLDPWakeup))
    out.valid := LLDPLoadInfo.isScalarLoad(fuType, opcode) && scalar && (integer || floating)
    out.producerPC := pc
    out.producerLq := lqIdx
    out.producerRob := robIdx
    out.length := (out.valid && integer && !floating).asUInt
    out
  }

  /** Pick the sender that makes this source ready after any cancellation. */
  def updateSource(previous: LLDPWakeup, wasReady: Bool, cancelled: Bool,
    wakeups: Seq[(Bool, LLDPWakeup)]): LLDPWakeup = {
    val keep = wasReady && !cancelled
    MuxCase(0.U.asTypeOf(previous), (keep -> previous) +: wakeups)
  }

  private val replayOps = Seq(
    (ALUOpType.add, LLDPReplayOp.Add, false),
    (ALUOpType.addw, LLDPReplayOp.Add, true),
    (ALUOpType.sll, LLDPReplayOp.Shl, false),
    (ALUOpType.sllw, LLDPReplayOp.Shl, true),
    (ALUOpType.srl, LLDPReplayOp.Shr, false),
    (ALUOpType.srlw, LLDPReplayOp.Shr, true),
    (ALUOpType.sra, LLDPReplayOp.Sar, false),
    (ALUOpType.sraw, LLDPReplayOp.Sar, true),
    (ALUOpType.and, LLDPReplayOp.And, false),
    (ALUOpType.or, LLDPReplayOp.Or, false),
    (ALUOpType.xor, LLDPReplayOp.Xor, false)
  )

  def decodeStep(singleImmediate: Bool, twoRegisters: Bool, opcode: UInt, immediate: UInt): ValidIO[LLDPReplayStep] = {
    val matches = replayOps.map { case (op, _, _) => opcode === op.encode }
    // Native Zba and fused SLLI + ADD use the same opcode. Exclude .uw and
    // all other ALU functions sharing the shift-select bits.
    val scaled = Seq(ALUOpType.sh1add, ALUOpType.sh2add, ALUOpType.sh3add).zipWithIndex.map {
      case (op, i) => (opcode === op.encode) -> (i + 1).S(immediateBits.W)
    }
    val shift = MuxCase(0.S(immediateBits.W), scaled)
    val out = Wire(Valid(new LLDPReplayStep))
    out.valid := singleImmediate && matches.reduce(_ || _)
    out.bits.op := MuxCase(LLDPReplayOp.Add, matches.zip(replayOps.map(_._2)))
    out.bits.immediate := immediate(immediateBits - 1, 0).asSInt
    out.bits.word := MuxCase(false.B, matches.zip(replayOps.map(_._3.B)))
    when(twoRegisters) {
      // A zero shift is an ADD marker, only accepted after a matching SLLI.
      out.valid := shift =/= 0.S || (opcode === ALUOpType.add.encode)
      out.bits.op := LLDPReplayOp.ShAdd
      out.bits.immediate := shift
      out.bits.word := false.B
    }
    out
  }

  def extend(sources: Seq[LLDPWakeup], eligible: Bool, step: Option[ValidIO[LLDPReplayStep]])
    (implicit p: Parameters): LLDPWakeup = {
    val selected = PriorityMux(sources.map(_.valid) :+ true.B,
      sources :+ 0.U.asTypeOf(new LLDPWakeup))
    val out = WireInit(selected)
    out.valid := selected.valid && eligible
    out.length := 0.U
    step.foreach { decoded =>
      val first = sources.head
      val useBase = decoded.bits.op === LLDPReplayOp.ShAdd
      val append = eligible && decoded.valid && first.valid && first.length.orR &&
        first.length <= maxReplayOperations.U && first.steps.head.op =/= LLDPReplayOp.ShAdd &&
        (!useBase || decoded.bits.immediate =/= 0.S)
      when(append) { out.length := first.length + 1.U }
      for (i <- 0 until maxReplayOperations) {
        when(append && first.length === (i + 1).U) { out.steps(i) := decoded.bits }
      }
      // Collapse only the trailing SLLI + ADD, preserving an optional prefix.
      // An ADD may use either operand order, but must have a unique index.
      if (sources.size >= 2) {
        val indices = sources.take(2).map { src =>
          val s = Mux(src.length === 3.U, src.steps.last, src.steps.head)
          src.valid && src.length >= 2.U && s.op === LLDPReplayOp.Shl && !s.word &&
            s.immediate >= 1.S && s.immediate <= 3.S
        }
        when(eligible && decoded.valid && useBase && decoded.bits.immediate === 0.S && (indices.head ^ indices(1))) {
          val index = Mux(indices.head, first, sources(1))
          out := index
          when(index.length === 3.U) {
            out.steps.last.op := LLDPReplayOp.ShAdd
          }.otherwise {
            out.steps.head.op := LLDPReplayOp.ShAdd
          }
        }
      }
    }
    out
  }

  def dependence(chain: LLDPWakeup, info: LLDPLoadInfo, immediate: UInt): LLDPDependence = {
    val out = Wire(new LLDPDependence(info.pc.getWidth))
    out.producer := chain.producerPC
    out.consumer := info.pc
    out.consumerType := info.dataType
    out.descriptor.length := chain.length
    out.descriptor.steps := chain.steps
    out.descriptor.displacement := immediate(immediateBits - 1, 0).asSInt
    out.base := 0.U.asTypeOf(out.base)
    out
  }
}
