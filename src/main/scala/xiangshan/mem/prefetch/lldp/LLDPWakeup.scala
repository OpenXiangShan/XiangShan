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
  val length = UInt(descriptorLengthBits.W)
  val steps = Vec(maxReplayOperations, new LLDPReplayStep)
  val producerRobIdx = new RobPtr
  val producerLqIdx = new LqPtr
}

private[xiangshan] object LLDPWakeup {
  // The FTQ offset and the LDU PC identify the final instruction parcel.
  // Keep the subtraction at full PC width for loads straddling fetch blocks.
  private def instructionPC(endPC: UInt, isRVC: Bool, hasC: Boolean): UInt =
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
    out.length := (out.valid && integer && !floating).asUInt
    out.producerRobIdx := robIdx
    out.producerLqIdx := lqIdx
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

  def decodeStep(singleImmediate: Bool, opcode: UInt, immediate: UInt): ValidIO[LLDPReplayStep] = {
    val matches = replayOps.map { case (op, _, _) => opcode === op.encode }
    val out = Wire(Valid(new LLDPReplayStep))
    out.valid := singleImmediate && matches.reduce(_ || _)
    out.bits.op := MuxCase(LLDPReplayOp.Add, matches.zip(replayOps.map(_._2)))
    out.bits.immediate := immediate(immediateBits - 1, 0).asSInt
    out.bits.word := MuxCase(false.B, matches.zip(replayOps.map(_._3.B)))
    out
  }

  def extend(sources: Seq[LLDPWakeup], eligible: Bool, step: Option[ValidIO[LLDPReplayStep]])
    (implicit p: Parameters): LLDPWakeup = {
    val selected = PriorityMux(sources.map(_.valid) :+ true.B,
      sources :+ 0.U.asTypeOf(new LLDPWakeup))
    val append = eligible && step.map(_.valid).getOrElse(false.B) && sources.head.valid &&
      selected.length.orR && selected.length <= maxReplayOperations.U
    val out = WireInit(selected)
    out.valid := selected.valid && eligible
    out.length := Mux(append, selected.length + 1.U, 0.U)
    step.foreach { decoded =>
      for (i <- 0 until maxReplayOperations) {
        when(append && selected.length === (i + 1).U) { out.steps(i) := decoded.bits }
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
    out
  }
}
