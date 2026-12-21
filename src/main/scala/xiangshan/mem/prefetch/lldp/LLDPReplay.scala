package xiangshan.mem.prefetch.lldp

import xiangshan.mem.prefetch.lldp.LLDPPolicy._
import chisel3._
import chisel3.util._

private[xiangshan] object LLDPReplayOp extends ChiselEnum {
  val Add, Shl, Shr, Sar, And, Or, Xor, ShAdd = Value
}

private[xiangshan] class LLDPReplayStep extends Bundle {
  val op = LLDPReplayOp()
  val immediate = SInt(immediateBits.W)
  val word = Bool()

  def scale(value: UInt): UInt = (value << immediate.asUInt(1, 0))(63, 0)
}

private[xiangshan] class LLDPReplayDescriptor extends Bundle {
  // 0: dependency only. 1..3: loaded value plus zero to two operations.
  val length = UInt(descriptorLengthBits.W)
  val steps = Vec(maxReplayOperations, new LLDPReplayStep)
  val displacement = SInt(immediateBits.W)

  // The inferred register is only identifiable for a single scaled index.
  def needsBase: Bool = length === 2.U && steps.head.op === LLDPReplayOp.ShAdd
}

/** Performs LLDP value replay after the producer bytes have been selected from the returned data. */
private[prefetch] class LLDPReplay(sourceBits: Int) extends Module {
  val io = IO(new Bundle {
    val flush = Input(Bool())
    val input = Flipped(Decoupled(new Bundle {
      val bytes = UInt(64.W)
      val size = UInt(2.W)
      val sext = Bool()
      val floating = Bool()
      val source = UInt(sourceBits.W)
      val descriptor = new LLDPReplayDescriptor
      val base = UInt(64.W)
    }))
    val output = Decoupled(new Bundle {
      val vaddr = UInt(64.W)
      val source = UInt(sourceBits.W)
    })
  })

  private def extend(word: UInt, bits: Int, signed: Bool): UInt =
    Cat(Fill(64 - bits, signed && word(bits - 1)), word(bits - 1, 0))

  private val loaded = MuxLookup(io.input.bits.size, io.input.bits.bytes)(
    Seq(8, 16, 32).zipWithIndex.map { case (bits, index) =>
      index.U -> extend(io.input.bits.bytes, bits, io.input.bits.sext)
    }
  )

  private def execute(value: UInt, step: LLDPReplayStep): UInt = {
    val operand = Mux(step.word, value(31, 0).pad(64), value)
    val signedOperand = Mux(step.word, value(31, 0).asSInt.pad(64), value.asSInt)
    val immediate = step.immediate.pad(64).asUInt
    val shift = Cat(!step.word && immediate(5), immediate(4, 0))
    val result = MuxLookup(step.op.asUInt, operand)(
      Seq(
        LLDPReplayOp.Add.asUInt -> (operand + immediate),
        LLDPReplayOp.Shl.asUInt -> (operand << shift)(63, 0),
        LLDPReplayOp.Shr.asUInt -> (operand >> shift),
        LLDPReplayOp.Sar.asUInt -> (signedOperand >> shift).asUInt,
        LLDPReplayOp.And.asUInt -> (operand & immediate),
        LLDPReplayOp.Or.asUInt -> (operand | immediate),
        LLDPReplayOp.Xor.asUInt -> (operand ^ immediate),
        LLDPReplayOp.ShAdd.asUInt -> step.scale(value)
      )
    )
    Mux(step.word, extend(result, 32, true.B), result)
  }

  // Each optional arithmetic operation has its own elastic stage. Keep its
  // descriptor and owner with the value through bubbles and output stalls.
  private val s1_nextValid = Wire(Bool())
  private val s2_nextValid = Wire(Bool())
  private val s3_nextValid = Wire(Bool())
  private val s1_valid = RegNext(s1_nextValid, false.B)
  private val s2_valid = RegNext(s2_nextValid, false.B)
  private val s3_valid = RegNext(s3_nextValid, false.B)
  private val s3_ready = !s3_valid || io.output.ready
  private val s2_ready = !s2_valid || s3_ready
  private val s1_ready = !s1_valid || s2_ready
  io.input.ready := s1_ready
  private val accept = io.input.fire && io.input.bits.descriptor.length.orR && !io.input.bits.floating
  s1_nextValid := !io.flush && (accept || (s1_valid && !s2_ready))
  s2_nextValid := !io.flush && ((s1_valid && s2_ready) || (s2_valid && !s3_ready))
  s3_nextValid := !io.flush && ((s2_valid && s3_ready) || (s3_valid && !io.output.ready))

  private val s1_value = RegEnable(loaded, accept)
  private val s1_descriptor = RegEnable(io.input.bits.descriptor, accept)
  private val s1_base = RegEnable(io.input.bits.base, accept && io.input.bits.descriptor.needsBase)
  private val s1_source = RegEnable(io.input.bits.source, accept)
  private val s1_fire = s1_valid && s2_ready
  private val s2_value = RegEnable(Mux(s1_descriptor.length >= 2.U,
    execute(s1_value, s1_descriptor.steps(0)), s1_value), s1_fire)
  private val s2_descriptor = RegEnable(s1_descriptor, s1_fire)
  private val s2_base = RegEnable(s1_base, s1_fire && s1_descriptor.needsBase)
  private val s2_source = RegEnable(s1_source, s1_fire)
  private val s2_fire = s2_valid && s3_ready
  // SHxADD uses the first stage for the shift and the second for rs2.
  private val s3_value = RegEnable(Mux(s2_descriptor.needsBase, s2_value + s2_base,
    Mux(s2_descriptor.length >= 3.U, execute(s2_value, s2_descriptor.steps(1)), s2_value)), s2_fire)
  private val s3_displacement = RegEnable(s2_descriptor.displacement, s2_fire)
  io.output.valid := s3_valid && !io.flush
  io.output.bits.vaddr := s3_value + s3_displacement.pad(64).asUInt
  io.output.bits.source := RegEnable(s2_source, s2_fire)
}
