package xiangshan.mem.prefetch.lldp

import chisel3._
import chisel3.util._

private[xiangshan] object LldpReplayOp extends ChiselEnum {
  val Add, Shl, Shr, Sar, And, Or, Xor = Value
}

private[xiangshan] class LldpReplayStep extends Bundle {
  val op = LldpReplayOp()
  val immediate = SInt(LldpPolicy.ImmediateBits.W)
  val word = Bool()
}

private[xiangshan] class LldpReplayDescriptor extends Bundle {
  // 0: dependency only. 1..3: loaded value plus zero to two operations.
  val length = UInt(LldpPolicy.DescriptorLengthBits.W)
  val steps = Vec(2, new LldpReplayStep)
  val displacement = SInt(LldpPolicy.ImmediateBits.W)
}

/** Performs LLDP value replay after the producer bytes have been selected from the returned data. */
private[prefetch] class LldpReplay(sourceBits: Int) extends Module {
  val io = IO(new Bundle {
    val clear = Input(Bool())
    val input = Flipped(Decoupled(new Bundle {
      val bytes = UInt(64.W)
      val size = UInt(2.W)
      val sext = Bool()
      val floating = Bool()
      val source = UInt(sourceBits.W)
      val descriptor = new LldpReplayDescriptor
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

  private def execute(value: UInt, step: LldpReplayStep): UInt = {
    val operand = Mux(step.word, value(31, 0).pad(64), value)
    val signedOperand = Mux(step.word, value(31, 0).asSInt.pad(64), value.asSInt)
    val immediate = step.immediate.pad(64).asUInt
    val shift = Cat(!step.word && immediate(5), immediate(4, 0))
    val result = MuxLookup(step.op.asUInt, operand)(
      Seq(
        LldpReplayOp.Add.asUInt -> (operand + immediate),
        LldpReplayOp.Shl.asUInt -> (operand << shift)(63, 0),
        LldpReplayOp.Shr.asUInt -> (operand >> shift),
        LldpReplayOp.Sar.asUInt -> (signedOperand >> shift).asUInt,
        LldpReplayOp.And.asUInt -> (operand & immediate),
        LldpReplayOp.Or.asUInt -> (operand | immediate),
        LldpReplayOp.Xor.asUInt -> (operand ^ immediate)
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
  io.input.ready := s1_ready && !io.clear
  private val accept = io.input.fire && io.input.bits.descriptor.length.orR && !io.input.bits.floating
  s1_nextValid := !io.clear && (accept || (s1_valid && !s2_ready))
  s2_nextValid := !io.clear && ((s1_valid && s2_ready) || (s2_valid && !s3_ready))
  s3_nextValid := !io.clear && ((s2_valid && s3_ready) || (s3_valid && !io.output.ready))

  private val s1_value = RegEnable(loaded, accept)
  private val s1_descriptor = RegEnable(io.input.bits.descriptor, accept)
  private val s1_source = RegEnable(io.input.bits.source, accept)
  private val s1_fire = s1_valid && s2_ready
  private val s2_value = RegEnable(Mux(s1_descriptor.length >= 2.U,
    execute(s1_value, s1_descriptor.steps(0)), s1_value), s1_fire)
  private val s2_descriptor = RegEnable(s1_descriptor, s1_fire)
  private val s2_source = RegEnable(s1_source, s1_fire)
  private val s2_fire = s2_valid && s3_ready
  private val s3_value = RegEnable(Mux(s2_descriptor.length >= 3.U,
    execute(s2_value, s2_descriptor.steps(1)), s2_value), s2_fire)
  private val s3_displacement = RegEnable(s2_descriptor.displacement, s2_fire)
  io.output.valid := s3_valid && !io.clear
  io.output.bits.vaddr := s3_value + s3_displacement.pad(64).asUInt
  io.output.bits.source := RegEnable(s2_source, s2_fire)
}
