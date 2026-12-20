package xiangshan.mem.prefetch.icp

import chisel3._
import chisel3.util._
import freechips.rocketchip.rocket.RVCDecoder

object IcpOp {
  val unsupported = 0.U(4.W)
  val load = 1.U(4.W)
  val add = 2.U(4.W)
  val sub = 3.U(4.W)
  val shl = 4.U(4.W)
  val shr = 5.U(4.W)
  val sar = 6.U(4.W)
  val and = 7.U(4.W)
  val or = 8.U(4.W)
  val xor = 9.U(4.W)
}

class IcpInstruction extends Bundle {
  val op = UInt(4.W)
  val immediate = UInt(12.W)
  val lgSize = UInt(2.W)
  val signedLoad = Bool()
  val word = Bool()
  val usesImmediate = Bool()
}

/** Decode the same integer subset as the frozen gem5 ICP implementation. */
class IcpDecode extends Module {
  val io = IO(new Bundle {
    val instruction = Input(UInt(32.W))
    val compressedEnabled = Input(Bool())
    val decoded = Output(new IcpInstruction)
  })

  val compressed = io.instruction(1, 0) =/= 3.U
  val rvc = new RVCDecoder(io.instruction, true.B, 64, 64, useAddiForMv = true)
  val instruction = Mux(compressed, rvc.decode.bits, io.instruction)
  val opcode = instruction(6, 0)
  val funct3 = instruction(14, 12)
  val funct7 = instruction(31, 25)
  val immediate = instruction(31, 20)
  val word = opcode === "h3b".U || opcode === "h1b".U
  val registerOp = opcode === "h33".U || opcode === "h3b".U
  val immediateOp = opcode === "h13".U || opcode === "h1b".U
  val decoded = WireDefault(0.U.asTypeOf(new IcpInstruction))
  val arithmeticOp = MuxLookup(funct3, IcpOp.unsupported)(Seq(
    0.U -> IcpOp.add, 1.U -> IcpOp.shl, 4.U -> IcpOp.xor,
    5.U -> IcpOp.shr, 6.U -> IcpOp.or, 7.U -> IcpOp.and
  ))
  val legalWord = !word || funct3 === 0.U || funct3 === 1.U || funct3 === 5.U

  when(opcode === "h03".U && funct3 =/= 7.U) {
    decoded.op := IcpOp.load
    decoded.immediate := immediate
    decoded.lgSize := funct3(1, 0)
    decoded.signedLoad := !funct3(2) && funct3 =/= 3.U
  }
  when(registerOp && legalWord) {
    when(funct7 === 0.U) { decoded.op := arithmeticOp }
    when(funct7 === "h20".U) {
      when(funct3 === 0.U) { decoded.op := IcpOp.sub }
      when(funct3 === 5.U) { decoded.op := IcpOp.sar }
    }
    decoded.word := word
  }
  when(immediateOp && legalWord) {
    decoded.op := arithmeticOp
    decoded.word := word
    decoded.usesImmediate := true.B
    decoded.immediate := immediate
    when(funct3 === 1.U || funct3 === 5.U) {
      val shiftFunction = Mux(word, Cat(funct7, 0.U(1.W)), Cat(instruction(31, 26), 0.U(2.W)))
      val rightArithmetic = funct3 === 5.U && shiftFunction === "h40".U
      val validShift = shiftFunction === 0.U || rightArithmetic
      decoded.op := Mux(validShift, Mux(rightArithmetic, IcpOp.sar, arithmeticOp), IcpOp.unsupported)
      decoded.immediate := Cat(0.U(6.W), instruction(25, 20))
    }
  }

  // C.MV, C.LI and C.LUI expand to arithmetic encodings but are outside the model's subset.
  val quadrant = io.instruction(1, 0)
  val cfunct = io.instruction(15, 13)
  val crd = io.instruction(11, 7)
  val supportedCompressed = MuxLookup(quadrant, false.B)(Seq(
    0.U -> (cfunct === 0.U || cfunct === 2.U || cfunct === 3.U),
    1.U -> ((cfunct === 0.U && crd =/= 0.U) || cfunct === 1.U ||
      (cfunct === 3.U && crd === 2.U) || cfunct === 4.U),
    2.U -> (cfunct === 0.U || cfunct === 2.U || cfunct === 3.U ||
      (cfunct === 4.U && io.instruction(12) && io.instruction(6, 2) =/= 0.U && crd =/= 0.U))
  ))
  val accepted = !compressed || (io.compressedEnabled && !rvc.ill && supportedCompressed)
  io.decoded := Mux(accepted && decoded.op =/= IcpOp.unsupported,
    decoded, 0.U.asTypeOf(decoded))
}

/** Restore operand order before evaluating a replay node. */
class IcpExecute extends Module {
  val io = IO(new Bundle {
    val instruction = Input(new IcpInstruction)
    val value = Input(UInt(64.W))
    val inputIndex = Input(Bool())
    val external = Input(Bool())
    val externalValue = Input(UInt(64.W))
    val externalConfident = Input(Bool())
    val valid = Output(Bool())
    val isLoad = Output(Bool())
    val valueOut = Output(UInt(64.W))
  })

  val instruction = io.instruction
  val immediate = Cat(Fill(52, instruction.immediate(11)), instruction.immediate)
  val other = Mux(io.external, io.externalValue, Mux(instruction.usesImmediate, immediate, io.value))
  val lhs = Mux(io.inputIndex, other, io.value)
  val rhs = Mux(io.inputIndex, io.value, other)
  val shift = Mux(instruction.word, Cat(0.U(1.W), rhs(4, 0)), rhs(5, 0))
  val logicalInput = Mux(instruction.word, Cat(0.U(32.W), lhs(31, 0)), lhs)
  val signedInput = Mux(instruction.word, Cat(Fill(32, lhs(31)), lhs(31, 0)), lhs)
  val result = MuxLookup(instruction.op, 0.U(64.W))(Seq(
    IcpOp.add -> (lhs + rhs),
    IcpOp.sub -> (lhs - rhs),
    IcpOp.shl -> (lhs << shift)(63, 0),
    IcpOp.shr -> (logicalInput >> shift),
    IcpOp.sar -> (signedInput.asSInt >> shift).asUInt,
    IcpOp.and -> (lhs & rhs),
    IcpOp.or -> (lhs | rhs),
    IcpOp.xor -> (lhs ^ rhs)
  ))
  val arithmetic = Mux(instruction.word, Cat(Fill(32, result(31)), result(31, 0)), result)
  io.isLoad := instruction.op === IcpOp.load
  io.valid := instruction.op =/= IcpOp.unsupported && (!io.external || io.externalConfident)
  io.valueOut := Mux(io.isLoad, io.value + immediate, arithmetic)
}
