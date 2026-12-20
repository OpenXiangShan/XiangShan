package icp

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.mem.prefetch.icp.{IcpDecode, IcpExecute}

class IcpInstructionTest extends AnyFlatSpec with ChiselSim {
  behavior of "ICP instruction datapath"

  it should "decode only the frozen integer subset, including compressed forms" in {
    simulate(new IcpDecode) { dut =>
      dut.io.compressedEnabled.poke(true.B)
      val instructions = Seq(
        (0x0000b283L, 1, 0, 3, false, false, false), // ld
        (0x0000a283L, 1, 0, 2, true, false, false),  // lw
        (0x0000e283L, 1, 0, 2, false, false, false), // lwu
        (0xfff08293L, 2, 4095, 0, false, false, true), // addi -1
        (0x002082b3L, 2, 0, 0, false, false, false), // add
        (0x402082b3L, 3, 0, 0, false, false, false), // sub
        (0x4020d2b3L, 6, 0, 0, false, false, false), // sra
        (0x402082bbL, 3, 0, 0, false, true, false),  // subw
        (0x01f0d29bL, 5, 31, 0, false, true, true), // srliw
        (0x41f0d29bL, 6, 31, 0, false, true, true), // sraiw
        (0x03f0d293L, 5, 63, 0, false, false, true), // srli 63
        (0x00004000L, 1, 0, 2, true, false, false),  // c.lw
        (0x00006000L, 1, 0, 3, false, false, false), // c.ld
        (0x00004282L, 1, 0, 2, true, false, false),  // c.lwsp
        (0x00006282L, 1, 0, 3, false, false, false), // c.ldsp
        (0x000012fdL, 2, 4095, 0, false, false, true) // c.addi -1
      )
      for ((bits, op, immediate, size, signed, word, usesImmediate) <- instructions) {
        dut.io.instruction.poke(BigInt(bits).U)
        dut.io.decoded.op.expect(op.U)
        dut.io.decoded.immediate.expect(immediate.U)
        dut.io.decoded.lgSize.expect(size.U)
        dut.io.decoded.signedLoad.expect(signed.B)
        dut.io.decoded.word.expect(word.B)
        dut.io.decoded.usesImmediate.expect(usesImmediate.B)
      }
      for (bits <- Seq(0x022082b3L, 0x40009293L, 0x000022b7L, 0x00000073L,
                       0x0000829aL, 0x00005285L, 0x00000000L)) {
        dut.io.instruction.poke(BigInt(bits).U)
        dut.io.decoded.op.expect(0.U)
      }
      dut.io.compressedEnabled.poke(false.B)
      dut.io.instruction.poke(0x4000.U)
      dut.io.decoded.op.expect(0.U)
      dut.io.instruction.poke(0x002082b3.U)
      dut.io.decoded.op.expect(2.U)
    }
  }

  it should "preserve operand order, word semantics and pointer arithmetic" in {
    simulate(new IcpExecute) { dut =>
      val mask = (BigInt(1) << 64) - 1
      dut.io.instruction.lgSize.poke(0.U)
      dut.io.instruction.signedLoad.poke(false.B)
      dut.io.externalValue.poke(0.U)
      dut.io.externalConfident.poke(false.B)
      def evaluate(op: Int, value: BigInt, rhs: BigInt, expected: BigInt,
                   word: Boolean = false, reverse: Boolean = false): Unit = {
        dut.io.instruction.op.poke(op.U)
        dut.io.instruction.immediate.poke(0.U)
        dut.io.instruction.word.poke(word.B)
        dut.io.instruction.usesImmediate.poke(false.B)
        dut.io.value.poke((value & mask).U)
        dut.io.inputIndex.poke(reverse.B)
        dut.io.external.poke(true.B)
        dut.io.externalValue.poke((rhs & mask).U)
        dut.io.externalConfident.poke(true.B)
        dut.io.valid.expect(true.B)
        dut.io.valueOut.expect((expected & mask).U)
      }
      evaluate(2, 9, 3, 12)
      evaluate(3, 9, 3, 6)
      evaluate(3, 9, 3, -6, reverse = true)
      evaluate(4, 3, 2, 12)
      evaluate(5, BigInt("ffffffff80000000", 16), 1, 0x40000000, word = true)
      evaluate(6, BigInt("0000000080000000", 16), 1, -0x40000000L, word = true)
      evaluate(2, 0x7fffffff, 1, -0x80000000L, word = true)
      evaluate(4, 1, 32, 1, word = true)
      evaluate(4, 1, 64, 1)
      evaluate(7, 0x35, 0x0f, 5)
      evaluate(8, 0x30, 0x0f, 0x3f)
      evaluate(9, 0x35, 0x0f, 0x3a)

      dut.io.instruction.op.poke(2.U)
      dut.io.instruction.word.poke(false.B)
      dut.io.inputIndex.poke(false.B)
      dut.io.external.poke(false.B)
      dut.io.value.poke(9.U)
      dut.io.valueOut.expect(18.U)
      dut.io.external.poke(true.B)
      dut.io.externalConfident.poke(false.B)
      dut.io.valid.expect(false.B)

      for ((index, address) <- Seq(3 -> 0x400c, 9 -> 0x4024)) {
        dut.io.external.poke(false.B)
        dut.io.instruction.op.poke(4.U)
        dut.io.instruction.usesImmediate.poke(true.B)
        dut.io.instruction.immediate.poke(2.U)
        dut.io.value.poke(index.U)
        dut.io.valueOut.expect((index * 4).U)
        dut.io.instruction.op.poke(1.U)
        dut.io.instruction.immediate.poke((index * 4).U)
        dut.io.value.poke(0x4000.U)
        dut.io.isLoad.expect(true.B)
        dut.io.valueOut.expect(address.U)
      }
      dut.io.instruction.immediate.poke(4092.U)
      dut.io.value.poke(0.U)
      dut.io.valueOut.expect((mask - 3).U)
    }
  }
}
