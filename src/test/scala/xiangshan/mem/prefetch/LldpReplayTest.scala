package xiangshan.mem.prefetch

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

class LldpReplayTest extends AnyFlatSpec with ChiselScalatestTester {
  private case class Step(op: LldpReplayOp.Type, immediate: Int, word: Boolean = false)

  private def send(
    dut: LldpReplay,
    bytes: BigInt,
    size: Int = 3,
    sext: Boolean = false,
    displacement: Int = 0,
    steps: Seq[Step] = Nil,
    floating: Boolean = false,
    dependencyOnly: Boolean = false
  ): Unit = {
    val input = dut.io.input
    input.ready.expect(true.B)
    input.bits.bytes.poke(bytes.U)
    input.bits.size.poke(size.U)
    input.bits.sext.poke(sext.B)
    input.bits.floating.poke(floating.B)
    input.bits.source.poke(3.U)
    input.bits.descriptor.length.poke((if (dependencyOnly) 0 else steps.length + 1).U)
    input.bits.descriptor.displacement.poke(displacement.S)
    for ((step, index) <- steps.zipWithIndex) {
      val descriptor = input.bits.descriptor.steps(index)
      descriptor.op.poke(step.op)
      descriptor.immediate.poke(step.immediate.S)
      descriptor.word.poke(step.word.B)
    }
    input.valid.poke(true.B)
    dut.clock.step()
    input.valid.poke(false.B)
    // Both optional operations have a registered bypass.
    dut.clock.step(2)
  }

  private def check(dut: LldpReplay, address: BigInt): Unit = {
    dut.io.output.valid.expect(true.B)
    dut.io.output.bits.vaddr.expect((address & ((BigInt(1) << 64) - 1)).U)
    dut.io.output.bits.source.expect(3.U)
  }

  private def retire(dut: LldpReplay): Unit = {
    dut.io.output.ready.poke(true.B)
    dut.clock.step()
    dut.io.output.ready.poke(false.B)
  }

  it should "extend the selected producer bytes and apply the consumer displacement" in {
    test(new LldpReplay(sourceBits = 3)) { dut =>
      dut.io.output.ready.poke(false.B)
      val bytes = BigInt("1122334480808180", 16)
      val loaded = Seq(
        BigInt("80", 16),
        BigInt("8180", 16),
        BigInt("80808180", 16),
        bytes
      )
      for ((unsigned, size) <- loaded.zipWithIndex; signed <- Seq(false, true)) {
        val bits = 8 << size
        val expected = if (signed && unsigned.testBit(bits - 1)) unsigned - (BigInt(1) << bits) else unsigned
        val offset = if (signed) -2048 else 2047
        send(dut, bytes, size = size, sext = signed, displacement = offset)
        check(dut, expected + offset)
        retire(dut)
      }
    }
  }

  it should "replay each supported immediate operation at its RV64 operand width" in {
    test(new LldpReplay(sourceBits = 3)) { dut =>
      dut.io.output.ready.poke(false.B)
      val bytes = BigInt("8765432180000001", 16)
      val signed = bytes - (BigInt(1) << 64)
      val cases = Seq(
        Step(LldpReplayOp.Add, -2) -> (bytes - 2),
        Step(LldpReplayOp.Add, -2, word = true) -> BigInt("7fffffff", 16),
        Step(LldpReplayOp.Shl, 37) -> (bytes << 37),
        Step(LldpReplayOp.Shl, 1, word = true) -> BigInt(2),
        Step(LldpReplayOp.Shr, 37) -> (bytes >> 37),
        Step(LldpReplayOp.Shr, 1, word = true) -> BigInt("40000000", 16),
        Step(LldpReplayOp.Sar, 37) -> (signed >> 37),
        Step(LldpReplayOp.Sar, 1, word = true) -> BigInt(-1073741824),
        Step(LldpReplayOp.And, -2048) -> (bytes & BigInt(-2048)),
        Step(LldpReplayOp.Or, 2047) -> (bytes | BigInt(2047)),
        Step(LldpReplayOp.Xor, -1) -> (bytes ^ BigInt(-1))
      )
      for ((step, expected) <- cases) {
        send(dut, bytes, steps = Seq(step), displacement = -7)
        check(dut, expected - 7)
        retire(dut)
      }
    }
  }

  it should "execute both steps with RV64 word semantics and retain the address until accepted" in {
    test(new LldpReplay(sourceBits = 3)) { dut =>
      dut.io.output.ready.poke(false.B)
      send(
        dut,
        bytes = BigInt("1234567880000000", 16),
        displacement = 12,
        steps = Seq(Step(LldpReplayOp.Sar, 31, word = true), Step(LldpReplayOp.And, -16))
      )
      check(dut, -4)
      dut.clock.step(4)
      check(dut, -4)
      retire(dut)
      send(dut, bytes = 0x1080, steps = Seq(Step(LldpReplayOp.Add, -16)), displacement = -16)
      check(dut, 0x1060)
    }
  }

  it should "retain each owner while independent values overlap under output backpressure" in {
    test(new LldpReplay(sourceBits = 3)) { dut =>
      val input = dut.io.input
      dut.io.output.ready.poke(false.B)
      input.bits.descriptor.displacement.poke(4.S)
      input.bits.descriptor.length.poke(1.U)
      input.bits.floating.poke(false.B)
      input.bits.size.poke(3.U)
      input.bits.sext.poke(false.B)
      input.valid.poke(true.B)
      for (i <- 1 to 3) {
        input.ready.expect(true.B)
        input.bits.source.poke(i.U)
        input.bits.bytes.poke((i * 64).U)
        dut.clock.step()
      }
      input.valid.poke(false.B)
      input.ready.expect(false.B)
      dut.clock.step(4)
      dut.io.output.ready.poke(true.B)
      for (i <- 1 to 3) {
        dut.io.output.valid.expect(true.B)
        dut.io.output.bits.source.expect(i.U)
        dut.io.output.bits.vaddr.expect((i * 64 + 4).U)
        dut.clock.step()
      }
      dut.io.output.valid.expect(false.B)
    }
  }

  it should "consume FP and dependency-only descriptors without emitting a value address" in {
    test(new LldpReplay(sourceBits = 3)) { dut =>
      dut.io.output.ready.poke(false.B)
      send(dut, bytes = 0x1000, floating = true)
      dut.io.output.valid.expect(false.B)
      send(dut, bytes = 0x1000, dependencyOnly = true)
      dut.io.output.valid.expect(false.B)
    }
  }
}
