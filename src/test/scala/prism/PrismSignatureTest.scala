package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism.PrismSignature

class PrismSignatureTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismSignature"

  it should "match timestamp-based SHiP updates and discard rejected previews" in {
    simulate(new PrismSignature) { dut =>
      case class Sample(block: BigInt = 0, pc: BigInt = 0, stamp: Long = 0,
                        valid: Boolean = false, reused: Boolean = false)
      val samples = Array.fill(256, 12)(Sample())
      val confidence = Array.fill(16384)(0)
      var clock = 0L
      def signature(pc: BigInt): Int = ((pc & ((BigInt(1) << 32) - 1)) % 16381).toInt
      dut.io.prepare.valid.poke(false.B)
      dut.io.prepare.bits.pc.poke(1.U)
      dut.io.prepare.bits.trigger.poke(128.U)
      dut.io.rrpv.ready.poke(false.B)
      dut.io.commit.valid.poke(false.B)
      dut.io.commit.bits.poke(false.B)
      dut.clock.step(16386)
      dut.io.initialized.expect(true.B)

      def run(trigger: BigInt, pc: BigInt, accept: Boolean): Unit = {
        val set = ((trigger >> 7) & 255).toInt
        val matching = samples(set).indexWhere(sample => sample.valid && sample.block == trigger)
        val index = if (matching >= 0) matching else samples(set).indices.minBy(samples(set)(_).stamp)
        val old = samples(set)(index)
        val oldSignature = signature(old.pc)
        val nextConfidence = if (matching >= 0) math.max(0, confidence(oldSignature) - 1)
          else if (!old.reused) math.min(7, confidence(oldSignature) + 1) else confidence(oldSignature)
        val sampled = (trigger & 127) == 0
        val current = signature(pc)
        val predicted = if (sampled && current == oldSignature) nextConfidence else confidence(current)
        dut.io.prepare.bits.trigger.poke(trigger.U)
        dut.io.prepare.bits.pc.poke(pc.U)
        dut.io.prepare.valid.poke(true.B)
        dut.io.prepare.ready.expect(true.B)
        dut.clock.step()
        dut.io.prepare.valid.poke(false.B)
        var waited = 0
        while (!dut.io.rrpv.valid.peek().litToBoolean && waited < 12) {
          dut.clock.step()
          waited += 1
        }
        dut.io.rrpv.valid.expect(true.B)
        dut.io.rrpv.bits.expect((if (predicted == 7) 3 else 2).U)
        dut.clock.step(2)
        dut.io.rrpv.bits.expect((if (predicted == 7) 3 else 2).U)
        dut.io.rrpv.ready.poke(true.B)
        dut.clock.step()
        dut.io.rrpv.ready.poke(false.B)
        dut.io.commit.bits.poke(accept.B)
        dut.io.commit.valid.poke(true.B)
        dut.io.commit.ready.expect(true.B)
        dut.clock.step()
        dut.io.commit.valid.poke(false.B)
        if (accept && sampled) {
          confidence(oldSignature) = nextConfidence
          samples(set)(index) = if (matching >= 0) old.copy(stamp = clock, reused = true)
            else Sample(trigger, pc, clock, valid = true, reused = false)
          clock += 1
        }
      }

      for (set <- 0 until 7) run(BigInt(32768 + set * 128), 16381, accept = true)
      run(1, 16381, accept = true)
      run(32768, 16381, accept = true)
      run(1, 16381, accept = false)
      val random = new scala.util.Random(20261217)
      for (_ <- 0 until 160) {
        val trigger = BigInt((1 + random.nextInt(20)) * 32768 + random.nextInt(2) * 128)
        val pc = BigInt(random.nextInt(8) + 1) + (if (random.nextBoolean()) BigInt(1) << 40 else BigInt(0))
        run(trigger, pc, accept = random.nextInt(5) != 0)
      }
      for (pc <- 0 until 8) run(1, pc, accept = true)
    }
  }
}
