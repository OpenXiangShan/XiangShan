package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism.PrismAllocationPolicy

class PrismAllocationPolicyTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismAllocationPolicy"

  it should "handle zero denominators, equality, boundaries and full-width counters" in {
    simulate(new PrismAllocationPolicy) { dut =>
      dut.io.window.valid.poke(false.B)
      dut.io.allocation.ready.poke(false.B)
      def check(hits: BigInt, loads: BigInt, useful: BigInt, queued: BigInt,
                failed: BigInt, oldWays: Int, markov: Int, pat: Int): Unit = {
        dut.io.window.ready.expect(true.B)
        dut.io.window.bits.llcHits.poke(hits.U)
        dut.io.window.bits.llcLoads.poke(loads.U)
        dut.io.window.bits.useful.poke(useful.U)
        dut.io.window.bits.queued.poke(queued.U)
        dut.io.window.bits.failed.poke(failed.U)
        dut.io.window.bits.markovWays.poke(oldWays.U)
        dut.io.window.valid.poke(true.B)
        dut.clock.step()
        dut.io.window.valid.poke(false.B)
        dut.clock.step(3)
        dut.io.allocation.valid.expect(true.B)
        dut.io.allocation.bits.markovWays.expect(markov.U)
        dut.io.allocation.bits.patWays.expect(pat.U)
        dut.clock.step(4)
        dut.io.allocation.bits.markovWays.expect(markov.U)
        dut.io.allocation.bits.patWays.expect(pat.U)
        dut.io.allocation.ready.poke(true.B)
        dut.clock.step()
        dut.io.allocation.ready.poke(false.B)
      }
      check(0, 0, 0, 0, 14999, 8, 8, 0)
      check(0, 0, 0, 0, 15000, 1, 1, 1)
      check(0, 0, 1, 2, 29999, 1, 8, 1)
      check(1, 2, 0, 0, 30000, 8, 1, 2)
      check(2, 3, 1, 1, 0, 8, 8, 0)
      check(2, 3, 1, 1, 0, 1, 1, 0)
      check(3, 4, 1, 1, 0, 8, 1, 0)
      check(1, 4, 1, 1, 0, 1, 8, 0)
      val maximum = (BigInt(1) << 64) - 1
      check(maximum, maximum, maximum, maximum, maximum, 8, 1, 2)
      check(0, maximum, maximum, maximum, 0, 1, 8, 0)
    }
  }
}
