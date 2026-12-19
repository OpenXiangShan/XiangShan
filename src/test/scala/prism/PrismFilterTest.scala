package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism.PrismFilter

class PrismFilterTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismFilter"

  it should "honor FIFO replacement, zero targets and the overflow sequence cutoff" in {
    simulate(new PrismFilter) { dut =>
      dut.io.command.valid.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.io.clearThrough.valid.poke(false.B)
      dut.io.clearThrough.bits.poke(0.U)
      var sequence = 1
      def start(block: Int, target: Int, operation: Int, seq: Int): Unit = {
        dut.io.command.ready.expect(true.B)
        dut.io.command.bits.block.poke(block.U)
        dut.io.command.bits.target.poke(target.U)
        dut.io.command.bits.operation.poke(operation.U)
        dut.io.command.bits.sequence.poke(seq.U)
        dut.io.command.valid.poke(true.B)
        dut.clock.step()
        dut.io.command.valid.poke(false.B)
      }
      def finish(expectedHit: Boolean, expectedTarget: Int, committed: Boolean = true): Unit = {
        dut.clock.step(2)
        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.hit.expect(expectedHit.B)
        dut.io.result.bits.target.expect(expectedTarget.U)
        dut.io.result.bits.committed.expect(committed.B)
        dut.clock.step(2)
        dut.io.result.bits.hit.expect(expectedHit.B)
        dut.io.result.bits.target.expect(expectedTarget.U)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
      }
      def command(block: Int, target: Int, operation: Int, hit: Boolean, oldTarget: Int): Unit = {
        start(block, target, operation, sequence)
        sequence += 1
        finish(hit, oldTarget)
      }
      def hash(block: Int): Int = block ^ (block >>> 7) ^ (block >>> 13) ^ (block >>> 21)
      val colliders = (1 until 4096).filter(block => (hash(block) & 31) == 0).take(9)
      for (block <- colliders.take(8)) command(block, block + 1, 1, hit = false, oldTarget = 0)
      command(colliders(0), 0, 1, hit = true, oldTarget = colliders(0) + 1)
      command(colliders(0), 0, 0, hit = true, oldTarget = 0)
      command(colliders(8), 7, 1, hit = false, oldTarget = 0)
      command(colliders(0), 0, 0, hit = false, oldTarget = 0)
      command(colliders(1), 0, 2, hit = true, oldTarget = colliders(1) + 1)
      command(colliders(1), 0, 0, hit = false, oldTarget = 0)

      // An already-read older remember cannot resurrect state after an overflow.
      start(1, 99, 1, seq = 90)
      dut.clock.step()
      dut.io.clearThrough.valid.poke(true.B)
      dut.io.clearThrough.bits.poke(100.U)
      dut.clock.step()
      dut.io.clearThrough.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.committed.expect(false.B)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)
      start(1, 0, 0, seq = 101)
      finish(expectedHit = false, expectedTarget = 0)
      start(1, 23, 1, seq = 102)
      finish(expectedHit = false, expectedTarget = 0)
      start(1, 55, 1, seq = 99)
      finish(expectedHit = false, expectedTarget = 0, committed = false)
      start(1, 0, 0, seq = 103)
      finish(expectedHit = true, expectedTarget = 23)
    }
  }
}
