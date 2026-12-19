package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism.PrismIssue

class PrismIssueTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM issue acceptance"

  it should "account for permission, capacity, duplicates, backpressure, and permission changes" in {
    simulate(new PrismIssue(trace = true)) { dut =>
      dut.io.candidate.valid.poke(false.B)
      dut.io.accepted.ready.poke(false.B)
      dut.io.request.ready.poke(false.B)
      dut.io.protection.changed.poke(false.B)
      dut.io.stop.poke(false.B)
      dut.io.protection.request.ready.poke(false.B)
      dut.io.protection.response.valid.poke(false.B)
      dut.io.protection.response.bits.poke(true.B)
      dut.clock.step()

      def candidate(block: Int): Unit = {
        dut.io.candidate.ready.expect(true.B)
        dut.io.candidate.valid.poke(true.B)
        dut.io.candidate.bits.block.poke(block.U)
        dut.io.candidate.bits.pat.poke((block % 2 == 0).B)
        dut.io.candidate.bits.sequence.poke((block * 10).U)
        dut.io.candidate.bits.step.poke(0.U)
        dut.io.candidate.bits.permissionEpoch.poke(dut.io.permissionEpoch.peek().litValue.U)
        dut.clock.step()
        dut.io.candidate.valid.poke(false.B)
      }
      def finish(block: Int, permitted: Boolean, expected: Boolean): Unit = {
        dut.io.protection.request.valid.expect(true.B)
        dut.io.protection.request.bits.expect((block * 64).U)
        dut.clock.step(2)
        dut.io.protection.request.bits.expect((block * 64).U)
        dut.io.protection.request.ready.poke(true.B)
        dut.clock.step()
        dut.io.protection.request.ready.poke(false.B)
        dut.io.protection.response.valid.poke(true.B)
        dut.io.protection.response.bits.poke(permitted.B)
        dut.io.protection.response.ready.expect(true.B)
        dut.clock.step()
        dut.io.protection.response.valid.poke(false.B)
        dut.io.accepted.valid.expect(true.B)
        dut.io.accepted.bits.expect(expected.B)
        dut.clock.step(2)
        dut.io.accepted.bits.expect(expected.B)
        dut.io.accepted.ready.poke(true.B)
        dut.clock.step()
        dut.io.accepted.ready.poke(false.B)
      }
      candidate(1)
      finish(1, permitted = false, expected = false)
      dut.io.occupancy.expect(0.U)
      for (block <- 1 to 16) {
        candidate(block)
        finish(block, permitted = true, expected = true)
      }
      dut.io.occupancy.expect(16.U)
      candidate(17)
      finish(17, permitted = true, expected = false)
      dut.io.request.bits.candidate.block.expect(1.U)
      dut.io.request.ready.poke(true.B)
      dut.clock.step()
      dut.io.request.ready.poke(false.B)
      candidate(2)
      finish(2, permitted = true, expected = false)
      dut.io.occupancy.expect(15.U)

      candidate(20)
      dut.io.protection.request.ready.poke(true.B)
      dut.clock.step()
      dut.io.protection.request.ready.poke(false.B)
      dut.io.protection.changed.poke(true.B)
      dut.clock.step()
      dut.io.protection.changed.poke(false.B)
      dut.io.occupancy.expect(0.U)
      dut.io.request.valid.expect(false.B)
      dut.io.permissionEpoch.expect(1.U)
      dut.io.protection.response.valid.poke(true.B)
      dut.io.protection.response.bits.poke(true.B)
      dut.clock.step()
      dut.io.protection.response.valid.poke(false.B)
      dut.io.accepted.bits.expect(false.B)
      dut.io.accepted.ready.poke(true.B)
      dut.clock.step()
      dut.io.accepted.ready.poke(false.B)
      candidate(21)
      finish(21, permitted = true, expected = true)
      dut.io.request.bits.candidate.block.expect(21.U)
      dut.io.request.bits.permissionEpoch.expect(1.U)
    }
  }
}
