package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism.PrismTraining

class PrismTrainingTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismTraining"

  it should "keep UAM history and adjust degree only at an exact count of 64" in {
    simulate(new PrismTraining) { dut =>
      dut.io.abort.poke(false.B)
      dut.io.access.valid.poke(false.B)
      dut.io.view.ready.poke(false.B)
      dut.io.commit.valid.poke(false.B)
      dut.io.commit.bits.poke(0.U)
      dut.io.access.bits.pc.poke(0x1000.U)
      dut.io.access.bits.block.poke(1.U)
      dut.io.access.bits.hit.poke(false.B)
      dut.io.access.bits.useful.poke(false.B)
      dut.clock.step(34)
      dut.io.initialized.expect(true.B)

      def transact(pc: Int, block: Int, accepted: Int = 0, cacheHit: Boolean = false,
                   useful: Boolean = false)(check: => Unit): Unit = {
        dut.io.access.bits.pc.poke(pc.U)
        dut.io.access.bits.block.poke(block.U)
        dut.io.access.bits.hit.poke(cacheHit.B)
        dut.io.access.bits.useful.poke(useful.B)
        dut.io.access.valid.poke(true.B)
        dut.io.access.ready.expect(true.B)
        dut.clock.step()
        dut.io.access.valid.poke(false.B)
        dut.clock.step(2)
        dut.io.view.valid.expect(true.B)
        assert(accepted == 0 || (!dut.io.view.bits.newEntry.peek().litToBoolean &&
          !dut.io.view.bits.duplicate.peek().litToBoolean),
          s"unexpected accepted count at pc=$pc block=$block, history=" +
            dut.io.view.bits.entry.history.map(_.peek().litValue).mkString(","))
        check
        dut.io.view.ready.poke(true.B)
        dut.clock.step()
        dut.io.view.ready.poke(false.B)
        dut.io.commit.valid.poke(true.B)
        dut.io.commit.bits.poke(accepted.U)
        dut.io.commit.ready.expect(true.B)
        dut.clock.step()
        dut.io.commit.valid.poke(false.B)
      }

      transact(0x1000, 1) {
        dut.io.view.bits.newEntry.expect(true.B)
        dut.io.view.bits.failed.expect(true.B)
        dut.io.view.bits.entry.degree.expect(3.U)
      }
      transact(0x1000, 2) { dut.io.view.bits.entry.history(0).expect(1.U) }
      transact(0x1000, 3) { dut.io.view.bits.entry.history(1).expect(1.U) }
      transact(0x1000, 4) { dut.io.view.bits.entry.history(2).expect(1.U) }
      transact(0x1000, 4) {
        dut.io.view.bits.duplicate.expect(true.B)
        dut.io.view.bits.failed.expect(true.B)
      }
      transact(0x1000, 2) {
        dut.io.view.bits.failed.expect(true.B)
        dut.io.view.bits.duplicate.expect(false.B)
      }
      for (index <- 0 until 10) transact(0x1000, 100 + index, accepted = 6) {
        dut.io.view.bits.entry.degree.expect(3.U)
      }
      transact(0x1000, 110, accepted = 4) { dut.io.view.bits.entry.issued.expect(60.U) }
      transact(0x1000, 111) {
        dut.io.view.bits.entry.degree.expect(2.U)
        dut.io.view.bits.entry.issued.expect(0.U)
      }

      // A different PC jumps from 60 to 66, preserving the exact-equality behavior.
      transact(0x2000, 1) {}
      for (index <- 0 until 11) transact(0x2000, 200 + index, accepted = 6) {}
      transact(0x2000, 211) {
        dut.io.view.bits.entry.degree.expect(3.U)
        dut.io.view.bits.entry.issued.expect(66.U)
      }
      for (index <- 0 until 64) transact(0x2000, 300 + index, useful = true) {
        dut.io.view.bits.entry.degree.expect((if (index == 63) 4 else 3).U)
      }

      // Replacements retain the old way's age, so untouched equal-age ways tie by slot.
      for (index <- 0 until 16) transact(0x4001 + 32 * index, index + 1) {
        dut.io.view.bits.newEntry.expect(true.B)
      }
      transact(0x4001 + 32 * 16, 50) { dut.io.view.bits.newEntry.expect(true.B) }
      transact(0x4001 + 32, 51) { dut.io.view.bits.newEntry.expect(false.B) }
      transact(0x4001, 52) { dut.io.view.bits.newEntry.expect(true.B) }
    }
  }
}
