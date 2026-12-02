package xiangshan.mem.prefetch

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.PerfCounterOptions
import utility.PerfCounterOptionsKey
import utility.XSPerfLevel

class StreamTargetProbeTest extends AnyFlatSpec with ChiselSim {
  behavior of "StreamTargetProbe"

  it should "drain expired targets one per cycle, cancel stale owners and keep sampling disabled PCs" in {
    implicit val p: Parameters = Parameters.empty.alterPartial {
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    }
    simulate(new StreamTargetProbe(48, 15)) { dut =>
      val io     = dut.io
      val pc     = 0x408ba
      var random = 1
      def issue(address: Int, target: Int, allocOnSample: Boolean = false, visitOnSample: Option[Int] = None): Unit = {
        io.issuePc.poke(address.U)
        io.candidate.valid.poke(true.B)
        io.candidate.bits.poke(target.U)
        var sampled = false
        while (!sampled) {
          sampled = (random & 15) == 0
          io.regionAlloc.poke((sampled && allocOnSample).B)
          io.visit.valid.poke((sampled && visitOnSample.nonEmpty).B)
          io.visit.bits.poke(visitOnSample.getOrElse(0).U)
          dut.clock.step()
          random = (random >> 1) ^ (if ((random & 1) != 0) 0xb400 else 0)
        }
        io.regionAlloc.poke(false.B)
        io.candidate.valid.poke(false.B)
        io.visit.valid.poke(false.B)
      }
      def age(n: Int): Unit = {
        io.regionAlloc.poke(true.B)
        dut.clock.step(n)
        io.regionAlloc.poke(false.B)
      }
      def visit(target: Int): Unit = {
        io.visit.bits.poke(target.U)
        io.visit.valid.poke(true.B)
        dut.clock.step()
        io.visit.valid.poke(false.B)
      }
      def check(address: Int, expected: Boolean): Unit = {
        io.issuePc.poke(address.U)
        io.inheritPc.poke(address.U)
        io.allowDeep.expect(expected.B)
        io.allowInherit.expect(expected.B)
      }

      io.visitMiss.poke(true.B)
      io.flush.poke(false.B)
      io.visit.valid.poke(false.B)
      io.visit.bits.poke(0.U)
      io.candidate.valid.poke(false.B)
      io.regionAlloc.poke(false.B)
      check(pc, true)
      issue(pc, 1, allocOnSample = true)
      issue(pc, 2)
      issue(pc, 3) // Beyond the two-probe cap.
      age(1535)
      check(pc, true)
      age(1)
      visit(1)        // Both probes expired together. A late hit must not earn credit.
      check(pc, true) // First debit leaves the score at 8.
      dut.clock.step()
      check(pc, false)
      visit(3)
      check(pc, false)
      // The visit is already at the sampled target. A second visit cannot
      // credit this sample even though there was no older probe to retire.
      issue(pc, 6, visitOnSample = Some(6))
      visit(6)
      check(pc, false)
      issue(pc, 4)
      io.flush.poke(true.B)
      io.visit.valid.poke(true.B)
      io.visit.bits.poke(4.U)
      dut.clock.step()
      io.flush.poke(false.B)
      io.visit.valid.poke(false.B)
      visit(4)
      check(pc, false)
      issue(pc, 5)
      visit(5)
      check(pc, true)

      // All five PCs map to one set. After filling four invalid ways, PLRU
      // replaces the first owner, which has two older probes in flight.
      val colliding = (1 to 5).map(_ * 256)
      issue(colliding.head, 10)
      issue(colliding.head, 11)
      for (i <- 1 until 4) issue(colliding(i), 11 + i)
      age(100)
      issue(colliding.last, 15)
      age(1436)
      dut.clock.step(8)
      check(colliding.last, true)
      issue(colliding.last, 16)
      age(1536)
      dut.clock.step(2)
      check(colliding.last, false)

      // A live hit wins the only write port even when another owner is due.
      val otherPc = 0x1112
      issue(otherPc, 100)
      age(1)
      issue(colliding.last, 101)
      age(1535)
      visit(101)
      check(colliding.last, true)
      dut.clock.step()

      // This coincident sample must yield to the hit. Only target 104 can
      // expire for the new owner, leaving its initial 9 at the threshold of 8.
      val newPc = 0x2114
      issue(colliding.last, 102)
      issue(newPc, 103, visitOnSample = Some(102))
      issue(newPc, 104)
      age(1536)
      dut.clock.step(2)
      check(newPc, true)
    }
  }
}
