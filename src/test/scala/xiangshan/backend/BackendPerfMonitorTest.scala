package xiangshan.backend

import chisel3._
import chisel3.util.ShiftRegister
import chiseltest._
import freechips.rocketchip.rocket.CSRs
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.PerfEvent
import xiangshan.backend.dispatch.MixedHpmAccess

private class BackendPerfMonitorHarness extends Module {
  implicit val p: Parameters = Parameters.empty
  val io = IO(new Bundle {
    val selectors = Input(Vec(4, UInt(64.W)))
    val commit = Input(UInt(6.W))
    val walk = Input(Bool())
    val other = Input(Bool())
    val increments = Output(Vec(4, UInt(6.W)))
    val robEmpty = Input(Bool())
    val addr = Input(UInt(12.W))
    val waitHpm = Output(Bool())
  })

  // Two registers each in ROB and CtrlBlock. Only the commit has a bypass.
  val events = Seq(0.U, io.other, io.commit, io.walk).map(_.asTypeOf(new PerfEvent))
  val aligned = events.map(ShiftRegister(_, 4))
  val (increments, mixed) = BackendPerfMonitor(io.selectors, aligned, 2, Seq(events(2))).unzip
  io.increments := VecInit(increments)
  io.waitHpm := MixedHpmAccess.draining(io.robEmpty) && MixedHpmAccess(io.addr, mixed, 8)
}

class BackendPerfMonitorTest extends AnyFlatSpec with ChiselScalatestTester {
  it should "wait only for affected CSRs while mixed commit events are in flight" in {
    test(new BackendPerfMonitorHarness) { dut =>
      val io = dut.io
      io.selectors(0).poke(2.U) // commit only
      io.selectors(1).poke((2 | (3 << 10)).U) // commit OR walk
      io.selectors(2).poke(1.U) // no commit source
      io.selectors(3).poke((BigInt(2) | (BigInt(1) << 30) | (BigInt(1) << 50)).U) // commit AND other
      io.robEmpty.poke(false.B)
      dut.clock.step(8)
      io.robEmpty.poke(true.B)
      def check(addr: Int, waitForCommit: Boolean): Unit = {
        io.addr.poke(addr.U)
        io.waitHpm.expect(waitForCommit.B)
      }
      for (cycle <- 0 to 4) {
        for (addr <- Seq(CSRs.mhpmcounter12, CSRs.hpmcounter12, CSRs.mhpmevent12, CSRs.mhpmcounter14,
          CSRs.scountovf, CSRs.mcountinhibit)) check(addr, cycle < 4)
        for (addr <- Seq(CSRs.mhpmcounter11, CSRs.mhpmcounter13, CSRs.mhpmcounter15, CSRs.mcycle))
          check(addr, false)
        dut.clock.step()
      }
      io.robEmpty.poke(false.B)
      dut.clock.step()
      io.robEmpty.poke(true.B)
      check(CSRs.mhpmcounter12, true)
      io.selectors(1).poke(2.U)
      io.selectors(3).poke(0.U)
      check(CSRs.mhpmcounter12, false)
      check(CSRs.scountovf, false)
    }
  }

  it should "align mixed reductions while bypassing commit-only counters independently" in {
    test(new BackendPerfMonitorHarness) { dut =>
      val commit = BigInt(2)
      val walk = BigInt(3)
      val other = BigInt(1)
      dut.io.selectors(0).poke((commit | (walk << 10) | (BigInt(1) << 40)).U) // commit AND walk
      dut.io.selectors(1).poke(commit.U)
      dut.io.selectors(2).poke((commit | (other << 30) | (BigInt(1) << 50)).U) // commit AND other
      dut.io.selectors(3).poke(((commit << 20) | (commit << 30) | (BigInt(4) << 45)).U) // commit + commit

      dut.io.commit.poke(0.U)
      dut.io.walk.poke(true.B)
      dut.io.other.poke(false.B)
      dut.clock.step(8)

      // One uop retires immediately after walk, coinciding only with other.
      for (cycle <- 1 to 10) {
        dut.io.walk.poke(false.B)
        dut.io.commit.poke((if (cycle == 1) 1 else 0).U)
        dut.io.other.poke((cycle == 1).B)
        dut.clock.step()
        dut.io.increments(0).expect(0.U)
        dut.io.increments(1).expect((if (cycle == 3) 1 else 0).U)
        dut.io.increments(2).expect((if (cycle == 7) 1 else 0).U)
        dut.io.increments(3).expect((if (cycle == 3) 2 else 0).U)
      }
    }
  }
}
