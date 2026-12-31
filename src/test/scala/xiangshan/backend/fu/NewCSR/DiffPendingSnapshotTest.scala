package xiangshan.backend.fu.NewCSR

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

private class DiffPendingHarness extends Module {
  val io = IO(new Bundle {
    val sample, commit, cancel, stce, softwareSeip, overflow, writeLcofip, wdata = Input(Bool())
    val mip = Input(UInt(64.W))
    val hgeip = Input(UInt(8.W))
    val state = Output(UInt(64.W))
    val guest = Output(UInt(8.W))
    val stip, injectOverflow = Output(Bool())
  })
  val live = Wire(new MipBundle)
  live := io.mip
  val snapshot = new DiffPendingSnapshot(io.sample, io.commit, io.cancel)
  io.state := snapshot.mipState(live, io.softwareSeip, io.mip(InterruptNO.SEI),
    io.stce, io.writeLcofip, io.wdata, io.overflow)
  io.stip := snapshot.hold(io.mip(InterruptNO.STI))
  io.guest := snapshot.hold(io.hgeip)
  io.injectOverflow := snapshot.overflowUpdate(io.overflow)
}

class DiffPendingSnapshotTest extends AnyFlatSpec with ChiselScalatestTester {
  it should "keep STIP and guest pending inputs at the read sample through a stalled commit" in {
    test(new DiffPendingHarness) { dut =>
      val io = dut.io
      io.stce.poke(true.B)
      io.sample.poke(true.B)
      dut.clock.step()
      io.sample.poke(false.B)
      io.mip.poke(0x1020.U)
      io.hgeip.poke(2.U)
      dut.clock.step(8)
      io.commit.poke(true.B)
      io.state.expect(0.U)
      io.stip.expect(false.B)
      io.guest.expect(0.U)
      dut.clock.step()
      io.commit.poke(false.B)
      io.state.expect(0x1020.U)
      io.stip.expect(true.B)
      io.guest.expect(2.U)

      io.sample.poke(true.B)
      dut.clock.step()
      io.sample.poke(false.B)
      io.mip.poke(0.U)
      io.hgeip.poke(0.U)
      io.state.expect(0x1020.U)
      io.cancel.poke(true.B)
      io.state.expect(0.U)
      io.guest.expect(0.U)
      dut.clock.step()
      io.cancel.poke(false.B)
      io.state.expect(0.U)
    }
  }

  it should "compare software writes while deferring a concurrent external edge and overflow" in {
    test(new DiffPendingHarness) { dut =>
      val io = dut.io
      io.sample.poke(true.B)
      dut.clock.step()
      io.sample.poke(false.B)
      io.mip.poke(0x222.U) // SSIP and writable STIP set, external SEIP asserted
      io.state.expect(0x22.U)
      io.softwareSeip.poke(true.B)
      io.state.expect(0x222.U)
      io.overflow.poke(true.B)
      dut.clock.step()
      io.overflow.poke(false.B)
      io.mip.poke(0x2222.U)
      dut.clock.step(3)
      io.commit.poke(true.B)
      io.state.expect(0x222.U)
      io.injectOverflow.expect(false.B)
      dut.clock.step()
      io.commit.poke(false.B)
      io.state.expect(0x2222.U)
      io.injectOverflow.expect(true.B)
      dut.clock.step()
      io.injectOverflow.expect(false.B)
    }
  }

  it should "defer an overflow that takes priority over a software clear" in {
    test(new DiffPendingHarness) { dut =>
      val io = dut.io
      for (atSample <- Seq(true, false)) {
        io.mip.poke(0.U)
        io.sample.poke(true.B)
        io.overflow.poke(atSample.B)
        dut.clock.step()
        io.sample.poke(false.B)
        io.writeLcofip.poke(true.B)
        io.overflow.poke((!atSample).B)
        dut.clock.step()
        io.writeLcofip.poke(false.B)
        io.overflow.poke(false.B)
        io.mip.poke(0x2000.U)
        dut.clock.step(2)
        io.commit.poke(true.B)
        io.state.expect(0.U)
        io.injectOverflow.expect(false.B)
        dut.clock.step()
        io.commit.poke(false.B)
        io.state.expect(0x2000.U)
        io.injectOverflow.expect(true.B)
        dut.clock.step()
      }
    }
  }
}
