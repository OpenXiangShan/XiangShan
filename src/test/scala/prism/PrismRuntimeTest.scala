package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism._

class PrismRuntimeTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM runtime control"

  private def initialize(dut: PrismRuntime): Unit = {
    dut.io.control.valid.poke(true.B)
    dut.io.control.bits.poke(true.B)
    dut.io.retired.poke(0.U)
    dut.io.debtFree.poke(true.B)
    dut.io.observationsEmpty.poke(true.B)
    dut.io.controllerBusy.poke(false.B)
    dut.io.metadataIdle.poke(true.B)
    dut.io.inputFault.poke(false.B)
    dut.io.resize.valid.poke(false.B)
    dut.io.resize.bits.markovWays.poke(1.U)
    dut.io.resize.bits.patWays.poke(2.U)
    dut.io.request.ready.poke(false.B)
    dut.io.complete.valid.poke(false.B)
    dut.io.complete.bits.poke(true.B)
    dut.io.allocation.markovWays.poke(8.U)
    dut.io.allocation.patWays.poke(0.U)
    dut.io.enabled.poke(true.B)
    dut.io.partitionBusy.poke(false.B)
  }

  private def awaitRequest(dut: PrismRuntime, enabled: Boolean): Unit = {
    var cycles = 0
    while (!dut.io.request.valid.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.io.request.bits.enable.expect(enabled.B)
    dut.io.request.ready.poke(true.B)
    dut.clock.step()
    dut.io.request.ready.poke(false.B)
  }

  private def finish(dut: PrismRuntime, enabled: Boolean): Unit = {
    dut.io.complete.valid.poke(true.B)
    dut.io.complete.ready.expect(true.B)
    dut.io.enabled.poke(enabled.B)
    dut.clock.step()
    dut.io.complete.valid.poke(false.B)
  }

  it should "start once at the real retired instruction threshold after the control becomes valid" in {
    simulate(new PrismRuntime(PrismParams())) { dut =>
      initialize(dut)
      dut.io.control.valid.poke(false.B)
      dut.io.retired.poke(999999.U)
      dut.io.stopIssue.expect(true.B)
      dut.io.observe.expect(false.B)
      dut.clock.step()
      dut.io.retired.poke(2.U)
      dut.io.control.valid.poke(true.B)
      dut.io.startSampling.expect(true.B)
      dut.io.startBefore.expect(false.B)
      dut.clock.step()
      dut.io.retired.poke(0.U)
      dut.io.retiredTotal.expect(1000001.U)
      dut.io.warmupReached.expect(true.B)
      dut.io.startSampling.expect(false.B)
      dut.io.observe.expect(true.B)
      dut.clock.step(8)
      dut.io.startSampling.expect(false.B)
    }
  }

  it should "finish a pending resize, drain, close, and honor a new close during reborrowing" in {
    simulate(new PrismRuntime(PrismParams(warmupInsts = 4))) { dut =>
      initialize(dut)
      dut.io.retired.poke(4.U)
      dut.clock.step()
      dut.io.retired.poke(0.U)
      dut.io.resize.valid.poke(true.B)
      dut.io.resize.ready.expect(true.B)
      dut.clock.step()
      dut.io.resize.valid.poke(false.B)
      dut.io.control.bits.poke(false.B)
      dut.io.debtFree.poke(false.B)
      dut.io.stopIssue.expect(true.B)
      dut.io.observe.expect(false.B)
      dut.clock.step(2)
      awaitRequest(dut, enabled = true)
      dut.io.request.valid.expect(false.B)
      dut.io.complete.valid.poke(true.B)
      dut.io.resized.valid.expect(true.B)
      dut.io.resized.bits.expect(true.B)
      dut.clock.step()
      dut.io.complete.valid.poke(false.B)
      dut.io.allocation.markovWays.poke(1.U)
      dut.io.allocation.patWays.poke(2.U)
      dut.io.control.bits.poke(true.B)
      dut.clock.step(8)
      dut.io.request.valid.expect(false.B)
      dut.io.observe.expect(false.B)
      dut.io.debtFree.poke(true.B)
      awaitRequest(dut, enabled = false)
      finish(dut, enabled = false)
      awaitRequest(dut, enabled = true)
      dut.io.control.bits.poke(false.B)
      dut.clock.step(2)
      dut.io.control.bits.poke(true.B)
      dut.io.complete.valid.poke(true.B)
      dut.io.enabled.poke(true.B)
      dut.io.allocation.markovWays.poke(8.U)
      dut.io.allocation.patWays.poke(0.U)
      dut.io.restart.expect(true.B)
      dut.io.startSampling.expect(false.B)
      dut.clock.step()
      dut.io.complete.valid.poke(false.B)
      dut.io.observe.expect(false.B)
      awaitRequest(dut, enabled = false)
      finish(dut, enabled = false)
      awaitRequest(dut, enabled = true)
      dut.io.complete.valid.poke(true.B)
      dut.io.enabled.poke(true.B)
      dut.io.restart.expect(true.B)
      dut.io.startSampling.expect(true.B)
      dut.io.startBefore.expect(true.B)
      dut.clock.step()
      dut.io.complete.valid.poke(false.B)
      dut.io.observe.expect(true.B)
      dut.io.stopIssue.expect(false.B)
      dut.io.fault.expect(false.B)
    }
  }

  it should "preserve a backpressured request through a fault and forward the failed completion" in {
    simulate(new PrismRuntime(PrismParams())) { dut =>
      initialize(dut)
      dut.io.resize.valid.poke(true.B)
      dut.clock.step()
      dut.io.resize.valid.poke(false.B)
      dut.io.request.valid.expect(true.B)
      dut.io.inputFault.poke(true.B)
      dut.clock.step()
      dut.io.inputFault.poke(false.B)
      dut.clock.step(5)
      dut.io.request.valid.expect(true.B)
      dut.io.request.bits.allocation.markovWays.expect(1.U)
      dut.io.request.bits.allocation.patWays.expect(2.U)
      dut.io.stopIssue.expect(true.B)
      awaitRequest(dut, enabled = true)
      dut.io.complete.valid.poke(true.B)
      dut.io.complete.bits.poke(false.B)
      dut.io.resized.valid.expect(true.B)
      dut.io.resized.bits.expect(false.B)
      dut.clock.step()
      dut.io.complete.valid.poke(false.B)
      dut.io.fault.expect(true.B)
      dut.io.observe.expect(false.B)
      dut.io.control.bits.poke(false.B)
      dut.clock.step(3)
      dut.io.control.bits.poke(true.B)
      dut.clock.step(3)
      dut.io.request.valid.expect(false.B)
    }
  }

  it should "start sampling once on each reset-enabled session and reopening" in {
    simulate(new PrismRuntime(PrismParams(sampleAtReset = true))) { dut =>
      initialize(dut)
      dut.io.startSampling.expect(true.B)
      dut.io.startBefore.expect(true.B)
      dut.clock.step()
      dut.io.startSampling.expect(false.B)
      dut.io.control.bits.poke(false.B)
      awaitRequest(dut, enabled = false)
      finish(dut, enabled = false)
      dut.io.control.bits.poke(true.B)
      awaitRequest(dut, enabled = true)
      dut.io.complete.valid.poke(true.B)
      dut.io.enabled.poke(true.B)
      dut.io.restart.expect(true.B)
      dut.io.startSampling.expect(true.B)
      dut.io.startBefore.expect(true.B)
      dut.clock.step()
      dut.io.complete.valid.poke(false.B)
      dut.io.startSampling.expect(false.B)
      dut.clock.step(4)
      dut.io.startSampling.expect(false.B)
    }
  }
}
