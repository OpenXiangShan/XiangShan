package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xscache.openLLC.{OpenLLCParam, OpenLLCParamKey, PrismMetaBank}
import xscache.prism._

class PrismControllerHarness extends Module {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48,
      prism = Some(PrismParams(moduleTestGeometry = true)))
  }
  val io = IO(new Bundle {
    val event = Flipped(Decoupled(new PrismObservedEvent))
    val startSampling = Flipped(Decoupled(UInt(64.W)))
    val clearFilterThrough = Flipped(Valid(UInt(64.W)))
    val candidate = Decoupled(new PrismCandidate)
    val accepted = Flipped(Decoupled(Bool()))
    val initialized = Output(Bool())
    val complete = Valid(new PrismEventResult)
  })
  val controller = Module(new PrismController)
  val bank = Module(new PrismMetaBank)
  controller.io.event <> io.event
  controller.io.startSampling <> io.startSampling
  controller.io.clearFilterThrough := io.clearFilterThrough
  controller.io.restart := false.B
  controller.io.halt := false.B
  controller.io.epoch := 0.U
  controller.io.permissionEpoch := 0.U
  controller.io.resize.ready := true.B
  controller.io.resized.valid := RegNext(controller.io.resize.fire, false.B)
  controller.io.resized.bits := true.B
  io.candidate <> controller.io.candidate
  controller.io.accepted <> io.accepted
  controller.io.metadata <> bank.io.command
  controller.io.metadataResult <> bank.io.result
  controller.io.metadataIdle := !bank.io.busy
  bank.io.markovWays := controller.io.allocation.markovWays
  bank.io.patWays := controller.io.allocation.patWays
  bank.io.normalRead.valid := false.B
  bank.io.normalRead.bits := 0.U.asTypeOf(bank.io.normalRead.bits)
  bank.io.normalWrite.valid := false.B
  bank.io.normalWrite.bits := 0.U.asTypeOf(bank.io.normalWrite.bits)
  bank.io.normalWriteData := 0.U.asTypeOf(bank.io.normalWriteData)
  bank.io.clear.valid := false.B
  bank.io.clear.bits := 0.U.asTypeOf(bank.io.clear.bits)
  io.initialized := controller.io.initialized && bank.io.initialized
  io.complete := controller.io.complete
}

class PrismControllerTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismController sampling start"

  it should "preserve the warmup Filter until an explicit runtime clear" in {
    simulate(new PrismControllerHarness) { dut =>
      dut.io.event.valid.poke(false.B)
      dut.io.event.bits.event.pc.poke(0.U)
      dut.io.event.bits.event.block.poke(0.U)
      dut.io.event.bits.event.sequence.poke(0.U)
      dut.io.event.bits.event.hit.poke(false.B)
      dut.io.event.bits.event.useful.poke(false.B)
      dut.io.event.bits.event.eviction.poke(false.B)
      dut.io.event.bits.sample.useful.poke(false.B)
      dut.io.event.bits.sample.llcHitPrefix.poke(0.U)
      dut.io.event.bits.sample.llcLoadPrefix.poke(0.U)
      dut.io.event.bits.fetch.poke(false.B)
      dut.io.event.bits.late.poke(false.B)
      dut.io.startSampling.valid.poke(false.B)
      dut.io.startSampling.bits.poke(0.U)
      dut.io.clearFilterThrough.valid.poke(false.B)
      dut.io.clearFilterThrough.bits.poke(0.U)
      dut.io.candidate.ready.poke(true.B)
      dut.io.accepted.valid.poke(false.B)
      dut.io.accepted.bits.poke(true.B)
      dut.clock.step(16400)
      dut.io.initialized.expect(true.B)
      var sequence = 0
      def access(block: Int): Seq[BigInt] = {
        sequence += 1
        dut.io.event.bits.event.pc.poke(0x1000.U)
        dut.io.event.bits.event.block.poke(block.U)
        dut.io.event.bits.event.sequence.poke(sequence.U)
        dut.io.event.valid.poke(true.B)
        dut.io.event.ready.expect(true.B)
        dut.clock.step()
        dut.io.event.valid.poke(false.B)
        val candidates = collection.mutable.ArrayBuffer.empty[BigInt]
        var waited = 0
        while (!dut.io.complete.valid.peek().litToBoolean && waited < 300) {
          if (dut.io.candidate.valid.peek().litToBoolean) {
            candidates += dut.io.candidate.bits.block.peek().litValue
          }
          dut.io.accepted.valid.poke(dut.io.accepted.ready.peek().litToBoolean.B)
          dut.clock.step()
          waited += 1
        }
        assert(waited < 300, s"controller event $sequence did not complete")
        dut.io.complete.bits.aborted.expect(false.B)
        dut.io.accepted.valid.poke(false.B)
        dut.clock.step()
        candidates.toSeq
      }
      Seq(4, 8, 12, 16).foreach(block => assert(access(block).isEmpty))
      assert(access(4) == Seq(BigInt(16)))
      assert(access(20).isEmpty)
      dut.io.startSampling.bits.poke(sequence.U)
      dut.io.startSampling.valid.poke(true.B)
      dut.io.startSampling.ready.expect(true.B)
      dut.clock.step()
      dut.io.startSampling.valid.poke(false.B)
      assert(access(4).isEmpty)
      assert(access(20).isEmpty)
      dut.io.clearFilterThrough.bits.poke(sequence.U)
      dut.io.clearFilterThrough.valid.poke(true.B)
      dut.clock.step()
      dut.io.clearFilterThrough.valid.poke(false.B)
      assert(access(4) == Seq(BigInt(20)))
    }
  }
}
