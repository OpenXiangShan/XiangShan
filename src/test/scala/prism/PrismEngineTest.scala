package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xscache.openLLC.{OpenLLCParam, OpenLLCParamKey, PrismMetaBank}
import xscache.prism._

class PrismEngineHarness extends Module {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48,
      prism = Some(xscache.prism.PrismParams(moduleTestGeometry = true, trace = true)))
  }
  val io = IO(new Bundle {
    val event = Flipped(Decoupled(new PrismEvent))
    val complete = Valid(new PrismEventResult)
    val candidate = Decoupled(new PrismCandidate)
    val accepted = Flipped(Decoupled(Bool()))
    val initialized = Output(Bool())
    val reads = Output(Bool())
    val writes = Output(Bool())
  })
  val engine = Module(new PrismEngine(trace = true))
  val bank = Module(new PrismMetaBank)
  engine.io.event <> io.event
  io.complete := engine.io.complete
  io.candidate <> engine.io.candidate
  engine.io.accepted <> io.accepted
  engine.io.metadata <> bank.io.command
  engine.io.metadataResult <> bank.io.result
  engine.io.metadataIdle := !bank.io.busy
  engine.io.markovWays := 8.U
  bank.io.markovWays := 8.U
  engine.io.patWays := 0.U
  bank.io.patWays := 0.U
  engine.io.epoch := 0.U
  engine.io.permissionEpoch := 0.U
  engine.io.clearFilterThrough.valid := false.B
  engine.io.clearFilterThrough.bits := 0.U
  bank.io.normalRead.valid := false.B
  bank.io.normalRead.bits := 0.U.asTypeOf(bank.io.normalRead.bits)
  bank.io.normalWrite.valid := false.B
  bank.io.normalWrite.bits := 0.U.asTypeOf(bank.io.normalWrite.bits)
  bank.io.normalWriteData := 0.U.asTypeOf(bank.io.normalWriteData)
  bank.io.clear.valid := false.B
  bank.io.clear.bits := 0.U.asTypeOf(bank.io.clear.bits)
  io.initialized := engine.io.initialized && bank.io.initialized
  io.reads := bank.io.metadataRead
  io.writes := bank.io.metadataWrite
}

class PrismEngineTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismEngine"

  it should "learn A to D through UAM and predict through real LLC data storage" in {
    simulate(new PrismEngineHarness) { dut =>
      dut.io.event.valid.poke(false.B)
      dut.io.candidate.ready.poke(true.B)
      dut.io.accepted.valid.poke(false.B)
      dut.io.accepted.bits.poke(true.B)
      dut.io.event.bits.pc.poke(0x1000.U)
      dut.io.event.bits.block.poke(4.U)
      dut.io.event.bits.hit.poke(false.B)
      dut.io.event.bits.useful.poke(false.B)
      dut.io.event.bits.eviction.poke(false.B)
      dut.io.event.bits.sequence.poke(1.U)
      dut.clock.step(16400)
      dut.io.initialized.expect(true.B)
      var sequence = 0
      var physicalReads = 0
      var physicalWrites = 0
      def event(block: Int, reject: Boolean = false, eviction: Boolean = false): Seq[BigInt] = {
        sequence += 1
        dut.io.event.bits.block.poke(block.U)
        dut.io.event.bits.sequence.poke(sequence.U)
        dut.io.event.bits.eviction.poke(eviction.B)
        dut.io.event.valid.poke(true.B)
        dut.io.event.ready.expect(true.B)
        dut.clock.step()
        dut.io.event.valid.poke(false.B)
        val candidates = collection.mutable.ArrayBuffer.empty[BigInt]
        var waited = 0
        while (!dut.io.complete.valid.peek().litToBoolean && waited < 300) {
          if (dut.io.candidate.valid.peek().litToBoolean) {
            candidates += dut.io.candidate.bits.block.peek().litValue
            dut.io.candidate.bits.pat.expect(false.B)
            dut.io.candidate.bits.sequence.expect(sequence.U)
          }
          dut.io.accepted.valid.poke(dut.io.accepted.ready.peek().litToBoolean.B)
          dut.io.accepted.bits.poke((!reject).B)
          if (dut.io.reads.peek().litToBoolean) physicalReads += 1
          if (dut.io.writes.peek().litToBoolean) physicalWrites += 1
          dut.clock.step()
          waited += 1
        }
        assert(waited < 300, s"event $sequence failed to retire")
        dut.io.complete.bits.sequence.expect(sequence.U)
        val expected = if (reject || eviction) 0 else candidates.size
        dut.io.complete.bits.markovAccepted.expect(expected.U)
        dut.io.accepted.valid.poke(false.B)
        dut.clock.step()
        candidates.toSeq
      }
      assert(event(4).isEmpty)
      assert(event(8).isEmpty)
      assert(event(12).isEmpty)
      assert(event(16).isEmpty)
      assert(event(4) == Seq(BigInt(16)))
      assert(physicalReads > 0 && physicalWrites > 0)
      assert(event(4).isEmpty)
      event(20)
      assert(event(4, eviction = true).isEmpty)
      assert(event(4, reject = true) == Seq(BigInt(16)))
    }
  }
}
