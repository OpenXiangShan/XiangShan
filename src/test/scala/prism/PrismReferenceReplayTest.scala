package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xscache.prism._

/** Explicit initialization prevents simulator-wide SRAM randomization from overwriting the oracle. */
class PrismReplayROM(image: String, depth: Int, width: Int = 224) extends BlackBox with HasBlackBoxInline {
  val io = IO(new Bundle {
    val address = Input(UInt(log2Ceil(depth + 1).W))
    val data = Output(UInt(width.W))
  })
  private val quotedImage = image.replace("\\", "\\\\").replace("\"", "\\\"")
  setInline("PrismReplayROM.sv", s"""
    |module PrismReplayROM(input [${log2Ceil(depth + 1) - 1}:0] address, output [${width - 1}:0] data);
    |  reg [${width - 1}:0] records [0:${depth - 1}];
    |  initial $$readmemh("$quotedImage", records);
    |  assign data = records[address];
    |endmodule
    |""".stripMargin)
}

/** The frozen software supplies full-field table results, while RTL executes every control step. */
class PrismReferenceReplayHarness(image: String, recordCount: Int) extends Module {
  val io = IO(new Bundle {
    val done = Output(Bool())
    val completed = Output(UInt(32.W))
  })
  val records = Module(new PrismReplayROM(image, recordCount))
  val pointer = RegInit(0.U(log2Ceil(recordCount + 1).W))
  val finished = pointer === recordCount.U
  records.io.address := Mux(finished, 0.U, pointer)
  val record = records.io.data
  val kind = record(223, 222)
  val engine = Module(new PrismEngine)
  val sequence = Reg(UInt(64.W))
  val eviction = Reg(Bool())
  val markov = RegInit(8.U(4.W))
  val pat = RegInit(0.U(2.W))
  val metadataResult = Reg(new PrismMetaResult)
  val resultValid = RegInit(false.B)
  val feedback = Reg(Bool())
  val feedbackValid = RegInit(false.B)
  val completed = RegInit(0.U(32.W))
  val pendingCycles = RegInit(0.U(12.W))

  io.done := finished && !engine.io.busy && !resultValid && !feedbackValid
  io.completed := completed
  engine.io.event.valid := !finished && kind === 0.U
  engine.io.event.bits.sequence := record(63, 0)
  engine.io.event.bits.pc := record(127, 64)
  engine.io.event.bits.block := record(169, 128)
  engine.io.event.bits.hit := record(170)
  engine.io.event.bits.useful := record(171)
  engine.io.event.bits.eviction := record(172)
  engine.io.markovWays := markov
  engine.io.patWays := pat
  engine.io.epoch := 0.U
  engine.io.permissionEpoch := 0.U
  engine.io.clearFilterThrough.valid := false.B
  engine.io.clearFilterThrough.bits := 0.U
  engine.io.metadataIdle := !resultValid
  engine.io.metadata.ready := !finished && kind === 1.U && !resultValid
  engine.io.metadataResult.valid := resultValid
  engine.io.metadataResult.bits := metadataResult
  engine.io.candidate.ready := !finished && kind === 2.U && !feedbackValid
  engine.io.accepted.valid := feedbackValid
  engine.io.accepted.bits := feedback
  when(engine.io.metadataResult.fire) { resultValid := false.B }
  when(engine.io.accepted.fire) { feedbackValid := false.B }

  when(engine.io.event.fire) {
    sequence := record(63, 0)
    eviction := record(172)
    markov := record(176, 173)
    pat := record(178, 177)
    pointer := pointer + 1.U
  }
  when(engine.io.metadata.valid) {
    assert(!finished && kind === 1.U,
      "unexpected metadata operation at record %d event %d", pointer, sequence)
  }
  when(engine.io.metadata.fire) {
    val command = engine.io.metadata.bits
    assert(command.sequence === sequence && command.key === record(63, 0) &&
      command.pat === record(148) && command.update === record(149) && command.step === record(164, 162),
      "metadata command identity differs at record %d event %d key %d expected %d", pointer, sequence,
      command.key, record(63, 0))
    when(command.update) {
      assert(command.target === record(105, 64))
      when(!command.pat) {
        assert(command.skip === record(150) && command.suppress === record(151))
        when(record(161)) {
          assert(command.insertRrpv === record(160, 159),
            "SHiP insertion RRPV differs at record %d event %d", pointer, sequence)
        }
      }
    }
    metadataResult := 0.U.asTypeOf(metadataResult)
    metadataResult.identify(command)
    metadataResult.target := record(147, 106)
    metadataResult.status := record(155, 152)
    metadataResult.hit := record(156)
    metadataResult.changed := record(157)
    metadataResult.recurrent := record(158)
    metadataResult.accepted := true.B
    resultValid := true.B
    pointer := pointer + 1.U
  }
  when(engine.io.candidate.valid) {
    assert(!finished && kind === 2.U,
      "unexpected candidate at record %d event %d", pointer, sequence)
  }
  when(engine.io.candidate.fire) {
    val candidate = engine.io.candidate.bits
    assert(candidate.sequence === sequence && candidate.block === record(41, 0) &&
      Mux(candidate.pat, 2.U, 1.U) === record(43, 42) && candidate.step === record(47, 45),
      "candidate differs at record %d event %d", pointer, sequence)
    feedback := record(44)
    feedbackValid := true.B
    pointer := pointer + 1.U
  }
  when(engine.io.complete.valid) {
    assert(!finished && kind === 3.U && engine.io.complete.bits.sequence === sequence &&
      engine.io.complete.bits.failed === record(0) &&
      engine.io.complete.bits.markovAccepted === record(3, 1) &&
      engine.io.complete.bits.eviction === eviction && !engine.io.complete.bits.aborted,
      "completion differs at record %d event %d", pointer, sequence)
    completed := completed + 1.U
    pointer := pointer + 1.U
    when(completed(15, 0).andR) { printf(p"PRISM replay completed=${completed + 1.U} record=$pointer\n") }
  }
  val progress = engine.io.event.fire || engine.io.metadata.fire || engine.io.candidate.fire || engine.io.complete.valid
  when(progress || !engine.io.initialized || finished) {
    pendingCycles := 0.U
  }.otherwise { pendingCycles := pendingCycles + 1.U }
  assert(pendingCycles < 2048.U,
    "reference replay stopped making progress at record %d event %d kind %d", pointer, sequence, kind)
  assert(!engine.io.fault && engine.io.unmatchedResults === 0.U)
}

class PrismReferenceReplayTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM frozen-source control replay"

  it should "match every command, SHiP insertion, candidate, feedback and completion" in {
    val image = sys.env.getOrElse("PRISM_REPLAY_IMAGE", cancel("PRISM_REPLAY_IMAGE selects the generated oracle"))
    val count = sys.env("PRISM_REPLAY_COUNT").toInt
    simulate(new PrismReferenceReplayHarness(image, count)) { dut =>
      while (!dut.io.done.peek().litToBoolean) dut.clock.step(1000000)
      println(s"PRISM full-field replay PASS events=${dut.io.completed.peek().litValue} records=$count")
    }
  }
}
