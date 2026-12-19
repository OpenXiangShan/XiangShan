package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xscache.openLLC.{OpenLLCParam, OpenLLCParamKey, PrismMetaBank}
import xscache.prism._

/** Execute the fixed command stream against four production-sized physical metadata banks. */
class PrismMetadataReplayHarness(image: String, recordCount: Int) extends Module {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8192, banks = 4, fullAddressBits = 48,
      prism = Some(PrismParams()))
  }
  val io = IO(new Bundle {
    val done = Output(Bool())
    val completed = Output(UInt(32.W))
  })
  val records = Module(new PrismReplayROM(image, recordCount, 256))
  val banks = Seq.fill(4)(Module(new PrismMetaBank))
  val pointer = RegInit(0.U(log2Ceil(recordCount + 1).W))
  val finished = pointer === recordCount.U
  records.io.address := Mux(finished, 0.U, pointer)
  val record = records.io.data
  val idle :: execute :: clearNext :: clearSend :: clearWait :: Nil = Enum(5)
  val state = RegInit(idle)
  val markov = RegInit(8.U(4.W))
  val pat = RegInit(0.U(2.W))
  val activeBank = record(1, 0)
  val clearing = Reg(UInt(16.W))
  val clearSet = RegInit(0.U(13.W))
  val clearWay = RegInit(6.U(4.W))
  val completed = RegInit(0.U(32.W))
  val readCount = RegInit(0.U(32.W))
  val writeCount = RegInit(0.U(32.W))
  val initialized = banks.map(_.io.initialized).reduce(_ && _)
  val clearReady = banks.map(_.io.clear.ready).reduce(_ && _)
  val clearDone = banks.map(_.io.clearDone).reduce(_ && _)
  val pendingCycles = RegInit(0.U(12.W))
  val commandFired = Wire(Vec(4, Bool()))
  val resultFired = Wire(Vec(4, Bool()))
  for ((bank, index) <- banks.zipWithIndex) {
    bank.io.markovWays := markov
    bank.io.patWays := pat
    bank.io.normalRead.valid := false.B
    bank.io.normalRead.bits := 0.U.asTypeOf(bank.io.normalRead.bits)
    bank.io.normalWrite.valid := false.B
    bank.io.normalWrite.bits := 0.U.asTypeOf(bank.io.normalWrite.bits)
    bank.io.normalWriteData := 0.U.asTypeOf(bank.io.normalWriteData)
    bank.io.command.valid := initialized && !finished && state === idle && !record(254) &&
      activeBank === index.U
    bank.io.command.bits.key := record(63, 0)
    bank.io.command.bits.target := record(105, 64)
    bank.io.command.bits.pat := record(106)
    bank.io.command.bits.update := record(107)
    bank.io.command.bits.skip := record(108)
    bank.io.command.bits.suppress := record(109)
    bank.io.command.bits.insertRrpv := record(111, 110)
    bank.io.command.bits.step := record(114, 112)
    bank.io.command.bits.sequence := record(228, 165)
    bank.io.command.bits.epoch := 0.U
    bank.io.command.bits.token := pointer(15, 0)
    bank.io.result.ready := state === execute && activeBank === index.U
    bank.io.clear.valid := state === clearSend && clearReady
    bank.io.clear.bits.bank := index.U
    bank.io.clear.bits.set := clearSet
    bank.io.clear.bits.way := clearWay
    commandFired(index) := bank.io.command.fire
    resultFired(index) := bank.io.result.fire
    when(bank.io.result.fire) {
      val result = bank.io.result.bits
      assert(result.status === record(118, 115) && result.hit === record(119) &&
        result.target === record(161, 120) && result.changed === record(162) &&
        result.recurrent === record(163) && result.encodeReject === record(164),
        "physical metadata differs at record %d event %d key %d status %d expected %d target %d expected %d",
        pointer, record(228, 165), record(63, 0), result.status, record(118, 115), result.target, record(161, 120))
      assert(result.accepted === !record(164) && !result.corrected && !result.corrupt)
      assert(result.sequence === record(228, 165) && result.key === record(63, 0) &&
        result.step === record(114, 112) && result.pat === record(106) && result.update === record(107) &&
        result.token === pointer(15, 0) && result.epoch === 0.U)
    }
  }
  when(commandFired.asUInt.orR) { state := execute }
  when(resultFired.asUInt.orR) {
    completed := completed + 1.U
    pointer := pointer + 1.U
    state := idle
    when(completed(15, 0).andR) { printf(p"PRISM physical metadata completed=${completed + 1.U}\n") }
  }
  val current = Wire(new PrismAllocation)
  current.markovWays := markov
  current.patWays := pat
  val next = Wire(new PrismAllocation)
  next.markovWays := record(3, 0)
  next.patWays := record(5, 4)
  when(initialized && !finished && state === idle && record(254)) {
    clearing := PrismWays.metadata(current) ^ PrismWays.metadata(next)
    markov := next.markovWays
    pat := next.patWays
    clearSet := 0.U
    clearWay := 6.U
    state := clearNext
  }
  def advanceClear(): Unit = {
    when(clearWay === 15.U) {
      clearWay := 6.U
      when(clearSet.andR) {
        pointer := pointer + 1.U
        state := idle
      }.otherwise {
        clearSet := clearSet + 1.U
        state := clearNext
      }
    }.otherwise {
      clearWay := clearWay + 1.U
      state := clearNext
    }
  }
  when(state === clearNext) {
    when(clearing(clearWay)) { state := clearSend }.otherwise { advanceClear() }
  }
  when(state === clearSend && clearReady) { state := clearWait }
  when(state === clearWait && clearDone) { advanceClear() }
  readCount := readCount + PopCount(banks.map(_.io.metadataRead))
  writeCount := writeCount + PopCount(banks.map(_.io.metadataWrite))
  val progress = commandFired.asUInt.orR || resultFired.asUInt.orR || state =/= execute
  when(progress || !initialized) { pendingCycles := 0.U }
    .otherwise { pendingCycles := pendingCycles + 1.U }
  assert(pendingCycles < 2048.U, "physical metadata stalled at record %d", pointer)
  val done = finished && state === idle
  when(done && !RegNext(done, false.B)) {
    printf(p"PRISM physical metadata PASS commands=$completed reads=$readCount writes=$writeCount\n")
  }
  io.done := done
  io.completed := completed
}

class PrismMetadataReplayTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM production physical metadata replay"

  it should "match every physical table result, encoding rejection and released-line invalidation" in {
    val image = sys.env.getOrElse("PRISM_METADATA_IMAGE", cancel("PRISM_METADATA_IMAGE selects the physical oracle"))
    val count = sys.env("PRISM_METADATA_COUNT").toInt
    simulate(new PrismMetadataReplayHarness(image, count)) { dut =>
      while (!dut.io.done.peek().litToBoolean) dut.clock.step(1000000)
      println(s"PRISM production metadata replay PASS commands=${dut.io.completed.peek().litValue} records=$count")
    }
  }
}
