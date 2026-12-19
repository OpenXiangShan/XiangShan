package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import xscache.openLLC.{OpenLLCParam, OpenLLCParamKey, PrismMetaBank}
import xscache.prism._

/** Reuse the complete control oracle while servicing every command in real physical banks. */
class PrismPhysicalControlReplayHarness(image: String, recordCount: Int)
    extends PrismReferenceReplayHarness(image, recordCount) {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8192, banks = 4, fullAddressBits = 48,
      prism = Some(PrismParams()))
  }
  val banks = Seq.fill(4)(Module(new PrismMetaBank))
  val results = Module(new RRArbiter(new PrismMetaResult, 4))
  val initialized = banks.map(_.io.initialized).reduce(_ && _)
  val banksIdle = !banks.map(_.io.busy).reduce(_ || _)
  val clearReady = banks.map(_.io.clear.ready).reduce(_ && _)
  val clearDone = banks.map(_.io.clearDone).reduce(_ && _)
  val idle :: clearNext :: clearSend :: clearWait :: Nil = Enum(4)
  val clearState = RegInit(idle)
  val allocationReady = RegInit(false.B)
  val clearMask = Reg(UInt(16.W))
  val clearSet = RegInit(0.U(13.W))
  val clearWay = RegInit(6.U(4.W))
  val nextAllocation = Wire(new PrismAllocation)
  nextAllocation.markovWays := record(176, 173)
  nextAllocation.patWays := record(178, 177)
  val currentAllocation = Wire(new PrismAllocation)
  currentAllocation.markovWays := markov
  currentAllocation.patWays := pat
  val needsClear = !finished && kind === 0.U &&
    currentAllocation.asUInt =/= nextAllocation.asUInt
  val canAccept = initialized && clearState === idle && (!needsClear || allocationReady)

  engine.io.event.valid := !finished && kind === 0.U && canAccept
  when(engine.io.event.fire) { allocationReady := false.B }
  when(initialized && needsClear && !allocationReady && clearState === idle) {
    assert(!engine.io.busy && banksIdle && !resultValid)
    clearMask := PrismWays.metadata(currentAllocation) ^ PrismWays.metadata(nextAllocation)
    clearSet := 0.U
    clearWay := 6.U
    clearState := clearNext
  }
  def advanceClear(): Unit = {
    when(clearWay === 15.U) {
      clearWay := 6.U
      when(clearSet.andR) {
        clearState := idle
        allocationReady := true.B
      }.otherwise {
        clearSet := clearSet + 1.U
        clearState := clearNext
      }
    }.otherwise {
      clearWay := clearWay + 1.U
      clearState := clearNext
    }
  }
  when(clearState === clearNext) {
    when(clearMask(clearWay)) { clearState := clearSend }.otherwise { advanceClear() }
  }
  when(clearState === clearSend && clearReady) { clearState := clearWait }
  when(clearState === clearWait && clearDone) { advanceClear() }

  for ((bank, index) <- banks.zipWithIndex) {
    bank.io.markovWays := markov
    bank.io.patWays := pat
    bank.io.normalRead.valid := false.B
    bank.io.normalRead.bits := 0.U.asTypeOf(bank.io.normalRead.bits)
    bank.io.normalWrite.valid := false.B
    bank.io.normalWrite.bits := 0.U.asTypeOf(bank.io.normalWrite.bits)
    bank.io.normalWriteData := 0.U.asTypeOf(bank.io.normalWriteData)
    bank.io.command.valid := engine.io.metadata.valid && !finished && kind === 1.U &&
      engine.io.metadata.bits.key(1, 0) === index.U && clearState === idle
    bank.io.command.bits := engine.io.metadata.bits
    results.io.in(index) <> bank.io.result
    bank.io.clear.valid := clearState === clearSend && clearReady
    bank.io.clear.bits.bank := index.U
    bank.io.clear.bits.set := clearSet
    bank.io.clear.bits.way := clearWay
  }
  engine.io.metadata.ready := !finished && kind === 1.U && clearState === idle &&
    VecInit(banks.map(_.io.command.ready))(engine.io.metadata.bits.key(1, 0))
  engine.io.metadataResult <> results.io.out
  engine.io.metadataIdle := banksIdle && !resultValid && !results.io.out.valid && clearState === idle
  when(engine.io.metadataResult.fire) {
    assert(resultValid && engine.io.metadataResult.bits.asUInt === metadataResult.asUInt,
      "physical control response differs after record %d event %d key %d", pointer, sequence,
      engine.io.metadataResult.bits.key)
  }
  when(!initialized || clearState =/= idle || needsClear && !allocationReady) { pendingCycles := 0.U }
  io.done := finished && !engine.io.busy && !resultValid && !feedbackValid && banksIdle &&
    !results.io.out.valid && clearState === idle
}

class PrismPhysicalControlReplayTest extends AnyFlatSpec with ChiselSim {
  behavior of "PRISM physical metadata and control replay"

  it should "match every physical response and all downstream control decisions" in {
    val image = sys.env.getOrElse("PRISM_PHYSICAL_CONTROL_IMAGE",
      cancel("PRISM_PHYSICAL_CONTROL_IMAGE selects the closed-loop oracle"))
    val count = sys.env("PRISM_PHYSICAL_CONTROL_COUNT").toInt
    simulate(new PrismPhysicalControlReplayHarness(image, count)) { dut =>
      while (!dut.io.done.peek().litToBoolean) dut.clock.step(1000000)
      println(s"PRISM physical control replay PASS events=${dut.io.completed.peek().litValue} records=$count")
    }
  }
}
