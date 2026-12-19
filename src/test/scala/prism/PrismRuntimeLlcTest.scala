package prism

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.coupledL2.L2Param
import xscache.openLLC._
import xscache.prism._

class PrismRuntimeLlcHarness(implicit p: Parameters) extends PrismRouteHarness {
  val control = IO(new Bundle {
    val master = Flipped(Valid(Bool()))
    val retired = Input(UInt(64.W))
    val holdLast = Input(Bool())
    val lastWaiting = Output(Bool())
    val metadata = Flipped(Decoupled(new PrismMetaCommand))
    val metadataResult = Decoupled(new PrismMetaResult)
    val resize = Flipped(Decoupled(new PrismAllocation))
    val resized = Valid(Bool())
    val enabled = Output(Bool())
    val released = Output(Bool())
    val observe = Output(Bool())
    val startSampling = Output(Bool())
    val epoch = Output(UInt(8.W))
    val bankEpoch = Output(Vec(4, UInt(8.W)))
    val readMask = Output(Vec(4, UInt(16.W)))
  })
  val runtime = Module(new PrismRuntime(PrismParams()))
  val partition = Module(new PrismPartition)
  runtime.io.control := control.master
  runtime.io.retired := control.retired
  runtime.io.debtFree := true.B
  runtime.io.observationsEmpty := true.B
  runtime.io.controllerBusy := false.B
  runtime.io.metadataIdle := prism.metadataIdle
  runtime.io.inputFault := false.B
  runtime.io.resize <> control.resize
  control.resized := runtime.io.resized
  partition.io.request <> runtime.io.request
  runtime.io.complete <> partition.io.complete
  runtime.io.allocation := partition.io.allocation
  runtime.io.enabled := partition.io.enabled
  runtime.io.partitionBusy := partition.io.busy
  partition.io.metadataIdle := prism.metadataIdle
  prism.metadata <> control.metadata
  control.metadataResult <> prism.metadataResult
  prism.commit := partition.io.commit
  for (bank <- 0 until 4) {
    prism.partition(bank) <> partition.io.command(bank)
    val held = (bank == 3).B && control.holdLast &&
      prism.partitionResult(bank).bits.phase === PrismPartitionPhase.publish
    partition.io.response(bank).valid := prism.partitionResult(bank).valid && !held
    partition.io.response(bank).bits := prism.partitionResult(bank).bits
    prism.partitionResult(bank).ready := partition.io.response(bank).ready && !held
    control.bankEpoch(bank) := BoringUtils.bore(llc.slices(bank).prismPartition.get.io.epoch)
    control.readMask(bank) := BoringUtils.bore(llc.slices(bank).prismPartition.get.io.readMask)
  }
  control.lastWaiting := prism.partitionResult(3).valid &&
    prism.partitionResult(3).bits.phase === PrismPartitionPhase.publish
  control.epoch := partition.io.epoch
  control.enabled := partition.io.enabled
  control.released := runtime.io.released
  control.observe := runtime.io.observe
  control.startSampling := runtime.io.startSampling
}

class PrismRuntimeLlcTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48,
      clientCaches = Seq(L2Param(sets = 4, ways = 4)), hartIds = Seq(0), enablePerf = false,
      enableCHILog = false, elaboratedTopDown = false, prism = Some(PrismParams(moduleTestGeometry = true)))
  }
  behavior of "PRISM runtime with the real four-bank OpenLLC"

  it should "drain held metadata, close, reborrow, and close again after a pending resize" in {
    simulate(new PrismRuntimeLlcHarness) { dut =>
      def zero(data: Data): Unit = data match {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
        case value: Aggregate => value.getElements.foreach(zero)
      }
      zero(dut.io.request.bits)
      zero(dut.io.origin)
      zero(dut.control.metadata.bits)
      dut.io.request.valid.poke(false.B)
      dut.io.mmioReady.poke(true.B)
      dut.io.memoryReady.poke(true.B)
      dut.control.master.valid.poke(true.B)
      dut.control.master.bits.poke(true.B)
      dut.control.retired.poke(0.U)
      dut.control.holdLast.poke(false.B)
      dut.control.metadata.valid.poke(false.B)
      dut.control.metadataResult.ready.poke(false.B)
      dut.control.resize.valid.poke(false.B)
      var starts = 0
      var resizes = 0
      var stage = "initialize"
      def step(cycles: Int = 1): Unit = {
        for (_ <- 0 until cycles) {
          if (dut.control.startSampling.peek().litToBoolean) starts += 1
          if (dut.control.resized.valid.peek().litToBoolean) {
            dut.control.resized.bits.expect(true.B)
            resizes += 1
          }
          dut.clock.step()
        }
      }
      def until(condition: => Boolean): Unit = {
        var waited = 0
        while (!condition && waited < 12000) { step(); waited += 1 }
        assert(condition, s"$stage stopped making protocol progress after $waited cycles")
      }
      def masks(epoch: Int, mask: Int): Unit = {
        dut.control.epoch.expect(epoch.U)
        dut.control.bankEpoch.foreach(_.expect(epoch.U))
        dut.control.readMask.foreach(_.expect(mask.U))
      }
      var token = 0
      def metadata(update: Boolean, epoch: Int, hit: Boolean): Unit = {
        stage = s"metadata epoch=$epoch update=$update"
        token += 1
        dut.control.metadata.bits.key.poke(8.U)
        dut.control.metadata.bits.target.poke(123.U)
        dut.control.metadata.bits.update.poke(update.B)
        dut.control.metadata.bits.insertRrpv.poke(2.U)
        dut.control.metadata.bits.sequence.poke(token.U)
        dut.control.metadata.bits.token.poke(token.U)
        dut.control.metadata.bits.epoch.poke(epoch.U)
        dut.control.metadata.valid.poke(true.B)
        until(dut.control.metadata.ready.peek().litToBoolean)
        step()
        dut.control.metadata.valid.poke(false.B)
        until(dut.control.metadataResult.valid.peek().litToBoolean)
        dut.control.metadataResult.bits.hit.expect(hit.B)
        dut.control.metadataResult.bits.sequence.expect(token.U)
        dut.control.metadataResult.bits.token.expect(token.U)
      }
      def consumeResult(): Unit = {
        dut.control.metadataResult.ready.poke(true.B)
        step()
        dut.control.metadataResult.ready.poke(false.B)
      }
      until(dut.io.initialized.peek().litToBoolean)
      dut.control.retired.poke(1000000.U)
      step()
      dut.control.retired.poke(0.U)
      assert(starts == 1)
      metadata(update = true, epoch = 0, hit = false)
      dut.control.master.bits.poke(false.B)
      dut.control.observe.expect(false.B)
      for (_ <- 0 until 24) {
        dut.control.released.expect(false.B)
        masks(0, 0x00ff)
        step()
      }
      consumeResult()
      stage = "first closure"
      until(dut.control.released.peek().litToBoolean)
      masks(1, 0xffff)
      dut.control.enabled.expect(false.B)

      dut.control.master.bits.poke(true.B)
      stage = "first reborrow"
      until(dut.control.observe.peek().litToBoolean)
      masks(2, 0x00ff)
      assert(starts == 2)
      metadata(update = false, epoch = 2, hit = false)
      consumeResult()

      dut.control.holdLast.poke(true.B)
      dut.control.resize.bits.markovWays.poke(1.U)
      dut.control.resize.bits.patWays.poke(1.U)
      dut.control.resize.valid.poke(true.B)
      stage = "sampling resize admission"
      until(dut.control.resize.ready.peek().litToBoolean)
      step()
      dut.control.resize.valid.poke(false.B)
      stage = "last publish acknowledgement"
      until(dut.control.lastWaiting.peek().litToBoolean)
      dut.control.master.bits.poke(false.B)
      step(12)
      masks(2, 0x00ff)
      dut.control.released.expect(false.B)
      dut.control.holdLast.poke(false.B)
      stage = "closure after pending sampling resize"
      until(dut.control.released.peek().litToBoolean)
      masks(4, 0xffff)
      assert(resizes == 1)

      dut.control.master.bits.poke(true.B)
      stage = "second reborrow"
      until(dut.control.observe.peek().litToBoolean)
      masks(5, 0x00ff)
      assert(starts == 3)
      metadata(update = true, epoch = 5, hit = false)
      dut.control.master.bits.poke(false.B)
      step(12)
      dut.control.observe.expect(false.B)
      dut.control.released.expect(false.B)
      masks(5, 0x00ff)
      consumeResult()
      stage = "third CSR closure"
      until(dut.control.released.peek().litToBoolean)
      masks(6, 0xffff)
      step(24)
      dut.control.observe.expect(false.B)
      dut.control.master.bits.poke(true.B)
      stage = "third reborrow"
      until(dut.control.observe.peek().litToBoolean)
      masks(7, 0x00ff)
      metadata(update = false, epoch = 7, hit = false)
      consumeResult()
      assert(starts == 4 && resizes == 1)
      println(s"PRISM real LLC runtime PASS starts=$starts resizes=$resizes epoch=7")

      stage = "common cold reset"
      dut.control.retired.poke(0.U)
      dut.reset.poke(true.B)
      dut.clock.step(12)
      dut.reset.poke(false.B)
      val startsBeforeColdBoot = starts
      until(dut.io.initialized.peek().litToBoolean)
      masks(0, 0x00ff)
      dut.control.enabled.expect(true.B)
      dut.control.observe.expect(true.B)
      dut.control.startSampling.expect(false.B)
      assert(starts == startsBeforeColdBoot)
      dut.control.retired.poke(1000000.U)
      step()
      dut.control.retired.poke(0.U)
      until(dut.control.observe.peek().litToBoolean)
      assert(starts == startsBeforeColdBoot + 1)
      metadata(update = false, epoch = 0, hit = false)
      consumeResult()
      masks(0, 0x00ff)
      println("PRISM common-reset LLC initialization PASS epoch=0 markov=8 pat=0")
    }
  }
}
