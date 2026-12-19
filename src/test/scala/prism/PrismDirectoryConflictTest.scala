package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util.experimental.BoringUtils
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.coupledL2.L2Param
import xscache.openLLC._
import xscache.prism._

class PrismDirectoryConflictHarness(implicit p: Parameters) extends PrismSliceHarness {
  val observe = IO(new Bundle {
    val clearing = Output(Bool())
    val clearSet = Output(UInt(3.W))
    val normalWrite = Output(Bool())
    val normalSet = Output(UInt(3.W))
    val preserved = Output(Bool())
  })
  observe.clearing := BoringUtils.bore(slice.prismPartition.get.io.clearSelf.valid)
  observe.clearSet := BoringUtils.bore(slice.prismPartition.get.io.clearSelf.bits.set)
  observe.normalWrite := BoringUtils.bore(slice.mainPipe.io.dirWReq_s3.selfMetaWReq.valid)
  observe.normalSet := BoringUtils.bore(slice.mainPipe.io.dirWReq_s3.selfMetaWReq.bits.set)
  val actual = BoringUtils.bore(slice.directory.io.write)
  val ordinary = BoringUtils.bore(slice.mainPipe.io.dirWReq_s3)
  observe.preserved := actual.asUInt === ordinary.asUInt
}

class PrismDirectoryConflictTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48,
      clientCaches = Seq(L2Param(sets = 4, ways = 4)), enablePerf = false,
      elaboratedTopDown = false, prism = Some(PrismParams(moduleTestGeometry = true)))
  }
  behavior of "PRISM directory maintenance arbitration"

  it should "preserve dirty refills and self-to-client writes while clearing a different set" in {
    simulate(new PrismDirectoryConflictHarness) { dut =>
      dut.io.metadata.valid.poke(false.B)
      dut.io.metadataResult.ready.poke(true.B)
      dut.io.partition.valid.poke(false.B)
      dut.io.partitionResult.ready.poke(false.B)
      dut.io.cpuRequest.valid.poke(false.B)
      dut.io.cpuData.valid.poke(false.B)
      dut.io.memoryResponse.valid.poke(false.B)
      dut.io.memoryReadData.valid.poke(false.B)
      dut.io.memoryData.ready.poke(true.B)
      var conflicts = 0
      var label = "reset"
      def step(cycles: Int = 1): Unit = {
        for (_ <- 0 until cycles) {
          if (dut.observe.clearing.peek().litToBoolean && dut.observe.normalWrite.peek().litToBoolean) {
            assert(dut.observe.clearSet.peek().litValue != dut.observe.normalSet.peek().litValue)
            dut.observe.preserved.expect(true.B)
            conflicts += 1
          }
          dut.clock.step()
        }
      }
      def until(condition: => Boolean): Unit = {
        var cycles = 0
        while (!condition && cycles < 4000) { step(); cycles += 1 }
        assert(condition, s"$label did not complete after $cycles cycles")
      }
      step(14)
      dut.io.initialized.expect(true.B)
      val address = (BigInt(0x20) << 11) | (BigInt(7) << 8)
      var id = 0
      def request(writeback: Boolean): Unit = {
        id += 1
        dut.io.cpuRequest.valid.poke(true.B)
        dut.io.cpuRequest.bits.address.poke(address.U)
        dut.io.cpuRequest.bits.id.poke(id.U)
        dut.io.cpuRequest.bits.writeback.poke(writeback.B)
        until(dut.io.cpuRequest.ready.peek().litToBoolean)
        step()
        dut.io.cpuRequest.valid.poke(false.B)
      }
      def read(value: Int, memory: Boolean = false): Unit = {
        label = s"read value=$value"
        request(writeback = false)
        if (memory) {
          until(dut.io.memoryRequest.valid.peek().litToBoolean)
          dut.io.memoryRequest.bits.address.expect(address.U)
          val txn = dut.io.memoryRequest.bits.id.peek().litValue
          step()
          for (beat <- 0 until 2) {
            dut.io.memoryReadData.valid.poke(true.B)
            dut.io.memoryReadData.bits.id.poke(txn.U)
            dut.io.memoryReadData.bits.beat.poke((beat * 2).U)
            dut.io.memoryReadData.bits.data.poke((value + beat).U)
            until(dut.io.memoryReadData.ready.peek().litToBoolean)
            step()
          }
          dut.io.memoryReadData.valid.poke(false.B)
        }
        until(dut.io.cpuReadData.valid.peek().litToBoolean && dut.io.cpuReadData.bits.beat.peek().litValue == 2)
        dut.io.cpuReadData.bits.data.expect((value + 1).U)
        step(8)
      }
      def startWriteback(): BigInt = {
        request(writeback = true)
        until(dut.io.cpuResponse.valid.peek().litToBoolean)
        dut.io.cpuResponse.bits.id.expect(id.U)
        val dbid = dut.io.cpuResponse.bits.dbid.peek().litValue
        step()
        dbid
      }
      def writeData(dbid: BigInt, value: Int): Unit = {
        for (beat <- 0 until 2) {
          dut.io.cpuData.valid.poke(true.B)
          dut.io.cpuData.bits.dbid.poke(dbid.U)
          dut.io.cpuData.bits.beat.poke((beat * 2).U)
          dut.io.cpuData.bits.data.poke((value + beat).U)
          until(dut.io.cpuData.ready.peek().litToBoolean)
          step()
        }
        dut.io.cpuData.valid.poke(false.B)
      }
      var epoch = 0
      def command(phase: Int, ways: Int): Unit = {
        dut.io.partition.bits.sequence.poke((epoch + 1).U)
        label = s"partition phase=$phase epoch=$epoch ways=$ways"
        dut.io.partition.bits.phase.poke(phase.U)
        dut.io.partition.bits.oldEpoch.poke(epoch.U)
        dut.io.partition.bits.epoch.poke((epoch + 1).U)
        dut.io.partition.bits.allocation.markovWays.poke(ways.U)
        dut.io.partition.bits.allocation.patWays.poke(0.U)
        dut.io.partition.bits.enable.poke(true.B)
        dut.io.partition.valid.poke(true.B)
        until(dut.io.partition.ready.peek().litToBoolean)
        step()
        dut.io.partition.valid.poke(false.B)
      }
      def acknowledge(): Unit = {
        until(dut.io.partitionResult.valid.peek().litToBoolean)
        dut.io.partitionResult.bits.error.expect(false.B)
        dut.io.partitionResult.ready.poke(true.B)
        step()
        dut.io.partitionResult.ready.poke(false.B)
      }
      read(1000, memory = true)
      var value = 1000
      for (delay <- 0 until 24) {
        val dbid = startWriteback()
        command(0, 1)
        acknowledge()
        command(1, 1)
        step(delay)
        value += 2
        writeData(dbid, value)
        acknowledge()
        command(2, 1)
        acknowledge()
        epoch += 1
        // Reading the dirty line moves it from the self directory to the client directory.
        // Starting this read with the inverse transition exercises the other self write.
        command(0, 8)
        acknowledge()
        command(1, 8)
        step(delay)
        read(value)
        acknowledge()
        command(2, 8)
        acknowledge()
        epoch += 1
      }
      assert(conflicts > 0, "the real Slice never exercised the directory write conflict")
      println(s"directory write conflicts checked=$conflicts")
    }
  }
}
