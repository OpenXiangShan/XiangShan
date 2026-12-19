package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.coupledL2.L2Param
import xscache.openLLC._
import xscache.prism._

class PrismSustainedPortTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case PrismDiagnosticKey => Some(PrismDiagnostic())
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 64, banks = 4, fullAddressBits = 48,
      clientCaches = Seq(L2Param(sets = 64, ways = 4)), enablePerf = false,
      elaboratedTopDown = false, prism = Some(PrismParams(moduleTestGeometry = true)))
  }

  behavior of "PRISM data-port reservation in the real Slice"

  it should "complete metadata and data reads under a sustained offered stream of self hits" in {
    simulate(new PrismPortPressureHarness) { dut =>
      dut.io.metadata.valid.poke(false.B)
      dut.io.metadataResult.ready.poke(true.B)
      dut.io.partition.valid.poke(false.B)
      dut.io.partitionResult.ready.poke(true.B)
      dut.io.cpuRequest.valid.poke(false.B)
      dut.io.cpuData.valid.poke(false.B)
      dut.io.memoryResponse.valid.poke(false.B)
      dut.io.memoryReadData.valid.poke(false.B)
      dut.io.memoryData.ready.poke(true.B)
      dut.clock.step(70)
      dut.io.initialized.expect(true.B)

      def until(condition: => Boolean, stage: String): Unit = {
        var cycles = 0
        while (!condition && cycles < 1000) { dut.clock.step(); cycles += 1 }
        assert(condition, s"$stage did not complete")
      }
      def metadata(update: Boolean, token: Int): Unit = {
        dut.io.metadata.bits.getElements.foreach {
          case value: Bool => value.poke(false.B)
          case value: UInt => value.poke(0.U)
        }
        dut.io.metadata.bits.key.poke(4.U)
        dut.io.metadata.bits.target.poke(0x123456.U)
        dut.io.metadata.bits.update.poke(update.B)
        dut.io.metadata.bits.insertRrpv.poke(2.U)
        dut.io.metadata.bits.token.poke(token.U)
      }
      metadata(update = true, token = 300)
      dut.io.metadata.valid.poke(true.B)
      until(dut.io.metadata.ready.peek().litToBoolean, "metadata initialization request")
      dut.clock.step()
      dut.io.metadata.valid.poke(false.B)
      until(dut.io.metadataResult.valid.peek().litToBoolean, "metadata initialization result")
      dut.io.metadataResult.bits.accepted.expect(true.B)
      dut.clock.step()

      val lines = 48
      def address(index: Int): BigInt = BigInt(0x80000000L) + index * 256
      for (index <- 0 until lines) {
        // A real RN allocation precedes each dirty eviction into the self directory.
        dut.io.cpuRequest.bits.address.poke(address(index).U)
        dut.io.cpuRequest.bits.id.poke(index.U)
        dut.io.cpuRequest.bits.writeback.poke(false.B)
        dut.io.cpuRequest.valid.poke(true.B)
        until(dut.io.cpuRequest.ready.peek().litToBoolean, s"client allocation $index")
        dut.clock.step()
        dut.io.cpuRequest.valid.poke(false.B)
        until(dut.io.memoryRequest.valid.peek().litToBoolean, s"memory request $index")
        val memoryId = dut.io.memoryRequest.bits.id.peek().litValue
        dut.clock.step()
        for (beat <- 0 until 2) {
          dut.io.memoryReadData.bits.id.poke(memoryId.U)
          dut.io.memoryReadData.bits.beat.poke((beat * 2).U)
          dut.io.memoryReadData.bits.data.poke((1000 + beat).U)
          dut.io.memoryReadData.valid.poke(true.B)
          until(dut.io.memoryReadData.ready.peek().litToBoolean, s"memory beat $index/$beat")
          dut.clock.step()
        }
        dut.io.memoryReadData.valid.poke(false.B)
        until(dut.io.cpuReadData.valid.peek().litToBoolean &&
          dut.io.cpuReadData.bits.beat.peek().litValue == 2, s"allocation response $index")
        dut.clock.step(8)
        dut.io.cpuRequest.bits.writeback.poke(true.B)
        dut.io.cpuRequest.valid.poke(true.B)
        until(dut.io.cpuRequest.ready.peek().litToBoolean, s"dirty eviction $index")
        dut.clock.step()
        dut.io.cpuRequest.valid.poke(false.B)
        until(dut.io.cpuResponse.valid.peek().litToBoolean, s"writeback DBID $index")
        val dbid = dut.io.cpuResponse.bits.dbid.peek().litValue
        dut.clock.step()
        for (beat <- 0 until 2) {
          dut.io.cpuData.bits.dbid.poke(dbid.U)
          dut.io.cpuData.bits.beat.poke((beat * 2).U)
          dut.io.cpuData.bits.data.poke((index * 2 + beat + 100).U)
          dut.io.cpuData.valid.poke(true.B)
          until(dut.io.cpuData.ready.peek().litToBoolean, s"writeback data $index/$beat")
          dut.clock.step()
        }
        dut.io.cpuData.valid.poke(false.B)
        dut.clock.step(16)
      }

      metadata(update = false, token = 301)
      var request = 0
      var sentMetadata = false
      var receivedMetadata = false
      var ordinaryReads = 0
      var reservations = 0
      var waitCycles = 0
      var longestWait = 0
      var streak = 0
      var longestStreak = 0
      val beats = collection.mutable.Set.empty[Int]
      val portTimeline = collection.mutable.ArrayBuffer.empty[String]
      var cycle = 0
      while ((request < lines || beats.size < lines * 2 || !receivedMetadata) && cycle < 2000) {
        dut.io.cpuRequest.valid.poke((request < lines).B)
        dut.io.cpuRequest.bits.address.poke(address(request).U)
        dut.io.cpuRequest.bits.id.poke(request.U)
        dut.io.cpuRequest.bits.writeback.poke(false.B)
        dut.io.metadata.valid.poke((!sentMetadata).B)
        if (request < lines && dut.io.cpuRequest.ready.peek().litToBoolean) request += 1
        if (!sentMetadata && dut.io.metadata.ready.peek().litToBoolean) sentMetadata = true
        if (dut.observe.read.peek().litToBoolean) {
          ordinaryReads += 1
          streak += 1
          longestStreak = longestStreak.max(streak)
        } else streak = 0
        if (dut.observe.waiting.peek().litToBoolean) {
          if (dut.observe.granted.peek().litToBoolean) {
            longestWait = longestWait.max(waitCycles)
            waitCycles = 0
          } else waitCycles += 1
        } else waitCycles = 0
        if (dut.observe.reserve.peek().litToBoolean) reservations += 1
        if (cycle < 64) {
          portTimeline += s"cycle=$cycle read=${dut.observe.read.peek().litValue} " +
            s"waiting=${dut.observe.waiting.peek().litValue} grant=${dut.observe.granted.peek().litValue} " +
            s"reserve=${dut.observe.reserve.peek().litValue} ready=${dut.io.cpuRequest.ready.peek().litValue}"
        }
        if (dut.io.metadataResult.valid.peek().litToBoolean) {
          assert(!receivedMetadata, "metadata returned more than once")
          dut.io.metadataResult.bits.token.expect(301.U)
          dut.io.metadataResult.bits.hit.expect(true.B)
          dut.io.metadataResult.bits.target.expect(0x123456.U)
          receivedMetadata = true
        }
        if (dut.io.cpuReadData.valid.peek().litToBoolean) {
          val value = dut.io.cpuReadData.bits.data.peek().litValue.toInt - 100
          assert(value >= 0 && value < lines * 2 && !beats(value), s"invalid or repeated data beat $value")
          assert(value % 2 * 2 == dut.io.cpuReadData.bits.beat.peek().litValue)
          beats += value
        }
        dut.io.memoryRequest.valid.expect(false.B)
        dut.io.memoryData.valid.expect(false.B)
        dut.clock.step()
        cycle += 1
      }
      println(s"PRISM sustained Slice reads=$ordinaryReads beats=${beats.size} " +
        s"reservations=$reservations streak=$longestStreak wait=$longestWait cycles=$cycle")
      println(portTimeline.mkString("\n"))
      assert(request == lines && beats.size == lines * 2 && receivedMetadata)
      assert(ordinaryReads == lines)
      // The production single-port directory creates two idle data-port cycles
      // after each pair of self hits. This case exercises the natural grant path.
      assert(reservations == 0)
      assert(longestStreak == 2 && longestWait == 2,
        s"unexpected directory/data-port schedule streak=$longestStreak wait=$longestWait")
    }
  }
}
