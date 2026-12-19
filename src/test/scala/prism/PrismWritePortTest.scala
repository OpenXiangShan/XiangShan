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

class PrismWritePortHarness(implicit p: Parameters) extends PrismPortPressureHarness {
  val phase = IO(new Bundle {
    val bus = Output(Bool())
    val busSet = Output(UInt(13.W))
    val refillSet = Output(UInt(13.W))
    val wantsWrite = Output(Bool())
    val writeGrant = Output(Bool())
  })
  phase.bus := BoringUtils.bore(slice.reqArb.io.busTask_s1.valid) &&
    BoringUtils.bore(slice.reqArb.io.busTask_s1.ready)
  phase.busSet := BoringUtils.bore(slice.reqArb.io.busTask_s1.bits.set)
  phase.refillSet := BoringUtils.bore(slice.reqArb.io.refillTask_s1.bits.set)
  phase.wantsWrite := BoringUtils.bore(slice.prismBank.get.io.wantsWrite)
  phase.writeGrant := BoringUtils.bore(slice.prismBank.get.io.metadataWrite)
}

class PrismWritePortTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case PrismDiagnosticKey => Some(PrismDiagnostic())
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 64, banks = 4, fullAddressBits = 48,
      clientCaches = Seq(L2Param(sets = 64, ways = 4)), enablePerf = false,
      elaboratedTopDown = false, prism = Some(PrismParams(moduleTestGeometry = true)))
  }

  behavior of "PRISM natural metadata write grant in the real Slice"

  it should "grant after two consecutive legal refill writes and preserve every data beat" in {
    simulate(new PrismWritePortHarness) { dut =>
      dut.io.metadata.valid.poke(false.B)
      dut.io.metadataResult.ready.poke(false.B)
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
        while (!condition && cycles < 200) { dut.clock.step(); cycles += 1 }
        assert(condition, s"$stage did not complete")
      }
      def address(index: Int): BigInt = BigInt(0x80000000L) + index * 256
      def data(index: Int, beat: Int): BigInt = (0 until 32).foldLeft(BigInt(0)) { (value, byte) =>
        value | (BigInt((index * 67 + beat * 31 + byte) & 255) << (byte * 8))
      }
      def request(index: Int, id: Int, writeback: Boolean): Unit = {
        dut.io.cpuRequest.bits.address.poke(address(index).U)
        dut.io.cpuRequest.bits.id.poke(id.U)
        dut.io.cpuRequest.bits.writeback.poke(writeback.B)
        dut.io.cpuRequest.valid.poke(true.B)
        until(dut.io.cpuRequest.ready.peek().litToBoolean, s"request $index/$id")
        dut.clock.step()
        dut.io.cpuRequest.valid.poke(false.B)
      }
      for (index <- 0 until 4) {
        request(index, index, writeback = false)
        until(dut.io.memoryRequest.valid.peek().litToBoolean, s"allocation $index")
        dut.io.memoryRequest.bits.address.expect(address(index).U)
        val memoryId = dut.io.memoryRequest.bits.id.peek().litValue
        dut.clock.step()
        for (beat <- 0 until 2) {
          dut.io.memoryReadData.bits.id.poke(memoryId.U)
          dut.io.memoryReadData.bits.beat.poke((beat * 2).U)
          dut.io.memoryReadData.bits.data.poke(data(index, beat).U)
          dut.io.memoryReadData.valid.poke(true.B)
          until(dut.io.memoryReadData.ready.peek().litToBoolean, s"allocation data $index/$beat")
          dut.clock.step()
        }
        dut.io.memoryReadData.valid.poke(false.B)
        until(dut.io.cpuReadData.valid.peek().litToBoolean && dut.io.cpuReadData.bits.beat.peek().litValue == 2,
          s"client data $index")
        dut.io.cpuReadData.bits.id.expect(index.U)
        dut.io.cpuReadData.bits.data.expect(data(index, 1).U)
        dut.clock.step(8)
      }
      val dbids = collection.mutable.ArrayBuffer.empty[BigInt]
      for (index <- 0 until 4) {
        request(index, index + 8, writeback = true)
        until(dut.io.cpuResponse.valid.peek().litToBoolean, s"writeback DBID $index")
        dut.io.cpuResponse.bits.id.expect((index + 8).U)
        val dbid = dut.io.cpuResponse.bits.dbid.peek().litValue
        dbids += dbid
        dut.clock.step()
        if (index < 2) {
          for (beat <- 0 until 2) {
            dut.io.cpuData.bits.dbid.poke(dbid.U)
            dut.io.cpuData.bits.beat.poke((beat * 2).U)
            dut.io.cpuData.bits.data.poke(data(index, beat).U)
            dut.io.cpuData.valid.poke(true.B)
            until(dut.io.cpuData.ready.peek().litToBoolean, s"dirty data $index/$beat")
            dut.clock.step()
          }
          dut.io.cpuData.valid.poke(false.B)
          dut.clock.step(16)
        }
      }
      assert(dbids(2) != dbids(3))
      dut.clock.step(16)
      dut.io.metadata.bits.getElements.foreach {
        case value: Bool => value.poke(false.B)
        case value: UInt => value.poke(0.U)
      }
      dut.io.metadata.bits.key.poke(4.U)
      dut.io.metadata.bits.target.poke(0x123456.U)
      dut.io.metadata.bits.update.poke(true.B)
      dut.io.metadata.bits.insertRrpv.poke(2.U)
      dut.io.metadata.bits.token.poke(401.U)
      var anchor = -1
      var cpuRequests = 0
      var metadataSent = false
      var writeWait = 0
      var longestWriteWait = 0
      var writeStreak = 0
      var longestWriteStreak = 0
      var refillStreak = 0
      var longestRefillStreak = 0
      var ordinaryWrites = 0
      var refills = 0
      var metadataWrites = 0
      var reserves = 0
      val readBeats = collection.mutable.Set.empty[(Int, Int)]
      val timeline = collection.mutable.ArrayBuffer.empty[String]
      var cycle = 0
      while ((!dut.io.metadataResult.valid.peek().litToBoolean || readBeats.size < 4) && cycle < 200) {
        dut.io.cpuRequest.valid.poke((cpuRequests < 2).B)
        dut.io.cpuRequest.bits.address.poke(address(cpuRequests).U)
        dut.io.cpuRequest.bits.id.poke((cpuRequests + 20).U)
        dut.io.cpuRequest.bits.writeback.poke(false.B)
        if (anchor < 0 && dut.phase.bus.peek().litToBoolean && dut.phase.busSet.peek().litValue == 0) anchor = cycle
        val delta = if (anchor < 0) -1 else cycle - anchor
        dut.io.cpuData.valid.poke((delta >= 0 && delta < 4).B)
        if (delta >= 0 && delta < 4) {
          val index = delta / 2 + 2
          val beat = delta % 2
          dut.io.cpuData.bits.dbid.poke(dbids(index).U)
          dut.io.cpuData.bits.beat.poke((beat * 2).U)
          dut.io.cpuData.bits.data.poke(data(index, beat).U)
          dut.io.cpuData.ready.expect(true.B)
        }
        dut.io.metadata.valid.poke((delta >= 1 && !metadataSent).B)
        if (dut.io.metadata.valid.peek().litToBoolean && dut.io.metadata.ready.peek().litToBoolean) metadataSent = true
        if (dut.io.cpuRequest.valid.peek().litToBoolean && dut.io.cpuRequest.ready.peek().litToBoolean) cpuRequests += 1
        val write = dut.observe.write.peek().litToBoolean
        val refill = dut.observe.refill.peek().litToBoolean
        writeStreak = if (write) writeStreak + 1 else 0
        refillStreak = if (refill) refillStreak + 1 else 0
        longestWriteStreak = longestWriteStreak.max(writeStreak)
        longestRefillStreak = longestRefillStreak.max(refillStreak)
        if (write) ordinaryWrites += 1
        if (refill) refills += 1
        if (dut.observe.reserve.peek().litToBoolean) reserves += 1
        if (dut.phase.wantsWrite.peek().litToBoolean) {
          if (dut.phase.writeGrant.peek().litToBoolean) {
            longestWriteWait = longestWriteWait.max(writeWait)
            writeWait = 0
            metadataWrites += 1
          } else writeWait += 1
        } else writeWait = 0
        if (dut.io.cpuReadData.valid.peek().litToBoolean) {
          val index = dut.io.cpuReadData.bits.id.peek().litValue.toInt - 20
          val beat = dut.io.cpuReadData.bits.beat.peek().litValue.toInt / 2
          assert(index >= 0 && index < 2 && !readBeats((index, beat)))
          dut.io.cpuReadData.bits.data.expect(data(index, beat).U)
          readBeats += ((index, beat))
        }
        timeline += s"cycle=$cycle delta=$delta bus=${dut.phase.bus.peek().litValue} " +
          s"set=${dut.phase.busSet.peek().litValue} refill=$refill refillSet=${dut.phase.refillSet.peek().litValue} " +
          s"write=$write wantsWrite=${dut.phase.wantsWrite.peek().litValue} grant=${dut.phase.writeGrant.peek().litValue}"
        dut.io.memoryRequest.valid.expect(false.B)
        dut.io.memoryData.valid.expect(false.B)
        dut.clock.step()
        cycle += 1
      }
      println(timeline.mkString("\n"))
      println(s"PRISM write pressure writes=$ordinaryWrites refills=$refills metadataWrites=$metadataWrites " +
        s"writeStreak=$longestWriteStreak refillStreak=$longestRefillStreak wait=$longestWriteWait reserve=$reserves")
      assert(cycle < 200 && metadataSent && readBeats.size == 4)
      dut.io.metadataResult.bits.accepted.expect(true.B)
      dut.io.metadataResult.bits.token.expect(401.U)
      dut.clock.step(4)
      dut.io.metadataResult.valid.expect(true.B)
      dut.io.metadataResult.ready.poke(true.B)
      dut.clock.step()
      dut.io.metadataResult.ready.poke(false.B)
      assert(ordinaryWrites == 2 && refills == 2 && metadataWrites == 1)
      assert(longestWriteStreak == 2 && longestRefillStreak == 2 && longestWriteWait == 2 && reserves == 0)

      for (index <- 2 until 4) {
        request(index, index + 20, writeback = false)
        for (beat <- 0 until 2) {
          until(dut.io.cpuReadData.valid.peek().litToBoolean, s"refill readback $index/$beat")
          dut.io.cpuReadData.bits.id.expect((index + 20).U)
          dut.io.cpuReadData.bits.beat.expect((beat * 2).U)
          dut.io.cpuReadData.bits.data.expect(data(index, beat).U)
          dut.io.memoryRequest.valid.expect(false.B)
          dut.clock.step()
        }
        dut.clock.step(8)
      }
      dut.io.metadata.bits.update.poke(false.B)
      dut.io.metadata.bits.token.poke(402.U)
      dut.io.metadata.valid.poke(true.B)
      until(dut.io.metadata.ready.peek().litToBoolean, "metadata readback request")
      dut.clock.step()
      dut.io.metadata.valid.poke(false.B)
      until(dut.io.metadataResult.valid.peek().litToBoolean, "metadata readback result")
      dut.io.metadataResult.bits.hit.expect(true.B)
      dut.io.metadataResult.bits.target.expect(0x123456.U)
      dut.io.metadataResult.bits.token.expect(402.U)
      dut.io.metadataResult.ready.poke(true.B)
      dut.clock.step()
      dut.io.metadataResult.valid.expect(false.B)
    }
  }
}
