package prism

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util.experimental.BoringUtils
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.chi.HasCHIOpcodes
import xscache.coupledL2.L2Param
import xscache.openLLC._
import xscache.prism._

class PrismRefillReservationHarness(implicit val p: Parameters) extends Module with HasCHIOpcodes {
  val io = IO(new Bundle {
    val reserve = Input(Bool())
    val refillReady = Output(Bool())
    val busReady = Output(Bool())
    val directory = Output(Bool())
    val pipeline = Output(Bool())
  })
  val arbiter = Module(new RequestArb)
  arbiter.io.busTask_s1.valid := true.B
  arbiter.io.busTask_s1.bits := 0.U.asTypeOf(arbiter.io.busTask_s1.bits)
  arbiter.io.busTask_s1.bits.chiOpcode := ReadNotSharedDirty
  arbiter.io.refillTask_s1.valid := true.B
  arbiter.io.refillTask_s1.bits := 0.U.asTypeOf(arbiter.io.refillTask_s1.bits)
  arbiter.io.refillTask_s1.bits.refillTask := true.B
  arbiter.io.dirRead_s1.ready := true.B
  arbiter.io.pipeInfo := 0.U.asTypeOf(arbiter.io.pipeInfo)
  arbiter.io.refillInfo := 0.U.asTypeOf(arbiter.io.refillInfo)
  arbiter.io.respInfo := 0.U.asTypeOf(arbiter.io.respInfo)
  arbiter.io.snpInfo := 0.U.asTypeOf(arbiter.io.snpInfo)
  arbiter.io.memInfo := 0.U.asTypeOf(arbiter.io.memInfo)
  arbiter.io.prism.get := 0.U.asTypeOf(arbiter.io.prism.get)
  arbiter.io.prism.get.reserveOne := io.reserve
  io.refillReady := arbiter.io.refillTask_s1.ready
  io.busReady := arbiter.io.busTask_s1.ready
  io.directory := arbiter.io.dirRead_s1.valid
  io.pipeline := arbiter.io.taskToPipe_s2.valid
}

class PrismPortPressureHarness(implicit p: Parameters) extends PrismSliceHarness {
  val observe = IO(new Bundle {
    val waiting = Output(Bool())
    val granted = Output(Bool())
    val reserve = Output(Bool())
    val refill = Output(Bool())
    val read = Output(Bool())
    val write = Output(Bool())
  })
  observe.waiting := BoringUtils.bore(slice.prismBank.get.io.wantsRead) ||
    BoringUtils.bore(slice.prismBank.get.io.wantsWrite)
  observe.granted := BoringUtils.bore(slice.prismBank.get.io.metadataRead) ||
    BoringUtils.bore(slice.prismBank.get.io.metadataWrite)
  observe.reserve := BoringUtils.bore(slice.reqArb.io.prism.get.reserveOne)
  observe.refill := BoringUtils.bore(slice.reqArb.io.refillTask_s1.valid) &&
    BoringUtils.bore(slice.reqArb.io.refillTask_s1.ready)
  observe.read := BoringUtils.bore(slice.mainPipe.io.toDS_s4.read.valid)
  observe.write := BoringUtils.bore(slice.mainPipe.io.toDS_s4.write.valid)
}

class PrismPortReservationTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48,
      clientCaches = Seq(L2Param(sets = 8, ways = 4)), enablePerf = false,
      elaboratedTopDown = false, prism = Some(PrismParams(moduleTestGeometry = true)))
  }
  behavior of "PRISM single-cycle data-port reservation"

  it should "insert exactly one pipeline bubble under a continuously valid refill stream" in {
    simulate(new PrismRefillReservationHarness) { dut =>
      dut.io.reserve.poke(false.B)
      dut.clock.step(3)
      var previous = true
      var reserved = 0
      var refills = 0
      for (cycle <- 0 until 512) {
        val reserve = cycle % 23 == 16
        dut.io.reserve.poke(reserve.B)
        dut.io.refillReady.expect((!reserve).B)
        dut.io.directory.expect((!reserve).B)
        dut.io.pipeline.expect(previous.B)
        dut.io.busReady.expect(false.B)
        if (reserve) reserved += 1 else refills += 1
        previous = !reserve
        dut.clock.step()
      }
      assert(refills + reserved == 512)
      println(s"PRISM continuous refill PASS cycles=512 refills=$refills reserved=$reserved")
    }
  }

  it should "complete physical metadata operations during dirty refills and ordinary data reads" in {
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
      dut.clock.step(14)
      dut.io.initialized.expect(true.B)
      val pendingData = collection.mutable.Queue.empty[(BigInt, Int)]
      val expectedData = collection.mutable.Map.empty[BigInt, Int]
      val metadataWaiting = collection.mutable.ArrayBuffer.empty[Int]
      var metadataWait = 0
      var refills = 0
      var reads = 0
      var writes = 0
      var reservations = 0
      var contendedCycles = 0
      var request = 0
      var dataBeat = 0
      var metadataSent = 0
      var metadataReceived = 0
      var outstandingMetadata = false
      val metadataKey = BigInt(4)
      val metadataTarget = BigInt(0x123456)
      def address(index: Int): BigInt = BigInt(0x80000000L) + (index % 32) * 256
      def observe(): Unit = {
        if (dut.observe.waiting.peek().litToBoolean) {
          if (dut.observe.granted.peek().litToBoolean) {
            metadataWaiting += metadataWait
            metadataWait = 0
          } else metadataWait += 1
        } else metadataWait = 0
        if (dut.observe.refill.peek().litToBoolean) refills += 1
        if (dut.observe.read.peek().litToBoolean) reads += 1
        if (dut.observe.write.peek().litToBoolean) writes += 1
        if (dut.observe.reserve.peek().litToBoolean) reservations += 1
        if (dut.observe.waiting.peek().litToBoolean &&
            (dut.observe.read.peek().litToBoolean || dut.observe.write.peek().litToBoolean)) contendedCycles += 1
      }
      def metadata(cycle: Int, generating: Boolean): Unit = {
        dut.io.metadata.valid.poke((generating && !outstandingMetadata && metadataSent < 96).B)
        dut.io.metadata.bits.getElements.foreach {
          case value: Bool => value.poke(false.B)
          case value: UInt => value.poke(0.U)
        }
        dut.io.metadata.bits.key.poke(metadataKey.U)
        dut.io.metadata.bits.target.poke(metadataTarget.U)
        dut.io.metadata.bits.update.poke((metadataSent % 2 == 0).B)
        dut.io.metadata.bits.insertRrpv.poke(2.U)
        dut.io.metadata.bits.token.poke(metadataSent.U)
        dut.io.metadataResult.ready.poke((cycle % 17 >= 5).B)
        if (dut.io.metadata.valid.peek().litToBoolean && dut.io.metadata.ready.peek().litToBoolean) {
          outstandingMetadata = true
          metadataSent += 1
        }
        if (dut.io.metadataResult.valid.peek().litToBoolean && dut.io.metadataResult.ready.peek().litToBoolean) {
          dut.io.metadataResult.bits.corrupt.expect(false.B)
          dut.io.metadataResult.bits.token.expect(metadataReceived.U)
          if (metadataReceived % 2 == 1) {
            dut.io.metadataResult.bits.hit.expect(true.B)
            dut.io.metadataResult.bits.target.expect(metadataTarget.U)
          }
          outstandingMetadata = false
          metadataReceived += 1
        }
      }
      def until(condition: => Boolean): Unit = {
        var cycles = 0
        while (!condition && cycles < 500) { dut.clock.step(); cycles += 1 }
        assert(condition, "initial client allocation did not complete")
      }
      // CopyBackWrData is legal only for a line owned by this RN. Allocate
      // the real client-directory entries before generating writebacks.
      for (index <- 0 until 32) {
        dut.io.cpuRequest.bits.address.poke(address(index).U)
        dut.io.cpuRequest.bits.id.poke((64 + index).U)
        dut.io.cpuRequest.bits.writeback.poke(false.B)
        dut.io.cpuRequest.valid.poke(true.B)
        until(dut.io.cpuRequest.ready.peek().litToBoolean)
        dut.clock.step()
        dut.io.cpuRequest.valid.poke(false.B)
        until(dut.io.memoryRequest.valid.peek().litToBoolean)
        val memoryId = dut.io.memoryRequest.bits.id.peek().litValue
        dut.clock.step()
        for (beat <- 0 until 2) {
          dut.io.memoryReadData.valid.poke(true.B)
          dut.io.memoryReadData.bits.id.poke(memoryId.U)
          dut.io.memoryReadData.bits.beat.poke((beat * 2).U)
          dut.io.memoryReadData.bits.data.poke((1000 + beat).U)
          until(dut.io.memoryReadData.ready.peek().litToBoolean)
          dut.clock.step()
        }
        dut.io.memoryReadData.valid.poke(false.B)
        until(dut.io.cpuReadData.valid.peek().litToBoolean && dut.io.cpuReadData.bits.beat.peek().litValue == 2)
        dut.io.cpuReadData.bits.data.expect(1001.U)
        dut.clock.step(8)
      }
      for (cycle <- 0 until 5000) {
        dut.io.cpuRequest.valid.poke((request < 32).B)
        dut.io.cpuRequest.bits.address.poke(address(request).U)
        dut.io.cpuRequest.bits.id.poke(request.U)
        dut.io.cpuRequest.bits.writeback.poke(true.B)
        if (request < 32 && dut.io.cpuRequest.ready.peek().litToBoolean) request += 1
        if (dut.io.cpuResponse.valid.peek().litToBoolean) {
          val id = dut.io.cpuResponse.bits.id.peek().litValue.toInt
          pendingData.enqueue((dut.io.cpuResponse.bits.dbid.peek().litValue, id))
        }
        dut.io.cpuData.valid.poke(pendingData.nonEmpty.B)
        pendingData.headOption.foreach { case (dbid, id) =>
          dut.io.cpuData.bits.dbid.poke(dbid.U)
          dut.io.cpuData.bits.beat.poke((dataBeat * 2).U)
          dut.io.cpuData.bits.data.poke((id * 2 + dataBeat + 100).U)
          if (dut.io.cpuData.ready.peek().litToBoolean) {
            if (dataBeat == 1) {
              expectedData(address(id)) = id * 2 + 100
              pendingData.dequeue()
            }
            dataBeat = 1 - dataBeat
          }
        }
        metadata(cycle, generating = true)
        observe()
        dut.io.memoryRequest.valid.expect(false.B)
        dut.clock.step()
      }
      assert(request == 32 && pendingData.isEmpty)
      dut.io.cpuRequest.valid.poke(false.B)
      dut.io.cpuData.valid.poke(false.B)
      for ((location, value) <- expectedData.toSeq.sortBy(_._1)) {
        dut.io.cpuRequest.bits.address.poke(location.U)
        dut.io.cpuRequest.bits.id.poke(request.U)
        dut.io.cpuRequest.bits.writeback.poke(false.B)
        dut.io.cpuRequest.valid.poke(true.B)
        var accepted = false
        var complete = false
        var cycles = 0
        while (!complete && cycles < 500) {
          val fired = !accepted && dut.io.cpuRequest.ready.peek().litToBoolean
          if (dut.io.cpuReadData.valid.peek().litToBoolean) {
            val beat = dut.io.cpuReadData.bits.beat.peek().litValue.toInt / 2
            dut.io.cpuReadData.bits.data.expect((value + beat).U)
            if (beat == 1) complete = true
          }
          metadata(5000 + cycles, generating = true)
          observe()
          dut.io.memoryRequest.valid.expect(false.B)
          dut.clock.step()
          if (fired) { accepted = true; dut.io.cpuRequest.valid.poke(false.B) }
          cycles += 1
        }
        assert(complete, s"ordinary read did not complete for $location")
        request += 1
      }
      dut.io.metadata.valid.poke(false.B)
      dut.io.metadataResult.ready.poke(true.B)
      assert(metadataSent == 96 && metadataReceived == 96)
      assert(refills >= 32 && reads >= 32 && writes >= 32 && metadataWaiting.nonEmpty && contendedCycles > 0)
      val sorted = metadataWaiting.sorted
      def percentile(percent: Int): Int = sorted((sorted.size - 1) * percent / 100)
      println(s"PRISM real Slice pressure PASS refills=$refills reads=$reads writes=$writes " +
        s"metadata=$metadataReceived reservations=$reservations contended=$contendedCycles waits=${sorted.size} " +
        s"max=${sorted.last} p50=${percentile(50)} p95=${percentile(95)} p99=${percentile(99)}")
    }
  }
}
