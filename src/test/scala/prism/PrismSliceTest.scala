package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.chi.{CHICohStates, HasCHIOpcodes}
import xscache.coupledL2.L2Param
import xscache.openLLC._
import xscache.prism._

class PrismSliceHarness(implicit val p: Parameters) extends Module with HasCHIOpcodes {
  val io = IO(new Bundle {
    val metadata = Flipped(Decoupled(new PrismMetaCommand))
    val metadataResult = Decoupled(new PrismMetaResult)
    val partition = Flipped(Decoupled(new PrismPartitionCommand))
    val partitionResult = Decoupled(new PrismPartitionAck)
    val initialized = Output(Bool())
    val cpuRequest = Flipped(Decoupled(new Bundle {
      val address = UInt(48.W)
      val id = UInt(12.W)
      val writeback = Bool()
    }))
    val cpuResponse = Valid(new Bundle {
      val id = UInt(12.W)
      val dbid = UInt(12.W)
    })
    val cpuReadData = Valid(new Bundle {
      val id = UInt(12.W)
      val beat = UInt(2.W)
      val data = UInt(256.W)
    })
    val cpuData = Flipped(Decoupled(new Bundle {
      val dbid = UInt(12.W)
      val beat = UInt(2.W)
      val data = UInt(256.W)
    }))
    val memoryRequest = Valid(new Bundle {
      val address = UInt(48.W)
      val id = UInt(12.W)
    })
    val memoryResponse = Flipped(Valid(new Bundle {
      val id = UInt(12.W)
      val dbid = UInt(12.W)
    }))
    val memoryReadData = Flipped(Decoupled(new Bundle {
      val id = UInt(12.W)
      val beat = UInt(2.W)
      val data = UInt(256.W)
    }))
    val memoryData = Decoupled(new Bundle {
      val dbid = UInt(12.W)
      val beat = UInt(2.W)
      val data = UInt(256.W)
      val src = UInt(12.W)
    })
  })
  val slice = Module(new Slice)
  val port = slice.io.prism.get
  port.metadata <> io.metadata
  io.metadataResult <> port.metadataResult
  port.partition <> io.partition
  io.partitionResult <> port.partitionResult
  val lastPartition = RegEnable(io.partition.bits, io.partition.fire)
  port.commit.valid := io.partitionResult.fire &&
    io.partitionResult.bits.phase === PrismPartitionPhase.publish && !io.partitionResult.bits.error
  port.commit.bits := lastPartition
  port.bank := 0.U
  port.nodeID := 2.U
  port.origin := 0.U.asTypeOf(port.origin)
  port.origin.address := io.cpuRequest.bits.address
  port.origin.transaction := io.cpuRequest.bits.id
  port.reference.foreach { reference =>
    val cycle = RegInit(0.U(64.W))
    cycle := cycle + 1.U
    reference.valid := true.B
    reference.cycle := cycle
    reference.retired := 0.U
    reference.retire := 0.U
  }
  io.initialized := port.initialized
  port.externalData.valid := RegNext(slice.io.out.tx.dat.fire, false.B)
  port.externalData.bits := RegEnable(slice.io.out.tx.dat.bits, slice.io.out.tx.dat.fire)
  port.externalRequest.valid := RegNext(slice.io.out.tx.req.fire, false.B)
  port.externalRequest.bits := RegEnable(slice.io.out.tx.req.bits, slice.io.out.tx.req.fire)

  slice.io.in.tx.req.valid := io.cpuRequest.valid
  slice.io.in.tx.req.bits := 0.U.asTypeOf(slice.io.in.tx.req.bits)
  slice.io.in.tx.req.bits.addr := io.cpuRequest.bits.address
  slice.io.in.tx.req.bits.txnID := io.cpuRequest.bits.id
  slice.io.in.tx.req.bits.opcode := Mux(io.cpuRequest.bits.writeback, WriteBackFull, ReadNotSharedDirty)
  slice.io.in.tx.req.bits.size := 6.U
  slice.io.in.tx.req.bits.tgtID := 2.U
  io.cpuRequest.ready := slice.io.in.tx.req.ready
  slice.io.in.tx.dat.valid := io.cpuData.valid
  slice.io.in.tx.dat.bits := 0.U.asTypeOf(slice.io.in.tx.dat.bits)
  slice.io.in.tx.dat.bits.txnID := io.cpuData.bits.dbid
  slice.io.in.tx.dat.bits.opcode := CopyBackWrData
  slice.io.in.tx.dat.bits.resp := CHICohStates.UD_PD
  slice.io.in.tx.dat.bits.dataID := io.cpuData.bits.beat
  slice.io.in.tx.dat.bits.data := io.cpuData.bits.data
  io.cpuData.ready := slice.io.in.tx.dat.ready
  val ackValid = RegInit(false.B)
  val ackId = Reg(UInt(12.W))
  slice.io.in.tx.rsp.valid := ackValid
  slice.io.in.tx.rsp.bits := 0.U.asTypeOf(slice.io.in.tx.rsp.bits)
  slice.io.in.tx.rsp.bits.opcode := CompAck
  slice.io.in.tx.rsp.bits.txnID := ackId
  when(slice.io.in.tx.rsp.fire) { ackValid := false.B }
  when(slice.io.in.rx.dat.fire && slice.io.in.rx.dat.bits.dataID === 2.U) {
    ackValid := true.B
    ackId := slice.io.in.rx.dat.bits.dbID
  }
  slice.io.in.rx.rsp.ready := true.B
  slice.io.in.rx.dat.ready := true.B
  io.cpuReadData.valid := slice.io.in.rx.dat.fire
  io.cpuReadData.bits.id := slice.io.in.rx.dat.bits.txnID
  io.cpuReadData.bits.beat := slice.io.in.rx.dat.bits.dataID
  io.cpuReadData.bits.data := slice.io.in.rx.dat.bits.data
  slice.io.in.rx.snp.ready := true.B
  io.cpuResponse.valid := slice.io.in.rx.rsp.fire
  io.cpuResponse.bits.id := slice.io.in.rx.rsp.bits.txnID
  io.cpuResponse.bits.dbid := slice.io.in.rx.rsp.bits.dbID
  slice.io.out.tx.req.ready := true.B
  io.memoryRequest.valid := slice.io.out.tx.req.fire
  io.memoryRequest.bits.address := slice.io.out.tx.req.bits.addr
  io.memoryRequest.bits.id := slice.io.out.tx.req.bits.txnID
  io.memoryData.valid := slice.io.out.tx.dat.valid
  io.memoryData.bits.dbid := slice.io.out.tx.dat.bits.txnID
  io.memoryData.bits.beat := slice.io.out.tx.dat.bits.dataID
  io.memoryData.bits.data := slice.io.out.tx.dat.bits.data
  io.memoryData.bits.src := slice.io.out.tx.dat.bits.srcID
  slice.io.out.tx.dat.ready := io.memoryData.ready
  slice.io.out.rx.rsp.valid := io.memoryResponse.valid
  slice.io.out.rx.rsp.bits := 0.U.asTypeOf(slice.io.out.rx.rsp.bits)
  slice.io.out.rx.rsp.bits.txnID := io.memoryResponse.bits.id
  slice.io.out.rx.rsp.bits.dbID := io.memoryResponse.bits.dbid
  slice.io.out.rx.rsp.bits.srcID := 0.U
  slice.io.out.rx.rsp.bits.tgtID := 2.U
  slice.io.out.rx.rsp.bits.opcode := CompDBIDResp
  slice.io.out.rx.dat.valid := io.memoryReadData.valid
  slice.io.out.rx.dat.bits := 0.U.asTypeOf(slice.io.out.rx.dat.bits)
  slice.io.out.rx.dat.bits.opcode := CompData
  slice.io.out.rx.dat.bits.resp := CHICohStates.UC
  slice.io.out.rx.dat.bits.srcID := 0.U
  slice.io.out.rx.dat.bits.txnID := io.memoryReadData.bits.id
  slice.io.out.rx.dat.bits.dataID := io.memoryReadData.bits.beat
  slice.io.out.rx.dat.bits.data := io.memoryReadData.bits.data
  io.memoryReadData.ready := slice.io.out.rx.dat.ready
}

class PrismSliceTest extends AnyFlatSpec with ChiselSim {
  private implicit val parameters: Parameters = Parameters.empty.alterPartial {
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
    case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48,
      clientCaches = Seq(L2Param(sets = 4, ways = 4)), enablePerf = false,
      elaboratedTopDown = false, prism = Some(PrismParams(moduleTestGeometry = true)))
  }
  behavior of "PRISM in Slice"

  it should "reclaim real dirty data ways after external writeback and preserve retained metadata" in {
    implicit val simulator = xiangshan.XSTester.verilatorWithVcd
    simulate(new PrismSliceHarness) { dut =>
      enableWaves()
      dut.io.metadata.valid.poke(false.B)
      dut.io.metadataResult.ready.poke(true.B)
      dut.io.partition.valid.poke(false.B)
      dut.io.partitionResult.ready.poke(false.B)
      dut.io.cpuRequest.valid.poke(false.B)
      dut.io.cpuData.valid.poke(false.B)
      dut.io.memoryResponse.valid.poke(false.B)
      dut.io.memoryReadData.valid.poke(false.B)
      dut.io.memoryData.ready.poke(false.B)
      dut.clock.step(14)
      dut.io.initialized.expect(true.B)
      var stageLabel = "initialization"
      def until(test: => Boolean, limit: Int = 500): Unit = {
        var cycles = 0
        while (!test && cycles < limit) { dut.clock.step(); cycles += 1 }
        assert(test, s"$stageLabel timed out after $cycles cycles")
      }
      def metadata(key: BigInt, epoch: Int, update: Boolean, target: Int): Boolean = {
        dut.io.metadata.bits.key.poke(key.U)
        dut.io.metadata.bits.target.poke(target.U)
        dut.io.metadata.bits.pat.poke(false.B)
        dut.io.metadata.bits.update.poke(update.B)
        dut.io.metadata.bits.skip.poke(false.B)
        dut.io.metadata.bits.suppress.poke(false.B)
        dut.io.metadata.bits.insertRrpv.poke(2.U)
        dut.io.metadata.bits.epoch.poke(epoch.U)
        dut.io.metadata.bits.token.poke(7.U)
        dut.io.metadata.valid.poke(true.B)
        stageLabel = s"metadata request key=$key epoch=$epoch update=$update"
        until(dut.io.metadata.ready.peek().litToBoolean)
        dut.clock.step()
        dut.io.metadata.valid.poke(false.B)
        stageLabel = s"metadata response key=$key epoch=$epoch update=$update"
        until(dut.io.metadataResult.valid.peek().litToBoolean)
        val hit = dut.io.metadataResult.bits.hit.peek().litToBoolean
        if (hit && !update) dut.io.metadataResult.bits.target.expect(target.U)
        dut.clock.step()
        hit
      }
      val retainedKey = BigInt(4)
      val releasedKey = (BigInt(1) << 15) | 8
      assert(!metadata(retainedKey, 0, update = true, 123))
      assert(!metadata(releasedKey, 0, update = true, 456))

      val addresses = (0 until 8).map(index => BigInt(0x10 + index) << 11)
      for (index <- addresses.indices) {
        // Establish the RN's real client-directory entry before evicting its dirty line.
        dut.io.cpuRequest.valid.poke(true.B)
        dut.io.cpuRequest.bits.address.poke(addresses(index).U)
        dut.io.cpuRequest.bits.id.poke((16 + index).U)
        dut.io.cpuRequest.bits.writeback.poke(false.B)
        stageLabel = s"CPU read request $index"
        until(dut.io.cpuRequest.ready.peek().litToBoolean)
        dut.clock.step()
        dut.io.cpuRequest.valid.poke(false.B)
        stageLabel = s"memory read request $index"
        until(dut.io.memoryRequest.valid.peek().litToBoolean)
        dut.io.memoryRequest.bits.address.expect(addresses(index).U)
        val readId = dut.io.memoryRequest.bits.id.peek().litValue
        dut.clock.step()
        for (beat <- 0 until 2) {
          dut.io.memoryReadData.valid.poke(true.B)
          dut.io.memoryReadData.bits.id.poke(readId.U)
          dut.io.memoryReadData.bits.beat.poke((beat * 2).U)
          dut.io.memoryReadData.bits.data.poke((1000 + index * 2 + beat).U)
          stageLabel = s"memory read response $index beat=$beat"
          until(dut.io.memoryReadData.ready.peek().litToBoolean)
          dut.clock.step()
          dut.io.memoryReadData.valid.poke(false.B)
        }
        stageLabel = s"CPU read completion $index"
        until(dut.io.cpuReadData.valid.peek().litToBoolean && dut.io.cpuReadData.bits.beat.peek().litValue == 2)
        dut.io.cpuReadData.bits.data.expect((1001 + index * 2).U)
        dut.clock.step(6)
        dut.io.cpuRequest.valid.poke(true.B)
        dut.io.cpuRequest.bits.address.poke(addresses(index).U)
        dut.io.cpuRequest.bits.id.poke(index.U)
        dut.io.cpuRequest.bits.writeback.poke(true.B)
        stageLabel = s"CPU request $index"
        until(dut.io.cpuRequest.ready.peek().litToBoolean)
        dut.clock.step()
        dut.io.cpuRequest.valid.poke(false.B)
        stageLabel = s"CPU response $index"
        until(dut.io.cpuResponse.valid.peek().litToBoolean)
        dut.io.cpuResponse.bits.id.expect(index.U)
        val dbid = dut.io.cpuResponse.bits.dbid.peek().litValue
        dut.clock.step()
        for (beat <- 0 until 2) {
          dut.io.cpuData.valid.poke(true.B)
          dut.io.cpuData.bits.dbid.poke(dbid.U)
          dut.io.cpuData.bits.beat.poke((beat * 2).U)
          dut.io.cpuData.bits.data.poke((1000 + index * 2 + beat).U)
          stageLabel = s"CPU data $index beat=$beat"
          until(dut.io.cpuData.ready.peek().litToBoolean)
          dut.clock.step()
          dut.io.cpuData.valid.poke(false.B)
        }
        dut.clock.step(16)
      }

      val writtenBack = collection.mutable.ArrayBuffer.empty[BigInt]
      def partition(phase: Int, oldEpoch: Int, epoch: Int, ways: Int, pats: Int): Unit = {
        dut.io.partition.bits.sequence.poke(epoch.U)
        dut.io.partition.bits.phase.poke(phase.U)
        dut.io.partition.bits.oldEpoch.poke(oldEpoch.U)
        dut.io.partition.bits.epoch.poke(epoch.U)
        dut.io.partition.bits.allocation.markovWays.poke(ways.U)
        dut.io.partition.bits.allocation.patWays.poke(pats.U)
        dut.io.partition.bits.enable.poke(true.B)
        dut.io.partition.valid.poke(true.B)
        stageLabel = s"partition phase=$phase old=$oldEpoch new=$epoch ways=$ways pats=$pats"
        until(dut.io.partition.ready.peek().litToBoolean)
        dut.clock.step()
        dut.io.partition.valid.poke(false.B)
        var cycles = 0
        while (!dut.io.partitionResult.valid.peek().litToBoolean && cycles < 2500) {
          if (dut.io.memoryRequest.valid.peek().litToBoolean) {
            val address = dut.io.memoryRequest.bits.address.peek().litValue
            val id = dut.io.memoryRequest.bits.id.peek().litValue
            writtenBack += address
            val index = addresses.indexOf(address)
            assert(index == 6 || index == 7)
            dut.clock.step(2)
            dut.io.memoryResponse.valid.poke(true.B)
            dut.io.memoryResponse.bits.id.poke(id.U)
            dut.io.memoryResponse.bits.dbid.poke((0x10 + index).U)
            dut.clock.step()
            dut.io.memoryResponse.valid.poke(false.B)
            until(dut.io.memoryData.valid.peek().litToBoolean)
            dut.clock.step(3)
            dut.io.partitionResult.valid.expect(false.B)
            for (beat <- 0 until 2) {
              dut.io.memoryData.bits.beat.expect((beat * 2).U)
              dut.io.memoryData.bits.data.expect((1000 + index * 2 + beat).U)
              dut.io.memoryData.bits.dbid.expect((0x10 + index).U)
              dut.io.memoryData.bits.src.expect(2.U)
              dut.io.memoryData.ready.poke(true.B)
              dut.clock.step()
              dut.io.memoryData.ready.poke(false.B)
              if (beat == 0) {
                dut.clock.step(4)
                dut.io.partitionResult.valid.expect(false.B)
              }
            }
          } else dut.clock.step()
          cycles += 1
        }
        assert(cycles < 2500)
        dut.io.partitionResult.bits.error.expect(false.B)
        dut.io.partitionResult.bits.phase.expect(phase.U)
        dut.io.partitionResult.bits.epoch.expect(epoch.U)
        dut.io.partitionResult.ready.poke(true.B)
        dut.clock.step()
        dut.io.partitionResult.ready.poke(false.B)
      }
      for (phase <- 0 to 2) partition(phase, 0, 1, 1, 2)
      assert(writtenBack.toSet == addresses.drop(6).toSet && writtenBack.size == 2)
      assert(metadata(retainedKey, 1, update = false, 123))
      for (phase <- 0 to 2) partition(phase, 1, 2, 8, 0)
      assert(metadata(retainedKey, 2, update = false, 123))
      assert(!metadata(releasedKey, 2, update = false, 456))
    }
  }
}
