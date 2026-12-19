package prism

import chisel3._
import chisel3.util._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.chipsalliance.cde.config.Parameters
import utility.{PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xscache.coupledL2.L2Param
import xscache.openLLC._
import xscache.prism._

class PrismWaysHarness extends Module {
  val io = IO(new Bundle {
    val state = Input(UInt(15.W))
    val ways = Input(new PrismAllocation)
    val enabled = Input(Bool())
    val mask = Output(UInt(16.W))
    val victim = Output(UInt(4.W))
  })
  io.mask := Mux(io.enabled, ~PrismWays.metadata(io.ways), "hffff".U)
  io.victim := PrismWays.victim(io.state, io.mask)
}

class PrismAtomicPartitionHarness(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val request = Flipped(Decoupled(new Bundle {
      val allocation = new PrismAllocation
      val enable = Bool()
    }))
    val complete = Decoupled(Bool())
    val holdLast = Input(Bool())
    val failLast = Input(Bool())
    val metadataIdle = Input(Bool())
    val lastWaiting = Output(Bool())
    val commit = Output(Bool())
    val epoch = Output(UInt(8.W))
    val bankEpoch = Output(Vec(4, UInt(8.W)))
    val readMask = Output(Vec(4, UInt(16.W)))
    val allocateMask = Output(Vec(4, UInt(16.W)))
    val metadataAllowed = Output(Vec(4, Bool()))
  })
  val partition = Module(new PrismPartition)
  partition.io.metadataIdle := io.metadataIdle
  partition.io.request <> io.request
  io.complete <> partition.io.complete
  io.epoch := partition.io.epoch
  io.commit := partition.io.commit.valid
  io.lastWaiting := false.B
  for (bank <- 0 until 4) {
    val target = Module(new PrismBankPartition)
    target.io.command <> partition.io.command(bank)
    target.io.commit := partition.io.commit
    val lastPublish = target.io.response.bits.phase === PrismPartitionPhase.publish
    val held = (bank == 3).B && lastPublish && io.holdLast
    partition.io.response(bank).valid := target.io.response.valid && !held
    partition.io.response(bank).bits := target.io.response.bits
    when((bank == 3).B && lastPublish) {
      partition.io.response(bank).bits.error := io.failLast
    }
    target.io.response.ready := partition.io.response(bank).ready && !held
    if (bank == 3) io.lastWaiting := target.io.response.valid && lastPublish
    target.io.bank := bank.U
    target.io.metadataIdle := io.metadataIdle
    target.io.pipelineEmpty := true.B
    target.io.directoryReady := true.B
    target.io.setBusy := false.B
    target.io.read.ready := true.B
    target.io.readResult.valid := RegNext(RegNext(target.io.read.fire, false.B), false.B)
    target.io.readResult.bits := 0.U.asTypeOf(target.io.readResult.bits)
    target.io.clearSelf.ready := true.B
    target.io.clearMetadata.ready := true.B
    target.io.metadataCleared := RegNext(target.io.clearMetadata.fire, false.B)
    target.io.readData.ready := true.B
    target.io.readDataResult.valid := false.B
    target.io.readDataResult.bits := 0.U.asTypeOf(target.io.readDataResult.bits)
    target.io.writeback.ready := true.B
    target.io.writebackDone.valid := false.B
    target.io.writebackDone.bits := 0.U.asTypeOf(target.io.writebackDone.bits)
    io.bankEpoch(bank) := target.io.epoch
    io.readMask(bank) := target.io.readMask
    io.allocateMask(bank) := target.io.allocateMask
    io.metadataAllowed(bank) := target.io.metadataAllowed
  }
}

class PrismPartitionTest extends AnyFlatSpec with ChiselSim {
  behavior of "PrismPartition"

  it should "keep all real bank masks frozen until the shared commit and preserve them on the final error" in {
    implicit val parameters: Parameters = Parameters.empty.alterPartial {
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
      case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48,
        clientCaches = Seq(L2Param(sets = 4, ways = 4)), enablePerf = false,
        elaboratedTopDown = false, prism = Some(PrismParams(moduleTestGeometry = true)))
    }
    for (fail <- Seq(false, true)) {
      simulate(new PrismAtomicPartitionHarness) { dut =>
        dut.io.request.valid.poke(false.B)
        dut.io.complete.ready.poke(false.B)
        dut.io.holdLast.poke(true.B)
        dut.io.failLast.poke(fail.B)
        dut.io.metadataIdle.poke(true.B)
        dut.clock.step()
        dut.io.request.bits.allocation.markovWays.poke(1.U)
        dut.io.request.bits.allocation.patWays.poke(0.U)
        dut.io.request.bits.enable.poke(true.B)
        dut.io.request.valid.poke(true.B)
        dut.io.request.ready.expect(true.B)
        dut.clock.step()
        dut.io.request.valid.poke(false.B)
        var cycles = 0
        while (!dut.io.lastWaiting.peek().litToBoolean && cycles < 1000) {
          dut.io.commit.expect(false.B)
          dut.io.epoch.expect(0.U)
          dut.io.bankEpoch.foreach(_.expect(0.U))
          dut.io.readMask.foreach(_.expect("h00ff".U))
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 1000)
        dut.clock.step(8)
        dut.io.bankEpoch.foreach(_.expect(0.U))
        dut.io.metadataAllowed.foreach(_.expect(false.B))
        dut.io.holdLast.poke(false.B)
        dut.io.commit.expect((!fail).B)
        dut.clock.step()
        dut.io.complete.valid.expect(true.B)
        dut.io.complete.bits.expect((!fail).B)
        dut.io.epoch.expect((if (fail) 0 else 1).U)
        dut.io.bankEpoch.foreach(_.expect((if (fail) 0 else 1).U))
        dut.io.readMask.foreach(_.expect((if (fail) 0x00ff else 0x7fff).U))
        dut.io.metadataAllowed.foreach(_.expect((!fail).B))
        dut.clock.step(5)
        dut.io.commit.expect(false.B)
      }
    }
  }

  it should "publish all banks atomically and ignore unrelated acknowledgements" in {
    simulate(new PrismPartition) { dut =>
      dut.io.metadataIdle.poke(true.B)
      dut.io.request.valid.poke(false.B)
      dut.io.complete.ready.poke(false.B)
      for (bank <- 0 until 4) {
        dut.io.command(bank).ready.poke(false.B)
        dut.io.response(bank).valid.poke(false.B)
      }
      dut.clock.step()
      var epoch = 0
      var currentWays = 8
      var currentPats = 0
      var currentEnabled = true
      var sequence = 0

      def transition(ways: Int, pats: Int, enabled: Boolean, error: Boolean = false,
                     errorPhase: Int = 0): Unit = {
        sequence += 1
        if (epoch == 255) {
          dut.io.metadataIdle.poke(false.B)
          dut.io.request.valid.poke(true.B)
          dut.io.request.bits.allocation.markovWays.poke(ways.U)
          dut.io.request.bits.allocation.patWays.poke(pats.U)
          dut.io.request.bits.enable.poke(enabled.B)
          for (_ <- 0 until 7) {
            dut.io.request.ready.expect(false.B)
            dut.io.command.foreach(_.valid.expect(false.B))
            dut.io.commit.valid.expect(false.B)
            dut.io.epoch.expect(255.U)
            dut.clock.step()
          }
          dut.io.metadataIdle.poke(true.B)
        }
        dut.io.request.ready.expect(true.B)
        dut.io.request.bits.allocation.markovWays.poke(ways.U)
        dut.io.request.bits.allocation.patWays.poke(pats.U)
        dut.io.request.bits.enable.poke(enabled.B)
        dut.io.request.valid.poke(true.B)
        dut.clock.step()
        dut.io.request.valid.poke(false.B)
        val changed = (ways, pats, enabled) != ((currentWays, currentPats, currentEnabled))
        if (changed) {
          for (phase <- 0 until (if (error) errorPhase + 1 else 3)) {
            for (bank <- 0 until 4) {
              dut.io.command(bank).valid.expect(true.B)
              dut.io.command(bank).bits.phase.expect(phase.U)
              dut.io.command(bank).bits.sequence.expect(sequence.U)
              dut.io.command(bank).bits.oldEpoch.expect(epoch.U)
              dut.io.command(bank).bits.epoch.expect(((epoch + 1) & 255).U)
              dut.io.command(bank).bits.allocation.markovWays.expect(ways.U)
              dut.io.command(bank).bits.allocation.patWays.expect(pats.U)
              dut.clock.step(2)
              dut.io.command(bank).ready.poke(true.B)
              dut.clock.step()
              dut.io.command(bank).ready.poke(false.B)
              dut.io.command(bank).valid.expect(false.B)
            }
            // An acknowledgement for an old generation cannot satisfy this phase.
            dut.io.response(0).valid.poke(true.B)
            dut.io.response(0).bits.phase.poke(phase.U)
            dut.io.response(0).bits.sequence.poke(sequence.U)
            dut.io.response(0).bits.epoch.poke(epoch.U)
            dut.io.response(0).bits.error.poke(false.B)
            dut.clock.step()
            dut.io.response(0).valid.poke(false.B)
            // A recycled epoch cannot authorize an acknowledgement from an older request.
            dut.io.response(0).valid.poke(true.B)
            dut.io.response(0).bits.sequence.poke((sequence - 1).U)
            dut.io.response(0).bits.epoch.poke(((epoch + 1) & 255).U)
            dut.io.commit.valid.expect(false.B)
            dut.clock.step()
            dut.io.response(0).valid.poke(false.B)
            for (bank <- (0 until 4).reverse) {
              dut.io.epoch.expect(epoch.U)
              dut.io.allocation.markovWays.expect(currentWays.U)
              dut.io.allocation.patWays.expect(currentPats.U)
              dut.io.response(bank).valid.poke(true.B)
              dut.io.response(bank).bits.phase.poke(phase.U)
              dut.io.response(bank).bits.sequence.poke(sequence.U)
              dut.io.response(bank).bits.epoch.poke(((epoch + 1) & 255).U)
              dut.io.response(bank).bits.error.poke((error && phase == errorPhase && bank == 0).B)
              dut.io.commit.valid.expect((phase == 2 && bank == 0 && !error).B)
              dut.clock.step()
              dut.io.response(bank).valid.poke(false.B)
            }
          }
        }
        if (changed && !error) {
          epoch = (epoch + 1) & 255
          currentWays = ways
          currentPats = pats
          currentEnabled = enabled
        }
        dut.io.complete.valid.expect(true.B)
        dut.io.complete.bits.expect((!error).B)
        dut.io.epoch.expect(epoch.U)
        dut.io.enabled.expect(currentEnabled.B)
        dut.clock.step(3)
        dut.io.complete.valid.expect(true.B)
        dut.io.complete.ready.poke(true.B)
        dut.clock.step()
        dut.io.complete.ready.poke(false.B)
      }

      transition(8, 0, true)
      for (ways <- Seq(1, 8); pats <- 0 to 2) transition(ways, pats, true)
      transition(1, 0, false)
      transition(8, 0, true)
      transition(1, 2, true, error = true)
      transition(1, 2, true, error = true, errorPhase = 2)
      for (index <- 0 until 270) transition(if (index % 2 == 0) 1 else 8, 0, true)
      assert(sequence > 256 && epoch < 255)
      println(s"PRISM partition epoch wrap PASS requests=$sequence epoch=$epoch")
    }
  }

  it should "commit the 255-to-zero epoch rollover atomically in all four real bank controllers" in {
    implicit val parameters: Parameters = Parameters.empty.alterPartial {
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
      case OpenLLCParamKey => OpenLLCParam(ways = 16, sets = 8, banks = 4, fullAddressBits = 48,
        clientCaches = Seq(L2Param(sets = 4, ways = 4)), enablePerf = false,
        elaboratedTopDown = false, prism = Some(PrismParams(moduleTestGeometry = true)))
    }
    simulate(new PrismAtomicPartitionHarness) { dut =>
      dut.io.request.valid.poke(false.B)
      dut.io.complete.ready.poke(false.B)
      dut.io.holdLast.poke(false.B)
      dut.io.failLast.poke(false.B)
      dut.io.metadataIdle.poke(true.B)
      dut.io.request.bits.enable.poke(true.B)
      dut.io.request.bits.allocation.patWays.poke(0.U)
      dut.clock.step()
      var epoch = 0
      var mask = 0x00ff
      for (change <- 1 to 260) {
        val ways = if (change % 2 == 1) 1 else 8
        val nextMask = if (ways == 1) 0x7fff else 0x00ff
        dut.io.request.bits.allocation.markovWays.poke(ways.U)
        dut.io.request.valid.poke(true.B)
        if (epoch == 255) {
          dut.io.metadataIdle.poke(false.B)
          for (_ <- 0 until 7) {
            dut.io.request.ready.expect(false.B)
            dut.io.commit.expect(false.B)
            dut.io.epoch.expect(255.U)
            dut.io.bankEpoch.foreach(_.expect(255.U))
            dut.io.readMask.foreach(_.expect(mask.U))
            dut.clock.step()
          }
          dut.io.metadataIdle.poke(true.B)
        }
        dut.io.request.ready.expect(true.B)
        dut.io.holdLast.poke(true.B)
        dut.clock.step()
        dut.io.request.valid.poke(false.B)
        var waited = 0
        while (!dut.io.lastWaiting.peek().litToBoolean && waited < 1000) {
          dut.io.commit.expect(false.B)
          dut.io.epoch.expect(epoch.U)
          dut.io.bankEpoch.foreach(_.expect(epoch.U))
          dut.clock.step()
          waited += 1
        }
        assert(waited < 1000, s"partition change $change made no progress")
        dut.io.readMask.foreach(_.expect(mask.U))
        dut.io.metadataAllowed.foreach(_.expect(false.B))
        dut.clock.step(3)
        dut.io.bankEpoch.foreach(_.expect(epoch.U))
        dut.io.holdLast.poke(false.B)
        dut.io.commit.expect(true.B)
        dut.clock.step()
        epoch = (epoch + 1) & 255
        mask = nextMask
        dut.io.epoch.expect(epoch.U)
        dut.io.bankEpoch.foreach(_.expect(epoch.U))
        dut.io.readMask.foreach(_.expect(mask.U))
        dut.io.allocateMask.foreach(_.expect(mask.U))
        dut.io.metadataAllowed.foreach(_.expect(true.B))
        dut.io.complete.valid.expect(true.B)
        dut.io.complete.bits.expect(true.B)
        dut.clock.step(2)
        dut.io.commit.expect(false.B)
        dut.io.complete.ready.poke(true.B)
        dut.clock.step()
        dut.io.complete.ready.poke(false.B)
      }
      assert(epoch == 4)
      println("PRISM four-bank epoch wrap PASS changes=260 epoch=4")
    }
  }

  it should "choose only ordinary data ways for all six metadata allocations" in {
    simulate(new PrismWaysHarness) { dut =>
      val random = new scala.util.Random(0x505249534dL)
      for (enabled <- Seq(true, false); ways <- Seq(1, 8); pats <- 0 to 2) {
        val metadata = (if (ways == 8) 0xff00 else 0x8000) |
          (if (pats == 2) 0xc0 else if (pats == 1) 0x80 else 0)
        val mask = if (enabled) 0xffff ^ metadata else 0xffff
        dut.io.enabled.poke(enabled.B)
        dut.io.ways.markovWays.poke(ways.U)
        dut.io.ways.patWays.poke(pats.U)
        dut.io.mask.expect(mask.U)
        for (state <- Seq(0, 0x7fff) ++ Seq.fill(128)(random.nextInt(32768))) {
          dut.io.state.poke(state.U)
          val victim = dut.io.victim.peek().litValue.toInt
          assert((mask & (1 << victim)) != 0, s"state=$state mask=$mask victim=$victim")
        }
      }
    }
  }
}
