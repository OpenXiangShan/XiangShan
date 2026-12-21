package xiangshan.mem.prefetch

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ArgParser
import xiangshan.{XSCoreParamsKey, XSTileKey}
import xiangshan.mem.prefetch.temporal._

class LldpTpPipelineTest extends AnyFlatSpec with ChiselSim {
  behavior of "LLDP and TP pipeline integration"

  it should "preserve demand metadata and query order when interleaving hints and sampled hits" in {
    simulate(new TPEngine(42, 2, 48, samplerSets = 4, samplerWays = 2, recorderSets = 4, confWays = 2,
      metaSets = 4, metaWays = 2, compactSlots = 8, fullSlots = 4, cooperation = true)) { dut =>
      val io = dut.io
      val peek = io.peek.get
      val demand = io.load.bits.joint.get
      val response = io.result.get
      io.flush.poke(false.B)
      io.jointEnable.poke(true.B)
      io.dependenceFromLLDP.valid.poke(false.B)
      io.feedbackFromL1.valid.poke(false.B)
      io.generationWrap.ready.poke(true.B)
      io.candidate.ready.poke(true.B)
      io.load.bits.pc.poke(16.U)
      io.load.bits.kind.poke(0.U)
      io.load.bits.target.alias.poke(1.U)
      demand.miss.poke(false.B)
      demand.fieldValid.poke(true.B)
      demand.field.poke(128.U)
      demand.tpData.valid.poke(true.B)
      peek.bits.pc.poke(32.U)
      peek.bits.resident.poke(true.B)
      val expected = scala.collection.mutable.Queue.empty[(Boolean, Int)]
      var loads = 0
      var hints = 0
      var sampled = 0
      var skipped = 0
      for (_ <- 0 until 144) {
        // Demand training and metadata queries continue during TP backoff.
        io.pause.poke((loads < 4).B)
        io.load.valid.poke((loads < 16).B)
        io.load.bits.target.line.poke((loads + 100).U)
        demand.tpData.bits.poke((loads + 200).U)
        peek.valid.poke((hints < 12).B)
        peek.bits.line.poke((hints + 300).U)
        if (response.valid.peek().litToBoolean) {
          assert(expected.nonEmpty)
          val (isHint, line) = expected.dequeue()
          response.bits.peek.expect(isHint.B)
          response.bits.line.expect(line.U)
          response.bits.pc.expect((if (isHint) 32 else 16).U)
          response.bits.hit.expect(false.B)
          response.bits.length.expect(0.U)
          response.bits.tpData.valid.expect((!isHint).B)
          response.bits.resident.expect(isHint.B)
          if (!isHint) response.bits.tpData.bits.expect((line + 100).U)
        }
        if (loads < 16 && io.load.ready.peek().litToBoolean) {
          expected.enqueue((false, loads + 100))
          loads += 1
        }
        if (hints < 12 && peek.ready.peek().litToBoolean) {
          expected.enqueue((true, hints + 300))
          hints += 1
        }
        if (io.roleless.sampled.peek().litToBoolean) sampled += 1
        if (io.roleless.skipped.peek().litToBoolean) skipped += 1
        io.candidate.valid.expect(false.B)
        dut.clock.step()
      }
      assert(loads == 16 && hints == 12 && expected.isEmpty)
      assert(sampled == 2 && skipped == 14)
      peek.valid.poke(true.B)
      peek.ready.expect(true.B)
      dut.clock.step()
      peek.valid.poke(false.B)
      io.flush.poke(true.B)
      dut.clock.step()
      io.flush.poke(false.B)
      for (_ <- 0 until 16) {
        response.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "identify a pure TP fill until eviction without charging cooperative requests to native TP" in {
    val base = ArgParser.parse(Array("--config", "DefaultConfig", "--disable-perf"))._1
    val core = base(XSTileKey).head
    implicit val config: Parameters = base.alterPartial {
      case XSCoreParamsKey => core.copy(dcacheParametersOpt =
        core.dcacheParametersOpt.map(_.copy(nSets = 64, nWays = 2)))
    }
    simulate(new TPL1Feedback) { dut =>
      val io = dut.io
      io.clear.poke(false.B)
      io.alloc.foreach(_.valid.poke(false.B))
      io.sent.foreach(_.valid.poke(false.B))
      io.loads.foreach(_.valid.poke(false.B))
      io.loadMiss.foreach(_.valid.poke(false.B))
      io.storeHit.valid.poke(false.B)
      io.invalidate.valid.poke(false.B)
      io.feedback.ready.poke(true.B)
      val addr = "h80000000".U
      val load = io.loads(0)
      val send = io.sent(0)
      val resident = io.tpResident.get(0)
      io.result.bits.mshr.poke(1.U)
      io.result.bits.paddr.poke(addr)
      io.result.bits.vaddr.poke(addr)
      io.result.bits.cooperative.get.poke(true.B)
      io.result.bits.allocated.poke(true.B)
      io.result.bits.merged.poke(false.B)
      io.result.bits.cacheHit.poke(false.B)
      io.result.bits.mshrDuplicate.poke(false.B)
      io.alloc(0).bits.poke(1.U)
      send.bits.mshr.poke(1.U)
      send.bits.paddr.poke(addr)
      io.refill.bits.poke(1.U)
      io.install.bits.paddr.poke(addr)
      io.install.bits.vaddr.poke(addr)
      io.install.bits.way.poke(1.U)
      load.bits.hit.poke(true.B)
      load.bits.paddr.poke(addr)
      load.bits.vaddr.poke(addr)
      load.bits.way.poke(1.U)
      io.invalidate.bits.idx.poke(0.U)
      io.invalidate.bits.way.poke(1.U)
      for (pure <- Seq(true, false)) {
        io.result.valid.poke(true.B)
        io.alloc(0).valid.poke(true.B)
        send.valid.poke(true.B)
        io.refill.valid.poke(false.B)
        io.install.valid.poke(false.B)
        io.prefetchOnly.get.poke(pure.B)
        dut.clock.step()
        io.result.valid.poke(false.B)
        io.alloc(0).valid.poke(false.B)
        send.valid.poke(false.B)
        io.refill.valid.poke(true.B)
        io.install.valid.poke(true.B)
        io.feedback.valid.expect(false.B)
        dut.clock.step()
        io.refill.valid.poke(false.B)
        io.install.valid.poke(false.B)
        load.valid.poke(true.B)
        for (_ <- 0 until 3) {
          resident.expect(pure.B)
          io.feedback.valid.expect(false.B)
          dut.clock.step()
        }
        io.invalidate.valid.poke(true.B)
        dut.clock.step()
        io.invalidate.valid.poke(false.B)
        resident.expect(false.B)
        io.feedback.valid.expect(false.B)
        load.valid.poke(false.B)
      }
    }
  }
}
