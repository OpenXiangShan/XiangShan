package xiangshan.mem.prefetch

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import top.ArgParser
import xiangshan.XSTileKey
import xiangshan.mem.prefetch.lldp._
import xiangshan.mem.prefetch.temporal._

class LldpTpInterfacesTest extends AnyFlatSpec with ChiselSim {
  behavior of "LLDP and TP interfaces"

  it should "allow disabling cooperation without removing either prefetcher" in {
    val params = ArgParser.parse(Array("--l1d-disable-lldp-tp-cooperation", "--config", "DefaultConfig"))._1
    val tile = params(XSTileKey).head
    assert(!tile.EnableL1Cooperation)
    assert(tile.prefetcher.exists(_.isInstanceOf[L1LLDPParams]))
    assert(tile.prefetcher.exists(_.isInstanceOf[L1TPParams]))
  }

  it should "peek a complete TP payload without changing its replacement priority" in {
    // SramProto caches Chisel Definitions by physical shape across elaborations.
    // Use distinct depths from the engine test, with all three keys in one set.
    simulate(new TPMeta(42, 2, sets = 16, ways = 2, compactSlots = 32, fullSlots = 16)) { dut =>
      val req = dut.io.requestFromEngine
      val resp = dut.io.responseToEngine
      dut.io.generationWrapToEngine.ready.poke(true.B)
      resp.ready.poke(true.B)
      req.valid.poke(false.B)
      req.bits.record.pc.poke(17.U)
      req.bits.record.roles.poke(1.U)
      req.bits.record.kind.poke(0.U)
      req.bits.record.length.poke(12.U)
      req.bits.allowReplay.poke(true.B)
      req.bits.installConfidence.poke(TPInstallConfidence.Normal)
      dut.clock.step(2)
      def waitFor(signal: Bool): Unit = {
        var remaining = 24
        while (!signal.peek().litToBoolean && remaining > 0) {
          dut.clock.step()
          remaining -= 1
        }
        signal.expect(true.B)
      }
      def access(op: TPMetaOp.Type, trigger: Int, hit: Boolean): Unit = {
        req.bits.op.poke(op)
        req.bits.record.trigger.poke(trigger.U)
        for ((t, i) <- req.bits.record.targets.zipWithIndex) {
          t.line.poke((trigger + i + 1).U)
          t.alias.poke((i % 4).U)
        }
        req.valid.poke(true.B)
        waitFor(req.ready)
        dut.clock.step()
        req.valid.poke(false.B)
        waitFor(resp.valid)
        resp.bits.hit.expect(hit.B)
        resp.bits.success.expect((hit || op == TPMetaOp.Install).B)
        if (hit) {
          resp.bits.record.trigger.expect(trigger.U)
          resp.bits.record.length.expect(12.U)
          resp.bits.record.targets(7).line.expect((trigger + 8).U)
          resp.bits.record.targets(7).alias.expect(3.U)
        }
        dut.clock.step()
      }
      access(TPMetaOp.Install, 100, hit = false)
      access(TPMetaOp.Install, 116, hit = false)
      access(TPMetaOp.Peek, 100, hit = true)
      access(TPMetaOp.Install, 132, hit = false)
      access(TPMetaOp.Peek, 100, hit = false)
      access(TPMetaOp.Query, 116, hit = true)
    }
  }

  it should "replay a signed field with the consumer descriptor and retire stale rules" in {
    simulate(new LLDPTable(32, cooperationLineBits = 42)) { dut =>
      val io = dut.io
      val joint = io.cooperation.get
      io.flush.poke(false.B)
      io.pendingBase.valid.poke(false.B)
      io.dependenceToTP.ready.poke(true.B)
      io.candidate.ready.poke(true.B)
      io.lookup.valid.poke(false.B)
      io.returned.valid.poke(false.B)
      joint.grant.valid.poke(true.B)
      joint.grant.bits.poke(43.U)
      val dep = io.train.bits.dependence
      dep.base.valid.poke(false.B)
      dep.producer.poke(16.U)
      dep.consumer.poke(32.U)
      dep.consumerType.floating.poke(false.B)
      dep.consumerType.sext.poke(false.B)
      dep.consumerType.size.poke(3.U)
      dep.descriptor.length.poke(1.U)
      dep.descriptor.displacement.poke(16.S)
      for (step <- dep.descriptor.steps) {
        step.op.poke(LLDPReplayOp.Add)
        step.immediate.poke(0.S)
        step.word.poke(false.B)
      }
      io.train.valid.poke(true.B)
      dut.clock.step(3)
      io.train.valid.poke(false.B)
      dut.clock.step()
      joint.relations(0).valid.expect(true.B)
      joint.relations(0).bits.current.expect(true.B)
      val returned = io.returned.bits
      returned.hint.row.poke(0.U)
      returned.hint.source.poke(LLDPValueSource.Chain)
      returned.hint.dataType.size.poke(0.U)
      returned.hint.dataType.sext.poke(true.B)
      returned.hint.dataType.floating.poke(false.B)
      returned.hint.offset.poke(2.U)
      returned.bytes.poke("h12fc".U)
      returned.fieldLane.get.valid.poke(true.B)
      returned.fieldLane.get.bits.poke(false.B)
      io.returned.valid.poke(true.B)
      io.returned.ready.expect(true.B)
      joint.bind.valid.expect(true.B)
      joint.bind.bits.training.expect(false.B)
      joint.bind.bits.field.expect(258.U)
      dut.clock.step()
      io.returned.valid.poke(false.B)
      dut.clock.step(2)
      io.candidate.valid.expect(true.B)
      io.candidate.bits.vaddr.expect(12.U)
      io.candidate.bits.source.expect(LLDPValueSource.Chain)
      io.candidate.bits.consumer.expect(32.U)
      io.candidate.bits.coopOwner.get.valid.expect(true.B)
      io.candidate.bits.coopOwner.get.bits.expect(43.U)
      dut.clock.step()
      joint.grant.valid.poke(false.B)
      io.returned.valid.poke(true.B)
      dut.clock.step()
      io.returned.valid.poke(false.B)
      dut.clock.step(2)
      io.candidate.valid.expect(false.B)
      dep.descriptor.displacement.poke(24.S)
      io.train.valid.poke(true.B)
      dut.clock.step()
      io.train.valid.poke(false.B)
      joint.invalidate.valid.expect(true.B)
      joint.invalidate.bits.expect(0.U)
      joint.relations(0).valid.expect(false.B)
      joint.grant.valid.poke(true.B)
      io.returned.valid.poke(true.B)
      joint.bind.valid.expect(false.B)
      dut.clock.step()
      io.returned.valid.poke(false.B)
      dut.clock.step(2)
      io.candidate.valid.expect(false.B)
    }
  }
}
