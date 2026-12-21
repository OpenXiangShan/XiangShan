package xiangshan.mem.prefetch

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import xiangshan.mem.prefetch.temporal._

private class TPConfidenceIndexHarness extends Module {
  val io = IO(new Bundle {
    val pc = Input(UInt(48.W))
    val probe = Input(UInt(48.W))
    val charge = Input(Bool())
    val reward = Input(Bool())
    val set = Output(UInt(TPConfidence.confIndexBits.W))
    val scores = Output(Vec(TPConfidence.lookupPorts, UInt(TPPolicy.scoreBits.W)))
  })
  private val table = Module(new TPConfidence(ways = 4))
  private val hash = TPAddress.hashPC(io.pc)
  io.set := TPConfidence.confSet(hash)
  table.io.lookupPCFromEngine(0) := hash
  table.io.lookupPCFromEngine(1) := TPAddress.hashPC(io.probe)
  io.scores := VecInit(table.io.lookupToEngine.map(_.issue))

  // Allocate and charge a group in the same cycle, in TPEngine port order.
  private val updates = table.io.updateFromEngine
  updates.foreach { update =>
    update.valid := false.B
    update.bits := 0.U.asTypeOf(update.bits)
    update.bits.pc := hash
  }
  updates(0).valid := io.charge
  updates(0).bits.op := TPConfOp.Mark
  updates(0).bits.roles := TPPolicy.producerRole.U
  updates(4).valid := io.charge
  updates(4).bits.op := TPConfOp.Issued
  updates(4).bits.issued := TPPolicy.issueCostDivisor.U
  updates(5).valid := io.reward
  updates(5).bits.op := TPConfOp.Feedback
  updates(5).bits.legacyUseful := true.B
}

class TPConfidenceIndexTest extends AnyFlatSpec with ChiselSim {
  "TP confidence" should "retain the seven GAP PBFS load histories and isolate feedback by set and tag" in {
    simulate(new TPConfidenceIndexHarness) { dut =>
      val io = dut.io
      // All seven loads used to map to set 10 of the four-way table.
      val pbfs = Seq(0x12ec0 -> 46, 0x12ec8 -> 42, 0x12ed4 -> 36, 0x12ee2 -> 63,
        0x12ee4 -> 60, 0x12ee6 -> 61, 0x12ef8 -> 50)
      // With respect to 0x12ec0 these share the set and the tag, respectively.
      val cases = pbfs ++ Seq(0x12f4e -> 46, 0x26c8 -> 26)
      val first = pbfs.head._1
      val charged = (TPPolicy.initialScore - 1).U
      io.probe.poke(first.U)
      io.reward.poke(false.B)
      io.charge.poke(true.B)
      for ((pc, set) <- cases) {
        io.pc.poke(pc.U)
        io.set.expect(set.U)
        io.scores(0).expect(TPPolicy.initialScore.U)
        dut.clock.step()
        io.scores(0).expect(charged)
        io.scores(1).expect(charged)
      }
      io.charge.poke(false.B)
      io.pc.poke(first.U)
      io.reward.poke(true.B)
      dut.clock.step()
      io.reward.poke(false.B)
      io.scores(0).expect(TPPolicy.initialScore.U)
      for ((pc, _) <- cases.tail) {
        io.probe.poke(pc.U)
        io.scores(1).expect(charged)
      }
    }
  }
}
