package xiangshan.frontend.bpu.tage

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util.Valid
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import xiangshan.{XSCoreParameters, XSCoreParamsKey}
import xiangshan.frontend.PcInit
import xiangshan.frontend.bpu.{BranchAttribute, Prediction}

private class StandaloneTageHarness(implicit p: Parameters) extends TageModule with StandaloneTage {
  val resp = IO(Input(Vec(NumTables, new TableReadResp()(p, TableInfos.head))))
  val mbtb = IO(Input(Vec(2, Valid(new Prediction))))
  val out  = IO(Output(new StandaloneTageResult))
  val diffs = VecInit(resp.map(table => VecInit(table.entries.map(_.tag ^ 0x123.U))))
  out := observeTage(PcInit(0x1000.U(VAddrBits.W)), diffs, resp, mbtb)
}

class StandaloneTageTest extends AnyFlatSpec with ChiselSim {
  it should "select providers before taken positions and observe only valid MBTB results" in {
    implicit val p: Parameters = (new DefaultConfig).alterPartial {
      case XSCoreParamsKey => XSCoreParameters()
    }
    simulate(new StandaloneTageHarness) { dut =>
      def entry(table: Int, way: Int, pos: Int, ctr: Int): Unit = {
        val e = dut.resp(table).entries(way)
        e.valid.poke(true.B)
        e.tag.poke((0x123 ^ pos).U)
        e.takenCtr.value.poke(ctr.U)
        dut.resp(table).usefulCtrs(way).value.poke(2.U)
      }
      dut.resp.foreach(_.entries.foreach(_.valid.poke(false.B)))
      dut.mbtb.foreach(_.valid.poke(false.B))
      val out = dut.out
      entry(0, 0, 0x100, 7) // upper tag mismatch
      out.hasHit.expect(false.B)
      out.firstTakenValid.expect(false.B)

      entry(7, 0, 2, 3)
      entry(1, 0, 2, 7)
      out.hasHit.expect(true.B)
      out.firstTakenValid.expect(false.B)
      out.samePosHitCount.expect(0.U)

      entry(7, 1, 8, 7)
      entry(6, 0, 5, 6)
      entry(6, 1, 5, 2)
      entry(3, 1, 5, 2)
      out.hitEntryCount.expect(6.U)
      out.uniquePosCount.expect(3.U)
      out.takenPosCount.expect(2.U)
      out.firstTakenValid.expect(true.B)
      out.firstTakenPos.expect(5.U)
      out.providerTableIdx.expect(6.U)
      out.providerWayIdx.expect(0.U)
      out.providerTakenCtr.value.expect(6.U)
      out.providerUsefulCtr.value.expect(2.U)
      out.samePosHitCount.expect(2.U)
      out.samePosTakenCount.expect(1.U)

      dut.mbtb(0).valid.poke(true.B)
      dut.mbtb(0).bits.cfiPosition.poke(8.U)
      dut.mbtb(1).bits.cfiPosition.poke(5.U)
      out.mbtbHit.expect(false.B)
      dut.mbtb(1).bits.attribute.branchType.poke(BranchAttribute.BranchType.Conditional)
      dut.mbtb(1).bits.taken.poke(false.B)
      dut.mbtb(1).valid.poke(true.B)
      out.mbtbHit.expect(true.B)
      out.mbtbIsCond.expect(true.B)
      out.mbtbTaken.expect(false.B)
      dut.mbtb(1).bits.taken.poke(true.B)
      out.mbtbTaken.expect(true.B)
      out.firstTakenPos.expect(5.U)
    }
  }
}
