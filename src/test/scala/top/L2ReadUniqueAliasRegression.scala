package top

import chisel3._
import chisel3.util._
import chisel3.simulator.{ChiselSim, HasSimulator}
import chisel3.util.experimental.BoringUtils
import oceanus.l2._
import oceanus.compactchi._
import oceanus.chi._
import org.chipsalliance.cde.config._
import utility._
import xscache.oceanus.compactchi.{CCHIParameters, CCHIParametersKey}

/** Exercise the real TSHR/REQ/SA merge, supplying only external interfaces.
  * A directory hit initially tracks alias 2. A ReadUnique for alias 3 gets
  * consecutive dirty snoop beats, including the first-issue/SA-clear collision.
  */
class ReadUniqueAliasHarness(implicit val p: Parameters) extends Module with HasL2Params {
  val io = IO(new Bundle {
    val start = Input(Bool())
    val dataReady = Input(Bool())
    val snpData = Flipped(Valid(new FlitUpDAT))
    val ack = Flipped(Valid(new FlitUpRSP))
    val snp = Decoupled(new FlitSNP)
    val data = Decoupled(new FlitDnDAT)
    val first = Output(Bool())
    val clear = Output(Bool())
    val clients = Output(UInt(1.W))
    val alias = Output(UInt(2.W))
    val commit = Output(Bool())
    val commitClients = Output(UInt(1.W))
    val commitAlias = Output(UInt(2.W))
    val valid = Output(Bool())
  })
  val t = Module(new L2TSHR(1, 0))
  t.io.consts := 0.U.asTypeOf(t.io.consts)
  t.io.consts.pfSrcID := 1.U
  t.io.fromAlloc := 0.U.asTypeOf(t.io.fromAlloc)
  t.io.fromAlloc.alloc.REQ := io.start
  t.io.fromAlloc.paddr := "h846312c0".U
  t.io.UpRXREQ := 0.U.asTypeOf(t.io.UpRXREQ)
  t.io.UpRXREQ.Opcode := CCHIOpcode.ReadUnique.U
  t.io.UpRXREQ.Addr := "h846312c0".U
  t.io.UpRXREQ.TagAlias := 3.U
  t.io.UpRXREQ.ExpCompData := true.B
  t.io.UpRXREQ.Size := 6.U
  t.io.UpRXREQ.MemAttr := 15.U
  t.io.UpRXEVT := 0.U.asTypeOf(t.io.UpRXEVT)
  t.io.UpRXEVB := 0.U.asTypeOf(t.io.UpRXEVB)
  t.io.DnRXSNP := 0.U.asTypeOf(t.io.DnRXSNP)
  t.io.UpRXRSP <> io.ack
  t.io.UpRXDAT <> io.snpData
  t.io.UpTXSNP <> io.snp
  t.io.UpTXDAT <> io.data
  t.io.UpTXDAT.ready := io.dataReady
  t.io.UpTXRSP.ready := true.B
  t.io.UpTXEVB.ready := true.B
  t.io.DnTXREQ.ready := true.B
  t.io.DnTXRSP.ready := true.B
  t.io.DnTXDAT.ready := true.B
  t.io.DnRXRSP := 0.U.asTypeOf(t.io.DnRXRSP)
  t.io.DnRXDAT := 0.U.asTypeOf(t.io.DnRXDAT)
  t.io.fromClientTableREQ(0) := true.B
  t.io.fromClientTableEVT(0) := true.B
  t.io.fromPCreditPool := false.B
  t.io.self_unlock_dir := false.B
  t.io.self_unlock_dir_tshrId := 0.U
  t.io.self_unlock_ds := false.B
  t.io.self_unlock_dir_ack := false.B
  // Interface-level directory and data-storage responders; no internal forcing.
  t.io.fromDir := 0.U.asTypeOf(t.io.fromDir)
  t.io.fromDir.DirRdArbComp := t.io.toDir.DirRd
  t.io.fromDir.DirRdResp := RegNext(RegNext(t.io.toDir.DirRd, false.B), false.B)
  t.io.fromDir.DirWbArbComp := t.io.toDir.DirWb
  t.io.fromDir.DirRelArbComp := t.io.toDir.DirRel
  t.io.fromDir.META.hit := true.B
  t.io.fromDir.META.state := L2Directory.MetaState.UU
  t.io.fromDir.META.clients(0) := true.B
  t.io.fromDir.META.alias := 2.U
  t.io.fromDir.META.way := 5.U
  t.io.fromDS := 0.U.asTypeOf(t.io.fromDS)
  t.io.fromDS.DSBufAheadRdArbComp := t.io.toDS.DSBufAheadRd
  t.io.fromDS.DSBufAheadRdResp := RegNext(RegNext(t.io.toDS.DSBufAheadRd, false.B), false.B)
  t.io.fromDS.DSBufRdArbComp := t.io.toDS.DSBufRd
  t.io.fromDS.DSBufRdResp := RegNext(RegNext(t.io.toDS.DSBufRd, false.B), false.B)
  t.io.fromDS.DSBufWbArbComp := t.io.toDS.DSBufWb
  t.io.fromDS.DSBufWbComp := RegNext(t.io.toDS.DSBufWb, false.B)
  t.io.fromDS.WAY := 5.U
  io.first := BoringUtils.bore(t.vPipeREQ.issue_up_rd_compdata_first)
  io.clear := BoringUtils.bore(t.snoopAgent.clear_client_en)
  io.clients := BoringUtils.bore(t.dirResult.clients).asUInt
  io.alias := BoringUtils.bore(t.dirResult.alias)
  io.commit := t.io.toDir.DirWb
  io.commitClients := t.io.toDir.META.clients.asUInt
  io.commitAlias := t.io.toDir.META.alias
  io.valid := t.io.valid
  XSLog.collect(0.U(64.W), false.B, false.B, false.B)
}

object L2ReadUniqueAliasRegression extends App with ChiselSim {
  val params = new Config((_, _, _) => {
    case L2ParamsKey => L2Params(mshrSize = 24, ways = 8, sets = 1024, replacement = "drrip")
    case CHIParametersKey => CHIParameters(issue = EnumCHIIssue.E, nodeIdWidth = 11, reqAddrWidth = 48, dataWidth = 256)
    case CCHIParametersKey => CCHIParameters()
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.VERBOSE, 0)
  })
  implicit val simulator: HasSimulator = HasSimulator.default
  for (gap <- Seq(0, 4); backpressure <- Seq(0, 6)) {
    simulate(new ReadUniqueAliasHarness()(params)) { dut =>
      def flag(x: Bool) = x.peek().litToBoolean
      dut.io.start.poke(false.B); dut.io.dataReady.poke(false.B)
      dut.io.snp.ready.poke(true.B); dut.io.data.ready.poke(false.B)
      dut.io.snpData.valid.poke(false.B); dut.io.snpData.bits.poke(0.U.asTypeOf(dut.io.snpData.bits))
      dut.io.ack.valid.poke(false.B); dut.io.ack.bits.poke(0.U.asTypeOf(dut.io.ack.bits))
      dut.reset.poke(true.B); dut.clock.step(5); dut.reset.poke(false.B)
      dut.io.start.poke(true.B); dut.clock.step(); dut.io.start.poke(false.B)
      var cycle = 0
      def tick(): Unit = { dut.clock.step(); cycle += 1; assert(cycle < 200, "alias handoff watchdog") }
      while (!flag(dut.io.snp.valid)) tick()
      assert(dut.io.snp.bits.alias.peek().litValue == 2, "invalidate must address the old alias")
      assert(dut.io.snp.bits.Opcode.peek().litValue == CCHIOpcode.SnpToInvalid.opcode)
      val txn = dut.io.snp.bits.TxnID.peek().litValue
      tick(); dut.io.snpData.valid.poke(true.B)
      dut.io.snpData.bits.TxnID.poke(txn.U)
      dut.io.snpData.bits.Opcode.poke(CCHIOpcode.SnpRespData.U)
      dut.io.snpData.bits.Resp.poke(4.U) // I + PassDirty
      dut.io.snpData.bits.BE.poke("hffffffff".U)
      dut.io.snpData.bits.DataID.poke(0.U); dut.io.snpData.bits.Data.poke(11.U); tick()
      dut.io.snpData.valid.poke(false.B)
      if (gap == 0) {
        dut.io.snpData.valid.poke(true.B)
        dut.io.snpData.bits.DataID.poke(1.U); dut.io.snpData.bits.Data.poke(22.U)
        assert(flag(dut.io.first) && flag(dut.io.clear), "must cover first issue simultaneous with SA clearing")
        assert(dut.io.clients.peek().litValue == 1, "collision must still read old presence")
      } else {
        assert(flag(dut.io.first) && !flag(dut.io.clear), "must also cover first issue before the old copy is cleared")
        for (_ <- 0 until gap) tick()
        dut.io.snpData.valid.poke(true.B)
        dut.io.snpData.bits.DataID.poke(1.U); dut.io.snpData.bits.Data.poke(22.U)
        assert(!flag(dut.io.first) && flag(dut.io.clear), "late second beat must close the SA after the first-issue window")
      }
      tick(); dut.io.snpData.valid.poke(false.B)
      for (_ <- 0 until backpressure) tick()
      dut.io.dataReady.poke(true.B)
      var beats = 0; var committed = false; var ackPending = false
      while (flag(dut.io.valid)) {
        dut.io.ack.valid.poke(ackPending.B); ackPending = false
        if (flag(dut.io.data.valid)) {
          assert(dut.io.data.bits.Resp.peek().litValue == 2, "ReadUnique must retain UC response")
          assert(dut.io.data.bits.Data.peek().litValue == (if (beats == 0) 11 else 22), "dirty snoop data must be preserved")
          dut.io.ack.bits.TxnID.poke(dut.io.data.bits.DBID.peek().litValue.U)
          dut.io.ack.bits.Opcode.poke(CCHIOpcode.CompAck.U)
          beats += 1; if (beats == 2) ackPending = true
        }
        if (flag(dut.io.commit)) {
          assert(dut.io.commitClients.peek().litValue == 1, "committed directory must track the new copy")
          assert(dut.io.commitAlias.peek().litValue == 3, "committed directory must track the new alias")
          committed = true
        }
        tick()
        if (beats > 0 && flag(dut.io.valid)) {
          assert(dut.io.clients.peek().litValue == 1, "returned coherent copy must be recorded after old-alias invalidation")
          assert(dut.io.alias.peek().litValue == 3, "returned coherent copy must record the new alias")
        }
      }
      assert(beats == 2 && committed, "handoff must return and commit, including with output backpressure")
      println(s"READUNIQUE_ALIAS_PASS gap=$gap backpressure=$backpressure cycles=$cycle")
    }
  }
}
