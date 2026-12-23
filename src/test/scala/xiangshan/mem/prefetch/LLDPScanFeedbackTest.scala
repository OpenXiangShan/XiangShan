package xiangshan.mem.prefetch

import chisel3._
import chisel3.experimental.UnlocatableSourceInfo
import chisel3.simulator.scalatest.ChiselSim
import freechips.rocketchip.diplomacy.{AddressSet, IdRange, TransferSizes}
import freechips.rocketchip.tilelink._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ArgParser
import utility.MemReqSource
import xiangshan.XSTileKey
import xscache.common.BankBitsKey
import xscache.coupledL2.{EdgeInKey, EdgeOutKey, L2ParamKey, RequestBuffer, TopDownMonitor}
import xscache.coupledL2.prefetch.PfSource

// Expose the actual event pulses that drive the L2 performance counters.
private class ScanMonitor(implicit p: Parameters) extends TopDownMonitor {
  val sent = IO(Output(Bool()))
  val hit = IO(Output(Bool()))
  val merged = IO(Output(Bool()))
  val l1Hit = IO(Output(Bool()))
  private val index = pfTypes.indexWhere(_._1 == "LLDPScan")
  sent := l2pfSentVec(index).head
  hit := l2hitPfInCacheVec(index).head
  merged := l2hitPfInMSHRVec(index).head
  l1Hit := scanHitByL1Prefetch.head
}

private class ScanFeedbackHarness(implicit p: Parameters) extends Module {
  val io = IO(new Bundle {
    val source = Input(UInt(MemReqSource.reqSourceBits.W))
    val requester = Input(UInt(MemReqSource.reqSourceBits.W))
    val alreadyMerged = Input(Bool())
    val sent = Output(Bool())
    val hit = Output(Bool())
    val merged = Output(Bool())
    val l1Hit = Output(Bool())
  })
  val buf = Module(new RequestBuffer).io
  buf.in.valid := true.B
  buf.in.bits := 0.U.asTypeOf(buf.in.bits)
  buf.in.bits.channel := 1.U
  buf.in.bits.opcode := TLMessages.AcquireBlock
  buf.in.bits.reqSource := io.requester
  buf.out.ready := true.B
  buf.mainPipeBlock := 0.U.asTypeOf(buf.mainPipeBlock)
  buf.taskFromArb_s2 := 0.U.asTypeOf(buf.taskFromArb_s2)
  buf.pipeStatusVec := 0.U.asTypeOf(buf.pipeStatusVec)
  buf.s1Entrance := 0.U.asTypeOf(buf.s1Entrance)
  buf.mshrInfo := 0.U.asTypeOf(buf.mshrInfo)
  val pending = buf.mshrInfo.head
  pending.valid := true.B
  pending.bits.isPrefetch := true.B
  pending.bits.reqSource := io.source
  pending.bits.mergeA := io.alreadyMerged

  val monitor = Module(new ScanMonitor)
  val m = monitor.io
  m.msStatus := 0.U.asTypeOf(m.msStatus)
  m.msAlloc := 0.U.asTypeOf(m.msAlloc)
  m.debugTopDown.robTrueCommit := 0.U
  m.debugTopDown.robHeadPaddr := 0.U.asTypeOf(m.debugTopDown.robHeadPaddr)
  m.pfStatInMSHR.head := buf.pfStatInMSHR
  m.pfSent.head.valid := true.B
  m.pfSent.head.bits := io.source
  val dir = m.dirResult.head
  dir.valid := true.B
  dir.bits := 0.U.asTypeOf(dir.bits)
  dir.bits.replacerInfo.channel := 1.U
  dir.bits.replacerInfo.reqSource := io.requester
  dir.bits.hit := true.B
  dir.bits.meta.prefetch.get := true.B
  dir.bits.meta.prefetchSrc.get := PfSource.fromMemReqSource(io.source)
  io.sent := monitor.sent
  io.hit := monitor.hit
  io.merged := monitor.merged
  io.l1Hit := monitor.l1Hit
}

class LLDPScanFeedbackTest extends AnyFlatSpec with ChiselSim {
  "LLDP scan feedback" should "isolate L2 sends, CPU hits and first accepted demand merges" in {
    val base = ArgParser.parse(Array("--config", "DefaultConfig", "--disable-perf"))._1
    val client = TLMasterPortParameters.v1(Seq(TLMasterParameters.v1(
      name = "dcache", sourceId = IdRange(0, 16), supportsProbe = TransferSizes(64))))
    val manager = TLSlavePortParameters.v1(Seq(TLSlaveParameters.v1(
      address = Seq(AddressSet(0, (BigInt(1) << 48) - 1)), supportsGet = TransferSizes(1, 64))), beatBytes = 32)
    implicit val config: Parameters = base.alterPartial {
      case L2ParamKey => base(XSTileKey).head.L2CacheParamsOpt.get
      case BankBitsKey => 0
      case EdgeInKey => new TLEdgeIn(client, manager, base, UnlocatableSourceInfo)
      case EdgeOutKey => new TLEdgeOut(client, manager, base, UnlocatableSourceInfo)
    }
    simulate(new ScanFeedbackHarness) { dut =>
      val io = dut.io
      io.source.poke(MemReqSource.Prefetch2L2LLDPScan.id.U)
      io.requester.poke(MemReqSource.CPULoadData.id.U)
      io.alreadyMerged.poke(false.B)
      io.sent.expect(true.B)
      io.hit.expect(true.B)
      io.merged.expect(true.B)
      io.l1Hit.expect(false.B)
      io.alreadyMerged.poke(true.B)
      io.merged.expect(false.B)
      io.alreadyMerged.poke(false.B)
      io.requester.poke(MemReqSource.L1DataPrefetch.id.U)
      io.hit.expect(false.B)
      io.merged.expect(false.B)
      io.l1Hit.expect(true.B)
      io.source.poke(MemReqSource.Prefetch2L2SMS.id.U)
      io.requester.poke(MemReqSource.CPULoadData.id.U)
      io.sent.expect(false.B)
      io.hit.expect(false.B)
      io.merged.expect(false.B)
    }
  }
}
