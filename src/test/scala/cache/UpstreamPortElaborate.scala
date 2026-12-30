package cache

import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage
import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.tilelink._
import freechips.rocketchip.tile.MaxHartIdBits
import utility._
import xiangshan.mem.prefetch.PrefetcherWrapper
import xscache.chi._
import xscache.common.{AliasField, BankBitsKey, PrefetchField}
import xscache.coupledL2._
import xscache.coupledL2.prefetch._

class L1WrapperPortTop extends Module {
  implicit val p: Parameters = PortTestParameters()
  val wrapper = Module(new PrefetcherWrapper)
  val io = IO(chiselTypeOf(wrapper.io))
  io <> wrapper.io
  XSLog.collect(0.U(64.W), false.B, false.B, false.B)
}

class L2PortTop(banks: Int)(implicit p: Parameters) extends LazyModule {
  val l2 = LazyModule(new CoupledL2)
  val client = TLClientNode(Seq(TLMasterPortParameters.v2(
    masters = Seq(TLMasterParameters.v1("dcache", sourceId = IdRange(0, 64), supportsProbe = TransferSizes(64))),
    channelBytes = TLChannelBeatBytes(64),
    requestFields = Seq(AliasField(2), PrefetchField(), ReqSourceField()),
    responseKeys = p(L2ParamKey).respKey)))
  val uncache = TLClientNode(Seq(TLMasterPortParameters.v1(clients = Seq(TLMasterParameters.v1("uncache")))))
  l2.managerNode := TLXbar() :=* BankBinder(banks, 64) :*= l2.node :*= TLXbar() := client
  l2.mmioNode := uncache
  val recv = BundleBridgeSource(() => new L2PrefetchRecv)
  val stash = BundleBridgeSource(() => new PrefetchRecv)
  val hints = BundleBridgeSource(() => Decoupled(new HermesRequest))
  l2.pf_recv_node.get := recv
  l2.l3_pf_recv_node.get := stash
  l2.hermes_recv_node.get := hints
  lazy val module = new LazyModuleImp(this) {
    client.makeIOs()(ValName("client"))
    uncache.makeIOs()(ValName("uncache"))
    val chi = IO(new DecoupledPortIO)
    chi <> l2.module.io.decoupledCHI.get
    val pf = IO(Input(new L2PrefetchRecv))
    val l3 = IO(Input(new PrefetchRecv))
    val hermes = IO(Flipped(Decoupled(new HermesRequest)))
    recv.out.head._1 := pf
    stash.out.head._1 := l3
    hints.out.head._1 <> hermes
    val control = IO(Input(new PrefetchCtrlFromCore))
    l2.module.io.pfCtrlFromCore := control
    val feedback = IO(Output(new L2ToL1PfCtrl))
    feedback := l2.module.io.l2_fdbk_pf_ctrl
    val tlb = IO(chiselTypeOf(l2.module.io.l2_tlb_req))
    tlb <> l2.module.io.l2_tlb_req
    l2.module.io.hartId := 0.U
    l2.module.io.nodeID := 8.U
    l2.module.io.debugTopDown.robTrueCommit := 0.U
    l2.module.io.debugTopDown.robHeadPaddr.valid := false.B
    l2.module.io.debugTopDown.robHeadPaddr.bits := 0.U
    l2.module.io.l2Flush.foreach(_ := false.B)
    l2.module.io.cpu_wfi.foreach(_ := false.B)
    l2.module.io.dft.foreach(_ := DontCare)
    l2.module.io.dft_reset.foreach(_ := DontCare)
    XSLog.collect(0.U(64.W), false.B, false.B, false.B)
  }
}

object UpstreamPortElaborate extends App {
  require(args.length == 2, "Usage: UpstreamPortElaborate <l1|l2> <directory>")
  Constantin.init(true)
  utility.ChiselDB.init(false)
  if (args(0) == "l1") {
    ChiselStage.emitCHIRRTLFile(new L1WrapperPortTop, args = Array("--target-dir", args(1)))
  } else {
    val base = PortTestParameters()
    val coreL2 = base(xiangshan.XSCoreParamsKey).L2CacheParamsOpt.get
    implicit val p: Parameters = base.alterPartial {
      case EnableL2DecoupledDownstreamCHI => true
      case CHIIssue => Issue.Eb
      case CHIDataCheckKey => "none"
      case CHIPoisonKey => false
      case BankBitsKey => 2
      case MaxHartIdBits => 6
      case L2ParamKey => coreL2.copy(name = "PortL2", sets = 32, ways = 4,
        enablePerf = false, enableRollingDB = false, elaboratedTopDown = false,
        enableMonitor = false, hasMbist = false, hasSramCtl = false,
        dataCheck = None, enablePoison = false,
        clientCaches = Seq(L1Param("dcache", sets = 64, ways = 4, aliasBitsOpt = Some(2), vaddrBitsOpt = Some(42), pcBitOpt = Some(48))),
        hnNodeIds = Seq(0, 16), snNodeIds = Seq(48), sliceCoherentClientMap = None)
    }
    val top = LazyModule(new L2PortTop(4))
    ChiselStage.emitCHIRRTLFile(top.module, args = Array("--target-dir", args(1)))
  }
}
