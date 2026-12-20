/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xiangshan.mem

import chisel3._
import chisel3.util._
import xscache.coupledL2.{L2ToL1PfCtrl, PrefetchCtrlFromCore, PrefetchRecv}
import freechips.rocketchip.diplomacy._
import freechips.rocketchip.interrupts.{IntSinkNode, IntSinkPortSimple}
import freechips.rocketchip.tile.HasFPUParameters
import freechips.rocketchip.tilelink._
import org.chipsalliance.cde.config.Parameters
import system.HasSoCParameter
import utility._
import utility.mbist.{MbistInterface, MbistPipeline}
import utility.sram.{SramBroadcastBundle, SramHelper}
import utils._
import xiangshan._
import xiangshan.backend.ctrlblock.{DebugLSIO, LsTopdownInfo}
import xiangshan.backend.datapath.DataConfig._
import xiangshan.backend.datapath.NewPipelineConnect
import xiangshan.backend.fu.FuType._
import xiangshan.backend.fu.NewCSR.PFEvent
import xiangshan.backend.fu._
import xiangshan.backend.fu.util.{CSRConst, SdtrigExt}
import xiangshan.backend.rob.RobPtr
import xiangshan.backend.rob.Rob.RobDebugRollingIO
import xiangshan.backend.trace.{Itype, TraceCoreInterface}
import xiangshan.backend.{BackendToTopBundle, TopToBackendBundle}
import xiangshan.backend.Bundles._
import xiangshan.backend.vector.VecIssueQueue
import xiangshan.cache._
import xiangshan.cache.mmu._
import xiangshan.frontend.instruncache.HasInstrUncacheConst
import xiangshan.mem.prefetch.{PrefetcherWrapper, TLBPlace}

trait HasMemBlockParameters extends HasXSParameter {
  val intSchdParams = backendParams.intSchdParams.get
  val vecSchdParams = backendParams.vecSchdParams.get

  val intMemExeUnitParams = intSchdParams.issueBlockParams.filter(_.isMemBlockIQ).map(_.allExuParams).flatten
  val vecMemExeUnitParams = vecSchdParams.issueBlockParams.filter(_.isMemBlockIQ).map(_.allExuParams).flatten

  val memExeUnitParams = intMemExeUnitParams ++ vecMemExeUnitParams
  val ldaParams = intMemExeUnitParams.filter(_.hasLoadFu)
  val staParams = intMemExeUnitParams.filter(_.hasStoreAddrFu)
  val stdParams = intMemExeUnitParams.filter(_.hasStdFu)
  val hyaParams = intMemExeUnitParams.filter(_.hasHyldaFu)
  val mouParam = intMemExeUnitParams.filter(_.hasMouFu).head
  val moudParam = intMemExeUnitParams.filter(_.hasMoudFu).head

  val LduCnt  = backendParams.LduCnt
  val StaCnt  = backendParams.StaCnt
  val StdCnt  = backendParams.StdCnt
  val HyuCnt  = backendParams.HyuCnt

  val LdExuCnt  = LduCnt + HyuCnt
  val StAddrCnt = StaCnt + HyuCnt
  val StDataCnt = StdCnt
  val MemExuCnt = LduCnt + HyuCnt + StaCnt + StdCnt
  val MemAddrExtCnt = LdExuCnt + StaCnt

  val AtomicWBPort   = 0
  val MisalignWBPort = 1
  val UncacheWBPort  = 2
  val NCWBPorts: Seq[Int] = 0 until LoadPipelineWidth // TODO: remove this

  def debugEn: Boolean = p(DebugOptionsKey).EnableDifftest
  def basicDebugEn(implicit p: Parameters): Boolean = p(DebugOptionsKey).AlwaysBasicDiff || debugEn
  def pageOffset: Int      = PageOffsetWidth

  def arbiter[T <: Bundle](
    in: Seq[DecoupledIO[T]],
    out: DecoupledIO[T],
    name: Option[String] = None): Unit = {
    val arb = Module(new Arbiter[T](chiselTypeOf(out.bits), in.size))
    if (name.nonEmpty) { arb.suggestName(s"${name.get}_arb") }
    for ((a, req) <- arb.io.in.zip(in)) {
      a <> req
    }
    out <> arb.io.out
  }

  def arbiter_with_pipereg[T <: Bundle](
    in: Seq[DecoupledIO[T]],
    out: DecoupledIO[T],
    name: Option[String] = None): Unit = {
    val arb = Module(new Arbiter[T](chiselTypeOf(out.bits), in.size))
    if (name.nonEmpty) { arb.suggestName(s"${name.get}_arb") }
    for ((a, req) <- arb.io.in.zip(in)) {
      a <> req
    }
    AddPipelineReg(arb.io.out, out, false.B)
  }

  def arbiter_with_pipereg_N_dup[T <: Bundle](
    in: Seq[DecoupledIO[T]],
    out: DecoupledIO[T],
    dups: Seq[DecoupledIO[T]],
    name: Option[String] = None): Unit = {
    val arb = Module(new Arbiter[T](chiselTypeOf(out.bits), in.size))
    if (name.nonEmpty) { arb.suggestName(s"${name.get}_arb") }
    for ((a, req) <- arb.io.in.zip(in)) {
      a <> req
    }
    for (dup <- dups) {
      AddPipelineReg(arb.io.out, dup, false.B)
    }
    AddPipelineReg(arb.io.out, out, false.B)
  }

  def rrArbiter[T <: Bundle](
    in: Seq[DecoupledIO[T]],
    out: DecoupledIO[T],
    name: Option[String] = None): Unit = {
    val arb = Module(new RRArbiter[T](chiselTypeOf(out.bits), in.size))
    if (name.nonEmpty) { arb.suggestName(s"${name.get}_arb") }
    for ((a, req) <- arb.io.in.zip(in)) {
      a <> req
    }
    out <> arb.io.out
  }

  def fastArbiter[T <: Bundle](
    in: Seq[DecoupledIO[T]],
    out: DecoupledIO[T],
    name: Option[String] = None): Unit = {
    val arb = Module(new FastArbiter[T](chiselTypeOf(out.bits), in.size))
    if (name.nonEmpty) { arb.suggestName(s"${name.get}_arb") }
    for ((a, req) <- arb.io.in.zip(in)) {
      a <> req
    }
    out <> arb.io.out
  }

  def oneHotArbiter[T <: Bundle](
    in: Seq[DecoupledIO[T]],
    out: DecoupledIO[T],
    name: Option[String] = None): Unit = {
    OneHot.checkOneHot(in.map(_.valid))
    arbiter(in, out, name)
    in.foreach(_.ready := out.ready)
  }
}

abstract class MemBlockBundle(implicit val p: Parameters) extends Bundle with HasMemBlockParameters

class Std(cfg: FuConfig)(implicit p: Parameters) extends FuncUnit(cfg) {
  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits := 0.U.asTypeOf(io.out.bits)
  io.out.bits.res.data := io.in.bits.data.src(0)
  io.out.bits.ctrl.robIdx := io.in.bits.ctrl.robIdx
}

class VStd(cfg: FuConfig)(implicit p: Parameters) extends FuncUnit(cfg) {
  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.res.data := io.in.bits.data.src(0)
  io.out.bits.ctrl.robIdx := io.in.bits.ctrl.robIdx
  io.out.bits.ctrl.pdest := io.in.bits.ctrl.pdest
  io.out.bits.ctrl.isRVC.foreach(_ := false.B)
  io.out.bits.perfDebugInfo.foreach(_ := io.in.bits.perfDebugInfo.get)
  io.out.bits.debug_seqNum.foreach(_ := io.in.bits.debug_seqNum.get)
}

class ooo_to_mem(implicit p: Parameters) extends MemBlockBundle {
  val backendToTopBypass = Flipped(new BackendToTopBundle)

  val sfence = Input(new SfenceBundle)
  val tlbCsr = Input(new TlbCsrBundle)
  val lsqio = new Bundle {
    val lcommit = Input(UInt(log2Up(2 * CommitWidth + 1).W))
    val scommit = Input(UInt(log2Up(2 * CommitWidth + 1).W))
    val commit = Input(Bool())
    val pendingPtr = Input(new RobPtr)
    val pendingPtrNext = Input(new RobPtr)
  }

  val isStoreException = Input(Bool())
  val isVlsException = Input(Bool())
  val csrCtrl = Flipped(new CustomCSRCtrlIO)
  val enqLsq = new LsqEnqIO
  val flushSb = Input(Bool())

  val storePc = Vec(StaCnt, Input(UInt(VAddrBits.W))) // for hw prefetch
  val hybridPc = Vec(HyuCnt, Input(UInt(VAddrBits.W))) // for hw prefetch

  val intIssue: MixedVec[MixedVec[DecoupledIO[ExuInput]]] = Flipped(intSchdParams.genExuInputBundle(DecoupledIO(_), _.hasMemFu))
  val wakeupToLRQ = Flipped(Vec(StaCnt + StdCnt, ValidIO(new IssueQueueLRQWakeUpBundle)))
  val wakeupToLRQCancel = Input(Vec(StaCnt + StdCnt, new IssueQueueLRQWakeUpCancelBundle))
  val vstdStoreData: MixedVec[MixedVec[ValidIO[StoreQueueDataWrite]]] =
    Flipped(backendParams.getVecRegionParam.genExuBundle(_.hasVStd, ValidIO(new StoreQueueDataWrite)))
}

class mem_to_ooo(implicit p: Parameters) extends MemBlockBundle {
  val topToBackendBypass = new TopToBackendBundle

  // used by VLSU issue queue, the vector store would wait all store before it, and the vector load would wait all load
  val sqDeqPtr = Output(new SqPtr)
  val lqDeqPtr = Output(new LqPtr)
  val updateLFST = Vec(StAddrCnt, ValidIO(new StoreUnitToLFST))
  val stIssuePtr = Output(new SqPtr())

  val memoryViolation = ValidIO(new Redirect)
  val sbIsEmpty = Output(Bool())

  val mdpTrain = ValidIO(new Redirect)

  val lsTopdownInfo = Vec(LdExuCnt, Output(new LsTopdownInfo))

  val lsqio = new Bundle {
    val vaddr = Output(UInt(XLEN.W))
    val vstart = Output(UInt((log2Up(VLEN) + 1).W))
    val vl = Output(UInt((log2Up(VLEN) + 1).W))
    val gpaddr = Output(UInt(XLEN.W))
    val isForVSnonLeafPTE = Output(Bool())
    val mmioBusy = Output(Bool())
    val lqCanAccept = Output(Bool())
    val sqCanAccept = Output(Bool())

    val toLsqEnqCtrl = new ToLsqEnqCtrl(hasStore = true, hasLoad = true)
  }

  val storeDebugInfo = Vec(EnsbufferWidth, new Bundle {
    val robidx = Output(new RobPtr)
    val pc     = Input(UInt(VAddrBits.W))
    val storeOffset = Option.when(env.EnableDifftest)(Input(UInt(log2Ceil(RenameWidth + 1).W)))
    val preCommit = Option.when(env.EnableDifftest)(Input(Bool()))
  })

  val intWriteback: MixedVec[MixedVec[MemWriteBack]] = intSchdParams.genMemWriteBackBundle
  val vecWriteback: MixedVec[MixedVec[NewExuOutput]] = backendParams.genNewExuOutputBundle(
    identity,
    exu => exu.writeVecRf && exu.hasMemAddrFu,
    Seq(VecData(), V0Data()),
  )
  val staIqFeedback = Vec(StaCnt, new MemRSFeedbackIO)
  val stdIqFeedback = Vec(StdCnt, new MemRSFeedbackIO)
  val hyuIqFeedback = Vec(HyuCnt, new MemRSFeedbackIO)
  val ldCancel = Vec(backendParams.LdExuCnt, new LoadCancelIO)
  val wakeup = Vec(backendParams.LdExuCnt, Valid(new MemWakeUpBundle))
  val vldS3WakeUp = Vec(backendParams.LdExuCnt, new VecIssueQueue.WakeUpBundle(backendParams.vpPregParams))
}

class MemCoreTopDownIO extends Bundle {
  val robHeadMissInDCache = Output(Bool())
  val robHeadTlbReplay = Output(Bool())
  val robHeadTlbMiss = Output(Bool())
  val robHeadLoadVio = Output(Bool())
  val robHeadLoadMSHR = Output(Bool())
}

class fetch_to_mem(implicit p: Parameters) extends XSBundle{
  val itlb = Flipped(new TlbPtwIO())
}

// triple buffer applied in i-mmio path (two at MemBlock, one at L2Top)
class InstrUncacheBuffer()(implicit p: Parameters) extends LazyModule with HasInstrUncacheConst {
  val node = new TLBufferNode(BufferParams.default, BufferParams.default, BufferParams.default, BufferParams.default, BufferParams.default)
  lazy val module = new InstrUncacheBufferImpl

  class InstrUncacheBufferImpl extends LazyModuleImp(this) {
    (node.in zip node.out) foreach { case ((in, edgeIn), (out, edgeOut)) =>
      out.a <> BufferParams.default(BufferParams.default(in.a))
      in.d <> BufferParams.default(BufferParams.default(out.d))

      // only a.valid, a.ready, a.address can change
      // hoping that the rest would be optimized to keep MemBlock port unchanged after adding buffer
      out.a.bits.data := 0.U
      out.a.bits.mask := Fill(MmioBusBytes, 1.U(1.W))
      out.a.bits.opcode := 4.U // Get
      out.a.bits.size := log2Ceil(MmioBusBytes).U
      out.a.bits.source := 0.U
    }
  }
}

// triple buffer applied in L1I$-L2 path (two at MemBlock, one at L2Top)
class ICacheBuffer()(implicit p: Parameters) extends LazyModule {
  val node = new TLBufferNode(BufferParams.default, BufferParams.default, BufferParams.default, BufferParams.default, BufferParams.default)
  lazy val module = new ICacheBufferImpl

  class ICacheBufferImpl extends LazyModuleImp(this) {
    (node.in zip node.out) foreach { case ((in, edgeIn), (out, edgeOut)) =>
      out.a <> BufferParams.default(BufferParams.default(in.a))
      in.d <> BufferParams.default(BufferParams.default(out.d))
    }
  }
}

class ICacheCtrlBuffer()(implicit p: Parameters) extends LazyModule {
  val node = new TLBufferNode(BufferParams.default, BufferParams.default, BufferParams.default, BufferParams.default, BufferParams.default)
  lazy val module = new ICacheCtrlBufferImpl

  class ICacheCtrlBufferImpl extends LazyModuleImp(this) {
    (node.in zip node.out) foreach { case ((in, edgeIn), (out, edgeOut)) =>
      out.a <> BufferParams.default(BufferParams.default(in.a))
      in.d <> BufferParams.default(BufferParams.default(out.d))
    }
  }
}

// Frontend bus goes through MemBlock
class FrontendBridge()(implicit p: Parameters) extends LazyModule {
  val icache_node = LazyModule(new ICacheBuffer()).suggestName("icache").node// to keep IO port name
  val icachectrl_node = LazyModule(new ICacheCtrlBuffer()).suggestName("icachectrl").node
  val instr_uncache_node = LazyModule(new InstrUncacheBuffer()).suggestName("instr_uncache").node
  lazy val module = new LazyModuleImp(this) {
  }
}

class MemBlockInlined()(implicit p: Parameters) extends LazyModule
  with HasXSParameter {
  override def shouldBeInlined: Boolean = true

  val dcache = LazyModule(new DCacheWrapper())
  val uncache = LazyModule(new Uncache())
  val uncache_port = TLTempNode()
  val uncache_xbar = TLXbar()
  val ptw = LazyModule(new L2TLBWrapper())
  val ptw_to_l2_buffer = if (!coreParams.softPTW) LazyModule(new TLBuffer) else null
  // Multi-channel L1D-to-L2 ports. Buffering is owned by CustomL1L2Fabric after arbitration.
  val dcache_port = Seq.tabulate(numMemChannelsFromDcache)(i =>
    TLNameNode(s"dcache_client_${i}")
  )

  // NOTE: we currently only use one output port to L2 and L3 prefetch sender respectively
  val l2_pf_sender_opt = if (coreParams.prefetcher.nonEmpty)
    Some(BundleBridgeSource(() => new PrefetchRecv(EnableIcp))) else None
  val l3_pf_sender_opt = if (coreParams.prefetcher.nonEmpty)
    Some(BundleBridgeSource(() => new PrefetchRecv(EnableIcp))) else None
  val frontendBridge = LazyModule(new FrontendBridge)
  // interrupt sinks
  val clint_int_sink = IntSinkNode(IntSinkPortSimple(1, 2))
  val debug_int_sink = IntSinkNode(IntSinkPortSimple(1, 1))
  val plic_int_sink = IntSinkNode(IntSinkPortSimple(2, 1))
  val nmi_int_sink = IntSinkNode(IntSinkPortSimple(1, (new NonmaskableInterruptIO).elements.size))
  val beu_local_int_sink = IntSinkNode(IntSinkPortSimple(1, 1))

  if (!coreParams.softPTW) {
    ptw_to_l2_buffer.node := ptw.node
  }
  uncache_xbar := TLBuffer() := uncache.clientNode
  if (dcache.uncacheNode.isDefined) {
    dcache.uncacheNode.get := TLBuffer.chainNode(2) := uncache_xbar
  }
  uncache_port := TLBuffer.chainNode(2) := uncache_xbar

  lazy val module = new MemBlockInlinedImp(this)
}

class MemBlockInlinedImp(outer: MemBlockInlined) extends LazyModuleImp(outer)
  with HasXSParameter
  with HasFPUParameters
  with HasPerfEvents
  with HasSoCParameter
  with HasL1PrefetchSourceParameter
  with HasCircularQueuePtrHelper
  with HasMemBlockParameters
  with HasTlbConst
  with SdtrigExt
{
  val io = IO(new Bundle {
    val hartId = Input(UInt(hartIdLen.W))
    val icpBackend = Option.when(EnableIcp)(Flipped(new xiangshan.mem.prefetch.icp.IcpBackendPort))
    val icpL2 = Option.when(EnableIcp)(Flipped(Vec(coreParams.L2NBanks, new xscache.icp.IcpCachePort(2, 7))))
    val icpLlcCompleted = Option.when(EnableIcp)(Input(Vec(p(system.SoCParamsKey).L3NBanks,
      Valid(new xscache.icp.IcpCompletion))))
    val redirect = Flipped(ValidIO(new Redirect))

    val ooo_to_mem = new ooo_to_mem
    val mem_to_ooo = new mem_to_ooo
    val fetch_to_mem = new fetch_to_mem

    val ifetchPrefetch = Vec(LduCnt, ValidIO(new SoftIPrefetchBundle))

    // misc
    val dcacheError = Output(new L1BusErrorUnitInfo())
    val uncacheError = Output(new L1BusErrorUnitInfo())
    val memInfo = new Bundle {
      val sqFull = Output(Bool())
      val lqFull = Output(Bool())
      val dcacheMSHRFull = Output(Bool())
    }
    val debug_ls = new DebugLSIO
    val l2_hint = Input(Vec(numMemChannelsFromDcache, Valid(new L2ToL1Hint())))
    val l2_fdbk_pf_ctrl = Input(new L2ToL1PfCtrl)
    val l2PfqBusy = Input(Bool())
    val l2_tlb_req = Flipped(new TlbRequestIO(nRespDups = 2))
    val l2_pmp_resp = new PMPRespBundle
    val l2_flush_done = Input(Bool())

    val debugTopDown = new Bundle {
      val robHeadVaddr = Flipped(Valid(UInt(VAddrBits.W)))
      val toCore = new MemCoreTopDownIO
    }
    val debugRolling = Flipped(new RobDebugRollingIO)

    // All the signals from/to frontend/backend to/from bus will go through MemBlock
    val fromTopToBackend = Input(new Bundle {
      val msiInfo   = ValidIO(UInt(soc.IMSICParams.MSI_INFO_WIDTH.W))
      val teemsiInfo   = Option.when(soc.IMSICParams.HasTEEIMSIC)(ValidIO(UInt(soc.IMSICParams.MSI_INFO_WIDTH.W)))
      val clintTime = ValidIO(UInt(64.W))
      val reset_mtvec = Option.when(enableResetMtvec)(Input(UInt(PAddrBits.W)))
    })
    val inner_hartId = Output(UInt(hartIdLen.W))
    val inner_reset_vector = Output(UInt(PAddrBits.W))
    val outer_reset_vector = Input(UInt(PAddrBits.W))
    val outer_cpu_wfi = Output(Bool())
    val outer_l2_flush_en = Output(Bool())
    val outer_power_down_en = Output(Bool())
    val outer_cpu_critical_error = Output(Bool())
    val outer_msi_ack = Output(Bool())
    val outer_teemsi_ack = Option.when(soc.IMSICParams.HasTEEIMSIC)(Output(Bool()))
    val inner_beu_errors_icache = Input(new L1BusErrorUnitInfo)
    val outer_beu_errors_icache = Output(new L1BusErrorUnitInfo)
    val inner_hc_perfEvents = Output(Vec(numPCntHc * coreParams.L2NBanks + 1, new PerfEvent))
    val outer_hc_perfEvents = Input(Vec(numPCntHc * coreParams.L2NBanks + 1, new PerfEvent))
    val outer_l2PfCtrl = Output(new PrefetchCtrlFromCore)

    // reset signals of frontend & backend are generated in memblock
    val reset_backend = Output(Reset())
    // Reset singal from frontend.
    val resetInFrontendBypass = new Bundle{
      val fromFrontend = Input(Bool())
      val toL2Top      = Output(Bool())
    }
    val traceCoreInterfaceBypass = new Bundle{
      val fromBackend = Flipped(new TraceCoreInterface(hasOffset = true))
      val toL2Top     = new TraceCoreInterface
    }

    val wfi = Flipped(new WfiReqBundle)

    val topDownInfo = new Bundle {
      val fromL2Top = Input(new TopDownFromL2Top)
      val toBackend = Flipped(new TopDownInfo)
    }
    val dft = Option.when(hasDFT)(Input(new SramBroadcastBundle))
    val dft_reset = Option.when(hasMbist)(Input(new DFTResetSignals()))
    val dft_frnt = Option.when(hasDFT)(Output(new SramBroadcastBundle))
    val dft_reset_frnt = Option.when(hasMbist)(Output(new DFTResetSignals()))
    val dft_bcknd = Option.when(hasDFT)(Output(new SramBroadcastBundle))
    val dft_reset_bcknd = Option.when(hasMbist)(Output(new DFTResetSignals()))
  })

  require(HyuCnt == 0) // HybridUnit is not supported for now
  require(coreParams.dcacheParametersOpt.nonEmpty) // L1 dcache must be define for now

  val intIssue: Seq[DecoupledIO[ExuInput]] = io.ooo_to_mem.intIssue.flatten
  val wakeupToLRQCancel = Wire(Vec(StaCnt + StdCnt, new LRQWakeUpCancelBundle))
  val issueLda = intIssue.filter(_.bits.params.hasLoadFu)
  val issueSta = intIssue.filter(_.bits.params.hasStoreAddrFu)
  val issueStd = intIssue.filter(_.bits.params.hasStdFu)
  val vstdStoreData: Seq[ValidIO[StoreQueueDataWrite]] = io.ooo_to_mem.vstdStoreData.flatten

  val intWriteback: Seq[MemWriteBack] = io.mem_to_ooo.intWriteback.flatten
  val vecWriteback: Seq[NewExuOutput] = io.mem_to_ooo.vecWriteback.flatten
  val writeback = intWriteback ++ vecWriteback
  val writebackLda = intWriteback.filter(_.params.hasLoadFu)
  val writebackSta = intWriteback.filter(_.params.hasStoreAddrFu)
  val writebackStd = intWriteback.filter(_.params.hasStdFu)
  val writebackVldu = vecWriteback

  intWriteback.zipWithIndex.foreach{ case (wb, i) =>
    wb.toRob.bits.debugInfo.debug_seqNum.foreach(x => PerfCCT.updateInstPos(x, PerfCCT.InstPos.AtBypassVal.id.U, wb.toRob.valid, clock, reset))
  }
  vecWriteback.zipWithIndex.foreach{ case (wb, i) =>
    wb.debug_seqNum.foreach(x => PerfCCT.updateInstPos(x, PerfCCT.InstPos.AtBypassVal.id.U, wb.toRob.valid, clock, reset))
  }

  dontTouch(io.inner_hartId)
  dontTouch(io.inner_reset_vector)
  dontTouch(io.outer_reset_vector)
  dontTouch(io.outer_cpu_wfi)
  dontTouch(io.outer_l2_flush_en)
  dontTouch(io.outer_power_down_en)
  dontTouch(io.outer_cpu_critical_error)
  dontTouch(io.inner_beu_errors_icache)
  dontTouch(io.outer_beu_errors_icache)
  dontTouch(io.inner_hc_perfEvents)
  dontTouch(io.outer_hc_perfEvents)

  val hartId = p(XSCoreParamsKey).HartId
  val redirect = RegNextWithEnable(io.redirect)

  private val dcache = outer.dcache.module
  val uncache = outer.uncache.module

  //val delayedDcacheRefill = RegNext(dcache.io.lsu.lsq)

  val csrCtrl = DelayN(io.ooo_to_mem.csrCtrl, 2)
  val icpControl = Option.when(EnableIcp)(Wire(new xscache.icp.IcpCacheControl))
  dcache.io.l2_pf_store_only := RegNext(io.ooo_to_mem.csrCtrl.pfCtrl.l2_pf_store_only, false.B)
  val dcacheError = DelayNWithValid(dcache.io.error, 2)
  io.dcacheError <> dcacheError.bits.toL1BusErrorUnitInfo(dcacheError.valid)
  io.uncacheError.ecc_error <> DelayNWithValid(uncache.io.busError.ecc_error, 2)
  when(!csrCtrl.cacheErrorEnable){
    io.dcacheError.ecc_error.valid := false.B
    io.uncacheError.ecc_error.valid := false.B
  }

  val newLoadUnits = Seq.tabulate(LduCnt)(i => Module(new NewLoadUnit(ldaParams(i))))
  val storeUnits = Seq.tabulate(StaCnt)(i => Module(new NewStoreUnit(staParams(i))))
  val stdExeUnits = Seq.tabulate(StdCnt)(i => Module(new StdExeUnit(stdParams(i))))

  val stdDataWriteNow = stdExeUnits.map(_.io.sqData)
  val stdDataWritePrev = stdDataWriteNow.map { now =>
    val prev = Wire(Valid(new SqPtr))
    prev.valid := RegNext(now.valid, false.B)
    prev.bits := RegEnable(now.bits.sqIdx, now.valid)
    prev
  }
  newLoadUnits.foreach { ldu =>
    ldu.io.stdDataWrite.current.zip(stdDataWriteNow).foreach { case (sink, source) =>
      sink.valid := source.valid
      sink.bits := source.bits.sqIdx
    }
    ldu.io.stdDataWrite.previous.zip(stdDataWritePrev).foreach { case (sink, source) =>
      sink := source
    }
  }

  wakeupToLRQCancel.take(StaCnt).zip(storeUnits).zip(io.ooo_to_mem.wakeupToLRQCancel.take(StaCnt)).foreach {
    case ((sink, stu), source) =>
      sink.og0Cancel := source.og0Cancel
      sink.og1Cancel := source.og1Cancel
      sink.s0Cancel := RegNext(!stu.io.stin.ready)
      sink.s1Cancel := stu.io.feedBackSlow.valid && !stu.io.feedBackSlow.bits.hit
  }
  wakeupToLRQCancel.drop(StaCnt).take(StdCnt).zip(stdExeUnits).zip(io.ooo_to_mem.wakeupToLRQCancel.drop(StaCnt).take(StdCnt)).foreach {
    case ((sink, std), source) =>
      sink.og0Cancel := source.og0Cancel
      sink.og1Cancel := source.og1Cancel
      sink.s0Cancel := RegNext(!std.io.in.ready)
      sink.s1Cancel := false.B // TODO: will be used in the future.
  }
  val atomicsUnit = Module(new AtomicsUnit(mouParam))

  // exceptionInfoGen
  val exceptionInfoGen = Module(new ExceptionInfoGen)

  newLoadUnits.zipWithIndex.map(x => x._1.suggestName("LoadUnit_"+x._2))
  storeUnits.zipWithIndex.map(x => x._1.suggestName("StoreUnit_"+x._2))

  storeUnits.foreach(_.io.perfRobHeadPtr := io.ooo_to_mem.lsqio.pendingPtr)
  stdExeUnits.foreach(_.io.perfRobHeadPtr := io.ooo_to_mem.lsqio.pendingPtr)
  XSPerfAccumulate("store_addr_writeback_rob_head", PopCount(storeUnits.map(_.io.writebackAtRobHead)))
  XSPerfAccumulate("store_data_writeback_rob_head", PopCount(stdExeUnits.map(_.io.writebackAtRobHead)))

  for (i <- 0 until LoadEntrance.num) {
    val sourceName = LoadEntrance.findNameById(i)
    val eventCount = PopCount(newLoadUnits.map(_.io.sourceExecuteFailRobHead(i)))
    XSPerfAccumulate(s"${sourceName}_execute_fail_rob_head", eventCount)
  }

  writebackLda.zipWithIndex.foreach { case (wb, i) =>
    if (i == AtomicWBPort) {
      // atomicsUnit writeback
      when (atomicsUnit.io.out.toRob.valid) {
        wb := atomicsUnit.io.out
      } .otherwise {
        wb := newLoadUnits(i).io.ldout
      }
    } else {
      // normal load writeback
      wb := newLoadUnits(i).io.ldout
    }
  }

  writebackVldu.zipWithIndex.foreach { case (wb, i) =>
    wb := newLoadUnits(i).io.vldout
  }

  writebackStd.zipWithIndex.foreach { case (wb, i) =>
    wb := stdExeUnits(i).io.out
  }

  val lsq     = Module(new LsqWrapper)
  val sbuffer = Module(new Sbuffer)

  // Violation rollback: same-ROB redirects that flush themselves take priority.
  def isOlder(left: Redirect, right: Redirect): Bool = {
    // If one instruction generates both a replay and a flush-after rollback,
    // select the replay so the instruction is fetched again with the right data.
    left.robIdx.isBeforeSlot(right.robIdx) ||
      (left.robIdx.isSameSlot(right.robIdx) && left.flushItself() && !right.flushItself())
  }
  val allRedirect = newLoadUnits.map(_.io.rollback) ++ lsq.io.nack_rollback ++ lsq.io.nuke_rollback
  val selectOldestRedirect = Module(
    new SelectOldest(new Redirect, allRedirect.length, isOlder)
      .suggestName("selectOldestRedirect")
  )

  io.mem_to_ooo.stIssuePtr := lsq.io.issuePtrExt

  dcache.io.hartId := io.hartId
  lsq.io.hartId := io.hartId
  sbuffer.io.hartId := io.hartId
  atomicsUnit.io.hartId := io.hartId

  dcache.io.lqEmpty := lsq.io.lqEmpty
  dcache.io.wfi.wfiReq := io.wfi.wfiReq
  lsq.io.wfi.wfiReq := io.wfi.wfiReq

  // ptw
  val sfence = RegNext(RegNext(io.ooo_to_mem.sfence))
  val tlbcsr = RegNext(io.ooo_to_mem.tlbCsr)
  io.icpBackend.foreach { backend =>
    val requested = Constantin.createRecord(s"pf_enableICP$hartId", initValue = true) &&
      csrCtrl.pfCtrl.l1D_pf_enable
    val previousEnable = RegNext(requested, false.B)
    val addressSpace = Cat(tlbcsr.satp.mode, tlbcsr.satp.asid, tlbcsr.satp.ppn,
      tlbcsr.vsatp.mode, tlbcsr.vsatp.asid, tlbcsr.vsatp.ppn,
      tlbcsr.hgatp.mode, tlbcsr.hgatp.vmid, tlbcsr.hgatp.ppn, tlbcsr.priv.virt)
    val previousAddressSpace = RegNext(addressSpace, 0.U(addressSpace.getWidth.W))
    val permissions = Cat(tlbcsr.priv.asUInt, tlbcsr.pmm.asUInt, tlbcsr.mbmc.asUInt,
      tlbcsr.mmpt.asUInt, tlbcsr.mPBMTE, tlbcsr.hPBMTE)
    val previousPermissions = RegNext(permissions, 0.U(permissions.getWidth.W))
    val learningFlush = addressSpace =/= previousAddressSpace || previousEnable && !requested
    val requestFlush = learningFlush || sfence.valid || permissions =/= previousPermissions ||
      csrCtrl.distributeCsr.w.valid
    val context = RegInit(0.U(8.W))
    val transaction = RegInit(0.U(8.W))
    val exhausted = RegInit(false.B)
    val wouldWrap = requestFlush && transaction.andR || learningFlush && context.andR
    when(learningFlush && !context.andR) { context := context + 1.U }
    when(requestFlush && !transaction.andR) { transaction := transaction + 1.U }
    when(wouldWrap) { exhausted := true.B }
    backend.enable := requested && !exhausted && !wouldWrap
    backend.context := context
    backend.learningFlush := learningFlush || wouldWrap
    val control = icpControl.get
    control.enable := backend.enable && backend.learningReady && !learningFlush
    control.context := context
    control.transaction := transaction
    control.flush := requestFlush || !control.enable
    control.timestamp := GTimer()(31, 0)
    dcache.io.icp.get.control := control
    io.icpL2.get.foreach(_.control := control)
    XSPerfAccumulate("icp_learning_flush", learningFlush)
    XSPerfAccumulate("icp_request_flush", requestFlush)
    XSPerfAccumulate("icp_epoch_exhausted", wouldWrap && !exhausted)
    dontTouch(exhausted)
  }
  private val ptw = outer.ptw.module
  private val ptw_to_l2_buffer = if (!coreParams.softPTW) outer.ptw_to_l2_buffer.module else null
  ptw.io.hartId := io.hartId
  ptw.io.sfence <> sfence
  ptw.io.csr.tlb <> tlbcsr
  ptw.io.csr.distributeCsr <> csrCtrl.distributeCsr
  ptw.io.wfi.wfiReq := io.wfi.wfiReq

  io.wfi.wfiSafe := dcache.io.wfi.wfiSafe && uncache.io.wfi.wfiSafe && lsq.io.wfi.wfiSafe && ptw.io.wfi.wfiSafe

  val perfEventsPTW = if (!coreParams.softPTW) {
    ptw.getPerfEvents
  } else {
    Seq()
  }

  // dtlb parameters
  var pf2tlbIndexMap: Seq[Int] = Seq()
  var tmp_pf_num_in_dtlb_ld: Int = 0
  var tmp_pf_num_in_dtlb_pf: Int = 1 // 1 for l2 prefetch
  prefetcherSeq foreach { x =>
    if(x.tlbPlace == TLBPlace.dtlb_ld){
      pf2tlbIndexMap = pf2tlbIndexMap :+ (LduCnt + tmp_pf_num_in_dtlb_ld)
      tmp_pf_num_in_dtlb_ld += 1
    }else if(x.tlbPlace == TLBPlace.dtlb_pf){
      // 1 for l2 prefetch
      pf2tlbIndexMap = pf2tlbIndexMap :+ (LduCnt + PfNumInDtlbLD + StaCnt + tmp_pf_num_in_dtlb_pf)
      tmp_pf_num_in_dtlb_pf += 1
    }
  }
  val (dtlb_ld_idx, dtlb_st_idx, dtlb_pf_idx) = (0, 1, 2)
  val TlbSubSizeVec = Seq(LduCnt + PfNumInDtlbLD, StaCnt, PfNumInDtlbPF) // (load + hyu + stream pf, store, sms+l2bop)
  val DTlbSize = TlbSubSizeVec.sum
  val TlbStartVec = TlbSubSizeVec.scanLeft(0)(_ + _).dropRight(1)
  val TlbEndVec = TlbSubSizeVec.scanLeft(0)(_ + _).drop(1)
  val L2toL1DTLBPortIndex = TlbStartVec(dtlb_pf_idx)
  println(f"TLB Size:")
  println(f"  size = $DTlbSize = ${TlbSubSizeVec}")
  println(f"TLB Index Vec:")
  println(f"  TlbStartVec = ${TlbStartVec}")
  println(f"  TlbEndVec = ${TlbEndVec}")
  println(f"TLB for Prefetcher:")
  prefetcherSeq zip pf2tlbIndexMap foreach { case (pf, idx) =>
    println(f"  TLB #$idx%-2d => ${pf.name}")
  }
  println(f"  TLB #$L2toL1DTLBPortIndex%-2d => L2Prefetcher")

  // dtlb instantiation
  val dtlb_ld_tlb_ld = Module(new TLB(TlbSubSizeVec(dtlb_ld_idx), 2, ldtlbParams))
  val dtlb_st_tlb_st = Module(new TLB(TlbSubSizeVec(dtlb_st_idx), 1, sttlbParams))
  val dtlb_prefetch_tlb_prefetch = Module(new TLB(TlbSubSizeVec(dtlb_pf_idx), 2, pftlbParams))
  val dtlb_ld = Seq(dtlb_ld_tlb_ld.io)
  val dtlb_st = Seq(dtlb_st_tlb_st.io)
  val dtlb_prefetch = Seq(dtlb_prefetch_tlb_prefetch.io)
  val dtlb = dtlb_ld ++ dtlb_st ++ dtlb_prefetch

  val perfEventsDTLBld = dtlb_ld_tlb_ld.getPerfEvents.map { case (str, idx) => ("dtlb_ld_" + str, idx) }
  val perfEventsDTLBst = dtlb_st_tlb_st.getPerfEvents.map { case (str, idx) => ("dtlb_st_" + str, idx) }

  val ptwio = Wire(new VectorTlbPtwIO(DTlbSize))
  val dtlb_reqs = dtlb.map(_.requestor).flatten
  val dtlb_pmps = dtlb.map(_.pmp).flatten
  val dtlb_pmp_modes = dtlb.map(_.pmpMode).flatten
  dtlb.map(_.hartId := io.hartId)
  dtlb.map(_.sfence := sfence)
  dtlb.map(_.csr := tlbcsr)
  dtlb.map(_.flushPipe.map(a => a := false.B)) // non-block doesn't need
  dtlb.map(_.redirect := redirect)
  dtlb.map(_.robPendingPtr := io.ooo_to_mem.lsqio.pendingPtr)
  if (refillBothTlb) {
    require(ldtlbParams.outReplace == sttlbParams.outReplace)
    require(ldtlbParams.outReplace == hytlbParams.outReplace)
    require(ldtlbParams.outReplace == pftlbParams.outReplace)
    require(ldtlbParams.outReplace)

    val replace = Module(new TlbReplace(DTlbSize, ldtlbParams))
    replace.io.apply_sep(dtlb_ld.map(_.replace) ++ dtlb_st.map(_.replace) ++ dtlb_prefetch.map(_.replace), ptwio.resp.bits.data.s1.entry.tag)
  } else {
    // TODO: there will be bugs in TlbReplace when outReplace enable, since the order of Hyu is not right.
    if (ldtlbParams.outReplace) {
      val replace_ld = Module(new TlbReplace(LduCnt + PfNumInDtlbLD, ldtlbParams))
      replace_ld.io.apply_sep(dtlb_ld.map(_.replace), ptwio.resp.bits.data.s1.entry.tag)
    }
    if (hytlbParams.outReplace) {
      val replace_hy = Module(new TlbReplace(HyuCnt, hytlbParams))
      replace_hy.io.apply_sep(dtlb_ld.map(_.replace), ptwio.resp.bits.data.s1.entry.tag)
    }
    if (sttlbParams.outReplace) {
      val replace_st = Module(new TlbReplace(StaCnt, sttlbParams))
      replace_st.io.apply_sep(dtlb_st.map(_.replace), ptwio.resp.bits.data.s1.entry.tag)
    }
    if (pftlbParams.outReplace) {
      val replace_pf = Module(new TlbReplace(TlbSubSizeVec(dtlb_pf_idx), pftlbParams))
      replace_pf.io.apply_sep(dtlb_prefetch.map(_.replace), ptwio.resp.bits.data.s1.entry.tag)
    }
  }

  val ptw_resp_next = RegEnable(ptwio.resp.bits, ptwio.resp.valid)
  val ptw_resp_v = RegNext(ptwio.resp.valid && !(sfence.valid || tlbcsr.satp.changed || tlbcsr.vsatp.changed || tlbcsr.hgatp.changed || tlbcsr.priv.virtChanged), init = false.B)
  ptwio.resp.ready := true.B

  val tlbreplay = WireInit(VecInit(Seq.fill(LdExuCnt)(false.B)))
  val tlbreplay_reg = GatedValidRegNext(tlbreplay)
  val dtlb_ld0_tlbreplay_reg = GatedValidRegNext(dtlb_ld(0).tlbreplay)

  if (backendParams.debugEn){ dontTouch(tlbreplay) }

  for (i <- 0 until LdExuCnt) {
    tlbreplay(i) := dtlb_ld(0).ptw.req(i).valid && ptw_resp_next.vector(0) && ptw_resp_v &&
      ptw_resp_next.data.hit(dtlb_ld(0).ptw.req(i).bits.vpn, tlbcsr.satp.asid, tlbcsr.vsatp.asid, tlbcsr.hgatp.vmid,
        allType = true, ignoreAsid = true) // Maybe need not ignoreAsid here, however not a functional bug
  }

  dtlb.flatMap(a => a.ptw.req)
    .zipWithIndex
    .foreach{ case (tlb, i) =>
      tlb.ready := ptwio.req(i).ready
      ptwio.req(i).bits := tlb.bits
      val vector_hit = if (refillBothTlb) Cat(ptw_resp_next.vector).orR
      else if (i < TlbEndVec(dtlb_ld_idx)) Cat(ptw_resp_next.vector.slice(TlbStartVec(dtlb_ld_idx), TlbEndVec(dtlb_ld_idx))).orR
      else if (i < TlbEndVec(dtlb_st_idx)) Cat(ptw_resp_next.vector.slice(TlbStartVec(dtlb_st_idx), TlbEndVec(dtlb_st_idx))).orR
      else                                 Cat(ptw_resp_next.vector.slice(TlbStartVec(dtlb_pf_idx), TlbEndVec(dtlb_pf_idx))).orR
      ptwio.req(i).valid := tlb.valid &&
        !(ptw_resp_v && vector_hit &&
          ptw_resp_next.data.hit(tlb.bits.vpn, tlbcsr.satp.asid, tlbcsr.vsatp.asid, tlbcsr.hgatp.vmid,
            allType = true, ignoreAsid = true)) // // Maybe need not ignoreAsid here, however not a functional bug
    }
  dtlb.foreach(_.ptw.resp.bits := ptw_resp_next.data)
  if (refillBothTlb) {
    dtlb.foreach(_.ptw.resp.valid := ptw_resp_v && Cat(ptw_resp_next.vector).orR)
  } else {
    dtlb_ld.foreach(_.ptw.resp.valid := ptw_resp_v && Cat(ptw_resp_next.vector.slice(TlbStartVec(dtlb_ld_idx), TlbEndVec(dtlb_ld_idx))).orR)
    dtlb_st.foreach(_.ptw.resp.valid := ptw_resp_v && Cat(ptw_resp_next.vector.slice(TlbStartVec(dtlb_st_idx), TlbEndVec(dtlb_st_idx))).orR)
    dtlb_prefetch.foreach(_.ptw.resp.valid := ptw_resp_v && Cat(ptw_resp_next.vector.slice(TlbStartVec(dtlb_pf_idx), TlbEndVec(dtlb_pf_idx))).orR)
  }
  dtlb_ld.foreach(_.ptw.resp.bits.getGpa := Cat(ptw_resp_next.getGpa.slice(TlbStartVec(dtlb_ld_idx), TlbEndVec(dtlb_ld_idx))).orR)
  dtlb_st.foreach(_.ptw.resp.bits.getGpa := Cat(ptw_resp_next.getGpa.slice(TlbStartVec(dtlb_st_idx), TlbEndVec(dtlb_st_idx))).orR)
  dtlb_prefetch.foreach(_.ptw.resp.bits.getGpa := Cat(ptw_resp_next.getGpa.slice(TlbStartVec(dtlb_pf_idx), TlbEndVec(dtlb_pf_idx))).orR)

  val dtlbRepeater  = PTWNewFilter(ldtlbParams.fenceDelay, ptwio, ptw.io.tlb(1), sfence, tlbcsr, l2tlbParams.dfilterSize)
  val itlbRepeater3 = PTWRepeaterNB(passReady = false, itlbParams.fenceDelay, io.fetch_to_mem.itlb, ptw.io.tlb(0), sfence, tlbcsr)

  lsq.io.debugTopDown.robHeadMissInDTlb := dtlbRepeater.io.rob_head_miss_in_tlb

  // pmp
  val pmp = Module(new PMP())
  pmp.io.distributeCsr <> csrCtrl.distributeCsr

  val pmp_checkers = Seq.tabulate(DTlbSize) { index =>
    val fullLine = EnableIcp && index == pf2tlbIndexMap.last
    Module(new PMPChecker(if(fullLine) 6 else 4, leaveHitMux = true))
  }
  val pmp_check = pmp_checkers.map(_.io)
  for (((p, d), pmpMode) <- pmp_check.zip(dtlb_pmps).zip(dtlb_pmp_modes)) {
    if (HasBitmapCheck) {
      if (KeyIDBits > 0) {
        p.apply(tlbcsr.mbmc.KEYIDEN.asBool, tlbcsr.mbmc.CMODE.asBool, pmpMode, tlbcsr.priv.debug, pmp.io.pmp, pmp.io.pma, d)
      } else {
        p.apply(tlbcsr.mbmc.CMODE.asBool, pmpMode, tlbcsr.priv.debug, pmp.io.pmp, pmp.io.pma, d)
      }
    } else {
      p.apply(pmpMode, tlbcsr.priv.debug, pmp.io.pmp, pmp.io.pma, d)
    }
    require(p.req.bits.size.getWidth == d.bits.size.getWidth)
  }


  /******************************************************************
   * Prefetcher
   *  - L1 site
   *  - L2 site: provide tlb interface
   *  - L1 prefetch request: set confidence
   *  - L1 prefetcher: fuzzer interface
   ******************************************************************/

  /** prefetcher site in L1 */
  val l1_pf_req = Wire(Decoupled(new L1PrefetchReq()))
  val prefetcher = Module(new PrefetcherWrapper)
  prefetcher.io.icpControl.foreach(_ := icpControl.get)
  prefetcher.io.icpCompleted.foreach { completed =>
    completed := VecInit(dcache.io.icp.get.completed.toSeq ++
      io.icpL2.get.flatMap(_.completed.toSeq) ++ io.icpLlcCompleted.get.toSeq)
  }
  io.icpBackend.foreach { backend =>
    val engine = Module(new xiangshan.mem.prefetch.icp.IcpEngine)
    val control = icpControl.get
    engine.io.context := control.context
    engine.io.transaction := control.transaction
    engine.io.learningFlush := backend.learningFlush || !backend.enable
    engine.io.requestFlush := control.flush
    backend.candidates <> engine.io.candidates
    engine.io.install <> backend.install
    backend.installed <> engine.io.installed
    backend.sourceAllocate <> engine.io.sourceAllocate
    backend.source <> engine.io.source
    engine.io.sourceResult <> backend.sourceResult
    prefetcher.io.icpPrediction.get <> engine.io.prediction
    val ports = Seq(dcache.io.icp.get) ++ io.icpL2.get.toSeq
    val observations = Module(new xiangshan.mem.prefetch.icp.IcpAccessQueue(
      Seq.fill(LoadPipelineWidth)(1) ++ Seq.fill(coreParams.L2NBanks)(2)))
    for (index <- 0 until LoadPipelineWidth) {
      observations.io.in(index)(0) := ports.head.access(index)
    }
    for (bank <- 0 until coreParams.L2NBanks) {
      observations.io.in(LoadPipelineWidth + bank) := ports(bank + 1).access
    }
    engine.io.access <> observations.io.out
    val descriptors = Module(new RRArbiter(new xscache.icp.IcpFillDescriptor, ports.length))
    val values = Module(new RRArbiter(new xscache.icp.IcpExtractedValue, ports.length))
    val extractionReady = Wire(Vec(ports.length, Bool()))
    for ((port, index) <- ports.zipWithIndex) {
      descriptors.io.in(index) <> port.descriptor
      values.io.in(index) <> port.value
      val extraction = Wire(Decoupled(new xscache.icp.IcpExtract))
      extraction.valid := engine.io.extract.valid && engine.io.extract.bits.token.source === index.U
      extraction.bits := engine.io.extract.bits
      port.extract <> Queue(extraction, 2)
      extractionReady(index) := extraction.ready
    }
    engine.io.descriptor <> Queue(descriptors.io.out, 2)
    engine.io.value <> Queue(values.io.out, 2)
    engine.io.extract.ready := MuxLookup(engine.io.extract.bits.token.source, false.B)(
      ports.indices.map(index => index.U -> extractionReady(index)))
    dontTouch(observations.io.dropped)
    XSPerfAccumulate("icp_installed_edges", engine.io.installed.fire && !engine.io.installed.bits.cancelled)
    XSPerfAccumulate("icp_prediction_produced", engine.io.prediction.fire)
  }
  prefetcher.io.pfCtrlFromTile.l2PfqBusy := io.l2PfqBusy
  prefetcher.io.l2_fdbk_pf_ctrl := io.l2_fdbk_pf_ctrl
  prefetcher.io.pfCtrlFromCSR := io.ooo_to_mem.csrCtrl.pfCtrl
  prefetcher.io.pfCtrlFromDCache <> dcache.io.pf_ctrl
  prefetcher.io.fromDCache.sms_agt_evict_req <> dcache.io.sms_agt_evict_req
  prefetcher.io.fromDCache.refillTrain := dcache.io.refillTrain
  prefetcher.io.fromOOO.s1_loadPc := issueLda.map(x => RegNext(x.bits.pc.get)) ++ io.ooo_to_mem.hybridPc
  prefetcher.io.fromOOO.s1_storePc := io.ooo_to_mem.storePc ++ io.ooo_to_mem.hybridPc
  prefetcher.io.trainSource.s1_loadFireHint := newLoadUnits.map(_.io.prefetchTrainHintS1)
  prefetcher.io.trainSource.s2_loadFireHint := newLoadUnits.map(_.io.prefetchTrainHintS2)
  prefetcher.io.trainSource.s3_load := newLoadUnits.map(_.io.prefetchTrain)
  prefetcher.io.trainSource.s3_ptrChasing := newLoadUnits.map(_ => false.B) // TODO: remove ptr chasing logic in prefetcher
  prefetcher.io.trainSource.s1_storeFireHint := storeUnits.map(_.io.prefetchTrainHintS1)
  prefetcher.io.trainSource.s2_storeFireHint := storeUnits.map(_.io.prefetchTrainHintS2)
  prefetcher.io.trainSource.s3_store <> storeUnits.map(_.io.prefetchTrain)
  (0 until prefetcherNum).foreach { i => //NOTE lyq: prefetcherNum minimum is 1 for simpler code generation, which is ugly
    prefetcher.io.tlb_req(i).req.ready := false.B
    prefetcher.io.tlb_req(i).resp.valid := false.B
    prefetcher.io.tlb_req(i).resp.bits := DontCare
    prefetcher.io.pmp_resp(i) := DontCare
  }
  pf2tlbIndexMap.zipWithIndex.foreach{ case (k, i) =>
    dtlb_reqs(k) <> prefetcher.io.tlb_req(i)
    prefetcher.io.pmp_resp(i) := pmp_check(k).resp
  }
  l1_pf_req <> prefetcher.io.l1_pf_to_l1
  outer.l2_pf_sender_opt.foreach(_.out.head._1.addr_valid := prefetcher.io.l1_pf_to_l2.addr_valid)
  outer.l2_pf_sender_opt.foreach(_.out.head._1.addr := prefetcher.io.l1_pf_to_l2.addr)
  outer.l2_pf_sender_opt.foreach(_.out.head._1.pf_source :=  prefetcher.io.l1_pf_to_l2.pf_source)
  outer.l2_pf_sender_opt.foreach(_.out.head._1.pf_en := prefetcher.io.l1_pf_to_l2.pf_en)
  outer.l2_pf_sender_opt.foreach(_.out.head._1.icpOrigin.foreach(_ := prefetcher.io.l1_pf_to_l2.icpOrigin.get))
  outer.l3_pf_sender_opt.foreach(_.out.head._1.addr_valid := prefetcher.io.l1_pf_to_l3.addr_valid)
  outer.l3_pf_sender_opt.foreach(_.out.head._1.addr := prefetcher.io.l1_pf_to_l3.addr)
  outer.l3_pf_sender_opt.foreach(_.out.head._1.pf_source :=  prefetcher.io.l1_pf_to_l3.pf_source)
  outer.l3_pf_sender_opt.foreach(_.out.head._1.pf_en := prefetcher.io.l1_pf_to_l3.pf_en)
  outer.l3_pf_sender_opt.foreach(_.out.head._1.icpOrigin.foreach(_ := prefetcher.io.l1_pf_to_l3.icpOrigin.get))
  XSPerfAccumulate("prefetch_fire_l1", l1_pf_req.fire)
  XSPerfAccumulate("prefetch_fire_l2", outer.l2_pf_sender_opt.map(_.out.head._1.addr_valid).getOrElse(false.B))
  XSPerfAccumulate("prefetch_fire_l3", outer.l3_pf_sender_opt.map(_.out.head._1.addr_valid).getOrElse(false.B))

  /** prefetcher site in L2 */
  dtlb_reqs(L2toL1DTLBPortIndex) <> io.l2_tlb_req
  dtlb_reqs(L2toL1DTLBPortIndex).resp.ready := true.B
  io.l2_pmp_resp := pmp_check(L2toL1DTLBPortIndex).resp

  /** prefetch to l1 req */
  // Stream's confidence is always 1
  // NOTE lx:
  // loadUnits(0) has higher bank conflict and miss queue arb priority than loadUnits(1) and loadUnits(2)
  // when loadUnits(1)/loadUnits(2) stage 0 is busy, hw prefetch will never use that pipeline
  // NOTE lyq:
  // Because all the unfairness between ldu0 and ldu1/2, such as bank conflicts and lower entry priority in MissQueue,
  // belong to the replay channel, whose priority is higher than prefetch channel in loadunit.
  // Therefore, there is no need to distinguish among ldu0, ldu1, and ldu2 if **prefetch-request outstanding <= 1**.

  // move hw prefetch from newLoadUnits to mainPipe, but keep the interface incase further considering
  val canAcceptPrefetch = newLoadUnits.map(i => false.B)

  val toPrefetchValidVec = (0 until LduCnt + HyuCnt).map{ case i =>
    if(i==0) l1_pf_req.valid
    else l1_pf_req.valid && !canAcceptPrefetch.take(i).reduce(_ || _)
  }

  l1_pf_req.ready := dcache.io.prefetch_req.ready
  newLoadUnits.zipWithIndex.foreach { case(u, i) => {
    u.io.prefetchReq.valid <> false.B
    u.io.prefetchReq.bits <> DontCare
  }}

  // move hw prefetch to mainpipe
  dcache.io.prefetch_req.valid <> l1_pf_req.valid
  dcache.io.prefetch_req.bits <> l1_pf_req.bits

  /** l1 pf fuzzer interface */
  val DebugEnableL1PFFuzzer = false
  if (DebugEnableL1PFFuzzer) {
    // l1 pf req fuzzer
    val fuzzer = Module(new L1PrefetchFuzzer())
    fuzzer.io.vaddr := DontCare
    fuzzer.io.paddr := DontCare

    // move hw prefetch to mainpipe
    dcache.io.prefetch_req.valid <> fuzzer.io.req.valid
    dcache.io.prefetch_req.bits <> fuzzer.io.req.bits

    fuzzer.io.req.ready := l1_pf_req.ready
  }

  for (i <- 0 until LduCnt) {
    io.debug_ls.debugLsInfo(i) := newLoadUnits(i).io.debugInfo
  }
  for (i <- 0 until StaCnt) {
    io.debug_ls.debugLsInfo.drop(LduCnt)(i) := storeUnits(i).io.debugInfo
  }

  io.mem_to_ooo.lsTopdownInfo := newLoadUnits.map(_.io.topDownInfo)

  // trigger
  val tdata = RegInit(VecInit(Seq.fill(TriggerNum)(0.U.asTypeOf(new MatchTriggerIO))))
  val tEnable = RegInit(VecInit(Seq.fill(TriggerNum)(false.B)))
  tEnable := csrCtrl.memTrigger.tEnableVec
  when(csrCtrl.memTrigger.tUpdate.valid) {
    tdata(csrCtrl.memTrigger.tUpdate.bits.addr) := csrCtrl.memTrigger.tUpdate.bits.tdata
  }
  val triggerCanRaiseBpExp = csrCtrl.memTrigger.triggerCanRaiseBpExp
  val debugMode = csrCtrl.memTrigger.debugMode

  val backendTriggerTimingVec = VecInit(tdata.map(_.timing))
  val backendTriggerChainVec = VecInit(tdata.map(_.chain))

  XSDebug(tEnable.asUInt.orR, "Debug Mode: At least one store trigger is enabled\n")
  for (j <- 0 until TriggerNum)
    PrintTriggerInfo(tEnable(j), tdata(j))

  val rrBankConflictFastReplay = newLoadUnits.map(_.io.rrBankConflictFastReplay)
  val rrBankConflictFastReplayCandidates = rrBankConflictFastReplay.map(_.candidate)
  val rrBankConflictFastReplayArb = Module(new TwoLevelRRArbiter(Bool(), LduCnt))
  rrBankConflictFastReplayArb.suggestName("rr_bank_conflict_fast_replay_arb")
  rrBankConflictFastReplayArb.io.out.ready := true.B
  rrBankConflictFastReplayArb.io.in.zip(rrBankConflictFastReplayCandidates).foreach { case (in, candidate) =>
    in.valid := candidate
    in.bits := true.B
  }
  val rrBankConflictFastReplayGrant = rrBankConflictFastReplayArb.io.in.map(in => in.valid && in.ready)
  XSError(PopCount(rrBankConflictFastReplayGrant) > 1.U, "only one rr bank conflict fast replay grant is allowed")

  // LoadUnit
  for (i <- 0 until LduCnt) {
    newLoadUnits(i).io.redirect <> redirect
    rrBankConflictFastReplay(i).grant := rrBankConflictFastReplayGrant(i)

    // get input form dispatch
    newLoadUnits(i).io.ldin <> issueLda(i)
    io.mem_to_ooo.ldCancel(i).ld1Cancel := false.B
    io.mem_to_ooo.ldCancel(i).ld2Cancel := newLoadUnits(i).io.cancel
    io.mem_to_ooo.wakeup(i) := newLoadUnits(i).io.wakeup
    io.mem_to_ooo.vldS3WakeUp(i) := newLoadUnits(i).io.vldS3WakeUp

    // Perf-only head/full qualifiers for MDP counters.
    newLoadUnits(i).io.perfRobHeadPtr := io.ooo_to_mem.lsqio.pendingPtr
    newLoadUnits(i).io.robHeadPtr := io.ooo_to_mem.lsqio.pendingPtr
    newLoadUnits(i).io.perfLqHeadPtr := lsq.io.lqDeqPtr
    newLoadUnits(i).io.perfLqFull := lsq.io.lqFull
    newLoadUnits(i).io.specialMode := lsq.io.specialMode

    // software prefetch to frontend (prefetch.i)
    io.ifetchPrefetch(i) <> newLoadUnits(i).io.swInstrPrefetch

    // dcache access
    dcache.io.lsu.load(i) <> newLoadUnits(i).io.dcache
    // forward & NC bypass
    lsq.io.forward(i) <> newLoadUnits(i).io.sqForward
    sbuffer.io.forward(i) <> newLoadUnits(i).io.sbufferForward
    connectSamePort(dcache.io.lsu.forward_mshrStData(i), newLoadUnits(i).io.sbufferForward)
    uncache.io.forward(i) <> newLoadUnits(i).io.uncacheForward
    dcache.io.lsu.forward_D(i) <> newLoadUnits(i).io.tldForward
    dcache.io.lsu.forward_mshr(i) <> newLoadUnits(i).io.mshrForward
    lsq.io.bypass(i) <> newLoadUnits(i).io.uncacheBypass
    // RAW / RAR violation check
    lsq.io.ldu.rawNukeQuery(i) <> newLoadUnits(i).io.rawNukeQuery
    lsq.io.ldu.rarNukeQuery(i) <> newLoadUnits(i).io.rarNukeQuery
    // CSR control signals
    newLoadUnits(i).io.csrCtrl <> csrCtrl
    newLoadUnits(i).io.icpControl.foreach(_ := icpControl.get)
    // dtlb
    newLoadUnits(i).io.tlb <> dtlb_reqs.take(LduCnt)(i)
    // pmp
    newLoadUnits(i).io.pmp <> pmp_check(i).resp
    // st-ld violation query
    newLoadUnits(i).io.staNukeQueryReq <> storeUnits.map(_.io.staNukeQueryReq)

    // load replay
    newLoadUnits(i).io.replay <> lsq.io.replay(i)

    val l2_hint = RegNext(io.l2_hint)

    // L2 Hint for DCache
    dcache.io.l2_hint <> l2_hint

    newLoadUnits(i).io.tlbHint.id := dtlbRepeater.io.hint.get.req(i).id
    newLoadUnits(i).io.tlbHint.full := dtlbRepeater.io.hint.get.req(i).full ||
      tlbreplay_reg(i) || dtlb_ld0_tlbreplay_reg(i)

    // passdown to lsq (load s3)
    lsq.io.ldu.ldin(i) <> newLoadUnits(i).io.lqWrite
    lsq.io.l2_hint <> l2_hint

    lsq.io.tlb_hint <> dtlbRepeater.io.hint.get

    // --------------------------------
    // Load Triggers
    // --------------------------------
    newLoadUnits(i).io.csrTrigger.tdataVec := tdata
    newLoadUnits(i).io.csrTrigger.tEnableVec := tEnable
    newLoadUnits(i).io.csrTrigger.triggerCanRaiseBpExp := triggerCanRaiseBpExp
    newLoadUnits(i).io.csrTrigger.debugMode := debugMode
  }

  lsq.io.fast_tlb_hint <> dtlbRepeater.io.fastHint

  lsq.io.cmoOpReq <> dcache.io.cmoOpReq
  lsq.io.cmoOpResp <> dcache.io.cmoOpResp

  // StoreUnit
  for (i <- 0 until StdCnt) {
    stdExeUnits(i).io.flush <> redirect
    stdExeUnits(i).io.in <> issueStd(i)
    stdExeUnits(i).io.vstdIn := vstdStoreData(i)
    lsq.io.std.storeDataIn(i) := stdExeUnits(i).io.sqData
    stdExeUnits(i).io.sqDeqPtr := lsq.io.sqDeqPtr

    stdExeUnits(i).io.feedBack <> io.mem_to_ooo.stdIqFeedback(i).feedbackSlow

    // std unit does not need fast feedback
    io.mem_to_ooo.stdIqFeedback(i).feedbackFast := DontCare
  }

  for (i <- 0 until StaCnt) {
    val stu = storeUnits(i)

    stu.io.redirect      <> redirect
    stu.io.dcache        <> dcache.io.lsu.sta(i)
    stu.io.feedBackSlow  <> io.mem_to_ooo.staIqFeedback(i).feedbackSlow
    stu.io.stin          <> issueSta(i)
    stu.io.toSqAddr      <> lsq.io.sta.storeAddrIn(i)
    stu.io.toSqAddrRe    <> lsq.io.sta.storeAddrInRe(i)
    stu.io.toUnalignQueue <> lsq.io.sta.unalignQueueReq(i)
    // dtlb
    stu.io.tlb          <> dtlb_st.head.requestor(i)
    stu.io.pmp          <> pmp_check(TlbStartVec(dtlb_st_idx) + i).resp

    // -------------------------
    // Store Triggers
    // -------------------------
    stu.io.csrTrigger.tdataVec := tdata
    stu.io.csrTrigger.tEnableVec := tEnable
    stu.io.csrTrigger.triggerCanRaiseBpExp := triggerCanRaiseBpExp
    stu.io.csrTrigger.debugMode := debugMode

    // prefetch
    stu.io.prefetchReq <> sbuffer.io.store_prefetch(i)

    // store unit does not need fast feedback
    io.mem_to_ooo.staIqFeedback(i).feedbackFast := DontCare

    // 1. sync issue info to store set LFST
    // 2. when store issue, broadcast issued sqPtr to wake up the following insts
    io.mem_to_ooo.updateLFST(i) := stu.io.updateLFST

    // from storeQueue
    stu.io.sqDeqPtr := lsq.io.sqDeqPtr
    stu.io.sqAddrReadyPtr := lsq.io.issuePtrExt
  }

  val sqStoutLatch = Wire(DecoupledIO(new MemToRob(staParams.head)))
  NewPipelineConnect(lsq.io.mmioStout, sqStoutLatch, sqStoutLatch.fire, false.B, Some("sqStout"))
  writebackSta.zipWithIndex.foreach { case (wb, i) =>
    if (i == 0) {
      wb.toRob.valid := storeUnits(i).io.stout.toRob.valid || sqStoutLatch.valid
      wb.toRob.bits := Mux(storeUnits(i).io.stout.toRob.valid, storeUnits(i).io.stout.toRob.bits, sqStoutLatch.bits)
      sqStoutLatch.ready := !storeUnits(i).io.stout.toRob.valid
    } else {
      wb := storeUnits(i).io.stout
    }
  }

  // Uncache
  uncache.io.enableOutstanding := io.ooo_to_mem.csrCtrl.uncacheWriteOutstandingEnable
  uncache.io.hartId := io.hartId
  uncache.io.wfi.wfiReq := io.wfi.wfiReq
  lsq.io.uncacheOutstanding := io.ooo_to_mem.csrCtrl.uncacheWriteOutstandingEnable

  // Lsq
  io.mem_to_ooo.lsqio.mmioBusy   := lsq.io.rob.mmioBusy
  lsq.io.rob.lcommit             := io.ooo_to_mem.lsqio.lcommit
  lsq.io.rob.scommit             := io.ooo_to_mem.lsqio.scommit
  lsq.io.rob.commit              := io.ooo_to_mem.lsqio.commit
  lsq.io.rob.pendingPtr          := io.ooo_to_mem.lsqio.pendingPtr
  lsq.io.rob.pendingPtrNext      := io.ooo_to_mem.lsqio.pendingPtrNext

  //  lsq.io.rob            <> io.lsqio.rob
  lsq.io.enq            <> io.ooo_to_mem.enqLsq
  dcache.io.icpReallocate.foreach(_ := lsq.io.icpReallocate.get)
  lsq.io.wakeupToLRQ <> io.ooo_to_mem.wakeupToLRQ
  lsq.io.wakeupToLRQCancel := wakeupToLRQCancel
  lsq.io.brqRedirect    <> redirect

  // violation rollback
  selectOldestRedirect.io.in.zip(allRedirect).foreach { case (sink, source) =>
    sink.valid := source.valid
    sink.bits  := source.bits
  }
  val oldestRedirect = WireDefault(selectOldestRedirect.io.out)
  // memory replay would not cause IAF/IPF/IGPF
  oldestRedirect.bits.backendIAF := false.B
  oldestRedirect.bits.backendIPF := false.B
  oldestRedirect.bits.backendIGPF := false.B
  io.mem_to_ooo.memoryViolation := oldestRedirect
  io.mem_to_ooo.lsqio.lqCanAccept  := lsq.io.lqCanAccept
  io.mem_to_ooo.lsqio.sqCanAccept  := lsq.io.sqCanAccept
  io.mem_to_ooo.mdpTrain           := lsq.io.mdpTrain

  val s_idle :: s_scalar_uncache :: s_vector_uncache :: Nil = Enum(3)
  val uncacheState = RegInit(s_idle)
  val uncacheReq = Wire(Decoupled(new UncacheWordReq))
  val uncacheIdResp = uncache.io.lsq.idResp
  val uncacheResp = Wire(Decoupled(new UncacheWordResp))

  uncacheReq.bits := DontCare
  uncacheReq.valid := false.B
  uncacheReq.ready := false.B
  uncacheResp.bits := DontCare
  uncacheResp.valid := false.B
  uncacheResp.ready := false.B
  lsq.io.uncache.req.ready := false.B
  lsq.io.uncache.idResp.valid := false.B
  lsq.io.uncache.idResp.bits := DontCare
  lsq.io.uncache.resp.valid := false.B
  lsq.io.uncache.resp.bits := DontCare

  switch (uncacheState) {
    is (s_idle) {
      when (uncacheReq.fire) {
        when (lsq.io.uncache.req.valid) {
          when (!lsq.io.uncache.req.bits.nc || !io.ooo_to_mem.csrCtrl.uncacheWriteOutstandingEnable) {
            uncacheState := s_scalar_uncache
          }
        }.otherwise {
          // val isStore = vsFlowQueue.io.uncache.req.bits.cmd === MemoryOpConstants.M_XWR
          when (!io.ooo_to_mem.csrCtrl.uncacheWriteOutstandingEnable) {
            uncacheState := s_vector_uncache
          }
        }
      }
    }

    is (s_scalar_uncache) {
      when (uncacheResp.fire) {
        uncacheState := s_idle
      }
    }

    is (s_vector_uncache) {
      when (uncacheResp.fire) {
        uncacheState := s_idle
      }
    }
  }

  when (lsq.io.uncache.req.valid) {
    uncacheReq <> lsq.io.uncache.req
  }
  when (io.ooo_to_mem.csrCtrl.uncacheWriteOutstandingEnable) {
    lsq.io.uncache.resp <> uncacheResp
    lsq.io.uncache.idResp <> uncacheIdResp
  }.otherwise {
    when (uncacheState === s_scalar_uncache) {
      lsq.io.uncache.resp <> uncacheResp
      lsq.io.uncache.idResp <> uncacheIdResp
    }
  }
  // delay dcache refill for 1 cycle for better timing
  AddPipelineReg(uncacheReq, uncache.io.lsq.req, false.B)
  AddPipelineReg(uncache.io.lsq.resp, uncacheResp, false.B)

  //lsq.io.refill         := delayedDcacheRefill
  lsq.io.release        := dcache.io.lsu.release
  io.mem_to_ooo.lsqio.toLsqEnqCtrl <> lsq.io.toLsqEnqCtrl
  // Todo: assign these
  io.mem_to_ooo.sqDeqPtr := lsq.io.sqDeqPtr
  io.mem_to_ooo.lqDeqPtr := lsq.io.lqDeqPtr
  lsq.io.loadWakeup := dcache.io.lsu.loadWakeup

  // LSQ to store buffer
  lsq.io.sbuffer        <> sbuffer.io.in
  lsq.io.sqEmpty        <> sbuffer.io.sqempty
  sbuffer.io.physicalStoreQueueFull := lsq.io.physicalStoreQueueFull
  dcache.io.force_write := lsq.io.force_write

  // Initialize when unenabled difftest.
  sbuffer.io.diffStore := DontCare
  lsq.io.diffStore.foreach(_ := DontCare)
  io.mem_to_ooo.storeDebugInfo := DontCare
  // store event difftest information
  if (env.EnableDifftest) {
    // diffStoreEvent for vSegment, cacheableStore and ncStore
    (0 until EnsbufferWidth).foreach{i =>
      sbuffer.io.diffStore.diffInfo(i) := lsq.io.diffStore.get.diffInfo(i)
      sbuffer.io.diffStore.cacheableStore(i) := lsq.io.diffStore.get.cacheableStore(i)
      sbuffer.io.diffStore.ncStore := lsq.io.diffStore.get.ncStore
      io.mem_to_ooo.storeDebugInfo(i).robidx := sbuffer.io.diffStore.diffInfo(i).uop.robIdx
      sbuffer.io.diffStore.diffInfo(i).uop.pc := io.mem_to_ooo.storeDebugInfo(i).pc
      sbuffer.io.diffStoreOffset.get(i) := io.mem_to_ooo.storeDebugInfo(i).storeOffset.get
      sbuffer.io.diffStorePreCommit.get(i) := io.mem_to_ooo.storeDebugInfo(i).preCommit.get
    }
  }

  // Sbuffer
  sbuffer.io.csrCtrl    <> csrCtrl
  sbuffer.io.dcache     <> dcache.io.lsu.store
  sbuffer.io.mshr_store_empty := dcache.io.mshr_store_empty
  sbuffer.io.memSetPattenDetected := dcache.io.memSetPattenDetected
  sbuffer.io.force_write <> lsq.io.force_write
  // flush sbuffer
  val cmoFlush = lsq.io.flushSbuffer.valid
  val fenceFlush = io.ooo_to_mem.flushSb
  val atomicsFlush = atomicsUnit.io.flush_sbuffer.valid
  val stIsEmpty = sbuffer.io.flush.empty && uncache.io.flush.empty
  io.mem_to_ooo.sbIsEmpty := RegNext(stIsEmpty)

  // if both of them tries to flush sbuffer at the same time
  // something must have gone wrong
  assert(!(fenceFlush && atomicsFlush && cmoFlush))
  sbuffer.io.flush.valid := RegNext(fenceFlush || atomicsFlush || cmoFlush)
  sbuffer.io.flush.isCmo := RegNext(cmoFlush)
  uncache.io.flush.valid := sbuffer.io.flush.valid

  // AtomicsUnit: AtomicsUnit will override other control signials,
  // as atomics insts (LR/SC/AMO) will block the pipeline
  val s_normal +: s_atomics = Enum(StaCnt + 1)
  val state = RegInit(s_normal)

  val st_atomics = Seq.tabulate(StaCnt)(i =>
    issueSta(i).valid && FuType.storeIsAMO(issueSta(i).bits.fuType)
  )

  for (i <- 0 until StaCnt) when(st_atomics(i)) {
    issueSta(i).ready := atomicsUnit.io.in.ready
    storeUnits(i).io.stin.valid := false.B

    state := s_atomics(i)
  }
  when (atomicsUnit.io.out.toRob.valid) {
    state := s_normal
  }

  atomicsUnit.io.in.valid := st_atomics.reduce(_ || _)
  atomicsUnit.io.in.bits := Mux1H(st_atomics, issueSta.map(_.bits))
  atomicsUnit.io.storeDataIn.zipWithIndex.foreach { case (stdin, i) =>
    stdin := stdExeUnits(i).io.atomicData
  }
  atomicsUnit.io.redirect <> redirect

  // TODO: complete amo's pmp support
  val amoTlb = dtlb_ld(0).requestor(0)
  atomicsUnit.io.dtlb.resp.valid := false.B
  atomicsUnit.io.dtlb.resp.bits  := DontCare
  atomicsUnit.io.dtlb.req.ready  := amoTlb.req.ready
  atomicsUnit.io.pmpResp := pmp_check(0).resp

  atomicsUnit.io.dcache <> dcache.io.lsu.atomics
  atomicsUnit.io.flush_sbuffer.empty := stIsEmpty

  atomicsUnit.io.csrCtrl := csrCtrl

  // for atomicsUnit, it uses loadUnit(0)'s TLB port

  when (state =/= s_normal) {
    // use load_0's TLB
    atomicsUnit.io.dtlb <> amoTlb

    // hw prefetch should be disabled while executing atomic insts
    newLoadUnits.foreach(_.io.prefetchReq.valid := false.B)

    // make sure there's no in-flight uops in load unit
    assert(!newLoadUnits(0).io.ldout.toRob.valid)
  }

  lsq.io.flushSbuffer.empty := sbuffer.io.sbempty

  for (i <- 0 until StaCnt) {
    when (state === s_atomics(i)) {
      io.mem_to_ooo.staIqFeedback(i).feedbackSlow := atomicsUnit.io.feedbackSlow
      assert(!storeUnits(i).io.feedBackSlow.valid)
    }
  }

  exceptionInfoGen.io.redirect          <> redirect
  exceptionInfoGen.io.fromCsr           <> tlbcsr
  io.mem_to_ooo.lsqio.vaddr             := RegNext(exceptionInfoGen.io.exceptionInfo.vaddr)
  io.mem_to_ooo.lsqio.vl                := RegNext(exceptionInfoGen.io.exceptionInfo.vl)
  io.mem_to_ooo.lsqio.vstart            := RegNext(exceptionInfoGen.io.exceptionInfo.vstart)
  io.mem_to_ooo.lsqio.isForVSnonLeafPTE := RegNext(exceptionInfoGen.io.exceptionInfo.isForVSnonLeafPTE)
  io.mem_to_ooo.lsqio.gpaddr            := RegNext(exceptionInfoGen.io.exceptionInfo.gpaddr)

  val exceptionInfo = newLoadUnits.map(_.io.exceptionInfo) ++ storeUnits.map(_.io.exceptionInfo) ++
    Seq(lsq.io.stExceptionInfo) ++ Seq(lsq.io.ldExceptionInfo) ++
    Seq(atomicsUnit.io.exceptionInfo)

  exceptionInfoGen.io.req.zip(exceptionInfo).map{case (sink, source) =>
    sink := source
  }

  io.mem_to_ooo.topToBackendBypass match { case x =>
    x.hartId            := io.hartId
    x.l2FlushDone       := RegNext(io.l2_flush_done)
    x.externalInterrupt.msip  := RegNext(outer.clint_int_sink.in.head._1(0))
    x.externalInterrupt.mtip  := RegNext(outer.clint_int_sink.in.head._1(1))
    x.externalInterrupt.meip  := RegNext(outer.plic_int_sink.in.head._1(0))
    x.externalInterrupt.seip  := RegNext(outer.plic_int_sink.in.last._1(0))
    x.externalInterrupt.debug := RegNext(outer.debug_int_sink.in.head._1(0))
    x.externalInterrupt.nmi.nmi_31 := RegNext(outer.nmi_int_sink.in.head._1(0) | outer.beu_local_int_sink.in.head._1(0))
    x.externalInterrupt.nmi.nmi_43 := RegNext(outer.nmi_int_sink.in.head._1(1))
    x.msiInfo           := DelayNWithValid(io.fromTopToBackend.msiInfo, 1)
    x.teemsiInfo zip io.fromTopToBackend.teemsiInfo foreach { case (x_teemsiInfo, io_teemsiInfo) =>
      x_teemsiInfo        := DelayNWithValid(io_teemsiInfo, 1)
    }
    x.clintTime         := DelayNWithValid(io.fromTopToBackend.clintTime, 1)
    x.reset_mtvec.foreach(_ := io.fromTopToBackend.reset_mtvec.get)
  }

  io.memInfo.sqFull := RegNext(lsq.io.sqFull)
  io.memInfo.lqFull := RegNext(lsq.io.lqFull)
  io.memInfo.dcacheMSHRFull := RegNext(dcache.io.mshrFull)

  io.inner_hartId := io.hartId
  io.inner_reset_vector := RegNext(io.outer_reset_vector)
  io.outer_cpu_wfi := RegNext(io.ooo_to_mem.backendToTopBypass.cpuWfi)
  io.outer_l2_flush_en := io.ooo_to_mem.csrCtrl.flushL2Enable
  io.outer_power_down_en := io.ooo_to_mem.csrCtrl.powerDownEnable
  io.outer_cpu_critical_error := RegNext(io.ooo_to_mem.backendToTopBypass.cpuCriticalError, false.B)
  io.outer_msi_ack := io.ooo_to_mem.backendToTopBypass.msiAck
  io.outer_teemsi_ack zip io.ooo_to_mem.backendToTopBypass.teemsiAck foreach { case (teemsi_ack, teemsiAck) =>
    teemsi_ack := teemsiAck
  }
  io.outer_beu_errors_icache := RegNext(io.inner_beu_errors_icache)
  io.inner_hc_perfEvents <> RegNext(io.outer_hc_perfEvents)
  io.outer_l2PfCtrl := DelayN(io.ooo_to_mem.csrCtrl.pfCtrl.toL2PrefetchCtrl(), 2)

  // reset tree of MemBlock
  if (p(DebugOptionsKey).ResetGen) {
    val leftResetTree = ResetGenNode(
      Seq(
        ModuleNode(ptw)
      )
      ++ (if (!coreParams.softPTW) Seq(ModuleNode(ptw_to_l2_buffer)) else Seq())
      ++ Seq(
        ModuleNode(lsq),
        ModuleNode(dtlb_st_tlb_st),
        ModuleNode(dtlb_prefetch_tlb_prefetch),
        ModuleNode(pmp)
      )
      ++ pmp_checkers.map(ModuleNode(_))
      ++ Seq(ModuleNode(prefetcher))
    )
    val rightResetTree = ResetGenNode(
      Seq(
        ModuleNode(sbuffer),
        ModuleNode(dtlb_ld_tlb_ld),
        ModuleNode(dcache),
        CellNode(io.reset_backend)
      )
    )
    ResetGen(leftResetTree, reset, sim = false, io.dft_reset)
    ResetGen(rightResetTree, reset, sim = false, io.dft_reset)
  } else {
    io.reset_backend := DontCare
  }
  io.resetInFrontendBypass.toL2Top := io.resetInFrontendBypass.fromFrontend
  // trace interface
  val traceToL2Top = io.traceCoreInterfaceBypass.toL2Top
  val traceFromBackend = io.traceCoreInterfaceBypass.fromBackend
  traceFromBackend.fromEncoder := RegNext(traceToL2Top.fromEncoder)
  traceToL2Top.toEncoder.trap  := RegEnable(
    traceFromBackend.toEncoder.trap,
    traceFromBackend.toEncoder.groups(0).valid && Itype.isTrap(traceFromBackend.toEncoder.groups(0).bits.itype)
  )
  traceToL2Top.toEncoder.priv := RegEnable(
    traceFromBackend.toEncoder.priv,
    traceFromBackend.toEncoder.groups(0).valid
  )
  traceToL2Top.toEncoder.mstatus := RegNext(traceFromBackend.toEncoder.mstatus)
  (0 until TraceGroupNum).foreach { i =>
    traceToL2Top.toEncoder.groups(i).valid := RegNext(traceFromBackend.toEncoder.groups(i).valid, false.B)
    traceToL2Top.toEncoder.groups(i).bits.iretire := RegNext(traceFromBackend.toEncoder.groups(i).bits.iretire)
    traceToL2Top.toEncoder.groups(i).bits.itype := RegNext(traceFromBackend.toEncoder.groups(i).bits.itype)
    traceToL2Top.toEncoder.groups(i).bits.ilastsize := RegEnable(
      traceFromBackend.toEncoder.groups(i).bits.ilastsize,
      traceFromBackend.toEncoder.groups(i).valid
    )
    traceToL2Top.toEncoder.groups(i).bits.iaddr := RegEnable(
      traceFromBackend.toEncoder.groups(i).bits.iaddr,
      traceFromBackend.toEncoder.groups(i).valid
    ) + (RegEnable(
      traceFromBackend.toEncoder.groups(i).bits.ftqOffset.getOrElse(0.U),
      traceFromBackend.toEncoder.groups(i).valid
    ) << instOffsetBits)
  }

  // top-down info
  dcache.io.debugTopDown.robHeadVaddr := io.debugTopDown.robHeadVaddr
  dtlbRepeater.io.debugTopDown.robHeadVaddr := io.debugTopDown.robHeadVaddr
  lsq.io.debugTopDown.robHeadVaddr := io.debugTopDown.robHeadVaddr
  io.debugTopDown.toCore.robHeadMissInDCache := dcache.io.debugTopDown.robHeadMissInDCache
  io.debugTopDown.toCore.robHeadTlbReplay := lsq.io.debugTopDown.robHeadTlbReplay
  io.debugTopDown.toCore.robHeadTlbMiss := lsq.io.debugTopDown.robHeadTlbMiss
  io.debugTopDown.toCore.robHeadLoadVio := lsq.io.debugTopDown.robHeadLoadVio
  io.debugTopDown.toCore.robHeadLoadMSHR := lsq.io.debugTopDown.robHeadLoadMSHR
  dcache.io.debugTopDown.robHeadOtherReplay := lsq.io.debugTopDown.robHeadOtherReplay
  dcache.io.debugRolling := io.debugRolling

  io.topDownInfo.toBackend.replayAllocate := lsq.io.replayAllocate
  io.topDownInfo.toBackend.sqFull  := lsq.io.sqFull
  io.topDownInfo.toBackend.sbFull  := sbuffer.io.sbFull
  io.topDownInfo.toBackend.l1Miss := dcache.io.l1Miss
  io.topDownInfo.toBackend.l2TopMiss.l2Miss := RegNext(io.topDownInfo.fromL2Top.l2Miss)
  io.topDownInfo.toBackend.l2TopMiss.l3Miss := RegNext(io.topDownInfo.fromL2Top.l3Miss)

  val ldDeqCount = PopCount(issueLda.map(_.valid))
  val stDeqCount = PopCount(issueSta.take(StaCnt).map(_.valid))
  val iqDeqCount = ldDeqCount +& stDeqCount
  val s2LoadRRBankConflictCount = PopCount(dcache.io.lsu.load.map(_.s2_rr_bank_conflict))
  val rrBankConflictFastReplayPerfStatus = rrBankConflictFastReplay.map(_.perfStatus)
  val rrBankConflictFastReplayS3Denied =
    rrBankConflictFastReplayPerfStatus.map(s => s.s3Candidate && !s.s3Grant)
  val rrBankConflictFastReplayS3GrantedNotFire =
    rrBankConflictFastReplayPerfStatus.map(s => s.s3Candidate && s.s3Grant && !s.s3Fire)
  val rrBankConflictFastReplayS3DeniedS0Ready =
    rrBankConflictFastReplayS3Denied.zip(rrBankConflictFastReplayPerfStatus).map {
      case (denied, s) => denied && s.s0Ready
    }

  val rrBankConflictFastReplayPerfEvents = Seq(
    ("s2_candidate", rrBankConflictFastReplayPerfStatus.map(_.s3Candidate), true), // s2 generate, s3 use
    ("s2_arbiter_grant", rrBankConflictFastReplayPerfStatus.map(_.s3Grant), true), // s2 generate, s3 use
    ("s2_arbiter_denied", rrBankConflictFastReplayS3Denied, false), // s2 generate, s3 use
    ("s3_fire", rrBankConflictFastReplayPerfStatus.map(_.s3Fire), true),
    ("s3_granted_not_fire", rrBankConflictFastReplayS3GrantedNotFire, true),
    ("s3_arbiter_denied_s0_ready", rrBankConflictFastReplayS3DeniedS0Ready, false)
  )
  XSPerfAccumulate("load_iq_deq_count", ldDeqCount)
  XSPerfHistogram("load_iq_deq_count", ldDeqCount, true.B, 0, LdExuCnt + 1)
  XSPerfAccumulate("store_iq_deq_count", stDeqCount)
  XSPerfHistogram("store_iq_deq_count", stDeqCount, true.B, 0, StAddrCnt + 1)
  XSPerfAccumulate("ls_iq_deq_count", iqDeqCount)
  XSPerfAccumulate("s2_load_rr_bank_conflict_ge2", s2LoadRRBankConflictCount > 1.U)
  XSPerfAccumulate("s2_load_rr_bank_conflict_eq2", s2LoadRRBankConflictCount === 2.U)
  XSPerfAccumulate("s2_load_rr_bank_conflict_eq3", s2LoadRRBankConflictCount === 3.U)

  rrBankConflictFastReplayPerfEvents.foreach { case (name, events, hasTotal) =>
    if (hasTotal) {
      XSPerfAccumulate(s"rr_bank_conflict_fast_replay_$name", PopCount(events))
    }
    events.zipWithIndex.foreach { case (event, i) =>
      XSPerfAccumulate(s"rr_bank_conflict_fast_replay_${name}_$i", event)
    }
  }

  val perfMdpAddr = newLoadUnits.map(_.io.perfMdpAddr)
  val perfLoadUnitMdpNonStrictAddrHit = PopCount(perfMdpAddr.map(_.loadUnitNonStrictHit))
  val perfLoadUnitMdpNonStrictAddrMiss = PopCount(perfMdpAddr.map(_.loadUnitNonStrictMiss))
  val perfLoadUnitMdpStrictAddrHit = PopCount(perfMdpAddr.map(_.loadUnitStrictHit))
  val perfLoadUnitMdpStrictAddrMiss = PopCount(perfMdpAddr.map(_.loadUnitStrictMiss))
  val perfReplayMdpNonStrictAddrHit = PopCount(perfMdpAddr.map(_.replayNonStrictHit))
  val perfReplayMdpNonStrictAddrMiss = PopCount(perfMdpAddr.map(_.replayNonStrictMiss))
  val perfReplayMdpStrictAddrHit = PopCount(perfMdpAddr.map(_.replayStrictHit))
  val perfReplayMdpStrictAddrMiss = PopCount(perfMdpAddr.map(_.replayStrictMiss))
  val perfMdpWaitStoreRetired = PopCount(perfMdpAddr.map(_.waitStoreRetired))
  val perfLoadUnitMdpAddrHit = perfLoadUnitMdpNonStrictAddrHit +& perfLoadUnitMdpStrictAddrHit
  val perfLoadUnitMdpAddrMiss = perfLoadUnitMdpNonStrictAddrMiss +& perfLoadUnitMdpStrictAddrMiss
  val perfReplayMdpAddrHit = perfReplayMdpNonStrictAddrHit +& perfReplayMdpStrictAddrHit
  val perfReplayMdpAddrMiss = perfReplayMdpNonStrictAddrMiss +& perfReplayMdpStrictAddrMiss
  val perfMdpSuccessNonStrictAddrHit = perfLoadUnitMdpNonStrictAddrHit +& perfReplayMdpNonStrictAddrHit
  val perfMdpSuccessNonStrictAddrMiss = perfLoadUnitMdpNonStrictAddrMiss +& perfReplayMdpNonStrictAddrMiss
  val perfMdpSuccessStrictAddrHit = perfLoadUnitMdpStrictAddrHit +& perfReplayMdpStrictAddrHit
  val perfMdpSuccessStrictAddrMiss = perfLoadUnitMdpStrictAddrMiss +& perfReplayMdpStrictAddrMiss
  val perfMdpSuccessAddrHit = perfMdpSuccessNonStrictAddrHit +& perfMdpSuccessStrictAddrHit
  val perfMdpSuccessAddrMiss = perfMdpSuccessNonStrictAddrMiss +& perfMdpSuccessStrictAddrMiss

  val perfLoadUnitMdpNonStrictAddrHitRobHead =
    PopCount(perfMdpAddr.map(e => e.loadUnitNonStrictHit && e.perfAtRobHead))
  val perfLoadUnitMdpNonStrictAddrMissRobHead =
    PopCount(perfMdpAddr.map(e => e.loadUnitNonStrictMiss && e.perfAtRobHead))
  val perfLoadUnitMdpStrictAddrHitRobHead =
    PopCount(perfMdpAddr.map(e => e.loadUnitStrictHit && e.perfAtRobHead))
  val perfLoadUnitMdpStrictAddrMissRobHead =
    PopCount(perfMdpAddr.map(e => e.loadUnitStrictMiss && e.perfAtRobHead))
  val perfReplayMdpNonStrictAddrHitRobHead =
    PopCount(perfMdpAddr.map(e => e.replayNonStrictHit && e.perfAtRobHead))
  val perfReplayMdpNonStrictAddrMissRobHead =
    PopCount(perfMdpAddr.map(e => e.replayNonStrictMiss && e.perfAtRobHead))
  val perfReplayMdpStrictAddrHitRobHead =
    PopCount(perfMdpAddr.map(e => e.replayStrictHit && e.perfAtRobHead))
  val perfReplayMdpStrictAddrMissRobHead =
    PopCount(perfMdpAddr.map(e => e.replayStrictMiss && e.perfAtRobHead))
  val perfLoadUnitMdpAddrHitRobHead =
    perfLoadUnitMdpNonStrictAddrHitRobHead +& perfLoadUnitMdpStrictAddrHitRobHead
  val perfLoadUnitMdpAddrMissRobHead =
    perfLoadUnitMdpNonStrictAddrMissRobHead +& perfLoadUnitMdpStrictAddrMissRobHead
  val perfReplayMdpAddrHitRobHead =
    perfReplayMdpNonStrictAddrHitRobHead +& perfReplayMdpStrictAddrHitRobHead
  val perfReplayMdpAddrMissRobHead =
    perfReplayMdpNonStrictAddrMissRobHead +& perfReplayMdpStrictAddrMissRobHead
  val perfMdpSuccessNonStrictAddrHitRobHead =
    perfLoadUnitMdpNonStrictAddrHitRobHead +& perfReplayMdpNonStrictAddrHitRobHead
  val perfMdpSuccessNonStrictAddrMissRobHead =
    perfLoadUnitMdpNonStrictAddrMissRobHead +& perfReplayMdpNonStrictAddrMissRobHead
  val perfMdpSuccessStrictAddrHitRobHead =
    perfLoadUnitMdpStrictAddrHitRobHead +& perfReplayMdpStrictAddrHitRobHead
  val perfMdpSuccessStrictAddrMissRobHead =
    perfLoadUnitMdpStrictAddrMissRobHead +& perfReplayMdpStrictAddrMissRobHead
  val perfMdpSuccessAddrHitRobHead =
    perfMdpSuccessNonStrictAddrHitRobHead +& perfMdpSuccessStrictAddrHitRobHead
  val perfMdpSuccessAddrMissRobHead =
    perfMdpSuccessNonStrictAddrMissRobHead +& perfMdpSuccessStrictAddrMissRobHead

  val perfReplayMdpNonStrictAddrHitLqHeadFull =
    PopCount(perfMdpAddr.map(e => e.replayNonStrictHit && e.perfAtLqHead && e.perfLqFull))
  val perfReplayMdpNonStrictAddrMissLqHeadFull =
    PopCount(perfMdpAddr.map(e => e.replayNonStrictMiss && e.perfAtLqHead && e.perfLqFull))
  val perfReplayMdpStrictAddrHitLqHeadFull =
    PopCount(perfMdpAddr.map(e => e.replayStrictHit && e.perfAtLqHead && e.perfLqFull))
  val perfReplayMdpStrictAddrMissLqHeadFull =
    PopCount(perfMdpAddr.map(e => e.replayStrictMiss && e.perfAtLqHead && e.perfLqFull))
  val perfReplayMdpAddrHitLqHeadFull =
    perfReplayMdpNonStrictAddrHitLqHeadFull +& perfReplayMdpStrictAddrHitLqHeadFull
  val perfReplayMdpAddrMissLqHeadFull =
    perfReplayMdpNonStrictAddrMissLqHeadFull +& perfReplayMdpStrictAddrMissLqHeadFull

  XSPerfAccumulate("loadunit_mdp_hit_addr_hit", perfLoadUnitMdpAddrHit)
  XSPerfAccumulate("loadunit_mdp_hit_addr_miss", perfLoadUnitMdpAddrMiss)
  XSPerfAccumulate("loadunit_mdp_hit_non_strict_addr_hit", perfLoadUnitMdpNonStrictAddrHit)
  XSPerfAccumulate("loadunit_mdp_hit_non_strict_addr_miss", perfLoadUnitMdpNonStrictAddrMiss)
  XSPerfAccumulate("loadunit_mdp_hit_strict_addr_hit", perfLoadUnitMdpStrictAddrHit)
  XSPerfAccumulate("loadunit_mdp_hit_strict_addr_miss", perfLoadUnitMdpStrictAddrMiss)
  XSPerfAccumulate("replay_mdp_hit_addr_hit", perfReplayMdpAddrHit)
  XSPerfAccumulate("replay_mdp_hit_addr_miss", perfReplayMdpAddrMiss)
  XSPerfAccumulate("replay_mdp_hit_non_strict_addr_hit", perfReplayMdpNonStrictAddrHit)
  XSPerfAccumulate("replay_mdp_hit_non_strict_addr_miss", perfReplayMdpNonStrictAddrMiss)
  XSPerfAccumulate("replay_mdp_hit_strict_addr_hit", perfReplayMdpStrictAddrHit)
  XSPerfAccumulate("replay_mdp_hit_strict_addr_miss", perfReplayMdpStrictAddrMiss)
  XSPerfAccumulate("mdp_hit_addr_hit", perfMdpSuccessAddrHit)
  XSPerfAccumulate("mdp_hit_addr_miss", perfMdpSuccessAddrMiss)
  XSPerfAccumulate("mdp_hit_non_strict_addr_hit", perfMdpSuccessNonStrictAddrHit)
  XSPerfAccumulate("mdp_hit_non_strict_addr_miss", perfMdpSuccessNonStrictAddrMiss)
  XSPerfAccumulate("mdp_hit_strict_addr_hit", perfMdpSuccessStrictAddrHit)
  XSPerfAccumulate("mdp_hit_strict_addr_miss", perfMdpSuccessStrictAddrMiss)
  XSPerfAccumulate("mdp_wait_store_retired", perfMdpWaitStoreRetired)
  XSPerfAccumulate("loadunit_mdp_hit_addr_hit_rob_head", perfLoadUnitMdpAddrHitRobHead)
  XSPerfAccumulate("loadunit_mdp_hit_addr_miss_rob_head", perfLoadUnitMdpAddrMissRobHead)
  XSPerfAccumulate("loadunit_mdp_hit_non_strict_addr_hit_rob_head", perfLoadUnitMdpNonStrictAddrHitRobHead)
  XSPerfAccumulate("loadunit_mdp_hit_non_strict_addr_miss_rob_head", perfLoadUnitMdpNonStrictAddrMissRobHead)
  XSPerfAccumulate("loadunit_mdp_hit_strict_addr_hit_rob_head", perfLoadUnitMdpStrictAddrHitRobHead)
  XSPerfAccumulate("loadunit_mdp_hit_strict_addr_miss_rob_head", perfLoadUnitMdpStrictAddrMissRobHead)
  XSPerfAccumulate("replay_mdp_hit_addr_hit_rob_head", perfReplayMdpAddrHitRobHead)
  XSPerfAccumulate("replay_mdp_hit_addr_miss_rob_head", perfReplayMdpAddrMissRobHead)
  XSPerfAccumulate("replay_mdp_hit_non_strict_addr_hit_rob_head", perfReplayMdpNonStrictAddrHitRobHead)
  XSPerfAccumulate("replay_mdp_hit_non_strict_addr_miss_rob_head", perfReplayMdpNonStrictAddrMissRobHead)
  XSPerfAccumulate("replay_mdp_hit_strict_addr_hit_rob_head", perfReplayMdpStrictAddrHitRobHead)
  XSPerfAccumulate("replay_mdp_hit_strict_addr_miss_rob_head", perfReplayMdpStrictAddrMissRobHead)
  XSPerfAccumulate("mdp_hit_addr_hit_rob_head", perfMdpSuccessAddrHitRobHead)
  XSPerfAccumulate("mdp_hit_addr_miss_rob_head", perfMdpSuccessAddrMissRobHead)
  XSPerfAccumulate("mdp_hit_non_strict_addr_hit_rob_head", perfMdpSuccessNonStrictAddrHitRobHead)
  XSPerfAccumulate("mdp_hit_non_strict_addr_miss_rob_head", perfMdpSuccessNonStrictAddrMissRobHead)
  XSPerfAccumulate("mdp_hit_strict_addr_hit_rob_head", perfMdpSuccessStrictAddrHitRobHead)
  XSPerfAccumulate("mdp_hit_strict_addr_miss_rob_head", perfMdpSuccessStrictAddrMissRobHead)
  XSPerfAccumulate("replay_mdp_hit_addr_hit_lq_head_full", perfReplayMdpAddrHitLqHeadFull)
  XSPerfAccumulate("replay_mdp_hit_addr_miss_lq_head_full", perfReplayMdpAddrMissLqHeadFull)
  XSPerfAccumulate("replay_mdp_hit_non_strict_addr_hit_lq_head_full", perfReplayMdpNonStrictAddrHitLqHeadFull)
  XSPerfAccumulate("replay_mdp_hit_non_strict_addr_miss_lq_head_full", perfReplayMdpNonStrictAddrMissLqHeadFull)
  XSPerfAccumulate("replay_mdp_hit_strict_addr_hit_lq_head_full", perfReplayMdpStrictAddrHitLqHeadFull)
  XSPerfAccumulate("replay_mdp_hit_strict_addr_miss_lq_head_full", perfReplayMdpStrictAddrMissLqHeadFull)

  val pfevent = Module(new PFEvent)
  pfevent.io.distributeCsr := csrCtrl.distributeCsr
  val csrevents = pfevent.io.hpmevent.slice(16,24)

  val perfFromUnits = (newLoadUnits ++ Seq(sbuffer, lsq, dcache)).flatMap(_.getPerfEvents)
  val perfFromTLB = perfEventsDTLBld ++ perfEventsDTLBst
  val perfFromPTW = perfEventsPTW.map(x => ("PTW_" + x._1, x._2))
  val perfBlock     = Seq(("ldDeqCount", ldDeqCount),
                          ("stDeqCount", stDeqCount))
  // let index = 0 be no event
  val allPerfEvents = Seq(("noEvent", 0.U)) ++ perfFromUnits ++ perfFromTLB ++ perfFromPTW ++ perfBlock

  if (printEventCoding) {
    for (((name, inc), i) <- allPerfEvents.zipWithIndex) {
      println("MemBlock perfEvents Set", name, inc, i)
    }
  }

  val allPerfInc = allPerfEvents.map(_._2.asTypeOf(new PerfEvent))
  val perfEvents = HPerfMonitor(csrevents, allPerfInc).getPerfEvents
  generatePerfEvent()

  private val mbistPl = MbistPipeline.PlaceMbistPipeline(Int.MaxValue, "MbistPipeMemBlk", hasMbist)
  private val mbistIntf = if(hasMbist) {
    val params = mbistPl.get.nodeParams
    val intf = Some(Module(new MbistInterface(
      params = Seq(params),
      ids = Seq(mbistPl.get.childrenIds),
      name = s"MbistIntfMemBlk",
      pipelineNum = 1
    )))
    intf.get.toPipeline.head <> mbistPl.get.mbist
    mbistPl.get.registerCSV(intf.get.info, "MbistMemBlk")
    intf.get.mbist := DontCare
    dontTouch(intf.get.mbist)
    //TODO: add mbist controller connections here
    intf
  } else {
    None
  }
  private val sigFromSrams = if (hasDFT) Some(SramHelper.genBroadCastBundleTop()) else None
  private val cg = ClockGate.genTeSrc
  dontTouch(cg)

  if (hasMbist) {
    cg.cgen := io.dft.get.cgen
  } else {
    cg.cgen := false.B
  }

  // sram debug
  sigFromSrams.foreach({ case sig => sig := DontCare })
  sigFromSrams.zip(io.dft).foreach {
    case (sig, dft) =>
      if (hasMbist) {
        sig.ram_hold := dft.ram_hold
        sig.ram_bypass := dft.ram_bypass
        sig.ram_bp_clken := dft.ram_bp_clken
        sig.ram_aux_clk := dft.ram_aux_clk
        sig.ram_aux_ckbp := dft.ram_aux_ckbp
        sig.ram_mcp_hold := dft.ram_mcp_hold
        sig.cgen := dft.cgen
      }
      if (hasSramCtl) {
        sig.ram_ctl := dft.ram_ctl
      }
  }
  io.dft_frnt.zip(sigFromSrams).foreach({ case (a, b) => a := b })
  io.dft_reset_frnt.zip(io.dft_reset).foreach({ case (a, b) => a := b })
  io.dft_bcknd.zip(sigFromSrams).foreach({ case (a, b) => a := b })
  io.dft_reset_bcknd.zip(io.dft_reset).foreach({ case (a, b) => a := b })
}

class MemBlock()(implicit p: Parameters) extends LazyModule
  with HasXSParameter {
  override def shouldBeInlined: Boolean = false

  val inner = LazyModule(new MemBlockInlined())

  lazy val module = new MemBlockImp(this)
}

class MemBlockImp(wrapper: MemBlock) extends LazyModuleImp(wrapper) {
  val io = IO(wrapper.inner.module.io.cloneType)
  val io_perf = IO(wrapper.inner.module.io_perf.cloneType)
  io <> wrapper.inner.module.io
  io_perf <> wrapper.inner.module.io_perf

  if (p(DebugOptionsKey).ResetGen) {
    ResetGen(
      ResetGenNode(Seq(ModuleNode(wrapper.inner.module))),
      reset, sim = false, io.dft_reset
    )
  }
}
