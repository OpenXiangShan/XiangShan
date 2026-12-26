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

package xiangshan

import org.chipsalliance.cde.config
import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import device.reri.XSRERIErrors
import xscache.coupledL2.{L2ToL1PfCtrl, PrefetchCtrlFromCore}
import freechips.rocketchip.diplomacy.{BundleBridgeSource, LazyModule, LazyModuleImp}
import freechips.rocketchip.tile.HasFPUParameters
import system.HasSoCParameter
import utils._
import utility._
import utility.mbist.{MbistInterface, MbistPipeline}
import utility.sram.{SramBroadcastBundle, SramHelper}
import xiangshan.frontend._
import xiangshan.backend._
import xiangshan.backend.Bundles._
import xiangshan.backend.fu.PMPRespBundle
import xiangshan.backend.trace.TraceCoreInterface
import xiangshan.mem._
import xiangshan.cache.mmu._
import xiangshan.cache.mmu.TlbRequestIO
import scala.collection.mutable.ListBuffer

abstract class XSModule(implicit val p: Parameters) extends Module
  with HasXSParameter
  with HasFPUParameters

//remove this trait after impl module logic
trait NeedImpl {
  this: RawModule =>
  protected def IO[T <: Data](iodef: T): T = {
    println(s"[Warn]: (${this.name}) please reomve 'NeedImpl' after implement this module")
    val io = chisel3.IO(iodef)
    io <> DontCare
    io
  }
}

abstract class XSBundle(implicit val p: Parameters) extends Bundle
  with HasXSParameter

abstract class XSCoreBase()(implicit p: config.Parameters) extends LazyModule
  with HasXSParameter
{
  override def shouldBeInlined: Boolean = false
  // outer facing nodes
  val frontend = LazyModule(new Frontend())
  val csrOut = BundleBridgeSource(Some(() => new DistributedCSRIO()))
  val backend = LazyModule(new Backend(backendParams))

  val memBlock = LazyModule(new MemBlock)

  memBlock.inner.frontendBridge.icache_node := frontend.inner.icache.clientNode
  memBlock.inner.frontendBridge.instr_uncache_node := frontend.inner.instrUncache.clientNode
  if (icacheCtrlEnabled) {
    frontend.inner.icache.ctrlUnitOpt.get.node := memBlock.inner.frontendBridge.icachectrl_node
  }
}

class XSCore()(implicit p: config.Parameters) extends XSCoreBase
  with HasXSDts
{
  lazy val module = new XSCoreImp(this)
}

class XSCoreImp(outer: XSCoreBase) extends LazyModuleImp(outer)
  with HasXSParameter
  with HasSoCParameter {
  val io = IO(new Bundle {
    val hartId = Input(UInt(hartIdLen.W))
    val msiInfo = Input(ValidIO(UInt(soc.IMSICParams.MSI_INFO_WIDTH.W)))
    val msiAck = Output(Bool())
    val teemsiInfo = Option.when(soc.IMSICParams.HasTEEIMSIC)(Input(ValidIO(UInt(soc.IMSICParams.MSI_INFO_WIDTH.W))))
    val teemsiAck = Option.when(soc.IMSICParams.HasTEEIMSIC)(Output(Bool()))
    val clintTime = Input(ValidIO(UInt(64.W)))
    val reset_vector = Input(UInt(PAddrBits.W))
    val reset_mtvec  = Option.when(enableResetMtvec)(Input(UInt(PAddrBits.W)))
    val cpu_wfi = Output(Bool())
    val l2_flush_done = Input(Bool())
    val l2_flush_en = Output(Bool())
    val power_down_en = Output(Bool())
    val cpu_critical_error = Output(Bool())
    val resetInFrontend = Output(Bool())
    val traceCoreInterface = new TraceCoreInterface
    val l2PfCtrl = Output(new PrefetchCtrlFromCore)
    val l2_fdbk_pf_ctrl = Input(new L2ToL1PfCtrl)
    val perfEvents = Input(Vec(numPCntHc * coreParams.L2NBanks + 1, new PerfEvent))
    val reri_errors = Output(new XSRERIErrors())
    val l2_hint = Input(Vec(numMemChannelsFromDcache, Valid(new L2ToL1Hint())))
    val l2_tlb_req = Flipped(new TlbRequestIO(nRespDups = 2))
    val l2_pmp_resp = new PMPRespBundle
    val l2PfqBusy = Input(Bool())
    val debugTopDown = new Bundle {
      val robTrueCommit = Output(UInt(64.W))
      val robHeadPaddr = Valid(UInt(PAddrBits.W))
      val l2MissMatch = Input(Bool())
      val l3MissMatch = Input(Bool())
    }
    val topDownInfo = Input(new Bundle {
      val l2Miss = Bool()
      val l3Miss = Bool()
    })
    val dft = Option.when(hasDFT)(Input(new SramBroadcastBundle))
    val dft_reset = Option.when(hasDFT)(Input(new DFTResetSignals()))
  })

  dontTouch(io.l2_flush_done)
  dontTouch(io.l2_flush_en)
  dontTouch(io.power_down_en)

  println(s"FPGAPlatform:${env.FPGAPlatform} EnableDebug:${env.EnableDebug}")

  val frontend = outer.frontend.module
  val backend = outer.backend.module
  val memBlock = outer.memBlock.module

  frontend.io.hartId := memBlock.io.inner_hartId
  frontend.io.reset_vector := memBlock.io.inner_reset_vector
  frontend.io.softPrefetch <> memBlock.io.ifetchPrefetch
  frontend.io.backend <> backend.io.frontend
  frontend.io.sfence <> backend.io.frontendSfence
  frontend.io.tlbCsr <> backend.io.frontendTlbCsr
  frontend.io.csrCtrl <> backend.io.frontendCsrCtrl
  frontend.io.fencei <> backend.io.fenceio.fencei

  backend.io.fromTop := memBlock.io.mem_to_ooo.topToBackendBypass

  require(backend.io.mem.stIn.length == memBlock.io.mem_to_ooo.updateLFST.length)
  backend.io.mem.stIn.zip(memBlock.io.mem_to_ooo.updateLFST).foreach { case (sink, source) =>
    sink := source
  }
  backend.io.mem.memoryViolation := memBlock.io.mem_to_ooo.memoryViolation
  backend.io.mem.mdpTrain := memBlock.io.mem_to_ooo.mdpTrain
  backend.io.mem.lsqEnqIO <> memBlock.io.ooo_to_mem.enqLsq
  backend.io.mem.toLsqEnqCtrl := memBlock.io.mem_to_ooo.lsqio.toLsqEnqCtrl
  backend.io.mem.sqDeqPtr := memBlock.io.mem_to_ooo.sqDeqPtr
  backend.io.mem.lqDeqPtr := memBlock.io.mem_to_ooo.lqDeqPtr
  backend.io.mem.stIssuePtr := memBlock.io.mem_to_ooo.stIssuePtr
  backend.io.mem.staIqFeedback := memBlock.io.mem_to_ooo.staIqFeedback
  backend.io.mem.stdIqFeedback := memBlock.io.mem_to_ooo.stdIqFeedback
  backend.io.mem.hyuIqFeedback := memBlock.io.mem_to_ooo.hyuIqFeedback
  backend.io.mem.ldCancel := memBlock.io.mem_to_ooo.ldCancel
  backend.io.mem.wakeup := memBlock.io.mem_to_ooo.wakeup
  backend.io.mem.vldS3WakeUp := memBlock.io.mem_to_ooo.vldS3WakeUp
  backend.io.mem.intWriteback <> memBlock.io.mem_to_ooo.intWriteback
  backend.io.mem.vecWriteback := memBlock.io.mem_to_ooo.vecWriteback
  backend.io.mem.robLsqIO.mmioBusy := memBlock.io.mem_to_ooo.lsqio.mmioBusy

  backend.io.mem.exceptionAddr.vaddr  := memBlock.io.mem_to_ooo.lsqio.vaddr
  backend.io.mem.exceptionAddr.gpaddr := memBlock.io.mem_to_ooo.lsqio.gpaddr
  backend.io.mem.exceptionAddr.isForVSnonLeafPTE := memBlock.io.mem_to_ooo.lsqio.isForVSnonLeafPTE
  backend.io.mem.debugLS := memBlock.io.debug_ls
  backend.io.mem.lsTopdownInfo := memBlock.io.mem_to_ooo.lsTopdownInfo
  backend.io.mem.lqCanAccept := memBlock.io.mem_to_ooo.lsqio.lqCanAccept
  backend.io.mem.sqCanAccept := memBlock.io.mem_to_ooo.lsqio.sqCanAccept
  backend.io.fenceio.sbuffer.sbIsEmpty := memBlock.io.mem_to_ooo.sbIsEmpty

  backend.io.perf.perfEventsFrontend := frontend.io_perf
  backend.io.perf.perfEventsLsu := memBlock.io_perf
  backend.io.perf.perfEventsHc := memBlock.io.inner_hc_perfEvents
  backend.io.perf.perfEventsBackend := DontCare
  backend.io.perf.retiredInstr := DontCare

  if (env.EnableDifftest) utility.VerificationLayers.diff {
    import difftest.{DiffStoreEvent, DifftestModule}
    import utility.VerificationLayers.{sample => observe}
    val diffStore = observe(memBlock.lsqDiffStore.get)
    val robStore = observe(backend.robStoreDiff.get)
    withClockAndReset(clock, diffStore.sqReset) {
      for (i <- 0 until EnsbufferWidth) {
        val info = diffStore.diffInfo(i)
        val robSlot = (!info.robIdx.isFormer).asUInt
        val pc = robStore.pc(info.robIdx.value)(robSlot)
        val storeOffset = robStore.storeOffset(info.robIdx.value)
        val preCommit = info.robIdx.isSameEntry(robStore.deqPtr)

        val isVse = LSUOpType.isUStride(info.fuOpType)
        val isVsm = LSUOpType.isMasked(info.fuOpType)
        val isVsr = LSUOpType.isWhole(info.fuOpType)
        val log2eewM3 = LSUOpType.vecElemSize(info.fuOpType)
        val EEB = (1.U << log2eewM3).asUInt
        val isVSLine = isVse || isVsm || isVsr
        val isWline = diffStore.cacheableStore(i).bits.wline

        val rawData = diffStore.cacheableStore(i).bits.data
        val rawAddr = diffStore.cacheableStore(i).bits.addr
        val rawMask = diffStore.cacheableStore(i).bits.mask
        val storeCommitValid = diffStore.cacheableStore(i).valid && rawMask.orR && diffStore.cacheableStore(i).bits.vecValid

        val difftestCommon = DifftestModule(new DiffStoreEvent, delay = 2, dontCare = true)
        difftestCommon.coreid := io.hartId
        difftestCommon.index := i.U
        difftestCommon.valid := storeCommitValid
        difftestCommon.wLine := isWline
        difftestCommon.vecNeedSplit := isVSLine
        difftestCommon.eew := EEB
        difftestCommon.offset := info.offset
        difftestCommon.pc := pc
        difftestCommon.robidx := info.robIdx.value
        difftestCommon.storeOffset := storeOffset
        difftestCommon.preCommit := preCommit
        difftestCommon.addr := rawAddr
        difftestCommon.data := rawData(63, 0)
        difftestCommon.highData := rawData(127, 64)
        difftestCommon.mask := rawMask

        assert(!storeCommitValid || rawData === 0.U || !isWline, "wline only supports whole zero write now")
      }

      val ncInfo = diffStore.diffInfo(0)
      val ncSlot = (!ncInfo.robIdx.isFormer).asUInt
      val ncmmStoreEvent = DifftestModule(new DiffStoreEvent, delay = 2, dontCare = true)
      val wordBytes = diffStore.ncStore.bits.mask.getWidth
      val wordOffset = log2Up(wordBytes)
      val dataMask = Cat((0 until wordBytes).reverse.map(i => Fill(8, diffStore.ncStore.bits.mask(i))))
      ncmmStoreEvent.coreid := io.hartId
      ncmmStoreEvent.index := EnsbufferWidth.U
      ncmmStoreEvent.valid := diffStore.ncStore.valid && diffStore.ncStore.bits.memBackTypeMM
      ncmmStoreEvent.addr := Cat(diffStore.ncStore.bits.addr(PAddrBits - 1, wordOffset), 0.U(wordOffset.W))
      ncmmStoreEvent.data := diffStore.ncStore.bits.data & dataMask
      ncmmStoreEvent.highData := 0.U
      ncmmStoreEvent.mask := diffStore.ncStore.bits.mask
      ncmmStoreEvent.wLine := 0.U
      ncmmStoreEvent.vecNeedSplit := 0.U
      ncmmStoreEvent.eew := 0.U
      ncmmStoreEvent.offset := 0.U
      ncmmStoreEvent.pc := robStore.pc(ncInfo.robIdx.value)(ncSlot)
      ncmmStoreEvent.robidx := ncInfo.robIdx.value
      ncmmStoreEvent.storeOffset := robStore.storeOffset(ncInfo.robIdx.value)
      ncmmStoreEvent.preCommit := ncInfo.robIdx.isSameEntry(robStore.deqPtr)
    }
  }

  // top -> memBlock
  memBlock.io.fromTopToBackend.clintTime := io.clintTime
  memBlock.io.fromTopToBackend.msiInfo := io.msiInfo
  memBlock.io.fromTopToBackend.teemsiInfo zip io.teemsiInfo foreach { case (memBlock_teemsiInfo, io_teemsiInfo) =>
    memBlock_teemsiInfo := io_teemsiInfo
  }
  memBlock.io.hartId := io.hartId
  memBlock.io.l2_flush_done := io.l2_flush_done
  memBlock.io.outer_reset_vector := io.reset_vector
  memBlock.io.fromTopToBackend.reset_mtvec.foreach(_ := io.reset_mtvec.get)
  memBlock.io.outer_hc_perfEvents := io.perfEvents
  // frontend -> memBlock
  memBlock.io.inner_reri_errors_icache <> frontend.io.error
  memBlock.io.ooo_to_mem.backendToTopBypass := backend.io.toTop
  memBlock.io.ooo_to_mem.intIssue <> backend.io.mem.intIssue
  memBlock.io.ooo_to_mem.wakeupToLRQ <> backend.io.mem.wakeupToLRQ
  memBlock.io.ooo_to_mem.wakeupToLRQCancel := backend.io.mem.wakeupToLRQCancel
  memBlock.io.ooo_to_mem.vstdStoreData <> backend.io.mem.vstdStoreData

  // By default, instructions do not have exceptions when they enter the function units.
  memBlock.io.ooo_to_mem.intIssue.flatten.foreach { case x => x.bits.flushPipe.foreach(_ := false.B) }
  memBlock.io.ooo_to_mem.storePc := backend.io.mem.storePcRead
  memBlock.io.ooo_to_mem.hybridPc := backend.io.mem.hyuPcRead
  memBlock.io.ooo_to_mem.flushSb := backend.io.fenceio.sbuffer.flushSb

  memBlock.io.ooo_to_mem.sfence <> backend.io.mem.sfence

  memBlock.io.redirect := backend.io.mem.redirect
  memBlock.io.ooo_to_mem.csrCtrl := backend.io.mem.csrCtrl
  memBlock.io.ooo_to_mem.tlbCsr := backend.io.mem.tlbCsr
  memBlock.io.ooo_to_mem.lsqio.pendingPtr       := backend.io.mem.robLsqIO.pendingPtr
  memBlock.io.ooo_to_mem.lsqio.pendingPtrNext   := backend.io.mem.robLsqIO.pendingPtrNext
  memBlock.io.ooo_to_mem.lsqio.headIsLoad       := backend.io.mem.robLsqIO.headIsLoad
  backend.io.mem.lrqCreditUpdate := memBlock.io.mem_to_ooo.lrqCreditUpdate
  memBlock.io.ooo_to_mem.isVlsException         := backend.io.mem.isVlsException

  memBlock.io.fetch_to_mem.itlb <> frontend.io.ptw
  memBlock.io.l2_hint <> io.l2_hint
  memBlock.io.l2_tlb_req <> io.l2_tlb_req
  memBlock.io.l2_pmp_resp <> io.l2_pmp_resp
  memBlock.io.l2_fdbk_pf_ctrl <> io.l2_fdbk_pf_ctrl
  memBlock.io.l2PfqBusy := io.l2PfqBusy

  // if l2 prefetcher use stream prefetch, it should be placed in XSCore

  // top-down info
  memBlock.io.debugTopDown.robHeadVaddr := backend.io.debugTopDown.fromRob.robHeadVaddr
  frontend.io.debugTopDown.robHeadVaddr.bits := backend.io.debugTopDown.fromRob.robHeadVaddr.bits
  frontend.io.debugTopDown.robHeadVaddr.valid := backend.io.debugTopDown.fromRob.robHeadVaddr.valid
  io.debugTopDown.robHeadPaddr := backend.io.debugTopDown.fromRob.robHeadPaddr
  io.debugTopDown.robTrueCommit := backend.io.debugRolling.robTrueCommit
  backend.io.debugTopDown.fromCore.l2MissMatch := io.debugTopDown.l2MissMatch
  backend.io.debugTopDown.fromCore.l3MissMatch := io.debugTopDown.l3MissMatch
  backend.io.debugTopDown.fromCore.fromMem := memBlock.io.debugTopDown.toCore
  memBlock.io.debugRolling := backend.io.debugRolling

  io.cpu_wfi := memBlock.io.outer_cpu_wfi
  io.l2_flush_en := memBlock.io.outer_l2_flush_en
  io.power_down_en := memBlock.io.outer_power_down_en
  io.cpu_critical_error := memBlock.io.outer_cpu_critical_error
  io.msiAck := memBlock.io.outer_msi_ack
  io.teemsiAck zip memBlock.io.outer_teemsi_ack foreach { case (io_teemsiAck, memBlock_outer_teemsi_ack) =>
    io_teemsiAck := memBlock_outer_teemsi_ack
  }
  io.reri_errors := 0.U.asTypeOf(io.reri_errors)
  io.reri_errors.icache := memBlock.io.outer_reri_errors_icache
  io.reri_errors.dcache := memBlock.io.dcacheError
  io.reri_errors.uncache := memBlock.io.uncacheError
  io.l2PfCtrl := memBlock.io.outer_l2PfCtrl

  memBlock.io.resetInFrontendBypass.fromFrontend := frontend.io.resetInFrontend
  io.resetInFrontend := memBlock.io.resetInFrontendBypass.toL2Top
  memBlock.io.traceCoreInterfaceBypass.fromBackend <> backend.io.traceCoreInterface
  io.traceCoreInterface <> memBlock.io.traceCoreInterfaceBypass.toL2Top
  memBlock.io.wfi <> backend.io.mem.wfi
  memBlock.io.topDownInfo.fromL2Top.l2Miss := io.topDownInfo.l2Miss
  memBlock.io.topDownInfo.fromL2Top.l3Miss := io.topDownInfo.l3Miss
  backend.io.topDownInfo.replayAllocate := memBlock.io.topDownInfo.toBackend.replayAllocate
  backend.io.topDownInfo.sqFull  := memBlock.io.topDownInfo.toBackend.sqFull
  backend.io.topDownInfo.sbFull  := memBlock.io.topDownInfo.toBackend.sbFull
  backend.io.topDownInfo.l1Miss := memBlock.io.topDownInfo.toBackend.l1Miss
  backend.io.topDownInfo.l2TopMiss.l2Miss := memBlock.io.topDownInfo.toBackend.l2TopMiss.l2Miss
  backend.io.topDownInfo.l2TopMiss.l3Miss := memBlock.io.topDownInfo.toBackend.l2TopMiss.l3Miss


  if (debugOpts.ResetGen) {
    backend.reset := memBlock.io.reset_backend
    frontend.reset := backend.io.frontendReset
  }

  memBlock.io.dft.zip(io.dft).foreach({ case (a, b) => a := b })
  memBlock.io.dft_reset.zip(io.dft_reset).foreach({ case (a, b) => a := b })
  frontend.io.dft.zip(memBlock.io.dft_frnt).foreach({ case (a, b) => a := b })
  frontend.io.dft_reset.zip(memBlock.io.dft_reset_frnt).foreach({ case (a, b) => a := b })
  backend.io.dft.zip(memBlock.io.dft_bcknd).foreach({ case (a, b) => a := b })
  backend.io.dft_reset.zip(memBlock.io.dft_reset_bcknd).foreach({ case (a, b) => a := b })
}
