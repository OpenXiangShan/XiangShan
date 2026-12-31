/***************************************************************************************
* Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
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

package xsai.plugin

import chisel3._
import chisel3.util._
import freechips.rocketchip.diplomacy.{BundleBridgeSink, BundleBridgeSource, LazyModule, ValName}
import org.chipsalliance.cde.config.Parameters
import xiangshan.{XSCoreBase, XSCoreImp, XSCoreParamsKey, XSTile}
import xiangshan.backend.decode.isa.Extensions.CustomExt
import xiangshan.ext.{CoreExtIO, CoreExtPlugin}
import cute.CuteParamsKey
import xiangshan.backend.rob.RobPtr
import xsai.config.XsaiParams
import xsai.amu.AmuCommand
import xsai.du.{DecoupledUnit, DuExtensionIO, DuParams, XiangShanFaultMeta, XiangShanMmuAdapter}
import xsai.isa.AmuInstructions
import xsai.top.{CuteMatrixSubsystem, CuteMatrixSubsystemParams}

class XsaiCorePlugin(val params: XsaiParams) extends CoreExtPlugin {
  override def name: String = "XSAI-V3"
  override def enableExtExec: Boolean = true
  override def extCsrAddrs: Seq[Int] = xsai.amu.AmuCSRs.allAddrs
  override def extCsrFields = if (params.enableMs) MatrixContextStatus.fields else Nil
  override def enableL2TlbPort: Boolean = params.useUTlb

  override def isaExtensions(implicit p: Parameters): Seq[CustomExt] =
    Seq(AmuInstructions.buildCustomExt(params.strictRobHead))

  private type Link = DuExtensionIO[AmuCommand]
  private class Hart(val config: CuteMatrixSubsystemParams, val du: DuParams, val source: BundleBridgeSource[Link]) {
    var sink: Option[BundleBridgeSink[Link]] = None
    var l2: Option[xiangshan.L2Top] = None
    var subsystem: Option[CuteMatrixSubsystem] = None
  }
  private val harts = scala.collection.mutable.Map.empty[Int, Hart]

  override def onCoreLazyElaborated(core: XSCoreBase)(implicit p: Parameters): Unit = {
    implicit val valName: ValName = ValName("xsai_du")
    val cp = p(CuteParamsKey)
    val config = CuteMatrixSubsystemParams(cp.profile, params.preCommitDepth, cp.EnableDifftest)
    val du = XsaiHost.duParams(config, params, core.RobCommitWidth, core.RobSize, core.PAddrBits)
    val source = BundleBridgeSource(() => new DuExtensionIO(new AmuCommand(du.protocol.paBits), du.protocol))
    harts(p(XSCoreParamsKey).HartId) = new Hart(config, du, source)
  }

  override def onTileLazyElaborated(tile: XSTile)(implicit p: Parameters): Unit = {
    implicit val valName: ValName = ValName("xsai_matrix")
    val st = harts(p(XSCoreParamsKey).HartId)
    val sink = BundleBridgeSink[Link]()
    sink := st.source
    st.sink = Some(sink)
    require(tile.enableL2, "CUTE requires the matrix-enabled L2")
    val sub = LazyModule(new CuteMatrixSubsystem(st.config, st.du, mcfgDelay = 2, msyncDelay = 3, amuCtrlDelay = 3,
      csrWriteDirty = params.enableMs))
    sub.tlNodes.foreach(node => tile.l2top.inner.misc_l2_pmu := node)
    st.subsystem = Some(sub)
    st.l2 = Some(tile.l2top)
  }

  override def onCoreElaborated(core: XSCoreImp, extIO: CoreExtIO)(implicit p: Parameters): Unit = {
    val st = harts(p(XSCoreParamsKey).HartId)
    st.source.out.head._1 <> XsaiHost.connect(params, st.du, core.io.hartId, extIO)
  }

  override def onTileImpElaborated(tile: XSTile#XSTileImp)(implicit p: Parameters): Unit = {
    val st = harts.remove(p(XSCoreParamsKey).HartId).get
    val io = st.subsystem.get.module.io
    io.du <> st.sink.get.in.head._1
    CuteMatrixSubsystem.connectMatrixData(st.l2.get.module.io.matrixDataOut.get, io.matrixDataIn)
  }
}

/** V3 execution, retirement and translation adapter shared with the core-less tests. */
private[xsai] object XsaiHost {
  def duParams(config: CuteMatrixSubsystemParams, params: XsaiParams, commitWidth: Int, robSize: Int, paBits: Int)
              (implicit p: Parameters): DuParams =
    config.toDuParams(
      commitWidth, log2Ceil(robSize) + 2, paBits,
      bypassMmu = !params.useUTlb,
      extTlbEntries = params.uTlbEntries,
      faultMetaBits = if (params.useUTlb) (new XiangShanFaultMeta).getWidth else 0,
    )

  def connect(params: XsaiParams, dp: DuParams, hartId: UInt, extIO: CoreExtIO)
             (implicit p: Parameters): DuExtensionIO[AmuCommand] = {
    val du = Module(new DecoupledUnit(new AmuCommand(dp.protocol.paBits), dp)).io
    du.hartId := hartId
    du.storesEmpty := extIO.sbIsEmpty
    extIO.flushSb := du.flushSb

    // Retirement.flushed compares wrap first, then entry and slot in program order.
    def tag(ptr: RobPtr): UInt = Cat(ptr.flag, ptr.value, !ptr.isFormer)
    val commit = extIO.robCommit
    for (i <- du.retire.commit.indices) {
      du.retire.commit(i).valid := commit.isCommit && commit.commitValid(i)
      du.retire.commit(i).bits := tag(commit.robIdx(i))
      du.retire.pc(i) := commit.debug_pc.map(_(i)).getOrElse(0.U)
    }
    du.retire.redirect.valid := extIO.redirect.valid
    du.retire.redirect.bits := tag(extIO.redirect.bits.robIdx)
    du.retire.flushSelf := extIO.redirect.bits.flushItself()

    val csr = extIO.csr.get
    du.extCsr.addr := csr.addr
    du.extCsr.wen := csr.wen
    du.extCsr.wdata := csr.wdata
    require(csr.fields.isDefined == params.enableMs)
    csr.fields match {
      case Some(fields) =>
        val status = Module(new MatrixContextStatus)
        status.fields <> fields
        status.setMs := du.extCsr.setMs
        du.extCsr.virtMode := fields.virtMode
        du.extCsr.mstatusMsOff := status.hostOff
        du.extCsr.vsstatusMsOff := status.guestOff
      case None =>
        du.extCsr.virtMode := false.B
        du.extCsr.mstatusMsOff := false.B
        du.extCsr.vsstatusMsOff := false.B
    }
    csr.rdata := du.extCsr.rdata

    val e = extIO.exec.get
    du.exec.abort := e.abort
    du.exec.req.valid := e.req.valid
    e.req.ready := du.exec.req.ready
    du.exec.req.bits.fuOpType := e.req.bits.fuOpType
    du.exec.req.bits.rs1Data := e.req.bits.rs1Data
    du.exec.req.bits.rs2Data := e.req.bits.rs2Data
    du.exec.req.bits.raw25 := e.req.bits.raw25
    du.exec.req.bits.seqId := e.req.bits.seqId
    du.exec.req.bits.tag := tag(e.req.bits.robIdx)
    e.resp.valid := du.exec.resp.valid
    e.resp.bits.rdData := du.exec.resp.bits.rdData
    e.resp.bits.seqId := du.exec.resp.bits.seqId
    e.resp.bits.illegalInstr := du.exec.resp.bits.illegalInstr
    e.resp.bits.virtualInstr := du.exec.resp.bits.virtualInstr
    e.resp.bits.accessFault := du.exec.resp.bits.accessFault
    e.resp.bits.pageFault := du.exec.resp.bits.pageFault
    e.resp.bits.guestPageFault := du.exec.resp.bits.guestPageFault
    e.resp.bits.isStore := du.exec.resp.bits.isStore
    e.resp.bits.faultIsForVSnonLeafPTE := false.B
    e.resp.bits.faultVAddr := 0.U
    e.resp.bits.faultGPAddr := 0.U
    du.translation.req.ready := false.B
    du.translation.resp.valid := false.B
    du.translation.resp.bits := 0.U.asTypeOf(du.translation.resp.bits)
    du.translation.flush := false.B
    extIO.tlbPort.foreach { port =>
      val mmu = Module(new XiangShanMmuAdapter).io
      port <> mmu.ptw
      mmu.csr := extIO.tlbCsr.get
      mmu.sfence := extIO.sfence
      mmu.host <> du.translation
      val meta = du.exec.resp.bits.faultMeta.get.asTypeOf(new XiangShanFaultMeta)
      e.resp.bits.faultVAddr := meta.vaddr
      e.resp.bits.faultGPAddr := meta.gpaddr
      e.resp.bits.faultIsForVSnonLeafPTE := meta.isForVSnonLeafPTE
    }
    du.accel
  }
}
