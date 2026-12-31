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

package xiangshan.ext

import chisel3._
import chisel3.util.{DecoupledIO, RegEnable, ValidIO}
import org.chipsalliance.cde.config.{Config, Field, Parameters}
import xiangshan.{ExceptSparseVec, FuOpType, Redirect, TlbCsrBundle, XSBundle, XSCoreBase, XSCoreImp, XSTile, XSTileKey}
import xiangshan.backend.decode.isa.Extensions.CustomExt
import xiangshan.backend.rob.RobPtr
import xiangshan.cache.mmu.TlbPtwIO
import xiangshan.mem.MemExceptionInfo
import xiangshan.ExceptionNO._

/** Request from in-core ExtProxyFu to core-level extension decoupled unit */
class ExtExecReq(implicit p: Parameters) extends XSBundle {
  val fuOpType = FuOpType()
  val rs1Data  = UInt(XLEN.W)
  val rs2Data  = UInt(XLEN.W)
  val raw25    = UInt(25.W)
  val robIdx   = new RobPtr
  val seqId    = UInt(2.W)
}

/** Response from core-level extension decoupled unit to in-core ExtProxyFu */
class ExtExecResp(implicit p: Parameters) extends XSBundle {
  val rdData                 = UInt(XLEN.W)
  val seqId                  = UInt(2.W)
  val illegalInstr           = Bool()
  val virtualInstr           = Bool()
  val accessFault            = Bool()
  val pageFault              = Bool()
  val guestPageFault         = Bool()
  val isStore                = Bool()
  val faultVAddr             = UInt(XLEN.W)
  val faultGPAddr            = UInt(XLEN.W)
  val faultIsForVSnonLeafPTE = Bool()

  def hasMemoryFault: Bool = accessFault || pageFault || guestPageFault

  def connectMemoryExceptions(vec: ExceptSparseVec): Unit = Seq(
    loadAccessFault     -> (accessFault && !isStore),
    storeAccessFault    -> (accessFault && isStore),
    loadPageFault       -> (pageFault && !isStore),
    storePageFault      -> (pageFault && isStore),
    loadGuestPageFault  -> (guestPageFault && !isStore),
    storeGuestPageFault -> (guestPageFault && isStore),
  ).foreach { case (cause, raised) =>
    if (vec.indices.contains(cause)) {
      vec(cause) := raised
    }
  }
}

/**
 * Execution-stage interface between in-core ExtProxyFu (initiator) and extension decoupled unit (responder).
 * For asynchronous extension ops, `resp` indicates the core-side execution stage can complete
 * (e.g., enqueued into a pre-commit queue), while engine execution occurs after ROB commit.
 */
class ExtExecIO(implicit p: Parameters) extends XSBundle {
  val req   = DecoupledIO(new ExtExecReq)
  val resp  = Flipped(ValidIO(new ExtExecResp))
  val abort = Output(Bool())

  def tieOffResponder(): Unit = {
    req.ready  := false.B
    resp.valid := false.B
    resp.bits  := 0.U.asTypeOf(resp.bits)
  }
}

/** Decode rdata from addr combinationally. On wen, addr and wdata refer to the previous cycle's request. */
class ExtCsrAccessIO(implicit p: Parameters) extends XSBundle {
  val addr  = Input(UInt(12.W))
  val ren   = Input(Bool())
  val wen   = Input(Bool())
  val wdata = Input(UInt(XLEN.W))
  val rdata = Output(UInt(XLEN.W))
  val fields = Option.when(CoreExtPluginsKey.extCsrFields.nonEmpty)(
    new ExtCsrFieldsIO(CoreExtPluginsKey.extCsrFields)
  )
}

object ExtCsrAccessIO {
  def corePort(implicit p: Parameters): Option[ExtCsrAccessIO] =
    Option.when(CoreExtPluginsKey.hasCsr)(Flipped(new ExtCsrAccessIO))
}

/** ROB commit observation bundle for core-level extension units */
class ExtRobCommitIO(implicit p: Parameters) extends XSBundle {
  val isCommit    = Bool()
  val commitValid = Vec(RobCommitWidth, Bool())
  val robIdx      = Vec(RobCommitWidth, new RobPtr)
  val debug_pc    = Option.when(env.EnableDifftest)(Vec(RobCommitWidth, UInt(XLEN.W)))
}

/**
 * Aggregated core-level extension interface handed to CoreExtPlugin.onCoreElaborated.
 * Signal directions are from the plugin's perspective.
 */
class CoreExtIO(
  hasExec:    Boolean,
  hasTlbPort: Boolean = false,
  hasCsr:     Boolean = false,
)(implicit p: Parameters) extends XSBundle {
  val exec      = Option.when(hasExec)(Flipped(new ExtExecIO))
  val csr       = Option.when(hasCsr)(new ExtCsrAccessIO)
  val robCommit = Input(new ExtRobCommitIO)
  val redirect  = Input(ValidIO(new Redirect))
  val sfence    = Input(Bool())
  val tlbCsr    = Option.when(hasTlbPort)(Input(new TlbCsrBundle))
  val sbIsEmpty = Input(Bool())
  val flushSb   = Output(Bool())
  val tlbPort   = Option.when(hasTlbPort)(new TlbPtwIO)

  def tieOffPluginOutputs(): Unit = {
    exec.foreach(_.tieOffResponder())
    csr.foreach { c =>
      c.rdata := 0.U
      c.fields.foreach { f =>
        f.ports.foreach(_.value := 0.U)
        f.illegal := false.B
        f.virtual := false.B
        f.flushPipe := false.B
      }
    }
    flushSb := false.B
    tlbPort.foreach { t =>
      t.req.foreach { req =>
        req.valid := false.B
        req.bits  := 0.U.asTypeOf(req.bits)
      }
      t.resp.ready := true.B
    }
  }
}

trait CoreExtPlugin {
  def name: String

  /** Whether this plugin uses the in-core ExtProxyFu execution channel */
  def enableExtExec: Boolean = false

  /** Whether to enable an additional L2TLB/PTW client port for this plugin */
  def enableL2TlbPort: Boolean = false

  /** CSR addresses implemented by this plugin. */
  def extCsrAddrs: Seq[Int] = Nil
  def extCsrFields: Seq[ExtCsrField] = Nil
  final def hasCsr: Boolean = extCsrAddrs.nonEmpty || extCsrFields.nonEmpty

  /** Register custom instructions for SimpleDecodeChannel. */
  def isaExtensions(implicit p: Parameters): Seq[CustomExt] = Nil

  /** Lifecycle hook 1: called at the end of XSCoreBase LazyModule body (e.g., creating BundleBridge nodes). */
  def onCoreLazyElaborated(core: XSCoreBase)(implicit p: Parameters): Unit = {}

  /** Lifecycle hook 2: called at the end of XSTile LazyModule body (e.g., attaching engines & BundleBridge/TL nodes). */
  def onTileLazyElaborated(tile: XSTile)(implicit p: Parameters): Unit = {}

  /** Lifecycle hook 3: called at the end of XSCoreImp elaboration with CoreExtIO. */
  def onCoreElaborated(core: XSCoreImp, extIO: CoreExtIO)(implicit p: Parameters): Unit = {}

  /** Lifecycle hook 4: called at the end of XSTileImp elaboration (e.g., connecting Tile-level engines). */
  def onTileImpElaborated(tile: XSTile#XSTileImp)(implicit p: Parameters): Unit = {}
}

case object CoreExtPluginsKey extends Field[Seq[CoreExtPlugin]](Nil) {
  private def providers(implicit p: Parameters): Seq[CoreExtPlugin] = {
    val providers = p(this).filter(_.hasCsr)
    require(providers.size <= 1, "Only one CoreExtPlugin may provide extension CSRs")
    providers
  }
  def hasCsr(implicit p: Parameters): Boolean = providers.nonEmpty
  def extCsrAddrs(implicit p: Parameters): Seq[Int] = providers.flatMap(_.extCsrAddrs)
  def extCsrFields(implicit p: Parameters): Seq[ExtCsrField] = providers.flatMap(_.extCsrFields)
}

/** Composable CDE Config mixin that registers a CoreExtPlugin and enables core resources when required. */
class WithCoreExtPlugin(plugin: CoreExtPlugin) extends Config((_, _, up) => {
  case CoreExtPluginsKey => up(CoreExtPluginsKey) :+ plugin
  case XSTileKey => up(XSTileKey).map { tp =>
    tp.copy(
      HasExtExec = tp.HasExtExec || plugin.enableExtExec,
      l2tlbParameters = tp.l2tlbParameters.copy(
        ptwWidth = tp.l2tlbParameters.ptwWidth + (if (plugin.enableL2TlbPort) 1 else 0),
      ),
    )
  }
})

/** Encapsulates XSCoreImp-level CoreExtIO aggregation and per-plugin dispatch. */
object ExtCoreHelper {
  private def connectExceptionInfo(exec: ExtExecIO, out: ValidIO[MemExceptionInfo]): Unit = {
    // Mirror ExtProxyFu's single outstanding request. A response can arrive on req.fire,
    // and abort takes priority while waiting. Any accepted response retires the request.
    val fire    = exec.req.fire
    val pending = RegInit(false.B)
    val seqId   = RegEnable(exec.req.bits.seqId, fire)
    val robIdx  = RegEnable(exec.req.bits.robIdx, fire)
    val resp    = exec.resp.bits
    val accepted = (pending || fire) && !exec.abort && exec.resp.valid &&
      resp.seqId === Mux(fire, exec.req.bits.seqId, seqId)
    pending := (pending || fire) && !exec.abort && !accepted

    out.valid := accepted && resp.hasMemoryFault
    out.bits  := 0.U.asTypeOf(out.bits)
    out.bits.robIdx            := Mux(fire, exec.req.bits.robIdx, robIdx)
    out.bits.vaddr             := resp.faultVAddr
    out.bits.gpaddr            := resp.faultGPAddr
    out.bits.isForVSnonLeafPTE := resp.faultIsForVSnonLeafPTE
    resp.connectMemoryExceptions(out.bits.exceptionVec)
  }

  def elaborate(core: XSCoreImp, extFlushSbs: Seq[Bool])(implicit p: Parameters): Unit = {
    val extPlugins = p(CoreExtPluginsKey)
    core.memBlock.io.extExceptionInfo.foreach(out => connectExceptionInfo(core.backend.io.extExec.get, out))
    if (extPlugins.nonEmpty) {
      val extSfence = core.backend.io.mem.tlbCsr.isMmuFlush(core.backend.io.mem.sfence)

      require(
        extPlugins.count(_.enableExtExec) <= 1,
        s"At most one CoreExtPlugin may enable enableExtExec, got: ${extPlugins.filter(_.enableExtExec).map(_.name).mkString(", ")}",
      )

      val execPluginIdxOpt = extPlugins.indexWhere(_.enableExtExec) match {
        case -1 => None
        case i  => Some(i)
      }
      if (execPluginIdxOpt.nonEmpty) {
        require(
          core.backend.io.extExec.nonEmpty,
          "CoreExtPlugin enables enableExtExec, but XSCoreParameters.HasExtExec is false (use WithCoreExtPlugin or set HasExtExec = true)",
        )
      }

      var nextTlbIdx = 0

      extPlugins.zipWithIndex.foreach { case (plugin, idx) =>
        val hasExec    = execPluginIdxOpt.contains(idx) && core.backend.io.extExec.nonEmpty
        val hasTlbPort = plugin.enableL2TlbPort

        val extIO = Wire(new CoreExtIO(
          hasExec    = hasExec,
          hasTlbPort = hasTlbPort,
          hasCsr     = plugin.hasCsr,
        ))
        extIO.tieOffPluginOutputs()

        extIO.exec.foreach(e => core.backend.io.extExec.get <> e)
        extIO.csr.foreach(c => core.backend.io.extCsr.get <> c)
        extIO.robCommit  := core.backend.io.extRobCommit.get
        extIO.redirect   := core.backend.io.mem.redirect
        extIO.sfence     := (if (hasTlbPort) core.memBlock.io.extSfence.get else extSfence)
        extIO.tlbCsr.foreach(_ := core.memBlock.io.extTlbCsr.get)
        extIO.sbIsEmpty  := core.memBlock.io.mem_to_ooo.sbIsEmpty
        extFlushSbs(idx) := extIO.flushSb
        if (hasTlbPort) {
          core.memBlock.io.extTlb(nextTlbIdx) <> extIO.tlbPort.get
          nextTlbIdx += 1
        }

        plugin.onCoreElaborated(core, extIO)
      }
      require(
        nextTlbIdx == core.memBlock.io.extTlb.length,
        s"Connected $nextTlbIdx extTlb ports, expected ${core.memBlock.io.extTlb.length}",
      )
    }
  }
}
