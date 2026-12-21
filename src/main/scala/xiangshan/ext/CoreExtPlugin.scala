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
import chisel3.util.{BitPat, DecoupledIO, ValidIO}
import org.chipsalliance.cde.config.{Config, Field, Parameters}
import xiangshan.{FuOpType, Redirect, TlbCsrBundle, XSBundle, XSCoreBase, XSCoreImp, XSTile, XSTileKey}
import xiangshan.backend.fu.FuType
import xiangshan.backend.rob.RobPtr
import xiangshan.backend.vector.Decoder.DecodeChannel.{PseudoDecodeChannel => PSD}
import xiangshan.backend.vector.Decoder.InstPattern.{InstPattern, PseudoInstPattern}
import xiangshan.backend.vector.Decoder.Types.{DecodeSelImm, DecodeSrcType}
import xiangshan.backend.vector.Decoder.util.DecodeField
import xiangshan.cache.mmu.TlbPtwIO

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
  val rdData       = UInt(XLEN.W)
  val seqId        = UInt(2.W)
  val illegalInstr = Bool()
  val virtualInstr = Bool()
  val accessFault  = Bool()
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

/** ROB commit observation bundle for core-level extension units */
class ExtRobCommitIO(implicit p: Parameters) extends XSBundle {
  val isCommit    = Bool()
  val commitValid = Vec(CommitWidth, Bool())
  val robIdx      = Vec(CommitWidth, new RobPtr)
}

/**
 * Aggregated core-level extension interface handed to CoreExtPlugin.onCoreElaborated.
 * Signal directions are from the plugin's perspective.
 */
class CoreExtIO(
  hasExec:    Boolean,
  hasTlbPort: Boolean = false,
)(implicit p: Parameters) extends XSBundle {
  val exec      = Option.when(hasExec)(Flipped(new ExtExecIO))
  val robCommit = Input(new ExtRobCommitIO)
  val redirect  = Input(ValidIO(new Redirect))
  val sfence    = Input(Bool())
  val tlbCsr    = Option.when(hasTlbPort)(Input(new TlbCsrBundle))
  val sbIsEmpty = Input(Bool())
  val flushSb   = Output(Bool())
  val tlbPort   = Option.when(hasTlbPort)(new TlbPtwIO)

  def tieOffPluginOutputs(): Unit = {
    exec.foreach(_.tieOffResponder())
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

/** Strongly-typed decode row injected by a CoreExtPlugin into PseudoDecodeChannel. */
case class ExtDecodeRow(
  pat:           BitPat,
  fuType:        FuType.OHType,
  fuOpType:      Int,
  src1Ren:       Boolean,
  src2Ren:       Boolean,
  rfWen:         Boolean,
  waitForward:   Boolean,
  blockBackward: Boolean,
  flushPipe:     Boolean,
)

trait CoreExtPlugin {
  def name: String

  /** Whether this plugin uses the in-core ExtProxyFu execution channel */
  def enableExtExec: Boolean = false

  /** Whether to enable an additional L2TLB/PTW client port for this plugin */
  def enableL2TlbPort: Boolean = false

  /** Inject instruction decode truth table rows into PseudoDecodeChannel. */
  def decodeTable(implicit p: Parameters): Seq[ExtDecodeRow] = Nil

  /** Lifecycle hook 1: called at the end of XSCoreBase LazyModule body (e.g., creating BundleBridge nodes). */
  def onCoreLazyElaborated(core: XSCoreBase)(implicit p: Parameters): Unit = {}

  /** Lifecycle hook 2: called at the end of XSTile LazyModule body (e.g., attaching engines & BundleBridge/TL nodes). */
  def onTileLazyElaborated(tile: XSTile)(implicit p: Parameters): Unit = {}

  /** Lifecycle hook 3: called at the end of XSCoreImp elaboration with CoreExtIO. */
  def onCoreElaborated(core: XSCoreImp, extIO: CoreExtIO)(implicit p: Parameters): Unit = {}

  /** Lifecycle hook 4: called at the end of XSTileImp elaboration (e.g., connecting Tile-level engines). */
  def onTileImpElaborated(tile: XSTile#XSTileImp)(implicit p: Parameters): Unit = {}
}

case object CoreExtPluginsKey extends Field[Seq[CoreExtPlugin]](Nil)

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

/** Adapts CoreExtPlugin decode rows into PseudoDecodeChannel's DecodeField table. */
object ExtDecodeHelper {
  private def boolPat(b: Boolean): BitPat = if (b) BitPat.Y() else BitPat.N()

  private def srcGpPat(ren: Boolean): BitPat =
    if (ren) BitPat.Y() ## BitPat(DecodeSrcType.GP) else BitPat.N() ## BitPat.dontCare(DecodeSrcType.width)

  private val pseudoFieldOverrides: Map[DecodeField[InstPattern, _ <: Data], ExtDecodeRow => BitPat] = Map(
    PSD.fuTypeField         -> (r => BitPat(r.fuType.U(FuType.width.W))),
    PSD.opcodeField         -> (r => BitPat(r.fuOpType.U(FuOpType.getWidth.W))),
    PSD.gpWenField          -> (r => boolPat(r.rfWen)),
    PSD.fpWenField          -> (_ => BitPat.N()),
    PSD.noSpecField         -> (r => boolPat(r.waitForward)),
    PSD.blockBackField      -> (r => boolPat(r.blockBackward)),
    PSD.flushPipeField      -> (r => boolPat(r.flushPipe)),
    PSD.selImmField         -> (_ => BitPat.Y() ## BitPat(DecodeSelImm.LUI32)),
    PSD.src1Field           -> (r => srcGpPat(r.src1Ren)),
    PSD.src2Field           -> (r => srcGpPat(r.src2Ren)),
    PSD.needVecEnableField  -> (_ => BitPat.N()),
    PSD.canRobCompressField -> (_ => BitPat.N()),
  )

  def mergePseudoFields(
    baseFields: Seq[DecodeField[InstPattern, _ <: Data]],
    extRows:    Seq[ExtDecodeRow],
  ): Seq[DecodeField[InstPattern, _ <: Data]] = {
    if (extRows.isEmpty) {
      baseFields
    } else {
      val extRowMap: Map[InstPattern, ExtDecodeRow] = extRows.map(r => PseudoInstPattern(r.pat) -> r).toMap
      baseFields.map { field =>
        pseudoFieldOverrides.get(field) match {
          case Some(extFn) =>
            new DecodeField[InstPattern, Data] {
              override def name: String                      = field.name
              override def chiselType: Data                  = field.chiselType
              override def default: BitPat                   = field.default
              override def genTable(op: InstPattern): BitPat = extRowMap.get(op).map(extFn).getOrElse(field.genTable(op))
            }
          case None => field
        }
      }
    }
  }
}

/** Encapsulates XSCoreImp-level CoreExtIO aggregation and per-plugin dispatch. */
object ExtCoreHelper {
  def elaborate(core: XSCoreImp, extFlushSbs: Seq[Bool])(implicit p: Parameters): Unit = {
    val extPlugins = p(CoreExtPluginsKey)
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
        ))
        extIO.tieOffPluginOutputs()

        extIO.exec.foreach(e => core.backend.io.extExec.get <> e)
        extIO.robCommit  := core.backend.io.extRobCommit.get
        extIO.redirect   := core.backend.io.mem.redirect
        extIO.sfence     := extSfence
        extIO.tlbCsr.foreach(_ := core.backend.io.mem.tlbCsr)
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
