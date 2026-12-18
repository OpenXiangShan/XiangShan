package xiangshan.backend.vector.Decoder.DecodeChannel

import chisel3._
import chisel3.experimental.hierarchy.{instantiable, public}
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.LookupTree
import xiangshan.CommitType
import xiangshan.backend.Bundles.UopIdx
import xiangshan.backend.decode.opcode.Opcode
import xiangshan.backend.fu.FuType
import xiangshan.backend.decode.ImmUnion
import xiangshan.backend.decode.isa.Extensions.{ExtBase, Zicfiss}
import xiangshan.backend.decode.isa.bitfield.XSInstBitFields
import xiangshan.backend.vector.Decoder.DecodeFields.ScalarMultiUopDecodeChannel._
import xiangshan.backend.vector.Decoder.DecodeFields.SimpleDecodeChannel._
import xiangshan.backend.vector.Decoder.InstPattern._
import xiangshan.backend.vector.Decoder.NumUopOH
import xiangshan.backend.vector.Decoder.Types.{DecodeSelImm, NumWB}
import xiangshan.backend.vector.Decoder.Uop.ScalaUopTable.LogicalRegSel
import xiangshan.backend.vector.Decoder.Uop.UopInfoRenameSimple
import xiangshan.backend.vector.Decoder.util.DecodeTable
import xiangshan._
import xiangshan.backend.vector.Decoder.DecodeChannelInput
/**
 * Decodes scalar instruction families requiring per-uop operands, immediates and commit types.
 *
 * SSPUSH and SSPOPCHK use eight uops, including two moves that release the temporary registers after the SSP write.
 */
@instantiable
class ScalarMultiUopDecodeChannel(instSeq: Seq[InstPattern], extensions: Seq[ExtBase])
  (implicit val p: Parameters) extends Module with HasXSParameter {
  import ScalarMultiUopDecodeChannel._

  private val uopCounts = instSeq.map(UopInfoFieldSimple.genUopSeq(_, extensions).length)
  require(uopCounts.nonEmpty && uopCounts.forall(Set(1, 2, 4, 8)), "Scalar uop sequences must fill their one-hot count")
  private val maxSplit = uopCounts.max

  @public val in = IO(Input(new DecodeChannelInput))
  @public val out = IO(Output(new ScalarMultiUopDecodeChannelOutput(maxSplit)))

  private val rawInst = in.rawInst
  private val instFields = rawInst.asTypeOf(new XSInstBitFields)

  private val uopInfoFields = Seq.tabulate(maxSplit)(i => new UopInfoField(i, extensions))
  private val opcodeFields = Seq.tabulate(maxSplit)(i => new OpcodeField(i, extensions))
  private val fuTypeFields = Seq.tabulate(maxSplit)(i => new FuTypeField(i, extensions))
  private val logicalRegFields = Seq.tabulate(maxSplit)(i => new LogicalRegField(i, extensions))
  private val immFields = Seq.tabulate(maxSplit)(i => new UopImmInfoField(i, extensions, XLEN))
  private val commitTypeFields = Seq.tabulate(maxSplit)(i => new UopCommitTypeField(i, extensions))
  private val numUopField = new NumUopField(extensions)
  private val numUopOhField = new NumUopOhField(extensions)
  private val numWbField = new ScalarNumWbField(extensions)

  private val fields = uopInfoFields ++ opcodeFields ++ fuTypeFields ++ logicalRegFields ++
    immFields ++ commitTypeFields ++ Seq(
      numUopField, numUopOhField, numWbField, ScalarCanRobCompressField, IsSsamoswapField,
    )

  private val table = new DecodeTable(instSeq, fields)
  private val result = table.decode(rawInst)

  private val uopInfos = uopInfoFields.map(result(_))
  private val opcodes = opcodeFields.map(result(_))
  private val fuTypes = fuTypeFields.map(result(_))
  private val regInfos = logicalRegFields.map(result(_))
  private val immInfos = immFields.map(result(_))
  private val commitTypes = commitTypeFields.map(result(_))

  private val srcSelectModule = Module(new ScalarSrcSelectModule(maxSplit, IntLogicRegsWidth))
  srcSelectModule.in.instFields := instFields
  srcSelectModule.in.selectors := VecInit(regInfos.map(_.selectors))

  private val imms = immInfos.map { info =>
    val fromInst = LookupTree(info.selImm.bits, ImmUnion.immSelMap.map {
      case (sel, enum) => sel -> enum.minBitsFromInstr(rawInst).ensuring(_.getWidth == enum.len)
    })
    Mux(info.constant.valid, info.constant.bits, fromInst)
  }

  private val (privExceptionII, privExceptionVI) = {
    val isSsamoswap = result(IsSsamoswapField)
    (
      isSsamoswap && in.fromCSR.illegalInst.ssamoswap.getOrElse(false.B),
      isSsamoswap && in.fromCSR.virtualInst.ssamoswap.getOrElse(false.B),
    )
  }
  out.uopNumOH := result(numUopOhField)

  for (i <- 0 until maxSplit) {

    out.uop(i).valid := uopInfos(i).valid
    out.uop(i).bits := 0.U.asTypeOf(out.uop(i).bits)
    out.uop(i).bits.renameInfo := uopInfos(i).bits
    out.uop(i).bits.renameInfo.gpWen := uopInfos(i).bits.gpWen && srcSelectModule.out(i).dest =/= 0.U
    out.uop(i).bits.fuType := fuTypes(i)
    out.uop(i).bits.opcode := opcodes(i)
    out.uop(i).bits.lsrc1 := srcSelectModule.out(i).src1
    out.uop(i).bits.lsrc2 := srcSelectModule.out(i).src2
    out.uop(i).bits.lsrc3 := srcSelectModule.out(i).src3
    out.uop(i).bits.ldest := srcSelectModule.out(i).dest
    out.uop(i).bits.isMove := regInfos(i).isMove
    out.uop(i).bits.selImm := immInfos(i).selImm
    out.uop(i).bits.imm := imms(i)
    out.uop(i).bits.commitType := commitTypes(i)
    out.uop(i).bits.canRobCompress := result(ScalarCanRobCompressField)
    out.uop(i).bits.numWb := result(numWbField)
    out.uop(i).bits.uopIdx := i.U
    out.uop(i).bits.isFirstUop := (i == 0).B
    out.uop(i).bits.isLastUop := i.U === result(numUopField)
    out.uop(i).bits.exceptionII := privExceptionII
    out.uop(i).bits.exceptionVI := privExceptionVI
  }
}

private class ScalarSrcSelectModule(maxSplit: Int, regWidth: Int) extends Module {
  val in = IO(Input(new Bundle {
    val instFields = new XSInstBitFields
    val selectors = Vec(maxSplit, new ScalarUopRegs(LogicalRegSel.width))
  }))
  val out = IO(Output(Vec(maxSplit, new ScalarUopRegs(regWidth))))

  private def select(spec: UInt): UInt = {
    val index = spec(5, 0)
    MuxLookup(spec(8, 6), index)(Seq(
      1.U -> in.instFields.RS1,
      2.U -> (in.instFields.RS2 + index),
      3.U -> in.instFields.FS3,
      4.U -> in.instFields.RD,
      5.U -> (in.instFields.RD + index),
    ))
  }

  for (i <- out.indices) {
    val sel = in.selectors(i)
    out(i).src1 := select(sel.src1)
    out(i).src2 := select(sel.src2)
    out(i).src3 := select(sel.src3)
    out(i).dest := select(sel.dest)
  }
}

object ScalarMultiUopDecodeChannel {
  // Route whole families here so their single-uop members use the same metadata and exception rules.
  def channelExtensions(available: Seq[ExtBase], hasShadowStack: Boolean): Seq[ExtBase] = {
    val families = if (hasShadowStack) Seq(Zicfiss) else Seq.empty
    available.intersect(families)
  }

  class ScalarMultiUopDecodeChannelOutputUop(implicit p: Parameters) extends XSBundle {
    val fuType: UInt = FuType()
    val opcode: UInt = Opcode()
    val renameInfo = new UopInfoRenameSimple
    val lsrc1 = UInt(IntLogicRegsWidth.W)
    val lsrc2 = UInt(IntLogicRegsWidth.W)
    val lsrc3 = UInt(IntLogicRegsWidth.W)
    val ldest = UInt(IntLogicRegsWidth.W)
    val selImm = ValidIO(DecodeSelImm())
    val imm = UInt(32.W)
    val commitType = CommitType()
    val canRobCompress = Bool()
    val numWb = NumWB()
    val uopIdx = UopIdx()
    val isFirstUop = Bool()
    val isLastUop = Bool()
    val isMove = Bool()
    val exceptionII = Bool()
    val exceptionVI = Bool()
  }

  class ScalarMultiUopDecodeChannelOutput(val uopWidth: Int)(implicit p: Parameters) extends Bundle {
    val uop = Vec(uopWidth, ValidIO(new ScalarMultiUopDecodeChannelOutputUop))
    val uopNumOH = NumUopOH()
  }
}
