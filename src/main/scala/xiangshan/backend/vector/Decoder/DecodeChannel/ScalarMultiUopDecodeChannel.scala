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
import xiangshan.backend.vector.Decoder.DecodeFields.SimpleDecodeChannel.{
  FuTypeField, NumUopField, OpcodeField, UopInfoField, UopInfoFieldSimple,
}
import xiangshan.backend.vector.Decoder.InstPattern._
import xiangshan.backend.vector.Decoder.NumUopOH
import xiangshan.backend.vector.Decoder.Types.{DecodeSelImm, NumWB}
import xiangshan.backend.vector.Decoder.Uop.UopInfoRenameSimple
import xiangshan.backend.vector.Decoder.util.DecodeTable
import xiangshan._
import xiangshan.backend.vector.Decoder.DecodeChannelInput
/**
 * Decodes scalar instruction families requiring per-uop operands, immediates and commit types.
 *
 * SSPUSH and SSPOPCHK split into five uops, and SSRDP into one. Each uop has its own
 * register selector, constant immediate and commit type, taken from ScalaUopTable.tableZicfiss.
 * SSRDP and SSAMOSWAP are kept here with the rest of Zicfiss even though they need only one uop.
 *
 * uopNum is the exact count as a 4-bit binary value, the encoding UopBufferCtrlDecoder matches
 * against. The one-hot NumUopOH only has slots for 1, 2, 4 and 8.
 */
@instantiable
class ScalarMultiUopDecodeChannel(instSeq: Seq[InstPattern], extensions: Seq[ExtBase])
  (implicit val p: Parameters) extends Module with HasXSParameter {
  import ScalarMultiUopDecodeChannel._

  private val maxSplit = splitCounts(instSeq, extensions).max
  require(instSeq.nonEmpty && maxSplit > 0 && maxSplit <= 8)

  @public val in = IO(Input(new DecodeChannelInput))
  @public val out = IO(Output(new ScalarMultiUopDecodeChannelOutput(maxSplit)))

  private val rawInst = in.rawInst
  private val instFields = rawInst.asTypeOf(new XSInstBitFields)

  private val uopInfoFields = Seq.tabulate(maxSplit)(i => new UopInfoField(i, extensions))
  private val opcodeFields = Seq.tabulate(maxSplit)(i => new OpcodeField(i, extensions))
  private val fuTypeFields = Seq.tabulate(maxSplit)(i => new FuTypeField(i, extensions))
  private val lsrc1Fields = Seq.tabulate(maxSplit)(i => new LogicalRegField(i, 0, extensions))
  private val lsrc2Fields = Seq.tabulate(maxSplit)(i => new LogicalRegField(i, 1, extensions))
  private val lsrc3Fields = Seq.tabulate(maxSplit)(i => new LogicalRegField(i, 2, extensions))
  private val ldestFields = Seq.tabulate(maxSplit)(i => new LogicalRegField(i, 3, extensions))
  private val immFields = Seq.tabulate(maxSplit)(i => new UopImmInfoField(i, extensions, XLEN))
  private val commitTypeFields = Seq.tabulate(maxSplit)(i => new UopCommitTypeField(i, extensions))
  private val numUopField = new NumUopField(extensions)

  private val fields = uopInfoFields ++ opcodeFields ++ fuTypeFields ++
    lsrc1Fields ++ lsrc2Fields ++ lsrc3Fields ++ ldestFields ++
    immFields ++ commitTypeFields ++ Seq(
      numUopField, ScalarNumWbField, ScalarCanRobCompressField, IsSsamoswapField,
    )

  private val table = new DecodeTable(instSeq, fields)
  private val result = table.decode(rawInst)

  private val uopInfos = uopInfoFields.map(result(_))
  private val opcodes = opcodeFields.map(result(_))
  private val fuTypes = fuTypeFields.map(result(_))
  private val lsrc1Specs = lsrc1Fields.map(result(_))
  private val lsrc2Specs = lsrc2Fields.map(result(_))
  private val lsrc3Specs = lsrc3Fields.map(result(_))
  private val ldestSpecs = ldestFields.map(result(_))
  private val immInfos = immFields.map(result(_))
  private val commitTypes = commitTypeFields.map(result(_))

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
  // The top-level selection only consumes this count when the first uop is valid.
  out.uopNum := result(numUopField) +& 1.U

  for (i <- 0 until maxSplit) {
    val lsrc1 = LogicalRegField.decodeSelector(lsrc1Specs(i), instFields)
    val lsrc2 = LogicalRegField.decodeSelector(lsrc2Specs(i), instFields)
    val lsrc3 = LogicalRegField.decodeSelector(lsrc3Specs(i), instFields)
    val ldest = LogicalRegField.decodeSelector(ldestSpecs(i), instFields)

    out.uop(i).valid := uopInfos(i).valid
    out.uop(i).bits := 0.U.asTypeOf(out.uop(i).bits)
    out.uop(i).bits.renameInfo := uopInfos(i).bits
    out.uop(i).bits.renameInfo.gpWen := uopInfos(i).bits.gpWen && ldest =/= 0.U
    out.uop(i).bits.fuType := fuTypes(i)
    out.uop(i).bits.opcode := opcodes(i)
    out.uop(i).bits.lsrc1 := lsrc1
    out.uop(i).bits.lsrc2 := lsrc2
    out.uop(i).bits.lsrc3 := lsrc3
    out.uop(i).bits.ldest := ldest
    out.uop(i).bits.selImm := immInfos(i).selImm
    out.uop(i).bits.imm := imms(i)
    out.uop(i).bits.commitType := commitTypes(i)
    out.uop(i).bits.canRobCompress := result(ScalarCanRobCompressField)
    out.uop(i).bits.numWb := result(ScalarNumWbField)
    out.uop(i).bits.uopIdx := i.U
    out.uop(i).bits.isFirstUop := (i == 0).B
    out.uop(i).bits.isLastUop := i.U === result(numUopField)
    out.uop(i).bits.exceptionII := privExceptionII
    out.uop(i).bits.exceptionVI := privExceptionVI
  }
}

object ScalarMultiUopDecodeChannel {
  // Route whole families here so their single-uop members use the same metadata and exception rules.
  def channelExtensions(available: Seq[ExtBase], hasShadowStack: Boolean): Seq[ExtBase] = {
    val families = if (hasShadowStack) Seq(Zicfiss) else Seq.empty
    available.intersect(families)
  }

  def splitCounts(insts: Seq[InstPattern], extensions: Seq[ExtBase]): Seq[Int] =
    insts.map(UopInfoFieldSimple.genUopSeq(_, extensions).length).distinct.sorted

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
    // Exact uop count, binary encoded; meaningful only when uop.head.valid is true.
    val uopNum = UInt(NumUopOH.width.W)
  }
}
