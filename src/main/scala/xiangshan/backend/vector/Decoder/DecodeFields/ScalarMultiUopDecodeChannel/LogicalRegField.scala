package xiangshan.backend.vector.Decoder.DecodeFields.ScalarMultiUopDecodeChannel

import chisel3._
import chisel3.util.BitPat
import xiangshan.backend.decode.isa.Extensions.ExtBase
import xiangshan.backend.vector.Decoder.DecodeFields.SimpleDecodeChannel.UopInfoFieldSimple
import xiangshan.backend.vector.Decoder.InstPattern.InstPattern
import xiangshan.backend.vector.Decoder.Uop.ScalaUopTable
import xiangshan.backend.vector.Decoder.Uop.ScalaUopTable.{LogicalRegSel, MoveFromZero}
import xiangshan.backend.vector.Decoder.util.DecodeField
import xiangshan.backend.vector.util.ChiselTypeExt.UIntToUIntField

class ScalarUopRegs(regWidth: Int) extends Bundle {
  val src1 = UInt(regWidth.W)
  val src2 = UInt(regWidth.W)
  val src3 = UInt(regWidth.W)
  val dest = UInt(regWidth.W)
}

class ScalarRegInfo extends Bundle {
  val selectors = new ScalarUopRegs(LogicalRegSel.width)
  val isMove = Bool()
}

/** Per-uop register selectors and move elimination for split scalar instructions. */
class LogicalRegField(uopIdx: Int, extensions: Seq[ExtBase])
  extends DecodeField[InstPattern, ScalarRegInfo] {

  override def name: String = s"logicalReg$uopIdx"

  override def chiselType: ScalarRegInfo = new ScalarRegInfo

  override def genTable(op: InstPattern): BitPat = {
    UopInfoFieldSimple.genUopSeq(op, extensions).lift(uopIdx).map { uop =>
      val m = ScalaUopTable.metadata(uop)
      val regs = Seq(m.src1, m.src2, m.src3, m.dest)
      val isMove = if (uop.getTraits.contains(MoveFromZero)) BitPat.Y() else BitPat.N()
      regs.map(_.encode.U(LogicalRegSel.width.W).toBitPat).reduce(_ ## _) ## isMove
    }.getOrElse(default)
  }
}
