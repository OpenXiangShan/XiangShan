package xiangshan.backend.vector.Decoder.DecodeFields.ScalarMultiUopDecodeChannel

import chisel3._
import chisel3.util.{BitPat, ValidIO}
import xiangshan.backend.decode.isa.Extensions.ExtBase
import xiangshan.backend.vector.Decoder.DecodeFields.SimpleDecodeChannel.{SelImmField, UopInfoFieldSimple}
import xiangshan.backend.vector.Decoder.InstPattern.InstPattern
import xiangshan.backend.vector.Decoder.Types.DecodeSelImm
import xiangshan.backend.vector.Decoder.Uop.ScalaUopTable
import xiangshan.backend.vector.Decoder.util.DecodeField
import xiangshan.backend.vector.util.ChiselTypeExt.UIntToUIntField

class UopImmInfo extends Bundle {
  val selImm = ValidIO(DecodeSelImm())
  val constant = ValidIO(UInt(32.W))
}

/** Use the instruction immediate unless the uop supplies a packed constant. */
class UopImmInfoField(uopIdx: Int, extensions: Seq[ExtBase], xlen: Int)
  extends DecodeField[InstPattern, UopImmInfo] {

  override def name: String = s"uopImmInfo$uopIdx"

  override def chiselType: UopImmInfo = new UopImmInfo

  override def genTable(op: InstPattern): BitPat = {
    val spec = UopInfoFieldSimple.genUopSeq(op, extensions).lift(uopIdx)
      .flatMap(uop => ScalaUopTable.metadata(uop).imm)
    spec match {
      case Some(s) =>
        val valid = if (s.sel.litValue == DecodeSelImm.NO.litValue) BitPat.N() else BitPat.Y()
        valid ## s.sel.toBitPat ## BitPat.Y() ## s.value(xlen).U(32.W).toBitPat
      case None => SelImmField.genTable(op) ## BitPat.N() ## BitPat.dontCare(32)
    }
  }
}
