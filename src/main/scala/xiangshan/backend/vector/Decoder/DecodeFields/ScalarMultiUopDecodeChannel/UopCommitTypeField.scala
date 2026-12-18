package xiangshan.backend.vector.Decoder.DecodeFields.ScalarMultiUopDecodeChannel

import chisel3.UInt
import chisel3.util.BitPat
import xiangshan.CommitType
import xiangshan.backend.decode.isa.Extensions.ExtBase
import xiangshan.backend.vector.Decoder.DecodeFields.SimpleDecodeChannel.{CommitTypeField, UopInfoFieldSimple}
import xiangshan.backend.vector.Decoder.InstPattern.InstPattern
import xiangshan.backend.vector.Decoder.Uop.ScalaUopTable
import xiangshan.backend.vector.Decoder.util.DecodeField
import xiangshan.backend.vector.util.ChiselTypeExt.UIntToUIntField

/** Ordinary uops inherit the instruction's commit classification. */
class UopCommitTypeField(uopIdx: Int, extensions: Seq[ExtBase])
  extends DecodeField[InstPattern, UInt] {

  override def name: String = s"uopCommitType$uopIdx"

  override def chiselType: UInt = CommitType()

  override def genTable(op: InstPattern): BitPat = {
    UopInfoFieldSimple.genUopSeq(op, extensions).lift(uopIdx)
      .flatMap(uop => ScalaUopTable.metadata(uop).commitType)
      .map(_.toBitPat).getOrElse(CommitTypeField.genTable(op))
  }
}
