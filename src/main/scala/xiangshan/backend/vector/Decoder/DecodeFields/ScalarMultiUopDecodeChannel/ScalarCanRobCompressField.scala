package xiangshan.backend.vector.Decoder.DecodeFields.ScalarMultiUopDecodeChannel

import chisel3.util.BitPat
import xiangshan.backend.vector.Decoder.DecodeFields.SimpleDecodeChannel.CanRobCompressField
import xiangshan.backend.vector.Decoder.InstPattern.{
  InstPattern, SsamoswapInstPattern, SspopchkInstPattern, SspushInstPattern, SsrdpInstPattern,
}
import xiangshan.backend.vector.Decoder.util.BoolDecodeField

object ScalarCanRobCompressField extends BoolDecodeField[InstPattern] {

  override def name: String = "canRobCompress"

  override def genTable(inst: InstPattern): BitPat = inst match {
    case _: SspushInstPattern | _: SspopchkInstPattern | _: SsrdpInstPattern | _: SsamoswapInstPattern => n
    case _ => CanRobCompressField.genTable(inst)
  }
}
