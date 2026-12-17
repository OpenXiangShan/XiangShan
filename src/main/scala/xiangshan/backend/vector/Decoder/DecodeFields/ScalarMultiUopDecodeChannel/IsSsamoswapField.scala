package xiangshan.backend.vector.Decoder.DecodeFields.ScalarMultiUopDecodeChannel

import chisel3.util.BitPat
import xiangshan.backend.vector.Decoder.InstPattern.{InstPattern, SsamoswapInstPattern}
import xiangshan.backend.vector.Decoder.util.BoolDecodeField

object IsSsamoswapField extends BoolDecodeField[InstPattern] {

  override def name: String = "isSsamoswap"

  override def genTable(inst: InstPattern): BitPat = inst match {
    case _: SsamoswapInstPattern => y
    case _ => n
  }
}
