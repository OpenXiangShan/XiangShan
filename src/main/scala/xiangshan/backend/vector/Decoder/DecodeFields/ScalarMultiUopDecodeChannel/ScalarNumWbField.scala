package xiangshan.backend.vector.Decoder.DecodeFields.ScalarMultiUopDecodeChannel

import chisel3._
import chisel3.util.BitPat
import xiangshan.backend.decode.isa.Extensions.ExtBase
import xiangshan.backend.decode.opcode.Opcode.StuOpcodes
import xiangshan.backend.vector.Decoder.DecodeFields.SimpleDecodeChannel.UopInfoFieldSimple
import xiangshan.backend.vector.Decoder.InstPattern.InstPattern
import xiangshan.backend.vector.Decoder.Types.NumWB
import xiangshan.backend.vector.Decoder.Uop.ScalaUopTable.MoveFromZero
import xiangshan.backend.vector.Decoder.util.DecodeField
import xiangshan.backend.vector.util.ChiselTypeExt.UIntToUIntField

/** Eliminated moves have no writeback. Stores write back address and data separately. */
class ScalarNumWbField(extensions: Seq[ExtBase]) extends DecodeField[InstPattern, UInt] {

  override def name: String = "numWb"

  override def chiselType: UInt = NumWB()

  override def genTable(inst: InstPattern): BitPat = {
    val uops = UopInfoFieldSimple.genUopSeq(inst, extensions)
    val numWb = uops.count(!_.getTraits.contains(MoveFromZero)) + uops.count(_.factory == StuOpcodes)
    (numWb - 1).U(NumWB.width.W).toBitPat
  }
}
