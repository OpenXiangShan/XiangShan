package xiangshan.backend.ctrlblock

import org.chipsalliance.cde.config.Parameters
import chisel3.util._
import chisel3._
import utility.GatedValidRegNext
import xiangshan.Redirect

object RedirectGenerator {
  def apply(allRedirect: Seq[ValidIO[Redirect]], robFlush: ValidIO[Redirect])
           (implicit p: Parameters): ValidIO[Redirect] = {
    val oldestOneHot = Redirect.selectOldestRedirect(allRedirect)
    val flushAfter = RegInit(0.U.asTypeOf(ValidIO(new Redirect)))
    val needFlushVec = VecInit(allRedirect.map(_.bits.robIdx.needFlush(flushAfter) || robFlush.valid))
    val oldestValid = VecInit(oldestOneHot.zip(needFlushVec).map { case (v, f) => v && !f }).asUInt.orR
    val oldestRedirect = Mux1H(oldestOneHot, allRedirect)
    val s1_redirect_bits_reg = RegEnable(oldestRedirect.bits, oldestValid)
    val s1_redirect_valid_reg = GatedValidRegNext(oldestValid)
    val flushAfterCounter = Reg(UInt(3.W))
    val robFlushOrExuFlushValid = oldestValid || robFlush.valid
    when(robFlushOrExuFlushValid) {
      flushAfter.valid := true.B
      flushAfter.bits := Mux(robFlush.valid, robFlush.bits, oldestRedirect.bits)
    }.elsewhen(!flushAfterCounter(0)) {
      flushAfter.valid := false.B
    }
    when(robFlushOrExuFlushValid) {
      flushAfterCounter := "b111".U
    }.elsewhen(flushAfterCounter(0)){
      flushAfterCounter := flushAfterCounter >> 1
    }
    val redirect = Wire(Valid(new Redirect))
    redirect.valid := s1_redirect_valid_reg && !robFlush.valid
    redirect.bits := s1_redirect_bits_reg
    redirect
  }
}
