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
    // Keep the most recent flush for four cycles. Shift the event itself
    // so expiry does not feed back into redirect arbitration.
    val flushAfter = Wire(Valid(new Redirect))
    val recent = RegInit(0.U(4.W))
    flushAfter.valid := recent.orR
    val needFlushVec = VecInit(allRedirect.map(_.bits.robIdx.needFlush(flushAfter) || robFlush.valid))
    val oldestValid = VecInit(oldestOneHot.zip(needFlushVec).map { case (v, f) => v && !f }).asUInt.orR
    val oldestRedirect = Mux1H(oldestOneHot, allRedirect)
    val s1_redirect_bits_reg = RegNext(oldestRedirect.bits)
    val s1_redirect_valid_reg = GatedValidRegNext(oldestValid)
    val capture = oldestValid || robFlush.valid
    recent := Cat(recent(2, 0), capture)
    flushAfter.bits := RegEnable(Mux(robFlush.valid, robFlush.bits, oldestRedirect.bits), capture)
    val redirect = Wire(Valid(new Redirect))
    redirect.valid := s1_redirect_valid_reg && !robFlush.valid
    redirect.bits := s1_redirect_bits_reg
    redirect
  }
}
