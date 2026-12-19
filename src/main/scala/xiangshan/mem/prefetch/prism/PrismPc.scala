package xiangshan.mem.prefetch.prism

import chisel3._
import utility.{SignExt, ZeroExt}
import xiangshan.TlbCsrBundle

object PrismPc {
  def instructionStart(lastHalfword: UInt, isRvc: Bool): UInt =
    (lastHalfword - Mux(isRvc, 0.U, 2.U))(lastHalfword.getWidth - 1, 0)

  /** Recover the instruction address before its request can wait in a queue. */
  def expand(pc: UInt, csr: TlbCsrBundle): UInt = {
    val mode = Mux(csr.priv.fenceVirt, csr.vsatp.mode, csr.satp.mode)
    val translated = csr.priv.imode =/= 3.U
    Mux(translated && mode === 8.U, SignExt(pc(38, 0), 64),
      Mux(translated && mode === 9.U, SignExt(pc(47, 0), 64), ZeroExt(pc, 64)))
  }
}
