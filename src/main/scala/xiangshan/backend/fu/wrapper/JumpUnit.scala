package xiangshan.backend.fu.wrapper

import chisel3._
import chisel3.util.Cat
import org.chipsalliance.cde.config.Parameters
import utility.SignExt
import xiangshan.backend.datapath.DataConfig.VAddrData
import xiangshan.backend.fu.{FuConfig, PipedFuncUnit}
import xiangshan.frontend.{PcInit, PrunedAddrInit}
import xiangshan.frontend.bpu.BranchAttribute.BranchType
import xiangshan.{JumpOpType, Redirect, RedirectLevel}

private[wrapper] object TargetMismatch {
  // If predicted is the sum, each bit determines its incoming carry.
  // Check neighboring carries in parallel, without waiting for the target adder.
  def apply(base: UInt, offset: UInt, predicted: UInt): UInt = {
    val carry = (base & offset) | ((base | offset) & ~predicted)
    base ^ offset ^ predicted ^ (carry << 1)(predicted.getWidth - 1, 0)
  }
}

class JumpUnit(cfg: FuConfig)(implicit p: Parameters) extends PipedFuncUnit(cfg) {
  // associated with AddrData's position of NJmpCfg.srcData
  private val src = io.in.bits.data.src(0)
  private val pc = io.instrAddrTransType.get.extend(io.in.bits.data.pc.get, cfg.destDataBits)
  private val imm = io.in.bits.data.imm
  private val func = io.in.bits.ctrl.fuOpType
  // XSError(func =/= NewJumpOpType.j && func =/= NewJumpOpType.jr, p"func ${Binary(func)} is not new_jump type uop")

  // j:  pc       + imm -> pc
  // ja: GPR[rs1] + imm -> pc
  private val isJr = JumpOpType.jumpUopisjr(func)
  // BypassNetwork supplies the low PC bits in src for a direct jump.
  // The translation mode still determines the extension in this stage.
  private val width = VAddrData().dataWidth
  private val upper = Mux(isJr, src(XLEN - 1, width), pc(XLEN - 1, width))
  private val base = Cat(upper, src(width - 1, 0))
  private val offset = SignExt(imm, XLEN)
  private val jumpTarget = base + offset

  private val trans = io.instrAddrTransType.get
  private val predict = io.in.bits.ctrl.predictInfo.get
  private val expected = trans.extend(predict.target, XLEN)
  private val mismatch = TargetMismatch(base, offset, expected)
  private val needRedirect = !predict.predTaken || mismatch(width - 1, 0).orR
  // A matching prediction must have a legal extension in the active translation mode.
  // Fault reporting still uses the full architectural target.
  private val badExtension = (trans.shouldBeSext || trans.shouldBeZext) && mismatch(XLEN - 1, width).orR
  private val predictedFault = trans.checkAccessFault(expected) || trans.checkPageFault(expected) ||
    trans.checkGuestPageFault(expected)

  val redirect: Redirect = io.out.bits.res.redirect.get.bits
  val redirectValid: Bool = io.out.bits.res.redirect.get.valid
  redirectValid := io.in.valid && (needRedirect || badExtension || predictedFault)
  redirect := 0.U.asTypeOf(redirect)
  redirect.level := RedirectLevel.flushAfter
  redirect.robIdx := io.in.bits.ctrl.robIdx
  redirect.ftqIdx := io.in.bits.ctrl.ftqIdx.get
  redirect.ftqOffset := io.in.bits.ctrl.ftqOffset.get
  redirect.fullTarget := jumpTarget
  redirect.taken := true.B
  redirect.target := jumpTarget
  redirect.pc := io.in.bits.data.pc.get
  redirect.isMisPred := needRedirect
  // If the result bit is zero, its carry out equals a | b. If
  // it is one, the carry equals a & b. Check a constant high field in
  // parallel and wait for the actual adder only at the field boundary.
  private val zerosMiss = base ^ offset ^ ((base | offset) << 1)
  private val onesMiss = ~(base ^ offset ^ ((base & offset) << 1))
  private def allZeroFrom(k: Int): Bool = !jumpTarget(k) && !zerosMiss(XLEN - 1, k + 1).orR
  private def signExtended(k: Int): Bool =
    Mux(jumpTarget(k), !onesMiss(XLEN - 1, k + 1).orR, !zerosMiss(XLEN - 1, k + 1).orR)

  redirect.backendIAF := trans.bare && !allZeroFrom(PAddrBits)
  redirect.backendIPF := trans.sv39 && !signExtended(38) || trans.sv48 && !signExtended(47)
  redirect.backendIGPF := trans.sv39x4 && !allZeroFrom(41) || trans.sv48x4 && !allZeroFrom(50)
  redirect.attribute := io.toFrontendBJUResolve.get.bits.attribute
  //  redirect.debug_runahead_checkpoint_id := uop.debugInfo.runahead_checkpoint_id // Todo: assign it

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.res.data := 0.U
  io.toFrontendBJUResolve.get.valid := io.out.valid
  io.toFrontendBJUResolve.get.bits.ftqIdx := io.in.bits.ctrl.ftqIdx.get
  io.toFrontendBJUResolve.get.bits.ftqOffset := io.in.bits.ctrl.ftqOffset.get
  io.toFrontendBJUResolve.get.bits.pc := PcInit(pc(VAddrBits - 1, 0))
  io.toFrontendBJUResolve.get.bits.target := PcInit(jumpTarget(VAddrBits - 1, 0))
  io.toFrontendBJUResolve.get.bits.taken := true.B
  io.toFrontendBJUResolve.get.bits.mispredict := needRedirect
  io.toFrontendBJUResolve.get.bits.attribute.branchType := Mux(isJr, BranchType.Indirect, BranchType.Direct) // jr / j
  io.toFrontendBJUResolve.get.bits.attribute.rasAction := io.in.bits.ctrl.rasAction.get
  io.toFrontendBJUResolve.get.bits.debug_isRVC.foreach(_ := io.in.bits.ctrl.isRVC.get)
  connect0LatencyCtrlSingal
}
