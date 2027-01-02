package xiangshan.backend.fu.wrapper

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import chisel3.util.log2Up
import utility.{SignExt, ZeroExt}
import xiangshan.backend.decode.ImmUnion
import xiangshan.backend.fu.{BranchModule, FuConfig, FuncUnit}
import xiangshan.backend.datapath.DataConfig.VAddrData
import xiangshan.{RedirectLevel, SelImm, XSModule}
import xiangshan.frontend.PcInit
import xiangshan.frontend.bpu.BranchAttribute
import xiangshan.tracertl.TraceRTLChoose

class AddrAddModule(implicit p: Parameters) extends XSModule {
  val io = IO(new Bundle {
    val pcExtend = Input(UInt((VAddrBits + 2).W))
    val taken = Input(Bool())
    val isRVC = Input(Bool())
    val imm = Input(UInt(32.W)) // branch inst only support 12 bits immediate num
    val target = Output(UInt(XLEN.W))
    val nextPcOffset = Input(UInt((FetchBlockInstOffsetWidth + 2).W))
  })
  val immMinWidth = FuConfig.BrhCfg.immType.map(x => x.len).max
  print(s"[Branch]: immMinWidth = $immMinWidth\n")
  io.target := SignExt(Mux(io.taken,
    io.pcExtend + SignExt(io.imm(immMinWidth + 2, 0), VAddrBits + 2),
    io.pcExtend + io.nextPcOffset
  ), XLEN)
}

class BranchUnit(cfg: FuConfig)(implicit p: Parameters) extends FuncUnit(cfg) {
  val dataModule = Module(new BranchModule)
  val addModule = Module(new AddrAddModule)
  dataModule.io.src(0) := io.in.bits.data.src(0) // rs1
  dataModule.io.src(1) := io.in.bits.data.src(1) // rs2
  dataModule.io.func := io.in.bits.ctrl.fuOpType
  dataModule.io.predTaken := io.in.bits.ctrl.predictInfo.get.predTaken

  // TraceRTL has no GPR values: resolve the branch with the traced outcome
  val taken = TraceRTLChoose(dataModule.io.taken, io.in.bits.ctrl.tracertlInfo.get.isTaken)
  val mispredict = TraceRTLChoose(dataModule.io.mispredict, dataModule.io.predTaken =/= taken)

  // TraceRTL frontend sign-guards predicted targets (traceGuardedPc) and does not model
  // translation mode, so sign-extend the PC there too; otherwise a bare/guest zero-extension
  // would mismatch the predicted guard bit and spuriously redirect upper-half branches.
  val pcExtend = TraceRTLChoose(
    io.instrAddrTransType.get.extend(io.in.bits.data.pc.get, VAddrBits + 2),
    SignExt(io.in.bits.data.pc.get, VAddrBits + 2)
  )
  addModule.io.pcExtend := pcExtend
  addModule.io.imm := io.in.bits.data.imm // imm
  addModule.io.taken := taken
  addModule.io.isRVC := io.in.bits.ctrl.isRVC.get
  addModule.io.nextPcOffset := io.in.bits.data.nextPcOffset.get

  io.out.valid := io.in.valid
  io.in.ready := io.out.ready

  val brhPredictTarget = io.in.bits.ctrl.predictInfo.get.target
  val brhRealTarget = addModule.io.target(GuardedVAddrBits - 1, 0)
  val targetWrong = dataModule.io.predTaken && taken && (brhRealTarget =/= brhPredictTarget)
  val isMisPred = mispredict || targetWrong
  io.out.bits.res.data := 0.U
  io.out.bits.res.redirect.get match {
    case redirect =>
      redirect.valid := io.out.valid && isMisPred
      redirect.bits := 0.U.asTypeOf(io.out.bits.res.redirect.get.bits)
      redirect.bits.level := RedirectLevel.flushAfter
      redirect.bits.robIdx := io.in.bits.ctrl.robIdx
      redirect.bits.ftqIdx := io.in.bits.ctrl.ftqIdx.get
      redirect.bits.ftqOffset := io.in.bits.ctrl.ftqOffset.get
      redirect.bits.fullTarget := addModule.io.target
      redirect.bits.isMisPred := isMisPred
      redirect.bits.taken := taken
      redirect.bits.target := addModule.io.target
      redirect.bits.pc := pcExtend(VAddrBits, 0)
      redirect.bits.backendIAF := false.B
      redirect.bits.backendIPF := false.B
      redirect.bits.backendIGPF := false.B
      redirect.bits.attribute := io.toFrontendBJUResolve.get.bits.attribute
      redirect.bits.tracertlInfo.foreach(_ := io.in.bits.ctrl.tracertlInfo.get)
  }
  io.toFrontendBJUResolve.get.valid := io.out.valid
  io.toFrontendBJUResolve.get.bits.ftqIdx := io.in.bits.ctrl.ftqIdx.get
  io.toFrontendBJUResolve.get.bits.ftqOffset := io.in.bits.ctrl.ftqOffset.get
  io.toFrontendBJUResolve.get.bits.pc := PcInit(pcExtend(VAddrBits - 1, 0))
  io.toFrontendBJUResolve.get.bits.target := PcInit(addModule.io.target(VAddrBits - 1, 0))
  io.toFrontendBJUResolve.get.bits.taken := taken
  io.toFrontendBJUResolve.get.bits.mispredict := isMisPred
  io.toFrontendBJUResolve.get.bits.attribute.branchType := BranchAttribute.BranchType.Conditional
  io.toFrontendBJUResolve.get.bits.attribute.rasAction := 0.U
  io.toFrontendBJUResolve.get.bits.debug_isRVC.foreach(_ := io.in.bits.ctrl.isRVC.get)
  connect0LatencyCtrlSingal
}
