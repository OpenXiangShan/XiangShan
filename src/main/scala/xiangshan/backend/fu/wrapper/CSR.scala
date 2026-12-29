/***************************************************************************************
* Copyright (c) 2022-2026 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xiangshan.backend.fu.wrapper

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility._
import xiangshan._
import xiangshan.backend.fu.NewCSR._
import xiangshan.backend.fu.util._
import xiangshan.backend.fu.{FuConfig, FuncUnit}
import device._
import system.HasSoCParameter
import xiangshan.ExceptionNO._
import xiangshan.backend.Bundles.{ExceptionInfo, TrapInstInfo}
import xiangshan.backend.decode.Imm_Z
import xiangshan.backend.fu.NewCSR.CSRBundles.{InterruptState, PrivState}
import xiangshan.backend.fu.NewCSR.CSRDefines.PrivMode
import xiangshan.backend.fu.NewCSR.CSREvents.TargetPCBundle
import xiangshan.backend.fu.vector.Bundles.{Vl, Vstart}
import xiangshan.backend.rob.RobPtr
import xiangshan.backend.trace.TraceCSR
import xiangshan.ext.ExtCsrAccessIO
import xiangshan.frontend.ftq.FtqPtr
import xiangshan.tracertl.TraceFakeSatpPpn
import CSRConst._

class CSR(cfg: FuConfig)(implicit p: Parameters) extends FuncUnit(cfg)
  with HasCircularQueuePtrHelper with HasCriticalErrors with HasSoCParameter
{
  val csrIn = io.csrio.get
  val csrOut = io.csrio.get
  val csrToDecode = io.csrToDecode.get

  val setFsDirty = csrIn.fpu.dirtyFs
  val setFflags = csrIn.fpu.fflags

  val setVsDirty = csrIn.vpu.dirtyVs
  val setVstart = csrIn.vpu.setVstart
  val setVtype = csrIn.vpu.setVtype
  val setVxsat = csrIn.vpu.setVxsat

  val flushPipe = Wire(Bool())
  val satpFlush = Wire(Bool())
  val flush = io.flush.valid

  /** Alias of input signals */
  val (valid, src1, imm, func) = (
    io.in.valid,
    io.in.bits.data.src(0),
    io.in.bits.data.imm(Imm_Z().len - 1, 0),
    io.in.bits.ctrl.fuOpType
  )

  // split imm/src1/rd from IMM_Z: src1/rd for tval
  val addr = Imm_Z().getCSRAddr(imm)
  val rd   = Imm_Z().getRD(imm)
  val rs1  = Imm_Z().getRS1(imm)
  val imm5 = Imm_Z().getImm5(imm)
  val csri = ZeroExt(imm5, XLEN)

  private val isEcall  = CSROpType.isSystemOp(func) && addr === privEcall
  private val isEbreak = CSROpType.isSystemOp(func) && addr === privEbreak
  private val isMNret  = CSROpType.isSystemOp(func) && addr === privMNret
  private val isMret   = CSROpType.isSystemOp(func) && addr === privMret
  private val isSret   = CSROpType.isSystemOp(func) && addr === privSret
  private val isDret   = CSROpType.isSystemOp(func) && addr === privDret
  private val isWfi    = CSROpType.isWfi(func)
  private val isCSRAcc = CSROpType.isCsrAccess(func)

  val csrMod = Module(new NewCSR)
  val trapInstMod = Module(new TrapInstMod)
  val trapTvalMod = Module(new TrapTvalMod)
  val satpFlushMod = Module(new SatpFlushMod)

  private val privState = csrMod.io.status.privState
  // The real reg value in CSR, with no read mask
  private val regOut = csrMod.io.out.bits.regOut
  private val src = Mux(CSROpType.needImm(func), csri, src1)
  private val wdata = LookupTree(func, Seq(
    CSROpType.wrt  -> src1,
    CSROpType.set  -> (regOut | src1),
    CSROpType.clr  -> (regOut & (~src1).asUInt),
    CSROpType.wrti -> csri,
    CSROpType.seti -> (regOut | csri),
    CSROpType.clri -> (regOut & (~csri).asUInt),
  ).map { case (k, v) => k.encode -> v })

  private val csrAccess = valid && CSROpType.isCsrAccess(func)
  private val csrWen = valid && (
    CSROpType.isCSRRW(func) ||
    CSROpType.isCSRRSorRC(func) && rs1 =/= 0.U
  )
  private val csrRen = valid && (
    CSROpType.isCSRRW(func) && rd =/= 0.U ||
    CSROpType.isCSRRSorRC(func)
  )

  private val waddrReg = RegEnable(addr, 0.U(12.W), io.in.fire)
  private val wdataReg = RegEnable(wdata, 0.U(64.W), io.in.fire)

  private val robIdxReg = RegEnable(io.in.bits.ctrl.robIdx, io.in.fire)
  private val thisRobIdx = Wire(new RobPtr)
  when (io.in.valid) {
    thisRobIdx := io.in.bits.ctrl.robIdx
  }.otherwise {
    thisRobIdx := robIdxReg
  }
  private val redirectFlush = thisRobIdx.needFlush(io.flush)

  csrMod.io.in match {
    case in =>
      in.valid := valid
      in.bits.wen := csrWen
      in.bits.ren := csrRen
      in.bits.op  := CSROpType.getCSROp(func)
      in.bits.addr := addr
      in.bits.src := src
      in.bits.wdata := wdataReg
      in.bits.mret := isMret
      in.bits.mnret := isMNret
      in.bits.sret := isSret
      in.bits.dret := isDret
      in.bits.redirectFlush := redirectFlush
      in.bits.tracertlInfo.foreach(_ := io.in.bits.ctrl.tracertlInfo.get)
  }
  csrMod.io.trapInst := trapInstMod.io.currentTrapInst
  csrMod.io.fetchMalTval := trapTvalMod.io.tval
  csrMod.io.fromMem.excpVA  := csrIn.memExceptionVAddr
  csrMod.io.fromMem.excpGPA := csrIn.memExceptionGPAddr
  csrMod.io.fromMem.excpIsForVSnonLeafPTE := csrIn.memExceptionIsForVSnonLeafPTE
  csrMod.io.oldSatpMode  := satpFlushMod.out.oldSatpMode
  csrMod.io.oldVsatpMode := satpFlushMod.out.oldVsatpMode
  csrMod.io.oldPrivState := satpFlushMod.out.oldPrivState

  csrMod.io.fromRob.trap.valid := csrIn.exception.valid
  csrMod.io.fromRob.trap.bits.pc := csrIn.exception.bits.pc
  csrMod.io.fromRob.trap.bits.instr.zip(csrIn.exception.bits.instr).foreach { case (sink, source) =>
    sink := source
  }
  csrMod.io.fromRob.trap.bits.pcGPA := csrIn.exception.bits.gpaddr
  // Todo: shrink the width of trap vector.
  // We use 64bits trap vector in CSR, and 24 bits exceptionVec in exception bundle.
  csrMod.io.fromRob.trap.bits.trapVec := csrIn.exception.bits.exceptionVec.asUInt
  csrMod.io.fromRob.trap.bits.crossPageIPFFix := csrIn.exception.bits.crossPageIPFFix
  csrMod.io.fromRob.trap.bits.interruptState := csrIn.exception.bits.interruptState
  csrMod.io.fromRob.trap.bits.trigger := csrIn.exception.bits.trigger
  csrMod.io.fromRob.trap.bits.isHls := csrIn.exception.bits.isHls
  csrMod.io.fromRob.trap.bits.isFetchMalAddr := csrIn.exception.bits.isFetchMalAddr
  csrMod.io.fromRob.trap.bits.isForVSnonLeafPTE := csrIn.exception.bits.isForVSnonLeafPTE
  csrMod.io.fromRob.trap.bits.satpFlushFirstFetchFault := csrIn.exception.bits.satpFlushFirstFetchFault
  csrMod.io.fromRob.trap.bits.isFormer := csrIn.exception.bits.isFormer
  csrMod.io.fromRob.diffCommitForTrap.zip(csrIn.diffCommitForTrap).foreach { case (sink, source) =>
    sink := source
  }
  csrIn.diffArchEvent.zip(csrMod.io.diffArchEvent).foreach { case (sink, source) =>
    sink := source
  }
  csrMod.io.fromRob.trap.bits.tracertlInfo.foreach(_ := csrIn.exception.bits.tracertlInfo.get)

  csrMod.io.fromRob.commit.fflags := setFflags
  csrMod.io.fromRob.commit.fsDirty := setFsDirty
  csrMod.io.fromRob.commit.vxsat := setVxsat
  csrMod.io.fromRob.commit.vsDirty := setVsDirty
  csrMod.io.fromRob.commit.vstart := setVstart
  // Todo: correct vtype
  csrMod.io.fromRob.commit.vtype.valid := setVtype.valid
  csrMod.io.fromRob.commit.vtype.bits.VILL := setVtype.bits(XLEN - 1)
  csrMod.io.fromRob.commit.vtype.bits.VMA := setVtype.bits(7)
  csrMod.io.fromRob.commit.vtype.bits.VTA := setVtype.bits(6)
  csrMod.io.fromRob.commit.vtype.bits.VSEW := setVtype.bits(5, 3)
  csrMod.io.fromRob.commit.vtype.bits.VLMUL := setVtype.bits(2, 0)

  csrMod.io.fromRob.commit.instNum.valid := true.B  // Todo: valid control signal
  csrMod.io.fromRob.commit.instNum.bits  := csrIn.perf.retiredInstr

  csrMod.io.icountEvent := csrIn.icountEvent
  csrOut.icountResponse := RegNext(csrMod.io.status.icount, 0.U.asTypeOf(new IcountResponse))

  csrMod.io.fromRename.diffVl.zip(csrIn.vpu.diffVl).foreach { case (sink, source) =>
    sink := source
  }

  csrOut.extCsr.zip(csrMod.io.extCsr).foreach { case (outer, inner) => outer <> inner }
  csrMod.io.fromVecExcpMod.busy := io.csrin.get.fromVecExcpMod.busy

  csrMod.io.perf  := csrIn.perf

  csrMod.platformIRP.MEIP := csrIn.externalInterrupt.meip
  csrMod.platformIRP.MTIP := csrIn.externalInterrupt.mtip
  csrMod.platformIRP.MSIP := csrIn.externalInterrupt.msip
  csrMod.platformIRP.SEIP := csrIn.externalInterrupt.seip
  csrMod.platformIRP.STIP := false.B
  csrMod.platformIRP.VSEIP := false.B // Todo
  csrMod.platformIRP.VSTIP := false.B // Todo
  csrMod.platformIRP.debugIP := csrIn.externalInterrupt.debug
  csrMod.nonMaskableIRP.NMI_43 := csrIn.externalInterrupt.nmi.nmi_43
  csrMod.nonMaskableIRP.NMI_31 := csrIn.externalInterrupt.nmi.nmi_31

  csrMod.io.fromTop.hartId := io.csrin.get.hartId
  csrMod.io.fromTop.clintTime := io.csrin.get.clintTime
  csrMod.io.fromTop.l2FlushDone := io.csrin.get.l2FlushDone
  csrMod.io.fromTop.reset_mtvec.foreach(_ := io.csrin.get.reset_mtvec.get)
  csrMod.io.fromTop.criticalErrorState := io.csrin.get.criticalErrorState
  private val csrModOutValid = csrMod.io.out.valid
  private val csrModOut      = csrMod.io.out.bits

  trapInstMod.io.fromDecode.trapInstInfo := RegNextWithEnable(io.csrin.get.trapInstInfo, hasInit = true)
  trapInstMod.io.fromRob.flush.valid := io.flush.valid
  trapInstMod.io.fromRob.flush.bits.ftqPtr := io.flush.bits.ftqIdx
  trapInstMod.io.fromRob.flush.bits.ftqOffset := io.flush.bits.ftqOffset
  trapInstMod.io.fromRob.isInterrupt.valid := csrIn.exception.valid
  trapInstMod.io.fromRob.isInterrupt.bits := csrIn.exception.bits.interruptState.interruptVec.valid
  trapInstMod.io.faultCsrUop.valid         := csrMod.io.out.valid && (csrMod.io.out.bits.EX_II || csrMod.io.out.bits.EX_VI)
  trapInstMod.io.faultCsrUop.bits.fuOpType := DataHoldBypass(io.in.bits.ctrl.fuOpType, io.in.fire)
  trapInstMod.io.faultCsrUop.bits.imm      := DataHoldBypass(io.in.bits.data.imm, io.in.fire)
  trapInstMod.io.faultCsrUop.bits.ftqInfo.ftqPtr    := DataHoldBypass(io.in.bits.ctrl.ftqIdx.get, io.in.fire)
  trapInstMod.io.faultCsrUop.bits.ftqInfo.ftqOffset := DataHoldBypass(io.in.bits.ctrl.ftqOffset.get, io.in.fire)
  // Clear trap instruction when instruction fault trap(EX_II, EX_VI) occurs.
  trapInstMod.io.readClear := (csrMod.io.fromRob.trap match {
    case t =>
      t.valid && !t.bits.interruptState.interruptVec.valid && (t.bits.trapVec(EX_II) || t.bits.trapVec(EX_VI))
  })

  trapTvalMod.io.targetPc := csrMod.io.trapTargetPc
  trapTvalMod.io.clear := csrIn.exception.valid && csrIn.exception.bits.isFetchMalAddr
  trapTvalMod.io.fromCtrlBlock.flush := io.flush
  trapTvalMod.io.fromCtrlBlock.robDeqPtr := io.csrio.get.robDeqPtr

  satpFlushMod.in.satp.valid  := csrMod.io.status.satp.valid
  satpFlushMod.in.satp.bits   := csrMod.io.status.satp.bits
  satpFlushMod.in.vsatp.valid := csrMod.io.status.vsatp.valid
  satpFlushMod.in.vsatp.bits  := csrMod.io.status.vsatp.bits
  satpFlushMod.in.privState   := csrMod.io.status.privState

  val imsic = Module(new aia.IMSIC_WRAP(soc.IMSICParams))
  imsic.fromCSR.addr.valid := csrMod.toAIA.addr.valid
  imsic.fromCSR.addr.bits.addr := csrMod.toAIA.addr.bits.addr
  imsic.fromCSR.addr.bits.virt := csrMod.toAIA.addr.bits.v.asUInt.asBool
  imsic.fromCSR.addr.bits.priv := aia.PrivType(csrMod.toAIA.addr.bits.prvm.asUInt)
  imsic.fromCSR.vgein := csrMod.toAIA.vgein
  imsic.fromCSR.wdata.valid := csrMod.toAIA.wdata.valid
  imsic.fromCSR.wdata.bits.op := aia.OpType(csrMod.toAIA.wdata.bits.op)
  imsic.fromCSR.wdata.bits.data := csrMod.toAIA.wdata.bits.data
  imsic.fromCSR.claims(0) := csrMod.toAIA.mClaim
  imsic.fromCSR.claims(1) := csrMod.toAIA.sClaim
  imsic.fromCSR.claims(2) := csrMod.toAIA.vsClaim

  csrMod.fromAIA.rdata.valid        := imsic.toCSR.rdata.valid
  csrMod.fromAIA.rdata.bits.data    := imsic.toCSR.rdata.bits
  csrMod.fromAIA.rdata.bits.illegal := imsic.toCSR.illegal
  csrMod.fromAIA.meip    := imsic.toCSR.pendings(0)
  csrMod.fromAIA.seip    := imsic.toCSR.pendings(1)
  csrMod.fromAIA.vseip   := imsic.toCSR.pendings(soc.IMSICParams.intFilesNum - 1, 2)
  csrMod.fromAIA.mtopei  := imsic.toCSR.topeis(0)
  csrMod.fromAIA.stopei  := imsic.toCSR.topeis(1)
  csrMod.fromAIA.vstopei := imsic.toCSR.topeis(2)

  imsic.msiio.vld_req := io.csrin.get.msiInfo.valid
  imsic.msiio.data := io.csrin.get.msiInfo.bits
  io.csrio.get.msiAck := imsic.msiio.vld_ack

  imsic.teemsiio.foreach { teemsiio =>
    teemsiio.vld_req := io.csrin.get.teemsiInfo.get.valid
    teemsiio.data := io.csrin.get.teemsiInfo.get.bits
    io.csrio.get.teemsiAck.get := teemsiio.vld_ack
  }
  csrMod.fromAIA.noticePending := false.B
  imsic.sec.foreach { imsicsec =>
    imsicsec.cmode := csrMod.io.tlb.mbmc.CMODE.asBool
    csrMod.fromAIA.noticePending := imsicsec.notice_pending
  }

  private val exceptionVec = Wire(ExceptSparseVec(cfg.exceptionOut))
  exceptionVec.zeroInit()
  exceptionVec(EX_BP    ) := DataHoldBypass(isEbreak, false.B, io.in.fire)
  exceptionVec(EX_MCALL ) := DataHoldBypass(isEcall && privState.isModeM, false.B, io.in.fire)
  exceptionVec(EX_HSCALL) := DataHoldBypass(isEcall && privState.isModeHS, false.B, io.in.fire)
  exceptionVec(EX_VSCALL) := DataHoldBypass(isEcall && privState.isModeVS, false.B, io.in.fire)
  exceptionVec(EX_UCALL ) := DataHoldBypass(isEcall && privState.isModeHUorVU, false.B, io.in.fire)
  exceptionVec(EX_II    ) := csrMod.io.out.bits.EX_II
  exceptionVec(EX_VI    ) := csrMod.io.out.bits.EX_VI

  val isXRet = valid && func === CSROpType.jmp && !isEcall && !isEbreak

  flushPipe := csrMod.io.out.bits.flushPipe
  satpFlush := csrMod.io.status.satp.valid || csrMod.io.status.vsatp.valid

  // tlb
  val tlb = Wire(new TlbCsrBundle)
  tlb.satp.changed  := csrMod.io.tlb.satpASIDChanged
  tlb.satp.mode     := csrMod.io.tlb.satp.MODE.asUInt
  tlb.satp.asid     := csrMod.io.tlb.satp.ASID.asUInt
  tlb.satp.ppn      := csrMod.io.tlb.satp.PPN.asUInt
  tlb.vsatp.changed := csrMod.io.tlb.vsatpASIDChanged
  tlb.vsatp.mode    := csrMod.io.tlb.vsatp.MODE.asUInt
  tlb.vsatp.asid    := csrMod.io.tlb.vsatp.ASID.asUInt
  tlb.vsatp.ppn     := csrMod.io.tlb.vsatp.PPN.asUInt
  tlb.hgatp.changed := csrMod.io.tlb.hgatpVMIDChanged
  tlb.hgatp.mode    := csrMod.io.tlb.hgatp.MODE.asUInt
  tlb.hgatp.vmid    := csrMod.io.tlb.hgatp.VMID.asUInt
  tlb.hgatp.ppn     := csrMod.io.tlb.hgatp.PPN.asUInt
  tlb.mbmc.KEYIDEN  := csrMod.io.tlb.mbmc.KEYIDEN.asUInt
  tlb.mbmc.BME      := csrMod.io.tlb.mbmc.BME.asUInt
  tlb.mbmc.CMODE    := csrMod.io.tlb.mbmc.CMODE.asUInt
  tlb.mbmc.BCLEAR   := csrMod.io.tlb.mbmc.BCLEAR.asUInt
  tlb.mbmc.BMA      := csrMod.io.tlb.mbmc.BMA.asUInt
  if (HasMptCheck) {
    tlb.mmpt.mode := csrMod.io.tlb.mmpt.get.MODE.asUInt
    tlb.mmpt.sdid := csrMod.io.tlb.mmpt.get.SDID.asUInt
    tlb.mmpt.optOutInNode := csrMod.io.tlb.mmpt.get.optOutInNode.asUInt
    tlb.mmpt.ppn := csrMod.io.tlb.mmpt.get.PPN.asUInt
    tlb.mmpt.changed := csrMod.io.tlb.mmptSDIDChanged
  } else {
    tlb.mmpt := DontCare
  }
  // expose several csr bits for tlb
  tlb.priv.mxr := csrMod.io.tlb.mxr
  tlb.priv.sum := csrMod.io.tlb.sum
  tlb.priv.vmxr := csrMod.io.tlb.vmxr
  tlb.priv.vsum := csrMod.io.tlb.vsum
  tlb.priv.spvp := csrMod.io.tlb.spvp
  tlb.priv.virt := csrMod.io.tlb.dvirt
  tlb.priv.virtChanged := DataChanged(tlb.priv.virt)
  tlb.priv.fenceVirt := csrMod.io.tlb.virt
  tlb.priv.imode := csrMod.io.tlb.imode
  tlb.priv.dmode := csrMod.io.tlb.dmode
  tlb.priv.debug := csrMod.io.tlb.debug

  // Svpbmt extension enable
  tlb.mPBMTE := csrMod.io.tlb.mPBMTE
  tlb.hPBMTE := csrMod.io.tlb.hPBMTE

  // custom TLB behavior controls
  tlb.pfRefresh.enable := csrMod.io.tlb.pfRefreshEnable

  // pointer masking extension
  tlb.pmm := csrMod.io.tlb.pmm

  // TraceRTL translates through the trace-generated page table with a fixed Sv39 root.
  if (env.TraceRTLMode) {
    val traceSatp = Module(new TraceFakeSatpPpn)
    tlb.satp.changed := false.B
    tlb.satp.mode := 8.U
    tlb.satp.asid := 0.U
    tlb.satp.ppn := traceSatp.io.ppn
    tlb.vsatp := 0.U.asTypeOf(tlb.vsatp)
  }

  /** Since some CSR read instructions are allowed to be pipelined, ready/valid signals should be modified */
  io.in.ready := csrMod.io.in.ready // Todo: Async read imsic may block CSR
  io.outValidAhead3Cycle.get := csrModOutValid
  val isXRetReg = RegEnable(isXRet, false.B, io.in.fire)
  // CSR reads that are not serialised (CSROoORead) execute speculatively. The CtrlBlock only drops a write-back
  // flushed by a redirect in the same or the previous cycle, so drop a uop flushed while it is in the delay stages.
  private val outDelayValid = Wire(Vec(4, Bool()))
  private val outDelayRobIdx = Wire(Vec(4, new RobPtr))
  outDelayValid(0) := csrModOutValid && !isXRetReg
  outDelayRobIdx(0) := robIdxReg
  for (i <- 1 to 3) {
    outDelayValid(i) := RegNext(outDelayValid(i - 1) && !outDelayRobIdx(i - 1).needFlush(io.flush), false.B)
    outDelayRobIdx(i) := RegEnable(outDelayRobIdx(i - 1), outDelayValid(i - 1))
  }
  io.out.valid := Mux(isXRetReg, csrModOutValid, outDelayValid(3))
  io.out.bits.ctrl.exceptionVec := ExceptSparseVec.mux2(
    isXRetReg,
    exceptionVec,
    exceptionVec.map(x => DelayNWithValid(x, csrModOutValid, 3)._2)
  )
  io.out.bits.ctrl.flushPipe.get := Mux(isXRetReg, flushPipe, DelayNWithValid(flushPipe, csrModOutValid, 3)._2)
  io.out.bits.ctrl.satpFlush.get := Mux(isXRetReg, satpFlush, DelayNWithValid(satpFlush, csrModOutValid, 3)._2)
  io.out.bits.res.data := DelayNWithValid(csrMod.io.out.bits.rData, csrModOutValid, 3)._2

  /** initialize NewCSR's io_out_ready from wrapper's io */
  csrMod.io.out.ready := io.out.ready

  io.out.bits.res.redirect.get.valid := io.out.valid && isXRetReg && !csrMod.io.out.bits.EX_II && !csrMod.io.out.bits.EX_VI
  val redirect = io.out.bits.res.redirect.get.bits
  redirect := 0.U.asTypeOf(redirect)
  redirect.level := RedirectLevel.flushAfter
  redirect.robIdx := robIdxReg
  redirect.ftqIdx := RegEnable(io.in.bits.ctrl.ftqIdx.get, io.in.fire)
  redirect.ftqOffset := RegEnable(io.in.bits.ctrl.ftqOffset.get, io.in.fire)
  redirect.taken := true.B
  redirect.fullTarget := csrMod.io.xretTargetPc.bits.pc
  redirect.target := csrMod.io.xretTargetPc.bits.pc
  redirect.backendIPF := csrMod.io.xretTargetPc.bits.raiseIPF
  redirect.backendIAF := csrMod.io.xretTargetPc.bits.raiseIAF
  redirect.backendIGPF := csrMod.io.xretTargetPc.bits.raiseIGPF
  redirect.tracertlInfo.foreach(_ := RegEnable(io.in.bits.ctrl.tracertlInfo.get, io.in.fire))
  // Only mispred will send redirect to frontend
  redirect.isMisPred := false.B

  val rfWenReg = RegEnable(io.in.bits.ctrl.rfWen.get, io.in.fire)
  val pdestReg = RegEnable(io.in.bits.ctrl.pdest, io.in.fire)
  io.outRFWenAhead3Cycle.get := rfWenReg
  io.outPdestAhead3Cycle.get := pdestReg
  io.out.bits.ctrl.robIdx := Mux(isXRetReg, robIdxReg, DelayNWithValid(robIdxReg, csrModOutValid, 3)._2)
  io.out.bits.ctrl.pdest := DelayNWithValid(RegEnable(io.in.bits.ctrl.pdest, io.in.fire), csrModOutValid, 3)._2
  io.out.bits.ctrl.rfWen.foreach(_ := Mux(isXRetReg, rfWenReg, DelayNWithValid(rfWenReg, csrModOutValid, 3)._2))
  val isRVCReg = RegEnable(io.in.bits.ctrl.isRVC.get, io.in.fire)
  io.out.bits.ctrl.isRVC.foreach(_ := Mux(isXRetReg, isRVCReg, DelayNWithValid(isRVCReg, csrModOutValid, 3)._2))
  val perfDebugInfoReg = io.in.bits.perfDebugInfo.map(x => RegEnable(io.in.bits.perfDebugInfo.get, io.in.fire))
  io.out.bits.perfDebugInfo.foreach(_ := Mux(isXRetReg, perfDebugInfoReg.get, DelayNWithValid(perfDebugInfoReg.get, csrModOutValid, 3)._2))
  val debugSeqNumReg = io.in.bits.debug_seqNum.map(x => RegEnable(io.in.bits.debug_seqNum.get, io.in.fire))
  io.out.bits.debug_seqNum.foreach(_ := Mux(isXRetReg, debugSeqNumReg.get, DelayNWithValid(debugSeqNumReg.get, csrModOutValid, 3)._2))

  override val criticalErrors = csrMod.getCriticalErrors
  generateCriticalErrors()

  // Todo: summerize all difftest skip condition
  csrOut.isPerfCnt  := io.out.valid && csrMod.io.out.bits.isPerfCnt && RegEnable(func =/= CSROpType.jmp, false.B, io.in.fire)
  csrOut.fpu.frm    := csrMod.io.status.fpState.frm.asUInt
  csrOut.vpu.vstart := csrMod.io.status.vecState.vstart.asUInt
  csrOut.vpu.vxrm   := csrMod.io.status.vecState.vxrm.asUInt

  csrOut.trapTarget := csrMod.io.trapTargetPc.bits
  csrOut.interruptState := csrMod.io.status.interruptState
  csrOut.wfiEvent := csrMod.io.status.wfiEvent

  csrOut.tlb := tlb

  csrOut.debugMode := csrMod.io.status.debugMode

  csrOut.traceCSR := csrMod.io.status.traceCSR

  csrOut.customCtrl match {
    case custom =>
      custom.pfCtrl                  := csrMod.io.status.custom.pfCtrl
      // Load violation predictor
      custom.lvpredDisable           := csrMod.io.status.custom.lvpredDisable
      custom.noSpecLoad             := csrMod.io.status.custom.noSpecLoad
      custom.storesetWaitStore      := csrMod.io.status.custom.storesetWaitStore
      custom.storesetNoFastWakeup  := csrMod.io.status.custom.storesetNoFastWakeup
      custom.lvpredTimeout           := csrMod.io.status.custom.lvpredTimeout
      // Branch predictor
      custom.bpCtrl                  := csrMod.io.status.custom.bpCtrl
      // Memory Block
      custom.sbufferTimeout                  := csrMod.io.status.custom.sbufferTimeout
      custom.sbufferThreshold                := csrMod.io.status.custom.sbufferThreshold
      custom.ldldVioCheckEnable            := csrMod.io.status.custom.ldldVioCheckEnable
      custom.softPrefetchEnable             := csrMod.io.status.custom.softPrefetchEnable
      custom.cacheErrorEnable               := csrMod.io.status.custom.cacheErrorEnable
      custom.uncacheWriteOutstandingEnable := csrMod.io.status.custom.uncacheWriteOutstandingEnable
      custom.hdMisalignStEnable            := csrMod.io.status.custom.hdMisalignStEnable
      custom.hdMisalignLdEnable            := csrMod.io.status.custom.hdMisalignLdEnable
      custom.powerDownEnable                := csrMod.io.status.custom.powerDownEnable
      custom.commitStuckCheckEnable        := csrMod.io.status.custom.commitStuckCheckEnable
      custom.flushL2Enable                  := csrMod.io.status.custom.flushL2Enable
      // Rename
      custom.fusionEnable            := csrMod.io.status.custom.fusionEnable
      custom.highDensityRobCompressionEnable := csrMod.io.status.custom.highDensityRobCompressionEnable
      custom.wfiEnable               := csrMod.io.status.custom.wfiEnable
      // distribute csr write signal
      // write to frontend and memory
      custom.distributeCsr.w.valid := csrMod.io.distributedWenLegal
      custom.distributeCsr.w.bits.addr := waddrReg
      custom.distributeCsr.w.bits.data := wdataReg
      // trigger
      custom.frontendTrigger := csrMod.io.status.frontendTrigger
      custom.memTrigger      := csrMod.io.status.memTrigger
      // virtual mode
      custom.virtMode := csrMod.io.status.privState.V.asBool
      // xstatus.fs field is off
      custom.fsIsOff := csrMod.io.toDecode.illegalInst.fsIsOff
  }

  csrOut.instrAddrTransType := csrMod.io.status.instrAddrTransType
  csrOut.criticalErrorState := csrMod.io.status.criticalErrorState

  csrToDecode := RegNext(csrMod.io.toDecode)
}

class CSRFileIO(implicit p: Parameters) extends XSBundle with HasSoCParameter {
  val hartId = Input(UInt(hartIdLen.W))
  val perf = Input(new PerfCounterIO)
  val criticalErrorState = Output(Bool())
  val isPerfCnt = Output(Bool())
  // to FPU
  val fpu = Flipped(new FpuCsrIO)
  // to VPU
  val vpu = Flipped(new VpuCsrIO)
  // from rob
  val exception = Flipped(ValidIO(new ExceptionInfo))
  val robDeqPtr = Input(new RobPtr)
  val icountEvent = Input(Valid(new IcountEvent))
  val icountResponse = Output(new IcountResponse)
  // Observation-only handshake: publish a latter trap after the former retires.
  val diffCommitForTrap = Option.when(env.EnableDifftest || env.AlwaysBasicDiff)(Input(Bool()))
  val diffArchEvent = Option.when(env.EnableDifftest || env.AlwaysBasicDiff)(Output(Valid(Bool())))
  // to ROB
  val trapTarget = Output(new TargetPCBundle)
  val interruptState = Output(new InterruptState)
  val wfiEvent = Output(Bool())
  //trace
  val traceCSR = Output(new TraceCSR)
  // from LSQ
  val memExceptionVAddr = Input(UInt(XLEN.W))
  val memExceptionGPAddr = Input(UInt(XLEN.W))
  val memExceptionIsForVSnonLeafPTE = Input(Bool())
  // from outside cpu,externalInterrupt
  val externalInterrupt = Input(new ExternalInterruptIO)
  // TLB
  val tlb = Output(new TlbCsrBundle)
  // Debug Mode
  val debugMode = Output(Bool())
  // Custom microarchiture ctrl signal
  val customCtrl = Output(new CustomCSRCtrlIO)
  // instruction fetch address translation type
  val instrAddrTransType = Output(new AddrTransType)
  // ack for axireg from imsic. which indicates imsic can work actively
  val msiAck = Output(Bool())
  val teemsiAck = Option.when(soc.IMSICParams.HasTEEIMSIC)(Output(Bool()))
  val extCsr = ExtCsrAccessIO.corePort
}

class PerfCounterIO(implicit p: Parameters) extends XSBundle {
  val perfEventsFrontend  = Vec(numCSRPCntFrontend, new PerfEvent)
  val perfEventsBackend   = Vec(numCSRPCntCtrl, new PerfEvent)
  val perfEventsLsu       = Vec(numCSRPCntLsu, new PerfEvent)
  val perfEventsHc        = Vec(numPCntHc * coreParams.L2NBanks + 1, new PerfEvent)
  val retiredInstr = UInt(7.W)
}

class FpuCsrIO extends Bundle {
  val fflags = Output(Vec(5, Bool()))
  val isIllegal = Output(Bool())
  val dirtyFs = Output(Bool())
  val frm = Input(UInt(3.W))
}

class VpuCsrIO(implicit p: Parameters) extends XSBundle {
  val vstart = Input(Vstart())
  val vxrm = Input(UInt(2.W))

  val diffVl = Option.when(backendParams.basicDebugEn)(Output(Vl()))

  val setVstart = Output(Valid(UInt(XLEN.W)))
  val setVtype = Output(Valid(UInt(XLEN.W)))
  val setVxsat = Output(Bool())

  val dirtyVs = Output(Bool())
}

class CSRInput(implicit p: Parameters) extends XSBundle with HasSoCParameter {
  val hartId = Input(UInt(8.W))
  val msiInfo = Input(ValidIO(UInt(soc.IMSICParams.MSI_INFO_WIDTH.W)))
  val teemsiInfo = Option.when(soc.IMSICParams.HasTEEIMSIC)(Input(ValidIO(UInt(soc.IMSICParams.MSI_INFO_WIDTH.W))))
  val criticalErrorState = Input(Bool())
  val clintTime = Input(ValidIO(UInt(64.W)))
  val l2FlushDone = Input(Bool())
  val reset_mtvec = Option.when(enableResetMtvec)(Input(UInt(PAddrBits.W)))
  val trapInstInfo = Input(ValidIO(new TrapInstInfo))
  val fromVecExcpMod = Input(new Bundle {
    val busy = Bool()
  })
}

class CSRToDecode(implicit p: Parameters) extends XSBundle {
  val illegalInst = new Bundle {

    val mfence = Option.when(HasMptCheck) (Bool())
    /**
     * illegal sfence.vma, sinval.vma
     * raise EX_II when isModeHS && mstatus.TVM=1 || isModeHU
     */
    val sfenceVMA = Bool()

    /**
     * illegal sfence.w.inval sfence.inval.ir
     * raise EX_II when isModeHU
     */
    val sfencePart = Bool()

    /**
     * illegal hfence.gvma, hinval.gvma
     * raise EX_II when isModeHS && mstatus.TVM=1 || isModeHU
     * the condition is the same as sfenceVMA
     */
    val hfenceGVMA = Bool()

    /**
     * illegal hfence.vvma, hinval.vvma
     * raise EX_II when isModeHU
     */
    val hfenceVVMA = Bool()

    /**
     * illegal hlv, hlvx, and hsv
     * raise EX_II when isModeHU && hstatus.HU=0
     */
    val hlsv = Bool()

    /**
     * decode all fp inst or all vecfp inst
     * raise EX_II when FS=Off
     */
    val fsIsOff = Bool()

    /**
     * decode all vec inst
     * raise EX_II when VS=Off
     */
    val vsIsOff = Bool()

    /**
     * illegal wfi
     * raise EX_II when isModeHU || !isModeM && mstatus.TW=1
     */
    val wfi = Bool()

    /**
     * illegal wrs_nto
     * raise EX_II when !isModeM && mstatus.TW=1
     */
    val wrsNto = Bool()

    /**
     * frm reserved
     * raise EX_II when frm.data > 4
     */
    val frm = Bool()

    /**
     * illegal CBO.ZERO
     * raise [[EX_II]] when !isModeM && !MEnvCfg.CBZE || isModeHU && !SEnvCfg.CBZE
     */
    val cboZ = Bool()

    /**
     * illegal CBO.CLEAN/FLUSH
     * raise [[EX_II]] when !isModeM && !MEnvCfg.CBCFE || isModeHU && !SEnvCfg.CBCFE
     */
    val cboCF = Bool()

    /**
     * illegal CBO.INVAL
     * raise [[EX_II]] when !isModeM && MEnvCfg.CBIE = EnvCBIE.Off || isModeHU && SEnvCfg.CBIE = EnvCBIE.Off
     */
    val cboI = Bool()
  }

  val virtualInst = new Bundle {
    /**
     * illegal sfence.vma, svinval.vma
     * raise EX_VI when isModeVS && hstatus.VTVM=1 || isModeVU
     */
    val sfenceVMA = Bool()

    /**
     * illegal sfence.w.inval sfence.inval.ir
     * raise EX_VI when isModeVU
     */
    val sfencePart = Bool()

    /**
     * illegal hfence.gvma, hinval.gvma, hfence.vvma, hinval.vvma
     * raise EX_VI when isModeVS || isModeVU
     */
    val hfence = Bool()

    /**
     * illegal hlv, hlvx, and hsv
     * raise EX_VI when isModeVS || isModeVU
     */
    val hlsv = Bool()

    /**
     * illegal wfi
     * raise EX_VI when isModeVU && mstatus.TW=0 || isModeVS && mstatus.TW=0 && hstatus.VTW=1
     */
    val wfi = Bool()

    /**
     * illegal wrs_nto
     * raise EX_VI when privState.V && mstatus.TW=0 && hstatus.VTW=1
     */
    val wrsNto = Bool()

    /**
     * illegal CBO.ZERO
     * raise [[EX_VI]] when MEnvCfg.CBZE && (isModeVS && !HEnvCfg.CBZE || isModeVU && (!HEnvCfg.CBZE || !SEnvCfg.CBZE))
     */
    val cboZ = Bool()

    /**
     * illegal CBO.CLEAN/FLUSH
     * raise [[EX_VI]] when MEnvCfg.CBZE && (isModeVS && !HEnvCfg.CBCFE || isModeVU && (!HEnvCfg.CBCFE || !SEnvCfg.CBCFE))
     */
    val cboCF = Bool()

    /**
     * illegal CBO.INVAL <br/>
     * raise [[EX_VI]] when MEnvCfg.CBIE =/= EnvCBIE.Off && ( <br/>
     *   isModeVS && HEnvCfg.CBIE === EnvCBIE.Off || <br/>
     *   isModeVU && (HEnvCfg.CBIE === EnvCBIE.Off || SEnvCfg.CBIE === EnvCBIE.Off) <br/>
     * ) <br/>
     */
    val cboI = Bool()
  }

  val special = new Bundle {
    /**
     * execute CBO.INVAL and perform flush operation when <br/>
     * isModeHS && MEnvCfg.CBIE === EnvCBIE.Flush || <br/>
     * isModeHU && (MEnvCfg.CBIE === EnvCBIE.Flush || SEnvCfg.CBIE === EnvCBIE.Flush) <br/>
     * isModeVS && (MEnvCfg.CBIE === EnvCBIE.Flush || HEnvCfg.CBIE === EnvCBIE.Flush) <br/>
     * isModeVU && (MEnvCfg.CBIE === EnvCBIE.Flush || HEnvCfg.CBIE === EnvCBIE.Flush || SEnvCfg.CBIE === EnvCBIE.Flush) <br/>
     */
    val cboI2F = Bool()
  }

  val custom = new Bundle {
    // Rename
    val fusionEnable = Bool()
    val highDensityRobCompressionEnable = Bool()
    val wfiEnable = Bool()
    val commitStuckCheckEnable = Bool()
  }

  // Pipeline action: OtherTrigger for native BP, DebugMode for Debug entry.
  // Every accepted trap replaces the pending action; None acknowledges a trap
  // with no matching itrigger/etrigger. Raw tdata1.action=0 stays inside CSR.
  val trapTrigger = Valid(TriggerAction())

  // rename single step
  val singlestep = Bool()
}
