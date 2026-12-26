/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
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

package xiangshan.backend.fu.NewCSR

import chisel3._
import chisel3.util._
import xiangshan.ExceptionNO
import xiangshan.backend.ctr.CtrPushBundle
import xiangshan.backend.decode.isa.CSRs
import xiangshan.backend.trace.Itype
import xiangshan.backend.fu.NewCSR.CSRBundles.PrivState
import xiangshan.backend.fu.NewCSR.CSRDefines.{CSRRWField => RW, CSRWARLField => WARL}
import xiangshan.backend.fu.NewCSR.CSRFunc.wNoFilter

import scala.collection.immutable.SeqMap

class SCtrCtlBundle extends CSRBundle {
  val U        = RW(0).withReset(0.U)
  val S        = RW(1).withReset(0.U)
  val BPFRZ    = RW(11).withReset(0.U)
  val LCOFIFRZ = RW(12).withReset(0.U)
}

class MCtrCtlBundle extends SCtrCtlBundle {
  val M = RW(2).withReset(0.U)
}

class SCtrStatusBundle extends CSRBundle {
  val WRPTR  = WARL(7, 0, wNoFilter).withReset(0.U)
  val FROZEN = RW(31).withReset(0.U)
}

class SCtrDepthBundle extends CSRBundle {
  val DEPTH = WARL(2, 0, wNoFilter).withReset(0.U)
}

trait CSRCTR { self: NewCSR =>
  val mctrctl = Module(new CSRModule("Mctrctl", new MCtrCtlBundle) {
    val sctrctl = IO(Output(new SCtrCtlBundle))
    val wAliasSctrctl = IO(Input(new CSRAddrWriteBundle(new SCtrCtlBundle)))

    sctrctl := reg.asUInt
    for ((name, value) <- wAliasSctrctl.wdataFields.elements) {
      when(wAliasSctrctl.wen) {
        reg.elements(name) := value
      }
    }
  }).setAddr(CSRs.mctrctl)

  val vsctrctl = Module(new CSRModule("Vsctrctl", new SCtrCtlBundle)).setAddr(CSRs.vsctrctl)

  val sctrdepth = Module(new CSRModule("Sctrdepth", new SCtrDepthBundle) {
    val depthMask = IO(Output(UInt(8.W)))
    val nextDepthMask = IO(Output(UInt(8.W)))
    private val legalWrite = wen && wdata.DEPTH.asUInt <= ctrParams.maxDepthCode.U
    private val nextDepth = Mux(legalWrite, wdata.DEPTH.asUInt, reg.DEPTH.asUInt)
    reg.DEPTH := nextDepth

    private def maskFor(code: UInt): UInt = {
      // All supported depths are powers of two and start at 16.
      MuxLookup(code, 15.U(8.W))((1 to ctrParams.maxDepthCode).map { i =>
        i.U -> ((16 << i) - 1).U(8.W)
      })
    }
    depthMask := maskFor(reg.DEPTH.asUInt)
    nextDepthMask := maskFor(nextDepth)
  }).setAddr(CSRs.sctrdepth)

  val sctrstatus = Module(new CSRModule("Sctrstatus", new SCtrStatusBundle) {
    val freeze = IO(Input(Bool()))
    when(freeze) { reg.FROZEN := 1.U }
    val nextDepthMask = IO(Input(UInt(8.W)))
    val pushCount = IO(Input(UInt(log2Ceil(ctrParams.writeWidth + 1).W)))
    // Also clamp the stored pointer when software shrinks the depth.
    reg.WRPTR := Mux(wen, wdata.WRPTR.asUInt, reg.WRPTR.asUInt + pushCount) & nextDepthMask
  }).setAddr(CSRs.sctrstatus)

  val ctrStorage = Module(new CtrEntryStorage)
  ctrStorage.io.wrptr := sctrstatus.regOut.WRPTR.asUInt
  ctrStorage.io.depthMask := sctrdepth.depthMask
  sctrstatus.nextDepthMask := sctrdepth.nextDepthMask
  sctrstatus.pushCount := PopCount(ctrStorage.io.push.map(_.valid))

  def ctrModeEnabled(priv: PrivState): Bool = Mux1H(Seq(
    priv.isModeM  -> mctrctl.regOut.M.asBool,
    priv.isModeHS -> mctrctl.regOut.S.asBool,
    priv.isModeHU -> mctrctl.regOut.U.asBool,
    priv.isModeVS -> vsctrctl.regOut.S.asBool,
    priv.isModeVU -> vsctrctl.regOut.U.asBool,
  ))

  val trapCtrPending = RegInit(false.B)
  private val pendingFreeze = Reg(Bool())
  val alreadyFrozen = sctrstatus.regOut.FROZEN.asBool || trapCtrPending && pendingFreeze

  // Called after the trap and xret event inputs have been connected in NewCSR.
  def connectCtrEvents(
    oldPriv: PrivState,
    trapValid: Bool,
    pipeEmpty: Bool,
    xretPC: UInt,
    trapTargetPc: UInt
  ): Unit = {
    val trapEpcs = Seq(trapEntryMEvent.out.mepc, trapEntryMNEvent.out.mnepc,
      trapEntryHSEvent.out.sepc, trapEntryVSEvent.out.vsepc)
    val trapCauses = Seq(trapEntryMEvent.out.mcause, trapEntryMNEvent.out.mncause,
      trapEntryHSEvent.out.scause, trapEntryVSEvent.out.vscause)
    val trapPc = Mux1H(trapEpcs.map(e => e.valid -> Cat(e.bits.epc.asUInt, 0.U(1.W))))
    val cause = Mux1H(trapCauses.map(e => e.valid -> e.bits))
    val interrupt = cause.Interrupt.asBool
    val srcEnabled = ctrModeEnabled(oldPriv)
    val trapDstEnabled = (trapEntryMEvent.valid || trapEntryMNEvent.valid) && mctrctl.regOut.M.asBool ||
      trapEntryHSEvent.valid && mctrctl.regOut.S.asBool || trapEntryVSEvent.valid && vsctrctl.regOut.S.asBool
    val bpFreeze = Mux(trapEntryVSEvent.valid, vsctrctl.regOut.BPFRZ.asBool, mctrctl.regOut.BPFRZ.asBool)
    val lcofiFreeze = Mux(trapEntryVSEvent.valid, vsctrctl.regOut.LCOFIFRZ.asBool, mctrctl.regOut.LCOFIFRZ.asBool)
    // External RNMI (isRnmiTrap) carries a platform-defined RNMI cause in mncause
    // and must not trigger BPFRZ/LCOFIFRZ. M-mode double traps (dbltrpToMN) deliver
    // the triggering architectural cause (e.g. EX_BP or COI) to M-mode, so
    // BPFRZ/LCOFIFRZ still apply per Smdbltrp + Smctr 1.0.
    val freeze = !isRnmiTrap && (
      !interrupt && cause.ExceptionCode.asUInt === ExceptionNO.EX_BP.U && bpFreeze ||
      interrupt && cause.ExceptionCode.asUInt === InterruptNO.COI.U && lcofiFreeze
    )

    val trapEntry = Wire(new CtrPushBundle)
    trapEntry.sourcePC := Mux(srcEnabled, trapPc, 0.U)
    trapEntry.targetPC := trapTargetPc
    trapEntry.itype := Mux(interrupt, Itype.Interrupt, Itype.Exception)

    // Snapshot the decision and both PCs before the architectural trap changes
    // privilege, xepc, and interrupt state. Older commit records must land first.
    val pendingEntry = Reg(new CtrPushBundle)
    val trapAction = trapValid && !alreadyFrozen && (freeze || trapDstEnabled)
    val saveTrap = trapAction && (!pipeEmpty || trapCtrPending)
    val applyTrap = pipeEmpty && (trapCtrPending || trapAction)
    when(saveTrap) {
      assert(!trapCtrPending || pipeEmpty, "CTR pending trap overwritten before commit queue drained")
      pendingFreeze := freeze
      pendingEntry := trapEntry
      trapCtrPending := true.B
    }.elsewhen(applyTrap) {
      trapCtrPending := false.B
    }
    val applyFreeze = Mux(trapCtrPending, pendingFreeze, freeze)
    sctrstatus.freeze := applyTrap && applyFreeze

    val xretPriv = Seq(mretEvent.out.privState, mnretEvent.out.privState, sretEvent.out.privState)
    val xretValid = xretPriv.map(_.valid).reduce(_ || _)
    val xretDst = Mux1H(xretPriv.map(e => e.valid -> e.bits))
    val xretDstEnabled = ctrModeEnabled(xretDst)
    val pushXret = xretValid && !debugMode && !ceReEntryDmode && !alreadyFrozen && srcEnabled
    val xretEntry = Wire(new CtrPushBundle)
    xretEntry.sourcePC := xretPC
    xretEntry.targetPC := Mux(xretDstEnabled, io.xretTargetPc.bits.pc, 0.U)
    xretEntry.itype := Itype.ExpIntReturn

    // Committed pushes carry the eligibility of their retirement cycle.
    ctrStorage.io.push := io.fromCtrCommit.push
    when(applyTrap && !applyFreeze || pushXret) {
      assert(pipeEmpty && !(pushXret && applyTrap))
      ctrStorage.io.push(0).valid := true.B
      ctrStorage.io.push(0).bits := Mux(pushXret, xretEntry, Mux(trapCtrPending, pendingEntry, trapEntry))
    }
  }

  val ctrCSRMods = Seq(mctrctl, vsctrctl, sctrstatus, sctrdepth)

  val ctrCSRMap: SeqMap[Int, (CSRAddrWriteBundle[_], UInt)] =
    SeqMap(CSRs.sctrctl -> (mctrctl.wAliasSctrctl, mctrctl.sctrctl.asUInt)) ++
      ctrCSRMods.map(m => m.addr -> (m.w, m.rdata))

  val ctrCSROutMap: SeqMap[Int, UInt] = SeqMap(CSRs.sctrctl -> mctrctl.sctrctl.asUInt) ++
    ctrCSRMods.map(m => m.addr -> m.regOut.asInstanceOf[CSRBundle].asUInt)
}
