/***************************************************************************************
* Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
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

package xiangshan.ext

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.ExceptionNO._
import xiangshan.backend.fu.{FuConfig, FuncUnit}

/**
 * Generic in-core proxy execution unit for core extension plugins.
 * Attached to IntSchd ALU0 alongside CSR/Fence, sharing scalar rs1/rs2/rd ports,
 * and bridges FuncUnitIO to the core-level plugin via FuncUnitIO.extExec.
 */
class ExtProxyFu(cfg: FuConfig)(implicit p: Parameters) extends FuncUnit(cfg) {
  private val exec = io.extExec.get

  // 5-state FSM with 1-entry request buffer and 3-cycle ahead wakeup handshake:
  // s_idle -> s_send_req -> s_wait_ext -> s_wakeup (outValidAhead3Cycle) -> s_resp_hold (countdown -> out.valid)
  private val WakeupAheadCycles = 3
  private val s_idle :: s_send_req :: s_wait_ext :: s_wakeup :: s_resp_hold :: Nil = Enum(5)
  private val state       = RegInit(s_idle)
  private val wakeupDelay = RegInit(0.U(log2Ceil(WakeupAheadCycles).W))
  private val seqId       = RegInit(0.U(2.W))
  private val uopCtrl     = Reg(chiselTypeOf(io.in.bits.ctrl))
  private val reqRs1      = Reg(UInt(XLEN.W))
  private val reqRs2      = Reg(UInt(XLEN.W))
  private val reqRaw25    = Reg(UInt(25.W))
  private val respReg     = Reg(new ExtExecResp)

  private val inFlush   = io.in.bits.ctrl.robIdx.needFlush(io.flush)
  private val holdFlush = uopCtrl.robIdx.needFlush(io.flush)

  // Request and abort channels.
  // io.in.ready depends only on local FSM state so an instruction accepted at OG1 is always
  // captured at EXU and buffered until the external plugin accepts it or a flush cancels it.
  io.in.ready            := (state === s_idle)
  exec.req.valid         := (state === s_send_req) && !holdFlush
  exec.req.bits.fuOpType := uopCtrl.fuOpType
  exec.req.bits.rs1Data  := reqRs1
  exec.req.bits.rs2Data  := reqRs2
  exec.req.bits.raw25    := reqRaw25
  exec.req.bits.robIdx   := uopCtrl.robIdx
  exec.req.bits.seqId    := seqId

  exec.abort := (state === s_wait_ext) && holdFlush

  private val wakeupReady = io.wakeupSuccess.getOrElse(true.B)
  io.outValidAhead3Cycle.foreach(_ := (state === s_wakeup) && !holdFlush)

  switch(state) {
    is(s_idle) {
      when(io.in.fire && !inFlush) {
        uopCtrl  := io.in.bits.ctrl
        reqRs1   := io.in.bits.data.src(0)
        reqRs2   := io.in.bits.data.src(1)
        reqRaw25 := io.in.bits.data.imm(24, 0)
        state    := s_send_req
      }
    }
    is(s_send_req) {
      when(holdFlush) {
        state := s_idle
      }.elsewhen(exec.req.fire) {
        when(exec.resp.valid && exec.resp.bits.seqId === seqId) {
          // Capture same-cycle combinational response from the extension unit
          respReg := exec.resp.bits
          seqId   := seqId + 1.U
          state   := s_wakeup
        }.otherwise {
          state := s_wait_ext
        }
      }
    }
    is(s_wait_ext) {
      when(holdFlush) {
        seqId := seqId + 1.U
        state := s_idle
      }.elsewhen(exec.resp.valid && exec.resp.bits.seqId === seqId) {
        respReg := exec.resp.bits
        seqId   := seqId + 1.U
        state   := s_wakeup
      }
    }
    is(s_wakeup) {
      when(holdFlush) {
        state := s_idle
      }.elsewhen(wakeupReady) {
        wakeupDelay := (WakeupAheadCycles - 1).U
        state       := s_resp_hold
      }
    }
    is(s_resp_hold) {
      when(holdFlush) {
        state := s_idle
      }.elsewhen(wakeupDelay =/= 0.U) {
        wakeupDelay := wakeupDelay - 1.U
      }.elsewhen(io.out.fire) {
        state := s_idle
      }
    }
  }

  // Output writeback to standard XiangShan ROB/WB path
  io.out.valid                  := (state === s_resp_hold) && (wakeupDelay === 0.U) && !holdFlush
  io.out.bits.ctrl.robIdx       := uopCtrl.robIdx
  io.out.bits.ctrl.pdest        := uopCtrl.pdest
  io.out.bits.ctrl.rfWen.foreach(_ := uopCtrl.rfWen.get)
  io.out.bits.ctrl.flushPipe.foreach(_ := uopCtrl.flushPipe.get)
  io.out.bits.perfDebugInfo.foreach(_ := RegEnable(io.in.bits.perfDebugInfo.get, io.in.fire))
  io.out.bits.debug_seqNum.foreach(_ := RegEnable(io.in.bits.debug_seqNum.get, io.in.fire))

  io.out.bits.res.data := respReg.rdData

  // Map precise exception types to standard XiangShan ExceptionNO
  io.out.bits.ctrl.exceptionVec.foreach(_ := false.B)
  if (cfg.exceptionOut.contains(illegalInstr)) {
    io.out.bits.ctrl.exceptionVec(illegalInstr) := respReg.illegalInstr
  }
  if (cfg.exceptionOut.contains(virtualInstr)) {
    io.out.bits.ctrl.exceptionVec(virtualInstr) := respReg.virtualInstr
  }
  respReg.memoryExceptions.foreach { case (cause, raised) =>
    if (cfg.exceptionOut.contains(cause)) {
      io.out.bits.ctrl.exceptionVec(cause) := raised
    }
  }
}
