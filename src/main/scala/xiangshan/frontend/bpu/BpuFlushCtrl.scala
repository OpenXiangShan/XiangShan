// Copyright (c) 2024-2025 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2025 Institute of Computing Technology, Chinese Academy of Sciences
// Copyright (c) 2020-2021 Peng Cheng Laboratory
//
// XiangShan is licensed under Mulan PSL v2.
// You can use this software according to the terms and conditions of the Mulan PSL v2.
// You may obtain a copy of Mulan PSL v2 at:
//          https://license.coscl.org.cn/MulanPSL2
//
// THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
// EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
// MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
//
// See the Mulan PSL v2 for more details.

package xiangshan.frontend.bpu
package xiangshan.frontend.bpu

import chisel3._
import chisel3.util._

class BpuFlushCtrlIO(numPredictors: Int) extends Bundle {
  val flush      = Input(Bool()) // phase-1
  val redirectEn = Input(Bool()) // phase-2
  val bpuFlushEn = Input(Bool())
  val flushMask  = Input(UInt(numPredictors.W))
  val resetDone  = Input(Bool()) // aggregated

  val contextFlush    = Output(Bool())
  val bpuFlushing     = Output(Bool())
  val activeFlushMask = Output(UInt(numPredictors.W))
  val stall           = Output(Bool()) // s_waiting or s_flushing
}

class BpuFlushCtrl(numPredictors: Int, minWindow: Int) extends Module {
  require(numPredictors > 0 && minWindow >= 2)
  val io = IO(new BpuFlushCtrlIO(numPredictors))

  val s_idle :: s_waiting :: s_flushing :: s_done :: Nil = Enum(4)
  val flushState                                         = RegInit(s_idle)
  val activeFlushMask                                    = RegInit(0.U(numPredictors.W))

  val acceptFlush = (flushState === s_idle) && io.flush && io.bpuFlushEn
  when(acceptFlush) {
    activeFlushMask := io.flushMask
  }
  io.activeFlushMask := activeFlushMask

  // counts s_flushing cycles only, saturates at minWindow - 1
  val windowCnt = RegInit(0.U(log2Ceil(minWindow).W))
  val windowMet = windowCnt === (minWindow - 1).U
  when(io.contextFlush) {
    windowCnt := 0.U
  }.elsewhen(flushState === s_flushing && !windowMet) {
    windowCnt := windowCnt + 1.U
  }

  when(acceptFlush) {
    flushState := s_waiting
  }.elsewhen(flushState === s_waiting && io.redirectEn) {
    flushState := s_flushing
  }.elsewhen(flushState === s_flushing && io.resetDone && windowMet) {
    flushState := s_done
  }.elsewhen(flushState === s_done) {
    flushState := s_idle
  }

  io.contextFlush := (flushState === s_waiting) && io.redirectEn // cycle T only
  io.bpuFlushing  := io.contextFlush || (flushState === s_flushing)
  // registers only; s_waiting already covers cycle T
  io.stall := (flushState === s_waiting) || (flushState === s_flushing)
}
