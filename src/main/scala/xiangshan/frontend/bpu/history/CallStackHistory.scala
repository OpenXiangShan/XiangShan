// Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.frontend.bpu.history

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xiangshan.frontend.bpu.BpuBundle
import xiangshan.frontend.bpu.BpuModule
import xiangshan.frontend.bpu.history.commonhr.Helpers
import xiangshan.frontend.ftq.FtqPtr

// The FTQ pointer is also the speculative queue cursor, so it need not be saved twice.
class CshSnapshot extends Bundle {
  val active = UInt(48.W)
  val top    = UInt(3.W)
}

class CallStackHistory(implicit p: Parameters) extends BpuModule with Helpers {
  class CshIO extends BpuBundle {
    val update = Input(new ScHistoryUpdate)
    // Even when not retiring, bits names the oldest uncommitted block.
    val commit           = Flipped(Valid(new FtqPtr))
    val redirectSnapshot = Input(new CshSnapshot)
    val s0History        = Output(UInt(48.W))
    val s3Snapshot       = Output(new CshSnapshot)
  }
  val io = IO(new CshIO)

  private val u        = io.update
  private val state    = RegInit(0.U.asTypeOf(new CshSnapshot))
  private val saved    = RegEnable(state, u.valid && !u.redirect && !u.overrideS3)
  private val before   = Mux(u.redirect, io.redirectSnapshot, Mux(u.overrideS3, saved, state))
  private val outgoing = appendHistory(before.active, u.earlier, u.conditional || u.jump, u.taken)
  private val parent   = before.top - 1.U

  // A call or return freezes exactly one outgoing frame, even across stack wrap.
  // Each block owns its FTQ-indexed row until retirement or squash. Overwrite
  // the row on correction, including a no-spill correction.
  private val stack    = RegInit(VecInit.fill(8)(0.U(48.W)))
  private val queue    = Reg(Vec(FtqSize, Valid(new CshSnapshot)))
  private val head     = io.commit.bits
  private val retiring = queue(head.value)
  when(io.commit.valid && retiring.valid) {
    stack(retiring.bits.top) := retiring.bits.active
  }
  when(u.valid) {
    queue(u.ptr.value).valid       := u.push ^ u.pop
    queue(u.ptr.value).bits.top    := before.top
    queue(u.ptr.value).bits.active := outgoing
  }

  // Only [head, cursor) participates. The retiring row still forwards this
  // cycle. After wrap, rows below the cursor are younger than the high segment.
  // Squashed rows are unreachable until a new S2 write claims them.
  private val wraps = head.flag =/= u.ptr.flag
  private val hits  = queue.map(q => q.valid && q.bits.top === parent)
  private val low = VecInit(hits.zipWithIndex.map { case (hit, i) =>
    hit && i.U < u.ptr.value && (wraps || i.U >= head.value)
  }).asUInt
  private val high = VecInit(hits.zipWithIndex.map { case (hit, i) =>
    hit && wraps && i.U >= head.value
  }).asUInt
  private val latest   = Reverse(PriorityEncoderOH(Reverse(Mux(low.orR, low, high))))
  private val restored = Mux(latest.orR, Mux1H(latest, queue.map(_.bits.active)), stack(parent))
  private val next     = WireInit(before)
  next.active := Mux(u.push, 0.U, Mux(u.pop, restored, outgoing))
  when(u.push =/= u.pop) {
    next.top := Mux(u.push, before.top + 1.U, parent)
  }
  when(u.valid)(state := next)
  io.s0History        := Mux(u.valid, next.active, state.active)
  io.s3Snapshot       := saved

  XSPerfAccumulate("csh_call", u.valid && u.push && !u.pop)
  XSPerfAccumulate("csh_return", u.valid && u.pop && !u.push)
  XSPerfAccumulate("csh_pop_and_push", u.valid && u.pop && u.push)
  XSPerfAccumulate("csh_redirect", u.redirect)
  XSPerfAccumulate("csh_redirect_pop_and_push", u.redirect && u.pop && u.push)
  XSPerfAccumulate("csh_s3_override", u.overrideS3)
}
