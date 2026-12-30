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
import utility.ParallelPriorityMux
import xiangshan.frontend.Pc
import xiangshan.frontend.bpu.BpuBundle
import xiangshan.frontend.bpu.BpuModule
import xiangshan.frontend.bpu.Prediction
import xiangshan.frontend.bpu.history.commonhr.CommonHRRedirect
import xiangshan.frontend.bpu.history.commonhr.Helpers
import xiangshan.frontend.bpu.history.commonhr.S2Update
import xiangshan.frontend.bpu.history.commonhr.S3Update

object LocalHistory {
  val Slots = 512
  val Width = 36
  def window(ftqSize: Int): Int  = ftqSize + 4 // one version per block, plus the BPU pipeline
  def slot(pc:        Pc):  UInt = pc(6 + log2Ceil(Slots) - 1, 6)
}

class LocalCheckpoint(implicit p: Parameters) extends BpuBundle {
  val slot   = UInt(log2Ceil(LocalHistory.Slots).W)
  val cursor = UInt(log2Ceil(LocalHistory.window(FtqSize) + 1).W)
}

// The base array holds retired versions. Overlay the youngest surviving
// write to a slot, so even a multi-slot rollback completes in one cycle.
class LocalHistory(implicit p: Parameters) extends BpuModule with Helpers {
  class LocalHistoryIO extends BpuBundle {
    val s0StartPc          = Input(Pc())
    val s2Fire             = Input(Bool())
    val s2Update           = Input(new S2Update)
    val s3Update           = Input(new S3Update)
    val redirect           = Input(new CommonHRRedirect)
    val redirectCheckpoint = Input(new LocalCheckpoint)
    val s0History          = Output(UInt(LocalHistory.Width.W))
    val s3Checkpoint       = Output(new LocalCheckpoint)
  }
  val io = IO(new LocalHistoryIO)

  private val depth  = LocalHistory.window(FtqSize)
  private val base   = RegInit(VecInit.fill(LocalHistory.Slots)(0.U(LocalHistory.Width.W)))
  private val slots  = Reg(Vec(depth, chiselTypeOf(io.s3Checkpoint.slot)))
  private val values = Reg(Vec(depth, chiselTypeOf(io.s0History)))
  private val oldest = RegInit(0.U(io.s3Checkpoint.cursor.getWidth.W))
  private val count  = RegInit(0.U(io.s3Checkpoint.cursor.getWidth.W))

  // S1 has no speculative write. S2 (including an S2 override) sees all
  // older writes, even if its own lookup missed the preceding block.
  private val s2         = io.s2Update
  private val s3         = io.s3Update
  private val r          = io.redirect
  private val checkpoint = Wire(new LocalCheckpoint)
  checkpoint.slot   := LocalHistory.slot(s2.startPc)
  checkpoint.cursor := oldest + count
  private val saved = RegEnable(checkpoint, io.s2Fire)
  io.s3Checkpoint := saved

  // Unsigned modular distance is unambiguous over [0, depth]. Truncation
  // also applies when the corrected prefix contains no conditional branch.
  private val before = Mux(r.valid, io.redirectCheckpoint, Mux(s3.isOverride, saved, checkpoint))
  private val keep   = before.cursor - oldest
  assert(keep <= count, "Local history checkpoint outside the live window")

  private def read(slot: UInt): UInt = {
    val hits = (0 until depth).reverse.map(i => (i.U < keep && slots(i) === slot) -> values(i))
    ParallelPriorityMux(hits :+ (true.B -> base(slot)))
  }

  private val s2Hits      = dedupHitPositions(s2.condHitMask, s2.positions)
  private val s3Hits      = RegEnable(s2Hits, io.s2Fire)
  private val s3Positions = RegEnable(s2.positions, io.s2Fire)
  private def earlier(pred: Prediction, positions: Vec[UInt], hits: Vec[Bool]): UInt =
    PopCount(positions.zip(hits).map { case (pos, hit) => hit && (!pred.taken || pos < pred.cfiPosition) })

  private val redirectEarlier = PopCount(r.meta.position.zip(r.meta.hitMask).map {
    case (pos, hit) => hit && pos < r.cfiPosition
  })
  private val pred = Mux(s3.isOverride, s3.prediction, s2.prediction)
  private val zeros = Mux(
    r.valid,
    redirectEarlier,
    Mux(s3.isOverride, earlier(s3.prediction, s3Positions, s3Hits), earlier(s2.prediction, s2.positions, s2Hits))
  )
  private val include =
    Mux(r.valid, !r.flushItself && r.attribute.isConditional, pred.taken && pred.attribute.isConditional)
  private val updated = appendHistory(read(before.slot), zeros, include, Mux(r.valid, r.taken, pred.taken))
  private val write   = (r.valid || s3.isOverride || io.s2Fire) && (zeros.orR || include)

  // A full window evicts just one version, older than any recoverable
  // block. Each entry stores a complete new value, not a delta.
  private val full = keep === depth.U
  when(write && full) {
    base(slots.head) := values.head
    oldest           := oldest + 1.U
    for (i <- 0 until depth - 1) {
      slots(i)  := slots(i + 1)
      values(i) := values(i + 1)
    }
  }
  when(write) {
    val index = Mux(full, (depth - 1).U, keep)
    slots(index)  := before.slot
    values(index) := updated
  }
  count := keep + (write && !full)

  // With A in S2 and B in S1, C sees the state after A. Redirect and
  // override targets see their corrected prefix on the same lookup.
  private val lookup = LocalHistory.slot(io.s0StartPc)
  io.s0History := Mux(write && before.slot === lookup, updated, read(lookup))
}
