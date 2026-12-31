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
import xiangshan.frontend.bpu.BpuBundle
import xiangshan.frontend.bpu.BpuRedirect
import xiangshan.frontend.bpu.Prediction
import xiangshan.frontend.bpu.history.commonhr.CommonHRMeta
import xiangshan.frontend.bpu.history.commonhr.Helpers
import xiangshan.frontend.bpu.history.commonhr.S2Update
import xiangshan.frontend.bpu.history.commonhr.S3Update
import xiangshan.frontend.ftq.FtqPtr

// S1 never feeds back into S0. When A is in S2 and B is in S1, C reads
// history through A. A correction replaces A and kills any younger S2.
class ScHistoryUpdate(implicit p: Parameters) extends BpuBundle with Helpers {
  val valid       = Bool()
  val redirect    = Bool()
  val overrideS3  = Bool()
  val ptr         = new FtqPtr
  val slot        = UInt(log2Ceil(LocalHistory.Slots).W)
  val earlier     = UInt(log2Ceil(NumBtbResultEntries + 1).W)
  val conditional = Bool()
  val taken       = Bool()
  val jump        = Bool()
  val push        = Bool()
  val pop         = Bool()

  def fromPipeline(
      fire:   Bool,
      s2:     S2Update,
      s3:     S3Update,
      s3Meta: CommonHRMeta,
      s2Ptr:  FtqPtr,
      s3Ptr:  FtqPtr,
      r:      ValidIO[BpuRedirect]
  ): Unit = {
    def prefix(pred: Prediction, positions: Vec[UInt], hits: Vec[Bool]): UInt =
      PopCount(positions.zip(hits).map { case (pos, hit) => hit && (!pred.taken || pos < pred.cfiPosition) })
    val hits    = dedupHitPositions(s2.condHitMask, s2.positions)
    val s2Count = prefix(s2.prediction, s2.positions, hits)
    val s3Count = prefix(s3.prediction, s3Meta.position, s3Meta.hitMask)
    val meta    = r.bits.meta.commonHRMeta
    val count   = PopCount(meta.position.zip(meta.hitMask).map { case (pos, hit) => hit && pos < r.bits.cfiPosition })
    val pred    = Mux(s3.isOverride, s3.prediction, s2.prediction)
    val attr    = Mux(r.valid, r.bits.attribute, pred.attribute)
    val include = Mux(r.valid, !r.bits.flushSelf, pred.taken)
    valid       := r.valid || s3.isOverride || fire
    redirect    := r.valid
    overrideS3  := !r.valid && s3.isOverride
    ptr         := Mux(r.valid, r.bits.ftqIdx, Mux(s3.isOverride, s3Ptr, s2Ptr))
    slot        := Mux(r.valid, r.bits.localSlot, LocalHistory.slot(Mux(s3.isOverride, s3.startPc, s2.startPc)))
    earlier     := Mux(r.valid, Mux(r.bits.dropBlock, 0.U, count), Mux(s3.isOverride, s3Count, s2Count))
    conditional := include && attr.isConditional
    taken       := Mux(r.valid, r.bits.taken, pred.taken)
    jump        := include && taken && (attr.isDirect || attr.isIndirect)
    push        := jump && attr.hasPush
    pop         := jump && attr.hasPop
  }
}
