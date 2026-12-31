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

package xiangshan.frontend.ftq

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import xiangshan.Redirect
import xiangshan.Resolve

// The ROB retires complete FTQ blocks. Collect actual conditional outcomes
// independently of predictor training, which can be dropped or delayed.
// Up to the first taken branch the sequence is zeros and one final outcome.
class LocalCommitTracker(implicit p: Parameters) extends FtqModule {
  val io = IO(new Bundle {
    val allocate = Flipped(Valid(new FtqPtr))
    val resolve  = Input(Vec(backendParams.BrhCnt, Valid(new Resolve)))
    val redirect = Flipped(Valid(new Redirect))
    val head     = Input(new FtqPtr)
    val shift    = Output(UInt(log2Ceil(FetchBlockInstNum + 1).W))
    val taken    = Output(Bool())
  })

  // Match ResolveQueue's R through R+2 window, including a flushed suffix
  // in the redirecting block. Older, late-resolving branches still count.
  private val r = io.redirect
  private val cutoff = Wire(new Bundle {
    val valid     = Bool()
    val ftqIdx    = new FtqPtr
    val offset    = UInt(FetchBlockInstOffsetWidth.W)
    val flushSelf = Bool()
  })
  cutoff.valid     := r.valid
  cutoff.ftqIdx    := r.bits.ftqIdx
  cutoff.offset    := r.bits.ftqOffset
  cutoff.flushSelf := r.bits.flushItself()
  private val r1 = RegNext(cutoff, 0.U.asTypeOf(cutoff))
  private val r2 = RegNext(r1, 0.U.asTypeOf(cutoff))
  private val accepted = io.resolve.map { port =>
    val b = port.bits
    val flushed = Seq(cutoff, r1, r2).map { x =>
      x.valid && (b.ftqIdx > x.ftqIdx || b.ftqIdx === x.ftqIdx &&
        (b.ftqOffset > x.offset || b.ftqOffset === x.offset && x.flushSelf))
    }.reduce(_ || _)
    port.valid && b.attribute.isConditional && !flushed
  }

  private val masks      = Reg(Vec(FtqSize, UInt(FetchBlockInstNum.W)))
  private val taken      = Reg(Vec(FtqSize, Bool()))
  private val nextMasks  = WireInit(masks)
  private val nextTaken  = WireInit(taken)
  private val redirectOH = UIntToOH(r.bits.ftqOffset, FetchBlockInstNum)
  private val include    = !r.bits.flushItself() && r.bits.attribute.isConditional
  for (i <- 0 until FtqSize) {
    val alloc   = io.allocate.valid && io.allocate.bits.value === i.U
    val recover = r.valid && r.bits.ftqIdx.value === i.U
    val hits    = io.resolve.zip(accepted).map { case (port, ok) => port.bits.ftqIdx.value === i.U && ok }
    val resolved = io.resolve.zip(hits).map { case (port, hit) =>
      Mux(hit, UIntToOH(port.bits.ftqOffset, FetchBlockInstNum), 0.U)
    }.reduce(_ | _)
    val anyTaken = io.resolve.zip(hits).map { case (port, hit) => hit && port.bits.taken }.reduce(_ || _)
    val merged   = Mux(alloc, 0.U, masks(i)) | resolved
    nextMasks(i) := Mux(recover, (merged & (redirectOH - 1.U)) | Mux(include, redirectOH, 0.U), merged)
    nextTaken(i) := Mux(recover, include && r.bits.taken, !alloc && taken(i) || anyTaken)
  }
  masks    := nextMasks
  taken    := nextTaken
  io.shift := PopCount(nextMasks(io.head.value))
  io.taken := nextTaken(io.head.value)
}
