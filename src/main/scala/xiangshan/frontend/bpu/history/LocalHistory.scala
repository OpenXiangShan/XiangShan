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
import xiangshan.frontend.Pc
import xiangshan.frontend.bpu.BpuBundle
import xiangshan.frontend.bpu.BpuModule
import xiangshan.frontend.bpu.history.commonhr.Helpers
import xiangshan.frontend.ftq.FtqPtr

object LocalHistory {
  val Slots = 512
  val Width = 36
  def slot(pc: Pc): UInt = pc(6 + log2Ceil(Slots) - 1, 6)
}

class LocalCommit(implicit p: Parameters) extends BpuBundle {
  val slot  = UInt(log2Ceil(LocalHistory.Slots).W)
  val shift = UInt(log2Ceil(FetchBlockInstNum + 1).W)
  val taken = Bool()
}

class LocalVersion(implicit p: Parameters) extends BpuBundle {
  val ptr   = new FtqPtr
  val slot  = UInt(log2Ceil(LocalHistory.Slots).W)
  val value = UInt(LocalHistory.Width.W)
}

class LocalHistory(implicit p: Parameters) extends BpuModule with Helpers {
  class LocalHistoryIO extends BpuBundle {
    val s0Slot    = Input(UInt(log2Ceil(LocalHistory.Slots).W))
    val update    = Input(new ScHistoryUpdate)
    val commit    = Flipped(Valid(new FtqPtr))
    val retired   = Input(new LocalCommit)
    val s0History = Output(UInt(LocalHistory.Width.W))
  }
  val io = IO(new LocalHistoryIO)

  // Rebuild from actual retired outcomes, never from a speculative version.
  private val base      = RegInit(VecInit.fill(LocalHistory.Slots)(0.U(LocalHistory.Width.W)))
  private val c         = io.retired
  private val write     = io.commit.valid && c.shift.orR
  private val committed = (base(c.slot) << c.shift)(LocalHistory.Width - 1, 0) | c.taken
  when(write)(base(c.slot) := committed)
  private def read(slot: UInt): UInt = Mux(write && c.slot === slot, committed, base(slot))

  private val depth = bpuParameters.scParameters.LocalForwardEntries
  require(depth >= 0 && depth <= FtqSize)
  if (depth == 0) {
    io.s0History := read(io.s0Slot)
  } else {
    val u       = io.update
    val entries = RegInit(0.U.asTypeOf(Vec(depth, Valid(new LocalVersion))))
    // FTQ age comparison includes the wrap flag. Retire and remove the
    // corrected block and its suffix before looking up the previous value.
    val keep = entries.map { e =>
      e.valid && !(io.commit.valid && e.bits.ptr === io.commit.bits) &&
      (!(u.redirect || u.overrideS3) || e.bits.ptr < u.ptr)
    }
    val insert = u.valid && (u.earlier.orR || u.conditional)
    val free   = PriorityEncoderOH(VecInit(keep.map(!_)).asUInt)
    val replace = entries.map { e =>
      !entries.zip(keep).map { case (other, valid) => valid && other.bits.ptr < e.bits.ptr }.reduce(_ || _)
    }
    val allocate = Mux(free.orR, free, VecInit(replace).asUInt)
    def lookup(slot: UInt, valid: Seq[Bool]): UInt = {
      val hits = entries.zip(valid).map { case (e, v) => v && e.bits.slot === slot }
      val youngest = entries.zip(hits).map { case (e, hit) =>
        hit && !entries.zip(hits).map { case (other, h) => h && other.bits.ptr > e.bits.ptr }.reduce(_ || _)
      }
      Mux(VecInit(hits).asUInt.orR, Mux1H(youngest, entries.map(_.bits.value)), read(slot))
    }
    // The evicted row may feed this write, but must not feed an unrelated S0 read.
    val value     = appendHistory(lookup(u.slot, keep), u.earlier, u.conditional, u.taken)
    val remaining = keep.zipWithIndex.map { case (v, i) => v && !(insert && allocate(i)) }
    entries.zipWithIndex.foreach { case (e, i) =>
      e.valid := keep(i)
      when(insert && allocate(i)) {
        e.valid      := true.B
        e.bits.ptr   := u.ptr
        e.bits.slot  := u.slot
        e.bits.value := value
      }
    }
    io.s0History := Mux(insert && u.slot === io.s0Slot, value, lookup(io.s0Slot, remaining))
  }
}
