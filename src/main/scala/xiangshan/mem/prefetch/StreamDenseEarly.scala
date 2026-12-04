/***************************************************************************************
 * Copyright (c) 2026 Beijing Institute of Open Source Chip
 * XiangShan is licensed under Mulan PSL v2.
 * http://license.coscl.org.cn/MulanPSL2
 * THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND.
 ***************************************************************************************/
package xiangshan.mem.prefetch

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate

object StreamDenseEarly {
  val ConfirmBlocks = 3
}

class StreamDenseEarlyIO(regionEntries: Int, blocksPerRegion: Int) extends Bundle {
  val flush       = Input(Bool())
  val pcReset     = Flipped(Valid(UInt(6.W)))
  val history     = Flipped(Valid(UInt(6.W))) // S1 owner and post-S0 length qualification
  val alloc       = Input(Bool())
  val freshUpdate = Input(Bool())
  val index       = Input(UInt(log2Ceil(regionEntries).W))
  val block       = Input(UInt(log2Ceil(blocksPerRegion).W))
  val oldCount    = Input(UInt(log2Ceil(blocksPerRegion + 1).W))
  val nativeAfter = Input(Bool())
  val send        = Output(Bool())
  val decreasing  = Output(Bool())
}

/** S1-only local L1 authorization. Counts come from the native, distinct-block bitmap.
  * Unadmitted observations never train credit. Only a native S2 request can recycle a PC slot.
  */
class StreamDenseEarly(regionEntries: Int, blocksPerRegion: Int)(implicit p: Parameters) extends Module {
  private val k = StreamDenseEarly.ConfirmBlocks
  require((k == 3 || k == 4) && blocksPerRegion == 16)
  val io = IO(new StreamDenseEarlyIO(regionEntries, blocksPerRegion))

  private val credit     = RegInit(VecInit(Seq.fill(64)(2.U(2.W))))
  private val waiting    = RegInit(VecInit(Seq.fill(regionEntries)(false.B)))
  private val authorized = RegInit(VecInit(Seq.fill(regionEntries)(false.B)))
  private val first      = Reg(Vec(regionEntries, chiselTypeOf(io.block)))
  private val owners     = Reg(Vec(regionEntries, UInt(6.W)))
  private val decreasing = Reg(Vec(regionEntries, Bool()))
  private val i          = io.index
  private val owner      = owners(i)
  private def recycled(id: UInt): Bool = io.pcReset.valid && io.pcReset.bits === id
  private val live     = authorized(i) && !recycled(owner)
  private val eligible = io.history.valid && !recycled(io.history.bits)
  private val delta    = io.block.zext - first(i).zext
  private val near     = (delta >= 1.S && delta <= 4.S) || (delta <= -1.S && delta >= -4.S)
  private val confirming = !io.flush && waiting(i) && io.freshUpdate && !io.nativeAfter &&
    io.oldCount === (k - 1).U
  private val qualified  = confirming && eligible && near
  private val admit      = qualified && credit(io.history.bits)(1)
  private val continuing = live && eligible && owner === io.history.bits
  io.send       := !io.flush && io.freshUpdate && !io.nativeAfter && (admit || continuing)
  io.decreasing := Mux(admit, delta < 0.S, decreasing(i))

  // Distinct-block count crosses 7 -> 8 once in a generation, even after native takeover.
  private val reward   = !io.flush && live && io.freshUpdate && io.oldCount === 7.U
  private val penalize = !io.flush && live && io.alloc && io.oldCount <= 5.U
  when(reward && !credit(owner).andR) {
    credit(owner) := credit(owner) + 1.U
  }.elsewhen(penalize && credit(owner).orR) {
    credit(owner) := credit(owner) - 1.U
  }
  when(io.pcReset.valid) {
    credit(io.pcReset.bits) := 2.U
    for (j <- 0 until regionEntries) {
      when(owners(j) === io.pcReset.bits)(authorized(j) := false.B)
    }
  }
  when(io.alloc) {
    first(i)      := io.block
    waiting(i)    := !io.nativeAfter
    authorized(i) := false.B
  }.elsewhen(confirming) {
    waiting(i) := false.B
    when(admit) {
      authorized(i) := true.B
      owners(i)     := io.history.bits
      decreasing(i) := delta < 0.S
    }
  }
  when(io.flush) {
    waiting.foreach(_ := false.B)
    authorized.foreach(_ := false.B)
  }
  XSPerfAccumulate("early_l1_admitted_regions", admit)
  XSPerfAccumulate("early_l1_denied_credit", qualified && !admit)
  XSPerfAccumulate("early_l1_reward_regions", reward)
  XSPerfAccumulate("early_l1_penalized_regions", penalize)
}
