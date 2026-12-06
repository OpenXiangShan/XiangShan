// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.backend.ctrlblock

import chisel3._
import chisel3.util.log2Ceil
import org.chipsalliance.cde.config.Parameters
import xiangshan.XSBundle

object LoadReplayRedirectPc {
  def apply(blockStartPc: UInt, targetOffset: UInt): (UInt, UInt) = {
    println("LoadReplay PC contract=ftq_start")
    val targetPc = blockStartPc + targetOffset
    // FTQ adds the unchanged instruction offset to pc when recovering history.
    (blockStartPc, targetPc)
  }
}

/** Accepted load replay, before FTQ reconstructs its CFI. rootPc is recovered
  * independently from the replay target and instruction length.
  */
class ScLoadReplayRedirectTrace(implicit p: Parameters) extends XSBundle {
  val ftqValue = UInt(log2Ceil(FtqSize).W)
  val ftqFlag = UInt(1.W)
  val ftqOffset = UInt(FetchBlockInstOffsetWidth.W)
  val isRvc = UInt(1.W)
  val flushSelf = UInt(1.W)
  val frontendDelay = UInt(1.W)
  val pc = UInt(VAddrBits.W)
  val targetPc = UInt(VAddrBits.W)
  val rootPc = UInt(VAddrBits.W)
  val reconstructedPc = UInt(VAddrBits.W)
}
