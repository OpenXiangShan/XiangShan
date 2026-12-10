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

package xiangshan.frontend.bpu.block2

import chisel3._
import chisel3.util.experimental.BoringUtils
import org.chipsalliance.cde.config.Parameters
import utility.XSError
import utility.sram.SRAMConflictBehavior
import utility.sram.SRAMWriteBus

/** Keeps an array an exact copy of another one, so that the copy acts as a second read port on the original.
  *
  * The copy takes every write that lands in the original, in the cycle it lands, and nothing else. It is built dual
  * ported so that serving its own lookup never holds such a write back. Its contents are therefore the original's at
  * every cycle, which is the property a duplicated predictor needs in order to stand for the original rather than for a
  * second predictor trained beside it.
  */
object SramMirror {
  // A read of a set written in the same cycle sees the new value, as the original would if it read a cycle later.
  def conflictBehavior(mirrored: Boolean): SRAMConflictBehavior.SRAMConflictBehavior =
    if (mirrored) SRAMConflictBehavior.BypassWrite else SRAMConflictBehavior.DefaultBehavior

  def apply[T <: Data](copy: SRAMWriteBus[T], original: SRAMWriteBus[T])(implicit p: Parameters): Unit = {
    val valid = BoringUtils.tapAndRead(original.req.valid)
    val ready = BoringUtils.tapAndRead(original.req.ready)
    val bits  = BoringUtils.tapAndRead(original.req.bits)
    copy.req.valid := valid && ready
    copy.req.bits  := bits
    XSError(copy.req.valid && !copy.req.ready, "the copy refused a write the original accepted\n")
  }
}
