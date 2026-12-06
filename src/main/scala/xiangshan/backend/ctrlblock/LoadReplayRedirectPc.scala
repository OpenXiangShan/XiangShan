// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.backend.ctrlblock

import chisel3._

object LoadReplayRedirectPc {
  def apply(blockStartPc: UInt, targetOffset: UInt): (UInt, UInt) = {
    val targetPc = blockStartPc + targetOffset
    // FTQ adds the unchanged instruction offset to pc when recovering history.
    (blockStartPc, targetPc)
  }
}
