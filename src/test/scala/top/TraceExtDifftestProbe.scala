/***************************************************************************************
* Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package top

import chisel3._
import chisel3.util.random.LFSR
import difftest.{DiffTraceExt, DifftestModule}

private[top] object TraceExtDifftestProbe {
  private def lane(bits: UInt, index: Int, width: Int): UInt =
    bits((index + 1) * width - 1, index * width)

  def connect(top: XSTop): Unit = {
    import top.{TraceGrpNum, TraceIaddrWidth, TraceIlastsizeWidth, TraceIretireWidthCompressed, TraceItypeWidth}
    val opts = top.debugOpts
    require(
      opts.EnableDifftest && !opts.FPGAPlatform && !opts.TraceRTLMode,
      "Trace extension checking requires ordinary Difftest"
    )

    val encoderStall = if (opts.TraceExtDifftestStall) {
      // Select start opportunities with the low seven LFSR bits.
      // The countdown limits each burst to four cycles with a gap between bursts.
      val random = LFSR(16)
      val stallCycles = RegInit(0.U(3.W))
      when(stallCycles.orR) {
        stallCycles := stallCycles - 1.U
      }.elsewhen(random(6, 0) === 0.U) {
        stallCycles := random(8, 7) +& 1.U
      }
      stallCycles.orR
    } else {
      false.B
    }

    for ((port, core) <- top.module.io.traceCoreInterface.zipWithIndex) {
      port.fromEncoder.enable := true.B
      port.fromEncoder.stall := encoderStall

      // Observe the encoder ingress after buffering and PC reconstruction.
      // Packets already in flight remain valid when the encoder requests a stall.
      val trace = port.toEncoder
      for (index <- 0 until TraceGrpNum) {
        val packet = DifftestModule(new DiffTraceExt)
        packet.coreid := core.U
        packet.index := index.U
        packet.valid := trace.valid(index)
        packet.iaddr := lane(trace.iaddr, index, TraceIaddrWidth)
        packet.iretire := lane(trace.iretire, index, TraceIretireWidthCompressed)
        packet.itype := lane(trace.itype, index, TraceItypeWidth)
        packet.ilastsize := lane(trace.ilastsize, index, TraceIlastsizeWidth)
        packet.addressWidth := TraceIaddrWidth.U
      }
    }
  }
}
