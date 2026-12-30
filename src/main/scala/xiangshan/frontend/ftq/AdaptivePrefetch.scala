// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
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

case class AdaptivePrefetchParameters(
    Enable:                Boolean = true,
    HistoryLength:         Int = 64,
    OverrideMidThreshold:  Int = 4,
    OverrideHighThreshold: Int = 8,
    RedirectThreshold:     Int = 2,
    MissThreshold:         Int = 8,
    DistanceLow:           Int = 8,
    DistanceMid:           Int = 16,
    DistanceHigh:          Int = 24
) {
  require(HistoryLength >= 2)
  require(0 < DistanceLow && DistanceLow < DistanceMid && DistanceMid < DistanceHigh)
  require(OverrideMidThreshold < OverrideHighThreshold)
  require(Seq(OverrideMidThreshold, OverrideHighThreshold, RedirectThreshold, MissThreshold)
    .forall(t => t > 0 && t <= HistoryLength))
}

class AdaptivePrefetch(cfg: AdaptivePrefetchParameters) extends Module {
  val io = IO(new Bundle {
    val s3Override = Flipped(Valid(Bool()))
    val redirect   = Flipped(Valid(Bool()))
    val miss       = Flipped(Valid(Bool()))
    // Zero leaves the original FDIP depth unrestricted.
    val limit = Output(UInt(log2Ceil(cfg.DistanceHigh + 1).W))
  })

  // The three windows advance independently on events, never on bubbles or stall cycles.
  private def countRecent(sample: Valid[Bool]): UInt = {
    val history = RegInit(0.U(cfg.HistoryLength.W))
    val count   = RegInit(0.U(log2Ceil(cfg.HistoryLength + 1).W))
    when(sample.valid) {
      history := Cat(history(cfg.HistoryLength - 2, 0), sample.bits)
      when(sample.bits =/= history(cfg.HistoryLength - 1)) {
        count := Mux(sample.bits, count + 1.U, count - 1.U)
      }
    }
    count
  }

  private val overrides = countRecent(io.s3Override)
  private val redirects = countRecent(io.redirect)
  private val misses    = countRecent(io.miss)
  private val limit     = WireDefault(0.U(io.limit.getWidth.W))
  when(misses >= cfg.MissThreshold.U) {
    when(redirects >= cfg.RedirectThreshold.U) {
      limit := Mux(overrides >= cfg.OverrideHighThreshold.U, cfg.DistanceLow.U, cfg.DistanceMid.U)
    }.elsewhen(overrides >= cfg.OverrideMidThreshold.U) {
      limit := cfg.DistanceHigh.U
    }
  }
  io.limit := RegNext(limit, 0.U)
}
