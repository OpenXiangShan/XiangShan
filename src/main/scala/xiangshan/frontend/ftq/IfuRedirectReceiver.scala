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

package xiangshan.frontend.ftq

import chisel3._
import chisel3.util._
import xiangshan.Redirect
import xiangshan.RedirectLevel
import xiangshan.Resolve
import xiangshan.frontend.FrontendRedirect
import xiangshan.frontend.GuardedPcInit

trait IfuRedirectReceiver extends HasFtqParameters {
  def receiveIfuRedirect(
      wbRedirect:      Valid[FrontendRedirect],
      backendRedirect: Bool
  ): (FtqPtr, Valid[Redirect], Valid[Resolve], Bool) = {
    val redirect = WireInit(0.U.asTypeOf(Valid(new Redirect)))
    val resolve  = WireInit(0.U.asTypeOf(Valid(new Resolve)))

    val pc             = GuardedPcInit(wbRedirect.bits.pc)
    val selectedTarget = GuardedPcInit(wbRedirect.bits.target)

    redirect.valid          := wbRedirect.valid && !backendRedirect
    redirect.bits.ftqIdx    := wbRedirect.bits.ftqIdx
    redirect.bits.ftqOffset := wbRedirect.bits.ftqOffset
    redirect.bits.level     := RedirectLevel.flushAfter
    redirect.bits.isRVC     := wbRedirect.bits.isRVC
    redirect.bits.attribute := wbRedirect.bits.attribute
    redirect.bits.pc        := pc.toUInt
    redirect.bits.target    := selectedTarget.toUInt
    redirect.bits.taken     := wbRedirect.bits.taken
    redirect.bits.isMisPred := wbRedirect.bits.isMisPred

    resolve.valid           := wbRedirect.valid && !backendRedirect && wbRedirect.bits.canTrain
    resolve.bits.ftqIdx     := wbRedirect.bits.ftqIdx
    resolve.bits.ftqOffset  := wbRedirect.bits.ftqOffset
    resolve.bits.pc         := pc.unGuard
    resolve.bits.target     := selectedTarget.unGuard
    resolve.bits.taken      := wbRedirect.bits.taken
    resolve.bits.mispredict := wbRedirect.bits.isMisPred
    resolve.bits.attribute  := wbRedirect.bits.attribute
    resolve.bits.debug_isRVC.foreach(_ := wbRedirect.bits.isRVC)

    val ftqPtrsEarlyByOneCycles = Wire(new FtqPtr)
    val blockSelEarlyByOneCycle = Wire(Bool())
    blockSelEarlyByOneCycle := wbRedirect.bits.blockSel
    ftqPtrsEarlyByOneCycles := wbRedirect.bits.ftqIdx
    (
      ftqPtrsEarlyByOneCycles,
      RegNext(redirect, init = 0.U.asTypeOf(Valid(new Redirect))),
      RegNext(resolve, init = 0.U.asTypeOf(Valid(new Resolve))),
      blockSelEarlyByOneCycle
    )
  }
}
