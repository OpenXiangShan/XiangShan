/***************************************************************************************
 * Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
 * Copyright (c) 2020-2021 Peng Cheng Laboratory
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

package xiangshan.backend.rob

import chisel3._
import chisel3.util.{Enum, RegEnable}
import xiangshan.backend.fu.NewCSR.CSRBundles.InterruptState
import xiangshan.backend.rob.RobInterrupt._

class RobInterrupt extends Module {
  val in = IO(new In)
  val out = IO(new Out)

  private val idle :: afterHead :: beforeHead :: recovering :: Nil = Enum(4)
  private val boundary = RegInit(idle)
  private val requested = in.offer.interruptVec.valid
  private val start = boundary === idle && in.canArbitrate && requested
  private val stopNow = start && in.canStopBeforeHead
  private val accepted = boundary === beforeHead
  private val holdHead = stopNow || accepted
  private val inRecovery = boundary === recovering

  // An unsafe head can change interrupt eligibility before it leaves.
  private val advanceBoundary = (start || boundary === afterHead && requested) && in.headAdvanced && !in.trapTaken
  private val accept = stopNow || advanceBoundary
  private val interrupt = RegEnable(in.offer, accept)
  private val takeInterrupt = accepted && in.canArbitrate && in.headCanTrap

  // CSR and MemBlock register this signal. Assert it on the reservation cycle
  // so both are blocked by the first possible trap cycle and through recovery.
  private val blockSideEffects = holdHead || inRecovery || advanceBoundary

  when(takeInterrupt) {
    boundary := recovering
  }.elsewhen(accept) {
    boundary := beforeHead
  }.elsewhen(inRecovery || boundary === afterHead && (in.trapTaken || !requested)) {
    boundary := idle
  }.elsewhen(start && !in.trapTaken) {
    boundary := afterHead
  }

  out.limitCommit := requested || accepted
  out.holdHead := holdHead
  out.blockSideEffects := blockSideEffects
  out.trap := Mux(takeInterrupt, interrupt, 0.U.asTypeOf(new InterruptState))
}

object RobInterrupt {
  class In extends Bundle {
    val offer = Input(new InterruptState)

    val canArbitrate = Input(Bool())
    val canStopBeforeHead = Input(Bool()) // Empty ROB or a head that can be interrupted on arrival.
    val headCanTrap = Input(Bool()) // Valid head for a reserved interrupt boundary.
    val headAdvanced = Input(Bool()) // The original head retired or was flushed.
    val trapTaken = Input(Bool()) // A synchronous exception won arbitration.
  }

  class Out extends Bundle {
    val limitCommit = Output(Bool())
    val holdHead = Output(Bool())
    val blockSideEffects = Output(Bool())
    val trap = Output(new InterruptState)
  }
}
