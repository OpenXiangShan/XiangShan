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
import chisel3.util.Enum
import xiangshan.backend.fu.NewCSR.CSRBundles.InterruptState
import xiangshan.backend.rob.RobInterrupt._

class RobInterrupt extends Module {
  val in = IO(new In)
  val out = IO(new Out)

  private val sampledOffer = RegNext(in.offer, 0.U.asTypeOf(new InterruptState))
  private val recheckPending = RegInit(false.B)
  when(in.recheckStart || in.recheckDone) {
    recheckPending := in.recheckStart
  }
  // The recheck ends at the edge that samples the Done result.
  private val rechecking = in.recheckStart || recheckPending
  private val requested = in.offer.interruptVec.valid || sampledOffer.interruptVec.valid || rechecking

  private val idle :: afterHead :: beforeHead :: recovering :: Nil = Enum(4)
  private val boundary = RegInit(idle)
  private val inRecovery = boundary === recovering
  private val canStart = in.canArbitrate && (boundary === idle || inRecovery)

  // Reserve the boundary on arrival, even if the first instruction is still entering the ROB.
  private val holdHead = requested && (boundary === beforeHead || canStart && in.canStopBeforeHead)
  private val takeInterrupt = holdHead && in.canArbitrate && in.headCanTrap &&
    sampledOffer.interruptVec.valid && !rechecking

  when(takeInterrupt) {
    boundary := recovering
  }.elsewhen(!inRecovery || in.canArbitrate) {
    when(in.trapTaken || !requested) {
      boundary := idle
    }.elsewhen(canStart) {
      boundary := Mux(in.canStopBeforeHead || in.headAdvanced, beforeHead, afterHead)
    }.elsewhen(boundary === afterHead && in.headAdvanced) {
      boundary := beforeHead
    }
  }

  out.limitCommit := requested
  out.holdHead := holdHead
  out.blockSideEffects := holdHead || inRecovery
  // Forward the sampled offer that won arbitration.
  out.trap := Mux(takeInterrupt, sampledOffer, 0.U.asTypeOf(new InterruptState))
}

object RobInterrupt {
  class In extends Bundle {
    val offer = Input(new InterruptState)
    val recheckStart = Input(Bool())
    val recheckDone = Input(Bool())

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
