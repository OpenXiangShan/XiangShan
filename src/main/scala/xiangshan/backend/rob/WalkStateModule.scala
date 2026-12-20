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

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import utility.HasCircularQueuePtrHelper
import xiangshan.{Redirect, XSBundle, XSModule}
import xiangshan.backend.rob.WalkStateModule._

/**
 * Tracks walkPtr and lookahead pointers, stateWalk, the remaining entry count,
 * per-lane validity, and ROB walk completion.
 *
 * Walk timing with redirect.valid in cycle 1
 * - Cycle 1 blocks Consume. At the clock edge, load the snapshot or deqPtrs
 *   start pointers, lookahead pointers, and recovery entry count. ROB registers
 *   matching binary indices and a one-hot base for the following Select cycle.
 * - Cycle 2 enters stateWalk. delayedRedirect blocks Consume while ROB Select
 *   registers the first 2 * RobCommitWidth entries from the updated pointers.
 * - Cycle 3 starts Consume for a nonempty range, up to RobCommitWidth entries
 *   per cycle, without waiting for writebacks. Continuing groups advance the
 *   pointers and decrement the count by RobCommitWidth. The last group clears
 *   the count and holds the pointers.
 *
 * walkFinished asserts for an empty range or in the final Consume cycle.
 * Once rabWalkEnd and vtypeWalkEnd are also true, stateCommit starts in the
 * following cycle. Otherwise, stateWalk holds with zero valid lanes after the
 * final group. redirect.valid and delayedRedirect hold stateWalk, and a new
 * redirect reloads the range and restarts this sequence.
 */
class WalkStateModule(implicit p: Parameters) extends XSModule with HasCircularQueuePtrHelper {
  val in = IO(new In)
  val out = IO(new Out)

  private val s_idle :: s_walk :: Nil = Enum(2)
  private val state = RegInit(s_idle)
  private val stateNext = Wire(chiselTypeOf(state))
  private val stateCommit = state === s_idle
  private val stateWalk = state === s_walk

  private val walkRemaining = RegInit(0.U(log2Ceil(RobSize + 1).W))
  private val walkHasNextGroup = walkRemaining > RobCommitWidth.U
  private val walkCanConsume = stateWalk && !in.delayedRedirect && !in.redirect.valid && walkRemaining.orR
  private val walkIsLastGroup = walkCanConsume && !walkHasNextGroup
  private val walkFinished = !walkRemaining.orR || walkIsLastGroup

  // Prepare the next read mode with the next pointers for registered Select indices.
  // The first read holds the count; later reads account for this cycle's Consume.
  private val deqSelectWalkNext = Wire(Bool())
  when(in.redirect.valid) {
    deqSelectWalkNext := true.B
  }.elsewhen(in.delayedRedirect) {
    deqSelectWalkNext := walkHasNextGroup
  }.otherwise {
    deqSelectWalkNext := stateWalk && walkRemaining > (2 * RobCommitWidth).U
  }
  // Register the selected cursor mode so Address can prepare the next Select window.
  private val deqSelectWalk = RegNext(deqSelectWalkNext, false.B)

  // Hold recovery through the redirect read, then wait for all three walkers to finish.
  stateNext := Mux(
    in.redirect.valid || in.delayedRedirect,
    s_walk,
    Mux(stateWalk && walkFinished && in.rabWalkEnd && in.vtypeWalkEnd, s_idle, state)
  )
  state := stateNext

  private val walkStartPtrs = Mux(in.useSnpt, in.snapshotPtrs, in.deqPtrs)
  private val redirectPtr = in.redirect.bits.robIdx
  private val keepRedirectEntry = !redirectPtr.isFormer || !in.redirect.bits.flushItself()
  private val walkStop = redirectPtr.addEntries(keepRedirectEntry.asUInt)
  private val walkDistance = distanceBetween(walkStop, walkStartPtrs.head)

  when(in.redirect.valid) {
    walkRemaining := walkDistance
  }.elsewhen(walkCanConsume) {
    walkRemaining := Mux(walkHasNextGroup, walkRemaining - RobCommitWidth.U, 0.U)
  }

  private val walkPtrs = Reg(Vec(2 * RobCommitWidth, new RobPtr))
  private val walkPtrsNext = WireInit(walkPtrs)
  when(in.redirect.valid) {
    for ((startPtr, i) <- walkStartPtrs.zipWithIndex) {
      walkPtrsNext(i) := startPtr.asFormer
      walkPtrsNext(i + RobCommitWidth) := startPtr.addEntries(RobCommitWidth.U).asFormer
    }
  }.elsewhen(walkCanConsume && walkHasNextGroup) {
    for (i <- 0 until RobCommitWidth) {
      val nextPtr = walkPtrs(i + RobCommitWidth)
      walkPtrsNext(i) := nextPtr
      walkPtrsNext(i + RobCommitWidth) := nextPtr.addEntries(RobCommitWidth.U)
    }
  }
  walkPtrs := walkPtrsNext

  out.ptrVec := walkPtrs
  out.nextPtrVec := walkPtrsNext
  out.stateCommit := stateCommit
  out.stateWalk := stateWalk
  out.normalStateNext := stateNext === s_idle
  out.walkRemaining := walkRemaining
  out.walkHasNextGroup := walkHasNextGroup
  out.walkCanConsume := walkCanConsume
  out.walkFinished := walkFinished
  out.walkValid := VecInit((0 until RobCommitWidth).map(i => walkCanConsume && i.U < walkRemaining))
  out.deqSelectWalk := deqSelectWalk
  out.deqSelectWalkNext := deqSelectWalkNext
}

object WalkStateModule {
  class In(implicit p: Parameters) extends XSBundle {
    val redirect = Input(Valid(new Redirect))
    // Shared with the ROB entry clear and dequeue window invalidation.
    val delayedRedirect = Input(Bool())
    // Redirect selects the snapshot or current ROB head as the first walk group.
    val deqPtrs = Input(Vec(RobCommitWidth, new RobPtr))
    val snapshotPtrs = Input(Vec(RobCommitWidth, new RobPtr))
    val useSnpt = Input(Bool())
    val rabWalkEnd = Input(Bool())
    val vtypeWalkEnd = Input(Bool())
  }

  class Out(implicit p: Parameters) extends XSBundle {
    // Pointers for the current group followed by one lookahead group.
    val ptrVec = Output(Vec(2 * RobCommitWidth, new RobPtr))
    // Address uses the next pointers before they are registered for Select.
    val nextPtrVec = Output(Vec(2 * RobCommitWidth, new RobPtr))
    val stateCommit = Output(Bool())
    val stateWalk = Output(Bool())
    // Combinational next state for the ROB's transition performance counters.
    val normalStateNext = Output(Bool())
    val walkRemaining = Output(UInt(log2Ceil(RobSize + 1).W))
    val walkHasNextGroup = Output(Bool())
    val walkCanConsume = Output(Bool())
    val walkFinished = Output(Bool())
    val walkValid = Output(Vec(RobCommitWidth, Bool()))
    val deqSelectWalk = Output(Bool())
    val deqSelectWalkNext = Output(Bool())
  }
}
