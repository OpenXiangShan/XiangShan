/***************************************************************************************
 * Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
 * Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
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
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility._
import xiangshan._
import xiangshan.backend.rob.RobSetFlagTracker._

/** Tracks the oldest in-flight setter for each bit of a sticky ROB flag. */
class RobSetFlagTracker(
  val width: Int,
  val numUpdatePorts: Int,
  val numCommitPorts: Int,
  candidateIndices: Seq[Seq[Int]] = Seq.empty,
  orderedUpdatePorts: Boolean = false
)(implicit p: Parameters) extends XSModule {
  require(width > 0, "RobSetFlagTracker requires at least one flag bit")
  require(numUpdatePorts > 0, "RobSetFlagTracker requires at least one update port")
  require(numCommitPorts > 0, "RobSetFlagTracker requires at least one commit port")

  private val candidatesByFlag = if (candidateIndices.isEmpty) {
    Seq.fill(width)((0 until numUpdatePorts).toSeq)
  } else {
    require(
      candidateIndices.length == width,
      s"RobSetFlagTracker candidateIndices must have $width flag entries, got ${candidateIndices.length}"
    )
    candidateIndices.foreach { candidates =>
      require(
        candidates.distinct.length == candidates.length,
        "RobSetFlagTracker candidateIndices must not contain duplicate ports"
      )
      require(
        candidates.forall(index => index >= 0 && index < numUpdatePorts),
        s"RobSetFlagTracker candidateIndices must be in [0, $numUpdatePorts)"
      )
    }
    candidateIndices
  }

  val in = IO(new In(width, numUpdatePorts, numCommitPorts))
  val out = IO(new Out(width, numUpdatePorts, numCommitPorts))

  private def selectOldest(candidates: Seq[(Bool, RobPtr)]): (Bool, RobPtr) = {
    ParallelOperation(candidates, (left: (Bool, RobPtr), right: (Bool, RobPtr)) => {
      val selectLeft = left._1 && (!right._1 || left._2.isBeforeSlot(right._2))
      (left._1 || right._1, Mux(selectLeft, left._2, right._2))
    })
  }

  // Compare each pair of writeback pointers once, before the per-bit valid masks arrive.
  private val updateBefore = {
    val pairs = for {
      ports <- candidatesByFlag if !orderedUpdatePorts
      i <- ports
      j <- ports if i < j
    } yield (i, j)
    pairs.distinct.map { case (i, j) =>
      val before = in.update(i).bits.robIdx.isBeforeSlot(in.update(j).bits.robIdx)
      (i, j) -> before.suggestName(s"wb${i}Before${j}")
    }.toMap
  }

  // A valid port wins iff it beats every other valid port in the ROB window.
  // Use complementary decisions so that equal slots select only the higher-numbered port.
  private def oldestUpdateOH(ports: Seq[Int], valids: Seq[Bool]): Seq[Bool] = {
    val candidates = ports.zip(valids)
    candidates.map { case (i, valid) =>
      val wins = candidates.collect { case (j, otherValid) if i != j =>
        val winsPair = if (i < j) updateBefore((i, j)) else !updateBefore((j, i))
        !otherValid || winsPair
      }
      ParallelANDR(valid +: wins)
    }
  }

  // Enqueue lanes are already ordered by ROB age. Keep this reduction balanced,
  // but select the left (older) valid lane without another RobPtr comparison.
  private def selectFirstValid(candidates: Seq[(Bool, RobPtr)]): (Bool, RobPtr) = {
    ParallelOperation(candidates, (left: (Bool, RobPtr), right: (Bool, RobPtr)) => {
      (left._1 || right._1, Mux(left._1, left._2, right._2))
    })
  }

  private val pendingValid = RegInit(VecInit(Seq.fill(width)(false.B)))
  private val pendingRobIdx = RegInit(VecInit(Seq.fill(width)(RobPtr(false.B, 0.U))))

  private val updateNeedsFlush = in.update.map(_.bits.robIdx.needFlush(in.redirect))
  //TODO is "updateCommits" necessary?
  private val commitValidMask = VecInit(in.commit.map(_.valid)).asUInt
  private def commitHit(ptr: RobPtr): Bool = {
    val matches = VecInit(in.commit.map(_.bits.isSameEntry(ptr))).asUInt
    (matches & commitValidMask).orR
  }
  //private val updateCommits = in.update.map(u => commitHit(u.bits.robIdx))

  // A new flag setter must not belong to an entry retiring this cycle.
  // Keep this as a verification check, outside the candidate selection logic.
  for ((update, i) <- in.update.zipWithIndex) {
    when(!in.redirect.valid && update.valid) {
      assert(!commitHit(update.bits.robIdx), s"RobSetFlagTracker update port $i hits a retiring entry")
    }
  }

  private val commonUpdateValid = in.update.zipWithIndex.map { case (update, index) =>
    update.valid && !updateNeedsFlush(index) 
    //&& !(!in.redirect.valid && updateCommits(index))
  }

  if (orderedUpdatePorts) {
    for {
      older <- 0 until numUpdatePorts
      younger <- older + 1 until numUpdatePorts
    } {
      when(in.update(older).valid && in.update(younger).valid) {
        assert(
          in.update(older).bits.robIdx.isNotAfterSlot(in.update(younger).bits.robIdx),
          s"ordered RobSetFlagTracker update ports $older and $younger are out of ROB order"
        )
      }
    }
  }

  out.commitSetMask := VecInit((0 until width).map { bit =>
    val pendingNeedsFlush = pendingRobIdx(bit).needFlush(in.redirect)
    val pendingRetire = !in.redirect.valid && commitHit(pendingRobIdx(bit))
    val pendingCommits = pendingValid(bit) && pendingRetire
    val keepPending = pendingValid(bit) && !pendingNeedsFlush && !pendingRetire

    val ports = candidatesByFlag(bit)
    val valids = ports.map(i => commonUpdateValid(i) && in.update(i).bits.setMask(bit))
    val ptrs = ports.map(i => in.update(i).bits.robIdx)

    if (orderedUpdatePorts) {
      val updateWinner = selectFirstValid(valids.zip(ptrs))
      val next = selectOldest(Seq((keepPending, pendingRobIdx(bit)), updateWinner))
      pendingValid(bit) := next._1
      when(next._1) {
        pendingRobIdx(bit) := next._2
      }
    } else {
      val hasUpdate = ParallelORR(valids)
      val pick = oldestUpdateOH(ports, valids)
      val updatePtr = ParallelMux(pick, ptrs)

      // Decide the write enable in parallel with selection of the oldest writeback.
      val replacePending = ParallelORR(valids.zip(ptrs).map { case (valid, ptr) =>
        valid && !pendingRobIdx(bit).isBeforeSlot(ptr)
      })
      val takeUpdate = (!keepPending && hasUpdate) || replacePending
      pendingValid(bit) := keepPending || hasUpdate
      when(takeUpdate) {
        pendingRobIdx(bit) := updatePtr
      }
    }

    pendingCommits
  }).asUInt
}

object RobSetFlagTracker {
  class In(width: Int, numUpdatePorts: Int, numCommitPorts: Int)(implicit p: Parameters) extends XSBundle {
    // Speculative flag setters.
    val update = Input(Vec(numUpdatePorts, Valid(new RobSetFlagUpdateReq(width))))

    // Retired setter identities.
    val commit = Input(Vec(numCommitPorts, Valid(new RobPtr)))

    // Recovery boundary.
    val redirect = Input(Valid(new Redirect))
  }

  class Out(width: Int, numUpdatePorts: Int, numCommitPorts: Int)(implicit p: Parameters) extends XSBundle {
    // Architectural flag updates.
    val commitSetMask = Output(UInt(width.W))
  }

  /** A set-only flag update tagged with the inst robIdx that generated it. */
  class RobSetFlagUpdateReq(val flagWidth: Int)(implicit p: Parameters) extends XSBundle {
    val robIdx = new RobPtr
    val setMask = UInt(flagWidth.W)
  }
}
