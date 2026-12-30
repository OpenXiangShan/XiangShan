// Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2026 Institute of Computing Technology, Chinese Academy of Sciences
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

package xiangshan.frontend.bpu

import chisel3._
import chisel3.simulator.EphemeralSimulator._ // scalastyle:ignore
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import scala.util.Random
import top.DefaultConfig
import xiangshan.XSCoreParameters
import xiangshan.XSCoreParamsKey
import xiangshan.frontend.bpu.history.LocalHistory

class LocalHistoryTest extends AnyFlatSpec {
  implicit val config: Parameters = (new DefaultConfig).alterPartial {
    case XSCoreParamsKey => XSCoreParameters()
  }

  "LocalHistory" should "match full snapshots across overrides, wraps and backend redirects" in {
    simulate(new LocalHistory) { dut =>
      val io          = dut.io
      val random      = new Random(256)
      val ftqSize     = config(XSCoreParamsKey).frontendParameters.ftqParameters.FtqSize
      val window      = LocalHistory.window(ftqSize)
      val ways        = io.s2Update.positions.length
      val positions   = 1 << io.s2Update.prediction.cfiPosition.getWidth
      val cursorMask  = (1 << io.s3Checkpoint.cursor.getWidth) - 1
      val historyMask = (1L << 36) - 1
      case class Block(slot: Int, hits: Vector[Int], snapshot: Array[Long], cursor: Int)
      var history     = Array.fill(512)(0L)
      var cursor      = 0
      var live        = Vector.empty[Block]
      var previousS2  = false
      var sameSlot    = 0
      var s2Overrides = 0
      var s3Overrides = 0
      var redirects   = 0
      var wraps       = 0

      def idle(): Unit = {
        io.s2Fire.poke(false.B)
        io.s2Update.isOverride.poke(false.B)
        io.s3Update.isOverride.poke(false.B)
        io.redirect.valid.poke(false.B)
      }

      def check(slot: Int, cycle: Int): Unit = {
        io.s0StartPc.addr.poke(((slot << 5) | random.nextInt(32)).U)
        val got = io.s0History.peek().litValue
        assert(got == history(slot), s"cycle $cycle slot $slot expected ${history(slot)}, got $got")
      }

      idle()
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      for (cycle <- 0 until 100000) {
        // Force repeated writes, then roll back the full FTQ and pipeline window.
        val phase      = cycle % 4096
        val fill       = phase < 2 * window
        val deep       = phase == 2 * window
        val redirect   = deep || (!fill && live.nonEmpty && random.nextInt(24) == 0)
        val s3         = !fill && previousS2 && random.nextInt(6) == 0
        val fire       = !redirect && !s3 && (fill || random.nextInt(8) != 0)
        val overrideS2 = fire && random.nextInt(5) == 0
        val flush      = redirect && random.nextBoolean()
        val taken      = fill || random.nextBoolean()
        val cond       = fill || random.nextInt(3) != 0
        val pos        = random.nextInt(positions)
        val block = if (redirect) {
          redirects += 1
          val index = if (deep) 0 else random.nextInt(live.size)
          val saved = live(index)
          live = live.take(index)
          saved
        } else if (s3) {
          s3Overrides += 1
          live.last
        } else {
          val slot = if (previousS2 && (fill || random.nextBoolean())) live.last.slot else random.nextInt(512)
          val hits = Vector.fill(random.nextInt(ways + 1))(random.nextInt(positions))
          val next = Block(slot, hits, history.clone(), cursor)
          if (fire) {
            if (previousS2 && live.last.slot == slot) sameSlot += 1
            if (overrideS2) s2Overrides += 1
            live = (live :+ next).takeRight(window)
          }
          next
        }

        // A flushed younger S2 may still fire alongside either correction.
        val killed = (redirect || s3) && random.nextBoolean()
        io.s2Fire.poke((fire || killed).B)
        if (killed) {
          io.s2Update.startPc.addr.poke(((block.slot ^ 1) << 5).U)
          io.s2Update.prediction.taken.poke(true.B)
          io.s2Update.prediction.attribute.branchType.poke(1.U)
        }
        io.s2Update.isOverride.poke(overrideS2.B)
        io.s3Update.isOverride.poke(s3.B)
        io.redirect.valid.poke(redirect.B)
        if (redirect || s3 || fire) {
          if (redirect || s3) {
            history = block.snapshot.clone()
            cursor = block.cursor
          }
          if (redirect) {
            io.redirectCheckpoint.slot.poke(block.slot.U)
            io.redirectCheckpoint.cursor.poke(block.cursor.U)
            io.redirect.flushItself.poke(flush.B)
            io.redirect.taken.poke(taken.B)
            io.redirect.cfiPosition.poke(pos.U)
            io.redirect.attribute.branchType.poke((if (cond) 1 else 2).U)
            val unique = block.hits.distinct
            for (i <- 0 until ways) {
              io.redirect.meta.hitMask(i).poke((i < unique.size).B)
              io.redirect.meta.position(i).poke(unique.lift(i).getOrElse(0).U)
            }
          } else {
            val update = if (s3) io.s3Update else io.s2Update
            update.startPc.addr.poke((block.slot << 5).U)
            update.prediction.taken.poke(taken.B)
            update.prediction.cfiPosition.poke(pos.U)
            update.prediction.attribute.branchType.poke((if (cond) 1 else 2).U)
            if (fire) {
              for (i <- 0 until ways) {
                io.s2Update.condHitMask(i).poke((i < block.hits.size).B)
                io.s2Update.positions(i).poke(block.hits.lift(i).getOrElse(0).U)
              }
            }
          }

          // Replay one branch at a time. No version array or base eviction in this oracle.
          val prefix   = block.hits.distinct.sorted.filter(p => (!redirect && !taken) || p < pos)
          val current  = cond && (if (redirect) !flush else taken)
          val outcomes = prefix.map(_ => false) ++ Option.when(current)(taken)
          for (bit <- outcomes)
            history(block.slot) = ((history(block.slot) << 1) | (if (bit) 1L else 0L)) & historyMask
          if (outcomes.nonEmpty) {
            cursor = (cursor + 1) & cursorMask
            if (cursor == 0) wraps += 1
          }
        }

        check(block.slot, cycle)
        if (killed) check(block.slot ^ 1, cycle)
        check(random.nextInt(512), cycle)
        dut.clock.step()
        if (fire) {
          io.s3Checkpoint.slot.expect(block.slot.U)
          io.s3Checkpoint.cursor.expect(block.cursor.U)
        }
        previousS2 = fire
        if (deep || cycle == 99999) {
          idle()
          history.indices.foreach(check(_, cycle))
        }
      }
      info(s"100000 cycles, same-slot $sameSlot, S2 $s2Overrides, S3 $s3Overrides, redirects $redirects, wraps $wraps")
      assert(Seq(sameSlot, s2Overrides, s3Overrides, redirects, wraps).forall(_ > 0))
    }
  }
}
