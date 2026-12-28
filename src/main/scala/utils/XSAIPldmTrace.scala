/***************************************************************************************
* Copyright (c) 2024-2026 Beijing Institute of Open Source Chip (BOSC)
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

package utils

import chisel3._
import chisel3.util._
import chisel3.util.experimental.BoringUtils
import utility.{InstSeqNum, PldmTrace, TaggedTrace}

/** XSAI-side PldmTrace configuration and composite-table adapters. */
object XSAIPldmTrace {
  trait Adapter {
    def expand(tables: Set[String]): Set[String] = tables
    def start(): Unit = {}
  }

  private val adapters: Seq[Adapter] = Seq(LifetimeAdapter)

  def init(envInFPGA: Boolean): Unit = {
    sys.env.get("PLDM_TRACE_TABLES").map(_.trim).filter(_.nonEmpty).foreach { names =>
      require(envInFPGA, "PLDM_TRACE_TABLES requires --fpga-platform")
      val tables = names.split(",").map(_.trim).filter(_.nonEmpty).toSet
      require(tables.nonEmpty)
      val overrides = sys.env.get("PLDM_TRACE_DEPTHS").toSeq
        .flatMap(_.split(",")).map(_.trim).filter(_.nonEmpty).map { entry =>
          val pair = entry.split("=", 2)
          require(pair.length == 2, s"Expected Table=depth, got $entry")
          pair(0).trim -> pair(1).trim.toInt
        }
      require(overrides.toMap.size == overrides.size, "Duplicate trace depth overrides")
      val expanded = adapters.foldLeft(tables)((ts, a) => a.expand(ts))
      PldmTrace.init(expanded, sys.env.getOrElse("PLDM_TRACE_DEPTH", "1024").toInt, overrides.toMap)
    }
  }

  def start(): Unit = adapters.foreach(_.start())

  /** Adapts TaggedTrace (PerfCCT) lifecycle hooks into synthesizable PldmTrace streams. */
  private object LifetimeAdapter extends TaggedTrace.Backend with Adapter {
    private val raw = Set("PldmFetch", "PldmPosition", "PldmCommit")
    override def expand(tables: Set[String]): Set[String] =
      if (tables.contains("LifeTimeCommitTrace")) (tables - "LifeTimeCommitTrace") ++ raw else tables

    private def enabled: Boolean = raw.forall(PldmTrace.accepts)
    private val dedup = sys.env.getOrElse("PLDM_TRACE_DEDUP", "1") != "0"
    private val compact = sys.env.getOrElse("PLDM_TRACE_COMPACT", "1") != "0"
    private lazy val allowedStages: Set[Int] = {
      val stages = TaggedTrace.InstPos
      sys.env.getOrElse("PLDM_TRACE_STAGES", "all").trim match {
        case "all" => stages.values.iterator.map(_.id).toSet
        case "xsai-prof" => Set(stages.AtIssueQue.id, stages.AtFU.id)
        case spec =>
          spec.split(",", -1).iterator.map { item =>
            val token = item.trim
            val stage = stages.values.find(s => s.toString == token || s.id.toString == token)
            require(stage.isDefined, s"Unknown or empty PLDM_TRACE_STAGES entry '$token' in '$spec'. " +
              s"Expected all, xsai-prof or comma-separated stage names/IDs: ${stages.values.mkString(", ")}")
            stage.get.id
          }.toSet
      }
    }
    private var cpuClock: Option[UInt] = None

    /** Use a common timebase even for counters inside conditional or gated logic. */
    override def start(): Unit = {
      if (enabled) {
        val tick = RegInit(1.U(48.W))
        tick := tick + 1.U
        cpuClock = Some(tick)
        TaggedTrace.setBackend(Some(this))
      }
    }

    private def cpuTime: UInt = BoringUtils.bore(cpuClock.get)

    override def createInstMetaAtFetch(
      order_id: UInt, pc: UInt, code: UInt, en: Bool, clock: Clock, reset: Reset
    ): UInt = {
      val now = cpuTime
      require(order_id.getWidth <= 8 && pc.getWidth <= 64 && code.getWidth <= 32)
      val fields = Wire(new Bundle {
        val rank = UInt(8.W)
        val address = UInt((if (compact) 56 else 64).W)
        val codeBits = UInt(32.W)
      })
      fields.rank := order_id
      fields.address := (if (compact) pc.pad(56)(55, 0) else pc)
      fields.codeBits := code
      withClockAndReset(clock, reset) {
        PldmTrace.record("PldmFetch", "Fetch", fields, when.cond && en && !reset.asBool, now,
          stampBits = if (compact) 32 else 48)
      }
      Cat(now, fields.rank)
    }

    override def updateInstPos(seq: InstSeqNum, pos: UInt, en: Bool, clock: Clock, reset: Reset): Unit = {
      // Early-return before any val binding so Chisel's naming plugin never leaks a prefix on non-local return.
      if (pos.litOption.exists(v => !allowedStages.contains(v.toInt))) return
      val capture = if (pos.litOption.isDefined) en
                    else en && allowedStages.toSeq.sorted.map(s => pos === s.U).reduce(_ || _)
      if (compact) {
        // 64-bit compact record: 32b stamp + 16b fetch_stamp[15:0] + 5b rank + 7b uop + 4b stage = 64b.
        // fetchLo is constant across stalls, preserving per-bank adjacent deduplication.
        val fields = Wire(new Bundle {
          val fetchLo = UInt(16.W)
          val rank = UInt(5.W)
          val uop = UInt(7.W)
          val stage = UInt(4.W)
        })
        fields.fetchLo := seq.seqNum(23, 8)
        fields.rank := seq.seqNum(4, 0)
        fields.uop := seq.uopIdx(6, 0)
        fields.stage := pos.pad(4)(3, 0)
        withClockAndReset(clock, reset) {
          PldmTrace.record("PldmPosition", "Position", fields,
            when.cond && capture && !reset.asBool && seq.seqNum.orR, cpuTime, firstOnly = dedup, stampBits = 32)
        }
      } else {
        val fields = Wire(new Bundle {
          val sn = UInt(56.W)
          val uop = UInt(8.W)
          val stage = UInt(8.W)
        })
        fields.sn := seq.seqNum
        fields.uop := seq.uopIdx
        fields.stage := pos
        withClockAndReset(clock, reset) {
          PldmTrace.record("PldmPosition", "Position", fields,
            when.cond && capture && !reset.asBool && fields.sn.orR, cpuTime, firstOnly = dedup)
        }
      }
    }

    override def commitInstMeta(order_id: UInt, sn: UInt, block_size: UInt, en: Bool, clock: Clock, reset: Reset): Unit = {
      require(sn.getWidth <= 56 && block_size.getWidth <= 16)
      val valid = when.cond && en && !reset.asBool && sn.orR
      if (compact) {
        val fields = Wire(new Bundle {
          val fetchLo = UInt(16.W)
          val rank = UInt(8.W)
          val instCount = UInt(8.W)
        })
        fields.fetchLo := sn.pad(24)(23, 8)
        fields.rank := sn.pad(8)(7, 0)
        fields.instCount := block_size.pad(8)(7, 0)
        withClockAndReset(clock, reset) {
          PldmTrace.record("PldmCommit", "Commit", fields, valid, cpuTime, stampBits = 32)
        }
      } else {
        val fields = Wire(new Bundle {
          val snFirst = UInt(56.W)
          val instCount = UInt(16.W)
        })
        fields.snFirst := sn
        fields.instCount := block_size
        withClockAndReset(clock, reset) {
          PldmTrace.record("PldmCommit", "Commit", fields, valid, cpuTime)
        }
      }
    }
  }
}
