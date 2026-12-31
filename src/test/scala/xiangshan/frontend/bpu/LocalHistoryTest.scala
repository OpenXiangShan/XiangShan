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
import chisel3.util._
import chisel3.simulator.EphemeralSimulator._ // scalastyle:ignore
import _root_.circt.stage.ChiselStage
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import scala.util.Random
import top.DefaultConfig
import utility.LogUtilsOptions
import utility.LogUtilsOptionsKey
import utility.PerfCounterOptions
import utility.PerfCounterOptionsKey
import utility.XSPerfLevel
import xiangshan.XSCoreParameters
import xiangshan.XSCoreParamsKey
import xiangshan.frontend.bpu.history._
import xiangshan.frontend.bpu.sc.ScParameters
import xiangshan.frontend.ftq.FtqPtr
import xiangshan.frontend.ftq.LocalCommitTracker

class HistoryHarness(implicit p: Parameters) extends BpuModule {
  val io = IO(new Bundle {
    val u = Input(new ScHistoryUpdate)
    val c = Flipped(Valid(new FtqPtr))
    val retired = Input(new LocalCommit)
    val slot = Input(UInt(9.W))
    val restore = Input(new CshSnapshot)
    val snapshot = Output(new CshSnapshot)
    val local = Output(UInt(36.W))
    val csh = Output(UInt(48.W))
  })
  val local = Module(new LocalHistory)
  val csh = Module(new CallStackHistory)
  local.io.commit := io.c
  local.io.retired := io.retired
  local.io.s0Slot := io.slot
  local.io.update := io.u
  csh.io.commit := io.c
  csh.io.update := io.u
  csh.io.redirectSnapshot := io.restore
  io.snapshot := csh.io.s3Snapshot
  io.local := local.io.s0History
  io.csh := csh.io.s0History
}

class LocalHistoryTest extends AnyFlatSpec {
  private def config(sc: ScParameters): Parameters = {
    val core = XSCoreParameters()
    val fe = core.frontendParameters
    val bpu = fe.bpuParameters.copy(scParameters = sc)
    val configured = core.copy(frontendParameters = fe.copy(bpuParameters = bpu))
    (new DefaultConfig).alterPartial {
      case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
      case LogUtilsOptionsKey => LogUtilsOptions(false, false, false, false)
      case XSCoreParamsKey => configured
    }
  }

  "Bpu" should "elaborate all SC history and chooser configurations" in {
    // SramProto shares definitions across instances within one Chisel circuit.
    class Matrix extends Module {
      for {
        csh <- Seq(true, false)
        local <- Seq(true, false)
        depth <- (if (local) Seq(8, 0) else Seq(0))
        chooser <- Seq(true, false)
      } {
        implicit val settings: Parameters = config(ScParameters(CshEnable = csh, LocalEnable = local,
          LocalForwardEntries = depth, OverrideChooserEnable = chooser))
        val dut = Module(new Bpu)
        dut.io.ctrl := DontCare
        dut.io.resetVector := DontCare
        dut.io.fromFtq := DontCare
        dut.io.toFtq.meta.ready := true.B
        dut.io.toFtq.prediction.ready := true.B
        dut.io.topdownOverride := DontCare
        require(dut.io.toFtq.meta.bits.redirectMeta.head.csh.map(_.getWidth) == Option.when(csh)(51))
        require(dut.io.fromFtq.commit.bits.local.isDefined == local)
      }
    }
    assert(ChiselStage.emitCHIRRTL(new Matrix).nonEmpty)
  }

  "Local commit tracking" should "merge multiple resolves and discard wrong-path outcomes even after wrap" in {
    implicit val p: Parameters = config(ScParameters())
    simulate(new LocalCommitTracker) { dut =>
      val io = dut.io
      io.head.flag.poke(true.B)
      io.head.value.poke(0.U)
      io.allocate.bits.flag.poke(true.B)
      io.allocate.bits.value.poke(0.U)
      io.allocate.valid.poke(true.B)
      io.redirect.valid.poke(false.B)
      io.resolve.foreach(_.valid.poke(false.B))
      dut.reset.poke(true.B)
      dut.clock.step()
      dut.reset.poke(false.B)
      dut.clock.step()
      io.allocate.valid.poke(false.B)
      def resolve(port: Int, offset: Int, taken: Boolean): Unit = {
        val b = io.resolve(port)
        b.valid.poke(true.B)
        b.bits.ftqIdx.value.poke(0.U)
        b.bits.ftqIdx.flag.poke(true.B)
        b.bits.ftqOffset.poke(offset.U)
        b.bits.attribute.branchType.poke(1.U)
        b.bits.taken.poke(taken.B)
      }
      def check(shift: Int, taken: Boolean): Unit = {
        assert(io.shift.peek().litValue == shift)
        assert(io.taken.peek().litToBoolean == taken)
        dut.clock.step()
      }
      resolve(0, 9, true)
      resolve(1, 2, false)
      check(2, true)
      val r = io.redirect
      r.valid.poke(true.B)
      r.bits.ftqIdx.value.poke(0.U)
      r.bits.ftqIdx.flag.poke(true.B)
      r.bits.ftqOffset.poke(6.U)
      r.bits.attribute.branchType.poke(1.U)
      r.bits.taken.poke(false.B)
      r.bits.level.poke(false.B)
      check(2, false)
      r.valid.poke(false.B)
      resolve(1, 4, false)
      check(3, false)
      check(3, false)
      io.resolve.foreach(_.valid.poke(false.B))
      r.valid.poke(true.B)
      r.bits.level.poke(true.B)
      r.bits.ftqOffset.poke(4.U)
      check(1, false)
      r.bits.ftqIdx.flag.poke(false.B)
      r.bits.ftqIdx.value.poke(63.U)
      check(1, false)
      r.valid.poke(false.B)
      io.allocate.valid.poke(true.B)
      resolve(0, 2, true)
      check(0, false)
      io.allocate.valid.poke(false.B)
      check(0, false)
      check(1, true)
    }
  }

  "SC histories" should "match full stack snapshots and a commit plus eight-version Local over 100000 cycles" in {
    implicit val p: Parameters = config(ScParameters())
    simulate(new HistoryHarness) { dut =>
      val io = dut.io
      val rng = new Random(256)
      val size = p(XSCoreParamsKey).frontendParameters.ftqParameters.FtqSize
      val mask48 = (1L << 48) - 1
      val mask36 = (1L << 36) - 1
      case class Stack(frames: Vector[Long], top: Int) {
        def active: Long = frames(top)
      }
      case class Block(id: Int, slot: Int, before: Stack, shift: Int, taken: Boolean)
      case class Version(id: Int, slot: Int, value: Long)
      var stack = Stack(Vector.fill(8)(0L), 0)
      var live = Vector.empty[Block]
      var versions = Vector.empty[Version]
      val base = Array.fill(512)(0L)
      def lookup(slot: Int): Long = versions.reverseIterator.find(_.slot == slot).map(_.value).getOrElse(base(slot))
      def ptr(port: FtqPtr, id: Int): Unit = {
        port.flag.poke((id / size % 2 != 0).B)
        port.value.poke((id % size).U)
      }

      var head = 0
      var previousS2 = false
      var corrections = 0
      var preserved = 0
      var simultaneous = 0
      var replacements = 0
      var deep = 0
      var wrap = 0
      io.u.valid.poke(false.B)
      io.c.valid.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      for (cycle <- 0 until 100000) {
        // Fill a complete FTQ, wrap the stack repeatedly and redirect to its oldest entry.
        val full = cycle == size
        val fill = cycle < size
        val redirect = full || (!fill && live.nonEmpty && rng.nextInt(20) == 0)
        val s3 = !fill && !redirect && previousS2 && rng.nextInt(6) == 0
        val fire = fill || (!redirect && !s3 && live.size < size && rng.nextInt(8) != 0)
        val update = fire || redirect || s3
        val index = if (full) 0 else if (redirect) rng.nextInt(live.size) else if (s3) live.size - 1 else live.size
        val id = head + index
        val slot = if (index < live.size) live(index).slot
        else if (fill || rng.nextBoolean()) 7 else rng.nextInt(512)
        val before = if (index < live.size) live(index).before else stack
        val retire = !fill && index > 0 && (live.size == size || rng.nextBoolean())
        val old = live.headOption.getOrElse(Block(head, 0, stack, 0, false))
        val action = if (fill) (if (cycle % 24 < 12) 1 else 2) else rng.nextInt(8)
        val push = action == 1 || action == 3
        val pop = action == 2 || action == 3
        val jump = push || pop || action == 4
        val conditional = !jump && action != 0
        val earlier = if (fill) 1 else rng.nextInt(5)
        val taken = jump || (conditional && (!redirect || rng.nextBoolean()))
        val shift = earlier + (if (conditional) 1 else 0)
        val readSlot = if (retire && cycle % 5 == 0) old.slot
        else if (cycle % 3 == 0 && versions.nonEmpty) versions(rng.nextInt(versions.size)).slot else slot

        io.u.valid.poke(update.B)
        io.u.redirect.poke(redirect.B)
        io.u.overrideS3.poke(s3.B)
        ptr(io.u.ptr, id)
        io.u.slot.poke(slot.U)
        io.u.earlier.poke(earlier.U)
        io.u.conditional.poke(conditional.B)
        io.u.taken.poke(taken.B)
        io.u.jump.poke(jump.B)
        io.u.push.poke(push.B)
        io.u.pop.poke(pop.B)
        io.restore.active.poke(before.active.U)
        io.restore.top.poke(before.top.U)
        ptr(io.c.bits, head)
        io.c.valid.poke(retire.B)
        io.retired.slot.poke(old.slot.U)
        io.retired.shift.poke(old.shift.U)
        io.retired.taken.poke(old.taken.B)
        io.slot.poke(readSlot.U)

        if (previousS2) {
          assert(io.snapshot.top.peek().litValue == live.last.before.top)
          assert(io.snapshot.active.peek().litValue == live.last.before.active)
        }
        if (retire) {
          base(old.slot) = ((base(old.slot) << old.shift) | (if (old.taken) 1L else 0L)) & mask36
          versions = versions.filterNot(_.id == head)
          head += 1
          if (update) simultaneous += 1
        }
        if (update) {
          if (s3) corrections += 1
          if (redirect && live.size - index > size / 2) deep += 1
          live = live.take(index)
          versions = versions.filter(_.id < id)
          if (redirect && versions.nonEmpty) preserved += 1
          if (shift > 0) {
            val v = ((lookup(slot) << shift) | (if (conditional && taken) 1L else 0L)) & mask36
            if (versions.size == 8) replacements += 1
            versions = (versions :+ Version(id, slot, v)).takeRight(8)
          }
          val bits = shift + (if (jump) 1 else 0)
          val outgoing = ((before.active << bits) | (if (taken) 1L else 0L)) & mask48
          val top = (before.top + (if (push) 1 else 0) - (if (pop) 1 else 0)) & 7
          if ((top - before.top).abs == 7) wrap += 1
          val frames = before.frames.updated(before.top, outgoing)
          stack = Stack(if (push) frames.updated(top, 0L) else frames, top)
          live :+= Block(id, slot, before, shift, conditional && taken)
        }
        if (retire) live = live.tail
        assert(io.csh.peek().litValue == stack.active, s"CSH cycle $cycle id $id")
        assert(io.local.peek().litValue == lookup(readSlot), s"Local cycle $cycle id $id slot $readSlot")
        dut.clock.step()
        previousS2 = fire
      }
      assert(Seq(corrections, preserved, simultaneous, replacements, deep, wrap, head / size).forall(_ > 0))
    }
  }
}
