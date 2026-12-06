// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.ftq

import chisel3._
import chisel3.util._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.ScStateTraceConfig
import utility.{LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, SignExt, XSPerfLevel}
import xiangshan.{DebugOptionsKey, Redirect, RedirectLevel, XSCoreParamsKey, XSTileKey}
import xiangshan.backend.ctrlblock.{LoadReplayRedirectPc, RedirectGenerator}
import xiangshan.backend.CtrlToFtqIO
import xiangshan.frontend.GuardedPcInit
import xiangshan.frontend.bpu.HalfAlignHelper

/** CtrlBlock's synchronous PC lookup and replay registers feed the production
  * PC builder, redirect arbiter, frontend PC helpers and training buffer.
  */
class ScLoadReplayPcHarness(useReceiver: Boolean = false)(implicit p: Parameters)
  extends FtqModule with HalfAlignHelper with BackendRedirectReceiver {
  val io = IO(new Bundle {
    val replayValid = Input(Bool())
    val blockStart = Input(UInt(GuardedVAddrBits.W))
    val offset = Input(UInt(FetchBlockInstOffsetWidth.W))
    val compressed = Input(Bool())
    val flushSelf = Input(Bool())
    val trainValid = Input(Bool())
    val trainMask = Input(UInt(ResolveEntryBranchNumber.W))
    val positions = Input(Vec(ResolveEntryBranchNumber, UInt(CfiPositionWidth.W)))
    val ready = Input(Bool())
    val candidatePc = Output(UInt(GuardedVAddrBits.W))
    val candidateTarget = Output(UInt(GuardedVAddrBits.W))
    val candidateRoot = Output(UInt(VAddrBits.W))
    val redirectValid = Output(Bool())
    val redirectRoot = Output(UInt(VAddrBits.W))
    val redirectPosition = Output(UInt(CfiPositionWidth.W))
    val outValid = Output(Bool())
    val outMask = Output(UInt(ResolveEntryBranchNumber.W))
  })
  private val raw = Wire(new Redirect)
  raw := 0.U.asTypeOf(raw)
  raw.ftqIdx := FtqPtr(false.B, 5.U)
  raw.ftqOffset := io.offset
  raw.isRVC := io.compressed
  raw.level := Mux(io.flushSelf, RedirectLevel.flush, RedirectLevel.flushAfter)
  raw.isFromLoad := true.B
  raw.robIdx.value := 3.U
  private val replay = Wire(Valid(new Redirect))
  replay.valid := RegNext(io.replayValid, false.B)
  replay.bits := RegEnable(raw, io.replayValid)
  private val pcRead = RegEnable(io.blockStart, io.replayValid)
  private val targetOffset = RegEnable(Mux(raw.flushItself(),
    SignExt(raw.getPcOffset(), GuardedVAddrBits), raw.getNextPcOffset()), io.replayValid)
  private val (replayPc, replayTarget) = LoadReplayRedirectPc(pcRead, targetOffset)
  replay.bits.pc := replayPc
  replay.bits.target := replayTarget
  io.candidatePc := replay.bits.pc
  io.candidateTarget := replay.bits.target
  io.candidateRoot := getRealCfiPcFromOffset(GuardedPcInit(replay.bits.pc).unGuard,
    replay.bits.ftqOffset, replay.bits.isRVC)

  private val arbiter = Module(new RedirectGenerator)
  arbiter.io.hartId := 0.U
  arbiter.io.oldestExuRedirect := 0.U.asTypeOf(arbiter.io.oldestExuRedirect)
  arbiter.io.robFlush := 0.U.asTypeOf(arbiter.io.robFlush)
  arbiter.io.loadReplay := replay
  private val redirect = if (useReceiver) {
    val fromBackend = Wire(new CtrlToFtqIO)
    fromBackend := 0.U.asTypeOf(fromBackend)
    fromBackend.redirect := arbiter.io.stage2Redirect
    receiveBackendRedirect(fromBackend)._2
  } else arbiter.io.stage2Redirect
  io.redirectValid := redirect.valid
  io.redirectRoot := getRealCfiPcFromOffset(GuardedPcInit(redirect.bits.pc).unGuard,
    redirect.bits.ftqOffset, redirect.bits.isRVC)
  io.redirectPosition := getAlignedPosition(GuardedPcInit(redirect.bits.pc), redirect.bits.ftqOffset)._1

  private val buffer = Module(new FtqTrainingBuffer(true))
  buffer.io.redirect.valid := redirect.valid
  buffer.io.redirect.bits.ftqIdx := redirect.bits.ftqIdx
  buffer.io.redirect.bits.position := io.redirectPosition
  buffer.io.redirect.bits.flushSelf := redirect.bits.flushItself()
  buffer.io.reuse := 0.U.asTypeOf(buffer.io.reuse)
  buffer.io.in.valid := io.trainValid
  buffer.io.in.bits := 0.U.asTypeOf(buffer.io.in.bits)
  buffer.io.in.bits.ftqIdx := FtqPtr(false.B, 5.U)
  buffer.io.in.bits.train.branches.zipWithIndex.foreach { case (branch, lane) =>
    branch.valid := io.trainMask(lane)
    branch.bits.cfiPosition := io.positions(lane)
  }
  buffer.io.out.ready := io.ready
  io.outValid := buffer.io.out.valid
  io.outMask := VecInit(buffer.io.out.bits.branches.map(_.valid)).asUInt
}

class ScLoadReplayPcTest extends AnyFlatSpec {
  private val defaults = new ScStateTraceConfig
  private implicit val params: Parameters = defaults.alterPartial {
    case XSCoreParamsKey => defaults(XSTileKey).head
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0)
    case DebugOptionsKey => defaults(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
  }

  private def idle(dut: ScLoadReplayPcHarness): Unit = {
    dut.io.replayValid.poke(false.B); dut.io.blockStart.poke(0x205fd4.U)
    dut.io.offset.poke(21.U); dut.io.compressed.poke(true.B); dut.io.flushSelf.poke(true.B)
    dut.io.trainValid.poke(false.B); dut.io.trainMask.poke(0.U); dut.io.ready.poke(false.B)
    dut.io.positions.foreach(_.poke(0.U))
  }

  behavior of "load replay frontend PC contract"

  it should "retain the committed branch before a replay crossing the 32 byte boundary" in {
    simulate(new ScLoadReplayPcHarness) { dut =>
      idle(dut); dut.reset.poke(true.B); dut.clock.step(4); dut.reset.poke(false.B)
      dut.io.replayValid.poke(true.B); dut.clock.step(); dut.io.replayValid.poke(false.B)
      dut.clock.step(); dut.io.redirectValid.expect(true.B)
      dut.io.redirectRoot.expect(0x205ffe.U)
      dut.io.redirectPosition.expect(31.U)
      // 0x205ffc is at position30; the replayed compressed load is at31.
      dut.io.trainValid.poke(true.B); dut.io.trainMask.poke(7.U)
      for ((position, lane) <- Seq(29, 30, 31).zipWithIndex) dut.io.positions(lane).poke(position.U)
      dut.clock.step(); dut.io.trainValid.poke(false.B)
      dut.io.outValid.expect(true.B); dut.io.outMask.expect(3.U)
      dut.clock.step(4); dut.io.outValid.expect(true.B); dut.io.outMask.expect(3.U)
      dut.io.ready.poke(true.B); dut.clock.step(); dut.io.outValid.expect(false.B)
    }
  }

  it should "preserve the replay target while reconstructing RVC and RVI roots for either flush level" in {
    simulate(new ScLoadReplayPcHarness) { dut =>
      idle(dut); dut.reset.poke(true.B); dut.clock.step(4); dut.reset.poke(false.B)
      var cases = 0
      for (halfword <- 0 until 16; offset <- 0 until 32 - halfword;
           compressed <- Seq(false, true); flushSelf <- Seq(false, true)) {
        val start = BigInt(0x200000) + halfword * 2
        val end = start + offset * 2
        val actual = end - (if (compressed) 0 else 2)
        val target = if (flushSelf) actual else end + 2
        dut.io.blockStart.poke(start.U); dut.io.offset.poke(offset.U)
        dut.io.compressed.poke(compressed.B); dut.io.flushSelf.poke(flushSelf.B)
        dut.io.replayValid.poke(true.B); dut.clock.step()
        dut.io.candidatePc.expect(start.U)
        dut.io.candidateTarget.expect(target.U)
        dut.io.candidateRoot.expect(actual.U)
        cases += 1
      }
      assert(cases == 1568)
    }
  }

  it should "retain the branch through the production frontend receiver without an advance index" in {
    simulate(new ScLoadReplayPcHarness(useReceiver = true)) { dut =>
      idle(dut); dut.reset.poke(true.B); dut.clock.step(4); dut.reset.poke(false.B)
      dut.io.replayValid.poke(true.B); dut.clock.step(); dut.io.replayValid.poke(false.B)
      dut.clock.step(); dut.io.redirectValid.expect(false.B)
      dut.clock.step(); dut.io.redirectValid.expect(true.B)
      dut.io.redirectRoot.expect(0x205ffe.U); dut.io.redirectPosition.expect(31.U)
      dut.io.trainValid.poke(true.B); dut.io.trainMask.poke(1.U); dut.io.positions(0).poke(30.U)
      dut.clock.step(); dut.io.trainValid.poke(false.B)
      dut.io.outValid.expect(true.B); dut.io.outMask.expect(1.U)
    }
  }
}
