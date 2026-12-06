// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.ftq

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import utility.{LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{DebugOptionsKey, XSCoreParamsKey, XSTileKey}
import xiangshan.frontend.bpu.BranchAttribute

/** Characterize the existing production queue; no predictor or queue model is substituted. */
class ResolveQueueTrainingBoundaryHarness(implicit p: Parameters) extends FtqModule {
  val io = IO(new Bundle {
    val resolveValid = Input(Bool())
    val resolvePtr = Input(UInt(FtqPtr.width.W))
    val resolveOffset = Input(UInt(FetchBlockInstOffsetWidth.W))
    val mispredict = Input(Bool())
    val redirect = Input(Bool())
    val redirectPtr = Input(UInt(FtqPtr.width.W))
    val ready = Input(Bool())
    val trainValid = Output(Bool())
    val trainPtr = Output(UInt(FtqPtr.width.W))
    val trainBranchCount = Output(UInt(4.W))
    val trainPosition = Output(UInt(CfiPositionWidth.W))
    val trainMispredict = Output(Bool())
  })
  private val queue = Module(new ResolveQueue)
  queue.io.backendResolve := 0.U.asTypeOf(queue.io.backendResolve)
  queue.io.ifuResolve := 0.U.asTypeOf(queue.io.ifuResolve)
  queue.io.bpuEnqueue := false.B
  queue.io.bpuEnqueuePtr := 0.U.asTypeOf(queue.io.bpuEnqueuePtr)
  queue.io.backendRedirect := io.redirect
  queue.io.backendRedirectPtr.flag := false.B
  queue.io.backendRedirectPtr.value := io.redirectPtr
  queue.io.bpuTrain.ready := io.ready
  private val branch = queue.io.backendResolve.head
  branch.valid := io.resolveValid
  branch.bits.ftqIdx.flag := false.B
  branch.bits.ftqIdx.value := io.resolvePtr
  branch.bits.ftqOffset := io.resolveOffset
  // Real trace example: root at 0x282158, suffix at 0x282174.
  branch.bits.pc.addr := (0x282152 / 2).U
  branch.bits.target.addr := (0x1000 / 2).U
  branch.bits.taken := true.B
  branch.bits.mispredict := io.mispredict
  branch.bits.attribute.branchType := BranchAttribute.BranchType.Conditional
  branch.bits.debug_isRVC.foreach(_ := true.B)
  io.trainValid := queue.io.bpuTrain.valid
  io.trainPtr := queue.io.bpuTrain.bits.ftqIdx.value
  io.trainBranchCount := chisel3.util.PopCount(queue.io.bpuTrain.bits.branches.map(_.valid))
  io.trainPosition := queue.io.bpuTrain.bits.branches.head.bits.cfiPosition
  io.trainMispredict := queue.io.bpuTrain.bits.branches.head.bits.mispredict
}

class ResolveQueueTrainingBoundaryTest extends AnyFlatSpec {
  private val defaults = new DefaultConfig
  private implicit val params: Parameters = defaults.alterPartial {
    case XSCoreParamsKey => defaults(XSTileKey).head
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
    )
    case DebugOptionsKey => defaults(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
  }

  behavior of "production ResolveQueue training boundary"

  // These are characterization assertions for the current implementation. A future
  // boundary fix must deliberately replace the suffix expectations with rejection.
  for (resolveDelay <- Seq(0, 1, 4, 9)) {
    it should s"expose a later same-FTQ suffix when resolve is delayed $resolveDelay cycles after redirect" in {
      simulate(new ResolveQueueTrainingBoundaryHarness) { dut =>
        dut.io.resolveValid.poke(false.B)
        dut.io.resolvePtr.poke(5.U)
        dut.io.resolveOffset.poke(3.U)
        dut.io.mispredict.poke(false.B)
        dut.io.redirect.poke(false.B)
        dut.io.redirectPtr.poke(5.U)
        dut.io.ready.poke(true.B)
        dut.reset.poke(true.B)
        dut.clock.step(4)
        dut.reset.poke(false.B)

        dut.io.resolveValid.poke(true.B)
        dut.io.mispredict.poke(true.B)
        dut.clock.step()
        dut.io.resolveValid.poke(false.B)
        dut.io.trainValid.expect(true.B)
        dut.io.trainPosition.expect(12.U)
        dut.io.trainMispredict.expect(true.B)
        dut.clock.step() // Root batch is accepted before the redirect.
        dut.io.trainValid.expect(false.B)

        dut.io.redirect.poke(true.B)
        if (resolveDelay > 0) {
          dut.clock.step()
          dut.io.redirect.poke(false.B)
          if (resolveDelay > 1) dut.clock.step(resolveDelay - 1)
        }
        dut.io.resolveValid.poke(true.B)
        dut.io.resolveOffset.poke(17.U)
        dut.io.mispredict.poke(false.B)
        dut.clock.step()
        dut.io.redirect.poke(false.B)
        dut.io.resolveValid.poke(false.B)
        dut.io.trainValid.expect(true.B)
        dut.io.trainPtr.expect(5.U)
        dut.io.trainBranchCount.expect(1.U)
        dut.io.trainPosition.expect(26.U)
        dut.io.trainMispredict.expect(false.B)
        dut.clock.step()
        dut.io.trainValid.expect(false.B)
      }
    }
  }

  it should "flush an entry from a younger FTQ while preserving the redirect block" in {
    simulate(new ResolveQueueTrainingBoundaryHarness) { dut =>
      dut.io.resolveValid.poke(false.B)
      dut.io.resolvePtr.poke(6.U)
      dut.io.resolveOffset.poke(17.U)
      dut.io.mispredict.poke(false.B)
      dut.io.redirect.poke(false.B)
      dut.io.redirectPtr.poke(5.U)
      dut.io.ready.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(4)
      dut.reset.poke(false.B)
      dut.io.resolveValid.poke(true.B)
      dut.clock.step()
      dut.io.resolveValid.poke(false.B)
      dut.io.trainValid.expect(true.B)
      dut.io.redirect.poke(true.B)
      dut.clock.step()
      dut.io.redirect.poke(false.B)
      dut.io.trainValid.expect(false.B)
      dut.clock.step(5)
      dut.io.trainValid.expect(false.B)
    }
  }
}
