// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
// SPDX-License-Identifier: MulanPSL-2.0

package xiangshan.frontend.bpu

import chisel3._
import chisel3.simulator.EphemeralSimulator._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import utility.{LogUtilsOptions, LogUtilsOptionsKey, PerfCounterOptions, PerfCounterOptionsKey, XSPerfLevel}
import xiangshan.{BRUOpType, DebugOptionsKey, XSCoreParamsKey, XSModule, XSTileKey}
import xiangshan.backend.fu.FuConfig
import xiangshan.backend.fu.wrapper.BranchUnit
import xiangshan.frontend.GuardedPcInit

/** Exercise both metadata paths using the production FU and PC reconstruction. */
class ScBranchRedirectIdentityHarness(implicit p: Parameters) extends XSModule with HalfAlignHelper {
  val io = IO(new Bundle {
    val valid = Input(Bool())
    val compressed = Input(Bool())
    val offset = Input(UInt(FetchBlockInstOffsetWidth.W))
    val redirectValid = Output(Bool())
    val redirectCompressed = Output(Bool())
    val resolveCompressed = Output(Bool())
    val redirectPc = Output(UInt(VAddrBits.W))
    val resolvePc = Output(UInt(VAddrBits.W))
    val redirectPosition = Output(UInt(CfiPositionWidth.W))
    val resolvePosition = Output(UInt(CfiPositionWidth.W))
  })
  private val branch = Module(new BranchUnit(FuConfig.BrhCfg))
  branch.io.flush := 0.U.asTypeOf(branch.io.flush)
  branch.io.in.valid := io.valid
  branch.io.in.bits := 0.U.asTypeOf(branch.io.in.bits)
  branch.io.out.ready := true.B
  branch.io.in.bits.ctrl.fuOpType := BRUOpType.beq
  branch.io.in.bits.ctrl.isRVC.get := io.compressed
  branch.io.in.bits.ctrl.ftqIdx.get.value := 5.U
  branch.io.in.bits.ctrl.ftqOffset.get := io.offset
  branch.io.in.bits.ctrl.predictInfo.get.predTaken := false.B
  branch.io.in.bits.data.pc.get := 0x282152.U
  branch.io.in.bits.data.imm := 8.U
  branch.io.in.bits.data.nextPcOffset.get := 4.U
  branch.io.instrAddrTransType.get := 0.U.asTypeOf(branch.io.instrAddrTransType.get)
  branch.io.instrAddrTransType.get.bare := true.B
  private val redirect = branch.io.out.bits.res.redirect.get
  private val resolve = branch.io.toFrontendBJUResolve.get
  io.redirectValid := redirect.valid
  io.redirectCompressed := redirect.bits.isRVC
  io.resolveCompressed := resolve.bits.debug_isRVC.get
  io.redirectPc := getRealCfiPcFromOffset(
    GuardedPcInit(redirect.bits.pc).unGuard, redirect.bits.ftqOffset, redirect.bits.isRVC)
  io.resolvePc := getRealCfiPcFromOffset(resolve.bits.pc, resolve.bits.ftqOffset, resolve.bits.debug_isRVC.get)
  io.redirectPosition := getAlignedPosition(GuardedPcInit(redirect.bits.pc), redirect.bits.ftqOffset)._1
  io.resolvePosition := getAlignedPosition(resolve.bits.pc, resolve.bits.ftqOffset)._1
}

class ScBranchRedirectIdentityTest extends AnyFlatSpec {
  private val defaults = new DefaultConfig
  private implicit val params: Parameters = defaults.alterPartial {
    case XSCoreParamsKey => defaults(XSTileKey).head
    case LogUtilsOptionsKey => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(
      enablePerfPrint = false, enablePerfDB = false, perfLevel = XSPerfLevel.NORMAL, perfDBHartID = 0
    )
    case DebugOptionsKey => defaults(DebugOptionsKey).copy(EnablePerfDebug = false, EnableChiselDB = false)
  }

  behavior of "production conditional-branch redirect identity"

  it should "propagate the compressed bit and reconstruct the same PC and aligned position on both paths" in {
    simulate(new ScBranchRedirectIdentityHarness) { dut =>
      dut.io.valid.poke(false.B); dut.io.compressed.poke(false.B); dut.io.offset.poke(3.U)
      dut.reset.poke(true.B); dut.clock.step(4); dut.reset.poke(false.B)
      for (compressed <- Seq(false, true); offset <- Seq(3, 17)) {
        dut.io.compressed.poke(compressed.B); dut.io.offset.poke(offset.U); dut.io.valid.poke(true.B)
        dut.io.redirectValid.expect(true.B) // BEQ 0,0 is taken against a not-taken prediction.
        dut.io.resolveCompressed.expect(compressed.B)
        dut.io.redirectCompressed.expect(compressed.B)
        val endPc = 0x282152 + offset * 2
        dut.io.resolvePc.expect((endPc - (if (compressed) 0 else 2)).U)
        dut.io.redirectPc.expect((endPc - (if (compressed) 0 else 2)).U)
        dut.io.redirectPosition.expect((9 + offset).U)
        dut.io.resolvePosition.expect((9 + offset).U)
        dut.clock.step()
      }
    }
  }
}
