// Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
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
import chisel3.simulator.HasSimulator
import chisel3.simulator.scalatest.ChiselSim
import chisel3.util.RegEnable
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import svsim.verilator.Backend.CompilationSettings
import top.MinimalConfig
import utility.LogUtilsOptions
import utility.LogUtilsOptionsKey
import utility.PerfCounterOptions
import utility.PerfCounterOptionsKey
import utility.XSPerfLevel
import xiangshan.XSCoreParamsKey
import xiangshan.XSTileKey
import xiangshan.frontend.bpu.ras.MicroRas
import xiangshan.frontend.bpu.ras.Ras

class RasEnableTest extends AnyFlatSpec with ChiselSim {
  implicit private val simulator: HasSimulator = HasSimulator.simulators.verilator(
    verilatorSettings = CompilationSettings.default.withParallelism(
      Some(CompilationSettings.Parallelism.Uniform.default.withNum(4))
    )
  )

  private val baseConfig = new MinimalConfig
  implicit private val config: Parameters = baseConfig.alterPartial {
    case XSCoreParamsKey       => baseConfig(XSTileKey).head
    case LogUtilsOptionsKey    => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
  }

  private class TestModule extends Module {
    val enable      = IO(Input(Bool()))
    val call        = IO(Input(Bool()))
    val ret         = IO(Input(Bool()))
    val pc          = IO(Input(UInt(32.W)))
    val save        = IO(Input(Bool()))
    val redirect    = IO(Input(Bool()))
    val commit      = IO(Input(Bool()))
    val mainTop     = IO(Output(UInt(64.W)))
    val earlyTarget = IO(Output(UInt(64.W)))
    val earlyValid  = IO(Output(Bool()))

    private val ras = Module(new Ras)
    ras.io.enable                           := enable
    ras.io.stageCtrl                        := 0.U.asTypeOf(ras.io.stageCtrl)
    ras.io.startPc                          := 0.U.asTypeOf(ras.io.startPc)
    ras.io.train                            := 0.U.asTypeOf(ras.io.train)
    ras.io.specIn.bits                      := 0.U.asTypeOf(ras.io.specIn.bits)
    ras.io.specIn.valid                     := call || ret
    ras.io.specIn.bits.startPc              := pc
    ras.io.specIn.bits.cfiPosition          := 1.U
    ras.io.specIn.bits.attribute.branchType := BranchAttribute.BranchType.Direct
    ras.io.specIn.bits.attribute.rasAction  := Mux(call, BranchAttribute.RasAction.Push, BranchAttribute.RasAction.Pop)

    private val savedRedirectMeta = RegEnable(ras.io.redirectMeta, save)
    ras.io.redirect               := 0.U.asTypeOf(ras.io.redirect)
    ras.io.redirect.valid         := redirect
    ras.io.redirect.bits.meta.ras := savedRedirectMeta

    private val savedCommitMeta = RegEnable(ras.io.commitMeta, call || ret)
    private val savedAttribute  = RegEnable(ras.io.specIn.bits.attribute, call || ret)
    ras.io.commit                     := 0.U.asTypeOf(ras.io.commit)
    ras.io.commit.valid               := commit
    ras.io.commit.bits.meta.ras       := savedCommitMeta
    ras.io.commit.bits.meta.attribute := savedAttribute

    private val uras = Module(new MicroRas)
    uras.io.enable            := enable
    uras.io.stageCtrl         := 0.U.asTypeOf(uras.io.stageCtrl)
    uras.io.stageCtrl.s1_fire := true.B
    uras.io.startPc           := 0.U.asTypeOf(uras.io.startPc)
    uras.io.train             := 0.U.asTypeOf(uras.io.train)
    uras.io.specIn            := 0.U.asTypeOf(uras.io.specIn)
    uras.io.hasRedirect       := redirect
    uras.io.s2OverrideData    := 0.U.asTypeOf(uras.io.s2OverrideData)
    uras.io.s3OverrideData    := 0.U.asTypeOf(uras.io.s3OverrideData)
    uras.io.fullRetAddr       := ras.io.topRetAddr

    mainTop     := ras.io.topRetAddr.toUInt
    earlyTarget := uras.io.specOut.retTarget.toUInt
    earlyValid  := uras.io.specOut.isCanUse
  }

  private def initialize(dut: TestModule): Unit = {
    dut.enable.poke(false.B)
    dut.call.poke(false.B)
    dut.ret.poke(false.B)
    dut.pc.poke(0x2000.U)
    dut.save.poke(false.B)
    dut.redirect.poke(false.B)
    dut.commit.poke(false.B)
    dut.clock.step(4)
  }

  behavior of "RAS enable control"

  it should "track calls and returns while masking early targets during disable" in {
    simulate(new TestModule) { dut =>
      initialize(dut)
      dut.earlyValid.expect(false.B)
      for (pc <- Seq(0x2000, 0x3000)) {
        dut.pc.poke(pc.U)
        dut.call.poke(true.B)
        dut.clock.step()
        dut.call.poke(false.B)
        dut.clock.step(4)
        dut.mainTop.expect((pc + 4).U)
        dut.earlyValid.expect(false.B)
      }
      dut.ret.poke(true.B)
      dut.clock.step()
      dut.ret.poke(false.B)
      dut.clock.step(4)
      dut.mainTop.expect(0x2004.U)
      dut.enable.poke(true.B)
      dut.earlyValid.expect(true.B)
      dut.earlyTarget.expect(0x2004.U)
    }
  }

  it should "recover a saved stack while disabled" in {
    simulate(new TestModule) { dut =>
      initialize(dut)
      dut.enable.poke(true.B)
      dut.call.poke(true.B)
      dut.clock.step()
      dut.call.poke(false.B)
      dut.clock.step(3)
      dut.mainTop.expect(0x2004.U)
      dut.save.poke(true.B)
      dut.clock.step()
      dut.save.poke(false.B)

      dut.pc.poke(0x3000.U)
      dut.call.poke(true.B)
      dut.clock.step()
      dut.call.poke(false.B)
      dut.clock.step(3)
      dut.mainTop.expect(0x3004.U)
      dut.enable.poke(false.B)
      dut.redirect.poke(true.B)
      dut.clock.step()
      dut.redirect.poke(false.B)
      dut.clock.step(4)
      dut.mainTop.expect(0x2004.U)
      dut.earlyValid.expect(false.B)
      dut.enable.poke(true.B)
      dut.earlyValid.expect(true.B)
      dut.earlyTarget.expect(0x2004.U)
    }
  }

  it should "retire calls while disabled without filling the speculative queue" in {
    simulate(new TestModule) { dut =>
      initialize(dut)
      val queueSize = baseConfig(XSTileKey).head.frontendParameters.bpuParameters.rasParameters.SpecQueueSize
      for (i <- 0 until queueSize + 8) {
        val pc = 0x2000 + i * 0x100
        dut.pc.poke(pc.U)
        dut.call.poke(true.B)
        dut.clock.step()
        dut.call.poke(false.B)
        dut.clock.step(2)
        dut.commit.poke(true.B)
        dut.clock.step()
        dut.commit.poke(false.B)
        dut.clock.step(4)
        dut.mainTop.expect((pc + 4).U)
        dut.earlyValid.expect(false.B)
      }
      dut.enable.poke(true.B)
      dut.earlyValid.expect(true.B)
      dut.earlyTarget.expect((0x2004 + (queueSize + 7) * 0x100).U)
    }
  }
}
