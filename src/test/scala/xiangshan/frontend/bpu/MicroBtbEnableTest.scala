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
import chisel3.util.Fill
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import svsim.verilator.Backend.CompilationSettings
import top.MinimalConfig
import utility.Constantin
import utility.LogUtilsOptions
import utility.LogUtilsOptionsKey
import utility.PerfCounterOptions
import utility.PerfCounterOptionsKey
import utility.XSPerfLevel
import xiangshan.DFTOptions
import xiangshan.DFTOptionsKey
import xiangshan.XSCoreParamsKey
import xiangshan.XSTileKey
import xiangshan.frontend.bpu.ubtb.MicroBtb

class MicroBtbEnableTest extends AnyFlatSpec with ChiselSim {
  implicit private val simulator: HasSimulator = HasSimulator.simulators.verilator(
    verilatorSettings = CompilationSettings.default.withParallelism(
      Some(CompilationSettings.Parallelism.Uniform.default.withNum(4))
    )
  )

  private val baseConfig = new MinimalConfig
  private val coreParams = baseConfig(XSTileKey).head
  implicit private val config: Parameters = baseConfig.alterPartial {
    case XSCoreParamsKey       => coreParams
    case DFTOptionsKey         => DFTOptions(EnableMbist = false)
    case LogUtilsOptionsKey    => LogUtilsOptions(enableDebug = false, enablePerf = false, fpgaPlatform = false)
    case PerfCounterOptionsKey => PerfCounterOptions(false, false, XSPerfLevel.NORMAL, 0)
  }

  private class TestModule extends Module {
    val enable  = IO(Input(Bool()))
    val lookup  = IO(Input(Bool()))
    val consume = IO(Input(Bool()))
    val train   = IO(Input(Bool()))
    val pc      = IO(Input(UInt(32.W)))
    val valid   = IO(Output(Bool()))
    val taken   = IO(Output(Bool()))

    private val ubtb = Module(new MicroBtb)
    ubtb.io.enable                         := enable
    ubtb.io.startPc.addr                   := pc >> 1
    ubtb.io.stageCtrl                      := 0.U.asTypeOf(ubtb.io.stageCtrl)
    ubtb.io.stageCtrl.s0_fire              := lookup
    ubtb.io.stageCtrl.s1_fire              := consume
    ubtb.io.stageCtrl.t0_fire              := train
    ubtb.io.train                          := 0.U.asTypeOf(ubtb.io.train)
    ubtb.io.train.startPcVec.get.head.addr := (0x1000 >> 1).U
    ubtb.io.train.branches.head.valid      := train
    private val branch = ubtb.io.train.branches.head.bits
    branch.attribute.branchType := BranchAttribute.BranchType.Direct
    branch.mispredict           := true.B
    branch.taken                := true.B
    branch.target.addr          := (0x1100 >> 1).U
    ubtb.io.fastTrain.get       := 0.U.asTypeOf(ubtb.io.fastTrain.get)

    valid := ubtb.io.prediction.valid
    taken := ubtb.io.prediction.bits.taken
  }

  private class BpuTestModule extends BpuModule {
    val enable        = IO(Input(Bool()))
    val ready         = IO(Input(Bool()))
    val train         = IO(Input(Bool()))
    val redirect      = IO(Input(Bool()))
    val valid         = IO(Output(Bool()))
    val taken         = IO(Output(Bool()))
    val overrideValid = IO(Output(Bool()))

    private val startPc = 0x1000
    private val bpu     = Module(new Bpu()(config))
    bpu.io.ctrl                              := Fill(bpu.io.ctrl.getWidth, enable).asTypeOf(new BpuCtrl)
    bpu.io.resetVector.addr                  := (startPc >> 1).U
    bpu.io.fromFtq.redirect.bits             := 0.U.asTypeOf(bpu.io.fromFtq.redirect.bits)
    bpu.io.fromFtq.redirect.valid            := redirect
    bpu.io.fromFtq.redirect.bits.target.addr := (startPc >> 1).U
    bpu.io.fromFtq.train.bits                := 0.U.asTypeOf(bpu.io.fromFtq.train.bits)
    bpu.io.fromFtq.train.valid               := train
    bpu.io.fromFtq.commit                    := 0.U.asTypeOf(bpu.io.fromFtq.commit)
    bpu.io.fromFtq.bpuPtr                    := 0.U.asTypeOf(bpu.io.fromFtq.bpuPtr)
    bpu.io.fromFtq.redirectFromIFU           := false.B
    bpu.io.fromFtq.train.bits.startPcVec.dup.foreach { duplicate =>
      duplicate.zipWithIndex.foreach { case (pc, i) =>
        pc.addr := ((startPc + (i << FetchBlockAlignWidth)) >> 1).U
      }
    }
    private val branch = bpu.io.fromFtq.train.bits.branches.head
    branch.valid                     := train
    branch.bits.attribute.branchType := BranchAttribute.BranchType.Direct
    branch.bits.mispredict           := true.B
    branch.bits.taken                := true.B
    branch.bits.target.addr          := (startPc >> 1).U
    bpu.io.topdownOverride           := 0.U.asTypeOf(bpu.io.topdownOverride)
    bpu.io.toFtq.prediction.ready    := ready
    bpu.io.toFtq.meta.ready          := true.B

    valid         := bpu.io.toFtq.prediction.valid
    taken         := bpu.io.toFtq.prediction.bits.taken
    overrideValid := bpu.io.toFtq.prediction.bits.s2Override || bpu.io.toFtq.prediction.bits.s3Override
  }

  behavior of "MicroBtb enable control"

  it should "discard the pending lookup across disable and resume with a fresh lookup" in {
    simulate(new TestModule) { dut =>
      dut.enable.poke(true.B)
      dut.lookup.poke(false.B)
      dut.consume.poke(false.B)
      dut.train.poke(false.B)
      dut.pc.poke(0x1000.U)
      dut.reset.poke(true.B)
      dut.clock.step()
      dut.reset.poke(false.B)

      dut.train.poke(true.B)
      dut.clock.step()
      dut.train.poke(false.B)
      dut.clock.step()

      dut.lookup.poke(true.B)
      dut.clock.step()
      dut.lookup.poke(false.B)
      dut.clock.step(2)
      dut.valid.expect(true.B)
      dut.taken.expect(true.B)

      dut.enable.poke(false.B)
      dut.valid.expect(false.B)
      dut.taken.expect(false.B)
      dut.pc.poke(0x2000.U)
      dut.lookup.poke(true.B)
      dut.consume.poke(true.B)
      dut.clock.step()

      dut.enable.poke(true.B)
      dut.valid.expect(false.B)
      dut.taken.expect(false.B)
      dut.clock.step()
      dut.valid.expect(false.B)
      dut.taken.expect(false.B)

      dut.pc.poke(0x1000.U)
      dut.clock.step()
      dut.valid.expect(true.B)
      dut.taken.expect(true.B)
      dut.lookup.poke(false.B)
      dut.clock.step()
      dut.valid.expect(false.B)
      dut.taken.expect(false.B)

      // Exercise both held results and simultaneous consume/refill, with the BPU
      // continuing to advance while the predictor is disabled.
      val random    = new scala.util.Random(7097)
      var occupied  = false
      var pending   = false
      var pendingPc = 0
      for (_ <- 0 until 200) {
        val enabled = random.nextInt(4) != 0
        val consume = occupied && random.nextBoolean()
        val lookup  = (!occupied || consume) && random.nextBoolean()
        val pc      = if (random.nextBoolean()) 0x1000 else 0x2000
        dut.enable.poke(enabled.B)
        dut.consume.poke(consume.B)
        dut.lookup.poke(lookup.B)
        dut.pc.poke(pc.U)
        val hit = enabled && pending && pendingPc == 0x1000
        dut.valid.expect(hit.B)
        dut.taken.expect(hit.B)
        dut.clock.step()
        occupied = lookup || (occupied && !consume)
        if (!enabled) {
          pending = false
        } else if (lookup) {
          pending = true
          pendingPc = pc
        } else if (consume) {
          pending = false
        }
      }
    }
  }

  it should "publish fall-through through the FTQ interface while the BTBs are disabled" in {
    Constantin.init(false)
    simulate(new BpuTestModule) { dut =>
      dut.enable.poke(true.B)
      dut.ready.poke(false.B)
      dut.train.poke(false.B)
      dut.redirect.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(4)
      dut.reset.poke(false.B)
      dut.clock.step(10000)
      dut.valid.expect(true.B)

      dut.train.poke(true.B)
      dut.clock.step()
      dut.train.poke(false.B)
      dut.clock.step(4)
      dut.redirect.poke(true.B)
      dut.clock.step()
      dut.redirect.poke(false.B)
      dut.valid.expect(true.B)
      dut.taken.expect(true.B)

      dut.enable.poke(false.B)
      dut.clock.step(2)
      dut.taken.expect(false.B)
      dut.ready.poke(true.B)
      for (_ <- 0 until 8) {
        dut.valid.expect(true.B)
        dut.taken.expect(false.B)
        dut.overrideValid.expect(false.B)
        dut.clock.step()
      }

      dut.ready.poke(false.B)
      dut.enable.poke(true.B)
      dut.clock.step(2)
      dut.taken.expect(false.B)
      dut.redirect.poke(true.B)
      dut.clock.step()
      dut.redirect.poke(false.B)
      dut.valid.expect(true.B)
      dut.taken.expect(true.B)
    }
  }
}
