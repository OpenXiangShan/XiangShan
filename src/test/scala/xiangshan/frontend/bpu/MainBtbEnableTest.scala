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
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import svsim.verilator.Backend.CompilationSettings
import top.MinimalConfig
import utility.LogUtilsOptions
import utility.LogUtilsOptionsKey
import utility.PerfCounterOptions
import utility.PerfCounterOptionsKey
import utility.XSPerfLevel
import xiangshan.DFTOptions
import xiangshan.DFTOptionsKey
import xiangshan.XSCoreParamsKey
import xiangshan.XSTileKey
import xiangshan.frontend.bpu.mbtb.HasMainBtbParameters
import xiangshan.frontend.bpu.mbtb.MainBtb

class MainBtbEnableTest extends AnyFlatSpec with ChiselSim {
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

  private class TestModule extends BpuModule with HasMainBtbParameters {
    val enable      = IO(Input(Bool()))
    val lookup      = IO(Input(Bool()))
    val s1Fire      = IO(Input(Bool()))
    val s2Fire      = IO(Input(Bool()))
    val train       = IO(Input(Bool()))
    val pc          = IO(Input(UInt(32.W)))
    val ready       = IO(Output(Bool()))
    val mainValid   = IO(Output(Bool()))
    val mainMeta    = IO(Output(Bool()))
    val victimValid = IO(Output(Bool()))
    val victimMeta  = IO(Output(Bool()))
    val tagStride   = 1 << (FetchBlockAlignWidth + AlignBankIdxLen + InternalBankIdxLen + SetIdxLen)

    private val mbtb = Module(new MainBtb()(config))
    mbtb.io.enable            := enable
    mbtb.io.startPc.addr      := pc >> 1
    mbtb.io.stageCtrl         := 0.U.asTypeOf(mbtb.io.stageCtrl)
    mbtb.io.stageCtrl.s0_fire := lookup
    mbtb.io.stageCtrl.s1_fire := s1Fire
    mbtb.io.stageCtrl.s2_fire := s2Fire
    mbtb.io.stageCtrl.t0_fire := train
    mbtb.io.s3_takenMask      := 0.U.asTypeOf(mbtb.io.s3_takenMask)
    mbtb.io.train             := 0.U.asTypeOf(mbtb.io.train)
    mbtb.io.train.startPcVec.dup.foreach { duplicate =>
      duplicate.zipWithIndex.foreach { case (startPc, i) =>
        startPc.addr := (pc + (i << FetchBlockAlignWidth).U) >> 1
      }
    }
    private val branch = mbtb.io.train.branches.head
    branch.valid                     := train
    branch.bits.attribute.branchType := BranchAttribute.BranchType.Direct
    branch.bits.taken                := true.B
    branch.bits.mispredict           := true.B
    branch.bits.target.addr          := (pc + 4.U) >> 1

    ready       := mbtb.io.sramResetDone
    mainValid   := mbtb.io.result.take(NumWay).map(_.valid).reduce(_ || _)
    mainMeta    := mbtb.io.meta.entries.head.take(NumWay).map(_.rawHit).reduce(_ || _)
    victimValid := mbtb.io.result(NumWay).valid
    victimMeta  := mbtb.io.meta.entries.head.last.rawHit
  }

  it should "invalidate resident and victim BTB lookup results and training metadata" in {
    simulate(new TestModule) { dut =>
      dut.enable.poke(true.B)
      dut.lookup.poke(false.B)
      dut.s1Fire.poke(false.B)
      dut.s2Fire.poke(false.B)
      dut.train.poke(false.B)
      dut.pc.poke(0.U)
      dut.clock.step(4096)
      dut.ready.expect(true.B)

      val addresses = (0 to dut.NumWay).map(i => 0x1000 + i * dut.tagStride)
      for (pc <- addresses) {
        dut.pc.poke(pc.U)
        dut.train.poke(true.B)
        dut.clock.step()
        dut.train.poke(false.B)
        dut.clock.step(16)
      }

      def lookup(pc: Int): Unit = {
        dut.pc.poke(pc.U)
        dut.lookup.poke(true.B)
        dut.s2Fire.poke(true.B)
        dut.clock.step()
        dut.lookup.poke(false.B)
        dut.s2Fire.poke(false.B)
        dut.s1Fire.poke(true.B)
        dut.clock.step()
        dut.s1Fire.poke(false.B)
      }

      val victimPc = addresses.find { pc =>
        lookup(pc)
        dut.victimValid.peek().litToBoolean
      }.get
      val residentPc = addresses.find { pc =>
        lookup(pc)
        dut.mainValid.peek().litToBoolean
      }.get

      def expectEmpty(): Unit = {
        dut.mainValid.expect(false.B)
        dut.mainMeta.expect(false.B)
        dut.victimValid.expect(false.B)
        dut.victimMeta.expect(false.B)
      }

      for ((pc, victim) <- Seq((residentPc, false), (victimPc, true))) {
        lookup(pc)
        dut.mainValid.expect((!victim).B)
        dut.mainMeta.expect((!victim).B)
        dut.victimValid.expect(victim.B)
        dut.victimMeta.expect(victim.B)
        dut.enable.poke(false.B)
        expectEmpty()
        dut.s1Fire.poke(true.B)
        dut.s2Fire.poke(true.B)
        dut.clock.step()
        dut.enable.poke(true.B)
        expectEmpty()
        dut.clock.step()
        expectEmpty()
        dut.s1Fire.poke(false.B)
        dut.s2Fire.poke(false.B)
        lookup(pc)
        dut.mainValid.expect((!victim).B)
        dut.mainMeta.expect((!victim).B)
        dut.victimValid.expect(victim.B)
        dut.victimMeta.expect(victim.B)

        // Also interrupt the lookup before S1 can capture the table response.
        dut.s2Fire.poke(true.B)
        dut.clock.step()
        dut.s2Fire.poke(false.B)
        dut.lookup.poke(true.B)
        dut.clock.step()
        dut.lookup.poke(false.B)
        dut.enable.poke(false.B)
        dut.s1Fire.poke(true.B)
        dut.clock.step()
        dut.enable.poke(true.B)
        expectEmpty()
        dut.clock.step()
        expectEmpty()
        dut.s1Fire.poke(false.B)
        lookup(pc)
        dut.mainValid.expect((!victim).B)
        dut.mainMeta.expect((!victim).B)
        dut.victimValid.expect(victim.B)
        dut.victimMeta.expect(victim.B)
      }
    }
  }
}
