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
import xiangshan.frontend.bpu.abtb.AheadBtb
import xiangshan.frontend.bpu.ittage.Ittage
import xiangshan.frontend.bpu.sc.Sc
import xiangshan.frontend.bpu.tage.Tage
import xiangshan.frontend.bpu.utage.MicroTage

class PredictorEnableTest extends AnyFlatSpec with ChiselSim {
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

  private class PredictorTestModule extends Module {
    val enable         = IO(Input(Bool()))
    val training       = IO(Input(Bool()))
    val running        = IO(Input(Bool()))
    val ready          = IO(Output(Bool()))
    val tageHit        = IO(Output(Bool()))
    val tageMeta       = IO(Output(Bool()))
    val scMeta         = IO(Output(Bool()))
    val scUsed         = IO(Output(Bool()))
    val ittageHit      = IO(Output(Bool()))
    val ittageMeta     = IO(Output(Bool()))
    val indirectTarget = IO(Output(UInt(64.W)))

    private val tage   = Module(new Tage)
    private val sc     = Module(new Sc)
    private val ittage = Module(new Ittage)
    for (predictor <- Seq(tage, sc, ittage)) {
      predictor.io.enable                         := enable
      predictor.io.startPc.addr                   := (0x1000 >> 1).U
      predictor.io.stageCtrl.s0_fire              := running && !training
      predictor.io.stageCtrl.s1_fire              := running && !training
      predictor.io.stageCtrl.s2_fire              := running
      predictor.io.stageCtrl.s3_fire              := running
      predictor.io.stageCtrl.t0_fire              := training
      predictor.io.train                          := 0.U.asTypeOf(predictor.io.train)
      predictor.io.train.startPcVec.get.head.addr := (0x1000 >> 1).U
    }

    tage.io.debug_trainValid                                  := training
    tage.io.fromPhr                                           := 0.U.asTypeOf(tage.io.fromPhr)
    tage.io.fromMainBtb                                       := 0.U.asTypeOf(tage.io.fromMainBtb)
    tage.io.fromMainBtb.result.head.valid                     := true.B
    tage.io.fromMainBtb.result.head.bits.attribute.branchType := BranchAttribute.BranchType.Conditional
    tage.io.train.branches.head.valid                         := training
    tage.io.train.branches.head.bits.taken                    := true.B
    tage.io.train.branches.head.bits.mispredict               := true.B
    tage.io.train.branches.head.bits.attribute.branchType     := BranchAttribute.BranchType.Conditional
    tage.io.train.meta.mbtb.entries.head.head.rawHit          := true.B

    sc.io.mbtbResult                                  := tage.io.fromMainBtb.result
    sc.io.providerTakenCtrs                           := 0.U.asTypeOf(sc.io.providerTakenCtrs)
    sc.io.providerTakenCtrs.head.valid                := true.B
    sc.io.providerTakenCtrs.head.bits.value           := (1 << (sc.io.providerTakenCtrs.head.bits.value.getWidth - 1)).U
    sc.io.foldedPathHist                              := 0.U.asTypeOf(sc.io.foldedPathHist)
    sc.io.trainFoldedPathHist                         := 0.U.asTypeOf(sc.io.trainFoldedPathHist)
    sc.io.commonHR                                    := 0.U.asTypeOf(sc.io.commonHR)
    sc.io.imli                                        := 0.U
    sc.io.commonHR.valid                              := true.B
    sc.io.train.branches.head                         := tage.io.train.branches.head
    sc.io.train.meta.mbtb.entries.head.head.rawHit    := true.B
    sc.io.train.meta.mbtb.entries.head.head.attribute := tage.io.train.branches.head.bits.attribute
    sc.io.train.meta.sc.tagePredValid.head            := true.B
    sc.io.train.meta.tage.entries.head.providerTakenCtr := sc.io.providerTakenCtrs.head.bits
    sc.io.train.meta.commonHR.valid                     := true.B

    ittage.io.s1_foldedPhr                                  := 0.U.asTypeOf(ittage.io.s1_foldedPhr)
    ittage.io.trainFoldedPhr                                := 0.U.asTypeOf(ittage.io.trainFoldedPhr)
    ittage.io.train.branches.head.valid                     := training
    ittage.io.train.branches.head.bits.taken                := true.B
    ittage.io.train.branches.head.bits.mispredict           := true.B
    ittage.io.train.branches.head.bits.attribute.branchType := BranchAttribute.BranchType.Indirect
    ittage.io.train.branches.head.bits.target.addr          := (0x2400 >> 1).U

    ready          := tage.io.sramResetDone && sc.io.sramResetDone && ittage.io.sramResetDone
    tageHit        := tage.io.prediction.fastTakenVec.head.valid
    tageMeta       := tage.io.meta.entries.head.hasProvider
    scMeta         := sc.io.meta.tagePredValid.head
    scUsed         := sc.io.scUsed.head
    ittageHit      := ittage.io.prediction.hit
    ittageMeta     := ittage.io.meta.provider.valid
    indirectTarget := ittage.io.prediction.target.toUInt
  }

  private class AheadPredictorsTestModule extends Module {
    val enable     = IO(Input(Bool()))
    val training   = IO(Input(Bool()))
    val lookup     = IO(Input(Bool()))
    val s2Override = IO(Input(Bool()))
    val s3Override = IO(Input(Bool()))
    val ready      = IO(Output(Bool()))
    val hit        = IO(Output(Bool()))
    val metaValid  = IO(Output(Bool()))
    val aheadHit   = IO(Output(Bool()))

    private val utage = Module(new MicroTage)
    utage.io.enable               := enable
    utage.io.stageCtrl            := 0.U.asTypeOf(utage.io.stageCtrl)
    utage.io.stageCtrl.s0_fire    := lookup
    utage.io.stageCtrl.s2_fire    := lookup
    utage.io.startPc.addr         := 0.U
    utage.io.newStartPc.addr      := 0.U
    utage.io.overrideStartPc.addr := 0.U
    utage.io.redirect             := false.B
    utage.io.bpuS2Override        := s2Override
    utage.io.bpuS3Override        := s3Override
    utage.io.normalPathHist       := 0.U.asTypeOf(utage.io.normalPathHist)
    utage.io.s1PathHist           := 0.U.asTypeOf(utage.io.s1PathHist)
    utage.io.overridePathHist     := 0.U.asTypeOf(utage.io.overridePathHist)
    utage.io.train                := 0.U.asTypeOf(utage.io.train)

    private val fastTrain = utage.io.fastTrain.get
    fastTrain.bits                                 := 0.U.asTypeOf(fastTrain.bits)
    fastTrain.valid                                := training
    fastTrain.bits.utageMeta.abtbResult.head.valid := training
    fastTrain.bits.branch.attribute.branchType     := BranchAttribute.BranchType.Conditional
    fastTrain.bits.branch.taken                    := true.B

    hit       := utage.io.prediction.hitVec.asUInt.orR
    metaValid := utage.io.meta.bits.abtbResult.map(_.valid).reduce(_ || _)
    val abtb = Module(new AheadBtb)
    abtb.io.enable            := enable
    abtb.io.startPc           := utage.io.startPc
    abtb.io.newStartPc        := utage.io.newStartPc
    abtb.io.overrideStartPc   := utage.io.overrideStartPc
    abtb.io.stageCtrl         := utage.io.stageCtrl
    abtb.io.stageCtrl.s1_fire := lookup
    abtb.io.redirect          := utage.io.redirect
    abtb.io.bpuS2Override     := s2Override
    abtb.io.bpuS3Override     := s3Override
    abtb.io.normalPathHist    := utage.io.normalPathHist
    abtb.io.debug_bpuS2StartPc.foreach(_ := utage.io.startPc)
    abtb.io.debug_bpuS3StartPc.foreach(_ := utage.io.startPc)
    abtb.io.train                    := utage.io.train
    abtb.io.fastTrain.get            := fastTrain
    fastTrain.bits.abtbMeta.valid    := true.B
    fastTrain.bits.abtbMeta.bankMask := 1.U
    utage.io.fromAheadBtb            := abtb.io.toMicroTage
    aheadHit                         := abtb.io.result.entries.map(_.valid).reduce(_ || _)
    ready                            := utage.io.sramResetDone && abtb.io.sramResetDone
  }

  behavior of "BPU predictor enable control"

  it should "discard TAGE, SC and ITTAGE results spanning a disable" in {
    simulate(new PredictorTestModule) { dut =>
      val failures = scala.collection.mutable.ArrayBuffer.empty[String]
      def check(name: String, signal: Bool, expected: Boolean): Unit = {
        val observed = signal.peek().litToBoolean
        if (observed != expected) failures += s"$name: observed $observed, expected $expected"
      }
      dut.enable.poke(true.B)
      dut.training.poke(false.B)
      dut.running.poke(false.B)
      dut.clock.step(4096)
      dut.ready.expect(true.B)
      // Train SC until it supplies a correction, covering its prediction as well as its metadata.
      for (_ <- 0 until 32) {
        dut.training.poke(true.B)
        dut.clock.step()
        dut.training.poke(false.B)
        dut.clock.step(12)
      }
      dut.running.poke(true.B)
      dut.clock.step(6)
      check("tageHit", dut.tageHit, true)
      check("scUsed", dut.scUsed, true)
      check("tageMeta", dut.tageMeta, true)
      check("scMeta", dut.scMeta, true)
      check("scUsed", dut.scUsed, true)
      check("ittageHit", dut.ittageHit, true)
      check("ittageMeta", dut.ittageMeta, true)
      dut.indirectTarget.expect(0x2400.U)

      dut.enable.poke(false.B)
      check("tageHit", dut.tageHit, false)
      check("scUsed", dut.scUsed, false)
      check("tageMeta", dut.tageMeta, false)
      check("ittageHit", dut.ittageHit, false)
      check("ittageMeta", dut.ittageMeta, false)
      dut.clock.step()
      check("scMeta", dut.scMeta, false)
      dut.enable.poke(true.B)
      check("tageHit", dut.tageHit, false)
      check("scUsed", dut.scUsed, false)
      check("ittageHit", dut.ittageHit, false)
      dut.clock.step()
      check("tageHit", dut.tageHit, false)
      check("scUsed", dut.scUsed, false)
      check("ittageHit", dut.ittageHit, false)
      check("scMeta", dut.scMeta, false)
      dut.clock.step()
      check("tageHit", dut.tageHit, true)
      check("scUsed", dut.scUsed, true)
      check("ittageHit", dut.ittageHit, false)
      check("scMeta", dut.scMeta, false)
      dut.clock.step()
      check("scMeta", dut.scMeta, true)
      check("scUsed", dut.scUsed, true)
      check("ittageHit", dut.ittageHit, true)
      check("ittageMeta", dut.ittageMeta, true)
      dut.indirectTarget.expect(0x2400.U)
      assert(failures.isEmpty, failures.mkString("; "))
    }
  }

  it should "discard aBTB and uTAGE replay snapshots across disable and accept newly captured snapshots" in {
    simulate(new AheadPredictorsTestModule) { dut =>
      dut.enable.poke(true.B)
      dut.training.poke(false.B)
      dut.lookup.poke(false.B)
      dut.s2Override.poke(false.B)
      dut.s3Override.poke(false.B)
      dut.clock.step(4096)
      dut.ready.expect(true.B)
      dut.training.poke(true.B)
      dut.clock.step()
      dut.training.poke(false.B)
      dut.clock.step(8)
      dut.lookup.poke(true.B)
      dut.clock.step(4)

      for (replay <- Seq(dut.s2Override, dut.s3Override)) {
        dut.hit.expect(true.B)
        dut.metaValid.expect(true.B)
        dut.aheadHit.expect(true.B)
        replay.poke(true.B)
        dut.clock.step()
        replay.poke(false.B)
        dut.hit.expect(true.B)
        dut.clock.step(3)

        dut.enable.poke(false.B)
        dut.lookup.poke(false.B)
        dut.hit.expect(false.B)
        dut.metaValid.expect(false.B)
        dut.clock.step()
        dut.enable.poke(true.B)
        dut.hit.expect(false.B)
        dut.metaValid.expect(false.B)
        dut.clock.step(3)
        dut.hit.expect(false.B)
        dut.metaValid.expect(false.B)

        dut.lookup.poke(true.B)
        replay.poke(true.B)
        dut.clock.step()
        replay.poke(false.B)
        dut.hit.expect(false.B)
        dut.metaValid.expect(false.B)
        dut.clock.step(3)
        dut.hit.expect(true.B)
        dut.metaValid.expect(true.B)
      }
    }
  }
}
