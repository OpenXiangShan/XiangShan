package cache

import chisel3._
import org.chipsalliance.cde.config.Parameters
import org.scalatest.flatspec.AnyFlatSpec
import zhujiang.perf._

object BackendGateParameters {
  def apply(local: Boolean, enabled: Boolean): Parameters = Parameters.empty.alterPartial {
    case ZJPerfBackendKey => if (local) ZhuJiangLocalPerfBackend else XiangShanUtilityPerfBackend
    case utility.PerfCounterOptionsKey =>
      utility.PerfCounterOptions(enabled, false, utility.XSPerfLevel.VERBOSE, 0)
    case utility.LogUtilsOptionsKey => utility.LogUtilsOptions(false, enabled, false, enableXMR = false)
    case xs.utils.perf.PerfCounterOptionsKey =>
      xs.utils.perf.PerfCounterOptions(enabled, false, xs.utils.perf.XSPerfLevel.VERBOSE, 0)
    case xs.utils.perf.LogUtilsOptionsKey => xs.utils.perf.LogUtilsOptions(false, enabled, false)
  }
}

class BackendGateOnlyTop(local: Boolean, enabled: Boolean) extends Module {
  implicit val p: Parameters = BackendGateParameters(local, enabled)
  val gate = Module(new zhujiang.utils.DoubleCounterClockGate)
  gate.io.te := false.B
  gate.io.inbound := false.B
  gate.io.working := false.B
  val gatedClock = IO(Output(Clock()))
  gatedClock := gate.io.ock
}

class BackendDefinitionEvents(implicit p: Parameters) extends Module {
  ZJPerf.beginDefinition()
  val amount = IO(Input(UInt(8.W)))
  ZJPerf.accumulate("zj_backend_export", amount)
  val exported = ZJPerf.collect()
}

class BackendPerfControlTop(local: Boolean) extends Module {
  override val desiredName = "SimTop"
  implicit val p: Parameters = BackendGateParameters(local, enabled = true)
  // These explicit top-level signals preserve the standalone helper's XMR contract.
  val difftest_timer = IO(Input(UInt(64.W)))
  val difftest_log_enable = IO(Input(Bool()))
  val difftest_perfCtrl_clean = IO(Input(Bool()))
  val difftest_perfCtrl_dump = IO(Input(Bool()))
  val normalAmount = IO(Input(UInt(8.W)))
  val exportAmount = IO(Input(UInt(8.W)))
  val gateClock = IO(Output(Clock()))
  val gate = Module(new zhujiang.utils.DoubleCounterClockGate)
  gate.io.te := false.B
  gate.io.inbound := false.B
  gate.io.working := false.B
  gateClock := gate.io.ock
  ZJPerf.accumulate("zj_backend_normal", normalAmount)
  val child = Module(new BackendDefinitionEvents)
  child.amount := exportAmount
  ZJPerf.consume(Seq("child" -> child.exported))
  if (!local) {
    utility.XSLog.collect(difftest_timer, difftest_log_enable,
      difftest_perfCtrl_clean, difftest_perfCtrl_dump)
  }
}

class ZhuJiangPerfBackendGateTest extends AnyFlatSpec {
  behavior of "ZhuJiang clock-gate performance backend selection"
  for (local <- Seq(false, true); enabled <- Seq(false, true)) {
    it should s"instantiate a local helper only for local=$local enabled=$enabled" in {
      val fir = _root_.circt.stage.ChiselStage.emitCHIRRTL(new BackendGateOnlyTop(local, enabled))
      assert(fir.contains("extmodule LogPerfHelper") == (local && enabled))
    }
  }
}

object BackendPerfControlElaborate extends App {
  require(args.length == 2)
  _root_.circt.stage.ChiselStage.emitCHIRRTLFile(new BackendPerfControlTop(args(0) == "local"),
    Array("--target-dir", args(1)))
}

object BackendPerfControlRun extends App with chisel3.simulator.ChiselSim {
  require(args.length == 1)
  simulate(new BackendPerfControlTop(args(0) == "local")) { d =>
    d.difftest_timer.poke(0.U)
    d.difftest_log_enable.poke(true.B)
    d.difftest_perfCtrl_clean.poke(true.B)
    d.difftest_perfCtrl_dump.poke(false.B)
    d.normalAmount.poke(0.U)
    d.exportAmount.poke(0.U)
    d.clock.step()
    d.difftest_perfCtrl_clean.poke(false.B)
    d.clock.step(12) // The idle functional clock is allowed to close.
    d.normalAmount.poke(2.U)
    d.exportAmount.poke(3.U)
    d.clock.step(3)
    d.difftest_perfCtrl_dump.poke(true.B)
    d.clock.step() // next-counter semantics: normal=8, export=12.
    d.difftest_perfCtrl_dump.poke(false.B)
    d.normalAmount.poke(0.U)
    d.exportAmount.poke(0.U)
    d.clock.step()
    d.difftest_perfCtrl_clean.poke(true.B)
    d.clock.step()
    d.difftest_perfCtrl_clean.poke(false.B)
    d.normalAmount.poke(1.U)
    d.exportAmount.poke(4.U)
    d.clock.step(2)
    d.difftest_perfCtrl_dump.poke(true.B)
    d.clock.step() // after clean: normal=3, export=12.
    d.difftest_perfCtrl_dump.poke(false.B)
    d.clock.step()
  }
}
