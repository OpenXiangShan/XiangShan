package cache

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class MixedClockGateCompatibilityTop extends Module {
  val io = IO(new Bundle {
    val ck = Input(Bool())
    val enable = Input(Bool())
    val testEnable = Input(Bool())
    val utilityClock = Output(Bool())
    val zhujiangClock = Output(Bool())
  })
  val original = Module(new utility.ClockGate)
  val isolated = Module(new xs.utils.ClockGate)
  for (gate <- Seq(original.io, isolated.io)) {
    gate.CK := io.ck.asClock
    gate.E := io.enable
    gate.TE := io.testEnable
  }
  io.utilityClock := original.io.Q.asBool
  io.zhujiangClock := isolated.io.Q.asBool
}

class ClockGateNamespaceTest extends AnyFlatSpec with ChiselSim {
  behavior of "ZhuJiang clock-gate namespace isolation"

  for (prefix <- Seq("", "Unit_")) {
    it should s"keep inline filenames and module definitions distinct with prefix '$prefix'" in {
      val saved = xs.utils.GlobalData.prefix
      try {
        xs.utils.GlobalData.prefix = prefix
        val fir = _root_.circt.stage.ChiselStage.emitCHIRRTL(new MixedClockGateCompatibilityTop)
        assert(fir.contains(s"${prefix}XSUtilsClockGate.sv"))
        assert(fir.contains(s"module ${prefix}XSUtilsClockGate ("))
        assert(fir.contains("\"name\":\"ClockGate.sv\""))
        assert(fir.contains("module ClockGate ("))
      } finally {
        xs.utils.GlobalData.prefix = saved
      }
    }
  }

  it should "preserve low-phase latch, high-phase hold, test enable and gated-clock outputs" in {
    simulate(new MixedClockGateCompatibilityTop) { d =>
      def drive(ck: Boolean, enable: Boolean, te: Boolean, expected: Boolean): Unit = {
        d.io.ck.poke(ck.B)
        d.io.enable.poke(enable.B)
        d.io.testEnable.poke(te.B)
        d.clock.step()
        d.io.utilityClock.expect(expected.B)
        d.io.zhujiangClock.expect(expected.B)
      }
      for (_ <- 0 until 4) {
        drive(false, false, false, false)
        drive(true, false, false, false)
        drive(true, true, false, false)
        drive(false, true, false, false)
        drive(true, true, false, true)
        drive(true, false, false, true)
        drive(false, false, false, false)
        drive(true, false, false, false)
        drive(true, false, true, false)
        drive(false, false, true, false)
        drive(true, false, true, true)
        drive(true, false, false, true)
        drive(false, false, false, false)
        drive(true, false, false, false)
      }
    }
  }
}

object ClockGateNamespaceElaborate extends App {
  require(args.length == 1)
  _root_.circt.stage.ChiselStage.emitCHIRRTLFile(new MixedClockGateCompatibilityTop,
    Array("--target-dir", args(0)))
}
