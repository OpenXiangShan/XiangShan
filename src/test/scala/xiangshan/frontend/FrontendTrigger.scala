package xiangshan.frontend.ifu

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.must.Matchers
import top.DefaultConfig
import utility.{LogUtilsOptions, LogUtilsOptionsKey}
import xiangshan.{DebugOptionsKey, TriggerAction, XSCoreParameters, XSCoreParamsKey}
import xiangshan.backend.fu.NewCSR.TrigMatch


class FrontendTriggerTest extends AnyFlatSpec with Matchers with ChiselSim {
  implicit val defaultConfig: org.chipsalliance.cde.config.Parameters = (new DefaultConfig).alterPartial {
    case XSCoreParamsKey => XSCoreParameters()
  }.alter((site, here, up) => {
    case LogUtilsOptionsKey => LogUtilsOptions(
      here(DebugOptionsKey).EnableDebug,
      here(DebugOptionsKey).EnablePerfDebug,
      here(DebugOptionsKey).FPGAPlatform,
      here(DebugOptionsKey).EnableXMR
    )
  })

  println("test start")

  behavior of "FrontendTrigger"
  it should "raise fetch trigger for all lanes below tdata2 under LT match" in {
    import chisel3.simulator.HasSimulator.simulators.verilator
    val blockStart = 0x1234_5640 // cache-line aligned, low 6 bits == 0
    val tdata2     = 0x1234_567f // same cache line, low 6 bits == 0x3f
    simulate(new FrontendTrigger()(defaultConfig)) {
      m: FrontendTrigger =>
        // 1) load trigger #1, enable only #1, keep s0/s1 quiet this cycle
        m.io.s0_fire.poke(false.B)
        m.io.s1_fire.poke(false.B)
        m.io.frontendTrigger.debugMode.poke(false.B)
        m.io.frontendTrigger.tEnableVec.map(_.poke(false.B))
        m.io.frontendTrigger.tEnableVec(1).poke(true.B)
        m.io.frontendTrigger.triggerCanRaiseBpExp.poke(true.B)
        m.io.frontendTrigger.tUpdate.valid.poke(true.B)
        m.io.frontendTrigger.tUpdate.bits.addr.poke(1.U)
        m.io.frontendTrigger.tUpdate.bits.tdata.select.poke(false.B)
        m.io.frontendTrigger.tUpdate.bits.tdata.matchType.poke(TrigMatch.LT.asUInt)
        m.io.frontendTrigger.tUpdate.bits.tdata.tdata2.poke(tdata2.U)
        m.io.frontendTrigger.tUpdate.bits.tdata.action.poke(TriggerAction.FetchTrigger)
        m.io.frontendTrigger.tUpdate.bits.tdata.chain.poke(false.B)
        m.io.frontendTrigger.tUpdate.bits.tdata.timing.poke(false.B)
        m.clock.step()

        // 2) s0: feed fetch-block high bits, latch config into s1
        m.io.frontendTrigger.tUpdate.valid.poke(false.B)
        m.io.s0_fetchBlock(0).startVAddr.addr.poke((blockStart >> 1).U)
        m.io.s0_fire.poke(true.B)
        m.clock.step()
        m.io.s0_fire.poke(false.B)

        // 3) s1: feed per-lane low offsets, latch hits into s2
        val idxMask = (1 << m.io.s1_instr(0).index.getWidth) - 1
        for (i <- 0 until m.io.s1_instr.length) {
          m.io.s1_instr(i).index.poke((i & idxMask).U)
          m.io.s1_instr(i).blockSel.poke(false.B)
        }
        m.io.s1_prevEndHalfRviInfo.valid.poke(false.B)
        m.io.s1_shiftNum.poke(0.U)
        m.io.s1_fire.poke(true.B)
        m.clock.step()
        m.io.s1_fire.poke(false.B)

        // 4) all lanes match, print the resulting trigger action of each lane
        m.io.triggered.zipWithIndex.map { case (action, i) =>
          println(s"out.triggerAction${i}: " + action.peek().litValue.toString(16) + "\n")
        }
    }
    println("test done")
  }
}
