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
        // Load and enable trigger #1 without issuing a request.
        val req = m.io.req
        req.valid.poke(false.B)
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

        // Issue one request with all lanes in the same cache line.
        m.io.frontendTrigger.tUpdate.valid.poke(false.B)
        for (block <- req.bits.fetchBlock) {
          block.startVAddr.addr.poke((blockStart >> 1).U)
          block.pcUpperBitsPlus1.poke(((blockStart >> 6) + 1).U)
        }
        val carry = 1 << (req.bits.instr(0).index.getWidth - 1)
        for ((instr, i) <- req.bits.instr.zipWithIndex) {
          instr.index.poke((i % carry).U)
          instr.blockSel.poke(false.B)
        }
        req.bits.prevEndHalfRviInfo.valid.poke(false.B)
        req.bits.shiftNum.poke(0.U)
        req.valid.poke(true.B)
        m.clock.step()
        m.io.triggered.foreach(_.expect(TriggerAction.FetchTrigger))

        // Moving to the next line must only affect the result on a valid request.
        req.valid.poke(false.B)
        req.bits.instr.foreach(_.index.poke(carry.U))
        m.clock.step()
        m.io.triggered.foreach(_.expect(TriggerAction.FetchTrigger))
        req.valid.poke(true.B)
        m.clock.step()
        m.io.triggered.foreach(_.expect(TriggerAction.None))
    }
    println("test done")
  }
}
