package xiangshan.frontend.ifu

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec
import top.DefaultConfig
import utility.{LogUtilsOptions, LogUtilsOptionsKey}
import xiangshan.{DebugOptionsKey, TriggerAction, XSCoreParameters, XSCoreParamsKey}
import xiangshan.backend.fu.NewCSR.TrigMatch

class FrontendTriggerTest extends AnyFlatSpec with ChiselSim {
  implicit val defaultConfig: org.chipsalliance.cde.config.Parameters = (new DefaultConfig).alterPartial {
    case XSCoreParamsKey => XSCoreParameters()
  }.alter((_, here, _) => {
    case LogUtilsOptionsKey => LogUtilsOptions(
      here(DebugOptionsKey).EnableDebug,
      here(DebugOptionsKey).EnablePerfDebug,
      here(DebugOptionsKey).FPGAPlatform,
      here(DebugOptionsKey).EnableXMR
    )
  })

  println("test start")

  behavior of "FrontendTrigger"
  it should "trigger only for PCs below tdata2 across a cache line boundary" in {
    val startPc = 0x1234_5676
    val tdata2 = 0x1234_567f
    simulate(new FrontendTrigger) { m =>
      val trigger = m.io.frontendTrigger
      val update = trigger.tUpdate
      val tdata = update.bits.tdata
      m.io.s1_fire.poke(false.B)
      trigger.debugMode.poke(false.B)
      trigger.tEnableVec.zipWithIndex.foreach { case (enable, i) => enable.poke((i == 1).B) }
      trigger.triggerCanRaiseBpExp.poke(true.B)
      update.valid.poke(true.B)
      update.bits.addr.poke(1.U)
      tdata.select.poke(false.B)
      tdata.matchType.poke(TrigMatch.LT.asUInt)
      tdata.tdata2.poke(tdata2.U)
      tdata.action.poke(TriggerAction.FetchTrigger)
      tdata.chain.poke(false.B)
      tdata.timing.poke(false.B)
      m.clock.step()

      update.valid.poke(false.B)
      val block = m.io.s1_fetchBlock(0)
      block.startVAddr.addr.poke((startPc >> 1).U)
      block.pcUpperBitsPlus1.poke(((startPc >> m.PcCutPoint) + 1).U)
      // pcIndex counts halfwords and includes the carry into the next line.
      val firstIndex = (startPc & ((1 << m.PcCutPoint) - 1)) >> 1
      m.io.s1_instr.zipWithIndex.foreach { case (instr, i) =>
        instr.pcIndex.poke((firstIndex + i).U)
        instr.blockSel.poke(false.B)
      }
      m.io.s1_prevEndHalfRviInfo.valid.poke(false.B)
      m.io.s1_shiftNum.poke(0.U)
      m.io.s1_fire.poke(true.B)
      m.clock.step()

      m.io.triggered.zipWithIndex.foreach { case (action, i) =>
        println(s"out.triggerAction${i}: " + action.peek().litValue.toString(16) + "\n")
      }
    }
    println("test done")
  }
}
