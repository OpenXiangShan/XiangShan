/***************************************************************************************
 * Copyright (c) 2026 Beijing Institute of Open Source Chip (BOSC)
 * Copyright (c) 2026 Institute of Computing Technology, Chinese Academy of Sciences
 *
 * XiangShan is licensed under Mulan PSL v2.
 ***************************************************************************************/

package xiangshan.backend

import chisel3._
import chisel3.util.{RegEnable, Valid}
import difftest.{DiffArchEvent, DiffCriticalErrorEvent, DiffVecCSRState, DifftestModule}

/** Observation only. A surviving former and its latter exception retire together. */
class DiffRetirement extends Bundle {
  val release = Bool()
  val hasCommit = Bool()
  val headCommit = Bool()
  val exceptionInst = UInt(32.W)

  def check(event: Valid[Bool]): Unit = {
    when(release) {
      assert(event.valid && event.bits,
        "The surviving former and its latter exception must be observed together")
    }
    when(event.valid) {
      when(event.bits) {
        assert(release && headCommit)
      }.otherwise {
        assert(!hasCommit, "An event at the former slot must not overlap ordinary retirement")
      }
    }
  }
}

/** Carry only observations up to the shared DiffTest layer, never back into the DUT. */
class DiffTrapSample extends Bundle {
  val csrClock = Clock()
  val csrReset = Reset()
  val hasTrap = Bool()
  val busy = Bool()
  val critical = Bool()
  val event = new DiffArchEvent
  val vecCSR = new DiffVecCSRState

  def publish(retirement: DiffRetirement, includeExceptionInst: Boolean): Valid[Bool] = {
    val pendingTrap = RegInit(false.B)
    val trapValid = pendingTrap && !busy && (!event.isLatter || retirement.release)
    when(hasTrap) {
      assert(!pendingTrap || trapValid, "An architectural event observation is already pending")
      pendingTrap := true.B
    }.elsewhen(trapValid) {
      pendingTrap := false.B
    }
    val arch = DifftestModule(new DiffArchEvent, delay = 3, dontCare = true)
    arch := event
    if (includeExceptionInst) {
      arch.exceptionInst := RegEnable(retirement.exceptionInst, hasTrap)
    }
    arch.valid := trapValid
    val error = DifftestModule(new DiffCriticalErrorEvent, delay = 4, dontCare = true)
    error.valid := critical && trapValid
    error.coreid := event.coreid
    error.criticalError := critical
    val result = Wire(Valid(Bool()))
    result.valid := trapValid
    result.bits := event.isLatter
    result
  }
}
