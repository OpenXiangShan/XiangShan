package xiangshan.cache

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate

case class AtomicContentionParams(sets: Int = 8, agePeriod: Int = 1024) {
  require(sets >= 2 && isPow2(sets))
  require(agePeriod >= 2 && isPow2(agePeriod))
}

object AtomicPolicy extends ChiselEnum {
  val local, offload, trial = Value
}

class AtomicHistory(tagBits: Int) extends Bundle {
  val valid = Bool()
  val tag = UInt(tagBits.W)
  val policy = AtomicPolicy()
  val uses = UInt(2.W)
  val conflict = Bool()
  val completed = UInt(5.W)
  val backoff = UInt(2.W)
  val age = UInt(4.W)
}
