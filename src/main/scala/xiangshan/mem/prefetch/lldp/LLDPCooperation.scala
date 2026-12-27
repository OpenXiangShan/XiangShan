package xiangshan.mem.prefetch.lldp

import chisel3._
import chisel3.util._
import xiangshan.mem.prefetch.lldp.LLDPPolicy._

/** A valid PC relation can train cross-PC visits before value replay is confident. */
private[prefetch] class LLDPRelation(inputPCBits: Int) extends LLDPDependencePCs(inputPCBits) {
  val current = Bool()
}

/** The bytes are the low-order bytes read by the producer demand, already aligned to byte zero. */
private[prefetch] class LLDPFieldReplay extends Bundle {
  val row = UInt(log2Ceil(dependenceRows).W)
  val field = UInt(9.W) // sign extension, log2(size), byte offset
  val bytes = UInt(64.W)
  val lane = Bool()
}

private[prefetch] class LLDPBinding(lineBits: Int) extends Bundle {
  val row = UInt(log2Ceil(dependenceRows).W)
  val field = UInt(9.W)
  val origin = UInt(lineBits.W)
  val lane = Bool()
  val training = Bool()
}

private[prefetch] class LLDPTableCooperation(pcBits: Int, lineBits: Int) extends Bundle {
  val relations = Vec(dependenceRows, Valid(new LLDPRelation(pcBits)))
  val invalidate = Valid(UInt(log2Ceil(dependenceRows).W))
  val wrap = Bool()
  val bind = Valid(new LLDPBinding(lineBits))
  val grant = Flipped(Valid(UInt(12.W)))
}

private[prefetch] class LLDPCooperation(pcBits: Int, lineBits: Int) extends LLDPTableCooperation(pcBits, lineBits) {
  val fieldReplay = Flipped(Decoupled(new LLDPFieldReplay))
  val drop = Valid(UInt(12.W))
}
