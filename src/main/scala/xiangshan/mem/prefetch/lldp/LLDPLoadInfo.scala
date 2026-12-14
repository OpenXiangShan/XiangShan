package xiangshan.mem.prefetch.lldp

import chisel3._
import xiangshan.mem.prefetch.PrefetcherParams
import chisel3.util.Valid
import org.chipsalliance.cde.config.Parameters
import xiangshan.{LSUOpType, XSBundle}
import xiangshan.backend.fu.FuType
import xiangshan.backend.rob.RobPtr
import xiangshan.cache.DCacheBundle

case class L1LLDPParams() extends PrefetcherParams {
  override def name: String = "L1LLDP"
}

private[xiangshan] class LLDPLoadInfo(implicit p: Parameters) extends XSBundle {
  val dataType = new LLDPDataType
  val pc = UInt(VAddrBits.W)
}

private[xiangshan] object LLDPLoadInfo {
  def isScalarLoad(fuType: UInt, op: UInt): Bool = FuType.isLoad(fuType) &&
    !LSUOpType.isPrefetch(op) && !LSUOpType.isHlv(op) && LSUOpType.size(op) <= 3.U
}

private[xiangshan] class LLDPRefill(implicit p: Parameters) extends DCacheBundle {
  val mshr = UInt(chisel3.util.log2Up(cfg.nMissEntries).W)
  val paddr = UInt(PAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
  val way = UInt(nWays.W)
  val data = UInt(blockBits.W)
  val chainHit = Valid(new LLDPTrigger)
  val readable = Bool()
}

private[xiangshan] class LLDPTrigger(implicit p: Parameters) extends DCacheBundle {
  val pc = UInt(VAddrBits.W)
  val offset = UInt(blockOffBits.W)
  val dataType = new LLDPDataType
  val source = UInt(LLDPValueSource.getWidth.W)
  val depth = Bool()
  val addressRef = Valid(new LLDPAddressRef)
}

private[xiangshan] class LLDPPrefetchResult(implicit p: Parameters) extends DCacheBundle {
  val trigger = new LLDPTrigger
  val mshr = UInt(chisel3.util.log2Up(cfg.nMissEntries).W)
  val allocated = Bool()
  val merged = Bool()
  val fromLLDP = Bool()
  val dataHit = Bool()
  val cacheHit = Bool()
  val mshrDuplicate = Bool()
  val writebackDuplicate = Bool()
  val paddr = UInt(PAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
}

/** LLDPT training sample for a physical producer/consumer address pair. */
private[xiangshan] class LLDPAddressTrain(implicit p: Parameters) extends DCacheBundle {
  val producer = UInt(VAddrBits.W)
  val consumer = UInt(VAddrBits.W)
  val producerAddress = UInt(PAddrBits.W)
  val consumerAddress = UInt(PAddrBits.W)
  val consumerVaddr = UInt(VAddrBits.W)
  val robIdx = new RobPtr
}
