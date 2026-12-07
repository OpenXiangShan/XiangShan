package xiangshan.mem.prefetch.lldp

import chisel3._
import chisel3.util.Valid
import org.chipsalliance.cde.config.Parameters
import xiangshan.XSBundle
import xiangshan.cache.DCacheBundle
import xiangshan.mem.prefetch.temporal.L1TemporalPrefetcher

private[xiangshan] class LldpLoadInfo(implicit p: Parameters) extends XSBundle {
  val producer = Valid(new LldpDependence(VAddrBits))
  val dataType = new LldpDataType
  val pc = UInt(VAddrBits.W)
}

private[xiangshan] class LldpRefill(implicit p: Parameters) extends DCacheBundle {
  val mshr = UInt(chisel3.util.log2Up(cfg.nMissEntries).W)
  val paddr = UInt(PAddrBits.W)
  val data = UInt(blockBits.W)
  val readable = Bool()
}

private[xiangshan] class LldpTrigger(implicit p: Parameters) extends DCacheBundle {
  val pc = UInt(VAddrBits.W)
  val context = UInt(L1TemporalPrefetcher.ContextBits.W)
  val offset = UInt(blockOffBits.W)
  val dataType = new LldpDataType
  val source = UInt(LldpValueSource.getWidth.W)
  val depth = Bool()
}

private[xiangshan] class LldpPrefetchResult(implicit p: Parameters) extends DCacheBundle {
  val trigger = new LldpTrigger
  val mshr = UInt(chisel3.util.log2Up(cfg.nMissEntries).W)
  val allocated = Bool()
  val merged = Bool()
  val fromLldp = Bool()
  val cacheHit = Bool()
  val paddr = UInt(PAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
}

private[xiangshan] class LldpPrefetchHit(implicit p: Parameters) extends DCacheBundle {
  val trigger = new LldpTrigger
  val data = Valid(UInt(XLEN.W))
  val source = LldpValueSource()
}
