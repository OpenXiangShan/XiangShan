package xiangshan.cache

import chisel3._
import org.chipsalliance.cde.config.Parameters

private[xiangshan] class MissTrackResident(implicit p: Parameters) extends DCacheBundle {
  val paddr = UInt(PAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
  val way = UInt(nWays.W)
}

private[xiangshan] class MissTrackInvalidate(implicit p: Parameters) extends DCacheBundle {
  val idx = UInt(idxBits.W)
  val way = UInt(nWays.W)
}

private[xiangshan] class MissTrackLoadResult(implicit p: Parameters) extends MissTrackResident {
  val hit = Bool()
}
