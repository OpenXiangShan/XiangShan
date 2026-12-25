package xiangshan.cache

import chisel3._
import chisel3.util._
import freechips.rocketchip.diplomacy.TransferSizes
import freechips.rocketchip.tilelink.{TLAtomics, TLBundleA, TLBundleD, TLBundleParameters, TLEdgeOut, TLMessages}
import org.chipsalliance.cde.config.Parameters
import utility.{MemReqSource, ReqSourceKey}
import xscache.common.AliasKey
import xscache.coupledL2.{ExclusiveKey, MemBackTypeMM, PCKey, ScHwErrorKey, ScSuccessKey, VaddrKey}

case class AtomicOffloadCaps(amo: Boolean = false, lrsc: Boolean = false) {
  val enabled = amo || lrsc
  val arithmetic = if (amo) TransferSizes(1, 8) else TransferSizes.none
  val logical = arithmetic
  val cas = if (amo) TransferSizes(1, 16) else TransferSizes.none
}
