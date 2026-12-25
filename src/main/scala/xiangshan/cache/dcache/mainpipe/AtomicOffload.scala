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

  def requireSupported(edges: Seq[TLEdgeOut]): Unit = if (enabled) {
    require(edges.nonEmpty, "DCache atomic offload requires a private L2 link")
    for ((edge, channel) <- edges.zipWithIndex) {
      val link = s"DCache atomic offload channel $channel"
      val manager = edge.manager
      require(edge.bundle.dataBits == 256, s"$link requires 256-bit data, got ${edge.bundle.dataBits}")
      require(edge.bundle.requestFields.exists(_.key == ExclusiveKey), s"$link requires ExclusiveKey")
      if (amo) {
        require(manager.allSupportArithmetic.contains(arithmetic),
          s"$link requires ArithmeticData $arithmetic, got ${manager.allSupportArithmetic}")
        require(manager.allSupportLogical.contains(cas),
          s"$link requires LogicalData $cas for AMO/CAS, got ${manager.allSupportLogical}")
      }
      if (lrsc) {
        val keys = edge.bundle.responseFields.map(_.key)
        val sizes = TransferSizes(4, 8)
        require(keys.contains(ScSuccessKey), s"$link requires ScSuccessKey")
        require(keys.contains(ScHwErrorKey), s"$link requires ScHwErrorKey")
        require(manager.allSupportGet.contains(sizes), s"$link requires Get $sizes, got ${manager.allSupportGet}")
        require(manager.allSupportPutFull.contains(sizes),
          s"$link requires PutFullData $sizes, got ${manager.allSupportPutFull}")
      }
    }
  }
}

object AtomicBeat extends MemoryOpConstants {
  def exclusive(cmd: UInt): Bool = cmd === M_XLR || cmd === M_XSC || isAMOCAS(cmd)

  def opcode(cmd: UInt): UInt = Mux(cmd === M_XLR, TLMessages.Get,
    Mux(cmd === M_XSC, TLMessages.PutFullData,
      Mux(isAMOArithmetic(cmd), TLMessages.ArithmeticData, TLMessages.LogicalData)))

  def param(cmd: UInt): UInt = MuxLookup(cmd, Mux(isAMOCAS(cmd), TLAtomics.SWAP, 0.U))(Seq(
    M_XA_ADD -> TLAtomics.ADD,
    M_XA_MIN -> TLAtomics.MIN,
    M_XA_MAX -> TLAtomics.MAX,
    M_XA_MINU -> TLAtomics.MINU,
    M_XA_MAXU -> TLAtomics.MAXU,
    M_XA_XOR -> TLAtomics.XOR,
    M_XA_OR -> TLAtomics.OR,
    M_XA_AND -> TLAtomics.AND,
    M_XA_SWAP -> TLAtomics.SWAP
  ))

  def operand(data: UInt, mask: UInt): UInt = Fill(2, data) & FillInterleaved(8, mask)

  def payload(cmd: UInt, data: UInt, compare: UInt, lane: UInt, lgSize: UInt): UInt = {
    val target = operand(data, byteMask(lane, lgSize))
    val partner = lane ^ UIntToOH(lgSize, 5)
    val expected = operand(compare, byteMask(partner, lgSize))
    Mux(isAMOCAS(cmd), target | expected, target)
  }

  def size(mask: UInt): UInt = OHToUInt(PopCount(mask))

  def offset(wordIndex: UInt, mask: UInt): UInt = Cat(wordIndex, PriorityEncoder(mask(7, 0)))

  def byteMask(lane: UInt, lgSize: UInt): UInt = {
    val masks = VecInit((0 to 4).map(size => ((BigInt(1) << (1 << size)) - 1).U(32.W)))
    (masks(lgSize) << lane)(31, 0)
  }

  def window(data: UInt, lane: UInt, quad: Bool): UInt = {
    val words = data.asTypeOf(Vec(4, UInt(64.W)))
    val pairs = data.asTypeOf(Vec(2, UInt(128.W)))
    Mux(quad, pairs(lane(4)), words(lane(4, 3)))
  }
}

class AtomicOffloadResult(implicit p: Parameters) extends DCacheBundle {
  val resp = new MainPipeResp
  val cmd = UInt(M_SZ.W)
  val addr = UInt(PAddrBits.W)
}
