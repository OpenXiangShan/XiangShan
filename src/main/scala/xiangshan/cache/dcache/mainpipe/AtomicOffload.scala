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

class AtomicOffloadCodec(link: TLBundleParameters)(implicit p: Parameters) extends DCacheModule {
  require(link.dataBits == 256 && wordBytes == 8 && blockBytes == 64)
  val io = IO(new Bundle {
    val entry = Flipped(Valid(new MissReqWoStoreData))
    val source = Input(UInt(log2Up(cfg.nMissEntries).W))
    val sent = Input(Bool())
    val received = Input(Bool())
    val request = Decoupled(new TLBundleA(link))
    val channel = Output(UInt(memChannelBits.W))
    val ack = Vec(numMemChannels, Flipped(Decoupled(new TLBundleD(link))))
    val result = Decoupled(new AtomicOffloadResult)
  })

  val req = io.entry.bits
  val offset = AtomicBeat.offset(req.word_idx, req.amo_mask)
  val lane = offset(4, 0)
  val lgSize = AtomicBeat.size(req.amo_mask)
  val packet = WireDefault(0.U.asTypeOf(new TLBundleA(link)))
  packet.source := io.source
  packet.address := get_block_addr(req.addr) | offset
  packet.size := lgSize
  packet.opcode := AtomicBeat.opcode(req.cmd)
  packet.param := AtomicBeat.param(req.cmd)
  packet.mask := AtomicBeat.byteMask(lane, lgSize)
  packet.data := Mux(req.cmd === M_XLR, 0.U, AtomicBeat.payload(req.cmd, req.amo_data, req.amo_cmp, lane, lgSize))
  packet.user(ExclusiveKey) := AtomicBeat.exclusive(req.cmd)
  packet.user.lift(ReqSourceKey).foreach(_ := MemReqSource.CPUAtomicData.id.U)
  packet.user.lift(AliasKey).foreach(_ := req.vaddrAlias)
  packet.user.lift(VaddrKey).foreach(_ := req.vaddr(VAddrBits - 1, blockOffBits))
  packet.user.lift(PCKey).foreach(_ := req.pc)
  packet.user.lift(MemBackTypeMM).foreach(_ := true.B)

  when(io.request.valid) {
    assert(req.isOffload)
    assert(isAMO(req.cmd) || req.cmd === M_XLR || req.cmd === M_XSC)
    assert(req.amo_mask.orR && PopCount(req.amo_mask) === UIntToOH(lgSize, 5))
    assert((lane & (UIntToOH(lgSize, 5) - 1.U)) === 0.U)
    assert(req.amo_mask === AtomicBeat.byteMask(offset(2, 0), lgSize))
    assert((lgSize === 4.U) === isAMOCASQ(req.cmd))
    when(req.cmd === M_XLR || req.cmd === M_XSC) { assert(lgSize === 2.U || lgSize === 3.U) }
  }

  val cmd = req.cmd
  io.channel := selectChannel(packet.address, packet.source)
  io.request.valid := io.entry.valid && !io.sent
  io.request.bits := packet
  val waiting = io.entry.valid && io.sent && !io.received
  val sc = cmd === M_XSC
  val expected = Mux(sc, TLMessages.AccessAck, TLMessages.AccessAckData)
  for ((port, channel) <- io.ack.zipWithIndex) {
    val matches = io.channel === channel.U && port.bits.source === packet.source &&
      port.bits.opcode === expected && port.bits.size === packet.size && port.bits.param === 0.U
    port.ready := waiting && matches
    when(port.valid) { assert(matches && (waiting || io.request.fire)) }
  }
  val accepted = VecInit(io.ack.map(_.fire))
  assert(PopCount(accepted) <= 1.U)
  val reply = Mux1H(accepted, io.ack.map(_.bits))
  val result = Reg(new AtomicOffloadResult)
  when(accepted.asUInt.orR) {
    result.cmd := cmd
    result.addr := get_block_addr(req.addr)
    result.resp := 0.U.asTypeOf(new MainPipeResp)
    result.resp.source := AMO_SOURCE.U
    result.resp.offloaded := true.B
    result.resp.miss_id := packet.source
    result.resp.data := AtomicBeat.window(reply.data, packet.address(4, 0), isAMOCASQ(cmd))
    result.resp.tl_error.tl_denied := reply.denied
    result.resp.tl_error.tl_corrupt := reply.corrupt
    result.resp.error := reply.denied || reply.corrupt
    when(sc) {
      val hardwareError = reply.user.lift(ScHwErrorKey).getOrElse(false.B)
      val success = reply.user.lift(ScSuccessKey).getOrElse(false.B) && !reply.denied && !hardwareError
      assert(!reply.corrupt && !(reply.denied && hardwareError))
      result.resp.error := hardwareError || reply.denied
      result.resp.data := !success
      result.resp.id := success
    }
  }
  io.result.valid := io.entry.valid && io.received
  io.result.bits := result
  assert(!io.received || io.sent)
}
