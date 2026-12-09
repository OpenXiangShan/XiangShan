package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xscache.tpmeta.{TPMetaCachePort, TPMetaLineCodec, TPMetaTarget}
import xiangshan.mem.prefetch.temporal.TPPolicy._

object TPFixedCachePayload {
  val ownerBits = directorySlotBits + generationBits
}

private[prefetch] class TPFixedCachePayload(lineBits: Int, aliasBits: Int, blockBytes: Int, locationBits: Int,
    asynchronousEvictions: Boolean = false)(implicit p: Parameters) extends Module {
  require(locationBits > 0 && locationBits <= TPPoolRef.slotBits)
  private val codec = new TPMetaLineCodec(blockBytes, lineBits, aliasBits, generationBits,
    minimumRecordLength, TPAddress.maxRecordLength, compactOffsetBits)
  val io = IO(new Bundle {
    val payload = new TPPayloadPort(lineBits, aliasBits, remote = true, asynchronousEvictions = asynchronousEvictions)
    val cache = Flipped(new TPMetaCachePort(lineBits, TPFixedCachePayload.ownerBits, codec.blockBits,
      if (asynchronousEvictions) locationBits else 0))
  })

  private val request = io.payload.requestFromMeta
  private val reply = io.payload.resultToMeta
  private val cacheRequest = io.cache.request
  private val cacheReply = io.cache.result
  private val owner = request.bits.owner.get
  private val ownerTag = Cat(owner.slot, owner.generation)
  private val targets = Wire(Vec(TPAddress.maxRecordLength, new TPMetaTarget(lineBits, aliasBits)))
  for ((out, in) <- targets.zip(request.bits.targets)) {
    out.line := in.line
    out.alias := in.alias
  }
  private val encoded = codec.encode(request.bits.trigger, owner.generation, request.bits.length, targets)
  private val legalRequest = !request.bits.install || encoded.valid

  private val busy = RegInit(false.B)
  private val trigger = RegEnable(request.bits.trigger, request.fire)
  private val install = RegEnable(request.bits.install, request.fire)
  private val pendingOwner = RegEnable(ownerTag, request.fire)
  private val pendingLength = RegEnable(request.bits.length, request.fire)
  private val pendingCompact = RegEnable(encoded.bits(0), request.fire)
  private val rejected = RegEnable(!legalRequest, request.fire)

  cacheRequest.valid := request.valid && !busy && legalRequest
  cacheRequest.bits.line := request.bits.trigger
  cacheRequest.bits.owner := ownerTag
  cacheRequest.bits.write := request.bits.install
  cacheRequest.bits.data := Mux(request.bits.install, encoded.bits, 0.U)
  request.ready := !busy && (!legalRequest || cacheRequest.ready)
  when(request.fire) { busy := true.B }
  when(reply.fire) { busy := false.B }

  private val decoded = codec.decode(trigger, cacheReply.bits.data)
  private val matched = cacheReply.bits.owner === pendingOwner && cacheReply.bits.write === install
  private val validData = decoded.valid && decoded.bits.owner === pendingOwner(generationBits - 1, 0)
  private val location = trigger(locationBits - 1, 0)
  private val evicted = reply.bits.evictedOwner.get
  reply.valid := busy && (rejected || cacheReply.valid)
  reply.bits.success := !rejected && matched && cacheReply.bits.success && (install || validData)
  reply.bits.ref.slot := location
  reply.bits.ref.compact := Mux(install, pendingCompact, decoded.bits.compact)
  reply.bits.ref.lengthCode := Mux(install, pendingLength, decoded.bits.length) - minimumRecordLength.U
  for ((out, in) <- reply.bits.targets.zip(decoded.bits.targets)) {
    out.line := in.line
    out.alias := in.alias
  }
  evicted.valid := install && reply.bits.success && cacheReply.bits.evictedOwner.valid
  evicted.bits.ref.slot := cacheReply.bits.evictedOwner.bits >> generationBits
  evicted.bits.ref.generation := cacheReply.bits.evictedOwner.bits(generationBits - 1, 0)
  evicted.bits.location := location
  cacheReply.ready := busy && !rejected && reply.ready
  io.cache.eviction.zip(io.payload.evictionToMeta).foreach { case (notice, toMeta) =>
    toMeta.valid := notice.valid
    notice.ready := toMeta.ready
    toMeta.bits.ref.slot := notice.bits.owner >> generationBits
    toMeta.bits.ref.generation := notice.bits.owner(generationBits - 1, 0)
    toMeta.bits.location := notice.bits.location
  }

  when(cacheReply.valid) { assert(busy && !rejected && matched) }
  XSPerfAccumulate("tp_remote_install", reply.fire && install && reply.bits.success)
  XSPerfAccumulate("tp_remote_read", reply.fire && !install && reply.bits.success)
  XSPerfAccumulate("tp_remote_read_reject", reply.fire && !install && !reply.bits.success)
  XSPerfAccumulate("tp_remote_encoding_reject", request.fire && !legalRequest)
  XSPerfAccumulate("tp_remote_wait_grant", cacheRequest.valid && !cacheRequest.ready)
  XSPerfAccumulate("tp_remote_wait_result", busy && !rejected && !cacheReply.valid)
}
