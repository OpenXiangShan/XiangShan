/***************************************************************************************
* Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
* Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
* Copyright (c) 2020-2021 Peng Cheng Laboratory
*
* XiangShan is licensed under Mulan PSL v2.
* You can use this software according to the terms and conditions of the Mulan PSL v2.
* You may obtain a copy of Mulan PSL v2 at:
*          http://license.coscl.org.cn/MulanPSL2
*
* THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
* EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
* MERCHANTABILITY OR FITNESS FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/
package xiangshan.mem

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility._
import xiangshan._
import xiangshan.backend.rob.RobPtr
import xiangshan.mem.Bundles.MmioMetaBundle

class ActiveMmioStatusEntry(implicit p: Parameters) extends XSBundle {
  val valid     = Bool()
  val pending   = Bool()
  val robIdx    = new RobPtr
  val paddr     = UInt(PAddrBits.W)
  val mmioMeta  = new MmioMetaBundle
}

class ActiveMmioQueue(implicit p: Parameters) extends XSModule {
  val io = IO(new Bundle() {
    // mmio req to uncache
    val redirect = Flipped(Valid(new Redirect))
    // mmio resp from uncache
    val mmioAccepted = Flipped(ValidIO(new RobPtr))
    val deq = Flipped(DecoupledIO(new RobPtr))
    val scanFromLsq = Flipped(new ActiveMmioScanIO)
  })

  val entries = RegInit(VecInit(Seq.fill(ActiveMmioSize)(0.U.asTypeOf(new ActiveMmioStatusEntry))))

  val validVec = VecInit(entries.map(_.valid))
  val full = validVec.asUInt.andR
  val empty = !validVec.asUInt.orR

  val pendingIdx = Reg(UInt(log2Up(ActiveMmioSize).W))
  val pendingValid = RegInit(false.B)
  io.scanFromLsq.req.ready := !full

  /**
    * Scan active MMIO requests.
    *
    * channel != 0: requests can run in parallel when no active entry has the same channel.
    * channel == 0: requests can run in parallel when no active channel-0 entry has the same region.
    */

  val scanOrder = io.scanFromLsq.req.bits.mmioMeta.order
  val scanChannel = io.scanFromLsq.req.bits.mmioMeta.channel
  val scanRegion = io.scanFromLsq.req.bits.mmioMeta.region
  val scanPA = io.scanFromLsq.req.bits.paddr

  val scanPaConflictVec = VecInit(entries.map { entry =>
    entry.valid && entry.paddr === scanPA
  })
  val scanConflictVec = VecInit(entries.map { entry =>
    entry.valid && entry.mmioMeta.order && Mux(
      scanChannel === 0.U,
      entry.mmioMeta.channel === 0.U && entry.mmioMeta.region === scanRegion,
      entry.mmioMeta.channel === scanChannel
    )
  })
  val mmioCanSend = Mux(
    !scanPaConflictVec.asUInt.orR,
    Mux(scanOrder, !scanConflictVec.asUInt.orR, true.B),
    false.B
  )

  val scanReqValid = RegInit(false.B)
  val scanReq = Reg(new ActiveMmioScanReqIO)
  val scanReqCanSend = RegInit(false.B)

  val scanReqFire = io.scanFromLsq.req.fire
  when (scanReqFire) {
    scanReq := io.scanFromLsq.req.bits
    scanReqCanSend := mmioCanSend
  }
  scanReqValid := scanReqFire

  io.scanFromLsq.resp.valid := scanReqValid
  io.scanFromLsq.resp.bits.mmioCanSend := scanReqCanSend
  io.scanFromLsq.resp.bits.robIdx := scanReq.robIdx
  io.scanFromLsq.resp.bits.isLoad := scanReq.isLoad
  io.scanFromLsq.empty := empty
  // io.scanFromLsq.full := full

  /** Enqueue a strong-order MMIO request after it is allowed to enter uncacheBuffer. */
  val freeVec = VecInit(entries.map(entry => !entry.valid))
  val (freeIdx, hasFreeEntry) = PriorityEncoderWithFlag(freeVec)
  val enqDuplicateVec = VecInit(entries.map(entry => entry.valid && entry.robIdx === scanReq.robIdx))
  val doPending = scanReqValid && scanReqCanSend && !scanReq.robIdx.needFlush(io.redirect)
  // io.enq.ready := hasFreeEntry
  when (doPending) {
    entries(freeIdx).pending  := true.B
    entries(freeIdx).valid    := false.B
    entries(freeIdx).mmioMeta := scanReq.mmioMeta
    entries(freeIdx).robIdx   := scanReq.robIdx
    entries(freeIdx).paddr    := scanReq.paddr
    pendingIdx                := freeIdx
    pendingValid              := true.B
  }

  val pendingMatch = pendingValid && entries(pendingIdx).pending && io.mmioAccepted.valid &&
                     entries(pendingIdx).robIdx === io.mmioAccepted.bits
  val pendingFlush = pendingValid && entries(pendingIdx).pending &&
                     entries(pendingIdx).robIdx.needFlush(io.redirect)

  when(pendingMatch) {
    entries(pendingIdx).pending := false.B
    entries(pendingIdx).valid   := true.B
    pendingValid                := false.B
  }
  // only pending entry can flush
  when(pendingFlush) {
    entries(pendingIdx).pending := false.B
    entries(pendingIdx).valid   := false.B
    pendingValid                := false.B
  }

  /** Dequeue by robIdx when the corresponding uncache response returns. */
  val deqMatchVec = VecInit(entries.map(entry => entry.valid && entry.robIdx === io.deq.bits))

  io.deq.ready := true.B
  
  for (i <- 0 until ActiveMmioSize) {
    when ((io.deq.fire && deqMatchVec(i))) {
      entries(i).valid := false.B
    }
  }

  for (i <- 0 until ActiveMmioSize) {
    XSError(entries(i).valid && entries(i).pending, "ActiveMmioQueue: entry both pending and valid\n")
  }
  XSError(PopCount(VecInit(entries.map(_.pending)).asUInt) > 1.U, "ActiveMmioQueue: multiple pending entries\n")
  XSError(io.mmioAccepted.valid && !pendingMatch, "ActiveMmioQueue: mmioAccepted without matching pending\n")
  XSError(doPending && enqDuplicateVec.asUInt.orR, "ActiveMmioQueue: duplicated robIdx enqueue\n")
  XSError(io.deq.fire && PopCount(deqMatchVec.asUInt) > 1.U, "ActiveMmioQueue: duplicated robIdx in active MMIO table\n")
}
