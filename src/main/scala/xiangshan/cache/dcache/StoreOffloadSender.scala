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
* MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
*
* See the Mulan PSL v2 for more details.
***************************************************************************************/

package xiangshan.cache

import chisel3._
import chisel3.util._
import freechips.rocketchip.tilelink._
import org.chipsalliance.cde.config.Parameters
import utility.{MemReqSource, ReqSourceKey, XSPerfAccumulate}
import xscache.common.{AliasKey, PrefetchKey}
import xscache.coupledL2.{IsKeywordKey, MemBackTypeMM, MemPageTypeNC, StoreOffloadPreferLLCKey, VaddrKey}

class StoreOffloadRequest(implicit p: Parameters) extends DCacheBundle {
  val id = UInt(reqIdWidth.W)
  val paddr = UInt(PAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
  val preferLLC = Bool()
}

class StoreOffloadResponse(implicit p: Parameters) extends DCacheBundle {
  val id = UInt(reqIdWidth.W)
  val denied = Bool()
}

class StoreOffloadRead(implicit p: Parameters) extends DCacheBundle {
  val id = UInt(reqIdWidth.W)
  val beat = UInt(math.max(1, log2Ceil(blockBytes * 8 / l1BusDataWidth)).W)
}

/** Directions are from DCache to Sbuffer. Data ownership remains in Sbuffer. */
class StoreOffloadIO(implicit p: Parameters) extends DCacheBundle {
  val classified = Valid(UInt(reqIdWidth.W))
  val send = Vec(numMemChannels, Flipped(Decoupled(new StoreOffloadRequest)))
  val read = Vec(numMemChannels, ValidIO(new StoreOffloadRead))
  val data = Input(Vec(numMemChannels, UInt(l1BusDataWidth.W)))
  val sent = Vec(numMemChannels, Valid(UInt(reqIdWidth.W)))
  val done = Decoupled(new StoreOffloadResponse)
  // Sbuffer returns the address selected by done.bits.id for denied-error reporting.
  val donePAddr = Input(UInt(PAddrBits.W))
}

/** One message descriptor and a beat counter; no full-line data copy. */
class StoreOffloadSender(edge: TLEdgeOut)(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle {
    val req = Flipped(Decoupled(new StoreOffloadRequest))
    val wfiReq = Input(Bool())
    val read = ValidIO(new StoreOffloadRead)
    val data = Input(UInt(l1BusDataWidth.W))
    val a = Decoupled(new TLBundleA(edge.bundle))
    val sent = Valid(UInt(reqIdWidth.W))
  })
  private val beats = blockBytes / edge.manager.beatBytes
  require(beats > 0 && isPow2(beats))
  require(edge.bundle.dataBits == l1BusDataWidth)
  val busy = RegInit(false.B)
  val descriptor = Reg(new StoreOffloadRequest)
  val beat = RegInit(0.U(math.max(1, log2Ceil(beats)).W))
  // Freeze new descriptors during WFI. A descriptor already accepted must finish sending.
  io.req.ready := !busy && !io.wfiReq
  when(io.req.fire) {
    assert(io.req.bits.paddr(blockOffBits - 1, 0) === 0.U)
    assert(io.req.bits.id < StoreBufferSize.U)
    descriptor := io.req.bits
    busy := true.B
    beat := 0.U
  }
  io.read.valid := busy
  io.read.bits.id := descriptor.id
  io.read.bits.beat := beat
  val (legal, put) = edge.Put(storeOffloadSourceBase.U(edge.bundle.sourceBits.W) + descriptor.id,
    descriptor.paddr, blockOffBits.U, io.data)
  io.a.valid := busy
  io.a.bits := put
  io.a.bits.user := 0.U.asTypeOf(io.a.bits.user)
  io.a.bits.echo := 0.U.asTypeOf(io.a.bits.echo)
  io.a.bits.user.lift(AliasKey).foreach(_ := get_alias(descriptor.vaddr))
  io.a.bits.user.lift(VaddrKey).foreach(_ := descriptor.vaddr >> blockOffBits)
  io.a.bits.user.lift(StoreOffloadPreferLLCKey).foreach(_ := descriptor.preferLLC)
  io.a.bits.user.lift(PrefetchKey).foreach(_ := false.B)
  io.a.bits.user.lift(ReqSourceKey).foreach(_ := MemReqSource.CPUStoreData.id.U)
  io.a.bits.user.lift(MemBackTypeMM).foreach(_ := true.B)
  io.a.bits.user.lift(MemPageTypeNC).foreach(_ := false.B)
  io.a.bits.echo.lift(IsKeywordKey).foreach(_ := false.B)
  io.sent.valid := io.a.fire && beat === (beats - 1).U
  io.sent.bits := descriptor.id
  when(io.a.valid) { assert(legal) }
  when(io.a.fire) {
    beat := beat + 1.U
    when(io.sent.valid) { busy := false.B }
  }
  XSPerfAccumulate("store_offload_a_beats", io.a.fire)
  XSPerfAccumulate("store_offload_a_stall", io.a.valid && !io.a.ready)
}
