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
import org.chipsalliance.cde.config.Parameters

class DbpLocation(implicit p: Parameters) extends DCacheBundle {
  val set = UInt(log2Up(nSets).W)
  val way = UInt(nWays.W)
}

/** One committed MainPipe S3 operation. A refill can evict and install in the same way. */
class DbpMainPipeIO(implicit p: Parameters) extends DCacheBundle {
  val location = new DbpLocation
  val storeHit = Bool()
  val fullStoreHit = Bool()
  val readableRefill = Bool()
  val replace = Bool()
  val remove = Bool()
}

class DbpCacheEvents(implicit p: Parameters) extends DCacheBundle {
  val main = new DbpMainPipeIO
  val refillFullOverwrite = Bool()
  val loads = Vec(LoadPipelineWidth, Valid(new DbpLocation))
}

class DbpToSbufferIO(implicit p: Parameters) extends DCacheBundle {
  val enabled = Input(Bool())
  val dead = Output(Bool())
  val reuse = Output(Bool())
}

/** Global-L1 observes sampled ways only after a full store has reached L1D. */
class DbpCacheTracker(implicit p: Parameters) extends DCacheModule {
  private val groups = nSets / 32
  val io = IO(new Bundle {
    val events = Input(new DbpCacheEvents)
    val sbuffer = new DbpToSbufferIO
  })

  val resident = RegInit(0.U((groups * nWays).W))
  def ways(loc: DbpLocation): UInt =
    Cat((0 until groups).reverse.map(i => Mux(loc.set === (33 * i).U, loc.way, 0.U)))

  val main = io.events.main
  val selected = ways(main.location)
  val reads = io.events.loads.map(r => Mux(r.valid, ways(r.bits), 0.U)).reduce(_ | _)
  val used = reads | Mux(main.storeHit, selected, 0.U)
  val install = main.fullStoreHit || (main.readableRefill && io.events.refillFullOverwrite)
  val sb = io.sbuffer
  sb.dead := sb.enabled && main.replace && (resident & selected & ~used).orR
  sb.reuse := sb.enabled && (resident & used).orR

  // Resolve the previous occupant first. A full rewrite starts a fresh sample.
  when(!sb.enabled) {
    resident := 0.U
  }.otherwise {
    resident := (resident & ~used & ~Mux(main.remove, selected, 0.U)) |
      Mux(install, selected, 0.U)
  }
}

/** Sbuffer-local prediction snapshots and global confidence. */
class StoreDbp(implicit p: Parameters) extends DCacheModule {
  require(blockBytes == 64 && nSets >= 64 && nSets <= 256)
  val io = IO(new Bundle {
    val enabled = Input(Bool())
    val write = Input(UInt(StoreBufferSize.W))
    val cache = Flipped(new DbpToSbufferIO)
    val allow = Output(UInt(StoreBufferSize.W))
    val dead = Output(Bool())
    val reuse = Output(Bool())
  })

  val confidence = RegInit(0.U(2.W))
  val allow = RegInit(0.U(StoreBufferSize.W))
  io.allow := allow

  io.cache.enabled := io.enabled
  io.dead := io.cache.dead
  io.reuse := io.cache.reuse

  // Open policy snapshots confidence for every SQ write, including sampled sets.
  when(!io.enabled) {
    allow := 0.U
  }.otherwise {
    allow := (allow & ~io.write) | Mux(confidence.andR, io.write, 0.U)
  }
  when(!io.enabled || io.reuse) {
    confidence := 0.U
  }.elsewhen(io.dead && !confidence.andR) {
    confidence := confidence + 1.U
  }
}
