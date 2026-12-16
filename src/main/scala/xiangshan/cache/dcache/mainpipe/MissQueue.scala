/***************************************************************************************
* Copyright (c) 2020-2021 Institute of Computing Technology, Chinese Academy of Sciences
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
*
*
* Acknowledgement
*
* This implementation is inspired by several key papers:
* [1] David Kroft. "[Lockup-free instruction fetch/prefetch cache organization.]
* (https://dl.acm.org/doi/10.5555/800052.801868)" 8th Annual Symposium on Computer Architecture (ISCA). 1981.
***************************************************************************************/

package xiangshan.cache

import chisel3._
import chisel3.experimental.dataview._
import chisel3.util._
import xscache.coupledL2.{IsKeywordKey, MemBackTypeMM, MemPageTypeNC, PCKey, VaddrKey}
import difftest._
import freechips.rocketchip.tilelink._
import xscache.common.{AliasKey, DirtyKey, PrefetchKey}
import org.chipsalliance.cde.config.Parameters
import utility._
import xiangshan._
import xiangshan.mem.LqPtr
import xiangshan.mem.prefetch._
import xiangshan.mem.trace._
import xiangshan.mem.Bundles.SbufferForwardReq
import freechips.rocketchip.util.UIntToAugmentedUInt

class MissReqWoStoreData(implicit p: Parameters) extends DCacheBundle {
  val source = UInt(sourceTypeWidth.W)
  val pf_source = UInt(L1PfSourceBits.W)
  val cmd = UInt(M_SZ.W)
  val addr = UInt(PAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
  // Computed before the producer's request register and carried with vaddr.
  // MissQueue comparisons must not re-hash a registered address on the A path.
  val vaddrAlias = UInt(math.max(1, blockOffBits + idxBits - pgIdxBits).W)
  val vaddrSet = UInt((DCacheAboveIndexOffset - DCacheSetOffset).W)
  val pc = UInt(VAddrBits.W)

  val lqIdx = new LqPtr
  // store
  val full_overwrite = Bool()

  // amo
  val word_idx = UInt(log2Up(blockWords).W)
  val amo_data   = UInt(QuadWordBits.W)
  val amo_mask   = UInt(QuadWordBytes.W)
  val amo_cmp    = UInt(QuadWordBits.W) // data to be compared in AMOCAS

  val req_coh = new ClientMetadata
  val id = UInt(reqIdWidth.W)

  /**
    * isBtoT is used to mark whether the current request requires BtoT permission.
    * When the number of BtoT-occupied ways in the same set exceeds nWays-2,
    * new BtoT requests for that set are blocked (via occupy_fail -> LoadPipe cancel).
    * Non-BtoT requests are not affected.
    */
  val isBtoT = Bool()
  /**
    * The way isBtoT requests to occupy
    */
  val occupy_way = UInt(nWays.W)

  // Enqueue logic uses req.valid && !cancel && !wbq_block_miss_req
  //
  // cancel is usually ready later than req.valid and is driven by whoever builds the MissReq:
  // - LoadPipe: io.lsu.s2_kill (dcacheKill: flush, exceptions incl. PMP-related faults, uncache, ...),
  //   plus s2_tag_error and s2_btot_occupy_fail
  // - StorePipe: io.lsu.s2_kill
  // - MainPipe (miss): s2_grow_perm_fail
  val cancel = Bool()

  // Req source decode
  // Note that req source is NOT cmd type
  // For instance, a req which isFromPrefetch may have R or W cmd
  def isFromLoad = source === LOAD_SOURCE.U
  def isFromStore = source === STORE_SOURCE.U
  def isFromAMO = source === AMO_SOURCE.U
  def isFromPrefetch = source >= DCACHE_PREFETCH_SOURCE.U
  def isPrefetchWrite = source === DCACHE_PREFETCH_SOURCE.U && cmd === MemoryOpConstants.M_PFW
  def isPrefetchRead = source === DCACHE_PREFETCH_SOURCE.U && cmd === MemoryOpConstants.M_PFR
  def hit = req_coh.isValid()
}

class MissReqStoreData(implicit p: Parameters) extends DCacheBundle {
  // Cache-line payload shared by the store and refill interfaces.
  // The mask has one bit per byte.
  val store_data = UInt((cfg.blockBytes * 8).W)
  val store_mask = UInt(cfg.blockBytes.W)
}

class MissQueueRefillInfo(implicit p: Parameters) extends MissReqStoreData {
  // refill_info for mainpipe req awake
  val miss_param = UInt(TLPermissions.bdWidth.W)
  val miss_dirty = Bool()
  val error      = new TLError()
  val refill_latency = UInt(LATENCY_WIDTH.W)
}

class MissReq(implicit p: Parameters) extends MissReqWoStoreData {
  val specMissEligible = Bool() // LoadPipe S2 confirmed a clean tag miss.
  // The producer holds this payload through S2. A confirmed store writes
  // data and mask on the same edge as the entry metadata.
  val store_data = UInt((cfg.blockBytes * 8).W)
  val store_mask = UInt(cfg.blockBytes.W)

  def toMissReqStoreData(): MissReqStoreData = {
    val out = Wire(new MissReqStoreData)
    out.store_data := store_data
    out.store_mask := store_mask
    out
  }

  def toMissReqWoStoreData(): MissReqWoStoreData = {
    this.viewAsSupertype(new MissReqWoStoreData)
  }
}

class MissResp(implicit p: Parameters) extends DCacheBundle {
  val id = UInt(log2Up(cfg.nMissEntries).W)
  // cache miss request is handled by miss queue, either merged or newly allocated
  val handled = Bool()
  // cache req missed, merged into one of miss queue entries
  // i.e. !miss_merged means this access is the first miss for this cacheline
  val merged = Bool()
}

class MissQueueBlockReqBundle(implicit p: Parameters) extends XSBundle {
  val addr = UInt(PAddrBits.W)
  val vaddr = UInt(VAddrBits.W)
}

class MissQueueBlockIO(implicit p: Parameters) extends XSBundle {
  val req = ValidIO(new MissQueueBlockReqBundle)
  val block = Input(Bool())
}

// The producer keeps the wide payload through S2. Only control and the
// physical line need to cross the allocator's S1/S2 boundary.
class MissQueueS1Req(implicit p: Parameters) extends DCacheBundle {
  val addr = UInt(PAddrBits.W)
  val alias = UInt(math.max(1, blockOffBits + idxBits - pgIdxBits).W)
  val source = UInt(sourceTypeWidth.W)
  val cmd = UInt(M_SZ.W)

  def isPrefetch: Bool = source >= DCACHE_PREFETCH_SOURCE.U
}

class MissReqPipeRegBundle(reqNum: Int)(implicit p: Parameters) extends DCacheBundle {
  val req = new MissQueueS1Req
  val valid = Bool()
  val leader = UInt(log2Up(reqNum).W)
  val alloc = Bool()
  val merge = Bool()
  val mshr_id = UInt(log2Up(cfg.nMissEntries).W)
  val previewFired = Bool()
}

// Exactly one group leader may update an entry at the end of S2.
class MissEntryWrite(implicit p: Parameters) extends DCacheBundle {
  val req = new MissReq
  val alloc = Bool()
  val merge = Bool()
  val fabricOwned = Bool()
}

class CMOUnit(edge: TLEdgeOut)(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle() {
    val req = Flipped(DecoupledIO(new CMOReq))
    val req_chanA = DecoupledIO(new TLBundleA(edge.bundle))
    val resp_chanD = Flipped(DecoupledIO(new TLBundleD(edge.bundle)))
    val resp_to_lsq = DecoupledIO(new CMOResp)
    val wfi = Flipped(new WfiReqBundle)
    val channel_sel = Output(UInt(memChannelBits.W))  // Channel selection for dual-channel support
  })

  val s_idle :: s_sreq :: s_wresp :: s_lsq_resp :: Nil = Enum(4)
  val state = RegInit(s_idle)
  val state_next = WireInit(state)
  val req = RegEnable(io.req.bits, io.req.fire)
  val nderr = RegInit(false.B)
  val denied = RegInit(false.B)
  val corrupt = RegInit(false.B)
  val no_pending = RegInit(true.B)

  state := state_next

  switch (state) {
    is(s_idle) {
      when (io.req.fire) {
        state_next := s_sreq
        nderr := false.B
        denied := false.B
        corrupt := false.B
      }
    }
    is(s_sreq) {
      when (io.req_chanA.fire) {
        state_next := s_wresp
        no_pending := false.B
      }
    }
    is(s_wresp) {
      when (io.resp_chanD.fire) {
        state_next := s_lsq_resp
        nderr := io.resp_chanD.bits.denied || io.resp_chanD.bits.corrupt
        denied := io.resp_chanD.bits.denied
        corrupt := io.resp_chanD.bits.corrupt
        no_pending := true.B
      }
    }
    is(s_lsq_resp) {
      when (io.resp_to_lsq.fire) {
        state_next := s_idle
      }
    }
  }

  // Channel selection based on request address (same as MissEntry)
  private def selectChannel(addr: UInt): UInt = {
    if (hasDualChannel) {
      if (channelSelByAddr) get_block(addr)(memChannelBits - 1, 0)
      else 0.U(memChannelBits.W)
    } else {
      0.U(memChannelBits.W)
    }
  }
  io.channel_sel := Mux(RegNext(io.req.fire), selectChannel(req.address), 0.U)

  io.req.ready := state === s_idle

  io.req_chanA.valid := state === s_sreq && !io.wfi.wfiReq
  io.req_chanA.bits := edge.CacheBlockOperation(
    fromSource = (cfg.nMissEntries + 1).U,
    toAddress = req.address,
    lgSize = (log2Up(cfg.blockBytes)).U,
    opcode = req.opcode
  )._2

  io.resp_chanD.ready := state === s_wresp
  io.wfi.wfiSafe := GatedValidRegNext(no_pending && io.wfi.wfiReq)

  io.resp_to_lsq.valid := state === s_lsq_resp
  io.resp_to_lsq.bits.address := req.address
  io.resp_to_lsq.bits.nderr   := nderr
  io.resp_to_lsq.bits.denied  := denied
  io.resp_to_lsq.bits.corrupt := corrupt

  assert(!(state =/= s_idle && io.req.valid))
  assert(!(state =/= s_wresp && io.resp_chanD.valid))
}

class MissEntry(edge: TLEdgeOut, reqNum: Int)(implicit p: Parameters) extends DCacheModule {
  val io = IO(new Bundle() {
    val hartId = Input(UInt(hartIdLen.W))
    // MSHR ID
    val id = Input(UInt(log2Up(cfg.nMissEntries).W))
    val write = Input(new MissEntryWrite)
    val holdAcquire = Input(Bool())
    val secondary_ready = Output(Vec(reqNum, Bool()))

    val mem_acquire = DecoupledIO(new TLBundleA(edge.bundle))
    val mem_grant = Flipped(DecoupledIO(new TLBundleD(edge.bundle)))
    val mem_finish = DecoupledIO(new TLBundleE(edge.bundle))

    // ========== Dual-channel support ==========
    // Channel selection output
    val channel_sel = Output(UInt(memChannelBits.W))

    val queryME = Input(Vec(reqNum, Valid(new MissReqWoStoreData)))

    // send refill info to load queue, useless now
    val refill_to_ldq = ValidIO(new Refill)

    // replace pipe
    val l2_hint = Input(Valid(new L2ToL1Hint())) // Hint from L2 Cache

    // main pipe: amo miss
    val main_pipe_req = DecoupledIO(new MainPipeReq)
    val main_pipe_resp = Input(Bool())
    val main_pipe_refill_resp = Input(Bool())
    val main_pipe_replay = Input(Bool())
    val main_pipe_evict_BtoT_way = Input(Bool())
    val main_pipe_next_evict_way = Input(UInt(nWays.W))

    // for main pipe s2
    val refill_info = ValidIO(new MissQueueRefillInfo)
    val refill_train = ValidIO(new TrainReqBundle)

    val occupy_way = Output(UInt(nWays.W))

    // block probe
    val probe = Flipped(new MissQueueBlockIO)

    // block replace when release an addr valid in mshr
    val replace = Flipped(new MissQueueBlockIO)

    val req_addr = ValidIO(UInt(PAddrBits.W))
    val req_vaddr = ValidIO(UInt(VAddrBits.W))
    val req_isBtoT = Output(Bool())

    val req_hasStore = Output(Bool())

    val forwardInfo = Output(new MissEntryForwardIO)
    val l2_pf_store_only = Input(Bool())

    val perf_pending_prefetch = Output(Bool())
    val perf_pending_normal   = Output(Bool())

    val rob_head_query = new DCacheBundle {
      val vaddr = Input(UInt(VAddrBits.W))
      val query_valid = Input(Bool())

      val resp = Output(Bool())

      def hit(e_vaddr: UInt): Bool = {
        require(e_vaddr.getWidth == VAddrBits)
        query_valid && vaddr(VAddrBits - 1, DCacheLineOffset) === e_vaddr(VAddrBits - 1, DCacheLineOffset)
      }
    }

    val latency_monitor = new DCacheBundle {
      val load_miss_refilling  = Output(Bool())
      val store_miss_refilling = Output(Bool())
      val amo_miss_refilling   = Output(Bool())
      val pf_miss_refilling    = Output(Bool())
    }

    val prefetch_info = new DCacheBundle {
      val hit_prefetch = Vec(reqNum, Output(Bool()))
      val hit_pf_source = UInt(L1PfSourceBits.W)
    }
    val matched = Output(Bool())
    val l1Miss = Output(Bool())

    val wfi = Flipped(new WfiReqBundle)
  })

  val req = Reg(new MissReqWoStoreData)
  val req_primary_fire = Reg(new MissReqWoStoreData) // for perf use
  val req_store_mask = Reg(UInt(cfg.blockBytes.W))
  val req_valid = RegInit(false.B)
  val set = req.vaddrSet
  val evict_BtoT_way = RegInit(false.B)
  val alloc_is_store = RegInit(false.B)  // The alloc (first) req is a store req
  val hasStore = RegInit(false.B)
  // initial keyword
  val isKeyword = RegInit(false.B)

  // Route each MSHR to a fixed L1-L2 channel so A/D/E traffic stays on one path.
  private def selectChannel(addr: UInt, mshrId: UInt): UInt = {
    if (hasDualChannel) {
      if (channelSelByAddr) get_block(addr)(memChannelBits - 1, 0)
      else mshrId(memChannelBits - 1, 0)
    } else {
      0.U(memChannelBits.W)
    }
  }
  val channel_sel = Mux(req_valid, selectChannel(req.addr, io.id), 0.U)

  // Output channel selection
  io.channel_sel := channel_sel

  val writeReq = io.write.req
  val blockMatches = io.queryME.map(q => get_block(req.addr) === get_block(q.bits.addr))
  val input_req_is_prefetch = isPrefetch(writeReq.cmd)

  val s_acquire = RegInit(true.B)
  val s_grantack = RegInit(true.B)
  val s_mainpipe_req = RegInit(true.B)

  val w_grantfirst = RegInit(true.B)
  val w_grantlast = RegInit(true.B)
  val w_mainpipe_resp = RegInit(true.B)
  val w_refill_resp = RegInit(true.B)
  val w_l2hint = RegInit(true.B)

  val no_pending = RegInit(true.B)

  val mainpipe_req_fired = RegInit(true.B)

  val release_entry = s_grantack && w_mainpipe_resp && w_refill_resp

  val data_not_refilled = !w_grantfirst

  val error = RegInit(false.B)
  val denied = RegInit(false.B)
  val corrupt = RegInit(false.B)
  val prefetch = RegInit(false.B)
  val access = RegInit(false.B)

  val should_refill_data_reg =  Reg(Bool())
  val should_refill_data = WireInit(should_refill_data_reg)

  val should_replace = RegInit(false.B)

  val full_overwrite = Reg(Bool())

  val (_, _, refill_done, refill_count) = edge.count(io.mem_grant)
  val grant_param = Reg(UInt(TLPermissions.bdWidth.W))

  // refill data with store data, this reg will be used to store:
  // 1. store data (if needed), before l2 refill data
  // 2. store data and l2 refill data merged result (i.e. new cacheline taht will be write to data array)
  val refill_and_store_data = Reg(Vec(blockRows, UInt(rowBits.W)))
  // raw data refilled to l1 by l2
  val refill_data_raw = Reg(Vec(blockBytes/beatBytes, UInt(beatBits.W)))

  val refill_start_time = Reg(UInt(64.W))
  val refill_latency = Reg(UInt(LATENCY_WIDTH.W))

  val primary_fire = io.write.alloc
  val secondary_fire = io.write.merge
  val justAllocated = RegNext(primary_fire, false.B)
  assert(!primary_fire || !req_valid, "MSHR allocation requires a free entry")
  assert(!secondary_fire || req_valid, "MSHR merge requires a live entry")
  assert(!io.write.fabricOwned || primary_fire)
  assert(!primary_fire || !secondary_fire)

  val secondary_fired = RegInit(false.B)

  io.perf_pending_prefetch := req_valid && prefetch && !secondary_fired
  io.perf_pending_normal   := req_valid && (!prefetch || secondary_fired)

  io.rob_head_query.resp   := io.rob_head_query.hit(req.vaddr) && req_valid

  when (release_entry && req_valid) {
    req_valid := false.B
  }

  when (primary_fire) {
    req_valid := true.B

    req := writeReq.toMissReqWoStoreData()
    req.isBtoT := writeReq.isBtoT
    req.occupy_way := writeReq.occupy_way
    req.addr := get_block_addr(writeReq.addr)
    req_primary_fire := writeReq.toMissReqWoStoreData()
    evict_BtoT_way := false.B
    alloc_is_store := writeReq.isFromStore
    hasStore := writeReq.isFromStore
    // remove isKeyword logic
    isKeyword := false.B

    s_acquire := io.write.fabricOwned
    s_grantack := false.B
    s_mainpipe_req := false.B

    w_grantfirst := false.B
    w_grantlast := false.B
    w_l2hint := false.B
    mainpipe_req_fired := false.B

    no_pending := !io.write.fabricOwned

    req_store_mask := Mux(writeReq.isFromStore, writeReq.store_mask, 0.U)

    full_overwrite := writeReq.isFromStore && writeReq.full_overwrite

    when (!writeReq.isFromAMO) {
      w_refill_resp := false.B
    }

    when (writeReq.isFromAMO) {
      w_mainpipe_resp := false.B
    }

    should_refill_data_reg := writeReq.isFromLoad

    error := false.B
    denied := false.B
    corrupt := false.B
    prefetch := input_req_is_prefetch
    access := false.B
    secondary_fired := false.B

    refill_start_time := GTimer()
  }

  // Wire to hold updated data that has merged grant data (on grant.fire)
  val refill_and_store_data_update = Wire(Vec(blockRows, UInt(rowBits.W)))
  // All the logic of refill_and_store_data. There is a corner case to note: store-merge and grant.fire may happen at the same cycle.
  when (primary_fire && writeReq.isFromStore) {
    refill_and_store_data := VecInit(writeReq.store_data.grouped(rowBits))
  }.elsewhen (secondary_fire && writeReq.isFromStore) {
    for (i <- 0 until blockRows) {
      val store_mask_temp = writeReq.store_mask.grouped(rowBytes)(i).asBools
      val store_data_temp = (writeReq.store_data.grouped(8).grouped(rowBytes).toSeq)(i)
      refill_and_store_data(i) := VecInit((0 until rowBytes).map(k =>
        Mux(store_mask_temp(k), store_data_temp(k), refill_and_store_data_update(i).grouped(8)(k)))).asUInt
    }
  }.elsewhen (io.mem_grant.fire) {
    refill_and_store_data := refill_and_store_data_update
  }

  when (secondary_fire) {
    assert(writeReq.req_coh.state <= req.req_coh.state || (prefetch && !access))
    assert(!(writeReq.isFromAMO || req.isFromAMO))
    // use the most uptodate meta
    req.req_coh := writeReq.req_coh

    isKeyword := false.B
    assert(!writeReq.isFromPrefetch, "can not merge a prefetch req, late prefetch should always be ignored!")

    when (writeReq.isFromStore) {
      req := writeReq
      req.isBtoT := writeReq.isBtoT
      req.occupy_way := writeReq.occupy_way
      evict_BtoT_way := false.B
      req.addr := get_block_addr(writeReq.addr)
      req_store_mask := req_store_mask | writeReq.store_mask
      hasStore := true.B
      full_overwrite := full_overwrite || writeReq.full_overwrite
      assert(is_alias_match(req.vaddr, writeReq.vaddr), "alias bits should be the same when merging store")
    }

    should_refill_data := should_refill_data_reg || writeReq.isFromLoad
    should_refill_data_reg := should_refill_data
    when (!input_req_is_prefetch) {
      access := true.B // when merge non-prefetch req, set access bit
    }
    secondary_fired := true.B
  }

  when (io.mem_acquire.fire) {
    s_acquire := true.B
    no_pending := false.B
  }

  // merge refilled data and store data (if needed)
  def mergePutData(old_data: UInt, new_data: UInt, wmask: UInt): UInt = {
    val full_wmask = FillInterleaved(8, wmask)
    (~full_wmask & old_data | full_wmask & new_data)
  }
  val new_mask = VecInit(req_store_mask.grouped(rowBytes))
  val grant_data_grouped = io.mem_grant.bits.data.grouped(rowBits)
  val lowHalf_refill = refill_count === 0.U && !isKeyword || refill_count =/= 0.U && isKeyword
  //---- refill_and_store_data_update: see definition above ----
  require(blockRows == 2 * beatRows, "refill_and_store_data_update: so far, only works for blockRows == 2 * beatRows")
  for (i <- 0 until beatRows) {
    refill_and_store_data_update(i) := Mux(
      io.mem_grant.fire && edge.hasData(io.mem_grant.bits) && lowHalf_refill,
      mergePutData(grant_data_grouped(i), refill_and_store_data(i), new_mask(i)),
      refill_and_store_data(i)
    )
    refill_and_store_data_update(i + beatRows) := Mux(
      io.mem_grant.fire && edge.hasData(io.mem_grant.bits) && !lowHalf_refill,
      mergePutData(grant_data_grouped(i), refill_and_store_data(i + beatRows), new_mask(i + beatRows)),
      refill_and_store_data(i + beatRows)
    )
  }

  val hasData = RegInit(true.B)
  val isDirty = RegInit(false.B)
  io.wfi.wfiSafe := GatedValidRegNext(no_pending && io.wfi.wfiReq)

  when (io.mem_grant.fire) {
    w_grantfirst := true.B
    grant_param := io.mem_grant.bits.param
    when (edge.hasData(io.mem_grant.bits)) {
      w_grantlast := w_grantlast || refill_done
      no_pending := no_pending || refill_done
      hasData := true.B
    }.otherwise {
      // Grant
      assert(full_overwrite)
      w_grantlast := true.B
      no_pending := true.B
      hasData := false.B
    }

    error := io.mem_grant.bits.denied || io.mem_grant.bits.corrupt || error
    denied := denied || io.mem_grant.bits.denied
    corrupt := corrupt || io.mem_grant.bits.corrupt

    refill_data_raw(refill_count ^ isKeyword) := io.mem_grant.bits.data
    isDirty := io.mem_grant.bits.echo.lift(DirtyKey).getOrElse(false.B)
    when(refill_done) {
      val refill_end_time = GTimer()
      val time_delta = refill_end_time - refill_start_time
      val overflow = refill_end_time < refill_start_time || (time_delta >> LATENCY_WIDTH).orR
      refill_latency := Mux(overflow, 0.U, time_delta)
    }
  }

  when (io.mem_finish.fire) {
    s_grantack := true.B
  }

  when (io.main_pipe_req.fire) {
    s_mainpipe_req := true.B
    mainpipe_req_fired := true.B
  }

  when (io.main_pipe_replay || io.main_pipe_evict_BtoT_way) {
    s_mainpipe_req := false.B
  }
  when (io.main_pipe_replay) {
    evict_BtoT_way := false.B
  } .elsewhen (io.main_pipe_evict_BtoT_way) {
    evict_BtoT_way := true.B
    req.occupy_way := io.main_pipe_next_evict_way
  }

  when (io.main_pipe_resp) {
    w_mainpipe_resp := true.B
  }

  when(io.main_pipe_refill_resp) {
    w_refill_resp := true.B
  }

  when (io.l2_hint.valid) {
    w_l2hint := true.B
  }

  // Re-check the registered target at commit. A previous S1 owner may
  // have canceled, received data, or transferred its Acquire to Fabric.
  for (i <- 0 until reqNum) {
    val incoming = io.queryME(i).bits
    val loadMerge = incoming.isFromLoad && data_not_refilled
    val storeMerge = incoming.isFromStore && (
      (alloc_is_store && !io.main_pipe_refill_resp && !w_refill_resp) ||
      (justAllocated && !s_acquire && (req.isFromLoad || req.isFromPrefetch))
    )
    val compatible = incoming.req_coh.state <= req.req_coh.state || (prefetch && !access)
    io.secondary_ready(i) := req_valid && blockMatches(i) && req.vaddrAlias === incoming.vaddrAlias &&
      !req.isFromAMO && compatible && (loadMerge || storeMerge)
  }

  val refill_data_splited = WireInit(VecInit(Seq.tabulate(cfg.blockBytes * 8 / l1BusDataWidth)(i => {
    val data = refill_and_store_data.asUInt
    data((i + 1) * l1BusDataWidth - 1, i * l1BusDataWidth)
  })))
  // when granted data is all ready, wakeup lq's miss load
  val refill_to_ldq_en = !w_grantlast && io.mem_grant.fire
  io.refill_to_ldq.valid := GatedValidRegNext(refill_to_ldq_en)
  io.refill_to_ldq.bits.addr := RegEnable(req.addr + ((refill_count ^ isKeyword) << refillOffBits), refill_to_ldq_en)
  io.refill_to_ldq.bits.data := refill_data_splited(RegEnable(refill_count ^ isKeyword, refill_to_ldq_en))
  io.refill_to_ldq.bits.error := RegEnable(io.mem_grant.bits.corrupt || io.mem_grant.bits.denied, refill_to_ldq_en)
  io.refill_to_ldq.bits.refill_done := RegEnable(refill_done && io.mem_grant.fire, refill_to_ldq_en)
  io.refill_to_ldq.bits.hasdata := hasData
  io.refill_to_ldq.bits.data_raw := refill_data_raw.asUInt
  io.refill_to_ldq.bits.id := io.id

  // Hold the old permissions while an adjacent store is being confirmed.
  io.mem_acquire.valid := !s_acquire && !io.holdAcquire && !io.wfi.wfiReq
  when (secondary_fire && writeReq.isFromStore) {
    assert(s_acquire || io.holdAcquire, "store merge must suppress an unsent Acquire")
  }
  val grow_param = req.req_coh.onAccess(req.cmd)._2
  val acquireBlock = edge.AcquireBlock(
    fromSource = io.id,
    toAddress = req.addr,
    lgSize = (log2Up(cfg.blockBytes)).U,
    growPermissions = grow_param
  )._2
  val acquirePerm = edge.AcquirePerm(
    fromSource = io.id,
    toAddress = req.addr,
    lgSize = (log2Up(cfg.blockBytes)).U,
    growPermissions = grow_param
  )._2
  io.mem_acquire.bits := Mux(full_overwrite, acquirePerm, acquireBlock)
  // resolve cache alias by L2
  io.mem_acquire.bits.user.lift(AliasKey).foreach(_ := req.vaddrAlias)
  // pass vaddr to l2
  io.mem_acquire.bits.user.lift(VaddrKey).foreach( _ := req.vaddr(VAddrBits-1, blockOffBits))
  // pass pc to l2
  io.mem_acquire.bits.user.lift(PCKey).foreach(_ := req.pc)
  // pass keyword to L2
  // io.mem_acquire.bits.echo.lift(IsKeywordKey).foreach(_ := isKeyword)
  io.mem_acquire.bits.echo.lift(IsKeywordKey).foreach(_ := false.B)
  // trigger prefetch
  io.mem_acquire.bits.user.lift(PrefetchKey).foreach(_ := Mux(io.l2_pf_store_only, req.isFromStore, true.B))
  // req source
  when(prefetch && !secondary_fired) {
    io.mem_acquire.bits.user.lift(ReqSourceKey).foreach(_ := MemReqSource.L1DataPrefetch.id.U)
  }.otherwise {
    when(req.isFromStore) {
      io.mem_acquire.bits.user.lift(ReqSourceKey).foreach(_ := MemReqSource.CPUStoreData.id.U)
    }.elsewhen(req.isFromLoad) {
      io.mem_acquire.bits.user.lift(ReqSourceKey).foreach(_ := MemReqSource.CPULoadData.id.U)
    }.elsewhen(req.isFromAMO) {
      io.mem_acquire.bits.user.lift(ReqSourceKey).foreach(_ := MemReqSource.CPUAtomicData.id.U)
    }.otherwise {
      io.mem_acquire.bits.user.lift(ReqSourceKey).foreach(_ := MemReqSource.L1DataPrefetch.id.U)
    }
  }
  io.mem_acquire.bits.user.lift(MemBackTypeMM).foreach(_ := true.B)
  io.mem_acquire.bits.user.lift(MemPageTypeNC).foreach(_ := false.B)
  require(nSets <= 256)

  // io.mem_grant.ready := !w_grantlast && s_acquire
  io.mem_grant.ready := true.B
  assert(!(io.mem_grant.valid && !(!w_grantlast && s_acquire)), p"dcache should always be ready for mem_grant now:${io.id}")

  val grantack = RegEnable(edge.GrantAck(io.mem_grant.bits), io.mem_grant.fire)
  assert(RegNext(!io.mem_grant.fire || edge.isRequest(io.mem_grant.bits)))
  io.mem_finish.valid := !s_grantack && w_grantfirst
  io.mem_finish.bits := grantack

  // Send mainpipe_req when receive hint from L2 or receive data without hint
  io.main_pipe_req.valid := !s_mainpipe_req && (w_l2hint || w_grantlast)
  io.main_pipe_req.bits := DontCare
  io.main_pipe_req.bits.miss := true.B
  io.main_pipe_req.bits.miss_id := io.id
  io.main_pipe_req.bits.probe := false.B
  io.main_pipe_req.bits.source := req.source
  io.main_pipe_req.bits.cmd := req.cmd
  io.main_pipe_req.bits.vaddr := req.vaddr
  io.main_pipe_req.bits.addr := req.addr
  io.main_pipe_req.bits.word_idx := req.word_idx
  io.main_pipe_req.bits.amo_data := req.amo_data
  io.main_pipe_req.bits.amo_mask := req.amo_mask
  io.main_pipe_req.bits.amo_cmp  := req.amo_cmp
  io.main_pipe_req.bits.id := req.id
  io.main_pipe_req.bits.pf_source := req.pf_source
  io.main_pipe_req.bits.access := access
  io.main_pipe_req.bits.occupy_way := req.occupy_way
  io.main_pipe_req.bits.miss_fail_cause_evict_btot := evict_BtoT_way

  io.probe.block := req_valid && w_grantlast &&
    get_block_addr(req.addr) === get_block_addr(io.probe.req.bits.addr) &&
    req.vaddrAlias === get_alias(io.probe.req.bits.vaddr)

  io.replace.block := req_valid &&
    get_block_addr(req.addr) === get_block_addr(io.replace.req.bits.addr) &&
    req.vaddrAlias === get_alias(io.replace.req.bits.vaddr)

  io.req_addr.valid := req_valid
  io.req_addr.bits:= req.addr
  io.req_vaddr.valid := req_valid
  io.req_vaddr.bits := req.vaddr
  io.req_isBtoT := req.isBtoT

  io.req_hasStore := hasStore && req_valid

  io.occupy_way := req.occupy_way

  io.refill_info.valid := req_valid && w_grantlast
  io.refill_info.bits.store_data := refill_and_store_data.asUInt
  io.refill_info.bits.store_mask := ~0.U(blockBytes.W)
  io.refill_info.bits.miss_param := grant_param
  io.refill_info.bits.miss_dirty := isDirty
  io.refill_info.bits.error.tl_denied  := denied
  io.refill_info.bits.error.tl_corrupt := corrupt
  io.refill_info.bits.refill_latency := Mux(
    isFromL1Prefetch(req.pf_source),
    refill_latency,
    0.U
  )

  io.refill_train.valid := req_valid && w_grantlast
  io.refill_train.bits.pc := req.pc
  io.refill_train.bits.paddr := req.addr
  io.refill_train.bits.vaddr := req.vaddr
  io.refill_train.bits.miss := true.B
  // FIXME lyq: when mshr entry merges, req.pf_source may be cleaned.
  io.refill_train.bits.metaSource := req.pf_source
  io.refill_train.bits.refillLatency := refill_latency
  io.refill_train.bits.robIdx := DontCare
  io.refill_train.bits.isFirstIssue := DontCare
  io.refill_train.bits.isHwPrefetch := DontCare

  XSPerfAccumulate("miss_refill_mainpipe_req", io.main_pipe_req.fire)
  XSPerfAccumulate("miss_refill_without_hint", io.main_pipe_req.fire && !mainpipe_req_fired && !w_l2hint)
  XSPerfAccumulate("miss_refill_replay", io.main_pipe_replay)
  XSPerfAccumulate("miss_refill_evict_BtoT_way", io.main_pipe_evict_BtoT_way)

  val w_grantfirst_forward_info = Mux(isKeyword, w_grantlast, w_grantfirst)
  val w_grantlast_forward_info = Mux(isKeyword, w_grantfirst, w_grantlast)
  io.forwardInfo.inflight := req_valid
  io.forwardInfo.paddr := req.addr
  io.forwardInfo.raw_data := refill_and_store_data
  io.forwardInfo.isFromStore := req.isFromStore
  io.forwardInfo.store_mask := req_store_mask
  io.forwardInfo.firstbeat_valid := w_grantfirst_forward_info
  io.forwardInfo.lastbeat_valid := w_grantlast_forward_info
  io.forwardInfo.denied := denied
  io.forwardInfo.corrupt := corrupt

  // The prefetch_req only in mainPipe, now!
  // But the miss_req that hits prefetch_req is more than one!
  for(i <- 0 until reqNum) {
    io.prefetch_info.hit_prefetch(i) := io.queryME(i).valid && !io.queryME(i).bits.isFromPrefetch &&
                            req_valid && blockMatches(i) && prefetch
  }
  io.matched := req_valid && blockMatches(0)
  io.prefetch_info.hit_pf_source := req.pf_source

  when(io.prefetch_info.hit_prefetch.asUInt.orR) {
    prefetch := false.B
    req.pf_source := L1_HW_PREFETCH_CLEAR
  }

  io.l1Miss := req_valid
  // refill latency monitor
  val start_counting = GatedValidRegNext(io.mem_acquire.fire) || (justAllocated && s_acquire)
  io.latency_monitor.load_miss_refilling  := req_valid && req_primary_fire.isFromLoad     && BoolStopWatch(start_counting, io.mem_grant.fire && !refill_done, true, true)
  io.latency_monitor.store_miss_refilling := req_valid && req_primary_fire.isFromStore    && BoolStopWatch(start_counting, io.mem_grant.fire && !refill_done, true, true)
  io.latency_monitor.amo_miss_refilling   := req_valid && req_primary_fire.isFromAMO      && BoolStopWatch(start_counting, io.mem_grant.fire && !refill_done, true, true)
  io.latency_monitor.pf_miss_refilling    := req_valid && req_primary_fire.isFromPrefetch && BoolStopWatch(start_counting, io.mem_grant.fire && !refill_done, true, true)

  XSPerfAccumulate("miss_req_primary", primary_fire)
  XSPerfAccumulate("miss_req_merged", secondary_fire)
  XSPerfAccumulate("load_miss_penalty_to_use",
    should_refill_data &&
      BoolStopWatch(primary_fire, io.refill_to_ldq.valid, true)
  )
  XSPerfAccumulate("penalty_between_grantlast_and_release",
    BoolStopWatch(!RegNext(w_grantlast) && w_grantlast, release_entry, true)
  )
  XSPerfAccumulate("main_pipe_penalty", BoolStopWatch(io.main_pipe_req.fire, io.main_pipe_resp))
  XSPerfAccumulate("penalty_blocked_by_channel_A", io.mem_acquire.valid && !io.mem_acquire.ready)
  XSPerfAccumulate("penalty_waiting_for_channel_D", s_acquire && !w_grantlast && !io.mem_grant.valid)
  XSPerfAccumulate("penalty_waiting_for_channel_E", io.mem_finish.valid && !io.mem_finish.ready)
  XSPerfAccumulate("prefetch_req_primary", primary_fire && writeReq.isFromPrefetch)
  XSPerfAccumulate("prefetch_req_merged", secondary_fire && writeReq.isFromPrefetch)
  XSPerfAccumulate("can_not_send_acquire_because_of_merging_store", !s_acquire && io.holdAcquire)

  val (mshr_penalty_sample, mshr_penalty) = TransactionLatencyCounter(justAllocated && !release_entry, release_entry)
  XSPerfHistogram("miss_penalty", mshr_penalty, mshr_penalty_sample, 0, 20, 1, true, true)
  XSPerfHistogram("miss_penalty", mshr_penalty, mshr_penalty_sample, 20, 100, 10, true, true)
  XSPerfHistogram("miss_penalty", mshr_penalty, mshr_penalty_sample, 100, 1000, 50, true, true)
  XSPerfHistogram("miss_penalty", mshr_penalty, mshr_penalty_sample, 1000, 5000, 200, true, false)

  val load_miss_begin = primary_fire && writeReq.isFromLoad
  val refill_finished = GatedValidRegNext(!w_grantlast && refill_done) && should_refill_data
  val (load_miss_penalty_sample, load_miss_penalty) = TransactionLatencyCounter(load_miss_begin, refill_finished) // not real refill finish time
  XSPerfHistogram("load_miss_penalty_to_use", load_miss_penalty, load_miss_penalty_sample, 0, 20, 1, true, true)
  XSPerfHistogram("load_miss_penalty_to_use", load_miss_penalty, load_miss_penalty_sample, 20, 100, 10, true, true)
  XSPerfHistogram("load_miss_penalty_to_use", load_miss_penalty, load_miss_penalty_sample, 100, 400, 30, true, true)
  XSPerfHistogram("load_miss_penalty_to_use", load_miss_penalty, load_miss_penalty_sample, 400, 1000, 50, true, true)
  XSPerfHistogram("load_miss_penalty_to_use", load_miss_penalty, load_miss_penalty_sample, 1000, 5000, 200, true, false)

  val (a_to_d_penalty_sample, a_to_d_penalty) = TransactionLatencyCounter(start_counting, GatedValidRegNext(io.mem_grant.fire && refill_done))
  XSPerfHistogram("a_to_d_penalty", a_to_d_penalty, a_to_d_penalty_sample, 0, 20, 1, true, true)
  XSPerfHistogram("a_to_d_penalty", a_to_d_penalty, a_to_d_penalty_sample, 20, 100, 10, true, true)
  XSPerfHistogram("a_to_d_penalty", a_to_d_penalty, a_to_d_penalty_sample, 100, 1000, 50, true, true)
  XSPerfHistogram("a_to_d_penalty", a_to_d_penalty, a_to_d_penalty_sample, 1000, 5000, 200, true, false)
}

class MissQueue(edge: TLEdgeOut, reqNum: Int)(implicit p: Parameters) extends DCacheModule
  with HasPerfEvents {
  val io = IO(new Bundle {
    val hartId = Input(UInt(hartIdLen.W))
    val resp = Vec(reqNum, Output(new MissResp))
    val refill_to_ldq = ValidIO(new Refill)

    val s1_miss = Flipped(Vec(reqNum, ValidIO(new MissQueueS1Req)))

    // cmo req
    val cmo_req = Flipped(DecoupledIO(new CMOReq))
    val cmo_resp = DecoupledIO(new CMOResp)

    val queryMQ = Vec(reqNum, Flipped(new DCacheMQQueryIOBundle))
    val spec_query = Flipped(Vec(LoadPipelineWidth, ValidIO(new DCacheSpecMissReq)))
    val spec_fabric = new SpecMissFabricIO

    // ========== Multi-channel support ==========
    // Each channel gets its own TL interface port
    val mem_acquire = Vec(numMemChannels, DecoupledIO(new TLBundleA(edge.bundle)))
    val mem_grant   = Vec(numMemChannels, Flipped(DecoupledIO(new TLBundleD(edge.bundle))))
    val mem_finish  = Vec(numMemChannels, DecoupledIO(new TLBundleE(edge.bundle)))

    val l2_hint = Input(Vec(cfg.numMemChannels, Valid(new L2ToL1Hint()))) // Hint from L2 Cache

    val main_pipe_req = DecoupledIO(new MainPipeReq)
    val main_pipe_resp = Flipped(ValidIO(new MainPipeResp))

    val mainpipe_info = Input(new MainPipeInfoToMQ)
    val refill_info = ValidIO(new MissQueueRefillInfo)
    val refill_train = ValidIO(new TrainReqBundle)

    // block probe
    val probe = Flipped(new MissQueueBlockIO)

    // block replace when release an addr valid in mshr
    val replace = Flipped(new MissQueueBlockIO)

    // block all way for set to BtoT
    val evict_set = Input(UInt())
    val btot_ways_for_set = Output(UInt(nWays.W))

    // occupy set check
    val occupy_set = Input(Vec(LoadPipelineWidth, UInt()))
    val occupy_fail = Output(Vec(LoadPipelineWidth, Bool()))

    // req blocked by wbq
    val wbq_block_miss_req = Input(Vec(reqNum, Bool()))

    val full = Output(Bool())

    // forward missqueue
    val forward = Flipped(Vec(LoadPipelineWidth, new DCacheForward))
    val forwardS1PAddrMatch = Output(Vec(LoadPipelineWidth, Bool()))
    // If a store is miss and accepted by mshr, Sbuffer releases the entry and mshr provides corresponding st-ld forwarding data.
    // Note: the resp of this st-ld forwarding is merged into io.forward.S2Resp interface
    val forward_stData = Flipped(Vec(LoadPipelineWidth, new SbufferForwardReq))
    val l2_pf_store_only = Input(Bool())

    val memSetPattenDetected = Output(Bool())
    val lqEmpty = Input(Bool())

    // sbuffer-flush must flush all store entries in mshr as well
    val mshr_store_empty = Output(Bool())

    val prefetch_stat = Output(new MissPrefetchStatBundle)

    val wfi = Flipped(new WfiReqBundle)

    val debugTopDown = new DCacheTopDownIO
    val l1Miss = Output(Bool())
  })

  // 128KBL1: FIXME: provide vaddr for l2

  val entries = Seq.fill(cfg.nMissEntries)(Module(new MissEntry(edge, reqNum)))
  val cmo_unit = Module(new CMOUnit(edge))

  // S1 selects a single owner per physical block. Only primary allocations
  // occupy IDs; an S2 cancellation makes its ID available on the next cycle.
  val ports = 0 until reqNum
  val parallel_pipe_regs = RegInit(VecInit(Seq.fill(reqNum)(0.U.asTypeOf(new MissReqPipeRegBundle(reqNum)))))
  val plans = WireDefault(0.U.asTypeOf(parallel_pipe_regs))
  parallel_pipe_regs := plans
  val s1 = io.s1_miss
  val query_valid = VecInit(io.queryMQ.map(_.req.valid))
  val query_fire = Wire(Vec(reqNum, Bool()))
  val primary = Wire(Vec(reqNum, Bool()))
  val secondary = Wire(Vec(reqNum, Bool()))
  val fabricCommit = WireInit(VecInit(Seq.fill(reqNum)(false.B)))
  val probe_block_vec = entries.map { entry =>
    entry.io.probe.req <> io.probe.req
    entry.io.probe.block
  }
  io.mshr_store_empty := !Cat(entries.map(_.io.req_hasStore)).orR

  val source_except_load_cnt = RegInit(0.U(10.W))
  for (i <- ports) {
    when (query_fire(i) && io.queryMQ(i).req.bits.isFromLoad) {
      source_except_load_cnt := 0.U
    }.elsewhen (query_fire(i) && io.queryMQ(i).req.bits.isFromStore) {
      source_except_load_cnt := source_except_load_cnt + 1.U
    }
  }
  val memSetPattenDetected = GatedValidRegNext((source_except_load_cnt >= 8.U) && io.lqEmpty)
  io.memSetPattenDetected := memSetPattenDetected
  val nMaxPrefetchEntry = Constantin.createRecord(s"nMaxPrefetchEntry${p(XSCoreParamsKey).HartId}",
    initValue = cfg.nMissEntries - 2)
  val free = VecInit(entries.zipWithIndex.map { case (entry, e) =>
    val held = VecInit(parallel_pipe_regs.map(r => r.alloc && r.mshr_id === e.U))
    assert(PopCount(held) <= 1.U, "two S1 allocations reserved the same MSHR")
    assert(!(held.asUInt.orR && entry.io.req_addr.valid), "reserved MSHR already in use")
    !entry.io.req_addr.valid && !held.asUInt.orR
  })
  val prefetchFree = VecInit(entries.indices.map { e =>
    free(e) && (memSetPattenDetected || RegNext(nMaxPrefetchEntry >= (cfg.nMissEntries - e).U, false.B))
  })
  val freeCount = PopCount(free)
  io.full := !free.asUInt.orR

  // Compute the first reqNum free IDs from either end in parallel. Prefetches
  // take high IDs so they cannot consume the low demand-only entries.
  def rankedIds(ordered: Seq[Int], available: Vec[Bool]): Vec[UInt] = {
    val width = log2Ceil(cfg.nMissEntries + 1)
    val prefix = (0 until log2Ceil(cfg.nMissEntries)).foldLeft(
      ordered.map(i => Mux(available(i), 1.U(width.W), 0.U(width.W)))
    ) { (counts, stage) =>
      val stride = 1 << stage
      counts.indices.map(i => if (i < stride) counts(i) else counts(i) + counts(i - stride))
    }
    VecInit(ports.map { rank =>
      Mux1H(ordered.zip(prefix).map { case (i, count) =>
        (available(i) && count === (rank + 1).U) -> i.U(log2Up(cfg.nMissEntries).W)
      })
    })
  }
  val demandIds = rankedIds(entries.indices, free)
  val prefetchIds = rankedIds(entries.indices.reverse, prefetchFree)
  val prefetchCount = PopCount(prefetchFree)
  val needsDemand = Wire(Vec(reqNum, Bool()))
  val needsPrefetch = Wire(Vec(reqNum, Bool()))
  def earlierCount(bits: Vec[Bool], i: Int): UInt = {
    val count = Wire(UInt(log2Up(reqNum).W))
    count := (if (i == 0) 0.U else PopCount(bits.take(i)))
    count
  }

  for (i <- ports) {
    val port = s1(i)
    val plan = plans(i)
    val block = get_block(port.bits.addr)
    val earlier = VecInit(ports.map(j => (j < i).B && s1(j).valid && get_block(s1(j).bits.addr) === block))
    val follower = earlier.asUInt.orR
    val leader = Mux(follower, PriorityEncoder(earlier), i.U)
    val first = s1(leader).bits
    // Only reads can follow another port. A rejected or canceled leader
    // never transfers its preview or write data to a follower.
    val canFollow = port.bits.source === LOAD_SOURCE.U && first.source =/= AMO_SOURCE.U &&
      first.alias === port.bits.alias
    val entryHits = VecInit(entries.map(e => e.io.req_addr.valid && get_block(e.io.req_addr.bits) === block))
    val pendingHits = VecInit(parallel_pipe_regs.map(r => r.alloc && get_block(r.req.addr) === block))
    val hasOwner = entryHits.asUInt.orR || pendingHits.asUInt.orR
    val ownerId = Mux(pendingHits.asUInt.orR, Mux1H(pendingHits, parallel_pipe_regs.map(_.mshr_id)),
      OHToUInt(entryHits))
    val needsSlot = port.valid && !follower && !hasOwner
    val demandRank = earlierCount(needsDemand, i)
    val prefetchRank = earlierCount(needsPrefetch, i)
    needsDemand(i) := needsSlot && !port.bits.isPrefetch
    needsPrefetch(i) := needsSlot && port.bits.isPrefetch
    val prefetchAllowed = prefetchRank < prefetchCount
    val earlierPrefetch = Mux(prefetchAllowed, prefetchRank, prefetchCount)
    val hasSpace = (demandRank +& earlierPrefetch) < freeCount
    val newId = Mux(port.bits.isPrefetch, prefetchIds(prefetchRank), demandIds(demandRank))

    plan.req := port.bits
    plan.valid := port.valid && (!follower || canFollow)
    plan.leader := leader
    plan.alloc := needsSlot && (!port.bits.isPrefetch || prefetchAllowed) && hasSpace
    plan.merge := port.valid && !follower && hasOwner
    plan.mshr_id := Mux(hasOwner, ownerId, newId)
    when (port.valid) {
      assert(PopCount(Cat(entryHits.asUInt, pendingHits.asUInt)) <= 1.U, "duplicate physical block owner")
    }
    when (plan.alloc) {
      assert(free(plan.mshr_id))
      assert(!port.bits.isPrefetch || prefetchFree(plan.mshr_id))
    }
  }

  // S2 uses the producer's aligned payload. Recheck only the selected entry:
  // a previous reservation can disappear, or an existing owner can finish.
  val s2Eligible = VecInit(ports.map { i =>
    val r = parallel_pipe_regs(i)
    val q = io.queryMQ(i).req
    when (r.valid && q.valid) {
      assert(get_block(r.req.addr) === get_block(q.bits.addr) && r.req.alias === q.bits.vaddrAlias &&
        r.req.source === q.bits.source && r.req.cmd === q.bits.cmd, "S1/S2 miss request mismatch")
    }
    r.valid && q.valid && !q.bits.cancel && !io.wbq_block_miss_req(i)
  })
  val leaderAccepted = Wire(Vec(reqNum, Bool()))
  for (i <- ports) {
    val r = parallel_pipe_regs(i)
    val owner = parallel_pipe_regs(r.leader)
    val canMerge = VecInit(entries.map(_.io.secondary_ready(i)))(r.mshr_id)
    primary(i) := s2Eligible(i) && r.alloc
    secondary(i) := s2Eligible(i) && r.merge && canMerge
    leaderAccepted(i) := primary(i) || secondary(i)
    val accept = s2Eligible(i) && leaderAccepted(r.leader) && (!owner.merge || canMerge)
    io.queryMQ(i).ready := accept
    query_fire(i) := accept
    io.resp(i).id := owner.mshr_id
    io.resp(i).handled := accept
    io.resp(i).merged := accept && owner.merge
    when (accept) {
      assert(r.req.alias === owner.req.alias && r.req.addr === owner.req.addr)
      assert(owner.leader === r.leader)
    }
    XSPerfAccumulate(s"mq_s2_reservation_cancel_$i", r.alloc && !primary(i))
    XSPerfAccumulate(s"mq_s2_merge_rejected_$i", r.merge && s2Eligible(i) && !secondary(i))
  }

  // An S1 ID belongs to the local allocator even if Fabric is backpressured.
  // Only an actual preview handshake needs a decision two cycles later.
  for (w <- 0 until LoadPipelineWidth) {
    val i = w + 1
    val request = io.spec_query(w)
    val candidate = io.spec_fabric.candidate(w)
    val plan = plans(i)
    val r = parallel_pipe_regs(i)
    candidate.valid := request.valid && plan.alloc
    candidate.bits.vaddr := request.bits.vaddr
    candidate.bits.paddr := get_block_addr(request.bits.paddr)
    candidate.bits.pc := request.bits.pc
    candidate.bits.grow := request.bits.grow
    candidate.bits.id := plan.mshr_id
    candidate.bits.alias := get_alias(request.bits.vaddr)
    candidate.bits.prefetch := !io.l2_pf_store_only
    candidate.bits.channel := selectChannel(request.bits.paddr, plan.mshr_id)
    plan.previewFired := candidate.fire
    when (candidate.fire) {
      assert(plan.req.addr === candidate.bits.paddr && plan.req.alias === candidate.bits.alias)
    }
    val confirmed = r.previewFired && query_valid(i) && io.queryMQ(i).req.bits.specMissEligible
    fabricCommit(i) := confirmed && primary(i) && !io.wfi.wfiReq
    io.spec_fabric.resolve(w).valid := RegNext(r.previewFired, false.B)
    io.spec_fabric.resolve(w).bits := RegNext(fabricCommit(i), false.B)
    assert(!r.previewFired || r.alloc)
    XSPerfAccumulate(s"specmiss_s1_reserve_$w", candidate.fire)
    XSPerfAccumulate(s"specmiss_s2_confirm_$w", confirmed)
    XSPerfAccumulate(s"specmiss_reservation_reject_$w", request.valid && !candidate.fire)
    XSPerfAccumulate(s"specmiss_fabric_block_$w", candidate.valid && !candidate.ready)
    XSPerfAccumulate(s"spec_fabric_commit_$w", fabricCommit(i))
  }

  for (i <- entries.indices; j <- 0 until i) {
    assert(!(entries(i).io.req_addr.valid && entries(j).io.req_addr.valid &&
      get_block(entries(i).io.req_addr.bits) === get_block(entries(j).io.req_addr.bits)),
      "multiple MissQueue owners hold the same physical block")
  }

  val forwardInfo_vec = VecInit(entries.map(_.io.forwardInfo))
  // Forwarding paddr CAM, shared by io.forward and io.forward_stData
  val paddrFwd = Wire(Vec(LoadPipelineWidth, UInt(PAddrBits.W)))
  val s1PaddrMatchVec = Wire(Vec(LoadPipelineWidth, Vec(cfg.nMissEntries, Bool())))
  val s1SelectOH = Wire(Vec(LoadPipelineWidth, UInt((cfg.nMissEntries).W)))
  val s1ForwardInfo = Wire(Vec(LoadPipelineWidth, new MissEntryForwardIO))
  val paddrFwd_selOH = Wire(Vec(LoadPipelineWidth, Vec(blockBytes / VLENB, Bool())))
  val s1RespDataFwd = Wire(Vec(LoadPipelineWidth, UInt(VLEN.W)))
  for (i <- 0 until LoadPipelineWidth) {
    paddrFwd(i) := Mux(RegNext(io.forward_stData(i).s0Req.valid), io.forward_stData(i).s1Req.paddr, io.forward(i).s1Req.paddr)
    s1PaddrMatchVec(i) := VecInit(forwardInfo_vec.map{ case info =>
      (paddrFwd(i) >> blockOffBits) === (info.paddr >> blockOffBits) && info.inflight})
    s1SelectOH(i) := s1PaddrMatchVec(i).asUInt
    s1ForwardInfo(i) := Mux1H(s1SelectOH(i), forwardInfo_vec)
    // Select VLEN (128-bit) data from cacheline data
    paddrFwd_selOH(i) := (0 until (blockBytes / VLENB)).map(k => paddrFwd(i)(blockOffBits - 1, log2Up(VLENB)) === k.U)
    s1RespDataFwd(i) := Mux1H(paddrFwd_selOH(i), s1ForwardInfo(i).raw_data.grouped(VLEN / rowBits).map(VecInit(_).asUInt).toSeq)
  }

  io.forward.zipWithIndex.foreach { case (forward, i) =>
    val s0ReqValid = forward.s0Req.valid
    val s0Req = forward.s0Req.bits
    val s1ReqValid = RegNext(s0ReqValid)
    val s1Req = RegEnable(s0Req, s0ReqValid)
    val mshrIdOH = UIntToOH(s1Req.mshrId)
    val s1BeatMatchVec  = VecInit(forwardInfo_vec.map{ case info =>
      Mux(paddrFwd(i)(log2Up(refillBytes)).asBool,
        info.lastbeat_valid,
        info.firstbeat_valid
    )})
    val s1RespValid = s1ReqValid && (s1SelectOH(i) & s1BeatMatchVec.asUInt).orR

    // store-load forwarding (from io.forward_stData)
    val s1ReqValid_stLdFwd = RegNext(io.forward_stData(i).s0Req.valid)
    val s1RespMask_stLdFwd = Mux1H(paddrFwd_selOH(i),
          s1ForwardInfo(i).store_mask.grouped(VLENB).map(x => Mux(s1ForwardInfo(i).isFromStore, x, 0.U)))
    val s1RespValid_stLdFwd = s1ReqValid_stLdFwd && s1SelectOH(i).orR

    val s2Resp_Valid = RegNext(s1RespValid)
    val s2Resp_stLdFwd_Valid = RegNext(s1RespValid_stLdFwd)

    forward.s2Resp.valid := s2Resp_Valid || s2Resp_stLdFwd_Valid
    forward.s2Resp.bits.matchInvalid := false.B
    forward.s2Resp.bits.forwardData := RegEnable(s1RespDataFwd(i).asTypeOf(forward.s2Resp.bits.forwardData),
                                                 s1ReqValid || s1ReqValid_stLdFwd)
    forward.s2Resp.bits.forwardMask := VecInit((0 until VLENB).map(k =>
      Mux(s2Resp_Valid, true.B, RegEnable(s1RespMask_stLdFwd(k), s1RespValid_stLdFwd) && s2Resp_stLdFwd_Valid)
    ))
    forward.s2Resp.bits.denied := RegEnable(s1ForwardInfo(i).denied, s1ReqValid) && s2Resp_Valid
    forward.s2Resp.bits.corrupt := RegEnable(s1ForwardInfo(i).corrupt, s1ReqValid) && s2Resp_Valid
    io.forwardS1PAddrMatch(i) := s1ReqValid && (mshrIdOH & s1PaddrMatchVec(i).asUInt).orR
    XSError(((s1SelectOH(i) - 1.U) & s1SelectOH(i)).orR && s1RespValid, "multi mshr hit when forward!\n")
  }

  private def selectChannel(addr: UInt, mshrId: UInt): UInt = {
    if (hasDualChannel) {
      if (channelSelByAddr) get_block(addr)(memChannelBits - 1, 0)
      else mshrId(memChannelBits - 1, 0)
    } else {
      0.U(memChannelBits.W)
    }
  }

  // Default grant ready for all channels
  for (ch <- 0 until numMemChannels) {
    io.mem_grant(ch).ready := false.B
  }

  entries.zipWithIndex.foreach {
    case (e, i) =>
      val targets = parallel_pipe_regs.map(_.mshr_id === i.U)
      // Select the wide payload in parallel with late cancels and WBQ checks.
      val writes = VecInit(ports.map { j =>
        val r = parallel_pipe_regs(j)
        targets(j) && (r.alloc || r.merge)
      })
      assert(PopCount(writes) <= 1.U, "multiple S2 writers to one MissEntry")
      e.io.write.req := Mux1H(writes, io.queryMQ.map(_.req.bits))
      e.io.write.alloc := (writes.asUInt & primary.asUInt).orR
      e.io.write.merge := (writes.asUInt & secondary.asUInt).orR
      e.io.write.fabricOwned := (writes.asUInt & fabricCommit.asUInt).orR
      // This path only depends on the S1 register, not on WBQ or downstream A.ready.
      e.io.holdAcquire := VecInit(ports.map { j =>
        val r = parallel_pipe_regs(j)
        targets(j) && r.merge && r.req.source === STORE_SOURCE.U
      }).asUInt.orR
      e.io.hartId := io.hartId
      e.io.id := i.U
      e.io.l2_pf_store_only := io.l2_pf_store_only

      e.io.mem_grant.valid := false.B
      e.io.mem_grant.bits := DontCare
      for (ch <- 0 until numMemChannels) {
        when ((io.mem_grant(ch).bits.source === i.U) && io.mem_grant(ch).valid) {
          e.io.mem_grant <> io.mem_grant(ch)
        }
      }

      e.io.main_pipe_resp := io.main_pipe_resp.valid && io.main_pipe_resp.bits.ack_miss_queue && io.main_pipe_resp.bits.miss_id === i.U
      e.io.main_pipe_replay := io.mainpipe_info.s2_valid && io.mainpipe_info.s2_replay_to_mq && io.mainpipe_info.s2_miss_id === i.U
      e.io.main_pipe_evict_BtoT_way := io.mainpipe_info.s2_valid && io.mainpipe_info.s2_evict_BtoT_way && io.mainpipe_info.s2_miss_id === i.U
      e.io.main_pipe_next_evict_way := io.mainpipe_info.s2_next_evict_way
      e.io.main_pipe_refill_resp := io.mainpipe_info.s3_valid && io.mainpipe_info.s3_refill_resp && io.mainpipe_info.s3_miss_id === i.U

      e.io.main_pipe_req.ready := io.main_pipe_req.ready

      for (j <- 0 until reqNum) {
        e.io.queryME(j).valid := query_valid(j)
        e.io.queryME(j).bits  := io.queryMQ(j).req.bits.toMissReqWoStoreData()
      }

      e.io.l2_hint.valid := false.B
      e.io.l2_hint.bits := DontCare
      val entryHintMatches = io.l2_hint.map(hint => hint.valid && hint.bits.sourceId === i.U)
      assert(PopCount(VecInit(entryHintMatches)) <= 1.U, "multiple l2_hint hits for one miss entry")
      for (ch <- 0 until cfg.numMemChannels) {
        when(entryHintMatches(ch)) {
          e.io.l2_hint <> io.l2_hint(ch)
        }
      }

      e.io.wfi.wfiReq := io.wfi.wfiReq
  }

  cmo_unit.io.wfi.wfiReq := io.wfi.wfiReq
  cmo_unit.io.req <> io.cmo_req
  io.cmo_resp <> cmo_unit.io.resp_to_lsq
  cmo_unit.io.resp_chanD.valid := false.B
  cmo_unit.io.resp_chanD.bits := DontCare
  for (ch <- 0 until numMemChannels) {
    when (io.mem_grant(ch).valid && io.mem_grant(ch).bits.opcode === TLMessages.CBOAck) {
      cmo_unit.io.resp_chanD <> io.mem_grant(ch)
    }
  }
  io.wfi.wfiSafe := (Seq(cmo_unit.io.wfi.wfiSafe) ++ entries.map(_.io.wfi.wfiSafe)).reduce(_&&_)

  // io.req.ready := accept
  io.refill_to_ldq.valid := Cat(entries.map(_.io.refill_to_ldq.valid)).orR
  io.refill_to_ldq.bits := ParallelMux(entries.map(_.io.refill_to_ldq.valid) zip entries.map(_.io.refill_to_ldq.bits))

  io.refill_info.valid := VecInit(entries.zipWithIndex.map{ case(e,i) => e.io.refill_info.valid && io.mainpipe_info.s2_valid && io.mainpipe_info.s2_miss_id === i.U}).asUInt.orR
  io.refill_info.bits := Mux1H(entries.zipWithIndex.map{ case(e,i) => (io.mainpipe_info.s2_miss_id === i.U) -> e.io.refill_info.bits })

  io.refill_train.valid := VecInit(entries.zipWithIndex.map{ case(e,i) => e.io.refill_train.valid && io.mainpipe_info.s2_valid && io.mainpipe_info.s2_miss_id === i.U}).asUInt.orR
  io.refill_train.bits := Mux1H(entries.zipWithIndex.map{ case(e,i) => (io.mainpipe_info.s2_miss_id === i.U) -> e.io.refill_train.bits })

  if (numMemChannels > 1) {
    val demuxedEntryAcquires = entries.map(e => demuxByChannel(e.io.mem_acquire, e.io.channel_sel, numMemChannels))
    val demuxedEntryFinishes = entries.map(e => demuxByChannel(e.io.mem_finish, e.io.channel_sel, numMemChannels))
    val demuxedCmoAcquire    = demuxByChannel(cmo_unit.io.req_chanA, cmo_unit.io.channel_sel, numMemChannels)

    for (ch <- 0 until numMemChannels) {
      val entryAcquires = demuxedEntryAcquires.map(_(ch))
      val finishes      = demuxedEntryFinishes.map(_(ch))
      val cmoAcquire    = demuxedCmoAcquire(ch)
      val acquireSources = Seq(cmoAcquire) ++ entryAcquires
      TLArbiter.lowest(edge, io.mem_acquire(ch), acquireSources:_*)
      TLArbiter.lowest(edge, io.mem_finish(ch), finishes:_*)
    }
  } else {
    val acquire_sources = Seq(cmo_unit.io.req_chanA) ++ entries.map(_.io.mem_acquire)
    TLArbiter.lowest(edge, io.mem_acquire(0), acquire_sources:_*)
    TLArbiter.lowest(edge, io.mem_finish(0), entries.map(_.io.mem_finish):_*)
  }

  // amo's main pipe req out
  arbiter(entries.map(_.io.main_pipe_req), io.main_pipe_req, Some("main_pipe_req"))

  io.probe.block := Cat(probe_block_vec).orR
  io.replace.block := Cat(
    entries.map { e =>
      e.io.replace.req <> io.replace.req
      e.io.replace.block
    }
  ).orR

  val btot_evict_set_hit = entries.map(e => e.io.req_isBtoT && e.io.req_vaddr.valid &&
    addr_to_dcache_set(e.io.req_vaddr.bits) === io.evict_set)
  val btot_occupy_ways = entries.map(_.io.occupy_way)
  io.btot_ways_for_set := btot_evict_set_hit.zip(btot_occupy_ways).map {
    case (hit, way) => Fill(nWays, hit) & way
  }.reduce(_|_)

  // LoadPipe occupy check
  for (i <- 0 until LoadPipelineWidth) {
    val occupy_set_hits = entries.map(
      e => e.io.req_isBtoT && e.io.req_vaddr.valid && addr_to_dcache_set(e.io.req_vaddr.bits) === io.occupy_set(i)
    )
    val occupy_ways = occupy_set_hits.zip(btot_occupy_ways).map {
      case (hit, way) => Fill(nWays, hit) & way
    }.reduce(_|_)
    io.occupy_fail(i) := PopCount(occupy_ways) > (nWays-2).U
  }

  // S2 writes become visible in the entries in the very next cycle.
  io.prefetch_stat.pf_late_in_mshr := query_valid(0) && io.queryMQ(0).req.bits.isFromPrefetch &&
    Cat(entries.map(_.io.matched)).orR
  io.prefetch_stat.pf_late_in_mshr_source := Mux1H(entries.map(e =>
    e.io.matched -> e.io.prefetch_info.hit_pf_source))
  io.prefetch_stat.prefetch_miss := query_fire(0) && io.queryMQ(0).req.bits.isFromPrefetch
  io.prefetch_stat.pf_source := io.queryMQ(0).req.bits.pf_source
  io.prefetch_stat.load_miss := PopCount(ports.map(i => query_fire(i) && io.queryMQ(i).req.bits.isFromLoad))
  io.prefetch_stat.hit_pf_in_mshr := PopCount(ports.map(i =>
    Cat(entries.map(_.io.prefetch_info.hit_prefetch(i))).orR))
  for (i <- ports) {
    io.prefetch_stat.hit_pf_in_mshr_source(i) := Mux1H(entries.map(e =>
      e.io.prefetch_info.hit_prefetch(i) -> e.io.prefetch_info.hit_pf_source))
  }

  // L1MissTrace Chisel DB - support multiple enqueue ports
  val debug_miss_trace_vec = Wire(Vec(reqNum, new L1MissTrace))
  for (i <- 0 until reqNum) {
    debug_miss_trace_vec(i).vaddr := io.queryMQ(i).req.bits.vaddr
    debug_miss_trace_vec(i).paddr := io.queryMQ(i).req.bits.addr
    debug_miss_trace_vec(i).source := io.queryMQ(i).req.bits.source
    debug_miss_trace_vec(i).pc := io.queryMQ(i).req.bits.pc
  }

  val isWriteL1MissQMissTable = Constantin.createRecord(s"isWriteL1MissQMissTable${p(XSCoreParamsKey).HartId}")
  val table = ChiselDB.createTable(s"L1MissQMissTrace_hart${p(XSCoreParamsKey).HartId}", new L1MissTrace)
  for (i <- 0 until reqNum) {
    table.log(debug_miss_trace_vec(i), isWriteL1MissQMissTable.orR && primary(i), s"MissQueue_$i", clock, reset)
  }

  // Difftest
  if (env.EnableDifftest) {
    val refillDiffValidVec = VecInit(entries.map(e =>
      e.io.refill_to_ldq.valid &&
      e.io.refill_to_ldq.bits.hasdata &&
      e.io.refill_to_ldq.bits.refill_done
    ))
    val refillDiffMask = refillDiffValidVec.asUInt
    val refillDiffFirstOH = PriorityEncoderOH(refillDiffMask)
    val refillDiffRemainMask = refillDiffMask & ~refillDiffFirstOH
    val refillDiffSecondOH = PriorityEncoderOH(refillDiffRemainMask)
    val refillDiffFirstValid = refillDiffMask.orR
    val refillDiffSecondValid = refillDiffRemainMask.orR

    class RefillDiffEntry extends Bundle {
      val addr = UInt(PAddrBits.W)
      val data = Vec(8, UInt((cfg.blockBytes).W))
      val mask = UInt((cfg.blockBytes / 8).W)
    }

    val refillDiffFirstEntry = WireDefault(0.U.asTypeOf(new RefillDiffEntry))
    val refillDiffSecondEntry = WireDefault(0.U.asTypeOf(new RefillDiffEntry))
    when(refillDiffFirstValid) {
      refillDiffFirstEntry.addr := Mux1H(refillDiffFirstOH, entries.map(_.io.refill_to_ldq.bits.addr))
      refillDiffFirstEntry.data := Mux1H(
        refillDiffFirstOH,
        entries.map(_.io.refill_to_ldq.bits.data_raw.asTypeOf(refillDiffFirstEntry.data))
      )
      refillDiffFirstEntry.mask := VecInit.fill(refillDiffFirstEntry.mask.getWidth)(true.B).asUInt
    }
    when(refillDiffSecondValid) {
      refillDiffSecondEntry.addr := Mux1H(refillDiffSecondOH, entries.map(_.io.refill_to_ldq.bits.addr))
      refillDiffSecondEntry.data := Mux1H(
        refillDiffSecondOH,
        entries.map(_.io.refill_to_ldq.bits.data_raw.asTypeOf(refillDiffSecondEntry.data))
      )
      refillDiffSecondEntry.mask := VecInit.fill(refillDiffSecondEntry.mask.getWidth)(true.B).asUInt
    }

    val refillDiffQueue = Module(new Queue(new RefillDiffEntry, entries = cfg.nMissEntries, flow = false, pipe = false))
    val queueHasPending = refillDiffQueue.io.deq.valid
    val emitCurrent = refillDiffFirstValid && (!queueHasPending || refillDiffSecondValid)
    val emitQueued = queueHasPending && !emitCurrent
    val enqueueSecondCurrent = emitCurrent && refillDiffSecondValid
    val enqueueFirstCurrent = emitQueued && refillDiffFirstValid

    refillDiffQueue.io.deq.ready := emitQueued
    refillDiffQueue.io.enq.valid := enqueueSecondCurrent || enqueueFirstCurrent
    refillDiffQueue.io.enq.bits := Mux(enqueueSecondCurrent, refillDiffSecondEntry, refillDiffFirstEntry)
    assert(!refillDiffQueue.io.enq.valid || refillDiffQueue.io.enq.ready, "refill difftest queue overflow")

    val difftest = DifftestModule(new DiffRefillEvent, dontCare = true)
    difftest.coreid := io.hartId
    difftest.index := 1.U
    difftest.valid := emitCurrent || emitQueued
    difftest.addr := Mux(emitQueued, refillDiffQueue.io.deq.bits.addr, refillDiffFirstEntry.addr)
    difftest.data := Mux(emitQueued, refillDiffQueue.io.deq.bits.data, refillDiffFirstEntry.data)
    difftest.mask := Mux(emitQueued, refillDiffQueue.io.deq.bits.mask, refillDiffFirstEntry.mask)
  }

  if (env.EnableDifftest) {
    // Store-miss refill completed in MainPipe S3: update difftest (DiffSbufferEvent).
    val mq_s3_sel_info = Mux1H(
      entries.map(e => (io.mainpipe_info.s3_miss_id === e.io.id) -> e.io.forwardInfo)
    )
    val hasStore = mq_s3_sel_info.store_mask.orR
    val difftest_store = DifftestModule(new DiffSbufferEvent, delay = 1)
    difftest_store.coreid := io.hartId
    difftest_store.index := 0.U
    difftest_store.valid := io.mainpipe_info.s3_valid && io.mainpipe_info.s3_refill_resp && hasStore
    difftest_store.addr := mq_s3_sel_info.paddr
    difftest_store.data := mq_s3_sel_info.raw_data.asUInt.asTypeOf(difftest_store.data)
    difftest_store.mask := mq_s3_sel_info.store_mask
  }

  XSPerfAccumulate("miss_req", PopCount(query_fire))
  XSPerfAccumulate("miss_req_allocate", PopCount(primary))
  XSPerfAccumulate("miss_req_load_allocate", PopCount(ports.map(i => primary(i) && io.queryMQ(i).req.bits.isFromLoad)))
  XSPerfAccumulate("miss_req_store_allocate", PopCount(ports.map(i => primary(i) && io.queryMQ(i).req.bits.isFromStore)))
  XSPerfAccumulate("miss_req_amo_allocate", PopCount(ports.map(i => primary(i) && io.queryMQ(i).req.bits.isFromAMO)))
  val pfPrimary = PopCount(ports.map(i => primary(i) && io.queryMQ(i).req.bits.isFromPrefetch))
  XSPerfAccumulate("miss_req_prefetch_allocate", pfPrimary)
  XSPerfAccumulate("miss_req_merge_load", PopCount(ports.map(i => secondary(i) && io.queryMQ(i).req.bits.isFromLoad)))
  XSPerfAccumulate("miss_req_reject_load", PopCount(ports.map(i =>
    query_valid(i) && !io.queryMQ(i).req.bits.cancel && !query_fire(i) && io.queryMQ(i).req.bits.isFromLoad)))
  XSPerfAccumulate("probe_blocked_by_miss", io.probe.block)
  XSPerfAccumulate("prefetch_primary_fire", pfPrimary)
  XSPerfAccumulate("prefetch_secondary_fire", PopCount(ports.map(i =>
    secondary(i) && io.queryMQ(i).req.bits.isFromPrefetch)))
  XSPerfAccumulate("memSetPattenDetected", memSetPattenDetected)
  XSPerfAccumulate("no_free_entry", io.full)
  XSPerfAccumulate("free_entry_less_reqNum", freeCount < reqNum.U)
  if (numMemChannels >= 2) {
    XSPerfAccumulate("dual_channle_acquire", io.mem_acquire(0).valid && io.mem_acquire(1).valid)
    XSPerfAccumulate("dual_channle_grant", io.mem_grant(0).valid && io.mem_grant(1).valid)
    XSPerfAccumulate("dual_channle_grantAck", io.mem_finish(0).valid && io.mem_finish(1).valid)
  }
  val max_inflight = RegInit(0.U((log2Up(cfg.nMissEntries) + 1).W))
  val num_valids = cfg.nMissEntries.U - freeCount
  when (num_valids > max_inflight) {
    max_inflight := num_valids
  }
  // max inflight (average) = max_inflight_total / cycle cnt
  XSPerfAccumulate("max_inflight", max_inflight)
  QueuePerf(cfg.nMissEntries, num_valids, num_valids === cfg.nMissEntries.U)
  io.l1Miss := RegNext(Cat(entries.map(_.io.l1Miss)).orR)
  XSPerfHistogram("num_valids", num_valids, true.B, 0, cfg.nMissEntries, 1)

  XSPerfHistogram("L1DMLP_CPUData", PopCount(VecInit(entries.map(_.io.perf_pending_normal)).asUInt), true.B, 0, cfg.nMissEntries, 1)
  XSPerfHistogram("L1DMLP_Prefetch", PopCount(VecInit(entries.map(_.io.perf_pending_prefetch)).asUInt), true.B, 0, cfg.nMissEntries, 1)
  XSPerfHistogram("L1DMLP_Total", num_valids, true.B, 0, cfg.nMissEntries, 1)

  XSPerfAccumulate("miss_load_refill_latency", PopCount(entries.map(_.io.latency_monitor.load_miss_refilling)))
  XSPerfAccumulate("miss_store_refill_latency", PopCount(entries.map(_.io.latency_monitor.store_miss_refilling)))
  XSPerfAccumulate("miss_amo_refill_latency", PopCount(entries.map(_.io.latency_monitor.amo_miss_refilling)))
  XSPerfAccumulate("miss_pf_refill_latency", PopCount(entries.map(_.io.latency_monitor.pf_miss_refilling)))

  val rob_head_miss_in_dcache = VecInit(entries.map(_.io.rob_head_query.resp)).asUInt.orR

  entries.foreach {
    case e => {
      e.io.rob_head_query.query_valid := io.debugTopDown.robHeadVaddr.valid
      e.io.rob_head_query.vaddr := io.debugTopDown.robHeadVaddr.bits
    }
  }

  io.debugTopDown.robHeadMissInDCache := rob_head_miss_in_dcache

  val perfValidCount = RegNext(num_valids)
  val query_fire_next = RegNext(query_fire)
  val perfEvents = Seq(
    ("dcache_missq_req      ", PopCount(query_fire_next)),
    ("dcache_missq_1_4_valid", (perfValidCount < (cfg.nMissEntries.U/4.U))),
    ("dcache_missq_2_4_valid", (perfValidCount > (cfg.nMissEntries.U/4.U)) & (perfValidCount <= (cfg.nMissEntries.U/2.U))),
    ("dcache_missq_3_4_valid", (perfValidCount > (cfg.nMissEntries.U/2.U)) & (perfValidCount <= (cfg.nMissEntries.U*3.U/4.U))),
    ("dcache_missq_4_4_valid", (perfValidCount > (cfg.nMissEntries.U*3.U/4.U))),
  )
  generatePerfEvent()
}
