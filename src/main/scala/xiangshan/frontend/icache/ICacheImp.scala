// Copyright (c) 2024 Beijing Institute of Open Source Chip (BOSC)
// Copyright (c) 2020-2024 Institute of Computing Technology, Chinese Academy of Sciences
// Copyright (c) 2020-2021 Peng Cheng Laboratory
//
// XiangShan is licensed under Mulan PSL v2.
// You can use this software according to the terms and conditions of the Mulan PSL v2.
// You may obtain a copy of Mulan PSL v2 at:
//          https://license.coscl.org.cn/MulanPSL2
//
// THIS SOFTWARE IS PROVIDED ON AN "AS IS" BASIS, WITHOUT WARRANTIES OF ANY KIND,
// EITHER EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO NON-INFRINGEMENT,
// MERCHANTABILITY OR FIT FOR A PARTICULAR PURPOSE.
//
// See the Mulan PSL v2 for more details.
//
//
// Acknowledgement
//
// This implementation is inspired by several key papers:
// [1] Glenn Reinman, Brad Calder, and Todd Austin. "[Fetch directed instruction prefetching.]
// (https://doi.org/10.1109/MICRO.1999.809439)" 32nd Annual ACM/IEEE International Symposium on Microarchitecture
// (MICRO). 1999.

package xiangshan.frontend.icache

import chisel3._
import chisel3.util._
import device.reri.RERIErrorInfo
import freechips.rocketchip.diplomacy.LazyModuleImp
import org.chipsalliance.cde.config.Parameters
import utility.HasPerfEvents
import utility.RegNextWithEnable
import utils.AddrField
import xiangshan.WfiReqBundle
import xiangshan.cache.mmu.TlbRequestIO
import xiangshan.frontend.FtqToICacheIO
import xiangshan.frontend.ICacheToIfuIO
import xiangshan.frontend.TopdownOverrideBundle

class ICacheImp(outer: ICache) extends LazyModuleImp(outer) with HasICacheParameters with HasPerfEvents {
  class ICacheIO(implicit p: Parameters) extends ICacheBundle {
    val hartId: UInt = Input(UInt(hartIdLen.W))
    // FTQ
    val fromFtq: FtqToICacheIO = Flipped(new FtqToICacheIO)
    val toFtq:   ICacheToFtqIO = new ICacheToFtqIO
    // IFU
    val toIfu: ICacheToIfuIO = new ICacheToIfuIO
    // PMP: magic number 2: mainPipe & prefetchPipe both need a Pmp check
    val pmp: Vec[PmpCheckBundle] = Vec(2, new PmpCheckBundle)
    // iTLB
    val itlb:          TlbRequestIO = new TlbRequestIO
    val itlbFlushPipe: Bool         = Bool()
    // RERI error reporting
    val error: Valid[RERIErrorInfo] = Output(Valid(new RERIErrorInfo))
    // backend/CSR
    val csrPfEnable: Bool = Input(Bool())
    // flush
    val fencei: Bool = Input(Bool())
    val flush:  Bool = Input(Bool())
    // wfi
    val wfi: WfiReqBundle = Flipped(new WfiReqBundle)
    // topdown
    val topdownOverride: Valid[TopdownOverrideBundle] = Flipped(Valid(new TopdownOverrideBundle))
  }

  val io: ICacheIO = IO(new ICacheIO)

  println("ICache:")
  println(s"  Size(set * way * block): $nSets * $nWays * $blockBytes = ${nSets * nWays * blockBytes} bytes")
  println(s"  Replacer: $Replacer")
  println(s"  Mshr(fetch, prefetch): $NumFetchMshr, $NumPrefetchMshr entries")
  println(s"  WayLookup: $PrefetchDepth entries")
  println(s"  DataBanks: $DataBanks banks")
  println(s"  DataEccUnit: $DataEccUnit bits")
  println(s"  DataSramWidth(data + ecc + padding): $ICacheDataBits + $DataEccBits + $DataPaddingBits = $DataSramWidth")
  println(s"  MetaSramWidth(meta + ecc): $MetaBits + $MetaEccBits = $MetaSramWidth")
  println(s"  Ecc(meta, data): $MetaEcc, $DataEcc")
  println(s"  AliasTagBits: $AliasTagBits")
  println(s"  CtrlUnit:")
  println(s"    Enabled: $EnableCtrlUnit")
  println(s"    Address: ${icacheParameters.ctrlUnitParameters.Address}")
  println(s"  Address fields:")
  AddrField(
    Seq(
      ("bankOffset", rowOffBits),
      ("bankIdx", log2Ceil(DataBanks)),
      ("(virtual) setIdx", idxBits),
      ("(virtual) tag (unused)", vtagBits)
    ),
    maxWidth = Option(VAddrBits max PAddrBits),
    extraFields = Seq(
      ("(physical) tag", pgUntagBits, tagBits),
      ("blockOffset", 0, blockOffBits),
      ("blockPAddr", blockOffBits, PAddrBits - blockOffBits)
    ) ++ AliasTagBits.map(w => ("aliasTag", pgIdxBits, w))
  ).show(indent = 4)

  val (bus, edge) = outer.clientNode.out.head

  private val metaArray  = Module(new ICacheMetaArray)
  private val dataArray  = Module(new ICacheDataArray)
  private val mainPipe   = Module(new ICacheMainPipe)
  private val missUnit   = Module(new ICacheMissUnit(edge))
  private val replacer   = Module(new ICacheReplacer)
  private val prefetcher = Module(new ICachePrefetchPipe)
  private val wayLookup  = Module(new ICacheWayLookup)

  private val eccEnable = if (EnableCtrlUnit) outer.ctrlUnitOpt.get.module.io.eccEnable else true.B
  private val injecting = if (EnableCtrlUnit) outer.ctrlUnitOpt.get.module.io.injecting else false.B

  // A clean refill blocked by ECC injection is not present in the SRAM arrays.
  // Keep the response to mainPipe so a waiting fetch can still complete.
  private val cacheMissResp = Wire(Valid(new MissRespBundle))
  cacheMissResp       := missUnit.io.resp
  cacheMissResp.valid := missUnit.io.resp.valid && !(injecting && missUnit.io.metaWrite.req.valid)

  // dataArray io
  if (EnableCtrlUnit) {
    val ctrlUnit = outer.ctrlUnitOpt.get.module
    when(ctrlUnit.io.injecting) {
      dataArray.io.write <> ctrlUnit.io.dataWrite
      missUnit.io.dataWrite.req.ready := false.B
    }.otherwise {
      ctrlUnit.io.dataWrite.req.ready := false.B
      dataArray.io.write <> missUnit.io.dataWrite
    }
  } else {
    dataArray.io.write <> missUnit.io.dataWrite
  }
  dataArray.io.read <> mainPipe.io.dataRead

  // metaArray io
  metaArray.io.flushAll := io.fencei
  metaArray.io.flush <> mainPipe.io.metaFlush
  if (EnableCtrlUnit) {
    val ctrlUnit = outer.ctrlUnitOpt.get.module
    when(ctrlUnit.io.injecting) {
      metaArray.io.write <> ctrlUnit.io.metaWrite
      metaArray.io.read <> ctrlUnit.io.metaRead
      missUnit.io.metaWrite.req.ready  := false.B
      prefetcher.io.metaRead.req.ready := false.B
      prefetcher.io.metaRead.resp      := DontCare
    }.otherwise {
      ctrlUnit.io.metaWrite.req.ready := false.B
      ctrlUnit.io.metaRead.req.ready  := false.B
      ctrlUnit.io.metaRead.resp       := DontCare
      metaArray.io.write <> missUnit.io.metaWrite
      metaArray.io.read <> prefetcher.io.metaRead
    }
  } else {
    metaArray.io.write <> missUnit.io.metaWrite
    metaArray.io.read <> prefetcher.io.metaRead
  }

  prefetcher.io.flush        := io.fromFtq.redirectFlush
  prefetcher.io.csrPfEnable  := io.csrPfEnable
  prefetcher.io.eccEnable    := eccEnable
  prefetcher.io.missResp     := cacheMissResp
  prefetcher.io.flushFromBpu := io.fromFtq.flushFromBpu
  prefetcher.io.fromFtq <> io.fromFtq.toPrefetch

  missUnit.io.hartId := io.hartId
  missUnit.io.fencei := io.fencei
  missUnit.io.flush  := io.fromFtq.redirectFlush
  missUnit.io.wfi <> io.wfi
  missUnit.io.fetchReq <> mainPipe.io.missReq
  missUnit.io.prefetchReq <> prefetcher.io.missReq
  missUnit.io.memGrant.valid := false.B
  missUnit.io.memGrant.bits  := DontCare
  missUnit.io.memGrant <> bus.d

  mainPipe.io.flush        := io.fromFtq.redirectFlush
  mainPipe.io.flushFromBpu := io.fromFtq.flushFromBpu
  mainPipe.io.eccEnable    := eccEnable
  mainPipe.io.hartId       := io.hartId
  mainPipe.io.missResp     := missUnit.io.resp
  mainPipe.io.fromFtq <> io.fromFtq.toMainPipe
  mainPipe.io.fromWayLookup <> wayLookup.io.toMainPipe
  io.toFtq.fromMainPipe := mainPipe.io.toFtq

  mainPipe.io.perf_prefetch   := prefetcher.io.perf
  mainPipe.io.perf_waylookup  := wayLookup.io.perf
  mainPipe.io.topdownOverride := io.topdownOverride

  wayLookup.io.flush        := io.fromFtq.redirectFlush
  wayLookup.io.flushFromBpu := io.fromFtq.flushFromBpu
  wayLookup.io.fromMainPipe := mainPipe.io.toWayLookup
  wayLookup.io.write <> prefetcher.io.wayLookupWrite
  wayLookup.io.update := cacheMissResp

  replacer.io.touch <> mainPipe.io.replacerTouch
  replacer.io.victim <> missUnit.io.victim

  io.pmp(0) <> mainPipe.io.pmp
  io.pmp(1) <> prefetcher.io.pmp

  io.itlb <> prefetcher.io.itlb
  io.itlbFlushPipe := prefetcher.io.itlbFlushPipe

  // notify IFU that Icache pipeline is available
  io.toIfu.fetchReady := io.fromFtq.toMainPipe.ready

  // send final accepted fetch bundle
  io.toIfu.req <> mainPipe.io.toIfu.req
  io.toIfu.topdown := mainPipe.io.toIfu.topdown
  io.toIfu.corrupt := mainPipe.io.toIfu.corrupt

  // perf
  io.toIfu.perf.hits         := mainPipe.io.perf.rawHits
  io.toIfu.perf.isDoubleLine := mainPipe.io.toIfu.req.bits.info(0).perf_isCrossLine
  io.toIfu.perf.exception    := mainPipe.io.toIfu.req.bits.info(0).icacheMeta.exception

  bus.b.ready := false.B
  bus.c.valid := false.B
  bus.c.bits  := DontCare
  bus.e.valid := false.B
  bus.e.bits  := DontCare

  bus.a <> missUnit.io.memAcquire

  // Send parity errors to RERI.
  io.error <> RegNextWithEnable(mainPipe.io.error)

  val perfEvents: Seq[(String, Bool)] = Seq(
    (
      "icache_miss_cnt",                // count misses when:
      mainPipe.io.toIfu.req.valid && (  // response is sent to Ifu, and
        !mainPipe.io.perf.rawHits(0) || // port 0 miss, or
          mainPipe.io.toIfu.req.bits.info(0).perf_isCrossLine && !mainPipe.io.perf.rawHits(
            1
          ) // port 1 is needed and miss
      )
    ),
    ("icache_miss_penalty", mainPipe.io.perf.pendingMiss) // count penalty cycles when mainPipe is handling a miss
  )
  generatePerfEvent()
}
