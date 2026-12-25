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

package xiangshan.frontend.icache

import chisel3._
import chisel3.util._
import device.reri.ErrorSource
import device.reri.RERIErrorInfo
import device.reri.SeverityLevel
import difftest.DiffRefillEvent
import difftest.DifftestModule
import org.chipsalliance.cde.config.Parameters
import utility.ChiselDB
import utility.DataHoldBypass
import utility.ValidHold
import utility.XSPerfAccumulate
import utility.XSPerfHistogram
import xiangshan.TopDownCounters
import xiangshan.cache.mmu.Pbmt
import xiangshan.cache.mmu.TlbCmd
import xiangshan.frontend.ExceptionType
import xiangshan.frontend.Pc
import xiangshan.frontend.TopdownOverrideBundle
import xiangshan.frontend.TopDownPipeline
import xiangshan.frontend.bpu.HalfAlignHelper
import xiangshan.frontend.ftq.BpuFlushInfo
import xiangshan.frontend.ftq.FtqToMainPipeBundle

class ICacheMainPipe(implicit p: Parameters) extends ICacheModule
    with ICacheEccHelper
    with ICacheAddrHelper
    with ICacheDataHelper
    with ICacheMissUpdateHelper
    with ICacheMaybeRvcHelper
    with HalfAlignHelper {

  class ICacheMainPipeIO(implicit p: Parameters) extends ICacheBundle {
    val hartId: UInt = Input(UInt(hartIdLen.W))

    /* *** internal interface *** */
    val dataRead:      DataReadBundle                         = new DataReadBundle
    val metaFlush:     MetaFlushBundle                        = new MetaFlushBundle
    val replacerTouch: ReplacerTouchBundle                    = new ReplacerTouchBundle
    val fromFtq:       DecoupledIO[FtqToMainPipeBundle]       = Flipped(DecoupledIO(new FtqToMainPipeBundle))
    val fromWayLookup: DecoupledIO[WayLookupToMainPipeBundle] = Flipped(DecoupledIO(new WayLookupToMainPipeBundle))
    val toWayLookup:   MainPipeToWayLookupBundle              = Output(new MainPipeToWayLookupBundle)
    val toFtq:         MainPipeToFtqBundle                    = Output(new MainPipeToFtqBundle)
    val missReq:       DecoupledIO[MissReqBundle]             = DecoupledIO(new MissReqBundle)
    val missResp:      Valid[MissRespBundle]                  = Flipped(ValidIO(new MissRespBundle))
    val eccEnable:     Bool                                   = Input(Bool())

    /* *** outside interface *** */
    val flush:        Bool         = Input(Bool())
    val flushFromBpu: BpuFlushInfo = Input(new BpuFlushInfo)
    // Pmp
    val pmp: PmpCheckBundle = new PmpCheckBundle
    // Ifu
    val toIfu: MainPipeToIfuIO = new MainPipeToIfuIO
    // RERI error reporting
    val error: Valid[RERIErrorInfo] = Output(Valid(new RERIErrorInfo))

    val topdownOverride: Valid[TopdownOverrideBundle] = Flipped(Valid(new TopdownOverrideBundle))

    val perf:           MainPipePerfInfo     = Output(new MainPipePerfInfo)
    val perf_prefetch:  PrefetchPipePerfInfo = Input(new PrefetchPipePerfInfo)
    val perf_waylookup: WayLookupPerfInfo    = Input(new WayLookupPerfInfo)
  }

  val io: ICacheMainPipeIO = IO(new ICacheMainPipeIO)

  /* *** Input/Output port *** */
  private val (toData, fromData) = (io.dataRead.req, io.dataRead.resp)
  private val toMetaFlush        = io.metaFlush.req
  private val (toMiss, fromMiss) = (io.missReq, io.missResp)
  private val (toPmp, fromPmp)   = (io.pmp.req, io.pmp.resp)
  private val eccEnable =
    if (ForceMetaEccFail || ForceDataEccFail) true.B else io.eccEnable

  // Statistics on the frequency distribution of FTQ fire interval
  private val cntFtqFireInterval      = RegInit(0.U(32.W))
  private val cntFtqFireIntervalStart = 1
  private val cntFtqFireIntervalEnd   = 300
  cntFtqFireInterval := Mux(io.fromWayLookup.fire, 1.U, cntFtqFireInterval + 1.U) // FIXME
  XSPerfHistogram(
    "ftq2icache_fire",
    cntFtqFireInterval,
    io.fromWayLookup.fire,
    cntFtqFireIntervalStart,
    cntFtqFireIntervalEnd,
    right_strict = true
  )

  /* *** pipeline control signal *** */
  private val s1_ready                     = Wire(Bool())
  private val s0_fire, s1_fire             = Wire(Bool())
  private val s0_flush, s1_flush, s2_flush = Wire(Bool())

  /* ICache Stage 0
   * - send req to data SRAM
   * - get waymask and tlb info from wayLookup
   */

  /** s0 control */
  private val s0_valid = io.fromFtq.valid && io.fromWayLookup.valid
  private val s0_req   = WireDefault(io.fromFtq.bits.req)

  private val s0_ftqIdx = s0_req(0).ftqIdx

  private val s0_wayLookupEntry = VecInit(io.fromWayLookup.bits.wayLookupInfo.map(_.bits.entry))
  private val s0_exceptionInfo  = VecInit(io.fromWayLookup.bits.wayLookupInfo.map(_.bits.exceptionEntry))
  private val s0_wayMask        = VecInit(s0_wayLookupEntry.map(_.waymask))

  /* ------------------------------------------------------------------
   * maybeRvc alignment
   * ------------------------------------------------------------------
   * Naming convention:
   *   maybeRvcMap        : raw per-cache-line map, bit i = 2-byte slot i of the line
   *                        (as stored in metadata / returned by the missUnit).
   *   alignedMaybeRvcMap : map aligned to the fetch coordinate, bit 0 = the first
   *                        fetched instruction slot of req0 (what the IFU consumes).
   * "Shift" is reserved for the alignment operation/parameters (shiftNum,
   * shouldShiftRight, shiftMaybeRvc); "Aligned" marks the resulting maps.
   * Division of work:
   *   - SRAM maps are fully aligned in s0 (genMaybeRvcAlignInfo) and registered.
   *   - MSHR maps are aligned in s1 from the registered shift parameters, then
   *     merged with the SRAM maps and masked before being sent to the IFU.
   * ------------------------------------------------------------------ */
  private val s0_maybeRvcAlignInfo = genMaybeRvcAlignInfo(s0_req, s0_wayLookupEntry)

  private val s0_dataSramReadConflict = {
    val reqValid = io.fromFtq.bits.req.map(_.valid).reduce(_ && _)
    // Each request may read its current line or next line, so check all four cross-request line pairs.
    val linePairConflict = for {
      req0LineIdx <- 0 until MaxFetchReqNum
      req1LineIdx <- 0 until MaxFetchReqNum
    } yield {
      val bankOverlap =
        (io.fromFtq.bits.req(0).bankSel(req0LineIdx) & io.fromFtq.bits.req(1).bankSel(req1LineIdx)).orR
      val sameWay =
        s0_wayLookupEntry(0).waymask(req0LineIdx) === s0_wayLookupEntry(1).waymask(req1LineIdx)
      val differentSet =
        s0_wayLookupEntry(0).vSetIdx(req0LineIdx) =/= s0_wayLookupEntry(1).vSetIdx(req1LineIdx)

      bankOverlap && sameWay && differentSet
    }

    reqValid && linePairConflict.reduce(_ || _)
  }

  private val s0_hasMmio          = s0_wayLookupEntry.map(_.isMmio).reduce(_ || _)
  private val s0_hasItlbException = s0_exceptionInfo.map(_.itlbException.hasException).reduce(_ || _)
  private val s0_realTwoFetchValid = io.fromFtq.bits.req(1).valid && io.fromWayLookup.bits.wayLookupInfo(1).valid &&
    !s0_dataSramReadConflict && !s0_hasMmio && !s0_hasItlbException

  s0_req(1).valid := s0_realTwoFetchValid

  private val s0_bpuFlush = io.flushFromBpu.shouldFlushByStage2(s0_ftqIdx, s0_valid) ||
    io.flushFromBpu.shouldFlushByStage3(s0_ftqIdx, s0_valid)
  s0_flush := io.flush || s0_bpuFlush

  private val s0_canAccept = toData.ready && s1_ready
  io.fromFtq.ready       := s0_canAccept && io.fromWayLookup.valid && !s0_flush
  io.fromWayLookup.ready := s0_canAccept && io.fromFtq.valid && !s0_flush

  io.toWayLookup.realTwoFetchValid := s0_realTwoFetchValid
  io.toFtq.realTwoFetchValid       := s0_realTwoFetchValid

  io.toFtq.perf_twoFetchFailReason :=
    TwoFetchFailReason(
      !io.fromWayLookup.bits.wayLookupInfo(1).valid,
      s0_dataSramReadConflict,
      s0_hasMmio,
      s0_hasItlbException
    )

  s0_fire := io.fromFtq.fire

  if (!env.FPGAPlatform) {
    (0 until MaxFetchReqNum).foreach { i =>
      when(s0_fire && s0_req(i).valid) {
        assert(
          s0_wayLookupEntry(i).debug_ftqIdx.get === s0_req(i).ftqIdx,
          "ICache MainPipe: wayLookupEntry ftqIdx mismatch"
        )
        assert(
          s0_wayLookupEntry(i).debug_startVAddr.get === s0_req(i).startVAddr.unGuard,
          "ICache MainPipe: wayLookupEntry startVAddr mismatch"
        )
        assert(s0_req(i).endPosition >= getAlignedInstOffset(s0_req(i).startVAddr), "position misMatch")
      }
    }
  }

  /**
    ******************************************************************************
    * data SRAM request
    ******************************************************************************
    */

  toData.valid := s0_valid && s1_ready && !s0_flush
  toData.bits.zipWithIndex.foreach { case (readReq, i) =>
    readReq.valid        := s0_req(i).valid
    readReq.bits.bankSel := s0_req(i).bankSel
    readReq.bits.waymask := s0_wayMask(i)
    readReq.bits.vSetIdx := s0_req(i).vSetIdx
  }

  /* ICache Stage 1
   * - Pmp check (to be removed)
   * - get Data Sram read responses (latched for pipeline stop)
   * - monitor missUnit response port
   * - send request to Mshr if ICache miss
   * - response to Ifu
   */
  private val s1_valid          = ValidHold(s0_fire, s1_fire, s1_flush)
  private val s1_req            = RegEnable(s0_req, s0_fire)
  private val s1_wayLookupEntry = RegEnable(s0_wayLookupEntry, s0_fire)
  private val s1_exceptionInfo  = RegEnable(s0_exceptionInfo, s0_fire)
  private val s1_twoFetchValid  = RegEnable(s0_req(1).valid, s0_fire)

  // s1: registered alignment info (the SRAM aligned maps were pre-computed in s0).
  private val s1_maybeRvcAlignInfo      = RegEnable(s0_maybeRvcAlignInfo, s0_fire)
  private val s1_firstBlockRange        = s1_maybeRvcAlignInfo.firstBlockRange
  private val s1_totalBlockRange        = s1_maybeRvcAlignInfo.totalBlockRange
  private val s1_shiftNum               = s1_maybeRvcAlignInfo.shiftNum
  private val s1_shouldShiftRight       = s1_maybeRvcAlignInfo.shouldShiftRight
  private val s1_sramAlignedMaybeRvcMap = s1_maybeRvcAlignInfo.sramAlignedMaybeRvcMap

  // The aligned masks gate the aligned maps for every cache line.
  // req1's masks are only meaningful when the second fetch is valid; otherwise the
  // raw req1 fields are garbage and must not leak into the merged aligned map.
  private val s1_alignedMaybeRvcMaskVec = Wire(Vec(MaxFetchReqNum, Vec(PortNumber, UInt(MaxInstNumPerBlock.W))))
  s1_alignedMaybeRvcMaskVec(0) := s1_maybeRvcAlignInfo.alignedMaybeRvcMaskVec(0)
  s1_alignedMaybeRvcMaskVec(1) := Mux(
    s1_twoFetchValid, // Defer twoFetchValid to the last stage for better timing.
    s1_maybeRvcAlignInfo.alignedMaybeRvcMaskVec(1),
    VecInit(Seq.fill(PortNumber)(0.U(MaxInstNumPerBlock.W)))
  )

  private val s1_wayMask        = VecInit(s1_wayLookupEntry.map(_.waymask))
  private val s1_isCrossLine    = VecInit(s1_req.map(req => isCrossLine(req.startVAddr, req.endPosition)))
  private val s1_takenCfiOffset = s1_maybeRvcAlignInfo.takenCfiOffset

  private val s1_pTag   = s1_wayLookupEntry(0).pTag
  private val s1_ftqIdx = s1_req(0).ftqIdx

  // the offset of the start pc within the cache line
  private val s1_offset = VecInit(s1_req.map(_.startVAddr(blockOffBits - 1, 0)))

  private val s1_blkEndOffset = VecInit(s1_req.map { req =>
    val (_, endLineOffset) = getFetchBlockEndLineOffset(req.startVAddr, req.endPosition)
    Cat(endLineOffset, 0.U(instOffsetBits.W))
  })

  private val s1_lineSel = VecInit(s1_offset.map(getLineSel))

  /* *** PMP check (to be removed) *** */
  // if itlb has exception, pAddr can be invalid, therefore pmp check can be skipped do not do this now for timing
  toPmp.valid     := s1_valid // && !ExceptionType.hasException(s1_itlbException(i))
  toPmp.bits.addr := getPAddrFromPTag(s1_req(0).startVAddr, s1_pTag).toUInt
  toPmp.bits.size := 1.U
  toPmp.bits.cmd  := TlbCmd.exec
  private val s1_pmpException = ExceptionType.fromPmpResp(fromPmp)
  private val s1_pmpMmio      = fromPmp.mmio

  // merge s1 itlb/pmp exceptions, itlb has the highest priority, pmp next, note this `||` is overloaded
  // TODO: remove pmp check (do pmp check on ITLB refill), then we can remove this and allow cross-page 2-fetch
  private val s1_exception = VecInit(s1_exceptionInfo.map(info => info.itlbException || s1_pmpException))

  // do not fetch or consume a refill if this request is mmio
  private val s1_isMmio = s1_pmpMmio || Pbmt.isUncache(s1_wayLookupEntry(0).itlbPbmt)

  /* *******************************************************************
   * Receive data from sram and mshr
   * ******************************************************************* */

  private val s1_sramHits = VecInit((0 until MaxFetchReqNum).map(i => VecInit(s1_wayMask(i).map(_.orR))))

  private val s1_sramDatas = VecInit(fromData.map(_.datas))
  private val s1_sramCodes = VecInit(fromData.map(_.codes))

  private val s1_sramRespValid = RegNext(s0_fire)
  private val s1_lineValid = VecInit((0 until MaxFetchReqNum).map { i =>
    VecInit(s1_req(i).valid, s1_req(i).valid && s1_isCrossLine(i))
  })
  private val s1_sramValid = VecInit((0 until MaxFetchReqNum).map { i =>
    VecInit(s1_lineValid(i).map(s1_sramRespValid && _))
  })
  private val s1_bankSramValid = VecInit((0 until MaxFetchReqNum).map { i =>
    getBankValid(s1_sramValid(i), s1_offset(i))
  })

  // A refill belongs to the current stage-1 request only while that request
  // remains in stage 1. Do not carry its hit into a new request on turnover.
  private val s1_acceptMiss = s1_valid && !s1_fire && !s1_flush && !s1_isMmio
  private val s1_mshrValid = VecInit((0 until MaxFetchReqNum).map { i =>
    checkMshrHitVec(
      fromMiss,
      s1_req(i).vSetIdx,
      s1_pTag,
      VecInit(s1_lineValid(i).map(s1_acceptMiss && s1_exception(i).isNone && _)),
      allowCorrupt = true // we also need to update registers when fromMiss.bits.corrupt
    )
  })

  private val s1_bankMshrValid = VecInit((0 until MaxFetchReqNum).map { i =>
    getBankValid(s1_mshrValid(i), s1_offset(i))
  })
  private val s1_mshrDatas = fromMiss.bits.data.asTypeOf(Vec(DataBanks, UInt(ICacheDataBits.W)))

  // s1: MSHR path - align the raw map returned by the missUnit.
  // The missUnit returns one raw cache-line maybeRvcMap. Two fetch requests may access
  // the same cache line with different offsets, so generate a per-fetch-request
  // aligned map in one step. This mirrors the four SRAM alignment cases (done in s0
  // for the SRAM path); here it is done in s1 from the registered shift parameters.
  private val s1_mshrRawMaybeRvcMap     = fromMiss.bits.maybeRvcMap
  private val s1_mshrAlignedMaybeRvcMap = Wire(Vec(MaxFetchReqNum, UInt(MaxInstNumPerBlock.W)))
  s1_mshrAlignedMaybeRvcMap(0) := Mux(
    s1_mshrValid(0)(0),
    (s1_mshrRawMaybeRvcMap >> s1_shiftNum(0)).asUInt,
    (Cat(s1_mshrRawMaybeRvcMap, 0.U(1.W)) << s1_shiftNum(1)).asUInt
  )
  s1_mshrAlignedMaybeRvcMap(1) := Mux(
    s1_mshrValid(1)(0),
    Mux(
      s1_shouldShiftRight,
      (s1_mshrRawMaybeRvcMap >> s1_shiftNum(2)).asUInt,
      (s1_mshrRawMaybeRvcMap << s1_shiftNum(2)).asUInt
    ),
    (Cat(s1_mshrRawMaybeRvcMap, 0.U(2.W)) << s1_shiftNum(3)).asUInt
  )

  private val s1_mshrHitAny                = s1_mshrValid.flatten.reduce(_ || _)
  private val s1_mshrValidReg              = RegNext(s1_mshrValid)
  private val s1_bankMshrValidReg          = RegNext(s1_bankMshrValid)
  private val s1_mshrDatasReg              = RegEnable(s1_mshrDatas, s1_mshrHitAny)
  private val s1_mshrAlignedMaybeRvcMapReg = RegEnable(s1_mshrAlignedMaybeRvcMap, s1_mshrHitAny)

  private val s1_hits = VecInit((0 until MaxFetchReqNum).map { reqIdx =>
    VecInit((0 until PortNumber).map { portIdx =>
      DataHoldBypass(
        s1_mshrValidReg(reqIdx)(portIdx) || s1_sramHits(reqIdx)(portIdx),
        s1_mshrValidReg(reqIdx)(portIdx) || s1_sramValid(reqIdx)(portIdx)
      )
    })
  })

  private val s1_data = VecInit((0 until MaxFetchReqNum).map { reqIdx =>
    VecInit((0 until DataBanks).map { bankIdx =>
      DataHoldBypass(
        Mux(
          s1_bankMshrValidReg(reqIdx)(bankIdx),
          s1_mshrDatasReg(bankIdx),
          s1_sramDatas(reqIdx)(bankIdx)
        ),
        s1_bankMshrValidReg(reqIdx)(bankIdx) || s1_bankSramValid(reqIdx)(bankIdx)
      )
    }).asUInt
  })

  // s1: merge the SRAM/MSHR aligned maps into the final fetch-coordinate map.
  private val s1_alignedMaybeRvcMapVec = VecInit((0 until MaxFetchReqNum).map { reqIdx =>
    VecInit((0 until PortNumber).map { portIdx =>
      DataHoldBypass(
        Mux(
          s1_mshrValidReg(reqIdx)(portIdx),
          s1_mshrAlignedMaybeRvcMapReg(reqIdx),
          s1_sramAlignedMaybeRvcMap(reqIdx)(portIdx)
        ),
        RegNext(s0_fire) || s1_mshrValidReg(reqIdx)(portIdx)
      )
    })
  })

  private val s1_tlException = VecInit((0 until MaxFetchReqNum).map { reqIdx =>
    val reg = RegInit(0.U.asTypeOf(new ExceptionType))
    when(s0_fire) {
      reg := ExceptionType.None
    }.elsewhen(s1_mshrValid(reqIdx).reduce(_ || _)) {
      reg := reg || ExceptionType.fromTileLink(fromMiss.bits.corrupt, fromMiss.bits.denied, canAssert = fromMiss.valid)
    }
    reg
  })

  /* *** Update replacer on a hit (miss will be handled in MissUnit) *** */
  io.replacerTouch.req.zipWithIndex.foreach { case (reqPort, reqIdx) =>
    reqPort.zipWithIndex.foreach { case (port, portIdx) =>
      port.valid        := s1_sramValid(reqIdx)(portIdx) && s1_sramHits(reqIdx)(portIdx)
      port.bits.vSetIdx := s1_req(reqIdx).vSetIdx(portIdx)
      port.bits.way     := OHToUInt(s1_wayLookupEntry(reqIdx).waymask(portIdx))
    }
  }

  private val s1_vAddr = VecInit(s1_req.flatMap(req => req.vAddr))

  /* *** Fetch when miss or corrupt *** */
  private val s1_shouldFetch = VecInit((0 until MaxFetchReqNum).flatMap { reqIdx =>
    (0 until PortNumber).map { portIdx =>
      !s1_hits(reqIdx)(portIdx) &&
      s1_lineValid(reqIdx)(portIdx) &&
      s1_exception(reqIdx).isNone && !s1_isMmio
    }
  })

  dontTouch(s1_shouldFetch)

  private val toMissArbiter = Module(new Arbiter(new MissReqBundle, MaxFetchLineNum))

  // To avoid sending duplicate requests.
  private val s1_hasSend = VecInit((0 until MaxFetchLineNum).map { i =>
    ValidHold(
      toMissArbiter.io.in(i).fire,
      s1_fire,
      s1_flush
    )
  })

  private val s1_vSetIdx = VecInit(s1_req.flatMap(_.vSetIdx))

  (0 until MaxFetchLineNum).foreach { i =>
    toMissArbiter.io.in(i).valid         := s1_valid && s1_shouldFetch(i) && !s1_hasSend(i) && !s1_flush
    toMissArbiter.io.in(i).bits.blkPAddr := getBlkAddrFromPTag(s1_vAddr(i), s1_pTag)
    toMissArbiter.io.in(i).bits.vSetIdx  := s1_vSetIdx(i)
  }
  toMiss <> toMissArbiter.io.out

  XSPerfAccumulate("to_missUnit_stall", toMiss.valid && !toMiss.ready)

  private val s1_fetchFinish = !s1_shouldFetch.reduce(_ || _)

  // merge all exceptions, itlb/pmp has the highest priority, then from bus
  // parity check is deferred to s2 stage and sent to ifu via a separate port, not included here
  private val s1_exceptionOut = VecInit((s1_exception zip s1_tlException).map { case (e, tl) => e || tl })

  io.toIfu.req.valid := s1_valid && s1_fetchFinish && !s1_flush
  io.toIfu.req.bits.maybeRvcMap :=
    s1_alignedMaybeRvcMapVec.flatten.zip(s1_alignedMaybeRvcMaskVec.flatten).map { case (a, b) => a & b }.reduce(_ | _)
  io.toIfu.req.bits.firstRange := s1_firstBlockRange
  io.toIfu.req.bits.totalRange := Mux(s1_twoFetchValid, s1_totalBlockRange, s1_firstBlockRange)
  io.toIfu.req.bits.info.zipWithIndex.foreach { case (req, i) =>
    req.valid                := s1_req(i).valid
    req.startVAddr           := s1_req(i).startVAddr
    req.ftqIdx               := s1_req(i).ftqIdx
    req.takenCfiOffset.valid := s1_req(i).taken
    req.takenCfiOffset.bits  := s1_takenCfiOffset(i)
    req.size                 := s1_takenCfiOffset(i) +& 1.U
    req.data                 := s1_data(i)
    req.perf_isCrossLine     := s1_isCrossLine(i)

    req.icacheMeta.exception          := s1_exceptionOut(i)
    req.icacheMeta.pmpMmio            := s1_pmpMmio
    req.icacheMeta.isBackendException := s1_req(i).hasBackendException
    req.icacheMeta.hasSatpFlush       := s1_req(i).hasSatpFlush
    req.icacheMeta.isForVSnonLeafPTE  := s1_exceptionInfo(i).isForVSnonLeafPTE
    req.icacheMeta.itlbPbmt           := s1_wayLookupEntry(i).itlbPbmt
    req.icacheMeta.pAddr              := getPAddrFromPTag(s1_vAddr(2 * i), s1_pTag)
    req.icacheMeta.gpAddr             := s1_exceptionInfo(i).gpAddr
  }
  private val s1_bpuFlush = io.flushFromBpu.shouldFlushByStage3(s1_ftqIdx, s1_valid)
  s1_flush := io.flush || s1_bpuFlush
  s1_ready := (s1_fetchFinish && io.toIfu.req.ready) || !s1_valid
  s1_fire  := s1_valid && s1_fetchFinish && io.toIfu.req.ready && !s1_flush

  /* ICache Stage 2
   * - Ecc check
   * - response to Ifu
   * - redirect if EnableCorruptRefetch (TODO)
   */
  // NOTE: s2 is used only for parity check, this s2_valid is used for assertion etc.,
  //       the actual s2_valid is controlled in Ifu, so we don't need an accurate s2_fire here.
  //       also, s1_fire does not need to consider s2_ready, the actual s2_ready is io.toIfu.req.ready.
  private val s2_valid = ValidHold(s1_sramRespValid, false.B, s2_flush)
  // For the similar reason, s2_fire is not a standard valid && ready, just "fire" to toIfu.corrupt and BEU
  private val s2_fire = RegNext(s1_fire)

  private val s2_wayLookupEntry = RegEnable(s1_wayLookupEntry, s1_sramRespValid)
  private val s2_pTag           = RegEnable(s1_pTag, s1_sramRespValid)
  private val s2_reqValid       = RegEnable(VecInit(s1_req.map(_.valid)), s1_sramRespValid)
  private val s2_wayMask        = RegEnable(s1_wayMask, s1_sramRespValid)
  private val s2_vAddr          = RegEnable(VecInit(s1_req.map(_.vAddr)), s1_sramRespValid)
  private val s2_sramDatas      = RegEnable(s1_sramDatas, s1_sramRespValid)
  private val s2_sramCodes      = RegEnable(s1_sramCodes, s1_sramRespValid)
  private val s2_offset         = RegEnable(s1_offset, s1_sramRespValid)
  private val s2_blkEndOffset   = RegEnable(s1_blkEndOffset, s1_sramRespValid)
  private val s2_bankSramValid  = RegEnable(s1_bankSramValid, s1_sramRespValid)
  private val s2_sramHits       = RegEnable(s1_sramHits, s1_sramRespValid)
  private val s2_isCrossLine    = RegEnable(s1_isCrossLine, s1_sramRespValid)

  // make corrupt-related info as a bundle for easier selection
  private class CorruptedInfo extends Bundle {
    val vAddr:   Pc   = Pc()
    val wayMask: UInt = UInt(wayBits.W)
    val isMeta:  Bool = Bool()
    val isData:  Bool = Bool()

    def vSetIdx: UInt = get_idx(vAddr)
  }
  private val s2_corruptInfo = VecInit((0 until MaxFetchReqNum).map { reqIdx =>
    val metaCorrupt = checkMetaEcc(
      VecInit(s2_wayLookupEntry(reqIdx).maybeRvcMap.map(rvc => ICacheMetadata(s2_pTag, rvc))),
      s2_wayLookupEntry(reqIdx).metaCodes,
      s2_wayMask(reqIdx),
      eccEnable && s2_reqValid(reqIdx),
      s2_isCrossLine(reqIdx)
    )

    val dataCorrupt = checkDataEcc(
      s2_sramDatas(reqIdx),
      s2_sramCodes(reqIdx),
      eccEnable && s2_reqValid(reqIdx),
      getBankSel(s2_offset(reqIdx), s2_blkEndOffset(reqIdx), s2_isCrossLine(reqIdx)),
      s2_bankSramValid(reqIdx),
      s2_sramHits(reqIdx)
    )

    /* NOTE: if !s2_isCrossLine:
     * - s2_metaCorrupt(1) should be false.B (as waymask(1) is invalid, and meta ecc is not checked)
     * - s2_dataCorrupt(1) should also be false.B, as getLineSel() should not select line(1)
     * so we don't need to check s2_isCrossLine in the following io.errors and toMetaFlush ports
     * we add a sanity check to make sure the above assumption holds
     */
    when(s2_valid) {
      assert(
        !(!s2_isCrossLine(reqIdx) && (metaCorrupt(1) || dataCorrupt(1))),
        "meta or data corrupt detected on line 1 but s2_isCrossLine is false.B"
      )
    }

    VecInit((0 until PortNumber).map { portIdx =>
      // Send result to Ifu
      // NOTE: s2_valid is set to true in RegNext(s1_sramRespValid), but at this point, s1 may be blocked due to
      // an IFU pipeline stall. In this case, we should not update toIfu.corrupt until s1_fire.
      // So here we use a DataHoldBypass like a real s2-stage (aligned with Ifu s1), which is updated in
      // the same cycle as s2_fire (RegNext(s1_fire)) and holds until the next update.
      io.toIfu.corrupt(reqIdx)(portIdx) := DataHoldBypass(metaCorrupt(portIdx) || dataCorrupt(portIdx), s2_fire)

      val info = Wire(Valid(new CorruptedInfo))
      info.valid        := metaCorrupt(portIdx) || dataCorrupt(portIdx)
      info.bits.vAddr   := s2_vAddr(reqIdx)(portIdx).unGuard
      info.bits.wayMask := s2_wayMask(reqIdx)(portIdx)
      info.bits.isMeta  := metaCorrupt(portIdx)
      info.bits.isData  := dataCorrupt(portIdx)
      info
    })
  })

  // If EnableCorruptRefetch, flush metaArray to prepare for re-fetch
  // metaArray supports 2 interleaved flush req, so here we select the first corrupted req and flush its 2 ports
  private val s2_firstCorruptReqInfo = PriorityMux(s2_corruptInfo.map { info =>
    info.map(_.valid).reduce(_ || _) -> info
  })
  (toMetaFlush zip s2_firstCorruptReqInfo).foreach { case (flush, info) =>
    if (EnableCorruptRefetch) {
      flush.valid        := info.valid && s2_fire
      flush.bits.vSetIdx := info.bits.vSetIdx
      // if is meta corrupt, clear all way (since waymask may be unreliable)
      // if is data corrupt, only clear the way that has error
      flush.bits.waymask := Mux(info.bits.isMeta, Fill(nWays, true.B), info.bits.wayMask)
    } else {
      flush.valid := false.B
      flush.bits  := DontCare
    }
  }

  // TODO: send frontend redirect to do re-fetch
  if (EnableCorruptRefetch) {
    println("Warn: ICache corrupt re-fetch is being rewritten, not working now")
  }

  // RERI accepts one ICache event per cycle, so select the first corrupt port.
  private val s2_firstCorruptPortInfo = PriorityMux(s2_firstCorruptReqInfo.map(info => info.valid -> info))
  io.error.valid           := s2_firstCorruptPortInfo.valid && s2_fire
  io.error.bits.severity   := Mux(io.error.valid, SeverityLevel.UEC, SeverityLevel.NONE)
  io.error.bits.errorPaddr := getPAddrFromPTag(s2_firstCorruptPortInfo.bits.vAddr, s2_pTag).toUInt
  io.error.bits.errorSource :=
    Mux(s2_firstCorruptPortInfo.bits.isMeta, ErrorSource.addressError, ErrorSource.dataError)

  s2_flush := io.flush

  /* *** perf *** */
  private val perf_s1PendingMiss = s1_valid && !s1_fetchFinish
  private val perf_waitingMeta   = io.fromFtq.valid && !io.fromWayLookup.valid

  private val perf_waylookupEmptyReason = RegInit(TopDownCounters.FrontendOtherCoreStall.id.U)
  when(io.topdownOverride.valid) {
    perf_waylookupEmptyReason := io.topdownOverride.bits.reason
  }.elsewhen(io.perf_prefetch.bpuFlush) {
    perf_waylookupEmptyReason := TopDownCounters.OverrideBubble.id.U
  }.elsewhen(io.perf_prefetch.pendingItlbMiss) {
    perf_waylookupEmptyReason := TopDownCounters.ITLBMissBubble.id.U
  }.elsewhen(io.perf_prefetch.pendingUpdate) {
    perf_waylookupEmptyReason := TopDownCounters.ICacheStructualConflict.id.U
  }

  // topdown: fromFtq -> toIfu has 1 stage
  private val topdownPipe = Module(new TopDownPipeline(1))
  topdownPipe.io.in := io.fromFtq.bits.topdown
  topdownPipe.setReason(
    0,
    Seq(
      s0_bpuFlush                                           -> TopDownCounters.OverrideBubble,
      (s0_valid && !toData.ready)                           -> TopDownCounters.ICacheStructualConflict,
      (perf_waitingMeta && io.perf_waylookup.pendingUpdate) -> TopDownCounters.ICacheStructualConflict,
      (perf_waitingMeta && io.perf_waylookup.empty)         -> perf_waylookupEmptyReason
    )
  )
  topdownPipe.setReason(
    1,
    Seq(
      s1_bpuFlush        -> TopDownCounters.OverrideBubble,
      perf_s1PendingMiss -> TopDownCounters.ICacheMissBubble
    )
  )
  topdownPipe.setReason(Seq(io.topdownOverride.valid -> io.topdownOverride.bits.reason))
  io.toIfu.topdown := topdownPipe.io.out

  // when fired, tell ifu raw hit state of each cache line
  // NOTE: we cannot use s2_hits, it will be reset when refilled from L2
  io.perf.rawHits := s1_sramHits(0) // FIXME
  // tell ICache top when handling miss
  io.perf.pendingMiss := perf_s1PendingMiss

  XSPerfAccumulate("stallCycles_fetch_icacheMain", !s1_fire)
  XSPerfAccumulate("stallCycles_fetch_icacheMain_prefetch", perf_waitingMeta)
  XSPerfAccumulate("stallCycles_fetch_icacheMain_dataArray", s0_valid && !toData.ready)
  XSPerfAccumulate("stallCycles_fetch_icacheMain_missUnit", perf_s1PendingMiss)

  private class AccessTrace extends Bundle {
    val vAddr:      UInt      = UInt(VAddrBits.W)
    val pAddr:      UInt      = UInt(PAddrBits.W)
    val wayMask:    Vec[UInt] = Vec(PortNumber, UInt(nWays.W))
    val crossLine:  Bool      = Bool()
    val waitRefill: UInt      = UInt(XLEN.W)
    val rawHits:    Vec[Bool] = Vec(PortNumber, Bool())

    val exception: ExceptionType = new ExceptionType
    val pmpMmio:   Bool          = Bool()
    val itlbPbmt:  UInt          = UInt(Pbmt.width.W)
  }

  private val perf_waitRefill = RegInit(0.U(XLEN.W))
  when(s1_valid && !s1_fetchFinish) {
    perf_waitRefill := perf_waitRefill + 1.U
  }.elsewhen(s1_fetchFinish || s1_flush) {
    perf_waitRefill := 0.U
  }

  (0 until MaxFetchReqNum).foreach { i =>
    val accessTrace = Wire(new AccessTrace)
    accessTrace.vAddr      := s1_vAddr(i).toUInt
    accessTrace.pAddr      := getPAddrFromPTag(s1_vAddr(i), s1_pTag).toUInt
    accessTrace.wayMask    := s1_wayMask(i)
    accessTrace.crossLine  := s1_isCrossLine(i)
    accessTrace.waitRefill := perf_waitRefill
    accessTrace.exception  := s1_exceptionOut(i)
    accessTrace.pmpMmio    := s1_pmpMmio
    accessTrace.itlbPbmt   := s1_wayLookupEntry(i).itlbPbmt
    accessTrace.rawHits    := s1_sramHits(i)

    val accessTable = ChiselDB.createTable(s"ICacheAccessTable$i", new AccessTrace, EnableTrace)
    accessTable.log(
      data = accessTrace,
      en = s1_fire && s1_req(i).valid,
      clock = clock,
      reset = reset
    )
  }

  /* *** difftest refill check *** */
//  if (env.EnableDifftest) {
//    val bankSel = getBankSel(s1_offset(0), s1_blkEndOffset, s1_fetchReq(0).isCrossLine)
//
//    // do difftest for each fetched cache line
//    s1_vAddr(0).zipWithIndex.foreach { case (va, i) =>
//      val difftest = DifftestModule(new DiffRefillEvent, dontCare = true)
//      difftest.coreid := io.hartId
//      difftest.index  := (3 + i).U // magic number 3/4: ICache MainPipe refill test
//
//      difftest.valid := false.B
////      difftest.valid := s1_fire && !(
////        toIfu.bits.exception.hasException ||
////          toIfu.bits.pmpMmio ||
////          Pbmt.isUncache(toIfu.bits.itlbPbmt)
////      )
//      difftest.addr := Cat(getBlkAddrFromPTag(va, s1_pTag(0)), 0.U(blockOffBits.W))
//      difftest.data := s1_datas.asTypeOf(difftest.data)
//      // NOTE: each mask bit controls (512bit / difftest.mask.getWidth) (currently 64bit) comparison
//      // this only works for DataBanks <= difftest.mask.getWidth (and isPow2)
//      difftest.mask := VecInit((0 until difftest.mask.getWidth).map { j =>
//        // the i-th mask locates in (i / (difftest.mask.getWidth / DataBanks)) bank
//        bankSel(i)(j / (difftest.mask.getWidth / DataBanks))
//      }).asUInt
//    }
//  }
}
