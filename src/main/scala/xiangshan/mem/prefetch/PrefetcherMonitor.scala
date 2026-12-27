package xiangshan.mem.prefetch

import org.chipsalliance.cde.config.Parameters
import chisel3._
import chisel3.util._
import utils._
import utility._
import xiangshan._
import xiangshan.backend.rob.Rob.RobDebugRollingIO
import xiangshan.mem.L1PrefetchReq
import xiangshan.mem.HasL1PrefetchSourceParameter
import xiangshan.mem.prefetch.temporal.{TPMonitor, TPMonitorParam, TPResidencyEvents}

class PrefetchControlBundle()(implicit p: Parameters) extends XSBundle with HasStreamPrefetchHelper {
  val dynamic_depth = UInt(DEPTH_BITS.W)
  val flush = Bool()
  val enable = Bool()
  val confidence = UInt(1.W)
}

class PipePrefetchStatBundle()(implicit p: Parameters) extends XSBundle with HasL1PrefetchSourceParameter {
  val total_prefetch = Bool() // from loadpipe s2, pf req sent
  val pf_late_in_cache = Bool() // from loadpipe s2, pf req sent but hit
  val pf_late_in_cache_source = UInt(L1PfSourceBits.W) // from loadpipe s2, pf req sent but hit, hit's source
  val nack_prefetch = Bool() // from loadpipe s2, pf req miss but nack
  val pf_source = UInt(L1PfSourceBits.W)

  val hit_pf_in_cache = Bool() // from loadpipe s3, pf block hit by demand, clear pf flag
  val hit_source = UInt(L1PfSourceBits.W)

  val demand_miss = Bool() // from loadpipe s2, demand req miss
  val pollution = Bool() // from loadpipe s2, bloom filter speculate pollution
}

class ReplPrefetchStatBundle()(implicit p: Parameters) extends XSBundle with HasL1PrefetchSourceParameter {
  val pf_useless = Bool() // from mainpipe replace, prefetch block but not accessed
  val pf_source_useless = UInt(L1PfSourceBits.W)

  val hit_pf_in_cache = Bool() // from mainpipe, refill accessed pf block | store req hit pf block
  val hit_pf_source_in_cache = UInt(L1PfSourceBits.W)
}

class MissPrefetchStatBundle()(implicit p: Parameters) extends XSBundle with HasL1PrefetchSourceParameter {
  val pf_late_in_mshr = Bool() // from missqueue, pf req match a existing mshr
  val pf_late_in_mshr_source = UInt(L1PfSourceBits.W) // from missqueue, pf req match a existing mshr, it's source type
  val prefetch_miss = Bool() // from missqueue, pf req allocate a new mshr
  val pf_source = UInt(L1PfSourceBits.W)

  val hit_pf_in_mshr = UInt(MissReqPortCount.W) // count of demand ports matching an existing prefetch
  val hit_pf_in_mshr_valid = Vec(MissReqPortCount, Bool())
  val hit_pf_in_mshr_source = Vec(MissReqPortCount, UInt(L1PfSourceBits.W)) // from missqueue, the pf source of demand miss matched
  val load_miss = UInt(MissReqPortCount.W) // from missqueue, load demand miss allocate a new mshr

  def setUsefulHits(matchesByPort: Seq[Seq[(Bool, UInt)]]): Unit = {
    require(matchesByPort.size == MissReqPortCount)
    for ((matches, port) <- matchesByPort.zipWithIndex) {
      hit_pf_in_mshr_valid(port) := VecInit(matches.map(_._1)).asUInt.orR
      hit_pf_in_mshr_source(port) := ParallelMux(matches)
    }
    hit_pf_in_mshr := PopCount(hit_pf_in_mshr_valid)
  }
}

class PrefetcherMonitorBundle()(implicit p: Parameters) extends XSBundle with HasL1PrefetchSourceParameter {
  val loadinfo = Input(Vec(LoadPipelineWidth, new PipePrefetchStatBundle))
  val maininfo = Input(new PipePrefetchStatBundle)
  val missinfo = Input(new MissPrefetchStatBundle)
  val replinfo = Input(new ReplPrefetchStatBundle)
  val tpResidencyEvents = Option.when(hasL1TP)(Input(new TPResidencyEvents(LoadPipelineWidth)))

  val clear_flag = Input(Vec(LoadPipelineWidth, Bool()))

  val pf_ctrl = Output(Vec(L1PrefetcherNum, new PrefetchControlBundle))

  val debugRolling = Flipped(new RobDebugRollingIO)
}

class PrefetcherMonitor()(implicit p: Parameters) extends XSModule with HasStreamPrefetchHelper {
  val io = IO(new PrefetcherMonitorBundle)

  val prefetch_info = Wire(new L1PrefetchStatisticBundle)
  prefetch_info.loadinfo := io.loadinfo 
  prefetch_info.missinfo := io.missinfo
  prefetch_info.maininfo := io.maininfo
  prefetch_info.replinfo := io.replinfo

  for (i <- 0 until LoadPipelineWidth) {
    when(io.clear_flag(i)) {
      prefetch_info.loadinfo(i).hit_pf_in_cache := false.B
    }
  }

  val StreamMonitor = Module(new L1PrefetchMonitor(PrefetcherMonitorParam.fromString("stream")))
  val StrideMonitor = Module(new L1PrefetchMonitor(PrefetcherMonitorParam.fromString("stride")))
  val BertiMonitor = Module(new L1PrefetchMonitor(PrefetcherMonitorParam.fromString("berti")))

  StreamMonitor.io.prefetch_info:= RegNext(prefetch_info)
  StrideMonitor.io.prefetch_info := RegNext(prefetch_info)
  BertiMonitor.io.prefetch_info := RegNext(prefetch_info)
  
  // TP controls only its sender. Flush and depth remain local to the spatial prefetchers.
  io.pf_ctrl(0) := StreamMonitor.io.pf_ctrl
  io.pf_ctrl(1) := StrideMonitor.io.pf_ctrl
  val tpCtrl = io.pf_ctrl(L1TemporalCtrl)
  tpCtrl := 0.U.asTypeOf(tpCtrl)
  if (hasL1TP) {
    val tpMonitor = Module(new TPMonitor(new TPMonitorParam, useResidencyEvents = true))
    tpMonitor.io.info := RegNext(prefetch_info, 0.U.asTypeOf(prefetch_info))
    tpMonitor.io.events.get := RegNext(io.tpResidencyEvents.get, 0.U.asTypeOf(io.tpResidencyEvents.get))
    tpMonitor.io.dynamic := Constantin.createRecord(
      s"TP_enableDynamicPrefetcher${p(XSCoreParamsKey).HartId}", initValue = true)
    tpCtrl.enable := tpMonitor.io.enable
  }

  // ldu 0, 1, 2 can only have one prefetch request at a time
  val total_prefetch = io.loadinfo.map(t => t.total_prefetch).reduce(_ || _) || io.maininfo.total_prefetch
  val nack_prefetch_raw = io.loadinfo.map(t => t.nack_prefetch).reduce(_ || _) || io.maininfo.nack_prefetch
  val pf_late_in_cache = io.loadinfo.map(t => t.pf_late_in_cache).reduce(_ || _) || io.maininfo.pf_late_in_cache
  val pf_late_in_mshr = io.missinfo.pf_late_in_mshr
  val nack_prefetch = nack_prefetch_raw && !pf_late_in_mshr
  val pf_late = pf_late_in_cache.asUInt + pf_late_in_mshr.asUInt
  // demand accesses from different ldu may hit different prefetch blocks
  val hit_pf_in_cache = PopCount(prefetch_info.loadinfo.map(t => t.hit_pf_in_cache) ++ Seq(prefetch_info.maininfo.hit_pf_in_cache))
  val hit_pf_in_mshr = io.missinfo.hit_pf_in_mshr
  val hit_pf = hit_pf_in_cache + hit_pf_in_mshr.asUInt
  val pf_useless = io.replinfo.pf_useless
  val prefetch_miss = io.missinfo.prefetch_miss
  val load_miss_to_mshr = io.missinfo.load_miss
  // ldu 0, 1, 2 can have multiple demand accesses at a time
  val demand_miss_in_ldu = PopCount(io.loadinfo.map(t => t.demand_miss))
  val pollution = PopCount(io.loadinfo.map(t => t.pollution))
  
  XSPerfAccumulate("l1DemandMiss", demand_miss_in_ldu)
  XSPerfAccumulate("l1prefetchSent", total_prefetch)
  XSPerfAccumulate("l1prefetchHit", hit_pf)
  XSPerfAccumulate("l1prefetchHitInCache", hit_pf_in_cache)
  XSPerfAccumulate("l1prefetchHitInMSHR", hit_pf_in_mshr)
  XSPerfAccumulate("l1prefetchLate", pf_late)
  XSPerfAccumulate("l1prefetchLateInCache", pf_late_in_cache)
  XSPerfAccumulate("l1prefetchLateInMSHR", pf_late_in_mshr)
  XSPerfAccumulate("l1prefetchUseless", pf_useless)
  XSPerfAccumulate("l1prefetchDropByNack", nack_prefetch)
  XSPerfAccumulate("mshr_count_Prefetch", prefetch_miss)
  XSPerfAccumulate("mshr_count_CPU", load_miss_to_mshr)
  XSPerfAccumulate("cache_pollution", pollution)

  // Keep the existing aggregate counters above unchanged. These counters use
  // the same events, with source attribution, so one perf dump can be compared
  // across prefetcher implementations.
  val matrixSources = Seq(
    ("stream", L1_HW_PREFETCH_STREAM),
    ("stride", L1_HW_PREFETCH_STRIDE),
    ("store", L1_HW_PREFETCH_STORE),
    ("berti", L1_HW_PREFETCH_BERTI),
    ("temporal", L1_HW_PREFETCH_TEMPORAL),
    ("lldp", L1_HW_PREFETCH_LLDP)
  )

  for ((name, source) <- matrixSources) {
    val requests = PopCount(io.loadinfo.map(t =>
      t.total_prefetch && t.pf_source === source
    ) :+ (io.maininfo.total_prefetch && io.maininfo.pf_source === source))
    val lateInCache = PopCount(io.loadinfo.map(t =>
      t.pf_late_in_cache && t.pf_source === source
    ) :+ (io.maininfo.pf_late_in_cache && io.maininfo.pf_source === source))
    val lateInMshr = io.missinfo.pf_late_in_mshr && io.missinfo.pf_source === source
    val allocatedMshr = io.missinfo.prefetch_miss && io.missinfo.pf_source === source
    val usefulInCache = PopCount(prefetch_info.loadinfo.map(t =>
      t.hit_pf_in_cache && t.hit_source === source
    ) :+ (io.replinfo.hit_pf_in_cache && io.replinfo.hit_pf_source_in_cache === source))
    val usefulInMshr = PopCount((0 until MissReqPortCount).map(i =>
      io.missinfo.hit_pf_in_mshr_valid(i) && io.missinfo.hit_pf_in_mshr_source(i) === source
    ))
    val unusedEviction = io.replinfo.pf_useless && io.replinfo.pf_source_useless === source
    val nackPrefetchRaw = PopCount(io.loadinfo.map(t =>
      t.nack_prefetch && t.pf_source === source
    ) :+ (io.maininfo.nack_prefetch && io.maininfo.pf_source === source))
    val droppedByNack = Mux(io.missinfo.pf_late_in_mshr, 0.U, nackPrefetchRaw)

    XSPerfAccumulate(s"l1pfMatrix_${name}_requests", requests)
    XSPerfAccumulate(s"l1pfMatrix_${name}_lateInCache", lateInCache)
    XSPerfAccumulate(s"l1pfMatrix_${name}_lateInMshr", lateInMshr)
    XSPerfAccumulate(s"l1pfMatrix_${name}_allocatedMshr", allocatedMshr)
    XSPerfAccumulate(s"l1pfMatrix_${name}_usefulInCache", usefulInCache)
    XSPerfAccumulate(s"l1pfMatrix_${name}_usefulInMshr", usefulInMshr)
    XSPerfAccumulate(s"l1pfMatrix_${name}_unusedEviction", unusedEviction)
    XSPerfAccumulate(s"l1pfMatrix_${name}_droppedByNack", droppedByNack)
  }
  // The pre-existing Bloom-filter event has no prefetch-source tag. Retain it
  // as a cache-wide pollution proxy instead of assigning it to a source.
  // rolling by instr
  XSPerfRolling(
    "L1PrefetchAccuracyIns",
    hit_pf_in_cache, total_prefetch,
    1000, io.debugRolling.robTrueCommit, clock, reset
  )
  
  XSPerfRolling(
    "L1PrefetchLatenessIns",
    hit_pf_in_mshr, prefetch_miss,
    1000, io.debugRolling.robTrueCommit, clock, reset
  )

  XSPerfRolling(
    "L1PrefetchPollutionIns",
    pollution, demand_miss_in_ldu,
    1000, io.debugRolling.robTrueCommit, clock, reset
  )

  XSPerfRolling(
    "IPCIns",
    io.debugRolling.robTrueCommit, 1.U,
    1000, io.debugRolling.robTrueCommit, clock, reset
  )
}

class L1PrefetchStatisticBundle()(implicit p: Parameters) extends XSBundle {
  val loadinfo = Vec(LoadPipelineWidth, new PipePrefetchStatBundle)
  val maininfo = new PipePrefetchStatBundle
  val missinfo = new MissPrefetchStatBundle
  val replinfo = new ReplPrefetchStatBundle
}

class L1PrefetchMonitorBundle()(implicit p: Parameters) extends XSBundle {
  val prefetch_info = Input(new L1PrefetchStatisticBundle)

  val pf_ctrl = Output(new PrefetchControlBundle)
}

class L1PrefetchMonitor(param : PrefetcherMonitorParam)(implicit p: Parameters) extends XSModule with HasStreamPrefetchHelper {
  val io = IO(new L1PrefetchMonitorBundle)

  val depth = Reg(UInt(DEPTH_BITS.W))
  val flush = RegInit(false.B)
  val enable = RegInit(true.B)
  val confidence = RegInit(param.confidence.U(1.W))

  // TODO: mshr number
  // mshr full && load miss && load send mshr req && !load match,  -> decr nmax prefetch
  // mshr free

  io.pf_ctrl.dynamic_depth := depth
  io.pf_ctrl.flush := flush
  io.pf_ctrl.enable := enable
  io.pf_ctrl.confidence := confidence

  val depth_const = Wire(UInt(DEPTH_BITS.W))
  depth_const := Constantin.createRecord(s"${param.name}_depth${p(XSCoreParamsKey).HartId}", initValue = 32)

  val total_prefetch_cnt = RegInit(0.U((log2Up(param.TIMELY_CHECK_INTERVAL) + 1).W))
  val pf_late_in_cache_cnt = RegInit(0.U((log2Up(param.TIMELY_CHECK_INTERVAL) + 1).W))
  val pf_late_in_mshr_cnt = RegInit(0.U((log2Up(param.TIMELY_CHECK_INTERVAL) + 1).W))

  val hit_pf_in_cache_cnt = RegInit(0.U((log2Up(param.VALIDITY_CHECK_INTERVAL) + 1).W))
  val pf_useless_cnt = RegInit(0.U((log2Up(param.VALIDITY_CHECK_INTERVAL) + 1).W))

  val back_off_cnt = RegInit(0.U((log2Up(param.BACK_OFF_INTERVAL) + 1).W))
  val low_conf_cnt = RegInit(0.U((log2Up(param.LOW_CONF_INTERVAL) + 1).W))

  val timely_reset = (total_prefetch_cnt === param.TIMELY_CHECK_INTERVAL.U) || (pf_late_in_cache_cnt >= param.TIMELY_CHECK_INTERVAL.U)
  val validity_reset = (hit_pf_in_cache_cnt + pf_useless_cnt) === param.VALIDITY_CHECK_INTERVAL.U
  val back_off_reset = back_off_cnt === param.BACK_OFF_INTERVAL.U
  val conf_reset = low_conf_cnt === param.LOW_CONF_INTERVAL.U

  val total_prefetch = io.prefetch_info.loadinfo.map(t => t.total_prefetch && param.isMyType(t.pf_source)).reduce(_ || _) || (io.prefetch_info.maininfo.total_prefetch && param.isMyType(io.prefetch_info.maininfo.pf_source))
  val pf_late_in_cache = io.prefetch_info.loadinfo.map(t => t.pf_late_in_cache && param.isMyType(t.pf_source)).reduce(_ || _) || (io.prefetch_info.maininfo.pf_late_in_cache && param.isMyType(io.prefetch_info.maininfo.pf_source))
  val nack_prefetch_raw = io.prefetch_info.loadinfo.map(t => t.nack_prefetch && param.isMyType(t.pf_source)).reduce(_ || _) || (io.prefetch_info.maininfo.nack_prefetch && param.isMyType(io.prefetch_info.maininfo.pf_source))
  val pf_late_in_mshr = io.prefetch_info.missinfo.pf_late_in_mshr && param.isMyType(io.prefetch_info.missinfo.pf_source)
  val nack_prefetch = nack_prefetch_raw && !pf_late_in_mshr
  val hit_pf_in_cache = PopCount(io.prefetch_info.loadinfo.map(t => t.hit_pf_in_cache && param.isMyType(t.hit_source)) ++ Seq(io.prefetch_info.maininfo.hit_pf_in_cache && param.isMyType(io.prefetch_info.replinfo.hit_pf_source_in_cache)))
  val pf_useless = io.prefetch_info.replinfo.pf_useless && param.isMyType(io.prefetch_info.replinfo.pf_source_useless)
  val prefetch_miss = io.prefetch_info.missinfo.prefetch_miss && param.isMyType(io.prefetch_info.missinfo.pf_source)
  val hit_pf_in_mshr = PopCount((0 until MissReqPortCount).map(i =>
    io.prefetch_info.missinfo.hit_pf_in_mshr_valid(i) &&
      param.isMyType(io.prefetch_info.missinfo.hit_pf_in_mshr_source(i))
  ))
  val hit_pf = hit_pf_in_cache + hit_pf_in_mshr
  val pf_late = pf_late_in_cache.asUInt + pf_late_in_mshr

  total_prefetch_cnt := Mux(timely_reset, 0.U, total_prefetch_cnt + total_prefetch)
  pf_late_in_cache_cnt := Mux(timely_reset, 0.U, pf_late_in_cache_cnt + pf_late_in_cache)
  pf_late_in_mshr_cnt := Mux(timely_reset, 0.U, pf_late_in_mshr_cnt + pf_late_in_mshr)
  hit_pf_in_cache_cnt := Mux(validity_reset, 0.U, hit_pf_in_cache_cnt + hit_pf_in_cache)
  pf_useless_cnt := Mux(validity_reset, 0.U, pf_useless_cnt + pf_useless)

  back_off_cnt := Mux(back_off_reset, 0.U, back_off_cnt + !enable)
  low_conf_cnt := Mux(conf_reset, 0.U, low_conf_cnt + !confidence.asBool)

  val trigger_late_hit = timely_reset && (pf_late_in_cache_cnt >= param.LATE_HIT_THRESHOLD.U)
  val trigger_late_miss = timely_reset && (pf_late_in_mshr_cnt >= param.LATE_MISS_THRESHOLD.U)
  val trigger_pf_useless = validity_reset && (pf_useless_cnt >= param.BAD_THRESHOLD.U)
  val trigger_disable = validity_reset && (pf_useless_cnt >= param.DISABLE_THRESHOLD.U)

  flush := Mux(flush, false.B, flush)
  enable := Mux(back_off_reset, true.B, enable)
  confidence := Mux(conf_reset, 1.U(1.W), confidence)

  when(trigger_pf_useless) {
    depth := Mux(depth === 1.U, depth, depth >> 1)
  }
  when(trigger_disable) {
    confidence := 0.U(1.W)
    enable := false.B
    flush := true.B
  }

  when(trigger_late_miss) {
    depth := Mux(depth === (1 << (DEPTH_BITS - 1)).U, depth, depth << 1)
  }.elsewhen(trigger_late_hit) {
    // for now, late hit will disable the prefether
    confidence := 0.U(1.W)
    enable := false.B
  }

  val enableDynamicPrefetcher_const = Constantin.createRecord(s"${param.name}_enableDynamicPrefetcher${p(XSCoreParamsKey).HartId}", initValue = 1)
  val enableDynamicPrefetcher = (enableDynamicPrefetcher_const === 1.U)

  when(!enableDynamicPrefetcher) {
    depth := depth_const
    flush := false.B
    enable := true.B
    confidence := 1.U
  }.otherwise {
    // for now, only dynamically disable prefetcher, without depth and flush
    depth := depth_const
    flush := false.B
  }

  when(reset.asBool) {
    depth := depth_const
  }

  val pfTypes: Seq[(String, UInt => Bool)] = Seq(
    // (name, PfSource)
    ("Demand", isDemand),
    ("Stream", isFromStream),
    ("Stride", isFromStride),
    ("Berti", isFromBerti)
  )
  XSPerfAccumulate(s"l1prefetchSent${param.name}", total_prefetch)
  XSPerfAccumulate(s"l1prefetchHit${param.name}", hit_pf)
  XSPerfAccumulate(s"l1prefetchHitInCache${param.name}", hit_pf_in_cache)
  XSPerfAccumulate(s"l1prefetchHitInMSHR${param.name}", hit_pf_in_mshr)
  XSPerfAccumulate(s"l1prefetchLate${param.name}", pf_late)
  XSPerfAccumulate(s"l1prefetchLateInCache${param.name}", pf_late_in_cache)
  XSPerfAccumulate(s"l1prefetchLateInMSHR${param.name}", pf_late_in_mshr)
  for ((x, isLateHitX) <- pfTypes) {
    XSPerfAccumulate(s"l1prefetchLateInCache${param.name}_Hit${x}", PopCount(
      io.prefetch_info.loadinfo.map(y =>
        y.pf_late_in_cache && param.isMyType(y.pf_source) && isLateHitX(y.pf_late_in_cache_source)
    )))
    XSPerfAccumulate(s"l1prefetchLateInMSHR${param.name}_Hit${x}",
      io.prefetch_info.missinfo.pf_late_in_mshr && param.isMyType(io.prefetch_info.missinfo.pf_source)
        && isLateHitX(io.prefetch_info.missinfo.pf_late_in_mshr_source)
    )
  }
  XSPerfAccumulate(s"l1prefetchUseless${param.name}", pf_useless)
  XSPerfAccumulate(s"l1prefetchDropByNack${param.name}", nack_prefetch)
  XSPerfAccumulate(s"mshr_count_Prefetch${param.name}", prefetch_miss)
  for(i <- (0 until DEPTH_BITS)) {
    val t = (1 << i)
    XSPerfAccumulate(s"${param.name}_depth${t}", depth === t.U)
  }
  XSPerfAccumulate(s"${param.name}_trigger_disable", trigger_disable)
  XSPerfAccumulate(s"${param.name}_trigger_late_hit", trigger_late_hit)
  XSPerfAccumulate(s"${param.name}_trigger_late_miss", trigger_late_miss)
  XSPerfAccumulate(s"${param.name}_trigger_pf_useless", trigger_pf_useless)
  XSPerfAccumulate(s"${param.name}_disable_time", !enable)

  assert(depth =/= 0.U, s"${param.name}_depth should not be zero")
}

abstract class PrefetcherMonitorParam {
  val name: String
  def isMyType(value: UInt): Bool

  val TIMELY_CHECK_INTERVAL = 1000
  val VALIDITY_CHECK_INTERVAL = 1000

  val BAD_THRESHOLD = 400
  val DISABLE_THRESHOLD = 900
  val LATE_HIT_THRESHOLD = 900
  val LATE_MISS_THRESHOLD = 200

  val BACK_OFF_INTERVAL = 100000
  val LOW_CONF_INTERVAL = 200000

  val confidence = 1
}

object PrefetcherMonitorParam {
  def fromString(s: String): PrefetcherMonitorParam = s.toLowerCase match {
    case "stream" => new StreamMonitorParam()
    case "stride" => new StrideMonitorParam()
    case "berti" => new BertiMonitorParam()
    case t => throw new IllegalArgumentException(s"unknown Prefetcher type $t")
  }
}

class StreamMonitorParam extends PrefetcherMonitorParam with HasL1PrefetchSourceParameter {
  override val name: String = "Stream"
  override def isMyType(value: UInt) = value === L1_HW_PREFETCH_STREAM
}

class StrideMonitorParam extends PrefetcherMonitorParam with HasL1PrefetchSourceParameter {
  override val name: String = "Stride"
  override def isMyType(value: UInt) = value === L1_HW_PREFETCH_STRIDE

  override val VALIDITY_CHECK_INTERVAL = 800
  override val DISABLE_THRESHOLD = 700
}

class BertiMonitorParam extends PrefetcherMonitorParam with HasL1PrefetchSourceParameter {
  override val name: String = "Berti"
  override def isMyType(value: UInt) = value === L1_HW_PREFETCH_BERTI
}

