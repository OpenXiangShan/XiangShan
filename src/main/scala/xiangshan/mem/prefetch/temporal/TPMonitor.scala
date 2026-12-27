package xiangshan.mem.prefetch.temporal

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.Parameters
import utility.XSPerfAccumulate
import xiangshan.XSModule
import xiangshan.mem.HasL1PrefetchSourceParameter
import xiangshan.mem.prefetch.{L1PrefetchStatisticBundle, PrefetcherMonitorParam}

/** Share Stream's window and backoff interval, with a TP-specific unused limit. */
private[prefetch] class TPMonitorParam extends PrefetcherMonitorParam with HasL1PrefetchSourceParameter {
  override val name = "TP"
  override val DISABLE_THRESHOLD = 800
  override def isMyType(value: UInt): Bool = value === L1_HW_PREFETCH_TEMPORAL
}

/** Count resolved TP lines of both native and cooperative origin. Keep the
  * monitor independent of per-PC rewards, which also include duplicates.
  */
private[xiangshan] class TPResidencyEvent extends Bundle {
  val unused = Bool()
}

/** Fixed-order residency outcomes. Index 0/1 are replacement/install
  * retirements, then load lanes, then the store port. */
private[xiangshan] class TPResidencyEvents(loadLanes: Int) extends Bundle {
  val events = Vec(loadLanes + 3, Valid(new TPResidencyEvent))
}

private[prefetch] class TPMonitor(
  param: TPMonitorParam,
  useResidencyEvents: Boolean = false
)(implicit p: Parameters) extends XSModule {
  val io = IO(new Bundle {
    val info = Input(new L1PrefetchStatisticBundle)
    val events = Option.when(useResidencyEvents)(Input(new TPResidencyEvents(LoadPipelineWidth)))
    val dynamic = Input(Bool())
    val enable = Output(Bool())
  })

  private val window = param.VALIDITY_CHECK_INTERVAL
  private val threshold = param.DISABLE_THRESHOLD
  private val backoff = param.BACK_OFF_INTERVAL
  private val maxEvents = LoadPipelineWidth + 3
  require(window > maxEvents && threshold > 0 && threshold <= window && backoff > 0)

  // Production uses actual residency outcomes from TPL1Feedback. The legacy
  // statistic bundle remains available for the original monitor unit test.
  private val eventVec = Wire(Vec(maxEvents, Valid(new TPResidencyEvent)))
  eventVec := 0.U.asTypeOf(eventVec)
  if (useResidencyEvents) {
    eventVec := io.events.get.events
  } else {
    val repl = io.info.replinfo
    eventVec(0).valid := repl.pf_useless && param.isMyType(repl.pf_source_useless)
    eventVec(0).bits.unused := true.B
    eventVec(1).valid := repl.hit_pf_in_cache && param.isMyType(repl.hit_pf_source_in_cache)
    eventVec(1).bits.unused := false.B
    for ((load, lane) <- io.info.loadinfo.zipWithIndex) {
      eventVec(lane + 2).valid := load.hit_pf_in_cache && param.isMyType(load.hit_source)
      eventVec(lane + 2).bits.unused := false.B
    }
  }

  private val eventValid = VecInit(eventVec.map(_.valid))
  private val eventUnused = VecInit(eventVec.map(e => e.valid && e.bits.unused))
  private val used = PopCount(eventVec.map(e => e.valid && !e.bits.unused))
  private val unused = PopCount(eventUnused)
  private val windowBits = log2Ceil(window + 1)
  private val count = RegInit(0.U(windowBits.W))
  private val bad = RegInit(0.U(windowBits.W))
  private val remaining = RegInit(0.U(log2Ceil(backoff + 1).W))
  private val totalEvents = PopCount(eventValid)
  private val total = count +& totalEvents
  private val failures = bad +& unused
  private val evaluate = io.dynamic && !remaining.orR && total >= window.U
  private val cut = window.U - count

  // The replacement events are first, followed by fixed lane and store order.
  // Keep only the prefix that completes the current window and carry the rest.
  private val prefixValid = Wire(Vec(maxEvents + 1, UInt(log2Ceil(maxEvents + 1).W)))
  prefixValid(0) := 0.U
  for (i <- 0 until maxEvents) {
    prefixValid(i + 1) := prefixValid(i) + eventVec(i).valid
  }
  private val included = VecInit((0 until maxEvents).map { i =>
    eventVec(i).valid && prefixValid(i + 1) <= cut
  })
  private val windowUnused = PopCount((0 until maxEvents).map { i =>
    included(i) && eventVec(i).bits.unused
  })
  private val disable = evaluate && (bad +& windowUnused) >= threshold.U

  io.enable := !io.dynamic || !remaining.orR
  when(!io.dynamic || remaining.orR || disable) {
    count := 0.U
    bad := 0.U
    remaining := Mux(!io.dynamic, 0.U, Mux(disable, backoff.U, remaining - 1.U))
  }.elsewhen(evaluate) {
    count := totalEvents - cut
    bad := unused - windowUnused
  }.otherwise {
    count := total
    bad := failures
  }

  XSPerfAccumulate("l1prefetchHitInCacheTP", used)
  XSPerfAccumulate("l1prefetchUselessTP", unused)
  XSPerfAccumulate("TP_validity_check", evaluate)
  XSPerfAccumulate("TP_trigger_disable", disable)
  XSPerfAccumulate("TP_disable_time", !io.enable)
}
