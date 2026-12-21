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
private[prefetch] class TPMonitor(param: TPMonitorParam)(implicit p: Parameters) extends XSModule {
  val io = IO(new Bundle {
    val info = Input(new L1PrefetchStatisticBundle)
    val dynamic = Input(Bool())
    val enable = Output(Bool())
  })

  private val window = param.VALIDITY_CHECK_INTERVAL
  private val threshold = param.DISABLE_THRESHOLD
  private val backoff = param.BACK_OFF_INTERVAL
  require(window > LoadPipelineWidth + 1 && threshold > 0 && threshold <= window && backoff > 0)

  // A first load hit clears the source. A replacement with the source still
  // set can report a different use (e.g. a store) or an unused line.
  private val repl = io.info.replinfo
  private val loadHits = io.info.loadinfo.map(l => l.hit_pf_in_cache && param.isMyType(l.hit_source))
  private val used = PopCount(loadHits :+ (repl.hit_pf_in_cache && param.isMyType(repl.hit_pf_source_in_cache)))
  private val unused = repl.pf_useless && param.isMyType(repl.pf_source_useless)
  private val count = RegInit(0.U(log2Ceil(window).W))
  private val bad = RegInit(0.U(log2Ceil(window).W))
  private val remaining = RegInit(0.U(log2Ceil(backoff + 1).W))
  private val total = count +& used +& unused
  private val failures = bad +& unused
  private val evaluate = io.dynamic && !remaining.orR && total >= window.U
  private val disable = evaluate && failures >= threshold.U

  io.enable := !io.dynamic || !remaining.orR
  when(!io.dynamic || remaining.orR || disable) {
    count := 0.U
    bad := 0.U
    remaining := Mux(!io.dynamic, 0.U, Mux(disable, backoff.U, remaining - 1.U))
  }.elsewhen(evaluate) {
    // Put the single possible eviction first. Any surplus events are hits.
    count := total - window.U
    bad := 0.U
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
