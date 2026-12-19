package prism

import org.chipsalliance.cde.config.{Config, Parameters}
import system.SoCParamsKey
import top.PrismTraceConfig
import xiangshan.XSTileKey
import xscache.prism.{PrismDiagnostic, PrismDiagnosticKey}

/** Short windows are selected explicitly for diagnosis, using the production topology. */
class PrismShortTraceConfig(n: Int = 1) extends Config(
  new PrismTraceConfig(n).alter((site, here, up) => {
    case XSTileKey => up(XSTileKey).map { tile =>
      tile.copy(L2CacheParamsOpt = tile.L2CacheParamsOpt.map { cache =>
        cache.copy(prism = cache.prism.map(_.copy(
          interval = sys.env.getOrElse("PRISM_DIAGNOSTIC_INTERVAL", "16000").toLong,
          window = sys.env.getOrElse("PRISM_DIAGNOSTIC_WINDOW", "32").toInt,
          sampleAtReset = true)))
      })
    }
    case SoCParamsKey => up(SoCParamsKey).copy(
      OpenLLCParamsOpt = up(SoCParamsKey).OpenLLCParamsOpt.map { cache =>
        cache.copy(prism = cache.prism.map(_.copy(
          interval = sys.env.getOrElse("PRISM_DIAGNOSTIC_INTERVAL", "16000").toLong,
          window = sys.env.getOrElse("PRISM_DIAGNOSTIC_WINDOW", "32").toInt,
          sampleAtReset = true)))
      }
    )
  })
)

/** Only these explicit configurations read a quota replay script. */
private object PrismDiagnosticConfigs {
  def apply(n: Int, replay: Boolean, suppress: Boolean): Parameters = {
    val base = sys.env.getOrElse("PRISM_DIAGNOSTIC_PROFILE", "default") match {
      case "default" => new PrismTraceConfig(n)
      case "short" => new PrismShortTraceConfig(n)
      case value => throw new IllegalArgumentException(s"Unknown PRISM diagnostic profile $value")
    }
    val params = base.toInstance(XSTileKey).head.L2CacheParamsOpt.get.prism.get
    val settings = if (replay) {
      val path = sys.env.getOrElse("PRISM_DIAGNOSTIC_SCRIPT",
        throw new IllegalArgumentException("PRISM_DIAGNOSTIC_SCRIPT is required for quota replay"))
      PrismQuotaScript.load(java.nio.file.Paths.get(path), params, suppress)
    } else PrismDiagnostic()
    base.alterPartial { case PrismDiagnosticKey => Some(settings) }
  }
}

class PrismRecordConfig(n: Int = 1) extends Config(PrismDiagnosticConfigs(n, replay = false, suppress = false))
class PrismReplayPassConfig(n: Int = 1) extends Config(PrismDiagnosticConfigs(n, replay = true, suppress = false))
class PrismReplaySuppressConfig(n: Int = 1) extends Config(PrismDiagnosticConfigs(n, replay = true, suppress = true))
