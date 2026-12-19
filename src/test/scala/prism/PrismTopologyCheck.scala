package prism

import freechips.rocketchip.diplomacy.LazyModule
import freechips.rocketchip.devices.debug.{DebugAttachParams, DebugModuleKey, ExportDebug}
import org.chipsalliance.cde.config.Parameters
import system.SoCParamsKey
import top.{DefaultConfig, PrismDefaultConfig, UseExternalLLCKey, XSNoCTop, XSTop}
import xiangshan.{XSCoreParamsKey, XSTileKey, XSTileWrap}

/** Run one rejected production constructor per JVM to keep diplomacy's scope isolated. */
object PrismTopologyCheck {
  def main(args: Array[String]): Unit = {
    require(args.length == 1)
    val original = new PrismDefaultConfig(1).toInstance
    val ordinary = new DefaultConfig(1).toInstance
    val (parameters, expected): (Parameters, String) = args(0) match {
      case "external" => (original.alterPartial { case UseExternalLLCKey => true }, "internal OpenLLC")
      case "asynchronous" => (original.alterPartial {
        case SoCParamsKey => original(SoCParamsKey).copy(
          EnableCHIAsyncBridge = ordinary(SoCParamsKey).EnableCHIAsyncBridge)
      }, "synchronous CHI")
      case "llc-only" => (original.alterPartial {
        case XSTileKey => original(XSTileKey).map { tile =>
          tile.copy(L2CacheParamsOpt = tile.L2CacheParamsOpt.map(_.copy(prism = None)))
        }
      }, "must match at L2 and LLC")
      case "l2-only" => (original.alterPartial {
        case SoCParamsKey => original(SoCParamsKey).copy(
          OpenLLCParamsOpt = original(SoCParamsKey).OpenLLCParamsOpt.map(_.copy(prism = None)))
      }, "must match at L2 and LLC")
      case "small-llc" => (original.alterPartial {
        case SoCParamsKey => original(SoCParamsKey).copy(
          OpenLLCParamsOpt = original(SoCParamsKey).OpenLLCParamsOpt.map(_.copy(sets = 4096)))
      }, "8192 sets")
      case "hart-reset" => (original.alterPartial {
        case DebugModuleKey => original(DebugModuleKey).map(_.copy(hasHartResets = true))
      }, "hasHartResets=false")
      case "no-debug" => (original.alterPartial {
        case DebugModuleKey => None
      }, "hasHartResets=false")
      case "non-jtag" => (original.alterPartial {
        case ExportDebug => DebugAttachParams(protocols = Set.empty)
      }, "JTAG Debug Module wrapper")
      case "manual-hart-reset" => (ordinary.alterPartial {
        case XSTileKey => original(XSTileKey)
        case SoCParamsKey => original(SoCParamsKey)
      }, "hasHartResets=false")
      case "noc" => (original, "PRISM requires")
      case "wrapper" => (original.alterPartial {
        case XSCoreParamsKey => original(XSTileKey).head
      }, "direct single-clock XSTop")
      case "multicore" => (original, "one hart")
      case name => throw new IllegalArgumentException(s"unknown topology $name")
    }
    val failure = try {
      args(0) match {
        case "multicore" => new PrismDefaultConfig(2)
        case "noc" => LazyModule(new XSNoCTop()(parameters))
        case "wrapper" => LazyModule(new XSTileWrap()(parameters))
        case _ => LazyModule(new XSTop()(parameters))
      }
      throw new AssertionError(s"unsupported production topology ${args(0)} was accepted")
    } catch {
      case error: IllegalArgumentException => error
    }
    assert(Option(failure.getMessage).exists(_.contains(expected)),
      s"unexpected rejection for ${args(0)}: ${failure.getMessage}")
    println(s"PRISM production topology PASS case=${args(0)} reason=${failure.getMessage}")
  }
}
