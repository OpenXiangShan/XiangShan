package prism

import org.scalatest.flatspec.AnyFlatSpec
import xscache.coupledL2.{L1Param, L2Param}
import xscache.openLLC.OpenLLCParam
import xscache.prism._

class PrismGeometryTest extends AnyFlatSpec {
  behavior of "PRISM production cache geometry"

  it should "accept the production caches and reject each unsupported L2 parameter" in {
    val cache = L2Param(sets = 1024, ways = 8, prism = Some(PrismParams()),
      reqKey = Seq(PrismOriginKey), clientCaches = Seq(L1Param()))
    PrismGeometry.l2(cache, 4, 48, 32)
    val invalid = Seq[(L2Param, Int, Int, Int)](
      (cache, 2, 48, 32),
      (cache, 4, 47, 32),
      (cache, 4, 48, 16),
      (cache.copy(blockBytes = 128), 4, 48, 32),
      (cache.copy(sets = 512), 4, 48, 32),
      (cache.copy(ways = 4), 4, 48, 32),
      (cache.copy(enableCHIAsyncBridge = Some(true)), 4, 48, 32),
      (cache.copy(reqKey = Nil), 4, 48, 32),
      (cache.copy(clientCaches = Seq(L1Param(pcBitOpt = Some(39)))), 4, 48, 32)
    )
    invalid.foreach { case (candidate, banks, addressBits, beatBytes) =>
      intercept[IllegalArgumentException] { PrismGeometry.l2(candidate, banks, addressBits, beatBytes) }
    }
    PrismGeometry.l2(cache.copy(prism = None, sets = 128, ways = 4), 1, 40, 16)
  }

  it should "require the full production LLC or an explicit isolated module geometry" in {
    val cache = OpenLLCParam(sets = 8192, ways = 16, banks = 4, fullAddressBits = 48,
      prism = Some(PrismParams()))
    PrismGeometry.llc(cache)
    val invalid = Seq(
      cache.copy(banks = 2), cache.copy(sets = 4096), cache.copy(ways = 8),
      cache.copy(fullAddressBits = 47), cache.copy(blockBytes = 128), cache.copy(beatBytes = 16),
      cache.copy(prism = None)
    )
    invalid.foreach(candidate => intercept[IllegalArgumentException] { PrismGeometry.llc(candidate) })
    PrismGeometry.llc(cache.copy(sets = 8, prism = Some(PrismParams(moduleTestGeometry = true))))
    intercept[IllegalArgumentException] {
      PrismGeometry.llc(cache.copy(sets = 3, prism = Some(PrismParams(moduleTestGeometry = true))))
    }
  }
}
