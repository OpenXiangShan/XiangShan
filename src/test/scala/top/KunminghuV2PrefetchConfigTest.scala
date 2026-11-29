package top

import coupledL2.prefetch.{BOPParameters, PrefetchReceiverParams}
import org.scalatest.flatspec.AnyFlatSpec
import system.SoCParamsKey
import xiangshan.XSTileKey

class KunminghuV2PrefetchConfigTest extends AnyFlatSpec {
  it should "limit the Stream-only switch to the data prefetch background" in {
    for ((normalConfig, migrated) <- Seq(
      new L1NoLoadPrefetchConfig() -> false,
      new KunminghuV2Config() -> true
    )) {
      val streamConfig = WithStreamOnlyDataPrefetch(enabled = true) ++ normalConfig
      val normal = normalConfig(XSTileKey).head
      val stream = streamConfig(XSTileKey).head

      assert(!normal.l1DataPrefetchStreamOnly && stream.l1DataPrefetchStreamOnly)
      assert(normal.l1Lldp == migrated && stream.l1Lldp == migrated)
      assert(normal.l1Temporal.nonEmpty == migrated && stream.l1Temporal == normal.l1Temporal)
      normal.l1Temporal.foreach { tp =>
        assert((tp.samplerSets, tp.samplerWays, tp.recorderSets, tp.confWays) == ((32, 8, 16, 4)))
      }
      assert(stream.prefetcher.nonEmpty && stream.prefetcher == normal.prefetcher)
      val normalL2 = normal.L2CacheParamsOpt.get
      assert(normalL2.prefetch.exists(_.isInstanceOf[BOPParameters]))
      val receivers = normalL2.prefetch.collect { case receiver: PrefetchReceiverParams => receiver }
      assert(receivers.nonEmpty && stream.L2CacheParamsOpt.contains(normalL2.copy(prefetch = receivers)))
      assert(!stream.EnableStorePrefetchAtIssue && !stream.EnableStorePrefetchAtCommit)
      assert(!stream.EnableStorePrefetchSMS && !stream.EnableStorePrefetchSPB)

      assert(stream.icacheParameters == normal.icacheParameters)
      assert(stream.itlbParameters == normal.itlbParameters)
      assert(stream.ldtlbParameters == normal.ldtlbParameters)
      assert(stream.l2tlbParameters == normal.l2tlbParameters)
      assert(stream.dcacheParametersOpt == normal.dcacheParametersOpt)
      assert(stream.EnableSoftPrefetchAfterReset == normal.EnableSoftPrefetchAfterReset)
      val normalLlc = normalConfig(SoCParamsKey).OpenLLCParamsOpt.get
      val streamLlc = streamConfig(SoCParamsKey).OpenLLCParamsOpt.get
      // OpenLLC's client descriptions reflect the data prefetch configuration of its L2 clients.
      val streamClients = normalLlc.clientCaches.map(_.copy(prefetch = receivers))
      assert(streamLlc == normalLlc.copy(clientCaches = streamClients))
    }
  }
}
