from __future__ import annotations

from dataclasses import dataclass

from .py.ftq.two_fetch_toffee import TwoFetchToffeeCoverage
from .py.icache.icache_hitmiss_toffee import ICacheHitMissToffeeCoverage
from .py.icache.icache_data_ecc_ibuffer_toffee import ICacheDataEccIBufferToffeeCoverage
from .py.icache.icache_mainpipe_toffee import ICacheMainpipeToffeeCoverage
from .py.icache.icache_missunit_toffee import ICacheMissunitToffeeCoverage
from .py.icache.icache_prefetchpipe_toffee import ICachePrefetchpipeToffeeCoverage
from .py.icache.icache_waylookup_toffee import ICacheWaylookupToffeeCoverage
from .py.ifu.cacheable_pipeline_toffee import IfuCacheablePipelineToffeeCoverage
from .py.ifu.cfvec_toffee import IfuCfvecToffeeCoverage
from .py.ifu.mmio_nc_owner_toffee import MmioNcOwnerToffeeCoverage
from .py.ifu.mmio_v3_toffee import MmioV3ToffeeCoverage
from .py.ifu.owner_v3_toffee import OwnerV3ToffeeCoverage
from .py.ifu.uncache_event_toffee import UncacheEventToffeeCoverage


@dataclass(frozen=True)
class ToffeeRuntime:
    cycle_models: tuple
    event_models: tuple
    owner_model: object
    uncache_model: object


def create_toffee_runtime(recorder, sink) -> ToffeeRuntime:
    def create(model_type):
        return model_type(recorder, sink=sink)

    hitmiss = create(ICacheHitMissToffeeCoverage)
    mainpipe = create(ICacheMainpipeToffeeCoverage)
    data_ecc_ibuffer = create(ICacheDataEccIBufferToffeeCoverage)
    prefetchpipe = create(ICachePrefetchpipeToffeeCoverage)
    missunit = create(ICacheMissunitToffeeCoverage)
    waylookup = create(ICacheWaylookupToffeeCoverage)
    two_fetch = create(TwoFetchToffeeCoverage)
    mmio_v3 = create(MmioV3ToffeeCoverage)
    mmio_nc_owner = create(MmioNcOwnerToffeeCoverage)
    owner_v3 = create(OwnerV3ToffeeCoverage)
    sink.attach_owner_model(owner_v3)
    uncache_event = create(UncacheEventToffeeCoverage)
    cfvec = IfuCfvecToffeeCoverage(
        recorder, sink=sink, expected_ibuffer_tags=two_fetch.expected_ibuffer_tags
    )
    cacheable = create(IfuCacheablePipelineToffeeCoverage)

    recorder.native_toffee_runtime_enabled = True

    return ToffeeRuntime(
        cycle_models=(
            hitmiss,
            mainpipe,
            data_ecc_ibuffer,
            prefetchpipe,
            missunit,
            waylookup,
            two_fetch,
            mmio_v3,
            mmio_nc_owner,
            owner_v3,
            uncache_event,
            cfvec,
            cacheable,
        ),
        event_models=(mmio_v3, owner_v3),
        owner_model=owner_v3,
        uncache_model=uncache_event,
    )
