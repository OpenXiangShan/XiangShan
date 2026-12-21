from __future__ import annotations

from dataclasses import dataclass

from .py.ftq.two_fetch_toffee import TwoFetchToffeeCoverage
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
