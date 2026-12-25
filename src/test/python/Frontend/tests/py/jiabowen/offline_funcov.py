"""Fresh recorder state for unit tests backed by synthetic IFU signals."""

from env.funcov.runtime_context import FrontendFuncovSampleHub, default_pilot_csv_path
from env.funcov.toffee_bridge import ToffeeCoverageSink


class _OfflineSampleHub(FrontendFuncovSampleHub):
    def _build_provenance(self):
        # Fake signals must never inherit the host's real, possibly valid build.
        return {
            "build_manifest_status": "invalid",
            "build_manifest_reasons": ["synthetic_dut_unit"],
        }


def make_offline_recorder(env, tmp_path, name):
    pilot = default_pilot_csv_path()
    recorder = _OfflineSampleHub.from_pilot_csv(
        pilot, testcase_name=name, artifact_tag=name, output_dir=tmp_path,
    )
    recorder.attach(env)
    recorder.attach_toffee_sink(ToffeeCoverageSink.from_registry(pilot, excluded_group_prefixes=()))
    return recorder
