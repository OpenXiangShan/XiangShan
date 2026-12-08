"""Grant-gated physical multi-cycle Hwe pressure evidence."""
from dataclasses import asdict
import json
import os
from pathlib import Path

import pytest

from env.core.transactions import ProgramImage
from env.runtime.fixtures import dut, env, frontend_init_config
from env.runtime.frontend_init import FrontendInitConfig
from env.sequences import LoadProgramSequence
from tests.py.icache.directed_dut.support import SetIcachePrefetch

from .ifu_hwe_multicycle import CASES, attach_edges, check_edges, release_reason
from .ifu_hwe_pressure import BASE, TARGET, attach
from .ifu_priority_batch import Outcome, finish_status
from .ifu_priority_native import NativeCollector


def _write_evidence(path, case, status, error, collector, samples, offers, updates, proof,
                    release_cycle, release_cause, monitor_errors):
    payload = {
        "case": case.manifest_row(),
        "status": status.value, "error": error, "proof": proof,
        "source_candidates": collector.source_candidates,
        "target_windows": collector.window_candidates,
        "discarded": collector.discarded,
        "completed": [asdict(record) for record in collector.completed],
        "samples": [asdict(sample) for sample in samples],
        "pre_edge_offers": {cycle: asdict(offer) for cycle, offer in offers.items()},
        "post_edge_state": {cycle: asdict(state) for cycle, state in updates.items()},
        "release_cycle": release_cycle, "release_cause": release_cause,
        "monitor_errors": monitor_errors, "probe_paths": collector.read.paths,
    }
    with path.open("x") as stream:
        json.dump(payload, stream, indent=2, default=lambda value: value.hex())


@pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1" or os.getenv("TB_IFU_HWE_MULTICYCLE") != "1",
    reason="requires a separate Coord grant for physical multi-cycle Hwe pressure",
)
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
@pytest.mark.parametrize("case", CASES, ids=lambda case: f"hwe-multicycle-{case.seed}")
def test_native_hwe_multicycle(env, case):
    collector = NativeCollector(env.dut, select_source=case.select_source, select_window=case.select_window)
    samples, offers, updates = [], {}, {}
    status, error, proof, release_cycle, release_cause = Outcome.RUNTIME_ERROR, None, None, None, None
    try:
        samples = attach(env, collector)
        attach_edges(env, collector, case, offers, updates)
        LoadProgramSequence(image=ProgramImage(payload=case.image, base_addr=BASE), step_cycles=0).run(env)
        env.icache_agent.configure(hit_latency=1, miss_latency=20, miss_rate=0.0,
                                   seed=case.seed, back_to_back_rate=0.0)
        SetIcachePrefetch(False).run(env)

        def hold_and_inject():
            env.backend_model.set_can_accept(0)
            env.icache_agent.inject_response_fault_at(TARGET, corrupt=1)

        env.initialize(reset_vector=BASE, bare_mode=True, before_release=hold_and_inject)
        for _ in range(2048):
            env.step(1)
            cause = release_reason(case, offers, updates)
            if cause is not None and release_cycle is None:
                release_cycle, release_cause = env.current_cycle, cause
                if cause == "observed_edges":
                    env.backend_model.set_can_accept(1)
                else:
                    break
            if collector.completed and env.current_cycle >= collector.completed[0].delivery_cycle + 1:
                break
        assert not env.monitor.get_errors(), f"frontend monitor errors: {env.monitor.get_errors()!r}"
        assert release_cause != "s1_timeout", "S1 stall threshold was not reached before recovery timeout"
        status = finish_status(collector)
        if status is Outcome.PASS and env.current_cycle <= collector.completed[0].delivery_cycle:
            status = Outcome.INCOMPLETE_EVIDENCE
        if status is Outcome.PASS:
            record, = collector.completed
            assert env.icache_agent.get_stats()["corrupt_resp_count"] == 1
            proof = check_edges(case, record, samples, offers, updates, release_cycle, release_cause)
    except (AssertionError, ValueError) as exc:
        status, error = Outcome.CHECKER_ERROR, str(exc)
        raise
    except Exception as exc:
        status, error = Outcome.RUNTIME_ERROR, repr(exc)
        raise
    finally:
        env.backend_model.set_can_accept(1)
        root = Path(os.environ["TB_ARTIFACT_DIR"])
        _write_evidence(root / f"{case.name}.json", case, status, error, collector, samples, offers, updates,
                        proof, release_cycle, release_cause, env.monitor.get_errors())
    if status is not Outcome.PASS:
        pytest.fail(status.value)
