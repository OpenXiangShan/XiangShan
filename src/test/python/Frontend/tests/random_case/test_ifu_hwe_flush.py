"""Grant-gated Hwe hold-to-flush candidate and no-flush control."""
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

from .ifu_hwe_flush import CASES, attach_edges, causal_flush, check_control, check_flush
from .ifu_hwe_multicycle import attach_edges as attach_recovery_edges, release_reason
from .ifu_hwe_pressure import BASE, TARGET, attach
from .ifu_priority_batch import Outcome, finish_status
from .ifu_priority_native import NativeCollector


def _write_evidence(path, case, status, error, **payload):
    with path.open("x") as stream:
        json.dump({"case": case.manifest_row(), "status": status, "error": error, **payload},
                  stream, indent=2, default=lambda value: value.hex() if isinstance(value, bytes) else asdict(value))


@pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1" or os.getenv("TB_IFU_HWE_FLUSH") != "1",
    reason="requires separate Coord grant for Hwe hold flush",
)
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
@pytest.mark.parametrize("case", CASES, ids=lambda case: case.name)
def test_native_hwe_hold_flush(env, case):
    collector = NativeCollector(env.dut, select_source=case.select_source, select_window=case.select_window)
    samples, offers, updates, edges = [], {}, {}, []
    status, error, proof = "RUNTIME_ERROR", None, None
    release_cycle, release_cause, injection_cycle = None, None, None
    try:
        samples = attach(env, collector)
        if case.flush:
            attach_edges(env, collector, case, edges)
        else:
            attach_recovery_edges(env, collector, case.cache, offers, updates)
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
            if case.flush:
                holds = [edge for edge in edges if edge.target_valid and not edge.target_ready
                         and not edge.s2_flush and not edge.ibuffer_flush]
                if len(holds) == 2 and injection_cycle is None:
                    injection_cycle = env.current_cycle
                    env.backend_model.inject_redirect(case.redirect_pc, "ifu_hwe_hold_flush", delay_cycles=0)
                causal = causal_flush(case, edges, injection_cycle)
                if causal is not None and env.current_cycle >= causal[1].cycle + 2:
                    break
            else:
                cause = release_reason(case.cache, offers, updates)
                if cause is not None and release_cycle is None:
                    release_cycle = env.current_cycle
                    release_cause = cause
                    assert cause == "observed_edges"
                    env.backend_model.set_can_accept(1)
                eligible = [cycle for cycle, offer in offers.items() if cycle in updates and offer.hwe.ready]
                if eligible and env.current_cycle >= eligible[0] + 1:
                    break
        assert not env.monitor.get_errors(), f"frontend monitor errors: {env.monitor.get_errors()!r}"
        assert collector.source_candidates == collector.window_candidates == 1, (
            "target Hwe window was not uniquely observed"
        )
        status = "CHECKER_ERROR"
        if case.flush:
            assert not collector.completed, "flushed Hwe incorrectly completed"
            assert env.icache_agent.get_stats()["corrupt_resp_count"] == 1
            proof = check_flush(case, edges, collector.discarded, injection_cycle)
        else:
            assert finish_status(collector) is Outcome.PASS
            record, = collector.completed
            proof = check_control(case, record, samples, offers, updates, release_cycle, release_cause)
        status = "PASS"
    except (AssertionError, ValueError) as exc:
        status, error = "CHECKER_ERROR", str(exc)
        raise
    except Exception as exc:
        status, error = "RUNTIME_ERROR", repr(exc)
        raise
    finally:
        env.backend_model.set_can_accept(1)
        root = Path(os.environ["TB_ARTIFACT_DIR"])
        properties = {
            "source_candidates": collector.source_candidates,
            "target_windows": collector.window_candidates,
            "discarded": collector.discarded,
            "completed": [asdict(record) for record in collector.completed],
            "samples": [asdict(sample) for sample in samples],
            "flush_edges": [asdict(edge) for edge in edges],
            "pre_edge_offers": {cycle: asdict(offer) for cycle, offer in offers.items()},
            "post_edge_state": {cycle: asdict(state) for cycle, state in updates.items()},
            "release_cycle": release_cycle, "release_cause": release_cause,
            "injection_cycle": injection_cycle,
            "monitor_errors": env.monitor.get_errors(), "proof": proof,
        }
        _write_evidence(root / f"{case.name}.json", case, status, error, **properties)
    if status != "PASS":
        pytest.fail(status)
