"""Run only the explicitly seeded native IFU batch in a Coord DUT slot."""
from dataclasses import asdict
import json
import os
from pathlib import Path

import pytest

from env.core.transactions import ProgramImage
from env.runtime.fixtures import dut, env, frontend_init_config
from env.runtime.frontend_init import FrontendInitConfig
from env.sequences import LoadProgramSequence
from tests.py.support.predchecker import _pulse_fencei

from .ifu_priority_batch import BASE, SEEDS, Family, Outcome, finish_status, make_case
from .ifu_priority_native import NativeCollector


pytestmark = [
    pytest.mark.skipif(
        os.getenv("TB_ENABLE_DUT_TESTS") != "1"
        or os.getenv("TB_IFU_PRIORITY_NATIVE_BATCH") != "1",
        reason="requires Coord DUT batch grant",
    ),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]

_CASES = tuple(make_case(family, seed) for family, seeds in SEEDS.items() for seed in seeds)


def _boot(case, env):
    LoadProgramSequence(image=ProgramImage(payload=case.boot_image, base_addr=BASE), step_cycles=0).run(env)
    if case.family is Family.TWO_OWNER:
        env.icache_agent.configure(hit_latency=1, miss_latency=8, miss_rate=0.0, seed=case.seed)
    env.initialize(reset_vector=case.reset_pc, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(case.reset_pc)
    if case.family is Family.SINGLE_HWE:
        env.memory.write_u32(BASE, 0)
        env.icache_agent.inject_response_fault_at(BASE, corrupt=1)
        env.monitor.clear()
        _pulse_fencei(
            env,
            target_pc=BASE,
            transaction_id=f"ifu_batch_{case.name}",
        )


def _write_evidence(root, case, collector, outcome, error, pressure, monitor_errors):
    pressure_witnesses = []
    for record in collector.completed:
        pressure_witnesses.append({
            "sequence": record.sequence,
            "s1_wait_cycles": record.stage1_cycle - record.data_cycle,
            "ibuffer_wait_cycles": record.delivery_cycle - record.stage1_cycle - 1,
        })
    payload = {
        "case": case.manifest_row(),
        "status": outcome.value,
        "error": error,
        "source_candidates": collector.source_candidates,
        "target_windows": collector.window_candidates,
        "discarded": collector.discarded,
        "probe_paths": collector.read.paths,
        "backend_schedule": pressure,
        "observed_pipeline_waits": pressure_witnesses,
        "monitor_errors": monitor_errors,
        "pending": {
            "s1": None if collector.s1 is None else asdict(collector.s1),
            "s2": None if collector.s2 is None else asdict(collector.s2),
            "wb": None if collector.wb is None else asdict(collector.wb),
        },
        "completed": [asdict(record) for record in collector.completed],
    }

    def encode(value):
        if isinstance(value, bytes):
            return value.hex()
        return asdict(value)

    with (root / f"{case.name}.json").open("x") as stream:
        json.dump(payload, stream, indent=2, default=encode)


@pytest.mark.parametrize("case", _CASES, ids=lambda case: case.name)
def test_native_ifu_seed(env, case):
    root = Path(os.environ["TB_ARTIFACT_DIR"])
    collector = NativeCollector(env.dut, select_source=case.select_source, select_window=case.select_window)
    env.register_pre_drive_cycle_observer(collector.on_cycle)
    outcome, error, ready = Outcome.RUNTIME_ERROR, None, None
    pressure = []
    try:
        _boot(case, env)
        for cycle in range(case.limit):
            requested_ready = case.backend_ready(cycle)
            if ready != requested_ready:
                env.backend_model.set_can_accept(requested_ready)
                ready = requested_ready
                pressure.append({"step": cycle, "before_env_cycle": env.current_cycle, "ready": ready})
            env.step(1)
            if collector.completed:
                break
        if env.monitor.get_errors():
            raise AssertionError(f"frontend monitor errors: {env.monitor.get_errors()!r}")
        outcome = finish_status(collector)
        if outcome is Outcome.PASS:
            case.check_completed(collector.completed[0])
            if case.family is Family.SINGLE_HWE:
                assert env.icache_agent.get_stats()["corrupt_resp_count"] == 1
    except (AssertionError, ValueError) as exc:
        outcome, error = Outcome.CHECKER_ERROR, str(exc)
        raise
    except Exception as exc:
        outcome, error = Outcome.RUNTIME_ERROR, repr(exc)
        raise
    finally:
        env.backend_model.set_can_accept(1)
        _write_evidence(root, case, collector, outcome, error, pressure, env.monitor.get_errors())
    if outcome is not Outcome.PASS:
        pytest.fail(f"{case.name}: {outcome.value}. See per-seed transaction evidence.")
