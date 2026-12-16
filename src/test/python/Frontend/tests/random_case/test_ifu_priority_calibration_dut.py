"""Grant-gated native collector calibration with short, established stimuli."""
from dataclasses import asdict
import json
import os
from pathlib import Path

import pytest

from env.runtime.fixtures import dut, env, frontend_init_config
from env.runtime.frontend_init import FrontendInitConfig
from tests.py.jiabowen import test_two_fetch_directed_flow_dut as two_fetch
from tests.py.support.predchecker import _BASE, _load_and_reset, _pulse_fencei

from .ifu_priority import ExceptionType
from .ifu_priority_native import NativeCollector


pytestmark = [
    pytest.mark.skipif(
        os.getenv("TB_ENABLE_DUT_TESTS") != "1"
        or os.getenv("TB_IFU_PRIORITY_NATIVE_CALIBRATION") != "1",
        reason="requires Coord DUT calibration grant",
    ),
    pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True),
]


def _write_evidence(name, collector):
    root = Path(os.environ["TB_ARTIFACT_DIR"])
    payload = {
        "source_candidates": collector.source_candidates,
        "window_candidates": collector.window_candidates,
        "discarded": collector.discarded,
        "probe_paths": collector.read.paths,
        "completed": [asdict(record) for record in collector.completed],
    }

    def encode(value):
        if isinstance(value, bytes):
            return value.hex()
        return asdict(value)

    with (root / f"ifu-priority-{name}.json").open("x") as stream:
        json.dump(payload, stream, indent=2, default=encode)


def _collect(env, collector, limit):
    for _ in range(limit):
        env.step(1)
        if collector.completed:
            return collector.completed[0]
    pytest.fail(
        f"no completed window in {limit} cycles. "
        f"Source candidates={collector.source_candidates}, "
        f"selected windows={collector.window_candidates}, discarded={collector.discarded[-5:]}"
    )


def test_single_fetch_exception(env):
    collector = NativeCollector(
        env.dut,
        select_source=lambda requests: len(requests) == 1 and requests[0].pc == _BASE,
        select_window=lambda _, data, faults: (
            data[0].startswith(b"\x00\x00") and len(data[0]) > 2
            and faults == (ExceptionType.HARDWARE,)
        ),
    )
    env.register_pre_drive_cycle_observer(collector.on_cycle)
    try:
        _load_and_reset(env, branch_halfword=13)
        env.memory.write_u32(_BASE, 0)
        env.icache_agent.inject_response_fault_at(_BASE, corrupt=1)
        env.monitor.clear()
        env.backend_model.set_can_accept(0)
        _pulse_fencei(
            env,
            target_pc=_BASE,
            transaction_id="random_ifu_single_fetch_calibration",
        )
        result = _collect(env, collector, 2048)
        assert len(result.delivery.lanes) == 1
        assert result.delivery.exception is ExceptionType.HARDWARE
        assert env.icache_agent.get_stats()["corrupt_resp_count"] == 1
        assert not env.monitor.get_errors()
    finally:
        env.backend_model.set_can_accept(1)
        _write_evidence("single", collector)


def test_two_fetch_owner_transfer(env):
    first = _BASE + two_fetch._SECOND_TAKEN_LOOP_OFFSET
    second = (first & ~31) + 64
    collector = NativeCollector(
        env.dut,
        select_source=lambda requests: (
            tuple(request.pc for request in requests) == (first, second)
            and not requests[0].taken and requests[1].taken
        ),
        select_window=lambda _, data, faults: faults == (ExceptionType.NONE,) * 2,
    )
    env.register_pre_drive_cycle_observer(collector.on_cycle)
    try:
        two_fetch._load_second_block_taken_and_reset(env)
        record = _collect(env, collector, 4000)
        owners = {lane.ftq for lane in record.delivery.lanes}
        assert owners == {request.ftq for request in record.requests}
        assert record.writeback.redirect is None
        assert not env.monitor.get_errors()
    finally:
        _write_evidence("two", collector)
