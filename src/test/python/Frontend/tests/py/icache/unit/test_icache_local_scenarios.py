"""Behavioral contracts for shared ICache test helpers."""

import hashlib
import os
from pathlib import Path
import subprocess
import sys
from types import SimpleNamespace

import pytest

from env.core.frontend_env import FrontendEnv
from env.runtime.dut_factory import FakeDUTFrontend
from env.runtime.frontend_init import (
    LoadProgram,
    ProgramImage,
    initialize_frontend,
    run_initialization_steps,
)
from tests.py.icache.directed_dut import programs, support


def test_helpers_import_when_external_testcase_modules_are_unavailable():
    frontend_root = Path(__file__).resolve().parents[4]
    script = """
import sys

class BlockExternalTestcases:
    def find_spec(self, fullname, path=None, target=None):
        if fullname.startswith((
            'tests.py.jiabowen', 'tests.py.bpu', 'tests.py.ifu',
            'tests.py.ibuffer', 'tests.py.vtype', 'tests.py.frontend',
            'tests.py.translation', 'tests.py.mmio', 'tests.py.uncache',
            'tests.py.bin_trace',
        )):
            raise ImportError('external testcase dependency: ' + fullname)
        return None

sys.meta_path.insert(0, BlockExternalTestcases())
from tests.py.icache.directed_dut import programs, support
"""
    result = subprocess.run(
        [sys.executable, "-c", script],
        cwd=frontend_root,
        env={**os.environ, "PYTHONDONTWRITEBYTECODE": "1"},
        capture_output=True,
        text=True,
        timeout=30,
    )
    assert result.returncode == 0, result.stdout + result.stderr


def test_dual_fetch_program_preserves_the_original_bytes_and_differs_from_bpu():
    payload = programs.build_dual_fetch_program()
    assert len(payload) == 288
    assert hashlib.sha256(payload).hexdigest() == (
        "a915b19e1a8e6170a95220adbf5dd9d12fa819603f727879c6358e2922f8094d"
    )
    assert payload != programs.build_bpu_training_program()


class _RecordingEnv:
    def __init__(self):
        self.current_cycle = 0
        self.trace = []

    def load_program(self, data, base_addr):
        self.trace.append(("load", int(base_addr), bytes(data)))

    def step(self, cycles):
        self.current_cycle += int(cycles)
        self.trace.append(("step", int(cycles)))



def test_nop_loaders_preserve_their_distinct_cycle_counts():
    env = _RecordingEnv()
    support.load_nop_program(env, words=4, base_addr=0x80040000, step_cycles=0)
    assert env.trace == [("load", 0x80040000, b"\x13\0\0\0" * 4)]
    assert env.current_cycle == 0

    support.load_nop_program(env, words=4)
    assert env.trace[-2:] == [
        ("load", 0x80000000, b"\x13\0\0\0" * 4),
        ("step", 1),
    ]
    assert env.current_cycle == 1


def test_dual_fetch_loader_does_not_advance_or_reset_the_stream():
    env = _RecordingEnv()
    run_initialization_steps(
        env,
        (
            LoadProgram(
                ProgramImage(
                    programs.build_dual_fetch_program(), programs.DUAL_FETCH_BASE
                )
            ),
        ),
    )
    assert env.trace == [("load", 0x80060000, programs.build_dual_fetch_program())]
    assert env.current_cycle == 0


def test_cacheable_startup_loads_and_configures_before_reset():
    env = FrontendEnv(FakeDUTFrontend())
    for aliases in support._MAINPIPE_SIGNALS.values():
        setattr(env.dut, aliases[0], SimpleNamespace(value=0))
    observed = []
    env.register_cycle_observer(
        lambda _, active: observed.append(
            (active.memory.read_u32(0x80040000), active.icache_agent.miss_latency)
        )
    )

    samples = support.register_mainpipe_observer(env)
    initialize_frontend(
        env,
        support.make_cacheable_init_config(
            env.config, programs.CACHEABLE_BASE, latency=7
        ),
    )

    assert env.current_cycle == 21
    assert observed == [(0x13, 7)] * 21
    assert len(samples) == 21
    assert env.monitor.expected_pc == 0x80040000
    assert env.init_result.completed


def _dual_sample(cycle, *, misses=(0, 0), fire=0, raw=0, registered=0):
    sample = {
        "cycle": cycle,
        "s1_valid": 1,
        "s1_req1_valid": 1,
        "s1_exception_0": 0,
        "s1_exception_1": 0,
        "s1_mmio": 0,
        "s1_flush": 0,
        "s1_fire": fire,
        "s1_ftq0_flag": 0,
        "s1_ftq0_value": 1,
        "s1_ftq1_flag": 0,
        "s1_ftq1_value": 2,
        "s1_req0_addr": 0x80060000 >> 1,
        "s1_req1_addr": 0x80060040 >> 1,
    }
    for index in range(4):
        sample[f"should_fetch_{index}"] = misses[index // 2] if index % 2 == 0 else 0
        sample[f"mshr_valid_{index}"] = raw
        sample[f"mshr_valid_reg_{index}"] = registered
    return sample


@pytest.mark.parametrize(
    "misses,pattern",
    [
        ((0, 0), "hit_hit"),
        ((0, 1), "hit_miss"),
        ((1, 0), "miss_hit"),
        ((1, 1), "miss_miss"),
    ],
)
def test_dual_transactions_preserve_patterns_addresses_and_registered_evidence(
    misses, pattern
):
    samples = [
        _dual_sample(0, misses=misses, raw=1),
        _dual_sample(1, misses=misses, registered=1),
        _dual_sample(2, misses=misses, fire=1),
        _dual_sample(3, misses=misses, fire=1),
    ]
    transactions = support.completed_dual_transactions(samples)
    assert len(transactions) == 1
    transaction = transactions[0]
    assert transaction["pattern"] == pattern
    assert transaction["req0_addr"] == 0x80060000
    assert transaction["req1_addr"] == 0x80060040
    assert transaction["fire_cycle"] == 2
    assert transaction["registered_exact"] is True


@pytest.mark.parametrize("req_index", [0, 1])
def test_dual_transactions_reject_an_exception_in_either_request(req_index):
    sample = _dual_sample(0, fire=1)
    sample[f"s1_exception_{req_index}"] = 3
    assert support.completed_dual_transactions([sample]) == []


@pytest.mark.parametrize("missing", [
    "s1_exception_0", "s1_exception_1", "to_ifu_exception_0", "to_ifu_exception_1",
])
def test_mainpipe_observer_rejects_missing_exception_probes_before_registration(missing):
    callbacks = []
    dut = SimpleNamespace()
    for key, aliases in support._MAINPIPE_SIGNALS.items():
        if key != missing:
            setattr(dut, aliases[0], SimpleNamespace(value=0))
    env = SimpleNamespace(dut=dut, register_cycle_observer=callbacks.append)
    with pytest.raises(AssertionError, match="missing_internal_signals"):
        support.register_mainpipe_observer(env)
    assert callbacks == []


def test_dual_transactions_reject_late_registered_evidence():
    transactions = support.completed_dual_transactions(
        [
            _dual_sample(0, misses=(1, 1), raw=1),
            _dual_sample(2, misses=(1, 1), registered=1),
            _dual_sample(3, misses=(1, 1), fire=1),
        ]
    )
    assert transactions[0]["registered_exact"] is False


def test_mainpipe_wait_accepts_a_condition_produced_by_the_final_step():
    env = _RecordingEnv()
    assert support.run_until(env, lambda: env.current_cycle == 2, max_cycles=2)
    assert env.trace == [("step", 1), ("step", 1)]
