"""Unit tests for shared directed ICache test helpers."""

import hashlib
from types import SimpleNamespace

import pytest

from env.core.frontend_env import FrontendEnv
from env.runtime.dut_factory import FakeDUTFrontend
from env.runtime.frontend_init import initialize_frontend
from tests.py.icache.directed_dut.programs import (
    build_bpu_training_program,
)
from tests.py.icache.directed_dut.support import (
    WarmBpuTraining,
    make_bpu_s3_init_config,
    _require_mainpipe_signal,
    read_dut_signal,
)


def test_mainpipe_required_lookup_retries_late_signals_and_retains_diagnostics():
    env = SimpleNamespace(dut=SimpleNamespace())
    aliases = ("missing_alias", "exported_later")
    with pytest.raises(AssertionError) as raised:
        _require_mainpipe_signal(env, aliases)
    assert raised.value.args[0] == {"missing_internal_signals": list(aliases)}

    env.dut.exported_later = SimpleNamespace(value=7)
    assert _require_mainpipe_signal(env, aliases) == 7
    env.dut.exported_later.value = 9
    assert _require_mainpipe_signal(env, aliases) == 9


def test_signal_lookup_ignores_legacy_snapshot():
    env = SimpleNamespace(
        dut=SimpleNamespace(pin=SimpleNamespace(value=5)),
        functional_coverage=SimpleNamespace(
            _read_first_dut_signal=lambda dut, names: 9
        ),
    )
    assert read_dut_signal(env, "pin") == 5


def test_bpu_training_program_preserves_the_original_instruction_bytes():
    payload = build_bpu_training_program()

    assert len(payload) == 512
    # Golden digest of the original eight-block RVC stream, before relocation.
    assert hashlib.sha256(payload).hexdigest() == (
        "11913abef48b491a5e95ecc87adb40c82ea6d0dc73f9750ac50a6fd4ed140961"
    )


class _BpuTrainingPins:
    def __init__(self, env):
        self.env = env

    def __getattr__(self, name):
        suffixes = {
            "ftq_valid": "io_fromFtq_toMainPipe_valid",
            "ftq_ready": "io_fromFtq_toMainPipe_ready",
            "ftq_req1_valid": "io_fromFtq_toMainPipe_bits_req_1_valid",
        }
        for key, suffix in suffixes.items():
            if name.endswith(suffix) and self.env.missing != "unavailable_" + key:
                env = self.env

                class Pin:
                    @property
                    def value(self):
                        return int(env.current_cycle >= env.ready_cycle and key != env.missing)

                return Pin()
        raise AttributeError(name)


class _BpuTrainingEnv:
    def __init__(self, *, ready_cycle=1, missing=None):
        self.current_cycle = 0
        self.ready_cycle = ready_cycle
        self.missing = missing
        self.dut = _BpuTrainingPins(self)
        self.steps = []
        self.backend_model = SimpleNamespace(
            get_stats=lambda: {
                "commit_count": int(
                    self.current_cycle >= self.ready_cycle and self.missing != "commit"
                ),
            }
        )
        self.icache_agent = SimpleNamespace(
            get_stats=lambda: {
                "req_count": (
                    4
                    if self.current_cycle >= self.ready_cycle and self.missing != "requests"
                    else 3
                ),
            }
        )
        self.monitor = SimpleNamespace(get_errors=lambda: ["retained checker error"])

    def step(self, cycles):
        self.steps.append(cycles)
        self.current_cycle += int(cycles)


def test_bpu_warmup_accepts_the_final_cycle_and_always_steps_before_sampling():
    env = _BpuTrainingEnv(ready_cycle=2)

    result = WarmBpuTraining(max_cycles=2).run(env)

    assert result == {
        "cycle": 2,
        "icache": {"req_count": 4},
        "backend": {"commit_count": 1},
    }
    assert env.steps == [1, 1]


@pytest.mark.parametrize(
    "missing",
    [
        "commit", "requests",
        "ftq_valid", "ftq_ready", "ftq_req1_valid",
    ],
)
def test_bpu_warmup_requires_all_training_conditions(missing):
    env = _BpuTrainingEnv(missing=missing)

    with pytest.raises(AssertionError) as raised:
        WarmBpuTraining(max_cycles=2).run(env)

    assert env.steps == [1, 1]
    assert raised.value.args[0] == {
        "reason": "short-block loop did not reach dual-eligible frontend execution",
        "max_cycles": 2,
        "ftq_ingress_last": {
            key: int(key != missing)
            for key in ("ftq_valid", "ftq_ready", "ftq_req1_valid")
        },
        "dual_request_fires": 0 if missing.startswith("ftq_") else 2,
        "icache": env.icache_agent.get_stats(),
        "backend": env.backend_model.get_stats(),
        "monitor_errors": ["retained checker error"],
    }


def test_bpu_warmup_preserves_the_environment_cycle_limit(monkeypatch):
    monkeypatch.setenv("TB_TWO_FETCH_TRAIN_MAX_CYCLES", "2")
    env = _BpuTrainingEnv(ready_cycle=3)

    with pytest.raises(AssertionError) as raised:
        WarmBpuTraining().run(env)

    assert env.current_cycle == 2
    assert raised.value.args[0]["max_cycles"] == 2


def test_bpu_warmup_reports_an_unavailable_signal_without_further_steps():
    env = _BpuTrainingEnv(missing="unavailable_ftq_valid")

    with pytest.raises(AssertionError) as raised:
        WarmBpuTraining(max_cycles=2).run(env)

    assert env.steps == [1]
    assert raised.value.args[0]["label"] == "ftq_valid"
    assert raised.value.args[0]["reason"] == (
        "required directed-flow observation is unavailable"
    )


def test_bpu_stream_loads_before_reset_and_configures_icache_after_warmup(monkeypatch):
    env = FrontendEnv(FakeDUTFrontend())
    env.ready_cycle = 24  # Twenty reset cycles, one release cycle, three warmup cycles.
    env.missing = None
    pins = _BpuTrainingPins(env)
    from tests.py.icache.directed_dut.support import _BPU_TRAINING_SIGNALS
    for names in _BPU_TRAINING_SIGNALS.values():
        monkeypatch.setattr(env.dut, names[0], getattr(pins, names[0]))
    monkeypatch.setattr(
        env.backend_model, "get_stats",
        lambda: {"commit_count": int(env.current_cycle >= 24)},
    )
    monkeypatch.setattr(
        env.icache_agent, "get_stats",
        lambda: {"req_count": 4 if env.current_cycle >= 24 else 0},
    )
    samples = []
    env.register_cycle_observer(
        lambda _cycle, active: samples.append(
            (
                int(active.dut.reset.value),
                active.memory.read_u16(0x80000000),
                active.icache_agent.miss_latency,
            )
        )
    )

    initialize_frontend(env, make_bpu_s3_init_config(env.config, seed=0x6617))

    assert env.current_cycle == 24
    assert [reset for reset, _, _ in samples] == [1] * 20 + [0] * 4
    assert all(word == 0x0001 and latency == 20 for _, word, latency in samples)
    # Initialization now includes the warmup, so its record covers all 24 cycles.
    assert env.init_result.completed and env.init_result.end_cycle == 24
    assert env.init_result.program_bytes == 512
    training = next(
        step for step in env.init_result.steps if step.operation == "WarmBpuTraining"
    )
    assert (training.start_cycle, training.end_cycle) == (21, 24)
    assert env.monitor.expected_pc == 0x80000000
    assert env.icache_agent.hit_latency == 1
    assert env.icache_agent.miss_latency == 32
    assert env.icache_agent.miss_rate == 0.0
