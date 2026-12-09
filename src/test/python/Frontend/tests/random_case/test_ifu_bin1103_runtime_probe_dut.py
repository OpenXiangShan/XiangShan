"""Bounded-reset DUT probe for every BIN-1103 runtime observer path."""
from __future__ import annotations

from dataclasses import asdict, is_dataclass
import json
import os
from pathlib import Path

import pytest

from env.runtime.fixtures import env, frontend_init_config

from .ifu_bin1103 import (
    RuntimeSignalPicker,
    RUNTIME_OBSERVER_PATHS,
    SYNCHRONIZED_RESET_PATH,
    capture_runtime_probe_after_synchronized_reset,
)


def _json_default(value):
    if is_dataclass(value):
        return asdict(value)
    if isinstance(value, bytes):
        return value.hex()
    raise TypeError(f"cannot serialize {type(value).__name__}")


def _write(path, payload):
    with path.open("x") as stream:
        json.dump(payload, stream, indent=2, default=_json_default)


@pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1" or os.getenv("TB_IFU_BIN1103") != "1",
    reason="requires a BIN-1103 DUT grant",
)
def test_native_runtime_observer_probe(env):
    root = Path(os.environ["TB_ARTIFACT_DIR"])
    path = root / "bin1103-runtime-probe.json"
    status = "RUNTIME_ERROR"
    error = None
    samples = {}
    capture = {}
    try:
        picker = RuntimeSignalPicker(env.dut).preload()
        env.initialize(
            reset_vector=0x80000000,
            bare_mode=True,
            reset_cycles=4,
        )
        capture = capture_runtime_probe_after_synchronized_reset(
            picker,
            current_cycle=lambda: env.current_cycle,
            step=lambda: env.step(1),
            refresh=lambda: env.dut.RefreshComb(),
            max_wait_cycles=64,
        )
        samples = capture["samples"]
        assert samples[SYNCHRONIZED_RESET_PATH] == 0
        assert len(samples) == len(RUNTIME_OBSERVER_PATHS) == 16
        status = "PASS"
    except Exception as exc:
        error = f"{type(exc).__name__}: {exc}"
        raise
    finally:
        _write(
            path,
            {
                "case": "bin1103-runtime-observer-probe",
                "status": status,
                "error": error,
                "sample_count": len(samples),
                "sample_cycle": capture.get("sample_cycle"),
                "reset_deassert_cycle": capture.get("reset_deassert_cycle"),
                "reset_wait_cycles": capture.get("reset_wait_cycles"),
                "sample_phase": capture.get("sample_phase"),
                "samples": samples,
                "canonical_hit_contribution": 0,
            },
        )
