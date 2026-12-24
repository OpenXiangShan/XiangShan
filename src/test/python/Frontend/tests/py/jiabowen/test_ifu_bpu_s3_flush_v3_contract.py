from __future__ import annotations

from env.funcov.registry import decode_signal_inventory_name
from env.funcov.py.ftq.sampler import _TWO_FETCH_SIGNALS
from env.funcov.py.ifu.cacheable_pipeline_funcov import (
    _SIGNALS as _IFU_CACHEABLE_SIGNALS,
    _native_signal_names,
)
from env.runtime.pylib import frontend_offset_path


_REQUIRED_IFU_KEYS = (
    "req_valid",
    "req_ready",
    "s0_fire",
    "s0_flush",
    "s0_flush_bpu",
    "s1_valid",
    "backend_redirect",
    "ifu_backend_redirect",
    "wb_redirect",
    "bpu_s3_flush",
)
_REQUIRED_TWO_FETCH_KEYS = (
    "bpu_s3_flush_ptr_flag",
    "bpu_s3_flush_ptr_value",
)


def test_bin814_observation_contract_matches_current_dut_inventory() -> None:
    offset = frontend_offset_path()
    assert offset.is_file(), "compile Frontend before running BIN-814 contract tests"
    registered = {
        decode_signal_inventory_name(line[len("  - name: "):])
        for line in offset.read_text(encoding="utf-8").splitlines()
        if line.startswith("  - name: ") and "__Vtogcov__" not in line
    }
    required = {
        **{key: _native_signal_names(_IFU_CACHEABLE_SIGNALS[key]) for key in _REQUIRED_IFU_KEYS},
        **{key: _TWO_FETCH_SIGNALS[key] for key in _REQUIRED_TWO_FETCH_KEYS},
    }
    missing = {
        key: list(candidates)
        for key, candidates in required.items()
        if not any(path in registered for path in candidates)
    }
    assert not missing, {"missing_bin814_signal_groups": missing}
