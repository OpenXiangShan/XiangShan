from __future__ import annotations

import os
from typing import Iterable, Sequence

import pytest

from env.funcov.py.ifu.cacheable_pipeline_funcov import (
    _SIGNALS as _IFU_CACHEABLE_SIGNALS,
    _request_snapshot as _ifu_cacheable_request_snapshot,
)
from env.funcov.py.ftq.sampler import _TWO_FETCH_SIGNALS
from env.runtime.pylib import frontend_offset_path
from env.support.pc_utils import fold_pc
from env.sequences import LoadProgramSequence
from env.core.transactions import ProgramImage


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_BASE = 0x80000000
_BLOCK_BYTES = 64
_BLOCK_COUNT = 8
_PROGRAM_BYTES = _BLOCK_BYTES * _BLOCK_COUNT
_SECOND_TAKEN_LOOP_OFFSET = 0x3E
_SECOND_TAKEN_BRANCH_OFFSET = 0x74
_SECOND_TAKEN_LONG_BLOCK_OFFSET = 0x100
_SECOND_TAKEN_LONG_BRANCH_OFFSET = 0x13E
_REDIRECT_TARGET = _BASE + 4 * _BLOCK_BYTES
_CNOP = 0x0001
_IBUFFER_PAYLOAD_PREFIX = (
    "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_bits_"
)
_MAINPIPE_PREFIX = "Frontend_top.Frontend.inner_icache.mainPipe."
_ICACHE_PREFIX = "Frontend_top.Frontend.inner_icache."
_IFU_PREFIX = "Frontend_top.Frontend.inner_ifu."

_DIRECTED_SIGNAL_KEYS = (
    "ftq_valid",
    "ftq_ready",
    "ftq_req1_valid",
    "ftq_req0_start",
    "ftq_req1_start",
    "bpu_s3_flush",
    "way_real_two",
    "main_s0_fire",
    "main_s1_fire",
    "main_s1_flush",
    "ifu_second_valid",
    "ifu_s2_valid",
    "to_ibuffer_valid",
    "to_ibuffer_ready",
    "ifu_flush",
    "backend_redirect",
    "backend_redirect_target",
)

_FTQ_REQUEST_TAG_SIGNALS = {
    "req0_flag": (
        f"{_ICACHE_PREFIX}__Vtogcov__io_fromFtq_toMainPipe_bits_req_0_ftqIdx_flag",
    ),
    "req0_value": (
        f"{_ICACHE_PREFIX}__Vtogcov__io_fromFtq_toMainPipe_bits_req_0_ftqIdx_value",
    ),
    "req1_flag": (
        f"{_ICACHE_PREFIX}__Vtogcov__io_fromFtq_toMainPipe_bits_req_1_ftqIdx_flag",
    ),
    "req1_value": (
        f"{_ICACHE_PREFIX}__Vtogcov__io_fromFtq_toMainPipe_bits_req_1_ftqIdx_value",
    ),
}

_FTQ_REQUEST_VADDR_SIGNALS = tuple(
    (
        f"{_MAINPIPE_PREFIX}io_fromFtq_bits_req_{req}_vAddr_{line}_addr",
        f"{_ICACHE_PREFIX}__Vtogcov__io_fromFtq_toMainPipe_bits_req_{req}_vAddr_{line}_addr",
    )
    for req in range(2)
    for line in range(2)
)

def _c_j(offset: int) -> int:
    """Encode a C.J immediate according to the RISC-V C extension."""
    assert int(offset) % 2 == 0
    assert -(1 << 11) <= int(offset) < (1 << 11)
    imm = int(offset) & 0xFFF
    return (
        (0b101 << 13)
        | (((imm >> 11) & 0x1) << 12)
        | (((imm >> 4) & 0x1) << 11)
        | (((imm >> 8) & 0x3) << 9)
        | (((imm >> 10) & 0x1) << 8)
        | (((imm >> 6) & 0x1) << 7)
        | (((imm >> 7) & 0x1) << 6)
        | (((imm >> 1) & 0x7) << 3)
        | (((imm >> 5) & 0x1) << 2)
        | 0b01
    )


def _trained_short_block_loop() -> bytes:
    """Eight 64-byte fetch blocks with a taken C.J at byte offset 30.

    The branch target skips the remaining 32 bytes rather than naming the
    sequential next PC, so both DUT and backend model treat it as taken.  The
    final C.J returns to the first block.  Repetition trains all block-end
    predictions without depending on architectural register execution.
    """
    halfwords: list[int] = []
    for block in range(_BLOCK_COUNT):
        halfwords.extend([_CNOP] * 15)
        branch_pc = block * _BLOCK_BYTES + 15 * 2
        target = (block + 1) * _BLOCK_BYTES if block + 1 < _BLOCK_COUNT else 0
        halfwords.append(_c_j(target - branch_pc))
        halfwords.extend([_CNOP] * 16)
    assert len(halfwords) * 2 == _PROGRAM_BYTES
    return b"".join(int(halfword).to_bytes(2, "little") for halfword in halfwords)


def _second_block_taken_loop() -> bytes:
    """Train a conflict-free 17+11 target pair plus a size-blocked entry."""
    halfwords: list[int] = [_CNOP] * (_SECOND_TAKEN_LOOP_OFFSET // 2)
    loop_start = len(halfwords) * 2
    halfwords.extend([_CNOP] * 17)
    assert len(halfwords) * 2 == 0x60
    halfwords.extend([_CNOP] * 10)
    branch_pc = len(halfwords) * 2
    assert branch_pc == _SECOND_TAKEN_BRANCH_OFFSET
    halfwords.append(_c_j(_SECOND_TAKEN_LONG_BLOCK_OFFSET - branch_pc))
    halfwords.extend(
        [_CNOP]
        * ((_SECOND_TAKEN_LONG_BLOCK_OFFSET - len(halfwords) * 2) // 2)
    )
    assert len(halfwords) * 2 == _SECOND_TAKEN_LONG_BLOCK_OFFSET
    halfwords.extend([_CNOP] * 31)
    long_branch_pc = len(halfwords) * 2
    assert long_branch_pc == _SECOND_TAKEN_LONG_BRANCH_OFFSET
    halfwords.append(_c_j(loop_start - long_branch_pc))
    halfwords.extend([_CNOP] * 64)
    return b"".join(int(halfword).to_bytes(2, "little") for halfword in halfwords)


def _load_and_reset(env) -> None:
    LoadProgramSequence(
        image=ProgramImage(payload=_trained_short_block_loop(), base_addr=_BASE),
        step_cycles=0,
    ).run(env)
    env.initialize(reset_vector=_BASE, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(_BASE)


def _load_second_block_taken_and_reset(env) -> None:
    LoadProgramSequence(
        image=ProgramImage(payload=_second_block_taken_loop(), base_addr=_BASE),
        step_cycles=0,
    ).run(env)
    env.icache_agent.configure(
        hit_latency=1,
        miss_latency=8,
        miss_rate=0.0,
        seed=0x918,
    )
    loop_start = _BASE + _SECOND_TAKEN_LOOP_OFFSET
    env.initialize(reset_vector=loop_start, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(loop_start)


def _cycle_limit(name: str, default: int) -> int:
    raw = os.getenv(str(name), "").strip()
    if not raw:
        return int(default)
    value = int(raw, 0)
    assert value > 0, f"{name} must be positive"
    return int(value)


def _recorder(env):
    recorder = getattr(env, "functional_coverage", None)
    assert recorder is not None, "directed flow tests require the canonical funcov recorder"
    assert getattr(recorder, "env", None) is env
    return recorder


def _funcov_domain_enabled(recorder, domain: str) -> bool:
    checker = getattr(recorder, "sampler_domain_enabled", None)
    if callable(checker):
        return bool(checker(domain))
    return True


def _read_required(recorder, names: Iterable[str], *, label: str) -> int:
    names = tuple(str(name) for name in names)
    value = recorder._read_first_dut_signal(recorder.env.dut, names)
    assert value is not None, {
        "reason": "required directed-flow observation is unavailable",
        "label": str(label),
        "candidates": list(names),
    }
    return int(value)


def _read_key(recorder, key: str) -> int:
    assert key in _TWO_FETCH_SIGNALS, key
    return _read_required(recorder, _TWO_FETCH_SIGNALS[key], label=key)


def _read_cacheable_key(recorder, key: str) -> int:
    assert key in _IFU_CACHEABLE_SIGNALS, key
    return _read_required(recorder, _IFU_CACHEABLE_SIGNALS[key], label=key)


def _payload_signal_names(recorder) -> tuple[str, ...]:
    registered = getattr(recorder, "_registered_internal_signals", None)
    assert registered is not None, "Frontend_offset.yaml is required for full payload checking"
    names = tuple(
        sorted(
            str(name)
            for name in registered
            if str(name).startswith(_IBUFFER_PAYLOAD_PREFIX)
        )
    )
    required_suffixes = (
        "enqEnable",
        "foldpc_0",
        "instrs_0",
        "ftqPtr_0_flag",
        "ftqPtr_0_value",
        "isRvc_0",
        "instrEndOffset_0_offset",
    )
    missing = [
        suffix for suffix in required_suffixes if _IBUFFER_PAYLOAD_PREFIX + suffix not in names
    ]
    assert names and not missing, {
        "reason": "incomplete IBuffer payload observability",
        "observed_field_count": len(names),
        "missing_suffixes": missing,
    }
    return names


def _payload_snapshot(recorder, names: Sequence[str]) -> tuple[int, ...]:
    values = [
        recorder._try_read_dut_signal(recorder.env.dut, str(name)) for name in names
    ]
    missing = [str(name) for name, value in zip(names, values) if value is None]
    assert not missing, {
        "reason": "IBuffer payload field became unreadable",
        "missing": missing,
    }
    return tuple(int(value) for value in values)


def _payload_differences(
    names: Sequence[str], before: Sequence[int], after: Sequence[int]
) -> list[dict]:
    return [
        {"signal": str(name), "before": int(old), "after": int(new)}
        for name, old, new in zip(names, before, after)
        if int(old) != int(new)
    ]


def _ibuffer_entries(recorder) -> list[dict]:
    enable = _read_required(
        recorder,
        (_IBUFFER_PAYLOAD_PREFIX + "enqEnable",),
        label="toIBuffer.enqEnable",
    )
    entries: list[dict] = []
    for slot in range(36):
        if ((int(enable) >> slot) & 1) == 0:
            continue
        folded_pc = _read_required(
            recorder,
            (
                f"{_IFU_PREFIX}io_toIBuffer_bits_foldpc_{slot}",
                f"{_IFU_PREFIX}__Vtogcov__io_toIBuffer_bits_foldpc_{slot}",
                f"Frontend_top.Frontend._inner_ifu_io_toIBuffer_bits_foldpc_{slot}",
            ),
            label=f"toIBuffer.foldpc[{slot}]",
        )
        ftq_flag = _read_required(
            recorder,
            (_IBUFFER_PAYLOAD_PREFIX + f"ftqPtr_{slot}_flag",),
            label=f"toIBuffer.ftqPtr[{slot}].flag",
        )
        ftq_value = _read_required(
            recorder,
            (_IBUFFER_PAYLOAD_PREFIX + f"ftqPtr_{slot}_value",),
            label=f"toIBuffer.ftqPtr[{slot}].value",
        )
        entries.append(
            {
                "slot": int(slot),
                "foldpc": int(folded_pc),
                "ftq_tag": (int(ftq_flag), int(ftq_value)),
            }
        )
    return entries


def _cfvec_entries(recorder) -> list[dict]:
    entries: list[dict] = []
    env = getattr(recorder, "env", None)
    pc_resolver = getattr(env, "observed_cfvec_pc", None)
    if not callable(pc_resolver):
        raise AssertionError("cfVec observation requires an FTQ-backed PC resolver")
    for slot in range(8):
        valid = _read_required(
            recorder,
            (f"io_backend_cfVec_{slot}_valid",),
            label=f"cfVec[{slot}].valid",
        )
        if valid != 1:
            continue
        entries.append(
            {
                "slot": int(slot),
                "pc": int(pc_resolver(slot)),
                "foldpc": _read_required(
                    recorder,
                    (f"io_backend_cfVec_{slot}_bits_foldpc",),
                    label=f"cfVec[{slot}].foldpc",
                ),
                "ftq_tag": (
                    _read_required(
                        recorder,
                        (f"io_backend_cfVec_{slot}_bits_ftqPtr_flag",),
                        label=f"cfVec[{slot}].ftqPtr.flag",
                    ),
                    _read_required(
                        recorder,
                        (f"io_backend_cfVec_{slot}_bits_ftqPtr_value",),
                        label=f"cfVec[{slot}].ftqPtr.value",
                    ),
                ),
            }
        )
    return entries


def _is_dual_window(recorder) -> bool:
    return (
        _read_key(recorder, "ifu_second_valid") == 1
        and _read_key(recorder, "ifu_s2_valid") == 1
        and _read_key(recorder, "to_ibuffer_valid") == 1
    )


def _warm_frontend_execution(env, *, max_cycles: int | None = None) -> dict:
    recorder = _recorder(env)
    if max_cycles is None:
        max_cycles = _cycle_limit("TB_TWO_FETCH_TRAIN_MAX_CYCLES", 4000)
    for _ in range(max(0, int(max_cycles))):
        env.step(1)
        dual_request_fire = (
            _read_key(recorder, "ftq_valid") == 1
            and _read_key(recorder, "ftq_ready") == 1
            and _read_key(recorder, "ftq_req1_valid") == 1
        )
        if (
            int(env.backend_model.get_stats().get("commit_count", 0)) >= 1
            and int(env.icache_agent.get_stats().get("req_count", 0)) >= 4
            and recorder.key_hit("ifu_cfi_decode_type", "jal")
            and recorder.key_hit("two_fetch_ftq_eligibility", "eligible_dual")
            and recorder.key_hit("two_fetch_delivery", "dual_fire")
            and dual_request_fire
        ):
            return {
                "cycle": int(env.current_cycle),
                "icache": env.icache_agent.get_stats(),
                "backend": env.backend_model.get_stats(),
            }
    raise AssertionError(
        {
            "reason": "short-block loop did not reach dual-eligible frontend execution",
            "max_cycles": int(max_cycles),
            "icache": env.icache_agent.get_stats(),
            "backend": env.backend_model.get_stats(),
            "monitor_errors": env.monitor.get_errors(),
        }
    )


def _invalidate_icache_component(env) -> None:
    """Invalidate ICache without coupling this test's later redirect timing."""
    with env.component_fence_i(reason="two_fetch_cache_invalidation_control"):
        env.step(1)
    env.step(2)


def _current_ftq_request_tags(recorder) -> tuple[tuple[int, int], tuple[int, int]]:
    values = {
        name: _read_required(recorder, candidates, label=f"fromFtq.{name}")
        for name, candidates in _FTQ_REQUEST_TAG_SIGNALS.items()
    }
    return (
        (int(values["req0_flag"]), int(values["req0_value"])),
        (int(values["req1_flag"]), int(values["req1_value"])),
    )


def _current_ftq_request_line_addresses(recorder) -> set[int]:
    return {
        (_read_required(recorder, candidates, label=f"fromFtq.vAddr[{index}]") << 1)
        & ~0x3F
        for index, candidates in enumerate(_FTQ_REQUEST_VADDR_SIGNALS)
    }


def _icache_response_records(env) -> list[dict]:
    records = env.icache_agent.get_stats().get("response_records", [])
    return [dict(record) for record in records]


def test_two_fetch_directed_flow_signal_contract_matches_dut_inventory():
    offset = frontend_offset_path()
    assert offset.is_file(), "compile Frontend before running directed signal-contract tests"
    from env.funcov.registry import decode_signal_inventory_name

    registered = {
        decode_signal_inventory_name(line[len("  - name: "):])
        for line in offset.read_text(encoding="utf-8").splitlines()
        if line.startswith("  - name: ")
    }

    missing_groups = {
        key: list(_TWO_FETCH_SIGNALS[key])
        for key in _DIRECTED_SIGNAL_KEYS
        if not any(name in registered for name in _TWO_FETCH_SIGNALS[key])
    }
    missing_tag_groups = {
        key: list(names)
        for key, names in _FTQ_REQUEST_TAG_SIGNALS.items()
        if not any(name in registered for name in names)
    }
    missing_request_lines = [
        list(names)
        for names in _FTQ_REQUEST_VADDR_SIGNALS
        if not any(name in registered for name in names)
    ]
    payload_names = {
        name for name in registered if name.startswith(_IBUFFER_PAYLOAD_PREFIX)
    }
    payload_required = {
        _IBUFFER_PAYLOAD_PREFIX + suffix
        for suffix in (
            "enqEnable",
            "foldpc_0",
            "instrs_0",
            "ftqPtr_0_flag",
            "ftqPtr_0_value",
            "isRvc_0",
        )
    }
    assert (
        "Frontend_top.io_fencei" in registered
        and not missing_groups
        and not missing_tag_groups
        and not missing_request_lines
        and payload_required <= payload_names
    ), {
        "missing_fencei": "Frontend_top.io_fencei" not in registered,
        "missing_two_fetch_groups": missing_groups,
        "missing_request_tag_groups": missing_tag_groups,
        "missing_request_lines": missing_request_lines,
        "missing_payload_fields": sorted(payload_required - payload_names),
        "observable_payload_field_count": len(payload_names),
    }


def test_second_block_taken_program_has_ftq_legal_17_plus_11_layout():
    payload = _second_block_taken_loop()

    assert payload[_SECOND_TAKEN_LOOP_OFFSET:_SECOND_TAKEN_BRANCH_OFFSET] == (
        int(_CNOP).to_bytes(2, "little") * 27
    )
    assert int.from_bytes(
        payload[_SECOND_TAKEN_BRANCH_OFFSET : _SECOND_TAKEN_BRANCH_OFFSET + 2],
        "little",
    ) == _c_j(
        _SECOND_TAKEN_LONG_BLOCK_OFFSET - _SECOND_TAKEN_BRANCH_OFFSET
    )
    assert payload[
        _SECOND_TAKEN_LONG_BLOCK_OFFSET:_SECOND_TAKEN_LONG_BRANCH_OFFSET
    ] == (int(_CNOP).to_bytes(2, "little") * 31)
    assert int.from_bytes(
        payload[
            _SECOND_TAKEN_LONG_BRANCH_OFFSET : _SECOND_TAKEN_LONG_BRANCH_OFFSET + 2
        ],
        "little",
    ) == _c_j(
        _SECOND_TAKEN_LOOP_OFFSET - _SECOND_TAKEN_LONG_BRANCH_OFFSET
    )


@pytest.mark.funcov_bins("BIN-918")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_two_fetch_second_block_taken_uses_unified_compacted_index(env):
    _load_second_block_taken_and_reset(env)
    recorder = _recorder(env)
    observed: list[dict] = []
    target_key = ("ifu_v3_pipeline_owner_model", "owner_leaf_020")

    for _ in range(_cycle_limit("TB_TWO_FETCH_SECOND_TAKEN_MAX_CYCLES", 4000)):
        env.step(1)
        if any(
            _read_key(recorder, key) == 1
            for key in ("ftq_req1_valid", "way_real_two", "ifu_second_valid")
        ):
            observed.append(
                {
                    "cycle": int(env.current_cycle),
                    "ftq_req1_valid": _read_key(recorder, "ftq_req1_valid"),
                    "way_real_two": _read_key(recorder, "way_real_two"),
                    "ifu_second_valid": _read_key(recorder, "ifu_second_valid"),
                }
            )
            observed = observed[-32:]
        if recorder.key_hit(*target_key):
            break

    assert recorder.key_hit(*target_key), {
        "reason": "second-block taken prediction never reached the unified S1 coordinate",
        "observed_two_fetch_states": observed,
        "icache": env.icache_agent.get_stats(),
        "backend": env.backend_model.get_stats(),
    }
    detail = recorder.hit_detail_by_bin_id("BIN-918")
    assert detail is not None
    observations = detail["evidence"][-1]["observations"]
    assert observations["selected_block"] == 1
    assert observations["block_valid"] == [1, 1]
    assert observations["taken_valid"] == [0, 1]
    assert observations["total_instr_count"] > observations["first_instr_count"] > 0
    assert observations["s1_merged_pred_taken_mask"] == (
        1 << observations["expected_compacted_index"]
    )
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-538", "BIN-539")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_two_fetch_ibuffer_backpressure_holds_full_payload_until_single_fire(env):
    _load_and_reset(env)
    recorder = _recorder(env)
    payload_names = _payload_signal_names(recorder)

    # Reach dual-eligible execution, then wait for the IBuffer's own ready-low
    # boundary.  Once the exact dual payload is held, backend pressure extends
    # that same transaction's hold window without changing its serve width.
    _warm_frontend_execution(env)

    held_payload: tuple[int, ...] | None = None
    held_entries: list[dict] | None = None
    held_cycle: int | None = None
    stable_stall_cycles = 0
    for _ in range(_cycle_limit("TB_TWO_FETCH_PRESSURE_MAX_CYCLES", 1024)):
        env.step(1)
        valid = _read_key(recorder, "to_ibuffer_valid")
        ready = _read_key(recorder, "to_ibuffer_ready")
        if held_payload is None:
            no_flush = all(
                _read_key(recorder, key) == 0
                for key in (
                    "backend_redirect",
                    "bpu_s3_flush",
                    "main_s1_flush",
                    "ifu_flush",
                )
            )
            if valid == 1 and ready == 0 and no_flush and _is_dual_window(recorder):
                held_payload = _payload_snapshot(recorder, payload_names)
                held_entries = _ibuffer_entries(recorder)
                held_cycle = int(env.current_cycle)
                assert held_entries, "dual stalled window must carry at least one enabled lane"
                env.backend_model.set_can_accept(0)
            continue

        active_flushes = {
            key: _read_key(recorder, key)
            for key in (
                "backend_redirect",
                "bpu_s3_flush",
                "main_s1_flush",
                "ifu_flush",
            )
        }
        assert not any(active_flushes.values()), {
            "reason": "flush invalidated the intended backpressure window",
            "held_cycle": held_cycle,
            "cycle": int(env.current_cycle),
            "flushes": active_flushes,
        }
        if valid == 1 and ready == 0:
            stalled_payload = _payload_snapshot(recorder, payload_names)
            assert stalled_payload == held_payload, {
                "reason": "Decoupled IBuffer payload changed while valid && !ready",
                "held_cycle": held_cycle,
                "cycle": int(env.current_cycle),
                "field_count": len(payload_names),
                "changed_fields": _payload_differences(
                    payload_names, held_payload, stalled_payload
                ),
            }
            stable_stall_cycles += 1
            if stable_stall_cycles >= 3:
                break
        else:
            raise AssertionError(
                {
                    "reason": "held IBuffer transaction disappeared before ready was released",
                    "held_cycle": held_cycle,
                    "cycle": int(env.current_cycle),
                    "valid": int(valid),
                    "ready": int(ready),
                }
            )
    assert held_payload is not None and stable_stall_cycles >= 3, {
        "reason": "IBuffer pressure did not expose a multi-cycle dual stall",
        "stable_stall_cycles": stable_stall_cycles,
        "icache": env.icache_agent.get_stats(),
        "backend": env.backend_model.get_stats(),
    }

    env.backend_model.set_can_accept(1)
    matching_fire_cycles: list[int] = []
    first_fire_entries: list[dict] | None = None
    release_cycle: int | None = None
    for _ in range(_cycle_limit("TB_TWO_FETCH_RELEASE_MAX_CYCLES", 512)):
        env.step(1)
        active_flushes = {
            key: _read_key(recorder, key)
            for key in (
                "backend_redirect",
                "bpu_s3_flush",
                "main_s1_flush",
                "ifu_flush",
            )
        }
        assert not any(active_flushes.values()), {
            "reason": "flush invalidated the pressure-release window",
            "held_cycle": held_cycle,
            "cycle": int(env.current_cycle),
            "flushes": active_flushes,
        }
        valid = _read_key(recorder, "to_ibuffer_valid")
        ready = _read_key(recorder, "to_ibuffer_ready")
        if valid == 1 and ready == 0:
            stalled_payload = _payload_snapshot(recorder, payload_names)
            assert stalled_payload == held_payload, {
                "reason": "IBuffer payload changed while waiting for ready after pressure release",
                "held_cycle": held_cycle,
                "cycle": int(env.current_cycle),
                "changed_fields": _payload_differences(
                    payload_names, held_payload, stalled_payload
                ),
            }
            continue
        if valid == 1 and ready == 1:
            payload = _payload_snapshot(recorder, payload_names)
            release_cycle = int(env.current_cycle)
            first_fire_entries = _ibuffer_entries(recorder)
            if payload == held_payload:
                matching_fire_cycles.append(int(env.current_cycle))
            break
        if valid != 1:
            raise AssertionError(
                {
                    "reason": "held IBuffer transaction was dropped instead of firing",
                    "held_cycle": held_cycle,
                    "cycle": int(env.current_cycle),
                }
            )
    assert release_cycle is not None, {
        "reason": "held backpressure window did not observe a release handshake",
        "held_cycle": held_cycle,
    }
    if matching_fire_cycles:
        assert first_fire_entries == held_entries, {
            "reason": "enabled-lane foldpc/FTQ payload changed before release fire",
            "stalled_entries": held_entries,
            "fire_entries": first_fire_entries,
        }

    # Continue past the fire and reject a repeated transfer of the same full
    # payload. Folded PC plus FTQ metadata make a legitimate distinct
    # transaction differ even for this repetitive instruction stream.
    # Keep the duplicate check shorter than an FTQ-generation wrap; after a
    # full flag/value wrap the same loop payload is a distinct transaction.
    for _ in range(_cycle_limit("TB_TWO_FETCH_NO_REPEAT_CYCLES", 16)):
        env.step(1)
        if (
            _read_key(recorder, "to_ibuffer_valid") == 1
            and _read_key(recorder, "to_ibuffer_ready") == 1
            and _payload_snapshot(recorder, payload_names) == held_payload
        ):
            matching_fire_cycles.append(int(env.current_cycle))
    assert len(matching_fire_cycles) <= 1, {
        "reason": "held payload transferred more than once",
        "matching_fire_cycles": matching_fire_cycles,
        "release_cycle": release_cycle,
    }
    assert recorder.key_hit("two_fetch_delivery", "dual_stall")
    assert recorder.key_hit("two_fetch_delivery", "dual_fire")
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-540")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_backend_redirect_drops_dual_miss_and_ignores_delayed_old_response(env):
    _load_and_reset(env)
    recorder = _recorder(env)
    _warm_frontend_execution(env)
    # Move fence.i to the next trained loop phase so MainPipe reaches a dual
    # miss while a later line from the same post-fence refill burst is pending.
    env.step(6)

    # Preserve trained BPU state while invalidating ICache.  Every subsequent
    # accepted TL request is delayed, making the old dual fetch and its D
    # response overlap the backend redirect deterministically.
    env.icache_agent.configure(hit_latency=1, miss_latency=128, miss_rate=1.0, seed=0x6219)
    _invalidate_icache_component(env)

    associated: dict | None = None
    for _ in range(_cycle_limit("TB_TWO_FETCH_MISS_ASSOC_MAX_CYCLES", 2048)):
        env.step(1)
        if not (
            _read_key(recorder, "main_s0_fire") == 1
            and _read_key(recorder, "ftq_req1_valid") == 1
        ):
            continue

        tags = _current_ftq_request_tags(recorder)
        request_line_addresses = _current_ftq_request_line_addresses(recorder)
        # #6220 keeps the aggregate transaction at MainPipe S0 until refill
        # completes, so S1 is too late to associate with a live TL request.
        # A line already in an MSHR is still a legal dependency of this exact
        # accepted FTQ pair; bind it by the S0 payload's four line addresses.
        pending_tl = list(getattr(env.icache_agent, "pending", ()))
        delayed_tl = [
            item
            for item in pending_tl
            if int(getattr(item, "ready_cycle", -1)) >= int(env.current_cycle) + 4
            and int(getattr(item, "addr")) in request_line_addresses
        ]
        if not delayed_tl:
            continue
        associated = {
            "stage": "main_s0_accept",
            "association_cycle": int(env.current_cycle),
            "tags": tags,
            "request_line_addresses": sorted(request_line_addresses),
            "tl": [
                {
                    "source": int(getattr(item, "source")),
                    "address": int(getattr(item, "addr")),
                    "ready_cycle": int(getattr(item, "ready_cycle")),
                }
                for item in delayed_tl
            ],
        }
        break
    assert associated is not None, {
        "reason": "trained dual fetch never overlapped a delayed ICache refill",
        "icache": env.icache_agent.get_stats(),
        "backend": env.backend_model.get_stats(),
        "pending": [
            {
                "source": int(getattr(item, "source")),
                "address": int(getattr(item, "addr")),
                "ready_cycle": int(getattr(item, "ready_cycle")),
            }
            for item in getattr(env.icache_agent, "pending", ())
        ],
    }

    old_tags = set(associated["tags"])
    env.backend_model.inject_redirect(
        _REDIRECT_TARGET,
        "two_fetch_delayed_miss_competition",
        delay_cycles=1,
    )

    redirect_cycle: int | None = None
    first_fire: dict | None = None
    old_ibuffer_deliveries: list[dict] = []
    old_cfvec_deliveries: list[dict] = []
    old_response_records: list[dict] = []
    expected_old_responses = {
        (int(item["source"]), int(item["address"])): int(item["ready_cycle"])
        for item in associated["tl"]
    }
    for _ in range(_cycle_limit("TB_TWO_FETCH_REDIRECT_MAX_CYCLES", 4000)):
        env.step(1)
        if _read_key(recorder, "backend_redirect") == 1 and redirect_cycle is None:
            observed_target = _read_key(recorder, "backend_redirect_target")
            assert observed_target == _REDIRECT_TARGET, {
                "reason": "wrong backend redirect target",
                "expected": _REDIRECT_TARGET,
                "observed": observed_target,
            }
            # Backend inputs are driven from the rising-edge callback and are
            # consumed by the DUT at the following edge.
            redirect_cycle = int(env.current_cycle) + 1

        if redirect_cycle is None or int(env.current_cycle) < redirect_cycle:
            continue

        ibuffer_fire = (
            _read_key(recorder, "to_ibuffer_valid") == 1
            and _read_key(recorder, "to_ibuffer_ready") == 1
        )
        if ibuffer_fire:
            entries = _ibuffer_entries(recorder)
            stale = [entry for entry in entries if entry["ftq_tag"] in old_tags]
            if stale and (
                not entries
                or int(entries[0]["foldpc"]) != fold_pc(_REDIRECT_TARGET)
            ):
                old_ibuffer_deliveries.append(
                    {"cycle": int(env.current_cycle), "entries": stale}
                )
            if first_fire is None:
                first_fire = {"cycle": int(env.current_cycle), "entries": entries}

        if first_fire is None:
            stale_cfvec = [
                entry
                for entry in _cfvec_entries(recorder)
                if entry["ftq_tag"] in old_tags
            ]
            if stale_cfvec:
                old_cfvec_deliveries.append(
                    {"cycle": int(env.current_cycle), "entries": stale_cfvec}
                )

        old_response_records = []
        for record in _icache_response_records(env):
            key = (
                int(record.get("source", -1)),
                int(record.get("address", -1)),
            )
            if key not in expected_old_responses:
                continue
            response_cycle = int(record.get("cycle", -1))
            if response_cycle >= max(
                int(redirect_cycle), int(expected_old_responses[key])
            ):
                old_response_records.append(record)
        if first_fire is not None and old_response_records:
            break

    assert redirect_cycle is not None, "queued backend redirect was never driven"
    assert old_response_records, {
        "reason": "no delayed response from the pre-redirect miss arrived after redirect",
        "redirect_cycle": redirect_cycle,
        "associated": associated,
        "responses": _icache_response_records(env),
    }
    assert not old_ibuffer_deliveries and not old_cfvec_deliveries, {
        "reason": "pre-redirect FTQ tag escaped after redirect",
        "old_tags": sorted(old_tags),
        "ibuffer": old_ibuffer_deliveries,
        "cfvec": old_cfvec_deliveries,
    }
    assert first_fire is not None and first_fire["entries"], {
        "reason": "redirect target never reached IBuffer",
        "redirect_cycle": redirect_cycle,
    }
    assert int(first_fire["entries"][0]["foldpc"]) == fold_pc(_REDIRECT_TARGET), {
        "reason": "first post-redirect IBuffer transfer did not start at target",
        "target": _REDIRECT_TARGET,
        "first_fire": first_fire,
    }
    assert recorder.key_hit("two_fetch_flush_flow", "backend_redirect_drops_inflight")
    assert not any(
        item.get("event")
        in {
            "two_fetch_redirect_old_tag_delivery",
            "two_fetch_redirect_old_tag_cfvec_delivery",
            "two_fetch_redirect_wrong_first_delivery",
        }
        for item in recorder.risk_observations
    ), recorder.risk_observations
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-812", "BIN-816")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_backend_redirect_blocks_held_icache_response(env):
    _load_and_reset(env)
    recorder = _recorder(env)
    _warm_frontend_execution(env)

    env.backend_model.set_can_accept(0)
    held_source: dict | None = None
    held_stable_cycles = 0
    required_stable_cycles = _cycle_limit("TB_IFU_HELD_STABLE_CYCLES", 3)
    for _ in range(_cycle_limit("TB_IFU_HELD_RESPONSE_MAX_CYCLES", 1024)):
        env.step(1)
        if (
            _read_cacheable_key(recorder, "req_valid") == 1
            and _read_cacheable_key(recorder, "req_ready") == 0
            and _read_cacheable_key(recorder, "s0_fire") == 0
            and _read_cacheable_key(recorder, "s0_flush") == 0
        ):
            current_source = _ifu_cacheable_request_snapshot(recorder)
            if current_source is not None and current_source == held_source:
                held_stable_cycles += 1
            else:
                held_source = current_source
                held_stable_cycles = 1 if current_source is not None else 0
            if held_stable_cycles >= required_stable_cycles:
                break
        else:
            held_source = None
            held_stable_cycles = 0
    assert held_source is not None, {
        "reason": "backend pressure did not hold an aggregate ICache response",
        "cycle": int(env.current_cycle),
        "held_stable_cycles": held_stable_cycles,
        "required_stable_cycles": required_stable_cycles,
        "icache": env.icache_agent.get_stats(),
        "backend": env.backend_model.get_stats(),
    }
    assert held_stable_cycles >= required_stable_cycles

    valid_blocks = [
        block for block in held_source["blocks"] if int(block.get("valid", 0)) == 1
    ]
    assert valid_blocks
    old_windows = {
        (
            int(block["ftqIdx_flag"]),
            int(block["ftqIdx_value"]),
            int(block["startVAddr_addr"]) << 1,
        )
        for block in valid_blocks
    }
    old_starts = {start_pc for _, _, start_pc in old_windows}
    redirect_target = next(
        _BASE + block * _BLOCK_BYTES
        for block in range(_BLOCK_COUNT)
        if _BASE + block * _BLOCK_BYTES not in old_starts
    )
    env.backend_model.inject_redirect(
        redirect_target,
        "ifu_held_response_competition",
        delay_cycles=0,
    )

    witness: dict | None = None
    phase_samples: list[dict] = []
    for _ in range(16):
        env.step(1)
        sample = {
            key: _read_cacheable_key(recorder, key)
            for key in (
                "req_valid",
                "req_ready",
                "s0_fire",
                "s0_flush",
                "backend_redirect",
                "ifu_backend_redirect",
            )
        }
        phase_samples.append({"cycle": int(env.current_cycle), **sample})
        if sample["backend_redirect"] == 1:
            assert _read_key(recorder, "backend_redirect_target") == redirect_target
        if (
            recorder.key_hit("ifu_cacheable_flush", "backend_redirect_blocks")
            and recorder.key_hit("ifu_cacheable_flush", "flush_wins_fire")
        ):
            detail = recorder.hit_detail_by_bin_id("BIN-812")
            assert detail is not None
            witness = dict(detail["evidence"][-1])
            break
    assert witness is not None, {
        "reason": "backend redirect did not suppress the held aggregate response",
        "held_source": held_source,
        "redirect_target": redirect_target,
        "cycle": int(env.current_cycle),
        "phase_samples": phase_samples,
    }
    assert witness["event"] == "ifu_s0_backend_redirect_blocks_aggregate_response"
    assert witness["source"] == held_source
    assert witness["s0_fire"] == 0
    assert witness["s0_flush"] == 1
    assert witness["pipeline_latency"] <= 3

    env.backend_model.set_can_accept(1)
    first_fire: dict | None = None
    stale_pipeline: list[dict] = []
    for _ in range(_cycle_limit("TB_IFU_REDIRECT_RECOVERY_MAX_CYCLES", 4000)):
        env.step(1)
        for stage, valid_key in (("s1", "s1_valid"), ("s2", "ifu_s2_valid")):
            stage_valid = (
                _read_cacheable_key(recorder, valid_key)
                if stage == "s1"
                else _read_key(recorder, valid_key)
            )
            if stage_valid != 1:
                continue
            for block in range(2):
                valid = _read_required(
                    recorder,
                    (f"Frontend_top.Frontend.inner_ifu.{stage}_fetchBlock_{block}_valid",),
                    label=f"{stage}.fetchBlock[{block}].valid",
                )
                if valid != 1:
                    continue
                ftq_flag = _read_required(
                    recorder,
                    (f"Frontend_top.Frontend.inner_ifu.{stage}_fetchBlock_{block}_ftqIdx_flag",),
                    label=f"{stage}.fetchBlock[{block}].ftqIdx.flag",
                )
                ftq_value = _read_required(
                    recorder,
                    (f"Frontend_top.Frontend.inner_ifu.{stage}_fetchBlock_{block}_ftqIdx_value",),
                    label=f"{stage}.fetchBlock[{block}].ftqIdx.value",
                )
                start_pc = 2 * _read_required(
                    recorder,
                    (f"Frontend_top.Frontend.inner_ifu.{stage}_fetchBlock_{block}_startVAddr_addr",),
                    label=f"{stage}.fetchBlock[{block}].startVAddr",
                )
                identity = (int(ftq_flag), int(ftq_value), int(start_pc))
                if identity in old_windows:
                    stale_pipeline.append(
                        {
                            "cycle": int(env.current_cycle),
                            "stage": stage,
                            "block": block,
                            "identity": identity,
                        }
                    )

        if (
            _read_key(recorder, "to_ibuffer_valid") == 1
            and _read_key(recorder, "to_ibuffer_ready") == 1
        ):
            entries = _ibuffer_entries(recorder)
            if first_fire is None and entries:
                first_fire = {"cycle": int(env.current_cycle), "entries": entries}
                break

    assert not stale_pipeline, {
        "reason": "held pre-redirect response survived into IFU pipeline",
        "witness": witness,
        "old_windows": sorted(old_windows),
        "stale_pipeline": stale_pipeline,
    }
    assert first_fire is not None, {
        "reason": "redirect target never reached IBuffer",
        "witness": witness,
        "redirect_target": redirect_target,
    }
    first_entry = first_fire["entries"][0]
    first_s2_pc = 2 * _read_required(
        recorder,
        (f"{_IFU_PREFIX}s2_alignedInstrPcVec_{first_entry['slot']}_addr",),
        label="first post-redirect s2 instruction PC",
    )
    assert first_s2_pc == redirect_target, {
        "reason": "first post-redirect IBuffer transfer did not start at target",
        "redirect_target": redirect_target,
        "s2_pc": first_s2_pc,
        "first_fire": first_fire,
    }
    assert int(first_entry["foldpc"]) == fold_pc(first_s2_pc)
    assert not env.monitor.get_errors()
