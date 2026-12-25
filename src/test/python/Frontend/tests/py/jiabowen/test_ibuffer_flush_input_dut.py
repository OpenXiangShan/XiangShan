"""Real DUT checks for IBuffer flush coinciding with IFU input."""

from __future__ import annotations

import os

import pytest

from env.core.transactions import ProgramImage
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from tests.py.icache.directed_dut.support import make_program_init_config
from tests.py.support.dut_support import read_dut_signal


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_BASE = 0x8000_0000
_ILLEGAL = _BASE + 0x1000
_TARGET = _BASE + 0x2000
_NOP = 0x0000_0013


def _program() -> bytes:
    payload = bytearray((_NOP).to_bytes(4, "little") * (3 * 4096 // 4))
    # Eight clean RVI slots keep the first illegal RVC queued behind them.
    offset = _ILLEGAL - _BASE
    payload[offset:offset + 32] = b"\x01\x00" * 8 + b"\x00\x00" * 64
    return bytes(payload)


_DEPTH = 48
_PTR_SPACE = 2 * _DEPTH


def _ptr_mod96(flag, value, *, depth=_DEPTH):
    return int(flag) * depth + int(value)


def _ptr_add(flag, value, delta, *, depth=_DEPTH):
    total = _ptr_mod96(flag, value, depth=depth) + int(delta)
    return (total // depth) & 1, total % depth


def _ptr_distance(start, end, *, depth=_DEPTH):
    return (
        _ptr_mod96(end[0], end[1], depth=depth)
        - _ptr_mod96(start[0], start[1], depth=depth)
    ) % (2 * depth)


def derive_expected_first_exception(offer, *, depth=_DEPTH):
    if int(offer.get("valid", 0)) != 1 or int(offer.get("ready", 0)) != 1:
        return None
    if int(offer.get("in_exception_type", 0)) != 4:
        return None
    active = int(offer.get("in_enq_enable", 0)) & int(offer.get("in_valid_vec", 0))
    illegal_mask = int(offer.get("in_exception_mask", 0)) & active
    if illegal_mask == 0:
        return None
    # IFU lanes may have leading bank-alignment holes. Only active lanes allocate entries.
    first_illegal = illegal_mask & -illegal_mask
    illegal_offset = (active & (first_illegal - 1)).bit_count()
    return _ptr_add(offer["enq_flag"], offer["enq"], illegal_offset, depth=depth)


def validate_first_exception_window(
    records,
    *,
    expected_ptr,
    start_cycle,
    stop_cycle,
    depth=_DEPTH,
):
    expected = _ptr_mod96(expected_ptr[0], expected_ptr[1], depth=depth)
    failures = []
    seen = set()
    for row in records:
        cycle = int(row.get("cycle", -1))
        if cycle < int(start_cycle) or cycle > int(stop_cycle):
            continue
        seen.add(cycle)
        if int(row.get("phase", 2)) != 2:
            failures.append({"cycle": cycle, "reason": "wrong_phase", "actual": row.get("phase")})
            continue
        if int(row.get("first_exception", 0)) != 1:
            failures.append({"cycle": cycle, "reason": "first_exception_invalid"})
            continue
        if int(row.get("first_exception_type", -1)) != 4:
            failures.append({"cycle": cycle, "reason": "first_exception_type", "actual": row.get("first_exception_type")})
            continue
        actual = _ptr_mod96(
            row.get("first_exception_idx_flag", 0),
            row.get("first_exception_idx_value", 0),
            depth=depth,
        )
        if actual != expected:
            failures.append({"cycle": cycle, "reason": "first_exception_identity", "expected": expected, "actual": actual})
            continue
        deq = _ptr_mod96(row.get("deq_flag", 0), row.get("deq", 0), depth=depth)
        enq = _ptr_mod96(row.get("enq_flag", 0), row.get("enq", 0), depth=depth)
        queued = int(row.get("queued", 0))
        queue_distance = (enq - deq) % (2 * depth)
        if queued <= 0 or queued > depth or queued != queue_distance:
            failures.append({
                "cycle": cycle,
                "reason": "queue_distance",
                "queued": queued,
                "enq_minus_deq_mod96": queue_distance,
            })
            continue
        if (actual - deq) % (2 * depth) >= queued:
            failures.append({
                "cycle": cycle,
                "reason": "first_exception_outside_queue",
                "actual": actual,
                "deq": deq,
                "queued": queued,
            })
    missing = [c for c in range(int(start_cycle), int(stop_cycle) + 1) if c not in seen]
    return {
        "ok": not failures and not missing,
        "start_cycle": int(start_cycle),
        "stop_cycle": int(stop_cycle),
        "expected_ptr": [int(expected_ptr[0]), int(expected_ptr[1])],
        "checked_cycles": len(seen),
        "failures": failures,
        "missing_cycles": missing,
    }


def validate_redirect_sequence(
    records,
    *,
    phase,
    want_ready,
    expected_ptr=None,
    first_exception_start_cycle=None,
    depth=_DEPTH,
):
    rows = list(records)
    found = None
    for index in range(len(rows) - 2):
        row = rows[index]
        next_row = rows[index + 1]
        if int(row.get("phase", -1)) != int(phase) or int(next_row.get("phase", -1)) != int(phase):
            continue
        if int(row.get("raw_redirect", 0)) != 1 or int(row.get("flush", 0)) != 0:
            continue
        if int(row.get("valid", 0)) != 1 or int(row.get("ready", 0)) != int(want_ready):
            continue
        if (int(row.get("in_valid_vec", 0)) & int(row.get("in_enq_enable", 0))) == 0:
            continue
        if int(next_row.get("flush", 0)) == 1:
            found = index
            break
    if found is None:
        return {"ok": False, "failures": [{"reason": "R_NOT_FOUND"}]}
    row, next_row, after = rows[found], rows[found + 1], rows[found + 2]
    failures = []
    if int(next_row.get("s2_flush", 0)) != 1:
        failures.append({"reason": "R_PLUS_1_S2_FLUSH", "cycle": int(next_row.get("cycle", -1))})
    if int(next_row.get("valid", 0)) != 0:
        failures.append({"reason": "R_PLUS_1_VALID_NOT_CLEAR", "cycle": int(next_row.get("cycle", -1))})
    if int(after.get("queued", 0)) != 0 or int(after.get("enq", 0)) != 0 or int(after.get("deq", 0)) != 0:
        failures.append({"reason": "R_PLUS_2_POINTERS", "cycle": int(after.get("cycle", -1)), "row": after})
    if int(after.get("enq_flag", 0)) != 0 or int(after.get("deq_flag", 0)) != 0:
        failures.append({"reason": "R_PLUS_2_FLAGS", "cycle": int(after.get("cycle", -1)), "row": after})
    if int(after.get("first_exception", 0)) != 0:
        failures.append({"reason": "R_PLUS_2_FIRST_EXCEPTION_NOT_CLEAR", "cycle": int(after.get("cycle", -1)), "row": after})
    if any(int(value) != 0 for value in after.get("output_valid", [])):
        failures.append({"reason": "R_PLUS_2_OUTPUT_VALID", "cycle": int(after.get("cycle", -1)), "row": after})
    window = None
    if expected_ptr is not None or first_exception_start_cycle is not None:
        if expected_ptr is None or first_exception_start_cycle is None:
            failures.append({"reason": "FIRST_EXCEPTION_BINDING_INCOMPLETE"})
        else:
            window = validate_first_exception_window(
                rows,
                expected_ptr=expected_ptr,
                start_cycle=int(first_exception_start_cycle),
                stop_cycle=int(next_row.get("cycle", -1)),
                depth=depth,
            )
            if not window["ok"]:
                failures.append({"reason": "FIRST_EXCEPTION_WINDOW", "detail": window})
    return {
        "ok": not failures,
        "r_cycle": int(row.get("cycle", -1)),
        "r_plus_1_cycle": int(next_row.get("cycle", -1)),
        "r_plus_2_cycle": int(after.get("cycle", -1)),
        "failures": failures,
        "first_exception_window": window,
    }


def _run_flush_input_scenario(env):
    initialize_frontend(env, make_program_init_config(
        env.config,
        reset_vector=_BASE,
        images=(ProgramImage(_program(), _BASE),),
        icache_parameters={"hit_latency": 1, "miss_latency": 8, "miss_rate": 1.0, "seed": 0x18},
    ))

    def ib(name):
        return read_dut_signal(env, "inner_ibuffer." + name, required=True)

    def ib_wide(name):
        return read_dut_signal(env, "inner_ibuffer." + name, required=True, wide=True)

    def sample(phase, cycle):
        return dict(
            phase=phase,
            cycle=int(cycle),
            raw_redirect=read_dut_signal(env, "Frontend_top.io_backend_toFtq_redirect_valid", required=True),
            s2_flush=read_dut_signal(env, "inner_ifu.s2_flush", required=True),
            flush=ib("io_flush"),
            valid=ib("io_in_valid"),
            ready=ib("io_in_ready"),
            queued=ib("numValid"),
            enq=ib("enqPtrDup_0_value"),
            enq_flag=ib("enqPtrDup_0_flag"),
            deq=ib("deqPtrVec_0_value"),
            deq_flag=ib("deqPtrVec_0_flag"),
            in_valid_vec=ib_wide("io_in_bits_valid"),
            in_enq_enable=ib_wide("io_in_bits_enqEnable"),
            in_exception_mask=ib_wide("io_in_bits_exceptionMask"),
            in_exception_type=ib("io_in_bits_exceptionType_value"),
            first_exception=ib("firstException_valid"),
            first_exception_type=ib("firstException_bits_exceptionType_value"),
            first_exception_idx_flag=ib("firstExceptionIdx_flag"),
            first_exception_idx_value=ib("firstExceptionIdx_value"),
            output_valid=[
                read_dut_signal(env, f"io_backend_cfVec_{i}_valid", required=True)
                for i in range(8)
            ],
        )

    records = []

    def observe(cycle, _env):
        phase = getattr(env, "_w4_flush_phase", 0)
        records.append(sample(phase, cycle))

    env.register_cycle_observer(observe)

    def wait_for(predicate, *, limit=3000, reason):
        for _ in range(limit):
            env.step(1)
            if predicate():
                return
        raise AssertionError({"reason": reason, "tail": records[-20:]})

    def wait_for_value(predicate, *, limit=3000, reason):
        for _ in range(limit):
            value = predicate()
            if value is not None:
                return value
            env.step(1)
        raise AssertionError({"reason": reason, "tail": records[-20:]})

    def phase2_first_exception_match():
        for offer_index, offer in enumerate(records):
            if offer["phase"] != 2 or offer["flush"]:
                continue
            expected = derive_expected_first_exception(offer)
            if expected is None:
                continue
            illegal_offset = _ptr_distance((offer["enq_flag"], offer["enq"]), expected)
            for first in records[offer_index:]:
                if first["phase"] != 2 or first["flush"] or first["first_exception"] != 1:
                    continue
                actual = (
                    int(first["first_exception_idx_flag"]),
                    int(first["first_exception_idx_value"]),
                )
                if (
                    int(first["first_exception_type"]) != 4
                    or actual != expected
                    or int(first["queued"]) <= 0
                ):
                    return {
                        "ok": False,
                        "offer": offer,
                        "first": first,
                        "illegal_offset": illegal_offset,
                        "expected": list(expected),
                        "actual": list(actual),
                    }
                deq_ptr = (first["deq_flag"], first["deq"])
                enq_ptr = (first["enq_flag"], first["enq"])
                queued_span = _ptr_distance(deq_ptr, enq_ptr)
                idx_offset = _ptr_distance(deq_ptr, actual)
                if queued_span <= 0 or idx_offset >= queued_span:
                    return {
                        "ok": False,
                        "offer": offer,
                        "first": first,
                        "reason": "firstExceptionIdx outside queued range",
                        "queued_span": queued_span,
                        "idx_offset": idx_offset,
                    }
                return {
                    "ok": True,
                    "offer_cycle": offer["cycle"],
                    "first_cycle": first["cycle"],
                    "illegal_offset": illegal_offset,
                    "expected": list(expected),
                    "actual": list(actual),
                    "queued_span": queued_span,
                    "idx_offset": idx_offset,
                }
        return None

    def redirect_and_check(
        *,
        phase,
        want_ready,
        target,
        inject=True,
        expected_ptr=None,
        first_exception_start_cycle=None,
    ):
        before = len(records)
        if inject:
            env.backend_model.inject_redirect(
                target, f"ib018-flush-input-phase{phase}", delay_cycles=0,
            )

        def find_r():
            for index in range(before, len(records) - 1):
                row = records[index]
                next_row = records[index + 1]
                if row["phase"] != phase or next_row["phase"] != phase:
                    continue
                if row["raw_redirect"] != 1 or row["flush"] != 0:
                    continue
                if row["valid"] != 1 or row["ready"] != want_ready:
                    continue
                if (int(row["in_valid_vec"]) & int(row["in_enq_enable"])) == 0:
                    continue
                if next_row["flush"] == 1:
                    return index
            return None

        r_index = wait_for_value(
            find_r,
            limit=128,
            reason="raw backend redirect valid offer with R+1 flush was not observed",
        )
        env.step(1)
        sequence = validate_redirect_sequence(
            records,
            phase=phase,
            want_ready=want_ready,
            expected_ptr=expected_ptr,
            first_exception_start_cycle=first_exception_start_cycle,
        )
        assert sequence["ok"], sequence
        env.backend_model.set_can_accept(1)
        start = len(env.monitor.observations)
        wait_for(
            lambda: any(item.cycle > 0 and item.pc == target
                        for item in env.monitor.observations[start:]),
            limit=4000, reason="redirect target was not delivered",
        )
        for _ in range(16):
            env.step(1)
        return sequence

    def redirect_to(target, reason):
        env.backend_model.inject_redirect(target, reason, delay_cycles=0)
        start = len(env.monitor.observations)
        wait_for(
            lambda: any(item.pc == target for item in env.monitor.observations[start:]),
            limit=4000, reason="redirect target was not delivered",
        )
        for _ in range(16):
            env.step(1)

    # Phase A: ordinary NOP stream with ready=1.  This isolates flush priority
    # from the later exception-ownership check.
    env._w4_flush_phase = 1
    env.backend_model.set_can_accept(1)
    wait_for(lambda: ib("io_in_valid") == 1 and ib("io_in_ready") == 1,
             reason="no ready=1 input offer")
    redirect_and_check(phase=1, want_ready=1, target=_TARGET)

    # Enter the illegal region with backend acceptance restored, then hold
    # backpressure until firstException is pending and ready=0.
    env._w4_flush_phase = 2
    env.backend_model.set_can_accept(0)
    redirect_to(_ILLEGAL, "ib018-enter-illegal-region")
    phase2_match = wait_for_value(
        phase2_first_exception_match,
        reason="illegal RVC did not create a type-4 firstException at derived queue position",
    )
    assert phase2_match["ok"], phase2_match
    wait_for(lambda: ib("io_in_valid") == 1 and ib("io_in_ready") == 0,
             reason="queue did not apply upstream backpressure")
    phase2_redirect = redirect_and_check(
        phase=2,
        want_ready=0,
        target=_TARGET,
        expected_ptr=tuple(phase2_match["expected"]),
        first_exception_start_cycle=int(phase2_match["first_cycle"]),
    )
    assert phase2_redirect["ok"], phase2_redirect

    assert not env.monitor.get_errors(), env.monitor.get_errors()[-8:]
    assert not env.get_errors(), env.get_errors()[-8:]


@pytest.mark.funcov_tps("DLV-IB-FLOW-018")
@pytest.mark.skipif(not _RUN_DUT, reason="requires real Frontend DUT")
@pytest.mark.parametrize("frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True)
def test_ibuffer_flush_input_dut_entry(frontend_init_config, env):
    _run_flush_input_scenario(env)
