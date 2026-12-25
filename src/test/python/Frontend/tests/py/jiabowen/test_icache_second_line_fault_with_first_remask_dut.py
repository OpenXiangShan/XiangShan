"""Real DUT: fb0 remask clips a second-line fetch exception."""

from __future__ import annotations

import os

import pytest

from tests.py.jiabowen.test_icache_mainpipe_miss_response import (
    _DUAL_BASE,
    _NOP,
    _completed_dual_transactions,
    _load_two_fetch_loop,
    _register_mainpipe_observer,
    _require_read,
    _run_until,
)
from tests.py.support.cfvec import iter_valid_cfvec_slots, read_cfvec_exception_bits


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_IFU = "Frontend_top.Frontend.inner_ifu."
_IBUF = "Frontend_top.Frontend.inner_ibuffer."


def _read(env, stem: str) -> int:
    return _require_read(env, (stem, stem.removeprefix("Frontend_top.")))


def _register_observer(env):
    handshakes = []
    output_errors = []

    def observe(cycle, active_env):
        first_exception = _read(env, _IBUF + "firstException_valid")
        bad_slots = []
        for slot in iter_valid_cfvec_slots(env.backend_cfvec_if):
            bits = read_cfvec_exception_bits(env.backend_cfvec_if, slot)
            if bits:
                bad_slots.append((slot, list(bits)))
        if first_exception or bad_slots:
            output_errors.append(dict(
                cycle=int(cycle), first_exception=int(first_exception), slots=bad_slots,
            ))
        if not _read(env, _IFU + "io_toIBuffer_valid"):
            return
        if not _read(env, _IFU + "io_toIBuffer_ready"):
            return
        blocks = [
            dict(
                valid=_read(env, _IFU + f"s2_fetchBlock_{i}_valid"),
                start=_read(env, _IFU + f"s2_fetchBlock_{i}_startVAddr_addr") << 1,
            )
            for i in range(2)
        ]
        if not all(block["valid"] for block in blocks):
            return
        handshakes.append(dict(
            cycle=int(cycle),
            blocks=blocks,
            meta=[_read(env, _IFU + f"s2_icacheMeta_{i}_exception_value") for i in range(2)],
            fixed=_read(env, _IFU + "s2_fixedInstrValid"),
            valid=_read(env, _IFU + "io_toIBuffer_bits_valid"),
            enq=_read(env, _IFU + "io_toIBuffer_bits_enqEnable"),
            exception_type=_read(env, _IFU + "io_toIBuffer_bits_exceptionType_value"),
            exception_mask=_read(env, _IFU + "io_toIBuffer_bits_exceptionMask"),
            first_exception=int(first_exception),
            output_errors=list(bad_slots),
            fault_slot_valid=_read(env, _IFU + "s2_alignedInstrVec_15_valid"),
            fault_slot_taken=_read(env, _IFU + "s2_alignedInstrVec_15_isPredTaken"),
            remask_fault=_read(env, _IFU + "predChecker.remaskFault_15"),
        ))

    env.register_pre_drive_cycle_observer(observe)
    return handshakes, output_errors


@pytest.mark.funcov_tps("DLV-IB-FLOW-026")
@pytest.mark.funcov_bins("BIN-521", "BIN-524")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_second_line_fault_is_clipped_by_first_owner_remask(env):
    samples = _register_mainpipe_observer(env)
    handshakes, output_errors = _register_observer(env)
    _load_two_fetch_loop(env, _DUAL_BASE)
    env.icache_agent.configure(
        hit_latency=8,
        miss_latency=8,
        miss_rate=1.0,
        seed=0x2525,
    )
    env.initialize(reset_vector=_DUAL_BASE, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(_DUAL_BASE)

    assert _run_until(
        env,
        lambda: any(
            item["pattern"] == "hit_hit"
            and (item["req0_addr"] & ~0x3F) != (item["req1_addr"] & ~0x3F)
            for item in _completed_dual_transactions(samples)
        ),
        max_cycles=2_000,
    ), {"reason": "no cross-line hit_hit dual transaction was trained"}
    resident = next(
        item
        for item in reversed(_completed_dual_transactions(samples))
        if item["pattern"] == "hit_hit"
        and (item["req0_addr"] & ~0x3F) != (item["req1_addr"] & ~0x3F)
    )
    req_addrs = (int(resident["req0_addr"]), int(resident["req1_addr"]))
    assert (req_addrs[0] & ~0x3F) != (req_addrs[1] & ~0x3F)
    branch_pc = req_addrs[0] + 30
    assert env.memory.read_u16(branch_pc) in (0xA009, 0xB709), hex(env.memory.read_u16(branch_pc))

    fault_line = req_addrs[1] & ~0x3F
    split = len(samples)
    env.icache_agent.inject_response_fault_at(fault_line, corrupt=1)
    with env.component_fence_i(reason="ib026_first_remask_second_line_fault"):
        env.step(1)
        # Change memory after the fence edge has flushed the cache and before
        # the first post-fence refill.  The monitor therefore sees the old C.J
        # before the fence and the new non-CFI after it.
        env.memory.write_u16(branch_pc, 0x0001)
        # The raw component fence has no architectural redirect, so old-path
        # instructions may still be in flight while memory now holds the new
        # non-CFI.  Clear that stale golden cursor; the target handshake and
        # output-exception checks below use the physical DUT signals.
        env.monitor.clear()
        env.monitor.notify_redirect(
            req_addrs[0], reason="ib026_self_modifying_code", grace_cycles=16,
        )

    assert _run_until(
        env,
        lambda: any(
            int(record["address"]) == fault_line and int(record["corrupt"]) == 1
            for record in env.icache_agent.get_stats().get("response_records", [])
        ),
        max_cycles=4_000,
    ), {"reason": "faulted second line never returned", "fault_line": hex(fault_line)}
    assert _run_until(
        env,
        lambda: any(
            item["pattern"] == "hit_miss" and item["registered_exact"]
            for item in _completed_dual_transactions(samples[split:])
        ),
        max_cycles=4_000,
    ), {"reason": "post-fence hit_miss dual transaction was not observed"}

    def is_target(item):
        return (
            item["blocks"][0]["start"] == req_addrs[0]
            and item["blocks"][1]["start"] == req_addrs[1]
            and item["meta"] == [0, 5]
            and item["exception_type"] == 5
            and item["exception_mask"] != 0
            and item["enq"] != 0
            and (item["exception_mask"] & item["enq"]) == 0
            and item["fixed"] == item["enq"]
            and item["first_exception"] == 0
            and (item["valid"] & item["exception_mask"]) == item["exception_mask"]
            and item["fault_slot_valid"] == 1
            and item["fault_slot_taken"] == 1
            and item["remask_fault"] == 1
        )

    assert _run_until(
        env,
        lambda: any(is_target(item) for item in handshakes),
        max_cycles=4_000,
    ), {
        "reason": "faulted second line did not reach a real dual IBuffer handshake",
        "req_addrs": [hex(addr) for addr in req_addrs],
        "handshakes": handshakes[-16:],
    }
    target = next(item for item in handshakes if is_target(item))
    assert target is not None, {
        "reason": "no real dual handshake closed fb0 remask with a disjoint fb1 exception mask",
        "req_addrs": [hex(addr) for addr in req_addrs],
        "handshakes": handshakes[-16:],
        "output_errors": output_errors[-8:],
    }
    assert not [item for item in output_errors if item["cycle"] > target["cycle"]], output_errors
    env.step(128)
    assert not [item for item in output_errors if item["cycle"] > target["cycle"]], output_errors
    assert not env.monitor.get_errors()
    assert not env.get_errors()
