from __future__ import annotations

import os
from collections import deque
from types import SimpleNamespace
from typing import Callable, Sequence

import pytest

from env.agents.icache_agent import ICacheAgent
from env.model import MemoryModel
from env.funcov.py.ifu.cacheable_pipeline_funcov import _native_signal_names
from env.funcov.py.icache.signal_contract import MISS_RESPONSE_ERROR_PATHS
from env.monitors.frontend_monitor import FrontendMonitor
from env.runtime.pylib import frontend_offset_path
from env.support.pc_utils import fold_pc


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_BASE = 0x8004_0000
_REDIRECT_BASE = 0x8005_0000
_DUAL_BASE = 0x8006_0000
_NOP = 0x0000_0013
def _aliases(name: str) -> tuple[str, str]:
    return (name, f"TOP.{name}")


_SIGNALS = {
    "last_fire": _aliases("Frontend_top.Frontend.inner_icache.missUnit.lastFire"),
    "last_fire_next": _aliases("Frontend_top.Frontend.inner_icache.missUnit.lastFireNext"),
    "miss_resp_valid": _aliases("Frontend_top.Frontend.inner_icache.mainPipe.io_missResp_valid"),
    "miss_resp_corrupt": MISS_RESPONSE_ERROR_PATHS["corrupt"],
    "miss_resp_denied": MISS_RESPONSE_ERROR_PATHS["denied"],
    "miss_resp_source": _aliases("Frontend_top.Frontend.inner_icache.missUnit.idNext"),
    "miss_resp_block_addr": _aliases(
        "Frontend_top.Frontend.inner_icache.missUnit.mshrInfo_blkPAddr"
    ) + ("missUnit.io_resp_bits_blkPAddr", "mainPipe.io_missResp_bits_blkPAddr"),
    "s1_valid": _aliases("Frontend_top.Frontend.inner_icache.mainPipe.s1_valid"),
    "s1_req1_valid": _aliases("Frontend_top.Frontend.inner_icache.mainPipe.s1_req_1_valid"),
    "s1_req0_addr": _aliases(
        "Frontend_top.Frontend.inner_icache.mainPipe.s1_req_0_vAddr_0_addr"
    ),
    "s1_req1_addr": _aliases(
        "Frontend_top.Frontend.inner_icache.mainPipe.s1_req_1_vAddr_0_addr"
    ),
    "s1_ftq0_flag": _aliases(
        "Frontend_top.Frontend.inner_icache.mainPipe.s1_req_0_ftqIdx_flag"
    ),
    "s1_ftq0_value": _aliases(
        "Frontend_top.Frontend.inner_icache.mainPipe.s1_req_0_ftqIdx_value"
    ),
    "s1_ftq1_flag": _aliases(
        "Frontend_top.Frontend.inner_icache.mainPipe.s1_req_1_ftqIdx_flag"
    ),
    "s1_ftq1_value": _aliases(
        "Frontend_top.Frontend.inner_icache.mainPipe.s1_req_1_ftqIdx_value"
    ),
    "s1_exception": _aliases(
        "Frontend_top.Frontend.inner_icache.mainPipe.s1_exception_0_value"
    ),
    "s1_mmio": _aliases("Frontend_top.Frontend.inner_icache.mainPipe.s1_isMmio"),
    "backend_redirect": _aliases(
        "Frontend_top.Frontend.inner_ftq.backendRedirect_valid"
    ),
    "s1_fire": _aliases("Frontend_top.Frontend.inner_icache.mainPipe.s1_fire"),
    "s1_flush": _aliases("Frontend_top.Frontend.inner_icache.mainPipe.s1_flush"),
    "to_ifu_valid": (
        "Frontend_top.Frontend.inner_icache.mainPipe.io_toIfu_req_valid",
        "inner_icache.io_toIfu_req_valid",
    ),
    "to_ifu_exception": _aliases(
        "Frontend_top.Frontend._inner_icache_io_toIfu_req_bits_info_0_icacheMeta_exception_value"
    ),
}

_BIN906_SIGNALS = {
    "s1_valid": _aliases("Frontend_top.Frontend.inner_ifu.s1_valid"),
    "s1_ready": _aliases("Frontend_top.Frontend.inner_ifu.__Vtogcov__s1_ready"),
    "s1_fire": _aliases("Frontend_top.Frontend.inner_ifu.__Vtogcov__s1_fire"),
    "s1_flush": _aliases("Frontend_top.Frontend.inner_ifu.__Vtogcov__s1_flush"),
    "s1_use_uncache": _aliases(
        "Frontend_top.Frontend.inner_ifu.s1_useUncacheFetch"
    ),
    "s1_pmp_mmio": _aliases(
        "Frontend_top.Frontend.inner_ifu.s1_icacheMetaIn_0_pmpMmio"
    ),
    "s1_pbmt": _aliases(
        "Frontend_top.Frontend.inner_ifu.s1_icacheMetaIn_0_itlbPbmt"
    ),
    "s1_input_exception": _aliases(
        "Frontend_top.Frontend.inner_ifu.s1_icacheMetaIn_0_exception_value"
    ),
    "s1_merged_exception": _aliases(
        "Frontend_top.Frontend.inner_ifu.s1_icacheMeta_0_exception_value"
    ),
    "s1_ftq_flag": _aliases(
        "Frontend_top.Frontend.inner_ifu.s1_fetchBlock_0_ftqIdx_flag"
    ),
    "s1_ftq_value": _aliases(
        "Frontend_top.Frontend.inner_ifu.s1_fetchBlock_0_ftqIdx_value"
    ),
    "s1_spec_instr_count": _aliases(
        "Frontend_top.Frontend.inner_ifu.s1_specInstrCount"
    ),
    "s1_instr_count": _aliases("Frontend_top.Frontend.inner_ifu.s1_instrCount"),
    "s1_total_range": _aliases("Frontend_top.Frontend.inner_ifu.s1_totalRange"),
    "s1_later_data": _aliases(
        "Frontend_top.Frontend.inner_ifu.s1_baseInstrData_1"
    ),
    "s2_valid": _aliases("Frontend_top.Frontend.inner_ifu.s2_valid_valid"),
    "s2_exception": _aliases(
        "Frontend_top.Frontend.inner_ifu.s2_icacheMeta_0_exception_value"
    ),
    "s2_ftq_flag": _aliases(
        "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_flag"
    ),
    "s2_ftq_value": _aliases(
        "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_value"
    ),
    "s2_instr_count": _aliases("Frontend_top.Frontend.inner_ifu.s2_instrCount"),
    "to_ibuffer_valid": _aliases(
        "Frontend_top.Frontend._inner_ifu_io_toIBuffer_valid"
    ) + _aliases("Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_valid"),
    "to_ibuffer_ready": _aliases(
        "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_ready"
    ),
    "to_ibuffer_exception": _aliases(
        "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_bits_exceptionType_value"
    ),
    # The native packed UInt retains all 36 lanes, including lane 35.
    "exception_mask": _aliases(
        "Frontend_top.Frontend._inner_ifu_io_toIBuffer_bits_exceptionMask"
    ) + _aliases(
        "Frontend_top.Frontend.inner_ifu.io_toIBuffer_bits_exceptionMask"
    ) + ("inner_ifu.io_toIBuffer_bits_exceptionMask",),
    "to_ibuffer_enq": _aliases(
        "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_bits_enqEnable"
    ),
    "to_ibuffer_valid_mask": _aliases(
        "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_bits_valid"
    ),
    "wb_redirect_valid": _aliases(
        "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toFtq_wbRedirect_valid"
    ),
}

for _index in range(4):
    _SIGNALS[f"should_fetch_{_index}"] = _aliases(
        f"Frontend_top.Frontend.inner_icache.mainPipe.s1_shouldFetch_{_index}"
    )
    _SIGNALS[f"mshr_valid_{_index}"] = _aliases(
        "Frontend_top.Frontend.inner_icache.mainPipe."
        f"s1_mshrValid_{_index // 2}_{_index % 2}"
    )
    _SIGNALS[f"mshr_valid_reg_{_index}"] = _aliases(
        "Frontend_top.Frontend.inner_icache.mainPipe."
        f"s1_mshrValidReg_{_index // 2}_{_index % 2}"
    )


def _try_read(env, names: Sequence[str]) -> int | None:
    # Toggle-coverage history is not the current value of a DUT signal.
    for name in _native_signal_names(names):
        try:
            signal = getattr(env.dut, str(name), None)
            if signal is None:
                getter = getattr(env.dut, "GetInternalSignal", None)
                signal = getter(str(name)) if callable(getter) else None
            value = None if signal is None else getattr(signal, "value", None)
            if value is not None:
                return int(value)
        except Exception:
            continue
    return None


def _require_read(env, names: Sequence[str]) -> int:
    value = _try_read(env, names)
    assert value is not None, {"missing_internal_signals": list(names)}
    return int(value)


def _sample_mainpipe(env, cycle: int) -> dict:
    return {
        "cycle": int(cycle),
        **{name: _require_read(env, aliases) for name, aliases in _SIGNALS.items()},
    }


def _register_mainpipe_observer(env) -> list[dict]:
    samples: list[dict] = []

    def observe(cycle, active_env) -> None:
        samples.append(_sample_mainpipe(active_env, cycle))

    env.register_cycle_observer(observe)
    return samples


_REFILL_MISS = "Frontend_top.Frontend.inner_icache.missUnit."
_REFILL_PHASE_PROBES = {
    "beat_count": _REFILL_MISS + "readBeatCnt",
    "captured_source": _REFILL_MISS + "idNext",
    "last_fire_next": _REFILL_MISS + "lastFireNext",
    **{f"data_{beat}": _REFILL_MISS + f"respDataReg_{beat}" for beat in range(2)},
}
_REFILL_OWNER_FIELDS = ("valid", "issue", "blkPAddr")


class _RefillCapture:
    """Bind two consumed D beats to one issued MSHR and one response edge."""

    def __init__(self):
        self.pending = None
        self.generation = 0

    def accept(self, drive, capture):
        expected_beat = 0 if self.pending is None else 1
        assert capture["beat"] == drive["beat_idx"] == expected_beat, (drive, capture)
        assert capture["last_fire_next"] == expected_beat, (drive, capture)
        assert drive["source"] == capture["source"], (drive, capture)
        assert capture["valid"] == capture["issue"] == 1, capture
        assert drive["address"] == capture["blkPAddr"] << 6, (drive, capture)
        assert drive["data"] == capture["data"], (drive, capture)
        owner = (capture["source"], capture["blkPAddr"])
        if expected_beat == 0:
            self.generation += 1
            self.pending = (owner, drive["cycle"], capture["cycle"])
            return None
        first_owner, first_drive, first_capture = self.pending
        assert owner == first_owner and first_capture < capture["cycle"], (self.pending, capture)
        assert first_drive < drive["cycle"], (self.pending, drive)
        self.pending = None
        return {
            "generation": self.generation,
            "source": owner[0],
            "block": owner[1],
            "drive_cycles": (first_drive, drive["cycle"]),
            "capture_cycles": (first_capture, capture["cycle"]),
        }


def _completed_response(sample, completion, address):
    if completion is None or sample["miss_resp_valid"] == 0:
        return False
    assert sample["miss_resp_valid"] == sample["last_fire_next"] == 1, sample
    assert sample["cycle"] == completion["capture_cycles"][-1], (sample, completion)
    assert (sample["miss_resp_source"], sample["miss_resp_block_addr"]) == (
        completion["source"], completion["block"],
    ), (sample, completion)
    return completion["block"] == address >> 6


def _observe_refill(env, *, extra_probes=None):
    samples = []
    drives = deque()
    capture = _RefillCapture()
    previous_count = 0
    record_index = len(env.icache_agent.response_records)
    completion = None

    def after_edge_before_drive(cycle, active):
        nonlocal previous_count, record_index, completion
        completion = None
        if active.clock_reset.reset.value:
            previous_count = 0
            drives.clear()
            capture.pending = None
            record_index = len(active.icache_agent.response_records)
            return
        # A change of MissUnit's beat counter proves grantDataFire was consumed
        # by this rising edge. The raw input seen during a callback can already
        # belong to another phase. The final capture also sets lastFireNext.
        count = _require_read(active, (_REFILL_PHASE_PROBES["beat_count"],))
        last = _require_read(active, (_REFILL_PHASE_PROBES["last_fire_next"],))
        assert count in (0, 1) and last == int(previous_count == 1 and count == 0)
        if count != previous_count:
            assert drives, {"cycle": cycle, "reason": "D capture without a recorded drive"}
            source = _require_read(active, (_REFILL_PHASE_PROBES["captured_source"],))
            owner_prefix = _REFILL_MISS + f"allMshr_{source}."
            completion = capture.accept(drives.popleft(), {
                "cycle": int(cycle), "source": source, "beat": previous_count,
                "last_fire_next": last,
                "data": _require_read(active, (_REFILL_PHASE_PROBES[f"data_{previous_count}"],)),
                **{field: _require_read(active, (owner_prefix + field,)) for field in _REFILL_OWNER_FIELDS},
            })
        previous_count = count

    def after_drive(cycle, active):
        nonlocal record_index
        records = active.icache_agent.response_records
        if record_index < len(records):
            assert record_index + 1 == len(records)
            record = records[record_index]
            interface = active.icache_if
            assert record["cycle"] == cycle
            assert int(interface.d_valid.value) == int(interface.d_bits_opcode.value) == 1
            assert tuple(int(getattr(interface, f"d_bits_{field}").value)
                         for field in ("source", "corrupt", "denied")) == (
                record["source"], record["corrupt"], record["denied"],
            )
            drives.append({**record, "data": int(interface.d_bits_data.value)})
            record_index += 1
        sample = _sample_mainpipe(active, cycle)
        if extra_probes:
            for name, path in extra_probes.items():
                sample[name] = _require_read(active, (path,))
        if not active.clock_reset.reset.value:
            assert not sample["miss_resp_valid"] or completion is not None, sample
            if completion is not None:
                active.logger.info("refill phases: completion=%s registered=%s", completion, {
                    key: sample[key] for key in (
                        "cycle", "last_fire_next", "miss_resp_valid", "miss_resp_source",
                        "miss_resp_block_addr", "miss_resp_corrupt", "miss_resp_denied",
                    )
                })
        samples.append({**sample, "refill_completion": completion})

    env.register_pre_drive_cycle_observer(after_edge_before_drive)
    env.register_cycle_observer(after_drive)
    return samples


def _sample_bin906_pipeline(env) -> dict:
    sample = {
        name: _require_read(env, aliases) for name, aliases in _BIN906_SIGNALS.items()
    }
    sample["cycle"] = int(env.current_cycle)
    sample["s1_req_uncache"] = int(
        sample["s1_valid"] == 1
        and (sample["s1_pmp_mmio"] == 1 or sample["s1_pbmt"] in {1, 2})
    )
    instr_end_mask = sum(
        _require_read(
            env,
            _aliases(f"Frontend_top.Frontend.inner_ifu.s1_instrEndMask_{index}"),
        )
        << index
        for index in range(32)
    )
    sample["s1_raw_candidate_count"] = (
        int(instr_end_mask) & int(sample["s1_total_range"])
    ).bit_count()
    return sample


def _bin906_slot_signals(slot: int) -> dict[str, tuple[str, ...]]:
    prefix = "Frontend_top.Frontend"
    return {
        "instr": _aliases(f"{prefix}._inner_ifu_io_toIBuffer_bits_instrs_{slot}")
        + _aliases(f"{prefix}.inner_ifu.__Vtogcov__io_toIBuffer_bits_instrs_{slot}"),
        "foldpc": _aliases(
            f"{prefix}.inner_ifu.__Vtogcov__io_toIBuffer_bits_foldpc_{slot}"
        ),
        "ftq_flag": _aliases(f"{prefix}._inner_ifu_io_toIBuffer_bits_ftqPtr_{slot}_flag"),
        "ftq_value": _aliases(f"{prefix}._inner_ifu_io_toIBuffer_bits_ftqPtr_{slot}_value"),
        "end_offset": _aliases(
            f"{prefix}._inner_ifu_io_toIBuffer_bits_instrEndOffset_{slot}_offset"
        ) + _aliases(
            f"{prefix}.inner_ifu.__Vtogcov__io_toIBuffer_bits_instrEndOffset_{slot}_offset"
        ),
        "s2_instr": _aliases(f"{prefix}.inner_ifu.s2_alignedInstrVec_{slot}_data"),
        "s2_pc": _aliases(f"{prefix}.inner_ifu.s2_alignedInstrPcVec_{slot}_addr"),
        "s2_end_offset": _aliases(f"{prefix}.inner_ifu.s2_alignedInstrVec_{slot}_endOffset"),
    }


def _sample_bin906_slot(env, slot: int) -> dict:
    return {
        key: _require_read(env, aliases)
        for key, aliases in _bin906_slot_signals(slot).items()
    }


def _is_bin907_truncation_candidate(sample: dict, identity: tuple[int, int]) -> bool:
    return (
        sample["s1_valid"] == sample["s1_fire"] == 1
        and sample["s1_flush"] == sample["s1_req_uncache"] == 0
        and sample["s1_merged_exception"] == 3
        and sample["s1_raw_candidate_count"] > 1
        and sample["s1_instr_count"] == 1
        and (sample["s1_ftq_flag"], sample["s1_ftq_value"]) == identity
    )


def _check_bin907_truncation(truncation: dict, delivery: dict,
                             identity: tuple[int, int]) -> None:
    assert _is_bin907_truncation_candidate(truncation, identity), truncation
    # s1_specInstrCount is the registered boundary PopCount before the late
    # exception override. s1_instrCount is the post-exception count registered
    # into s2. Compare independent raw boundaries; never expect spec == 1.
    assert truncation["s1_spec_instr_count"] == truncation["s1_raw_candidate_count"] > 1
    assert delivery["cycle"] > truncation["cycle"]
    assert delivery["s2_valid"] == delivery["to_ibuffer_valid"] == delivery["to_ibuffer_ready"] == 1
    assert delivery["s2_instr_count"] == truncation["s1_instr_count"] == 1
    assert delivery["s2_exception"] == delivery["to_ibuffer_exception"] == 3
    assert (delivery["s2_ftq_flag"], delivery["s2_ftq_value"]) == identity
    mask = delivery["to_ibuffer_enq"]
    assert 0 < mask < (1 << 36) and mask.bit_count() == 1
    assert delivery["to_ibuffer_valid_mask"] == delivery["exception_mask"] == mask


def _run_until(env, predicate: Callable[[], bool], *, max_cycles: int) -> bool:
    for _ in range(int(max_cycles)):
        if predicate():
            return True
        env.step(1)
    return bool(predicate())


def _load_nops(env, base: int, *, words: int = 256) -> None:
    payload = (_NOP.to_bytes(4, "little")) * int(words)
    env.load_program(payload, int(base))


def _load_two_fetch_loop(env, base: int) -> None:
    """Load trained-case-equivalent RVC blocks on disjoint data banks.

    Consecutive 32-byte blocks alternate between the upper half of one line
    and the lower half of the next.  Their MainPipe bank masks therefore do
    not trigger the intentional two-request SRAM conflict fallback even when
    adjacent lines occupy the same replacement way.
    """
    payload = bytearray()
    payload.extend((0x0200_0413).to_bytes(4, "little"))  # addi s0, zero, 32
    payload.extend((_NOP.to_bytes(4, "little")) * 7)
    for block in range(8):
        payload.extend((0x0001).to_bytes(2, "little") * 15)  # c.nop
        # c.j +2 for the first seven blocks.  The final -254-byte c.j closes
        # the loop at the first aligned block without depending on GPR state.
        c_jump = 0xA009 if block != 7 else 0xB709
        payload.extend(int(c_jump).to_bytes(2, "little"))
    env.load_program(bytes(payload), int(base))


def _dual_tag(sample: dict) -> tuple[tuple[int, int], tuple[int, int]]:
    return (
        (int(sample["s1_ftq0_flag"]), int(sample["s1_ftq0_value"])),
        (int(sample["s1_ftq1_flag"]), int(sample["s1_ftq1_value"])),
    )


def _completed_dual_transactions(samples: Sequence[dict]) -> list[dict]:
    completed: list[dict] = []
    active: dict | None = None
    last_started_tag = None
    for sample in samples:
        if (
            sample["s1_valid"] == 1
            and sample["s1_req1_valid"] == 1
            and sample["s1_exception"] == 0
            and sample["s1_mmio"] == 0
            and sample["s1_flush"] == 0
        ):
            tag = _dual_tag(sample)
            if tag != last_started_tag:
                misses = [bool(sample[f"should_fetch_{index}"]) for index in range(4)]
                req0_miss = bool(misses[0] or misses[1])
                req1_miss = bool(misses[2] or misses[3])
                active = {
                    "tag": tag,
                    "start_cycle": int(sample["cycle"]),
                    "req0_addr": int(sample["s1_req0_addr"]) << 1,
                    "req1_addr": int(sample["s1_req1_addr"]) << 1,
                    "pattern": {
                        (False, False): "hit_hit",
                        (False, True): "hit_miss",
                        (True, False): "miss_hit",
                        (True, True): "miss_miss",
                    }[(req0_miss, req1_miss)],
                    "required": misses,
                    "raw_cycles": [None] * 4,
                    "registered_cycles": [None] * 4,
                }
                last_started_tag = tag
        if active is None:
            continue
        for index, required in enumerate(active["required"]):
            if not required:
                continue
            if sample[f"mshr_valid_{index}"] == 1 and active["raw_cycles"][index] is None:
                active["raw_cycles"][index] = int(sample["cycle"])
            if (
                sample[f"mshr_valid_reg_{index}"] == 1
                and active["registered_cycles"][index] is None
            ):
                active["registered_cycles"][index] = int(sample["cycle"])
        if (
            sample["s1_valid"] == 1
            and sample["s1_req1_valid"] == 1
            and _dual_tag(sample) == active["tag"]
            and sample["s1_fire"] == 1
        ):
            active["fire_cycle"] = int(sample["cycle"])
            active["registered_exact"] = all(
                not required
                or (
                    active["raw_cycles"][index] is not None
                    and active["registered_cycles"][index]
                    == active["raw_cycles"][index] + 1
                )
                for index, required in enumerate(active["required"])
            )
            completed.append(active)
            active = None
    return completed


def _initialize_cacheable_stream(
    env,
    base: int,
    *,
    latency: int,
    samples: list[dict] | None = None,
) -> list[dict]:
    _load_nops(env, int(base))
    env.icache_agent.configure(
        hit_latency=int(latency),
        miss_latency=int(latency),
        miss_rate=1.0,
        seed=0x6219,
    )
    observed = samples if samples is not None else _register_mainpipe_observer(env)
    env.initialize(reset_vector=int(base), bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(int(base))
    return observed


def _target_response_records(env, addr: int) -> list[dict]:
    line_addr = int(addr) & ~0x3F
    return [
        record
        for record in env.icache_agent.get_stats().get("response_records", [])
        if int(record["address"]) == line_addr
    ]


def _registered_responses_for_line(
    samples: Sequence[dict], response_records: Sequence[dict], addr: int,
) -> list[dict]:
    block_addr = int(addr) >> 6
    # The agent records when it drives the final D beat. The next rising-edge
    # sample sees lastFireNext, idNext and the response for that same refill.
    completions = {
        (int(record["cycle"]) + 1, int(record["source"]))
        for record in response_records
        if int(record["beat_idx"]) == 1 and int(record["address"]) >> 6 == block_addr
    }
    return [
        sample for sample in samples
        if sample["miss_resp_valid"] == sample["last_fire_next"] == 1
        and sample["miss_resp_block_addr"] == block_addr
        and (sample["cycle"], sample["miss_resp_source"]) in completions
    ]


def _find_registered_refill(samples: Sequence[dict], addr: int) -> tuple[int, int]:
    for position, sample in enumerate(samples):
        if not _completed_response(sample, sample["refill_completion"], addr):
            continue
        for index in range(4):
            if sample[f"mshr_valid_{index}"] == 1:
                return position, index
    raise AssertionError(
        {
            "reason": "no MainPipe-associated miss response was observed",
            "tail": list(samples[-32:]),
        }
    )


def test_icache_miss_response_signal_contract_matches_dut_inventory() -> None:
    offset = frontend_offset_path()
    assert offset.is_file(), "DUT signal inventory is required before signal-contract tests"
    from env.funcov.registry import decode_signal_inventory_name

    registered = {
        decode_signal_inventory_name(line[len("  - name: ") :])
        for line in offset.read_text(encoding="utf-8").splitlines()
        if line.startswith("  - name: ")
    }
    missing = [
        list(aliases)
        for aliases in (
            *_SIGNALS.values(),
            *_BIN906_SIGNALS.values(),
            *(aliases for slot in range(35) for aliases in _bin906_slot_signals(slot).values()),
        )
        if not any(alias in registered for alias in _native_signal_names(aliases))
    ]
    assert not missing, {"missing_internal_signals": missing}


class _Signal:
    def __init__(self, value: int = 0) -> None:
        self.value = int(value)


@pytest.mark.parametrize("exception_mask", [0, 1 << 35, (1 << 36) - 1])
def test_bin906_pipeline_reads_complete_packed_exception_mask(exception_mask) -> None:
    dut = SimpleNamespace()
    for aliases in _BIN906_SIGNALS.values():
        setattr(dut, _native_signal_names(aliases)[0], _Signal())
    setattr(dut, _BIN906_SIGNALS["exception_mask"][0], _Signal(exception_mask))
    for index in range(32):
        setattr(
            dut,
            f"Frontend_top.Frontend.inner_ifu.s1_instrEndMask_{index}",
            _Signal(),
        )
    sample = _sample_bin906_pipeline(SimpleNamespace(dut=dut, current_cycle=7))
    assert sample["exception_mask"] == exception_mask


@pytest.mark.parametrize("native,shadow", [(0, 1), (1, 0)])
def test_signal_reader_prefers_live_value_over_toggle_history(native, shadow) -> None:
    path = "Frontend_top.Frontend.inner_ifu.__Vtogcov__s1_fire"
    dut = SimpleNamespace()
    setattr(dut, _native_signal_names((path,))[0], _Signal(native))
    setattr(dut, path, _Signal(shadow))
    assert _try_read(SimpleNamespace(dut=dut), (path,)) == native


def test_signal_reader_rejects_toggle_history_without_live_value() -> None:
    path = "Frontend_top.Frontend.inner_ifu.__Vtogcov__s1_fire"
    dut = SimpleNamespace()
    setattr(dut, path, _Signal(1))
    assert _try_read(SimpleNamespace(dut=dut), (path,)) is None


def test_bin906_pipeline_requires_packed_exception_mask() -> None:
    dut = SimpleNamespace()
    for name, aliases in _BIN906_SIGNALS.items():
        if name != "exception_mask":
            setattr(dut, _native_signal_names(aliases)[0], _Signal())
    with pytest.raises(AssertionError, match="missing_internal_signals"):
        _sample_bin906_pipeline(SimpleNamespace(dut=dut, current_cycle=7))


def test_bin906_pipeline_rejects_toggle_only_exception_mask() -> None:
    dut = SimpleNamespace()
    for name, aliases in _BIN906_SIGNALS.items():
        if name != "exception_mask":
            setattr(dut, _native_signal_names(aliases)[0], _Signal())
    setattr(
        dut,
        "Frontend_top.Frontend.inner_ifu.__Vtogcov__io_toIBuffer_bits_exceptionMask",
        _Signal(1 << 35),
    )
    with pytest.raises(AssertionError, match="missing_internal_signals"):
        _sample_bin906_pipeline(SimpleNamespace(dut=dut, current_cycle=7))


def test_bin906_exception_mask_matches_native_packed_inventory() -> None:
    from env.funcov.registry import decode_signal_inventory_name

    offset = frontend_offset_path()
    assert offset.is_file(), "Native signal inventory is required"
    widths = {}
    current = None
    for line in offset.read_text(encoding="utf-8").splitlines():
        if line.startswith("  - name: "):
            current = decode_signal_inventory_name(line[len("  - name: ") :])
        elif current is not None and line.startswith("    rtl_width: "):
            widths[current] = int(line.split(":", 1)[1])
    available = [name for name in _BIN906_SIGNALS["exception_mask"] if name in widths]
    assert available, {"missing_native_exception_mask": _BIN906_SIGNALS["exception_mask"]}
    assert all(widths[name] == 36 for name in available), {name: widths[name] for name in available}
    assert all("__Vtogcov__" not in name for name in _BIN906_SIGNALS["exception_mask"])


def _unit_icache_interface() -> SimpleNamespace:
    return SimpleNamespace(
        a_ready=_Signal(),
        a_valid=_Signal(),
        a_bits_source=_Signal(),
        a_bits_address=_Signal(),
        d_valid=_Signal(),
        d_bits_opcode=_Signal(),
        d_bits_source=_Signal(),
        d_bits_denied=_Signal(),
        d_bits_data=_Signal(),
        d_bits_corrupt=_Signal(),
    )


def _unit_icache_monitor(interface) -> FrontendMonitor:
    monitor = FrontendMonitor()
    monitor.bind_icache(interface)
    return monitor


@pytest.mark.parametrize(
    "fault,expected_denied,expected_corrupt",
    [
        ({"corrupt": 1}, 0, 1),
        ({"denied": 1}, 1, 1),
    ],
)
def test_icache_agent_fault_injection_obeys_tilelink_contract(
    fault,
    expected_denied,
    expected_corrupt,
) -> None:
    memory = MemoryModel()
    memory.load_bin((_NOP.to_bytes(4, "little")) * 16, _BASE)
    agent = ICacheAgent(memory)
    interface = _unit_icache_interface()
    agent.interface = interface
    monitor = _unit_icache_monitor(interface)
    agent.configure(hit_latency=0, miss_latency=0, miss_rate=1.0, seed=1)
    agent.inject_response_fault_at(_BASE + 8, **fault)

    interface.a_valid.value = 1
    interface.a_ready.value = 1
    interface.a_bits_source.value = 2
    interface.a_bits_address.value = _BASE
    agent.on_clock_edge(10, monitor.capture_icache_request(10))
    interface.a_valid.value = 0
    agent.on_clock_edge(11, monitor.capture_icache_request(11))

    stats = agent.get_stats()
    assert int(stats["resp_line_count"]) == 1
    assert int(stats["denied_resp_count"]) == expected_denied
    assert int(stats["corrupt_resp_count"]) == expected_corrupt
    assert [int(item["beat_idx"]) for item in stats["response_records"]] == [0, 1]
    assert all(int(item["denied"]) == expected_denied for item in stats["response_records"])
    assert all(int(item["corrupt"]) == expected_corrupt for item in stats["response_records"])


@pytest.mark.parametrize("beat", [0, 1])
def test_icache_agent_fault_injection_can_select_one_refill_beat(beat) -> None:
    memory = MemoryModel()
    memory.load_bin((_NOP.to_bytes(4, "little")) * 16, _BASE)
    agent = ICacheAgent(memory)
    interface = _unit_icache_interface()
    agent.interface = interface
    monitor = _unit_icache_monitor(interface)
    agent.configure(hit_latency=0, miss_latency=0, miss_rate=1.0, seed=1)
    agent.inject_response_fault_at(_BASE, corrupt=1, beat=beat)

    interface.a_valid.value = 1
    interface.a_ready.value = 1
    interface.a_bits_source.value = 2
    interface.a_bits_address.value = _BASE
    agent.on_clock_edge(10, monitor.capture_icache_request(10))
    interface.a_valid.value = 0
    agent.on_clock_edge(11, monitor.capture_icache_request(11))

    stats = agent.get_stats()
    assert [int(item["corrupt"]) for item in stats["response_records"]] == [
        int(beat == 0),
        int(beat == 1),
    ]
    assert int(stats["corrupt_resp_count"]) == 1


def test_icache_agent_reset_discards_pending_response() -> None:
    memory = MemoryModel()
    agent = ICacheAgent(memory)
    interface = _unit_icache_interface()
    agent.interface = interface
    agent.pending.append(object())
    interface.d_valid.value = 1

    agent.reset()

    assert not agent.pending
    assert int(interface.d_valid.value) == 0


def test_icache_agent_a_ready_override_applies_backpressure() -> None:
    memory = MemoryModel()
    memory.load_bin((_NOP.to_bytes(4, "little")) * 16, _BASE)
    agent = ICacheAgent(memory)
    interface = _unit_icache_interface()
    agent.interface = interface
    monitor = _unit_icache_monitor(interface)
    interface.a_valid.value = 1
    interface.a_bits_source.value = 0
    interface.a_bits_address.value = _BASE

    agent.set_a_ready(0)
    agent.on_clock_edge(10, monitor.capture_icache_request(10))
    assert int(interface.a_ready.value) == 0
    assert int(agent.get_stats()["req_count"]) == 0

    agent.set_a_ready(None)
    agent.on_clock_edge(11, monitor.capture_icache_request(11))
    assert int(interface.a_ready.value) == 1
    assert int(agent.get_stats()["req_count"]) == 1


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_icache_refill_response_registers_one_cycle_before_mainpipe_delivery(env) -> None:
    samples = _observe_refill(env)
    _initialize_cacheable_stream(env, _BASE, latency=16, samples=samples)
    assert _run_until(
        env,
        lambda: any(
            sample["miss_resp_valid"] == 1
            and any(sample[f"mshr_valid_{index}"] == 1 for index in range(4))
            for sample in samples
        ),
        max_cycles=6000,
    ), env.icache_agent.get_stats()
    env.step(2)

    target_records = _target_response_records(env, _BASE)
    position, refill_index = _find_registered_refill(samples, _BASE)
    assert position > 0
    response = samples[position]
    previous = samples[position - 1]
    registered = samples[position + 1]

    # #6219 deliberately registers MissUnit's response before it participates
    # in s1_hits.  The raw response and its RegNext consumer must not collapse
    # into one sampling cycle.
    assert previous["last_fire"] == 1
    assert response["last_fire_next"] == 1
    assert response["miss_resp_valid"] == 1
    assert response[f"mshr_valid_{refill_index}"] == 1
    assert registered[f"mshr_valid_reg_{refill_index}"] == 1
    assert int(registered["cycle"]) == int(response["cycle"]) + 1
    assert response["to_ifu_valid"] == 0
    assert any(response[f"should_fetch_{index}"] == 1 for index in range(4))
    assert registered["to_ifu_valid"] == 1

    assert [int(record["beat_idx"]) for record in target_records[:2]] == [0, 1]
    stalled = [
        sample
        for sample in samples[: position + 1]
        if sample["s1_valid"] == 1
        and sample["s1_req0_addr"] == (_BASE >> 1)
        and sample["to_ifu_valid"] == 0
        and any(sample[f"should_fetch_{index}"] == 1 for index in range(4))
    ]
    assert len(stalled) >= 4, {"stalled_samples": stalled, "response": response}
    assert len({sample["s1_req0_addr"] for sample in stalled}) == 1
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-520", "BIN-523", "BIN-524")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_icache_trained_two_fetch_hit_hit_then_fencei_miss_miss(env) -> None:
    samples = _register_mainpipe_observer(env)
    _load_two_fetch_loop(env, _DUAL_BASE)
    env.icache_agent.configure(
        hit_latency=8,
        miss_latency=8,
        miss_rate=1.0,
        seed=0x2524,
    )
    env.initialize(reset_vector=_DUAL_BASE, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(_DUAL_BASE)

    assert _run_until(
        env,
        lambda: any(
            item["pattern"] == "hit_hit"
            for item in _completed_dual_transactions(samples)
        ),
        max_cycles=2_000,
    ), {
        "reason": "trained loop never issued and delivered two resident blocks",
        "patterns": _completed_dual_transactions(samples)[-16:],
        "dual_valid_cycles": sum(
            sample["s1_valid"] == 1 and sample["s1_req1_valid"] == 1
            for sample in samples
        ),
        "dual_fire_cycles": sum(
            sample["s1_fire"] == 1 and sample["s1_req1_valid"] == 1
            for sample in samples
        ),
        "icache": env.icache_agent.get_stats(),
        "monitor_observations": len(env.monitor.observations),
        "branch_checker": env.branch_checker.get_stats(),
    }
    hit_hit = next(
        item
        for item in reversed(_completed_dual_transactions(samples))
        if item["pattern"] == "hit_hit"
    )
    assert hit_hit["req0_addr"] != hit_hit["req1_addr"]
    assert hit_hit["registered_exact"] is True

    split = len(samples)
    with env.component_fence_i(reason="mainpipe_dual_miss_response_residency"):
        env.step(1)

    assert _run_until(
        env,
        lambda: any(
            item["pattern"] == "miss_miss" and item["registered_exact"]
            for item in _completed_dual_transactions(samples[split:])
        ),
        max_cycles=2_000,
    ), {
        "reason": "fence.i did not create a completed dual miss/refill transaction",
        "patterns": _completed_dual_transactions(samples[split:])[-16:],
        "icache": env.icache_agent.get_stats(),
    }
    miss_miss = next(
        item
        for item in _completed_dual_transactions(samples[split:])
        if item["pattern"] == "miss_miss" and item["registered_exact"]
    )
    assert int(miss_miss["fire_cycle"]) >= max(
        cycle for cycle in miss_miss["registered_cycles"] if cycle is not None
    )
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "expected_pattern,evict_req",
    [
        pytest.param(
            "hit_miss",
            1,
            marks=pytest.mark.funcov_bins("BIN-521", "BIN-524", "BIN-887"),
        ),
        pytest.param(
            "miss_hit",
            0,
            marks=[
                pytest.mark.funcov_bins("BIN-522", "BIN-524"),
                pytest.mark.skip(
                    reason=(
                        "BLOCKED(environment): faulting req0 after fence.i prevents "
                        "req1 from becoming resident before exception recovery; "
                        "the harness has no per-line invalidate/residency control"
                    )
                ),
            ],
        ),
    ],
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_icache_trained_two_fetch_asymmetric_line_refill(
    env,
    expected_pattern,
    evict_req,
) -> None:
    samples = _register_mainpipe_observer(env)
    _load_two_fetch_loop(env, _DUAL_BASE)
    env.icache_agent.configure(
        hit_latency=8,
        miss_latency=8,
        miss_rate=1.0,
        seed=0x2524 + int(evict_req),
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
    ), {
        "reason": "no cross-line resident dual transaction was trained",
        "patterns": _completed_dual_transactions(samples)[-16:],
    }
    resident = next(
        item
        for item in reversed(_completed_dual_transactions(samples))
        if item["pattern"] == "hit_hit"
        and (item["req0_addr"] & ~0x3F) != (item["req1_addr"] & ~0x3F)
    )
    req_addrs = (int(resident["req0_addr"]), int(resident["req1_addr"]))
    fault_line = req_addrs[int(evict_req)] & ~0x3F
    split = len(samples)
    split_cycle = int(samples[-1]["cycle"])
    env.icache_agent.inject_response_fault_at(fault_line, corrupt=1)
    with env.component_fence_i(reason="mainpipe_corrupt_refill_residency"):
        env.step(1)

    assert _run_until(
        env,
        lambda: any(
            int(record["address"]) == fault_line and int(record["corrupt"]) == 1
            for record in env.icache_agent.get_stats().get("response_records", [])
        ),
        max_cycles=4_000,
    ), {
        "reason": "faulted post-fence line never returned",
        "fault_line": hex(fault_line),
        "icache": env.icache_agent.get_stats(),
    }
    clean_line = req_addrs[1 - int(evict_req)] & ~0x3F
    assert any(
        int(record["cycle"]) >= split_cycle
        and int(record["address"]) == clean_line
        and int(record["corrupt"]) == 0
        and int(record["denied"]) == 0
        for record in env.icache_agent.get_stats().get("response_records", [])
    ), {
        "reason": "the companion line did not complete a clean refill",
        "clean_line": hex(clean_line),
        "icache": env.icache_agent.get_stats(),
    }
    assert _run_until(
        env,
        lambda: int(env.monitor.exception_mark_count) > 0,
        max_cycles=1000,
    ), {"reason": "fault-suppressed refill did not reach the IFU exception path"}
    assert _run_until(
        env,
        lambda: any(
            item["pattern"] == expected_pattern and item["registered_exact"]
            for item in _completed_dual_transactions(samples[split:])
        ),
        max_cycles=4_000,
    ), {
        "reason": "fault-suppressed post-fence refill did not produce the target dual pattern",
        "expected_pattern": expected_pattern,
        "fault_line": hex(fault_line),
        "req_addrs": [hex(addr) for addr in req_addrs],
        "patterns": _completed_dual_transactions(samples[split:])[-16:],
        "icache": env.icache_agent.get_stats(),
    }
    result = next(
        item
        for item in _completed_dual_transactions(samples[split:])
        if item["pattern"] == expected_pattern and item["registered_exact"]
    )
    assert int(result["fire_cycle"]) >= max(
        cycle for cycle in result["registered_cycles"] if cycle is not None
    )
    assert not env.monitor.get_errors()


_HELD_PIPE = "Frontend_top.Frontend.inner_icache.mainPipe."
_TL_EXCEPTION = _HELD_PIPE + "s1_tlException_reg_value"
_HELD_IFU = "Frontend_top.Frontend.inner_ifu."


def _check_fault_delivery(samples, *, denied, expected_exception):
    # The aligned first fetch owns line 0. An exception on a later FTQ entry
    # must not satisfy the check for this refill.
    position, line = _find_registered_refill(samples, _BASE)
    assert line == 0 and position + 1 < len(samples), (line, samples[position:])
    response, delivery = samples[position:position + 2]
    assert response["miss_resp_corrupt"] == 1
    assert response["miss_resp_denied"] == int(denied)
    assert response["should_fetch_0"] == 1
    assert response["mshr_valid_reg_0"] == 0
    assert response["to_ifu_valid"] == 0
    assert delivery["cycle"] == response["cycle"] + 1
    assert delivery["mshr_valid_reg_0"] == 1
    for stage in (response, delivery):
        assert stage["s1_valid"] == 1 and stage["s1_flush"] == 0, stage
        assert stage["s1_mmio"] == stage["s1_exception"] == 0, stage
        assert stage["s1_req0_addr"] == _BASE >> 1, stage
    for field in ("s1_ftq0_flag", "s1_ftq0_value"):
        assert response[field] == delivery[field], (response, delivery)
    assert delivery["to_ifu_valid"] == 1
    assert response["tl_exception"] == 0, response
    assert delivery["tl_exception"] == delivery["to_ifu_exception"] == expected_exception, delivery


@pytest.mark.funcov_bins("BIN-636")
@pytest.mark.parametrize(
    "fault,expected_exception",
    [
        ({"corrupt": 1}, 5),
        ({"denied": 1}, 3),
    ],
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_icache_refill_fault_reaches_ifu_exception(env, fault, expected_exception) -> None:
    samples = _observe_refill(env, extra_probes={"tl_exception": _TL_EXCEPTION})
    env.icache_agent.inject_response_fault_at(_BASE, **fault)
    _initialize_cacheable_stream(env, _BASE, latency=12, samples=samples)

    assert _run_until(
        env,
        lambda: any(
            sample["to_ifu_valid"] == 1
            and sample["to_ifu_exception"] == int(expected_exception)
            for sample in samples
        ),
        max_cycles=6000,
    ), {
        "icache": env.icache_agent.get_stats(),
        "samples": samples[-32:],
    }
    assert _run_until(
        env,
        lambda: int(env.monitor.exception_mark_count) > 0,
        max_cycles=1000,
    )

    _check_fault_delivery(
        samples, denied=bool(fault.get("denied")), expected_exception=expected_exception,
    )
    stats = env.icache_agent.get_stats()
    assert int(stats["corrupt_resp_count"]) == 1
    assert int(stats["denied_resp_count"]) == (1 if fault.get("denied") else 0)
    assert not env.monitor.get_errors()


_HELD_PROBES = {
    "s0_fire": _HELD_PIPE + "s0_fire",
    "next_addr": _HELD_PIPE + "s1_req_0_vAddr_1_addr",
    "next_set": _HELD_PIPE + "s1_req_0_vSetIdx_1",
    "ptag": _HELD_PIPE + "s1_wayLookupEntry_0_pTag",
    "tl_exception": _TL_EXCEPTION,
    "ifu_fire": _HELD_IFU + "s0_fire",
    "ifu_valid": _HELD_IFU + "s1_valid",
    "ifu_flush": _HELD_IFU + "s1_flush",
    "ifu_pc": _HELD_IFU + "s1_fetchBlock_0_startVAddr_addr",
    "ifu_flag": _HELD_IFU + "s1_fetchBlock_0_ftqIdx_flag",
    "ifu_index": _HELD_IFU + "s1_fetchBlock_0_ftqIdx_value",
    "ifu_input": _HELD_IFU + "s1_icacheMetaIn_0_exception_value",
    "ifu_exception": _HELD_IFU + "s1_icacheMeta_0_exception_value",
    "ready": _HELD_PIPE + "io_toIfu_req_ready",
    "response_set": _REFILL_MISS + "mshrInfo_vSetIdx",
}


def _check_held_refill(samples, line, denied):
    # The first aligned fetch misses. Its clean refill is already registered
    # when a fault for the *unused* adjacent line returns under IFU pressure.
    start, port = _find_registered_refill(samples, line)
    assert port == 0 and line % 64 == 0
    first = samples[start]
    assert first["miss_resp_corrupt"] == first["miss_resp_denied"] == 0, first
    assert first["should_fetch_0"] == first["mshr_valid_0"] == 1, first
    next_line = line + 64
    fault_cycle = None
    for offset, row in enumerate(samples[start:]):
        assert row["cycle"] == first["cycle"] + offset, row
        assert row["s1_valid"] == 1 and row["s1_req1_valid"] == row["s1_flush"] == 0, row
        assert row["s1_req0_addr"] << 1 == line and row["next_addr"] << 1 == next_line, row
        assert _dual_tag(row)[0] == _dual_tag(first)[0], row
        assert row["ptag"] == line >> 12 == next_line >> 12, row
        assert row["next_set"] == ((next_line >> 6) & 0xFF), row
        assert row["s1_mmio"] == row["s1_exception"] == row["tl_exception"] == 0, row
        for i in (1, 2, 3):
            assert row[f"should_fetch_{i}"] == row[f"mshr_valid_{i}"] == row[f"mshr_valid_reg_{i}"] == 0, row
        # ICacheMainPipe registers s1_mshrValid with RegNext.
        assert row["mshr_valid_reg_0"] == int(offset == 1), row
        assert row["to_ifu_valid"] == int(offset > 0), row
        assert row["s1_fire"] == row["ifu_fire"] == (row["to_ifu_valid"] & row["ready"]), row
        assert row["s1_fire"] or not row["s0_fire"], row
        if offset:
            assert row["should_fetch_0"] == row["mshr_valid_0"] == row["to_ifu_exception"] == 0, row
        if _completed_response(row, row["refill_completion"], next_line):
            # Two D beats per line on the same port, no interleaving.
            assert fault_cycle is None and offset >= 2 and row["ready"] == 0, row
            assert row["response_set"] == row["next_set"], row
            assert row["miss_resp_corrupt"] == 1 and row["miss_resp_denied"] == denied, row
            fault_cycle = row["cycle"]
        elif row["miss_resp_valid"]:
            assert row["miss_resp_corrupt"] == row["miss_resp_denied"] == 0, row
        if row["s1_fire"]:
            assert fault_cycle is not None and row["cycle"] > fault_cycle, row
            assert start + offset + 1 < len(samples), "missing IFU handoff"
            after = samples[start + offset + 1]
            assert after["cycle"] == row["cycle"] + 1, after
            assert after["ifu_valid"] == 1 and after["ifu_flush"] == 0, after
            assert (after["ifu_flag"], after["ifu_index"]) == _dual_tag(first)[0], after
            assert after["ifu_pc"] << 1 == line, after
            assert after["ifu_input"] == after["ifu_exception"] == 0, after
            return
    raise AssertionError(("held refill never delivered", samples[-4:]))


@pytest.mark.funcov_bins("BIN-636")
@pytest.mark.parametrize("denied", [0, 1], ids=["corrupt", "denied"])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_icache_held_fetch_ignores_fault_on_unused_line(env, denied) -> None:
    samples = _observe_refill(env, extra_probes=_HELD_PROBES)
    _load_nops(env, 0x8000_0000, words=512)
    agent = env.icache_agent
    agent.set_a_ready(0)
    env.backend_model.set_can_accept(0)
    try:
        # Admit only the current MainPipe line until the IFU holds its refill.
        # The adjacent prefetch must still be available for fault injection.
        for _ in range(3000):
            env.step(1)
            row = samples[-1]
            line = row["s1_req0_addr"] << 1
            if row["to_ifu_valid"] and not row["ready"] and row["mshr_valid_reg_0"]:
                break
            request = env.monitor.icache_request_snapshot
            agent.set_a_ready(row["s1_valid"] and request.valid and request.address == line)
        else:
            raise AssertionError(("no held MainPipe refill", samples[-4:]))
        agent.inject_response_fault_at(line + 64, corrupt=1, denied=denied)
        agent.set_a_ready(None)
        assert _run_until(
            env,
            lambda: _completed_response(samples[-1], samples[-1]["refill_completion"], line + 64),
            max_cycles=3000,
        ), samples[-4:]
    finally:
        agent.set_a_ready(None)
        env.backend_model.set_can_accept(1)
    assert _run_until(
        env,
        lambda: samples[-1]["s1_fire"] and samples[-1]["s1_req0_addr"] << 1 == line,
        max_cycles=128,
    ), samples[-4:]
    env.step(1)
    _check_held_refill(samples, line, denied)
    assert env.icache_agent.corrupt_resp_count == 1 and env.icache_agent.denied_resp_count == denied
    assert env.monitor.exception_mark_count == 0
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-906", "BIN-907")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_icache_denied_refill_stalls_in_ifu_and_delivers_one_owned_exception(env) -> None:
    target = _BASE + 0x100
    env.icache_agent.inject_response_fault_at(target, denied=1)
    _initialize_cacheable_stream(env, _BASE, latency=24)
    env.backend_model.set_can_accept(0)

    stalled: list[dict] = []
    tail: list[dict] = []
    for _ in range(6000):
        env.step(1)
        sample = _sample_bin906_pipeline(env)
        tail.append(sample)
        tail = tail[-32:]
        if (
            sample["s1_valid"] == 1
            and sample["s1_ready"] == 0
            and sample["s1_fire"] == 0
            and sample["s1_flush"] == 0
            and sample["s1_req_uncache"] == 0
            and sample["s1_input_exception"] == 3
            and sample["s1_merged_exception"] == 3
        ):
            stalled.append(sample)
            if len(stalled) >= 2:
                break
    assert len(stalled) >= 2, {
        "reason": "denied cacheable response did not form a stable IFU s1 stall",
        "target": hex(target),
        "tail": tail,
        "icache": env.icache_agent.get_stats(),
    }
    stalled_identity = (stalled[0]["s1_ftq_flag"], stalled[0]["s1_ftq_value"])
    assert all(
        (sample["s1_ftq_flag"], sample["s1_ftq_value"]) == stalled_identity
        for sample in stalled
    )
    assert all(sample["wb_redirect_valid"] == 0 for sample in stalled)

    env.backend_model.set_can_accept(1)
    delivery = None
    truncation = None
    slot_observation = None
    release_tail: list[dict] = []
    for _ in range(1000):
        env.step(1)
        sample = _sample_bin906_pipeline(env)
        release_tail.append(sample)
        release_tail = release_tail[-32:]
        if truncation is None and _is_bin907_truncation_candidate(sample, stalled_identity):
            truncation = sample
        if (
            sample["to_ibuffer_valid"] == 1
            and sample["to_ibuffer_ready"] == 1
            and sample["to_ibuffer_exception"] == 3
            and sample["s2_valid"] == 1
            and sample["s2_exception"] == 3
            and (sample["s2_ftq_flag"], sample["s2_ftq_value"]) == stalled_identity
        ):
            delivery = sample
            enq = int(sample["to_ibuffer_enq"])
            if enq.bit_count() == 1:
                slot = (enq & -enq).bit_length() - 1
                slot_observation = _sample_bin906_slot(env, slot)
            break
    assert delivery is not None and truncation is not None and slot_observation is not None, {
        "reason": "stalled cacheable fault did not deliver one observable exception slot",
        "stalled_identity": stalled_identity,
        "tail": release_tail,
    }
    assert delivery["s2_instr_count"] == 1
    assert delivery["to_ibuffer_enq"].bit_count() == 1
    assert delivery["to_ibuffer_valid_mask"] == delivery["to_ibuffer_enq"]
    assert delivery["exception_mask"] == delivery["to_ibuffer_enq"]
    assert (delivery["s2_ftq_flag"], delivery["s2_ftq_value"]) == stalled_identity
    assert (
        slot_observation["ftq_flag"],
        slot_observation["ftq_value"],
    ) == stalled_identity
    assert slot_observation["instr"] == slot_observation["s2_instr"] == _NOP
    assert slot_observation["s2_pc"] << 1 == target
    assert slot_observation["foldpc"] == fold_pc(target)
    assert slot_observation["end_offset"] == slot_observation["s2_end_offset"]
    assert delivery["wb_redirect_valid"] == 0

    _check_bin907_truncation(truncation, delivery, stalled_identity)
    assert not env.monitor.get_errors()


@pytest.mark.parametrize("fault", [{"corrupt": 1}, {"denied": 1}])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_icache_flush_drops_outstanding_fault_response(env, fault) -> None:
    samples = _register_mainpipe_observer(env)
    _load_nops(env, _REDIRECT_BASE)
    env.icache_agent.inject_response_fault_at(_BASE, **fault)
    _initialize_cacheable_stream(env, _BASE, latency=64, samples=samples)

    assert _run_until(
        env,
        lambda: any(
            int(item["address"]) == (_BASE & ~0x3F)
            for item in env.icache_agent.get_stats().get("request_records", [])
        )
        and any(
            sample["s1_valid"] == 1
            and sample["s1_req0_addr"] == (_BASE >> 1)
            and any(sample[f"should_fetch_{index}"] == 1 for index in range(4))
            for sample in samples
        ),
        max_cycles=6000,
    ), env.icache_agent.get_stats()

    old_transaction = next(
        sample
        for sample in reversed(samples)
        if sample["s1_valid"] == 1 and sample["s1_req0_addr"] == (_BASE >> 1)
    )
    old_tag = _dual_tag(old_transaction)
    redirect_cycle = int(env.current_cycle)
    env.backend_model.inject_redirect(_REDIRECT_BASE, "ctrl_redirect", delay_cycles=0)
    assert _run_until(
        env,
        lambda: bool(_target_response_records(env, _BASE)),
        max_cycles=2000,
    )
    assert _run_until(
        env,
        lambda: any(int(obs.pc) == _REDIRECT_BASE for obs in env.monitor.observations),
        max_cycles=6000,
    ), {
        "icache": env.icache_agent.get_stats(),
        "observed_pcs": [hex(int(obs.pc)) for obs in env.monitor.observations[-32:]],
    }

    old_fault_response_cycles = {
        int(record["cycle"])
        for record in _target_response_records(env, _BASE)
        if int(record["corrupt"]) == 1
    }
    assert old_fault_response_cycles
    old_response_end_cycle = max(old_fault_response_cycles)
    redirect_samples = [
        sample
        for sample in samples
        if sample["backend_redirect"] == 1 and int(sample["cycle"]) >= redirect_cycle
    ]
    assert redirect_samples, {
        "reason": "backend redirect was not observable at the FTQ boundary",
        "redirect_cycle": redirect_cycle,
        "tail": samples[-32:],
    }
    assert any(
        sample["s1_flush"] == 1
        and abs(int(sample["cycle"]) - int(redirect_sample["cycle"])) <= 1
        for sample in samples
        for redirect_sample in redirect_samples
    ), {
        "reason": "backend redirect did not flush the outstanding MainPipe transaction",
        "redirect_cycle": redirect_cycle,
        "tail": samples[-32:],
    }
    associated_fault_responses = [
        sample
        for sample in _registered_responses_for_line(
            samples, _target_response_records(env, _BASE), _BASE
        )
        if redirect_cycle <= int(sample["cycle"]) == old_response_end_cycle + 1
    ]
    if associated_fault_responses:
        assert all(
            sample["miss_resp_corrupt"] == 1
            and sample["miss_resp_denied"] == int(bool(fault.get("denied")))
            for sample in associated_fault_responses
        )
        assert all(sample["to_ifu_exception"] == 0 for sample in associated_fault_responses)
    else:
        # A BPU/FTQ redirect flushes prefetch MSHRs.  If the target line was
        # first allocated as a prefetch (source >= the four fetch MSHRs), the
        # external D beats still return but mshrValid suppresses missResp.
        # This is a legal and stronger early-drop path, not missing evidence.
        response_sources = {
            int(record["source"])
            for record in _target_response_records(env, _BASE)
            if int(record["corrupt"]) == 1
        }
        assert response_sources and min(response_sources) >= 4, {
            "reason": "fault response disappeared without a flushed prefetch MSHR",
            "response_sources": sorted(response_sources),
            "samples": samples[-32:],
        }
    assert not any(
        redirect_cycle <= int(sample["cycle"]) <= old_response_end_cycle + 4
        and sample["s1_valid"] == 1
        and sample["s1_fire"] == 1
        and sample["s1_req0_addr"] == (_BASE >> 1)
        and _dual_tag(sample) == old_tag
        for sample in samples
    ), {
        "reason": "flushed FTQ tag was delivered after the outstanding response returned",
        "old_tag": old_tag,
    }
    # The target miss had not delivered before redirect.  Its later faulted
    # response may complete the MSHR, but must not create a stale IFU exception.
    assert not any(int(obs.pc) == _BASE for obs in env.monitor.observations)
    assert int(env.monitor.exception_mark_count) == 0
    assert not env.monitor.get_errors()


def _ifu_read(env, signal: str) -> int:
    return _require_read(env, _aliases(f"Frontend_top.Frontend.inner_ifu.{signal}"))


@pytest.mark.parametrize("fs_off", [0, 1], ids=["fs-enabled", "fs-disabled"])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_cacheable_compact_fp_rvc(env, fs_off):
    # Leave two lines for the CSR update to propagate before C.FLD f8,0(x8).
    pc = _BASE + 128
    env.load_program(_NOP.to_bytes(4, "little") * 32 + b"\x00\x20" + b"\x01\x00" * 256, _BASE)
    env.initialize(reset_vector=_BASE, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(_BASE)
    env.dut.io_csrCtrl_fsIsOff.value = fs_off
    for _ in range(2000):
        env.step(1)
        if not (_ifu_read(env, "io_toIBuffer_valid") and _ifu_read(env, "io_toIBuffer_ready")):
            continue
        lanes = _ifu_read(env, "io_toIBuffer_bits_valid") & _ifu_read(env, "io_toIBuffer_bits_enqEnable")
        for lane in range(35):
            if not lanes & (1 << lane) or _ifu_read(env, f"s2_alignedInstrPcVec_{lane}_addr") != pc >> 1:
                continue
            assert not _ifu_read(env, "s2_useUncacheFetch")
            assert _ifu_read(env, "io_csrFsIsOff") == fs_off
            assert _ifu_read(env, f"io_toIBuffer_bits_isRvc_{lane}")
            assert _ifu_read(env, f"s2_alignedInstrVec_{lane}_data") & 0xFFFF == 0x2000
            assert _ifu_read(env, "io_toIBuffer_bits_exceptionType_value") == 4 * fs_off
            assert _ifu_read(env, "io_toIBuffer_bits_exceptionMask") == fs_off << lane
            data = _ifu_read(env, f"io_toIBuffer_bits_instrs_{lane}")
            if fs_off:
                assert data & 0xFFFF == 0x2000
            else:
                assert data == 0x00043407
            env.step(1)
            assert not env.monitor.get_errors()
            return
    pytest.fail(f"no cacheable C.FLD delivery at {pc:#x}")


def _second_line_miss(sample):
    # The trained loop has 16 compressed instructions per block.
    return (
        sample["s1_valid"] and sample["s1_req1_valid"] and not sample["s1_flush"]
        and not sample["s1_mmio"] and not sample["s1_exception"]
        and sample["should_fetch_2"] and sample["s1_req0_addr"] % 32 == 16
        and sample["s1_req1_addr"] == sample["s1_req0_addr"] + 16
        and sample["s1_req0_addr"] >> 11 == sample["s1_req1_addr"] >> 11
    )


def test_second_line_miss_requires_a_live_disjoint_dual():
    sample = dict(s1_valid=1, s1_req1_valid=1, s1_mmio=0, s1_exception=0, s1_flush=0,
                  should_fetch_2=1, s1_req0_addr=16, s1_req1_addr=32)
    assert _second_line_miss(sample)
    for change in (
        {"s1_req1_valid": 0}, {"s1_flush": 1}, {"should_fetch_2": 0},
        {"s1_req0_addr": 0, "s1_req1_addr": 16},
        {"s1_req0_addr": 2032, "s1_req1_addr": 2048},
    ):
        assert not _second_line_miss({**sample, **change})


@pytest.mark.parametrize("denied,exception", [(1, 3), (0, 5)], ids=["denied", "corrupt"])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_icache_dual_second_line_fault_keeps_first_prefix(env, denied, exception):
    samples = _register_mainpipe_observer(env)
    # Place the first block of each trained pair in the upper half of a line.
    base = _DUAL_BASE + 32
    _load_two_fetch_loop(env, base)
    env.icache_agent.configure(hit_latency=8, miss_latency=8, miss_rate=1.0, seed=0x2524)
    env.initialize(reset_vector=base, bare_mode=True, reset_cycles=20)
    env.monitor.clear()
    env.monitor.set_expected_pc(base)
    assert _run_until(env, lambda: any(
        item["pattern"] == "hit_hit" and item["req1_addr"] == item["req0_addr"] + 32
        and item["req0_addr"] % 64 == 32 for item in _completed_dual_transactions(samples)
    ), max_cycles=2000), "no trained cross-line dual fetch"

    # Hold A until the actual missing second line is known. Allow earlier
    # misses to progress one request at a time if they block this window.
    env.icache_agent.set_a_ready(0)
    try:
        with env.component_fence_i(reason="dual_second_line_fault"):
            env.step(1)
        for cycle in range(512):
            env.step(1)
            candidate = samples[-1]
            if _second_line_miss(candidate):
                break
            if cycle % 16 == 15 and candidate["s1_valid"] and not candidate["s1_fire"]:
                env.icache_agent.set_a_ready(None)
                env.step(1)
                env.icache_agent.set_a_ready(0)
        else:
            pytest.fail("no trained dual with a second-line miss after fence.i")
        tag = _dual_tag(candidate)
        pcs = (candidate["s1_req0_addr"], candidate["s1_req1_addr"])
        env.icache_agent.inject_response_fault_at(pcs[1] << 1, denied=denied, corrupt=1)
    finally:
        env.icache_agent.set_a_ready(None)

    refill_seen = False
    for _ in range(1000):
        env.step(1)
        sample = samples[-1]
        if sample["miss_resp_valid"] and sample["miss_resp_block_addr"] == pcs[1] >> 5:
            assert sample["miss_resp_denied"] == denied and sample["miss_resp_corrupt"]
            assert sample["s1_valid"] and sample["s1_req1_valid"] and not sample["s1_flush"]
            assert _dual_tag(sample) == tag and (sample["s1_req0_addr"], sample["s1_req1_addr"]) == pcs
            assert [sample[f"mshr_valid_{i}"] for i in range(4)] == [0, 0, 1, 0]
            refill_seen = True
        if not refill_seen or not _ifu_read(env, "s2_valid_valid") or not _ifu_read(env, "s2_fetchBlock_1_valid"):
            continue
        if not (_ifu_read(env, "io_toIBuffer_valid") and _ifu_read(env, "io_toIBuffer_ready")):
            continue
        owners = tuple(
            (_ifu_read(env, f"s2_fetchBlock_{i}_ftqIdx_flag"), _ifu_read(env, f"s2_fetchBlock_{i}_ftqIdx_value"))
            for i in range(2)
        )
        if owners != tag:
            continue
        assert tuple(_ifu_read(env, f"s2_fetchBlock_{i}_startVAddr_addr") for i in range(2)) == pcs
        assert not _ifu_read(env, "s2_icacheMeta_0_exception_value")
        assert _ifu_read(env, "s2_icacheMeta_1_exception_value") == exception
        assert _ifu_read(env, "io_toIBuffer_bits_exceptionType_value") == exception
        shift = _ifu_read(env, "s2_alignShiftNum")
        lanes = _ifu_read(env, "io_toIBuffer_bits_valid") & _ifu_read(env, "io_toIBuffer_bits_enqEnable")
        assert lanes == ((1 << 17) - 1) << shift
        assert _ifu_read(env, "io_toIBuffer_bits_exceptionMask") == 1 << (shift + 16)
        for offset in range(17):
            lane = shift + offset
            assert _ifu_read(env, f"s2_alignedInstrPcVec_{lane}_addr") == pcs[0] + offset
            assert tuple(_ifu_read(env, f"io_toIBuffer_bits_ftqPtr_{lane}_{part}")
                         for part in ("flag", "value")) == tag[int(offset == 16)]
        env.step(1)
        assert not env.monitor.get_errors()
        return
    pytest.fail(f"missing second-owner delivery for {tag}, {pcs}, refill_seen={refill_seen}")
