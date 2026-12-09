"""Reusable observation contract for a pending MMIO D overtaken by redirect."""
from __future__ import annotations

from hashlib import sha256

from env.model.golden_trace import GoldenTrace, TraceEntry


CACHEABLE_PREAMBLE_PAGES = (0x80000000, 0x80001000)
NOP = 0x00000013
PAGE_SIZE = 0x1000


def _auipc_jalr_words(pc, target):
    """Return AUIPC x6 + JALR x0,x6,lo12 for an aligned absolute target."""
    assert int(target) % 2 == 0
    delta = int(target) - int(pc)
    assert -(1 << 31) <= delta < (1 << 31)
    high = (delta + 0x800) >> 12
    low = delta - (high << 12)
    auipc = ((high & 0xFFFFF) << 12) | (6 << 7) | 0x17
    jalr = ((low & 0xFFF) << 20) | (6 << 15) | 0x67
    return auipc, jalr


def cacheable_preamble_images(target_pc):
    """Build two default-cacheable AUIPC/JALR pages reaching an MMIO target."""
    pages = CACHEABLE_PREAMBLE_PAGES
    cfi_pcs = (pages[0] + 4, pages[1] + 4)
    payloads = []
    for pc, next_pc in ((pages[0], pages[1]), (pages[1], int(target_pc))):
        payload = bytearray(NOP.to_bytes(4, "little") * (PAGE_SIZE // 4))
        auipc, jalr = _auipc_jalr_words(pc, next_pc)
        payload[:4] = auipc.to_bytes(4, "little")
        payload[4:8] = jalr.to_bytes(4, "little")
        payloads.append(bytes(payload))
    return pages, cfi_pcs, tuple(payloads), tuple(sha256(payload).hexdigest() for payload in payloads)


def cacheable_preamble_trace(target_pc):
    """Build the auto_bin trace for both absolute AUIPC/JALR transitions."""
    pages, cfi_pcs, payloads, _hashes = cacheable_preamble_images(target_pc)
    instructions = [
        int.from_bytes(payload[offset:offset + 4], "little")
        for payload in payloads for offset in (0, 4)
    ]
    return GoldenTrace([
        TraceEntry(0, pages[0], instructions[0], 4),
        TraceEntry(1, cfi_pcs[0], instructions[1], 4, "jump_indirect", True, pages[1]),
        TraceEntry(2, pages[1], instructions[2], 4),
        TraceEntry(3, cfi_pcs[1], instructions[3], 4, "jump_indirect", True, int(target_pc)),
        TraceEntry(4, int(target_pc), 0x0001, 2),
    ])


def recovery_suffix_trace(recovery):
    """Build the auto_bin trace starting at the redirect recovery target."""
    entries = []
    for index, item in enumerate(recovery):
        pc, instr, is_rvc = item
        entries.append(TraceEntry(
            index=index,
            pc=int(pc),
            instr=int(instr),
            size=2 if bool(is_rvc) else 4,
        ))
    assert entries, "recovery trace cannot be empty"
    return GoldenTrace(entries)


def check_recovery_accepted(accepted, recovery, *, start):
    """Require the complete recovery suffix without grading preamble history."""
    start = int(start)
    assert 0 <= start <= len(accepted), "recovery accepted start is out of range"
    segment = list(accepted[start:])
    expected = [tuple(item) for item in recovery]
    assert segment == expected, {
        "recovery_accept_start": start,
        "accepted_recovery": segment,
        "expected_recovery": expected,
    }
    return segment


IFU_INVALID = 0
IFU_WAIT_LAST_COMMIT = 1
IFU_SEND_REQ = 2
IFU_WAIT_RESP = 3
ENTRY_INVALID = 0
ENTRY_REFILL_RESP = 2


RUNTIME_SIGNAL_ALIASES = {
    # The flattened IFU scope does not expose a reset pin. Generated
    # Frontend.sv connects Ifu.reset directly to Frontend's synchronized
    # ResetGen output. Keep broader reset aliases only as fail-safe fallbacks.
    "Frontend_top.Frontend._resetGen_o_reset": (
        "Frontend_top.Frontend._resetGen_o_reset",
        "Frontend_top.reset",
        "Frontend_top.Frontend.reset",
    ),
    "Frontend_top.Frontend.inner_ifu.uncacheUnit.uncacheState": (
        "Frontend_top.Frontend.inner_ifu.uncacheUnit.uncacheState",
    ),
    "Frontend_top.Frontend.inner_ibuffer.io_empty": (
        "Frontend_top.Frontend.inner_ibuffer.io_empty",
    ),
    "Frontend_top.Frontend.inner_ifu.isFirstInstr": (
        "Frontend_top.Frontend.inner_ifu.isFirstInstr",
    ),
    "Frontend_top.io_backend_backendEmpty": (
        "Frontend_top.io_backend_backendEmpty",
    ),
    "Frontend_top.Frontend.inner_ifu.uncacheUnit.io_pipelineEmpty": (
        "Frontend_top.Frontend.inner_ifu.uncacheUnit.io_pipelineEmpty",
    ),
    "Frontend_top.Frontend.inner_ifu_io_pipelineEmpty_REG": (
        "Frontend_top.Frontend.inner_ifu_io_pipelineEmpty_REG",
    ),
    "Frontend_top.io_backend_toIBuf_decodeCanAccept": (
        "Frontend_top.io_backend_toIBuf_decodeCanAccept",
    ),
    "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_flag": (
        "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_flag",
    ),
    "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_value": (
        "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_value",
    ),
    "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_startVAddr_addr": (
        "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_startVAddr_addr",
    ),
    "Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_0_addr": (
        "Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_0_addr",
    ),
    "Frontend_top.Frontend.inner_ftq.backendRedirect_valid": (
        "Frontend_top.Frontend.inner_ftq.backendRedirect_valid",
    ),
    "Frontend_top.Frontend.inner_ftq.aheadIdxMatch": (
        "Frontend_top.Frontend.inner_ftq.aheadIdxMatch",
    ),
    "Frontend_top.Frontend.inner_ftq.redirectReg_bits_ftqIdx_flag": (
        "Frontend_top.Frontend.inner_ftq.redirectReg_bits_ftqIdx_flag",
    ),
    "Frontend_top.Frontend.inner_ftq.redirectReg_bits_ftqIdx_value": (
        "Frontend_top.Frontend.inner_ftq.redirectReg_bits_ftqIdx_value",
    ),
}
RUNTIME_OBSERVER_PATHS = tuple(RUNTIME_SIGNAL_ALIASES)
SYNCHRONIZED_RESET_PATH = "Frontend_top.Frontend._resetGen_o_reset"


class RuntimeSignalPicker:
    """Resolve and read every runtime observer pin through verified aliases."""

    def __init__(self, dut):
        self._dut = dut
        self._pins = {}

    def _lookup(self, alias):
        try:
            pin = getattr(self._dut, alias, None)
        except Exception:
            pin = None
        if pin is not None:
            return pin
        getter = getattr(self._dut, "GetInternalSignal", None)
        if not callable(getter):
            return None
        try:
            return getter(alias)
        except Exception:
            return None

    def resolve(self, name):
        aliases = RUNTIME_SIGNAL_ALIASES.get(name, (name,))
        for alias in aliases:
            pin = self._lookup(alias)
            if pin is not None:
                self._pins[name] = pin
                return pin
        raise AssertionError({
            "missing_runtime_observer_signal": name,
            "checked_aliases": list(aliases),
        })

    def preload(self, names=RUNTIME_OBSERVER_PATHS):
        for name in names:
            self.resolve(name)
        return self

    def read(self, name):
        pin = self._pins.get(name)
        if pin is None:
            pin = self.resolve(name)
        try:
            value = pin.value
        except Exception as exc:
            raise AssertionError({"unreadable_runtime_observer_signal": name}) from exc
        if value is None:
            raise AssertionError({"unreadable_runtime_observer_signal": name})
        return int(value)

def capture_runtime_probe_after_synchronized_reset(
    picker,
    *,
    current_cycle,
    step,
    refresh,
    max_wait_cycles=64,
):
    """Wait for deassert, advance a full cycle, then capture a stable sample."""
    start_cycle = int(current_cycle())
    for waited in range(int(max_wait_cycles) + 1):
        refresh()
        reset = picker.read(SYNCHRONIZED_RESET_PATH)
        if reset == 0:
            deassert_cycle = int(current_cycle())
            step()
            refresh()
            assert picker.read(SYNCHRONIZED_RESET_PATH) == 0, (
                "synchronized reset reasserted during stable sample cycle"
            )
            sample_cycle = int(current_cycle())
            return {
                "sample_cycle": sample_cycle,
                "reset_deassert_cycle": deassert_cycle,
                "reset_wait_cycles": sample_cycle - start_cycle,
                "sample_phase": "full_cycle_after_synchronized_reset_deassert",
                "samples": {name: picker.read(name) for name in RUNTIME_OBSERVER_PATHS},
            }
        if waited < int(max_wait_cycles):
            step()
    raise AssertionError({
        "reason": "synchronized reset did not deassert within bound",
        "start_cycle": start_cycle,
        "max_wait_cycles": int(max_wait_cycles),
        "reset_path": SYNCHRONIZED_RESET_PATH,
    })


def check_preamble_canary(*, target_pc, preamble_cfi_pcs, fallthrough_pcs, observed_pcs, target_sample):
    """Require both real cacheable CFIs to reach the target S2 without fallthrough."""
    missing = [pc for pc in preamble_cfi_pcs if int(pc) not in observed_pcs]
    assert not missing, f"cacheable preamble CFIs were not delivered: {[hex(pc) for pc in missing]}"
    bad = [pc for pc in fallthrough_pcs if int(pc) in observed_pcs]
    assert not bad, f"cacheable JALR fell through: {[hex(pc) for pc in bad]}"
    assert target_sample is not None, "target S2 was never observed"
    assert target_sample["s2_valid"] == 1, "target S2 sample is not valid"
    assert target_sample["backend_accept"] == 1, "target MMIO cannot reach decode acceptance"
    assert target_sample["s2_pc"] is not None, "target S2 PC is missing"
    if target_sample["is_first"] == 0:
        assert target_sample["backend_empty"] == 1, "non-first MMIO was not released by backendEmpty"
    target_pcs = {
        None if target_sample["s2_pc"] is None else target_sample["s2_pc"] << 1,
        None if target_sample["s2_instr_pc"] is None else target_sample["s2_instr_pc"] << 1,
    }
    assert int(target_pc) in target_pcs, "preamble entered the wrong S2 PC"
    return {
        "status": "PASS",
        "preamble_cfi_pcs": [hex(pc) for pc in preamble_cfi_pcs],
        "target_pc": hex(int(target_pc)),
        "target_owner": [target_sample["s2_ftq_flag"], target_sample["s2_ftq_value"]],
        "is_first_mmio": target_sample["is_first"],
        "backend_empty_at_admission": target_sample["backend_empty"],
        "decode_can_accept_at_admission": target_sample["backend_accept"],
        "fallthrough_observed": False,
    }


def admission_transition(gates, target_pc, *, expected_source_owner):
    """Validate the stable gate cycle immediately before WaitLastCommit->SendReq."""
    ordered = sorted(gates, key=lambda gate: gate["cycle"])
    for previous, current in zip(ordered, ordered[1:]):
        if current["cycle"] != previous["cycle"] + 1:
            continue
        if not (
            previous["state"] == IFU_WAIT_LAST_COMMIT
            and current["state"] == IFU_SEND_REQ
        ):
            continue
        if previous["source_owner"] != current["source_owner"]:
            continue
        assert tuple(previous["source_owner"]) == tuple(expected_source_owner), (
            "admission transition owner differs from the first target S2 owner"
        )
        pcs = {
            None if previous["s2_pc"] is None else previous["s2_pc"] << 1,
            None if previous["s2_instr_pc"] is None else previous["s2_instr_pc"] << 1,
        }
        if int(target_pc) not in pcs:
            continue
        if previous["is_first_mmio"] == 0:
            assert previous["ibuffer_empty_current"] == 1, "non-first MMIO saw non-empty IBuffer"
            assert previous["ibuffer_empty_delayed"] == 1, "non-first MMIO saw delayed non-empty IBuffer"
            assert previous["backend_empty"] == 1, "non-first MMIO saw backendEmpty=0"
        expected_pipeline_empty = int(
            previous["ibuffer_empty_current"] == 1
            and previous["ibuffer_empty_delayed"] == 1
            and previous["backend_empty"] == 1
        )
        assert previous["backend_accept"] == 1, "MMIO admission lacked decode acceptance"
        assert previous["pipeline_empty_reg"] == previous["pipeline_empty"], (
            "direct pipelineEmpty register disagrees with uncache-unit pipelineEmpty"
        )
        assert previous["pipeline_empty"] == expected_pipeline_empty, (
            "pipelineEmpty does not equal current/delayed IBuffer empty and backendEmpty"
        )
        assert previous["is_first_mmio"] == 1 or previous["pipeline_empty"] == 1, (
            "non-first MMIO entered SendReq without pipelineEmpty"
        )
        result = {
            **previous,
            "transition_cycle": current["cycle"],
            "tb_backend_empty_forced": True,
            "tb_commit_delay_forced": 4096,
            "whole_core_reachability_claimed": False,
        }
        return result
    raise AssertionError("no same-owner target WaitLastCommit->SendReq transition was observed")


class PostStepObserverEnv:
    """Wrap env.step so gate evidence is sampled after combinational settle."""

    def __init__(self, env, observer):
        self._env = env
        self._observer = observer

    def __getattr__(self, name):
        return getattr(self._env, name)

    def step(self, cycles):
        result = None
        for _ in range(int(cycles)):
            result = self._env.step(1)
            self._env.dut.RefreshComb()
            self._observer(self._env.current_cycle)
        return result


def require_uncache_finish(sample):
    """Return the physical uncacheFinish value, failing closed when unavailable."""
    assert "finish" in sample, "missing IFU uncacheFinish sample"
    value = sample["finish"]
    assert value is not None, "unreadable IFU uncacheFinish sample"
    return int(value)


def pointer_distance(older, younger):
    """Return the positive FTQ enqueue distance from older to younger."""
    older_flag, older_value = older
    younger_flag, younger_value = younger
    return (((int(younger_flag) - int(older_flag)) << 6)
            + int(younger_value) - int(older_value)) % 128


def check_pending_d_redirect(
    *,
    source_pc,
    recovery_pc,
    source_owner,
    redirect_owner,
    owner_capture,
    pre_redirect,
    samples,
    response_before,
    response_after,
    source_observed_after_redirect,
):
    """Prove an old D completed after redirect without reaching its old IFU owner."""
    assert source_pc != recovery_pc, "old and recovery identities must differ"
    assert response_after == response_before + 1, "old pending D did not complete exactly once"
    assert not source_observed_after_redirect, "old source PC was observed after redirect"
    assert source_owner is not None, "missing old FTQ owner"
    assert (
        owner_capture["s2_valid"], owner_capture["s2_ftq_flag"], owner_capture["s2_ftq_value"]
    ) == (1, *tuple(source_owner)), "old request owner identity mismatch"
    assert source_pc in {
        owner_capture["s2_pc"] << 1,
        owner_capture["s2_instr_pc"] << 1,
    }, "old request PC identity mismatch"
    assert redirect_owner is not None, "missing redirect source owner"
    owner_distance = pointer_distance(redirect_owner, source_owner)
    assert 1 <= owner_distance < 64, "backend redirect source was not older than the old MMIO owner"

    assert pre_redirect["uncache_state"] == IFU_WAIT_RESP, "old request was not pending in IFU WAIT_RESP"
    assert pre_redirect["entry_state"] == ENTRY_REFILL_RESP, "old entry was not in REFILL_RESP"
    assert pre_redirect["tl_d_valid"] == 0, "D already arrived before redirect"

    redirects = [sample for sample in samples if sample["backend_redirect"] == 1]
    assert len(redirects) == 1, "expected exactly one backend redirect"
    redirect = redirects[0]
    redirect_cycle = redirect["cycle"]
    assert redirect_cycle > pre_redirect["cycle"], "redirect was not after the before-D point"

    flushes = [
        sample for sample in samples
        if sample["ifu_flush"] == 1 and redirect_cycle <= sample["cycle"] <= redirect_cycle + 1
    ]
    assert flushes, "backend redirect did not flush IFU on its edge or next phase"

    after_redirect = sorted(
        (sample for sample in samples if sample["cycle"] > redirect_cycle),
        key=lambda sample: sample["cycle"],
    )
    d_samples = [sample for sample in after_redirect if sample["tl_d_valid"] == 1]
    assert len(d_samples) == 1, "expected one naturally returned old D after redirect"
    old_d = d_samples[0]
    assert old_d["entry_state"] == ENTRY_REFILL_RESP, "old D did not target the pending entry"
    assert not require_uncache_finish(old_d), "redirected old D raised IFU uncacheFinish"

    invalid_pointer_matches = 0
    for sample in after_redirect:
        assert not require_uncache_finish(sample), "redirected old D raised IFU uncacheFinish"
        old_owner_on_port = (sample["to_ftq_flag"], sample["to_ftq_value"]) == tuple(source_owner)
        if old_owner_on_port and not sample["to_valid"]:
            # IFU assigns the raw FTQ pointer from its S2 block independently of
            # the transaction-valid qualifier. IBuffer consumes it only when
            # io.in.valid is asserted and can enqueue only on an accepted fire.
            invalid_pointer_matches += 1
        assert not (
            old_owner_on_port and sample["to_valid"] and sample["to_ready"]
            and sample["to_enq"] != 0
        ), "old FTQ owner was actually accepted by IBuffer"
        assert not (old_owner_on_port and sample["to_valid"]), (
            "old FTQ owner had a valid IBuffer delivery offer"
        )
        assert not (
            sample["instr_resp_valid"] == 1
            and sample["uncache_state"] == IFU_WAIT_RESP
            and sample["entry_req_addr"] == pre_redirect["entry_req_addr"]
        ), "old InstrUncache response was consumed by a live IFU WAIT_RESP owner"

    assert any(
        sample["cycle"] > old_d["cycle"] and sample["entry_state"] == ENTRY_INVALID
        for sample in samples
    ), "pending InstrUncache entry did not retire after the ignored old response"
    return {
        "source_pc": hex(source_pc),
        "recovery_pc": hex(recovery_pc),
        "source_owner": list(source_owner),
        "redirect_owner": list(redirect_owner),
        "source_owner_distance": owner_distance,
        "redirect_cycle": redirect_cycle,
        "ifu_flush_cycle": flushes[0]["cycle"],
        "old_d_cycle": old_d["cycle"],
        "old_d_consumer": "inactive-owned",
        "old_entry_retired": True,
        "old_source_observed": False,
        "invalid_owner_pointer_residue_ignored": invalid_pointer_matches,
        "canonical_hint_only": True,
        "bin_1103_condition_met": True,
    }
