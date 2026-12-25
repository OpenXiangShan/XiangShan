"""Constrained-random plans for a page-tail RVI fault or cancellation case.

This module is intentionally dependency-free so it can be imported by both a
Frontend DUT test and offline replay tooling.
"""

from __future__ import annotations

import hashlib
import json
import random
from dataclasses import dataclass
from typing import Any


PAGE_SIZE = 0x1000
CNOP = 0x0001
PG_TAIL_OFFSET = PAGE_SIZE - 2
MMIO_PAGE_BASES = (0x1000_1000, 0x1000_2000)

TESTPOINTS = (
    "CCH-IFU-S1BD-020",
    "CCH-IFU-S1BD-022",
    "MMIO-IFU-CROSS-010",
    "NC-IFU-CROSS-009",
    "REC-FRD-UC-002",
)
BINS = ("BIN-922", "BIN-1045", "BIN-1085")

TRIGGER_MODES = ("second_page_fault", "cancel_inflight")
FAULT_KINDS = ("page_fault", "access_fault_pte", "access_fault_pmp")


@dataclass(frozen=True)
class PageTailRviPlan:
    scenario_id: str
    trigger_mode: str
    transport: str
    fault_kind: str | None
    cancel_when: str | None
    cancel_delay: int
    first_pbmt: int
    second_pbmt: int
    va_base: int
    first_page_vpn: int
    second_page_vpn: int
    fault_override_vpn: int | None
    first_pa: int
    second_pa: int
    cross_page_pc: int
    recovery_va: int
    recovery_pa: int
    rvi_imm: int
    rvi_instruction: int
    recovery_imm: int
    recovery_instruction: int
    uncache_latency: int
    mmio_latency: int
    ptw_latency: int
    ptw_latency_max: int
    ptw_seed: int
    payload: bytes
    expected_result: str
    expected_exception: int | None
    expected_event: str
    base_seed: int
    seed: int

    @property
    def first_beat_pa(self) -> int:
        return self.first_pa + (PG_TAIL_OFFSET & ~0x7)

    @property
    def second_page_beat_pa(self) -> int:
        return self.second_pa

    @property
    def payload_sha256(self) -> str:
        return hashlib.sha256(self.payload).hexdigest()

    def effective_stimulus(self) -> dict[str, Any]:
        """Return only fields that change the exercised stimulus."""
        stimulus: dict[str, Any] = {
            "trigger_mode": self.trigger_mode,
            "transport": self.transport,
            "first_pbmt": self.first_pbmt,
            "second_pbmt": self.second_pbmt,
            "va_base": self.va_base,
            "first_page_vpn": self.first_page_vpn,
            "second_page_vpn": self.second_page_vpn,
            "fault_override_vpn": self.fault_override_vpn,
            "first_pa": self.first_pa,
            "second_pa": self.second_pa,
            "cross_page_pc": self.cross_page_pc,
            "rvi_imm": self.rvi_imm,
            "rvi_instruction": self.rvi_instruction,
            "fetch_latency": (
                self.mmio_latency
                if self.transport == "mmio"
                else self.uncache_latency
            ),
            "ptw_latency": self.ptw_latency,
            "ptw_latency_max": self.ptw_latency_max,
            "ptw_seed": self.ptw_seed,
            "payload_sha256": self.payload_sha256,
            "expected_event": self.expected_event,
            "expected_exception": self.expected_exception,
        }
        if self.trigger_mode == "second_page_fault":
            stimulus["fault_kind"] = self.fault_kind
        else:
            stimulus.update(
                {
                    "cancel_when": self.cancel_when,
                    "cancel_delay": self.cancel_delay,
                    "recovery_va": self.recovery_va,
                    "recovery_pa": self.recovery_pa,
                    "recovery_imm": self.recovery_imm,
                    "recovery_instruction": self.recovery_instruction,
                }
            )
        return stimulus

    @property
    def effective_stimulus_sha256(self) -> str:
        encoded = json.dumps(
            self.effective_stimulus(), sort_keys=True, separators=(",", ":")
        )
        return hashlib.sha256(encoded.encode("utf-8")).hexdigest()

    def record_parameters(self) -> dict[str, Any]:
        """Produce the JSON-serializable payload passed to record_scenario."""
        stimulus = self.effective_stimulus()
        expected_path = (
            "fault" if self.trigger_mode == "second_page_fault" else "uncache_recovery"
        )
        return {
            "scenario_id": self.scenario_id,
            "pc": self.cross_page_pc,
            "va": self.va_base,
            "pa": self.first_pa,
            "payload_sha256": self.payload_sha256,
            "program_sha256": self.payload_sha256,
            "payload_size": len(self.payload),
            "trigger_mode": self.trigger_mode,
            "transport": self.transport,
            "fault_kind": self.fault_kind,
            "cancel_when": self.cancel_when,
            "cancel_delay": self.cancel_delay,
            "va_base": self.va_base,
            "first_page_vpn": self.first_page_vpn,
            "second_page_vpn": self.second_page_vpn,
            "fault_override_vpn": self.fault_override_vpn,
            "first_pa": self.first_pa,
            "second_pa": self.second_pa,
            "cross_page_pc": self.cross_page_pc,
            "recovery_va": self.recovery_va,
            "recovery_pa": self.recovery_pa,
            "rvi_imm": self.rvi_imm,
            "rvi_instruction": self.rvi_instruction,
            "recovery_imm": self.recovery_imm,
            "recovery_instruction": self.recovery_instruction,
            "uncache_latency": self.uncache_latency,
            "mmio_latency": self.mmio_latency,
            "ptw_latency": self.ptw_latency,
            "ptw_latency_max": self.ptw_latency_max,
            "ptw_seed": self.ptw_seed,
            "expected_path": expected_path,
            "declared_expected_path": expected_path,
            "oracle_expected_outcome": {
                "expected_path": expected_path,
                "fault": self.fault_kind,
                "exception": self.expected_exception,
                "event": self.expected_event,
            },
            "effective_stimulus": stimulus,
            "effective_stimulus_sha256": self.effective_stimulus_sha256,
            "testpoints": list(TESTPOINTS),
            "bins": list(BINS),
        }


def _rvi_addi_x0_x0(immediate: int) -> int:
    if not 0 <= int(immediate) <= 0x7FF:
        raise ValueError("RVI test immediate must be a non-negative 11-bit value")
    return (int(immediate) << 20) | 0x0000_0013


def _cancel_payload(rvi_instruction: int) -> bytes:
    payload = bytearray(
        int(CNOP).to_bytes(2, "little") * ((2 * PAGE_SIZE) // 2)
    )
    payload[PG_TAIL_OFFSET : PG_TAIL_OFFSET + 4] = rvi_instruction.to_bytes(
        4, "little"
    )
    return bytes(payload)


def _fault_payload(rvi_instruction: int) -> bytes:
    return rvi_instruction.to_bytes(4, "little") + (
        int(CNOP).to_bytes(2, "little") * 32
    )


def build_plan(
    rng: random.Random, *, base_seed: int, seed: int
) -> PageTailRviPlan:
    """Build one bounded-random plan from the standard scenario_rng stream."""
    if not isinstance(rng, random.Random):
        raise TypeError("build_plan requires a random.Random instance")

    trigger_mode = rng.choice(TRIGGER_MODES)
    transport = rng.choice(("mmio", "nc"))
    fault_kind = rng.choice(FAULT_KINDS) if trigger_mode == "second_page_fault" else None
    cancel_when = "second_response_pending" if trigger_mode == "cancel_inflight" else None

    # Keep every mapping canonical and page-aligned while changing both virtual
    # and physical placement between seeds. Recovery uses a disjoint 16 KiB slot.
    va_base = 0x4000_0000 + rng.randrange(0x0000, 0x3E00) * 0x1_0000
    recovery_slot = rng.randrange(1, 4)
    recovery_va = va_base + recovery_slot * 0x1_0000
    phys_slots = rng.sample(range(0x0000, 0x0E00), 2)
    recovery_pa = 0x8000_0000 + phys_slots[1] * 0x4000
    if transport == "mmio":
        first_pa = rng.choice(MMIO_PAGE_BASES)
    else:
        first_pa = 0x8000_0000 + phys_slots[0] * 0x4000

    rvi_imm = rng.randrange(0, 0x800)
    recovery_imm = (rvi_imm + rng.randrange(1, 0x800)) & 0x7FF
    rvi_instruction = _rvi_addi_x0_x0(rvi_imm)
    recovery_instruction = _rvi_addi_x0_x0(recovery_imm)

    uncache_latency = rng.randint(80, 120)
    mmio_latency = rng.randint(80, 120)
    ptw_latency = rng.randint(1, 7)
    ptw_latency_max = ptw_latency + rng.randint(1, 5)
    ptw_seed = int(seed) & 0x7FFF_FFFF
    cancel_delay = rng.randint(0, 6)

    pbmt = 2 if transport == "mmio" else 1
    cross_page_pc = va_base + PG_TAIL_OFFSET
    first_page_vpn = va_base >> 12
    second_page_vpn = first_page_vpn + 1
    second_pa = first_pa + PAGE_SIZE

    if trigger_mode == "second_page_fault":
        payload = _fault_payload(rvi_instruction)
        expected_exception = 1 if fault_kind == "page_fault" else 3
        expected_result = (
            "page_fault" if fault_kind == "page_fault" else "access_fault"
        )
        expected_event = f"second_page_{fault_kind}_at_page_tail_rvi_pc"
    else:
        payload = _cancel_payload(rvi_instruction)
        expected_exception = None
        expected_result = "cancel_then_cacheable_recovery"
        expected_event = "second_response_pending_cancel_then_recovery"

    scenario_id = (
        f"{trigger_mode}-{transport}-{fault_kind or cancel_when}-"
        f"s{int(base_seed)}-d{int(seed) & 0xFFFFFFFF:08x}"
    )
    fault_override_vpn = (
        second_page_vpn
        if trigger_mode == "second_page_fault"
        and fault_kind in {"page_fault", "access_fault_pte"}
        else None
    )
    return PageTailRviPlan(
        scenario_id=scenario_id,
        trigger_mode=trigger_mode,
        transport=transport,
        fault_kind=fault_kind,
        cancel_when=cancel_when,
        cancel_delay=cancel_delay,
        first_pbmt=pbmt,
        second_pbmt=pbmt,
        va_base=va_base,
        first_page_vpn=first_page_vpn,
        second_page_vpn=second_page_vpn,
        fault_override_vpn=fault_override_vpn,
        first_pa=first_pa,
        second_pa=second_pa,
        cross_page_pc=cross_page_pc,
        recovery_va=recovery_va,
        recovery_pa=recovery_pa,
        rvi_imm=rvi_imm,
        rvi_instruction=rvi_instruction,
        recovery_imm=recovery_imm,
        recovery_instruction=recovery_instruction,
        uncache_latency=uncache_latency,
        mmio_latency=mmio_latency,
        ptw_latency=ptw_latency,
        ptw_latency_max=ptw_latency_max,
        ptw_seed=ptw_seed,
        payload=payload,
        expected_result=expected_result,
        expected_exception=expected_exception,
        expected_event=expected_event,
        base_seed=int(base_seed),
        seed=int(seed),
    )


__all__ = [
    "BINS",
    "CNOP",
    "FAULT_KINDS",
    "MMIO_PAGE_BASES",
    "PAGE_SIZE",
    "PG_TAIL_OFFSET",
    "PageTailRviPlan",
    "TESTPOINTS",
    "TRIGGER_MODES",
    "build_plan",
]
