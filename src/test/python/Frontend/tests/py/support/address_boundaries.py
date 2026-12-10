"""Architectural address boundaries: real fetches, ITLB prechecks and delivery.

The low bootstrap computes x6 before JALR. Its backend resolution enters the
boundary through the public 51-bit redirect port, preserving the guard bit.
No PTW fault response or backend exception is injected for an invalid address.
"""

from __future__ import annotations

import json
from dataclasses import replace
from pathlib import Path

import pytest

from env.core.transactions import BackendRedirectClass
from env.runtime.frontend_init import FrontendInitConfig, InitCallback, WritePmp, WritePma, initialize_frontend
from env.sequences import TranslationPte, TranslationScenario, TranslationScenarioBuilder
from tests.py.support.dut_support import read_dut_signal, wait_until
from tests.py.support.translation_faults import (
    _assert_fault_ftq_identity, _capture_cfvec_deliveries, _capture_gpaddr_writes,
)
from tests.py.support.translation_scenarios import executable_napot_entry


_MASK64 = (1 << 64) - 1
_PC_MASK = (1 << 50) - 1
_GUARD_MASK = (1 << 51) - 1
_BOOT = 0x1000_1000
_TARGET_PA = 0x8040_0000
_RECOVERY = _BOOT + 0x1040
_JALR = 0x0003_0067
_CJ_SELF = 0xA001
_CONTEXTS = {
    "nv39": (0, 8, 0, 0), "nv48": (0, 9, 0, 0),
    "vs39": (1, 0, 8, 0), "vs48": (1, 0, 9, 0),
    "g39": (1, 0, 0, 8), "g48": (1, 0, 0, 9),
    "bare": (0, 0, 0, 0),
}


def _param(context, target, tp, label):
    return pytest.param(context, target & _MASK64, id=f"{context}-{label}", marks=pytest.mark.funcov_tps(tp))


_LEGAL = (
    *(
        _param(context, target, tp, label)
        for context, bits, tp in (
            ("nv39", 38, "TP-B4FB01B4169A"), ("nv48", 47, "TP-8207CF380B03"),
            ("vs39", 38, "TP-5080B332870A"), ("vs48", 47, "TP-5E05367B86C9"),
        )
        for label, target in (("positive-end", (1 << bits) - 2), ("negative-start", -(1 << bits)))
    ),
    *(
        _param(context, target, tp, label)
        for context, bits, tp in (("g39", 41, "TP-DFF523ACD202"), ("g48", 50, "TP-F2167D2D47B2"))
        for label, target in (("high-bit", 1 << (bits - 1)), ("positive-end", (1 << bits) - 2))
    ),
    _param("bare", (1 << 48) - 2, "TP-221447C93839", "physical-end"),
)
_INVALID = (
    *(
        _param(context, target, tp, label)
        for context, bits, tp in (
            ("nv39", 38, "TP-47EF1696CD94"), ("nv48", 47, "TP-38E2B90B86C8"),
            ("vs39", 38, "TP-103462209501"), ("vs48", 47, "TP-D59368BF11C7"),
        )
        for label, target in (("positive-overflow", 1 << bits), ("negative-overflow", -(1 << bits) - 2))
    ),
    *(
        _param(context, (1 << bits) + offset, tp, f"overflow-{placement}")
        for context, bits, tp in (
            ("g39", 41, "TP-D7130E4FCF0D"), ("g48", 50, "TP-8DDDD50578EF"),
            ("bare", 48, "TP-F9DED559E3D3"),
        )
        for placement, offset in (("page-start", 0), ("page-interior", 0x20))
    ),
)
_CROSS = (
    _param("nv39", (1 << 38) - 2, "TP-F36E94D0F3E3", "cross-rvi"),
    _param("nv48", (1 << 47) - 2, "TP-F45B0713412C", "cross-rvi"),
    _param("g39", (1 << 41) - 2, "TP-A6568DB900CC", "cross-rvi"),
    _param("g48", (1 << 50) - 2, "TP-1D52D924DC83", "cross-rvi"),
)


def _bootstrap(target):
    # RV64 x6 = (((top_nibble << 4) | next_nibble) ...), modulo 2**64.
    digits = [int(nibble, 16) for nibble in f"{target:016x}"]
    words = [(digits[0] << 20) | (6 << 7) | 0x13]
    for digit in digits[1:]:
        words.extend((0x0043_1313, (digit << 20) | 0x0003_6313))  # slli / ori x6
    source = _BOOT + 4 * len(words)
    words.append(_JALR)
    return b"".join(word.to_bytes(4, "little") for word in words), source


class _Witness:
    def __init__(self, env):
        self.env = env
        self.requests = []
        self.responses = []
        self.held = []
        self.halves = []
        self.deliveries = _capture_cfvec_deliveries(env, accepted_only=True)
        self.ptw_requests = []
        self.inputs = {}
        self.gpa_writes = _capture_gpaddr_writes(env)
        # Resolve required probes before starting any scenario. Cache handles,
        # never cycle values, and sample the whole transaction pre-drive.
        self.read("inner_itlb.io_requestor_0_req_bits_fullva")
        self.read("inner_itlb.req_out_0_fullva")
        env.register_pre_drive_cycle_observer(self.capture)

    def read(self, name):
        return read_dut_signal(self.env, name, required=True, wide=True)

    def capture(self, cycle, env):
        if int(env.dut.reset.value):
            return
        assert not env.get_errors(), env.get_errors()[:4]
        read = self.read
        if int(env.ptw_if.req_0_valid.value) and int(env.ptw_if.req_0_ready.value):
            self.ptw_requests.append((cycle, int(env.ptw_if.req_0_bits_vpn.value)))
        if read("inner_itlb.io_requestor_0_req_valid"):
            self.requests.append({
                "cycle": cycle, "va": read("inner_itlb.io_requestor_0_req_bits_fullva"),
                "pre": tuple(read(f"inner_itlb.preCheck_prepare.io_resp_preFault_{kind}") for kind in ("pf", "gpf", "af")),
            })
        if read("Frontend_top.Frontend.inner_icache.prefetcher.tlbValidPulse"):
            self.responses.append({
                "cycle": cycle, "va": read("inner_itlb.req_out_0_fullva"),
                "miss": read("inner_itlb.io_requestor_0_resp_bits_miss"),
                "fault": tuple(read(f"inner_itlb.io_requestor_0_resp_bits_excp_0_{kind}_instr") for kind in ("pf", "gpf", "af")),
                "pa": read("inner_itlb.io_requestor_0_resp_bits_paddr_0"),
                "gpa": read("inner_itlb.io_requestor_0_resp_bits_gpaddr_0"),
                "nonleaf": read("inner_itlb.io_requestor_0_resp_bits_isForVSnonLeafPTE"),
                "ftq": (
                    read("Frontend_top.Frontend.inner_icache.prefetcher.s1_req_0_ftqIdx_flag"),
                    read("Frontend_top.Frontend.inner_icache.prefetcher.s1_req_0_ftqIdx_value"),
                ),
            })
        if read("inner_ifu.s1_prevEndHalfRviInfo_valid"):
            self.halves.append((read("inner_ifu.s1_prevEndHalfRviInfo_bits_pc_addr") << 1,
                                read("inner_ifu.s1_prevEndHalfRviInfo_bits_data")))
        if read("inner_ifu.io_toIBuffer_valid") and not read("inner_ifu.io_toIBuffer_ready"):
            self.held.append({
                "cycle": cycle,
                "pc": read("inner_ifu.s2_fetchBlock_0_startVAddr_addr") << 1,
                "ftq": (read("inner_ifu.s2_fetchBlock_0_ftqIdx_flag"), read("inner_ifu.s2_fetchBlock_0_ftqIdx_value")),
                "gpa": read("inner_ifu.s2_icacheMeta_0_gpAddr_addr") << 1,
                "way_valid": read("Frontend_top.Frontend.inner_icache.wayLookup.exceptionEntry_valid"),
                "way_gpa": read("Frontend_top.Frontend.inner_icache.wayLookup.exceptionEntry_bits_gpAddr_addr") << 1,
                "flush": read("inner_ifu.s2_flush"),
            })

    def persist(self):
        path = Path(self.env.waveform_path).with_suffix(".address-boundary.json")
        path.write_text(json.dumps({
            "inputs": self.inputs, "requests": self.requests, "responses": self.responses,
            "ptw_requests": self.ptw_requests, "deliveries": self.deliveries,
            "held": self.held, "halves": self.halves, "gpa_writes": self.gpa_writes,
        }, indent=2) + "\n")

    def target_deliveries(self, target):
        return [r for r in self.deliveries if r["pc"] == (target & _PC_MASK)]

    def diagnostics(self):
        return {"requests": self.requests[-8:], "responses": self.responses[-8:],
                "deliveries": self.deliveries[-8:], "held": self.held[-4:],
                "errors": self.env.get_errors()}


@pytest.fixture
def boundary_witness(env):
    witness = _Witness(env)
    try:
        yield witness
    finally:
        witness.persist()


def _prepare(env, witness, context, target, *, cross=False, pressure=False):
    virt, satp, vsatp, hgatp = _CONTEXTS[context]
    mode = "sv48" if 9 in (satp, vsatp) else "sv39"
    mode = "bare" if context in ("g39", "g48", "bare") else mode
    entry = target - 62 if cross else target
    boot, source = _bootstrap(entry)
    env.load_program(boot + b"\x01\x00" * 256, _BOOT)
    env.load_program(b"\x01\x00" * 16 + _CJ_SELF.to_bytes(2, "little"), _RECOVERY)
    pa = (target & ((1 << 48) - 1)) if context == "bare" else _TARGET_PA + (target & 0xFFF)
    if cross:
        from tests.py.support.cross_page_cases import _cross_page_program

        # Reuse the existing RVI layout; only its first, legal page is backed.
        payload, _ = _cross_page_program(entry)
        payload = payload[:target + 2 - entry]
    elif pressure:
        # 54 C.NOPs fill IBuffer plus output slots before the faulting target.
        jal = (0x24 << 20) | 0x6F
        payload = b"\x01\x00" * 54 + jal.to_bytes(4, "little")
    else:
        payload = _CJ_SELF.to_bytes(2, "little")
    bits = {"nv39": 38, "nv48": 47, "vs39": 38, "vs48": 47,
            "g39": 41, "g48": 50, "bare": 48}[context]
    if context.startswith(("nv", "vs")):
        invalid = not TranslationScenarioBuilder._is_canonical(entry, bits + 1)
        fault = "page_fault"
    else:
        invalid = entry >= (1 << bits)
        fault = "access_fault" if context == "bare" else "guest_fault"
    regions = ((_BOOT & ~0x1FFF, 0x2000), (pa & ~0xFFF, 0x1000), (_RECOVERY & ~0xFFF, 0x1000))
    scenario = TranslationScenario(
        scenario_id=f"address-boundary-{context}-{target:x}", va=entry, pa=pa - (target - entry),
        payload=payload, mode=mode, stage2_mode="sv48" if hgatp == 9 else "sv39",
        s2xlate=2 if hgatp else 1 if virt else 0, priv_virt=virt,
        s2_pte=TranslationPte(u=1), address_precheck_fault=fault if invalid else None,
        expected_path="fault" if invalid else "cacheable", expected_result=fault if invalid else "normal",
        pmp_entries=tuple(executable_napot_entry("pmp", base, size=size, index=i)
                          for i, (base, size) in enumerate(regions)),
        pma_entries=tuple(executable_napot_entry("pma", base, size=size, index=i, cacheable=True)
                          for i, (base, size) in enumerate(regions)),
    )

    def context_before_release(active_env):
        state = TranslationScenarioBuilder(active_env).build(replace(scenario, pmp_entries=(), pma_entries=()))
        witness.inputs["expected_outcome"] = state.expected_outcome
        mapping = active_env.page_table.map_stage2_page if hgatp else active_env.page_table.map_page
        for address in (_BOOT, _RECOVERY):
            mapping(address >> 12, address >> 12, v=1, r=1, x=1, a=1, u=int(bool(hgatp)))
        active_env.flow_checker.set_translation_context(s2xlate=scenario.s2xlate, priv_imode=1)

    initialize_frontend(env, FrontendInitConfig(
        reset_vector=_BOOT, bare_mode=mode == "bare", reset_cycles=20,
        before_release=(InitCallback(context_before_release),),
        after_reset=tuple(WritePmp(e.index, e.config, e.addr, e.size, settle_cycles=4)
                          for e in scenario.pmp_entries)
                    + tuple(WritePma(e.index, e.config, e.addr, e.size, settle_cycles=4)
                            for e in scenario.pma_entries),
    ))
    env.backend_model.resolve_min_delay = env.backend_model.resolve_max_delay = 256
    env.backend_model.commit_min_delay = env.backend_model.commit_max_delay = 256
    wait_until(env, lambda: any(r["pc"] == source for r in witness.deliveries),
               max_cycles=3000, label="bootstrap JALR", diagnostics=witness.diagnostics)
    assert any(int(obs.pc) == source and int(obs.instr) == _JALR for obs in env.monitor.observations)
    witness.inputs.update(context=context, target=target, pa=pa, cross_rvi=cross, backpressure=pressure)
    env._emit_event("translation.address_boundary", witness.inputs)
    _redirect(env, witness, source, entry)
    if pressure:
        env.backend_model.set_can_accept(0)
    return witness, pa


def _redirect(env, witness, source, target, *, trap=False):
    record = witness.target_deliveries(source)[-1]
    env.backend_model.inject_redirect_from_cfvec(
        source_pc=source & _PC_MASK, source_ftq_flag=record["ftq_flag"],
        source_ftq_value=record["ftq_value"], source_ftq_offset=record["ftq_offset"],
        target_pc=target & _PC_MASK, guarded_target=target & _GUARD_MASK,
        reason="address-boundary-trap" if trap else "address-boundary-jalr",
        level=int(trap), delay_cycles=0,
        redirect_class=BackendRedirectClass.TRAP_HANDLER if trap else BackendRedirectClass.CONTROL_FLOW,
    )
    driven = []

    def observe_redirect(cycle, active_env):
        port = active_env.backend_to_ftq_if
        if not int(port.redirect_valid.value) or driven:
            return
        assert int(port.redirect_bits_ftq_idx_flag.value) == record["ftq_flag"]
        assert int(port.redirect_bits_ftq_idx_value.value) == record["ftq_value"]
        assert not any(int(getattr(port, f"redirect_bits_backend_{kind}").value) for kind in ("ipf", "igpf", "iaf"))
        assert int(port.redirect_bits_target.value) == target & _GUARD_MASK
        driven.append(cycle)

    env.register_cycle_observer(observe_redirect)
    wait_until(env, lambda: bool(driven), max_cycles=32, label="source-bound boundary redirect")


def _check_translation(witness, address, fault):
    # The 51-bit GuardedPc is sign-extended at the ITLB input. GPA responses
    # must separately zero-extend the retained address bits.
    raw = address & _GUARD_MASK
    fullva = raw | ((_MASK64 ^ _GUARD_MASK) if raw & (1 << 50) else 0)
    requests = [r for r in witness.requests if r["va"] == fullva]
    responses = [r for r in witness.responses if r["va"] == fullva]
    assert requests and responses, witness.diagnostics()
    expected = {0: (0, 0, 0), 12: (1, 0, 0), 20: (0, 1, 0), 1: (0, 0, 1)}[fault]
    assert all(r["pre"] == expected for r in requests), requests
    assert all(r["fault"] == expected and not r["miss"] for r in responses), responses
    if fault == 20:
        assert all(r["gpa"] == raw and r["nonleaf"] == 0 for r in responses), responses
    return responses


def _finish_fault(env, witness, context, instruction_pc, fault_address, *, cross):
    bit = 20 if context in ("g39", "g48") else 1 if context == "bare" else 12
    wait_until(env, lambda: bool(witness.target_deliveries(instruction_pc)), max_cycles=4000,
               label="boundary exception delivery", diagnostics=witness.diagnostics)
    responses = _check_translation(witness, fault_address, bit)
    targets = witness.target_deliveries(instruction_pc)
    _assert_fault_ftq_identity(
        witness.deliveries, pc=instruction_pc & _PC_MASK,
        expected_fault={12: "instruction_page_fault", 20: "instruction_guest_page_fault",
                        1: "instruction_access_fault"}[bit], cross_page=cross,
    )
    identities = {(r["ftq_flag"], r["ftq_value"]) for r in targets}
    if not cross:
        assert identities.issubset({r["ftq"] for r in responses}), (targets, responses)
    response_cycle = min(r["cycle"] for r in responses)
    writes = [r for r in witness.gpa_writes if r["cycle"] >= response_cycle
              and r["waddr"] in {identity[1] for identity in identities}]
    if bit == 20:
        assert writes and all(r["gpaddr"] == (fault_address & _GUARD_MASK)
                              and not r["is_for_vs_nonleaf_pte"] for r in writes), writes
    else:
        assert not writes, writes
    delivered = len(targets)
    env.step(32)
    assert len(witness.target_deliveries(instruction_pc)) == delivered, witness.diagnostics()
    # Younger speculative output can precede backend trap recovery. Neither
    # this instruction nor the address obtained by dropping its overflow bit
    # may become a normal instruction delivery.
    bits = {"nv39": 39, "nv48": 48, "vs39": 39, "vs48": 48,
            "g39": 41, "g48": 50, "bare": 48}[context]
    alias = fault_address & ((1 << bits) - 1)
    if context.startswith(("nv", "vs")) and alias & (1 << (bits - 1)):
        alias |= _PC_MASK ^ ((1 << bits) - 1)
    forbidden = {instruction_pc & _PC_MASK, alias}
    assert not [r for r in witness.deliveries
                if r["pc"] in forbidden and not r["exception_bits"]]
    assert not env.get_errors()
