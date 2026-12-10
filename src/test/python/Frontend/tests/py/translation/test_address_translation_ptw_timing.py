from __future__ import annotations

import os
import json
from pathlib import Path

import pytest

from env.sequences import (
    TranslationPte,
    TranslationScenario,
    TranslationScenarioPhase,
    TranslationScenarioSequence,
    TranslationSectorLane,
)
from env.support import record_scenario, scenario_rng
from tests.py.support.translation_context_switch import _context_entry
from tests.py.support.translation_faults import assert_exact_oracle_fault
from tests.py.support.translation_scenarios import executable_napot_entry
from tests.py.translation.support import randomize_ptw_timing, relocate_translation_entry


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_VA = 0x8020_0F00
_GPA = 0x8060_0F00
_PA = 0x8040_0F00
_PAGE_SIZE = 0x1000
_PAYLOAD = b"\x13\x00\x00\x00" * 512


def _randomize_ptw_timing(
    env,
    scenario: TranslationScenario,
    expected_fault: str | None,
) -> TranslationScenario:
    scenario_key = f"zhaoxinran/translation/ptw-timing/{scenario.scenario_id}"
    base_seed, seed, rng = scenario_rng(scenario_key)
    entry, _, _ = _context_entry(scenario_key)
    relocated = relocate_translation_entry(scenario, entry, s1_ppn_delta=(entry.pa - scenario.pa) >> 12)
    randomized = randomize_ptw_timing(relocated, rng, seed=seed, latency_limit=4)
    record_scenario(
        env,
        scenario_key,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "scenario_id": scenario.scenario_id,
            "va": randomized.va,
            "pa": randomized.pa,
            "gpa": randomized.gpa,
            "translation_mode": scenario.mode,
            "stage2_mode": scenario.stage2_mode,
            "s2xlate": scenario.s2xlate,
            "latency": randomized.ptw_response_latency,
            "latency_max": randomized.ptw_response_latency_max,
            "ready_strategy": scenario.ptw_req_ready_strategy,
            "ready_high_cycles": randomized.ptw_req_ready_high_cycles,
            "ready_low_cycles": randomized.ptw_req_ready_low_cycles,
            "expected_path": scenario.expected_path,
            "expected_fault": expected_fault,
        },
    )
    return randomized


def _scenario(
    scenario_id: str,
    *,
    with_physical_permissions: bool = True,
    physical_cacheable: bool = True,
    **kwargs,
) -> TranslationScenario:
    pmp_entries = pma_entries = ()
    if with_physical_permissions:
        page_base = _PA & ~(_PAGE_SIZE - 1)
        pmp_entries = (executable_napot_entry("pmp", page_base, size=0x2000),)
        pma_entries = (executable_napot_entry("pma", page_base, size=0x2000, cacheable=physical_cacheable),)
    return TranslationScenario(
        scenario_id=scenario_id,
        va=_VA,
        pa=_PA,
        payload=_PAYLOAD,
        page_count=2,
        pmp_entries=pmp_entries,
        pma_entries=pma_entries,
        **kwargs,
    )


_TIMING_CASES = (
    pytest.param(
        _scenario(
            "translation-ptw-only-stage2-latency",
            mode="bare",
            stage2_mode="sv39",
            s2xlate=2,
            priv_virt=1,
            ptw_response_latency=2,
            ptw_response_latency_max=7,
            ptw_response_seed=0x5A390031,
        ),
        None,
        id="only-stage2-latency",
    ),
    pytest.param(
        _scenario(
            "translation-ptw-all-stage-periodic-ready",
            mode="sv39",
            stage2_mode="sv39",
            s2xlate=3,
            gpa=_GPA,
            s1_pte=TranslationPte(asid=5, vmid=7),
            s2_pte=TranslationPte(vmid=7),
            vsatp_asid=5,
            hgatp_vmid=7,
            priv_virt=1,
            ptw_req_ready_strategy="periodic",
            ptw_req_ready_high_cycles=1,
            ptw_req_ready_low_cycles=2,
        ),
        None,
        id="all-stage-periodic-ready",
    ),
    pytest.param(
        _scenario(
            "translation-ptw-superpage-latency",
            mode="sv39",
            s1_pte=TranslationPte(level=1),
            ptw_response_latency=3,
            ptw_response_latency_max=7,
            ptw_response_seed=0x5A390033,
        ),
        None,
        id="superpage-latency",
    ),
    pytest.param(
        _scenario(
            "translation-ptw-uncache-latency",
            mode="sv39",
            physical_cacheable=False,
            ptw_response_latency=3,
            ptw_response_latency_max=7,
            ptw_response_seed=0x5A390034,
        ),
        None,
        id="uncache-latency",
    ),
    pytest.param(
        _scenario(
            "translation-ptw-sector-periodic-ready",
            mode="sv39",
            s1_sector_lanes=(TranslationSectorLane(lane=1, ppn=(_PA >> 12) + 1),),
            ptw_req_ready_strategy="periodic",
            ptw_req_ready_high_cycles=1,
            ptw_req_ready_low_cycles=2,
        ),
        None,
        id="sector-periodic-ready",
    ),
    pytest.param(
        _scenario(
            "translation-ptw-only-stage2-gpf-latency",
            mode="bare",
            stage2_mode="sv39",
            s2xlate=2,
            priv_virt=1,
            s2_gpf=1,
            expected_path="fault",
            expected_result="guest_fault",
            with_physical_permissions=False,
            ptw_response_latency=4,
            ptw_response_latency_max=7,
            ptw_response_seed=0x5A390032,
        ),
        "instruction_guest_page_fault",
        id="only-stage2-gpf-latency",
    ),
    pytest.param(
        _scenario(
            "translation-ptw-all-stage-gaf-periodic-ready",
            mode="sv39",
            stage2_mode="sv39",
            s2xlate=3,
            gpa=_GPA,
            s1_pte=TranslationPte(asid=5, vmid=7),
            s2_pte=TranslationPte(vmid=7),
            vsatp_asid=5,
            hgatp_vmid=7,
            priv_virt=1,
            s2_gaf=1,
            expected_path="fault",
            expected_result="access_fault",
            with_physical_permissions=False,
            ptw_req_ready_strategy="periodic",
            ptw_req_ready_high_cycles=1,
            ptw_req_ready_low_cycles=2,
        ),
        "instruction_access_fault",
        id="all-stage-gaf-periodic-ready",
    ),
    *(
        pytest.param(
            _scenario(
                f"translation-ptw-all-stage-{s1_name}-with-{s2_name}-timing",
                mode="sv39",
                stage2_mode="sv39",
                s2xlate=3,
                gpa=_GPA,
                s1_pte=TranslationPte(asid=5, vmid=7),
                s2_pte=TranslationPte(vmid=7),
                vsatp_asid=5,
                hgatp_vmid=7,
                priv_virt=1,
                s1_pf=int(s1_name == "response-page"),
                s1_af=int(s1_name == "response-access"),
                s2_gpf=int(s2_name == "guest-page"),
                s2_gaf=int(s2_name == "guest-access"),
                expected_path="fault",
                expected_result=expected_result,
                with_physical_permissions=False,
                ptw_response_latency=2,
                ptw_response_latency_max=5,
                ptw_response_seed=seed,
                ptw_req_ready_strategy="periodic",
                ptw_req_ready_high_cycles=1,
                ptw_req_ready_low_cycles=2,
            ),
            expected_fault,
            id=f"all-stage-{s1_name}-with-{s2_name}-timing",
        )
        for s1_name, s1_expected_result, s1_expected_fault in (
            ("response-page", "page_fault", "instruction_page_fault"),
            ("response-access", "access_fault", "instruction_access_fault"),
        )
        for s2_name, expected_result, expected_fault, seed in (
            ("leaf", s1_expected_result, s1_expected_fault, 0x5A390041),
            ("guest-page", s1_expected_result, s1_expected_fault, 0x5A390042),
            ("guest-access", "access_fault", "instruction_access_fault", 0x5A390043),
        )
    ),
)


@pytest.mark.parametrize("scenario,expected_fault", _TIMING_CASES)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_ptw_timing_by_translation_stage(
    env,
    scenario: TranslationScenario,
    expected_fault: str | None,
) -> None:
    scenario = _randomize_ptw_timing(env, scenario, expected_fault)
    key = f"zhaoxinran/translation/ptw-timing/{scenario.scenario_id}/handshake"
    base_seed, seed, rng = scenario_rng(key)
    hold_cycles = rng.randint(3, 12) if scenario.ptw_req_ready_strategy == "periodic" else 0
    record_scenario(env, key, base_seed=base_seed, seed=seed, parameters={"initial_hold_cycles": hold_cycles})
    blocked = []
    requests = []
    responses = {}
    response_at_edge = {}
    released = not hold_cycles

    def before_drive(cycle, active):
        if not released:
            active.ptw_agent.ready_strategy = "periodic"
            active.ptw_agent.ready_high_cycles = 0
            active.ptw_agent.ready_low_cycles = 1
        response_at_edge.update(
            valid=int(active.ptw_if.resp_valid.value),
            expectation=active.ptw_agent.get_last_drive_expectation(),
        )

    def observe(cycle, active):
        nonlocal released
        if int(active.dut.reset.value):
            return
        sampled = active.monitor.ptw_agent_input_snapshot
        assert sampled is not None and sampled.cycle == cycle
        if sampled.req_valid and not sampled.req_ready and not released:
            blocked.append({"cycle": cycle, "vpn": sampled.req_vpn,
                            "s2xlate": sampled.req_s2xlate, "get_gpa": sampled.req_get_gpa})
            if len(blocked) == hold_cycles:
                released = True
                active.ptw_agent.ready_high_cycles = scenario.ptw_req_ready_high_cycles
                active.ptw_agent.ready_low_cycles = scenario.ptw_req_ready_low_cycles
        if sampled.req_valid and sampled.req_ready:
            requests.append({"cycle": cycle, "vpn": sampled.req_vpn,
                             "s2xlate": sampled.req_s2xlate, "get_gpa": sampled.req_get_gpa})
        driven = response_at_edge["expectation"]
        if response_at_edge["valid"] and driven is not None:
            responses.setdefault(driven["sequence_id"], {"observed_cycle": cycle, **driven})

    env.register_pre_drive_cycle_observer(before_drive)
    env.register_cycle_observer(observe)
    sequence = TranslationScenarioSequence(
        actions=(
            TranslationScenarioPhase(
                scenario=scenario,
                page_indexes=(0,) if expected_fault is not None else None,
            ),
        )
    )
    sequence.initialize_first_phase(env)
    phases = [record for record in sequence.run(env) if record["kind"] == "phase"]

    assert len(phases) == 1
    assert requests and responses
    if hold_cycles:
        assert len(blocked) == hold_cycles
        assert [sample["cycle"] for sample in blocked] == list(range(blocked[0]["cycle"], blocked[0]["cycle"] + hold_cycles))
        assert {(sample["vpn"], sample["s2xlate"], sample["get_gpa"]) for sample in blocked} == {
            (requests[0]["vpn"], requests[0]["s2xlate"], requests[0]["get_gpa"]),
        }
        assert requests[0]["cycle"] > blocked[-1]["cycle"]
        assert env.ptw_agent.req_blocked_cycles >= hold_cycles
    first_response = next(iter(responses.values()))
    assert (first_response["vpn"], first_response["s2xlate"], first_response["get_gpa"]) == (
        requests[0]["vpn"], requests[0]["s2xlate"], requests[0]["get_gpa"],
    )
    observed_latency = first_response["observed_cycle"] - requests[0]["cycle"]
    # The agent drives after the edge; the DUT first samples that response on the following edge.
    assert scenario.ptw_response_latency + 1 <= observed_latency <= (
        scenario.ptw_response_latency_max or scenario.ptw_response_latency
    ) + 1, {"requests": requests, "responses": responses}
    state = phases[0]["state"]
    if expected_fault is None:
        assert all(outcome["ok"] for outcome in state.expected_page_outcomes)
    else:
        assert state.expected_page_outcomes[0]["outcome"] == expected_fault
        assert_exact_oracle_fault(env, pc=scenario.va, expected_fault=expected_fault)
    assert not env.get_errors()
    Path(env.waveform_path).with_suffix(".ptw-timing.json").write_text(json.dumps({
        "scenario_id": scenario.scenario_id, "initial_hold_cycles": hold_cycles,
        "blocked": blocked, "requests": requests, "responses": list(responses.values()),
        "first_response_latency": observed_latency, "errors": env.get_errors(),
    }, indent=2) + "\n", encoding="utf-8")
