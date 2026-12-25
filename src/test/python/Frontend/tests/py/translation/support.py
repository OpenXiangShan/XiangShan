"""SFENCE retranslation scenarios shared by directed tests."""

from __future__ import annotations

import random
from dataclasses import replace

from env.core.transactions import RedirectTxn
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.sequences import (
    InjectRedirectSequence,
    TranslationPmpPmaEntry,
    TranslationPte,
    TranslationScenario,
    TranslationScenarioBuilder,
)
from env.support import PcMapping, PmpPmaConfig, random_pc, record_scenario, scenario_rng
from env.support.rvc_decoder import expand_rvc
from tests.py.support.dut_support import wait_until as _wait_until
from tests.py.support.backend_fault_recovery import (
    _VA as _BACKEND_FAULT_VA,
    _PA as _BACKEND_FAULT_PA,
)
from tests.py.support.translation_context_switch import (
    OLD_VA as _OLD_VA,
    OLD_PA as _OLD_PA,
    OLD_GPA as _OLD_GPA,
    PAYLOAD as _PAYLOAD,
    _context_entry,
    permissions as _permissions,
    randomize_context_timing as _randomize_context_timing,
)
from tests.py.support.translation_scenarios import (
    ptw_responses_complete,
    randomize_ptw_response,
    relocate_translation_entry,
)


def _sfence_retranslation_complete(env) -> bool:
    active = env.translation_oracle.get_active()
    if active is None:
        return False
    return ptw_responses_complete(active) and set(active["selected_pages"]).issubset(
        active["observed_normal_cfvec_pages"]
    )


def _all_stage_scenario(scenario_id: str) -> TranslationScenario:
    pmp_entries, pma_entries = _permissions()
    return TranslationScenario(
        scenario_id=scenario_id,
        va=_OLD_VA,
        gpa=_OLD_GPA,
        pa=_OLD_PA,
        payload=_PAYLOAD,
        page_count=2,
        mode="sv39",
        stage2_mode="sv39",
        s2xlate=3,
        s1_pte=TranslationPte(asid=5, vmid=7),
        s2_pte=TranslationPte(vmid=7),
        vsatp_asid=5,
        hgatp_vmid=7,
        priv_virt=1,
        pmp_entries=pmp_entries,
        pma_entries=pma_entries,
    )


def _sfence_stage_scenario(env, scenario_id: str, *, s2xlate: int) -> TranslationScenario:
    scenario_label = scenario_id
    entry, base_seed, seed = _context_entry(scenario_label)
    gpa = _OLD_GPA + entry.va - _OLD_VA
    record_scenario(
        env, scenario_label, base_seed=base_seed, seed=seed,
        parameters={"va": entry.va, "pa": entry.pa, "gpa": gpa if s2xlate in (2, 3) else None,
                    "s2xlate": s2xlate},
    )
    if int(s2xlate) == 3:
        pmp_entries, pma_entries = _permissions(pa=entry.pa)
        return replace(
            _all_stage_scenario(scenario_id), va=entry.va, pa=entry.pa, gpa=gpa,
            pmp_entries=pmp_entries, pma_entries=pma_entries,
        )

    pmp_entries, pma_entries = _permissions(pa=entry.pa)
    common = {
        "scenario_id": scenario_id,
        "va": entry.va,
        "pa": entry.pa,
        "payload": _PAYLOAD,
        "page_count": 2,
        "pmp_entries": pmp_entries,
        "pma_entries": pma_entries,
    }
    if int(s2xlate) == 0:
        return TranslationScenario(mode="sv39", satp_asid=3, s1_pte=TranslationPte(asid=3), **common)
    if int(s2xlate) == 1:
        return TranslationScenario(
            mode="sv39",
            s2xlate=1,
            s1_pte=TranslationPte(asid=5),
            vsatp_asid=5,
            priv_virt=1,
            **common,
        )
    if int(s2xlate) == 2:
        return TranslationScenario(
            mode="bare",
            stage2_mode="sv39",
            s2xlate=2,
            gpa=gpa,
            s2_pte=TranslationPte(vmid=7),
            hgatp_vmid=7,
            priv_virt=1,
            **common,
        )
    raise ValueError(f"unsupported SFENCE stage s2xlate={s2xlate}")


def randomize_ptw_timing(
    scenario: TranslationScenario, rng: random.Random, *, seed: int, latency_limit: int | None,
) -> TranslationScenario:
    return randomize_ptw_response(
        scenario, rng, seed=seed,
        latency_range=(1, latency_limit) if latency_limit is not None else None,
        latency_max_limit=8 if latency_limit is not None and scenario.ptw_response_latency_max is not None else None,
        keep_latency_max=False,
        randomize_ready=True,
    )


def randomize_translation_layout(
    env, scenario: TranslationScenario, *, scenario_label: str, stride: int = 0x4000,
) -> TranslationScenario:
    base_seed, seed, rng = scenario_rng(scenario_label)
    span = max(0x20_0000, stride * 32)
    entry = random_pc(
        rng,
        mappings=(PcMapping(scenario.va & ~0x1F_FFFF, scenario.pa & ~0x1F_FFFF, span),),
        entry_offsets=tuple(range(scenario.va % stride, span, stride)),
        instruction_bytes=4,
    )
    va_delta = entry.va - scenario.va
    lane_delta = va_delta if scenario.s2xlate == 3 else entry.pa - scenario.pa
    relocated = replace(
        relocate_translation_entry(scenario, entry, s1_ppn_delta=lane_delta >> 12),
        ptw_response_overrides=tuple(
            replace(item, vpn=item.vpn + (va_delta >> 12)) for item in scenario.ptw_response_overrides
        ),
        permission_probes=tuple(replace(probe, va=probe.va + va_delta) for probe in scenario.permission_probes),
    )
    record_scenario(
        env, scenario_label, base_seed=base_seed, seed=seed,
        parameters={"va": relocated.va, "pa": relocated.pa, "gpa": relocated.gpa},
    )
    return relocated


def make_translation_delivery_scenario(scenario: TranslationScenario, rng: random.Random):
    """Supplement a random permission/fault probe with a checked legal stream."""
    lengths = [False, False, True, True, False]
    lengths.extend(bool(rng.getrandbits(1)) for _ in range(rng.randint(2048, 3072) - len(lengths) - 1))
    payload = bytearray()
    expected = []
    for rvc in lengths:
        if rvc:
            immediate = rng.randint(1, 63)
            raw = ((immediate & 0x20) << 7) | (rng.randint(1, 31) << 7) | ((immediate & 31) << 2) | 1
        else:
            raw = (rng.randrange(1 << 12) << 20) | (rng.randrange(32) << 15) | (rng.randint(1, 31) << 7) | 0x13
        pc = scenario.va + len(payload)
        expected.append((pc, expand_rvc(raw) if rvc else raw, rvc))
        payload.extend(raw.to_bytes(2 if rvc else 4, "little"))
    # Keep execution on mapped code after the last checked instruction.
    expected.append((scenario.va + len(payload), 0x6F, False))
    payload.extend(b"\x6f\x00\x00\x00")
    pages = (scenario.va % 0x1000 + len(payload) + 0xFFF) // 0x1000 + 1
    pa_base = scenario.pa & ~0xFFF
    permissions = {
        name: tuple(
            TranslationPmpPmaEntry(
                kind, page, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=kind == "pma"),
                pa_base + page * 0x1000, size=0x1000,
            )
            for page in range(pages)
        )
        for name, kind in (("pmp_entries", "pmp"), ("pma_entries", "pma"))
    }
    delivery = replace(
        scenario, scenario_id=f"{scenario.scenario_id}-delivery", payload=bytes(payload), page_count=pages,
        s1_pte=replace(scenario.s1_pte, v=1, r=rng.randrange(2), w=0, x=1, a=1,
                       u=int(scenario.priv_imode == 0), pbmt=0),
        s2_pte=replace(scenario.s2_pte, v=1, r=rng.randrange(2), w=0, x=1, a=1, pbmt=0),
        s1_pf=0, s1_af=0, s2_gpf=0, s2_gaf=0,
        s1_sector_lanes=tuple(replace(lane, valid=1) for lane in scenario.s1_sector_lanes),
        expected_path="cacheable", expected_result="normal", **permissions,
        ptw_response_latency=rng.randint(1, 4), ptw_response_latency_max=rng.randint(8, 24),
        ptw_response_seed=rng.randrange(1, 1 << 31),
        ptw_req_ready_strategy="periodic", ptw_req_ready_high_cycles=rng.randint(1, 3),
        ptw_req_ready_low_cycles=rng.randint(2, 8),
    )
    holds = []
    cursor = rng.randint(64, 128)
    while cursor < len(expected):
        holds.append({"after_instructions": cursor, "cycles": rng.randint(1, 12)})
        cursor += rng.randint(64, 128)
    return delivery, expected, holds


def randomize_gstage_entry(env, scenario: TranslationScenario, *, stride: int = 0x4000) -> TranslationScenario:
    return randomize_translation_layout(
        env, scenario, scenario_label=f"{scenario.scenario_id}/pc", stride=stride,
    )


def backend_fault_entry(env, scenario_label: str):
    base_seed, seed, rng = scenario_rng(scenario_label)
    entry = random_pc(
        rng,
        mappings=(PcMapping(_BACKEND_FAULT_VA & ~0xFFF, _BACKEND_FAULT_PA & ~0xFFF, 0x10_0000),),
        entry_offsets=tuple(range(0xF00, 0x10_0000, 0x4000)),
    )
    record_scenario(
        env, scenario_label, base_seed=base_seed, seed=seed,
        parameters={"reset_pc": entry.va + 0x100, "va": entry.va, "pa": entry.pa},
    )
    return entry


def randomize_permission_entry(env, scenario: TranslationScenario) -> TranslationScenario:
    scenario_label = f"{scenario.scenario_id}/pc"
    base_seed, seed, rng = scenario_rng(scenario_label)
    entry = random_pc(
        rng,
        mappings=(PcMapping(scenario.va & ~0x1F_FFFF, scenario.pa & ~0x1F_FFFF, 0x20_0000),),
        entry_offsets=tuple(slot * 0x4000 + (scenario.va & 0x3FFF) for slot in range(128)),
        instruction_bytes=4,
    )
    relocated = relocate_translation_entry(scenario, entry, relocate_gpa=False)
    record_scenario(
        env, scenario_label, base_seed=base_seed, seed=seed,
        parameters={"va": relocated.va, "pa": relocated.pa},
    )
    return relocated


def _run_sfence_retranslation(
    env,
    scenario: TranslationScenario,
    *,
    retranslation_page_indexes: tuple[int, ...] | None = None,
    **sfence_fields,
) -> dict:
    """Invalidate a live refill before its source FTQ entry is committed."""

    initialize_frontend(
        env, FrontendInitConfig(reset_vector=scenario.va, bare_mode=False, reset_cycles=20)
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    env.monitor.clear()
    env.monitor.set_expected_pc(scenario.va)
    env.arm_translation_scenario(state)
    if retranslation_page_indexes is None:
        # Hold the redirect source live while both pages complete their initial walks.
        env.backend_model.set_can_accept(0)
        _wait_until(
            env,
            lambda: ptw_responses_complete(env.translation_oracle.get_active()),
            description=f"{scenario.scenario_id} initial PTW responses",
        )
        env.backend_model.set_can_accept(1)
    _wait_until(
        env,
        lambda: any(int(observation.pc) == scenario.va for observation in env.monitor.observations)
        and any(entry["inst_pc"] == scenario.va for entry in env.backend_model.live_ftq_identities())
        and int(env.ptw_agent.get_stats()["resp_count"]) > 0,
        description=f"{scenario.scenario_id} live refill",
    )

    prepared_sfence = env.prepare_sfence(**sfence_fields)
    assert env.translation_epoch == state.translation_epoch + 1
    retranslated = replace(state, translation_epoch=env.translation_epoch)
    env.monitor.clear()
    env.monitor.set_expected_pc(scenario.va)
    env.arm_translation_scenario(retranslated, page_indexes=retranslation_page_indexes)
    env.translation_oracle.set_fetch_observation_ready(ready=False)
    redirect = InjectRedirectSequence(
        RedirectTxn(
            source_pc=scenario.va,
            target_pc=scenario.va,
            reason=f"{scenario.scenario_id}-retranslate",
            satp_flush=1,
        )
    )
    redirect.inject(env)
    env.step(1)
    env.release_sfence(prepared_sfence)
    assert redirect.wait_for_notification(env)
    env.translation_oracle.set_fetch_observation_ready(ready=True)
    assert redirect.wait(env)
    _wait_until(
        env,
        lambda: _sfence_retranslation_complete(env),
        description=f"{scenario.scenario_id} retranslation",
    )
    assert env.translation_oracle.get_stats()["error_count"] == 0
    env.translation_oracle.disarm()
    return {**prepared_sfence, "cycles": 1}


def _run_sfence_scope_after_refill(
    env,
    scenario_id,
    rs1,
    rs2,
    ident,
    retranslation_page_indexes,
) -> None:
    scenario = _randomize_context_timing(
        env,
        _sfence_stage_scenario(env, scenario_id, s2xlate=0),
    )
    _run_sfence_retranslation(
        env,
        scenario,
        retranslation_page_indexes=retranslation_page_indexes,
        addr=scenario.va,
        rs1=rs1,
        rs2=rs2,
        ident=ident,
    )

    assert not env.get_errors()
