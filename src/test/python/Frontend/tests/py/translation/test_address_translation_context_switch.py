from __future__ import annotations

import json
import os
from dataclasses import replace
from pathlib import Path

import pytest

from env.core.transactions import RedirectTxn
from env.runtime.frontend_init import FrontendInitConfig, initialize_frontend
from env.support import record_scenario, require_sig, scenario_rng
from env.sequences import (
    InjectRedirectSequence,
    TranslationPte,
    TranslationScenarioBuilder,
)
from tests.py.support.dut_support import wait_until as _wait_until
from tests.py.support.translation_context_switch import (
    OLD_PA as _OLD_PA,
    NEW_PA as _NEW_PA,
    randomize_context_timing as _randomize_context_timing,
    same_vpn_context_scenarios as _same_vpn_context_scenarios,
    translation_complete as _translation_complete,
    run_satp_asid_switch,
)

from tests.py.translation.support import (
    _sfence_stage_scenario,
    _run_sfence_retranslation,
    _run_sfence_scope_after_refill,
)

_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
@pytest.mark.parametrize("ptw_edge", ["request", "response"])
def test_sfence_coincides_with_external_ptw_transfer(env, ptw_edge) -> None:
    scenario = replace(
        _sfence_stage_scenario(env, "translation-sfence-with-ptw-response", s2xlate=0),
        ptw_response_latency=32,
        ptw_response_latency_max=32,
        ptw_flush_pending_on_sfence=False,
        ptw_req_ready_strategy="periodic" if ptw_edge == "request" else "always",
        ptw_req_ready_high_cycles=0 if ptw_edge == "request" else 1,
        ptw_req_ready_low_cycles=1,
    )
    initialize_frontend(env, FrontendInitConfig(reset_vector=scenario.va, bare_mode=False))
    state = TranslationScenarioBuilder(env).build(scenario)
    env.monitor.clear()
    env.monitor.set_expected_pc(scenario.va)
    env.arm_translation_scenario(state)
    samples = []

    def observe(cycle, active):
        fence = require_sig(active.dut, "inner_itlb.sfence_delay.io_out_valid")
        response = require_sig(active.dut, "io_ptw_resp_valid")
        request = require_sig(active.dut, "io_ptw_req_0_valid") and require_sig(active.dut, "io_ptw_req_0_ready")
        if fence or response or request:
            samples.append((int(cycle), fence, request, response))

    env.register_pre_drive_cycle_observer(observe)
    fence_fields = dict(addr=scenario.va + 0x2000, rs1=0, rs2=1, advance_translation_epoch=False)
    if ptw_edge == "response":
        _wait_until(env, lambda: bool(env.ptw_agent.pending), description="scheduled PTW response")
        response_cycle = int(env.ptw_agent.pending[0].ready_cycle)
        # Frontend and ITLB each register SFENCE twice. PTWAgent drives its
        # response after the ready-cycle edge; compare at the consuming edge.
        _wait_until(env, lambda: int(env.current_cycle) >= response_cycle - 4, description="SFENCE issue edge")
        env.pulse_sfence(**fence_fields)
    else:
        _wait_until(env, lambda: require_sig(env.dut, "io_ptw_req_0_valid") == 1,
                    description="blocked external PTW request")
        env.pulse_sfence(**fence_fields)
        _wait_until(
            env,
            lambda: require_sig(env.dut, "Frontend_top.Frontend.inner_itlb.sfence_delay.REG_valid") == 1,
            description="SFENCE before its final ITLB register",
        )
        # Release the held external request at this boundary, before the edge
        # that consumes both inputs. Keep the agent's following drive consistent.
        env.ptw_agent.ready_strategy = "always"
        env.ptw_if.req_0_ready.value = 1
    _wait_until(env, lambda: _translation_complete(env), description="translation after concurrent SFENCE")
    assert any(fence and (request if ptw_edge == "request" else response)
               for _, fence, request, response in samples), samples
    env.assert_translation_scenario()
    env.translation_oracle.disarm()
    assert not env.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_satp_asid_switch_restarts_translation_from_live_cfvec(env) -> int:
    return run_satp_asid_switch(env)


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_tlb_csr_change_retranslates_same_vpn_with_new_pte_signature(env) -> None:
    old_scenario, new_scenario = _same_vpn_context_scenarios(env)
    old = _randomize_context_timing(env, old_scenario)
    new = _randomize_context_timing(env, new_scenario)
    builder = TranslationScenarioBuilder(env)

    # Build the target oracle before the live source context; building a
    # scenario drives CSR inputs and therefore consumes DUT cycles.
    new_state = builder.build(new)
    initialize_frontend(
        env, FrontendInitConfig(reset_vector=old.va, bare_mode=False, reset_cycles=20)
    )
    old_state = builder.build(old)
    env.monitor.clear()
    env.monitor.set_expected_pc(old.va)
    env.arm_translation_scenario(old_state)
    _wait_until(
        env,
        lambda: any(int(observation.pc) == old.va for observation in env.monitor.observations)
        and int(env.ptw_agent.get_stats()["resp_count"]) > 0,
        description="old same-VPN live translation",
    )

    for page in range(new.page_count):
        env.page_table.map_page(
            (new.va >> 12) + page,
            (new.pa >> 12) + page,
            **new.s1_pte.as_mapping_kwargs(),
        )
    change = env.prepare_translation_context_change(satp_asid=new.satp_asid)
    assert change["changed"]["satp"]
    new_state = replace(new_state, translation_epoch=env.translation_epoch)
    env.monitor.set_expected_pc(new.va)
    env.arm_translation_scenario(new_state)
    env.translation_oracle.set_fetch_observation_ready(ready=False)
    redirect = InjectRedirectSequence(
        RedirectTxn(
            source_pc=old.va,
            target_pc=new.va,
            reason="tlb-csr-same-vpn-new-pte-signature",
            satp_flush=1,
        )
    )
    redirect.inject(env)
    env.step(1)
    env.release_translation_context_change(change)
    assert redirect.wait(env)
    env.translation_oracle.set_fetch_observation_ready(ready=True)
    _wait_until(env, lambda: _translation_complete(env), description="new same-VPN translation")
    env.assert_translation_scenario()
    assert int(env.ptw_agent.get_stats()["req_count"]) >= 2
    assert not env.get_errors()


@pytest.mark.parametrize(
    "scenario_id,context_update,changed_name",
    (
        ("translation-context-vsatp-after-refill", {"vsatp_asid": 9}, "vsatp"),
        ("translation-context-hgatp-after-refill", {"hgatp_vmid": 11}, "hgatp"),
        ("translation-context-priv-virt-after-refill", {"priv_virt": 0}, "priv_virt"),
    ),
    ids=("vsatp-context", "hgatp-context", "privilege-context"),
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_all_stage_context_change_after_refill(env, scenario_id, context_update, changed_name) -> None:
    scenario = _randomize_context_timing(env, _sfence_stage_scenario(env, scenario_id, s2xlate=3))
    pa_delta = _NEW_PA - _OLD_PA
    new_scenario = replace(scenario, scenario_id=f"{scenario_id}-new", pa=scenario.pa + pa_delta)
    if changed_name == "vsatp":
        new_scenario = replace(
            new_scenario,
            gpa=scenario.gpa + pa_delta,
            vsatp_asid=context_update["vsatp_asid"],
            s1_pte=replace(scenario.s1_pte, asid=context_update["vsatp_asid"]),
        )
    elif changed_name == "hgatp":
        new_scenario = replace(
            new_scenario,
            hgatp_vmid=context_update["hgatp_vmid"],
            s1_pte=replace(scenario.s1_pte, vmid=context_update["hgatp_vmid"]),
            s2_pte=replace(scenario.s2_pte, vmid=context_update["hgatp_vmid"]),
        )
    else:
        new_scenario = replace(
            new_scenario,
            gpa=None,
            s2xlate=0,
            priv_virt=0,
            s1_pte=TranslationPte(asid=scenario.satp_asid),
        )
    builder = TranslationScenarioBuilder(env)
    new_state = builder.build(new_scenario)
    initialize_frontend(
        env, FrontendInitConfig(reset_vector=scenario.va, bare_mode=False, reset_cycles=20)
    )
    state = builder.build(scenario)
    env.monitor.clear()
    env.monitor.set_expected_pc(scenario.va)
    next_vpn = env.page_table.normalize_ptw_vpn((scenario.va >> 12) + scenario.page_count)
    env.arm_translation_scenario(state, optional_stage1_fault_vpn=next_vpn)
    _wait_until(env, lambda: _translation_complete(env), description="all-stage translation refill")
    env.assert_translation_scenario()
    old_active = env.translation_oracle.get_active()
    assert old_active is not None
    assert (scenario.pa & ~0x3F) in old_active["observed_fetch_pas"]

    req_count = int(env.ptw_agent.get_stats()["req_count"])
    for page in range(new_scenario.page_count):
        env.page_table.map_page(
            (scenario.va >> 12) + page,
            ((new_scenario.gpa if new_scenario.gpa is not None else new_scenario.pa) >> 12) + page,
            **new_scenario.s1_pte.as_mapping_kwargs(),
        )
        if new_scenario.gpa is not None:
            stage2_pte = new_scenario.s2_pte.as_mapping_kwargs()
            stage2_pte.pop("asid")
            env.page_table.map_stage2_page(
                (new_scenario.gpa >> 12) + page,
                (new_scenario.pa >> 12) + page,
                **stage2_pte,
            )
    env.load_program(new_scenario.payload, new_scenario.pa)
    change = env.prepare_translation_context_change(**context_update)
    assert change["changed"][changed_name]
    new_state = replace(new_state, translation_epoch=env.translation_epoch)
    env.monitor.set_expected_pc(new_scenario.va)
    env.arm_translation_scenario(new_state, optional_stage1_fault_vpn=next_vpn)
    env.translation_oracle.set_fetch_observation_ready(ready=False)
    env.translation_oracle.set_early_ptw_context(context_update)
    redirect_count = int(env.monitor.redirect_count)
    redirect = InjectRedirectSequence(
        RedirectTxn(
            target_pc=new_scenario.va,
            reason=f"{scenario_id}-new-context",
        )
    )
    redirect.inject(env)
    env.step(1)
    env.release_translation_context_change(change)
    _wait_until(
        env,
        lambda: int(env.monitor.redirect_count) > redirect_count,
        description=f"redirect after {changed_name} change",
    )
    env.translation_oracle.set_fetch_observation_ready(ready=True)
    _wait_until(
        env,
        lambda: _translation_complete(env),
        description=f"complete translation after {changed_name} change",
    )
    env.assert_translation_scenario()
    active = env.translation_oracle.get_active()
    assert active is not None
    expected_ptw = {
        (int(request["vpn"]), int(request["s2xlate"]), int(request["get_gpa"]))
        for request in active["expected_ptw_requests"]
    }
    assert len(expected_ptw) == new_scenario.page_count
    assert expected_ptw.issubset(active["requested_ptw_request_keys"])
    assert expected_ptw.issubset(active["responded_ptw_request_keys"])
    assert (new_scenario.pa & ~0x3F) in active["observed_fetch_pas"]
    assert (scenario.pa & ~0x3F) not in active["observed_fetch_pas"]
    assert active["translation_epoch"] == env.translation_epoch
    assert int(env.ptw_agent.get_stats()["req_count"]) > req_count
    assert env.translation_epoch == state.translation_epoch + 1
    assert not env.get_errors()


@pytest.mark.parametrize(
    "scenario_id,rs1,rs2,ident,retranslation_page_indexes",
    (
        ("translation-sfence-all-address-all-id", 1, 1, 0, None),
        ("translation-sfence-single-address-all-id", 0, 1, 0, (0,)),
        ("translation-sfence-single-address-single-id", 0, 0, 3, (0,)),
    ),
    ids=("all-addresses-all-ids", "selected-address-all-ids", "selected-address-selected-id"),
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_sfence_scope_after_refill(
    env,
    scenario_id,
    rs1,
    rs2,
    ident,
    retranslation_page_indexes,
) -> None:
    if not rs2:
        label = "sfence-selected-asid-scope"
        base_seed, seed, rng = scenario_rng(label)
        rs1 = rng.getrandbits(1)
        if rs1:
            scenario_id = "translation-sfence-all-address-single-id"
            retranslation_page_indexes = None
        record_scenario(env, label, base_seed=base_seed, seed=seed, parameters={
            "rs1": rs1, "rs2": rs2, "asid": ident, "scenario_id": scenario_id,
        })
    return _run_sfence_scope_after_refill(
        env,
        scenario_id=scenario_id,
        rs1=rs1,
        rs2=rs2,
        ident=ident,
        retranslation_page_indexes=retranslation_page_indexes,
    )


@pytest.mark.parametrize(
    "scenario_id,s2xlate,hv,hg",
    (
        ("translation-sfence-only-stage1", 1, 1, 0),
        ("translation-sfence-only-stage2", 2, 0, 1),
        ("translation-sfence-all-stage-vs", 3, 1, 0),
        ("translation-sfence-all-stage-g", 3, 0, 1),
    ),
    ids=("only-stage1", "only-stage2", "all-stage-vs", "all-stage-g"),
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_sfence_stage_after_refill(env, scenario_id, s2xlate, hv, hg) -> None:
    scenario = _randomize_context_timing(
        env,
        _sfence_stage_scenario(env, scenario_id, s2xlate=s2xlate),
    )
    _run_sfence_retranslation(
        env,
        scenario,
        addr=scenario.va,
        rs1=1,
        rs2=1,
        hv=hv,
        hg=hg,
    )

    assert not env.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_unmatched_sfence_during_ptw_wait_preserves_translation(env) -> None:
    probes = {
        "fence_valid": "inner_itlb.sfence_delay.io_out_valid",
        "fence_addr": "inner_itlb.sfence_delay.io_out_bits_addr",
        "fence_rs1": "inner_itlb.sfence_delay.io_out_bits_rs1",
        "fence_rs2": "inner_itlb.sfence_delay.io_out_bits_rs2",
        "fence_id": "inner_itlb.sfence_delay.io_out_bits_id",
        "refill_valid": "inner_itlb.entries.io_w_valid",
        "refill_tag": "inner_itlb.entries.io_w_bits_data_s1_entry_tag",
        "refill_asid": "inner_itlb.entries.io_w_bits_data_s1_entry_asid",
    }
    for signal in probes.values():
        require_sig(env.dut, signal)
    scenario = _randomize_context_timing(env, replace(
        _sfence_stage_scenario(env, "translation-unmatched-sfence-ptw-wait", s2xlate=0),
        ptw_response_latency=32,
        ptw_flush_pending_on_sfence=False,
    ), latency_min=24, latency_max=48)
    initialize_frontend(
        env, FrontendInitConfig(reset_vector=scenario.va, bare_mode=False, reset_cycles=20)
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    env.monitor.clear()
    env.monitor.set_expected_pc(scenario.va)
    env.arm_translation_scenario(state)
    _wait_until(
        env,
        lambda: int(env.ptw_agent.get_stats()["pending"]) + int(env.ptw_agent.get_stats()["active_resp"]) > 0,
        description="inflight PTW response",
    )

    pending = env.ptw_agent.pending[0]
    source = pending.snapshot
    key = "stimulus"
    base_seed, seed, rng = scenario_rng(key)
    ident = (scenario.satp_asid + rng.randint(1, 0xFFFF)) & 0xFFFF
    assert ident != scenario.satp_asid
    before = env.ptw_agent.get_stats()["sfence_dropped_responses"]
    responses = []
    sfence_inputs = []
    delayed_sfence = []
    refills = []

    def observe_sfence_input(cycle, active):
        fence = active.ptw_if
        if int(fence.sfence_valid.value):
            sfence_inputs.append({
                "cycle": int(cycle), "addr": int(fence.sfence_bits_addr.value),
                "rs1": int(fence.sfence_bits_rs1.value), "rs2": int(fence.sfence_bits_rs2.value),
                "ident": int(fence.sfence_bits_id.value),
            })
        if require_sig(active.dut, probes["fence_valid"]):
            delayed_sfence.append({
                "cycle": int(cycle), "addr": require_sig(active.dut, probes["fence_addr"]),
                "rs1": require_sig(active.dut, probes["fence_rs1"]),
                "rs2": require_sig(active.dut, probes["fence_rs2"]),
                "ident": require_sig(active.dut, probes["fence_id"]),
            })
        if require_sig(active.dut, probes["refill_valid"]):
            refills.append({
                "cycle": int(cycle), "tag": require_sig(active.dut, probes["refill_tag"]),
                "asid": require_sig(active.dut, probes["refill_asid"]),
            })

    def observe_response(cycle, active):
        response = active.ptw_agent.get_last_drive_expectation()
        if response is not None:
            responses.append({"drive_cycle": cycle, **response})

    env.register_pre_drive_cycle_observer(observe_sfence_input)
    env.register_cycle_observer(observe_response)
    fence_cycle = env.current_cycle
    record_scenario(env, key, base_seed=base_seed, seed=seed, parameters={
        "request_sequence": source.sequence_id, "request_vpn": pending.vpn,
        "request_asid": scenario.satp_asid, "sfence_id": ident,
        "sfence_rs1": 0, "sfence_rs2": 0, "ready_cycle": pending.ready_cycle,
    })
    # The interface bits mean rs1/rs2 is x0; zero selects VA/ASID filtering.
    env.pulse_sfence(
        addr=scenario.va,
        rs1=0,
        rs2=0,
        ident=ident,
        advance_translation_epoch=False,
    )

    _wait_until(env, lambda: _translation_complete(env), description="translation after unmatched SFENCE")
    Path(env.waveform_path).with_suffix(".sfence-pending.json").write_text(json.dumps({
        "request_sequence": source.sequence_id, "request_vpn": source.vpn,
        "request_asid": scenario.satp_asid, "sfence_id": ident,
        "sfence_inputs": sfence_inputs, "delayed_sfence": delayed_sfence,
        "ptw_responses": responses, "refills": refills,
    }, indent=2) + "\n", encoding="utf-8")
    env.assert_translation_scenario()
    assert source.vpn == scenario.va >> 12
    assert source.sfence_bits_rs1 == 0 and source.sfence_bits_rs2 == 0
    assert source.sfence_bits_addr == source.sfence_bits_id == 0
    assert sfence_inputs == [{
        "cycle": fence_cycle + 1, "addr": scenario.va, "rs1": 0, "rs2": 0, "ident": ident,
    }]
    assert delayed_sfence and all(
        sample["addr"] == scenario.va and sample["ident"] == ident
        and sample["rs1"] == sample["rs2"] == 0 for sample in delayed_sfence
    ), delayed_sfence
    original_responses = [sample for sample in responses if sample["sequence_id"] == source.sequence_id]
    assert original_responses and original_responses[0]["drive_cycle"] > delayed_sfence[-1]["cycle"]
    assert original_responses[0]["vpn"] == pending.vpn
    matching_refills = [sample for sample in refills
                       if sample["tag"] == original_responses[0]["resp"]["s1_entry_tag"]
                       and sample["asid"] == scenario.satp_asid]
    assert matching_refills and matching_refills[0]["cycle"] > original_responses[0]["drive_cycle"], refills
    assert not any(
        sample["vpn"] == pending.vpn and sample["sequence_id"] != source.sequence_id
        and sample["drive_cycle"] <= matching_refills[0]["cycle"] for sample in responses
    ), {"responses": responses, "refills": refills}
    assert env.ptw_agent.get_stats()["sfence_dropped_responses"] == before
    active = env.translation_oracle.get_active()
    assert active["translation_epoch"] == state.translation_epoch == env.translation_epoch
    assert not any(record["kind"] == "stale_ptw_response" for record in env.translation_oracle.get_stats()["records"])
    env.translation_oracle.disarm()
    assert not env.get_errors()
