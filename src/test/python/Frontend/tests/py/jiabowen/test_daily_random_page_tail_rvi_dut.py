"""Third seeded random candidate: page-tail RVI x second-page fault/cancel."""

from __future__ import annotations

import os

import pytest

from env.core.transactions import ProgramImage
from env.funcov.py.ifu import mmio_nc_owner_funcov as owner_funcov
from env.sequences import (
    LoadProgramSequence,
    TranslationPmpPmaEntry,
    TranslationPte,
    TranslationPtwResponseOverride,
    TranslationScenario,
    TranslationScenarioBuilder,
)
from env.support import PmpPmaConfig
from env.support.pc_utils import fold_pc
from env.support.random_regression import record_scenario, scenario_rng
from tests.py.jiabowen.page_tail_rvi_plan import (
    BINS,
    PAGE_SIZE,
    TESTPOINTS,
    PageTailRviPlan,
    build_plan,
)
from tests.py.support.dut_support import read_dut_signal
from tests.py.support import uncache_scenarios as uncache


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"
_SCENARIO_LABEL = "page-tail-rvi-second-page-fault-or-cancel"
_UNCACHE_D_VALID = (
    "TOP.Frontend_top.auto_inner_instrUncache_client_out_d_valid",
    "auto_inner_instrUncache_client_out_d_valid",
)
_UNCACHE_D_SOURCE = (
    "TOP.Frontend_top.auto_inner_instrUncache_client_out_d_bits_source",
    "auto_inner_instrUncache_client_out_d_bits_source",
)
_UNCACHE_RECEIVE_VALID = "Frontend_top.Frontend.inner_instrUncache.entries_0.io_mmioGrant_valid"
_UNCACHE_ENTRY_STATE = "Frontend_top.Frontend.inner_instrUncache.entries_0.state"
_UNCACHE_ENTRY_ADDR = "Frontend_top.Frontend.inner_instrUncache.entries_0.reqReg_addr_addr"
_UNCACHE_RESP_NEED_RESEND = "Frontend_top.Frontend.inner_instrUncache.respArbiter.io_in_0_bits_needResend"
_IFU_NEED_RESEND = "Frontend_top.Frontend.inner_ifu.uncacheNeedResend"


def _pbmt_for(plan: PageTailRviPlan) -> int:
    return uncache._PBMT_IO if plan.transport == "mmio" else uncache._PBMT_NC


def _pmp_entry(plan: PageTailRviPlan, index: int, addr: int, *, execute: bool) -> TranslationPmpPmaEntry:
    return TranslationPmpPmaEntry(
        kind="pmp",
        index=index,
        config=PmpPmaConfig(
            match="napot", read=True, write=True, execute=bool(execute)
        ),
        addr=int(addr),
        size=PAGE_SIZE,
    )


def _pma_entry(plan: PageTailRviPlan, index: int, addr: int) -> TranslationPmpPmaEntry:
    cacheable = plan.transport == "nc"
    return TranslationPmpPmaEntry(
        kind="pma",
        index=index,
        config=PmpPmaConfig(
            match="napot",
            read=True,
            write=True,
            execute=True,
            cacheable=cacheable,
            atomic=cacheable,
        ),
        addr=int(addr),
        size=PAGE_SIZE,
    )


def _half_rvi_state_is_quiescent(sample: dict) -> bool:
    return (
        int(sample["s0"]) == 0
        and int(sample["s1_data"]) == 0
        and int(sample["s1_pc"]) == 0
        and (int(sample["s1"]) == 0 or int(sample["s1_pipeline_valid"]) == 0)
        and (int(sample["s2"]) == 0 or int(sample["s2_valid"]) == 0)
    )


def _run_second_page_fault(env, plan: PageTailRviPlan) -> None:
    """Resolve the first RVI half, then fault the translated second page."""
    if plan.transport == "mmio":
        env.memory.mmio_ranges.append((plan.first_pa, plan.first_pa + 2 * PAGE_SIZE))
    uncache._initialize_sv39_fetch(env, reset_vector=plan.cross_page_pc)
    env.uncache_agent.configure(
        latency=plan.uncache_latency, mmio_latency=plan.mmio_latency
    )

    assert plan.first_page_vpn == plan.cross_page_pc >> 12
    assert plan.second_page_vpn == plan.first_page_vpn + 1

    overrides = ()
    if plan.fault_kind in {"page_fault", "access_fault_pte"}:
        assert plan.fault_override_vpn == plan.second_page_vpn, {
            "reason": "PTE fault override must target the second page",
            "first_page_vpn": plan.first_page_vpn,
            "second_page_vpn": plan.second_page_vpn,
            "fault_override_vpn": plan.fault_override_vpn,
        }
        fault_field = "s1_pf" if plan.fault_kind == "page_fault" else "s1_af"
        overrides = (
            TranslationPtwResponseOverride(
                vpn=plan.fault_override_vpn,
                s2xlate=0,
                patch=((fault_field, 1),),
            ),
        )
    else:
        assert plan.fault_override_vpn is None

    second_execute = plan.fault_kind != "access_fault_pmp"
    scenario = TranslationScenario(
        scenario_id=plan.scenario_id,
        va=plan.cross_page_pc,
        pa=plan.first_pa + (plan.cross_page_pc & (PAGE_SIZE - 1)),
        payload=plan.payload,
        page_count=2,
        s1_pte=TranslationPte(pbmt=_pbmt_for(plan)),
        s1_page_pbmt=(plan.first_pbmt, plan.second_pbmt),
        expected_path="fault",
        expected_result=plan.expected_result,
        pmp_entries=(
            _pmp_entry(plan, 0, plan.first_pa, execute=True),
            _pmp_entry(plan, 1, plan.second_pa, execute=second_execute),
        ),
        pma_entries=(
            _pma_entry(plan, 0, plan.first_pa),
            _pma_entry(plan, 1, plan.second_pa),
        ),
        ptw_response_latency=plan.ptw_latency,
        ptw_response_latency_max=plan.ptw_latency_max,
        ptw_response_seed=plan.ptw_seed,
        ptw_response_overrides=overrides,
    )
    state = TranslationScenarioBuilder(env).build(scenario)

    exception_samples: list[dict] = []

    def capture_exception_delivery(cycle, active_env):
        snapshot = owner_funcov._snapshot(None, active_env.dut)
        if (
            snapshot["to_valid"] == 1
            and snapshot["to_exception"] not in {None, 0}
        ):
            exception_samples.append(
                {
                    "cycle": int(cycle),
                    "exception": int(snapshot["to_exception"]),
                    "cross_page": snapshot["to_exception_cross_page"],
                    "s2_pc_addr": snapshot["s2_pc"],
                    "s2_instr_pc": snapshot["s2_instr_pc"],
                    "to_foldpc": snapshot["to_foldpc"],
                    "to_ftq_flag": snapshot["to_ftq_flag"],
                    "to_ftq_value": snapshot["to_ftq_value"],
                }
            )

    env.register_cycle_observer(capture_exception_delivery)
    env.monitor.clear()
    env.monitor.set_expected_pc(plan.cross_page_pc)
    env.arm_translation_scenario(state)
    uncache._force_redirect_to(env, plan.cross_page_pc)

    for _ in range(12000):
        env.step(1)
        if exception_samples:
            break

    assert exception_samples, {
        "scenario": plan.record_parameters(),
        "ptw": env.ptw_agent.get_stats(),
        "uncache": env.uncache_agent.get_stats(),
    }
    delivered = exception_samples[-1]
    assert delivered["cross_page"] == 1, {
        "reason": "second-page fault must be delivered with cross_page=1",
        "delivered": delivered,
        "expected_pc": plan.cross_page_pc,
        "first_page_vpn": plan.first_page_vpn,
        "second_page_vpn": plan.second_page_vpn,
        "fault_override_vpn": plan.fault_override_vpn,
    }
    assert delivered["exception"] == plan.expected_exception, {
        "reason": "wrong second-page exception type",
        "delivered": delivered,
        "expected_exception": plan.expected_exception,
    }
    assert delivered["to_foldpc"] == fold_pc(plan.cross_page_pc), {
        "reason": "second-page exception did not retain the original RVI PC",
        "delivered": delivered,
        "expected_pc": plan.cross_page_pc,
    }

    if plan.fault_kind in {"page_fault", "access_fault_pte"}:
        ptw_stats = env.ptw_agent.get_stats()
        assert int(ptw_stats.get("response_override_hit_count", 0)) >= 1, ptw_stats

    request_addrs = env.uncache_agent.get_stats().get("request_addrs", [])
    assert plan.first_beat_pa in request_addrs, {
        "expected_first_beat": hex(plan.first_beat_pa),
        "request_addrs": request_addrs,
    }
    for _ in range(256):
        if env.monitor.exception_mark_count > 0:
            break
        env.step(1)
    assert env.monitor.exception_mark_count > 0
    assert not env.monitor.get_errors(), env.monitor.get_errors()
    assert not env.get_errors(), env.get_errors()

    env._emit_event(
        "ifu.page_tail_rvi_second_page_fault",
        {
            "plan": plan.record_parameters(),
            "delivered_exception": delivered,
            "exception_samples": exception_samples[-8:],
        },
    )


def _run_cancel_inflight(env, plan: PageTailRviPlan) -> None:
    """Cancel a saved page-tail half while the second-page response is pending."""
    pbmt = _pbmt_for(plan)
    env.page_table.clear()
    env.page_table.map_page(
        plan.cross_page_pc >> 12, plan.first_pa >> 12, v=1, r=1, x=1, pbmt=pbmt
    )
    env.page_table.map_page(
        (plan.cross_page_pc + 2) >> 12,
        plan.second_pa >> 12,
        v=1,
        r=1,
        x=1,
        pbmt=pbmt,
    )
    env.page_table.map_page(
        plan.recovery_va >> 12,
        plan.recovery_pa >> 12,
        v=1,
        r=1,
        x=1,
        pbmt=uncache._PBMT_PMA,
    )
    if plan.transport == "mmio":
        env.memory.mmio_ranges.append((plan.first_pa, plan.first_pa + 2 * PAGE_SIZE))

    LoadProgramSequence(
        image=ProgramImage(payload=plan.payload, base_addr=plan.first_pa),
        step_cycles=0,
    ).run(env)
    recovery_payload = plan.recovery_instruction.to_bytes(4, "little") * 64
    LoadProgramSequence(
        image=ProgramImage(payload=recovery_payload, base_addr=plan.recovery_pa),
        step_cycles=0,
    ).run(env)

    env.uncache_agent.configure(
        latency=plan.uncache_latency, mmio_latency=plan.mmio_latency
    )
    uncache._initialize_sv39_fetch(env, reset_vector=plan.cross_page_pc)
    env.ptw_agent.configure(
        mode="sv39",
        latency=plan.ptw_latency,
        latency_max=plan.ptw_latency_max,
        seed=plan.ptw_seed,
        response_source="model",
        compare_drive_source="model",
    )

    old_cacheable = plan.transport == "nc"
    for index, base in enumerate((plan.first_pa, plan.second_pa, plan.recovery_pa)):
        env.write_pmp_entry(
            index,
            PmpPmaConfig(
                match="napot", read=True, write=True, execute=True
            ),
            base,
            size=PAGE_SIZE,
            settle_cycles=4,
        )
        cacheable = old_cacheable if index < 2 else True
        env.write_pma_entry(
            index,
            PmpPmaConfig(
                match="napot",
                read=True,
                write=True,
                execute=True,
                cacheable=cacheable,
                atomic=cacheable,
            ),
            base,
            size=PAGE_SIZE,
            settle_cycles=4,
        )

    # 625 prunes the external D ready pin.  The true entry-0 receive happens
    # only when d_valid, source==0, grant_valid are all asserted while the
    # entry is in RefillResp (state==2).  The response is then delivered by
    # entries_0.io_resp_valid to inner_ifu.uncacheUnit.io_fromUncache_resp_valid.
    for signal_path in (
        _UNCACHE_D_VALID,
        _UNCACHE_D_SOURCE,
        _UNCACHE_RECEIVE_VALID,
        _UNCACHE_ENTRY_STATE,
        _UNCACHE_ENTRY_ADDR,
        _UNCACHE_RESP_NEED_RESEND,
        _IFU_NEED_RESEND,
    ):
        assert read_dut_signal(
            env,
            signal_path,
            required=True,
            wide=True,
        ) is not None, {"missing_uncache_probe": signal_path}

    response_handshakes: list[dict] = []

    def capture_uncache_response(cycle, active_env):
        valid = int(
            read_dut_signal(
                active_env, _UNCACHE_D_VALID, required=True, wide=True
            )
        )
        source = int(
            read_dut_signal(
                active_env, _UNCACHE_D_SOURCE, required=True, wide=True
            )
        )
        receive_valid = int(
            read_dut_signal(
                active_env, _UNCACHE_RECEIVE_VALID, required=True, wide=True
            )
        )
        entry_state = int(
            read_dut_signal(
                active_env, _UNCACHE_ENTRY_STATE, required=True, wide=True
            )
        )
        entry_address_word = int(
            read_dut_signal(
                active_env, _UNCACHE_ENTRY_ADDR, required=True, wide=True
            )
        )
        # reqReg_addr_addr is the pruned 47-bit word address stored inside the
        # entry; restore the byte address used by the external request.
        entry_address = entry_address_word << 1
        # Both response-valid names are Frontend_offset projections of state==3;
        # reconstruct them from the direct state register instead of probing
        # names that have no independent offset.
        entries_resp_valid = int(entry_state == 3)
        ifu_resp_valid = int(entry_state == 3)
        entries_need_resend = int(
            read_dut_signal(
                active_env, _UNCACHE_RESP_NEED_RESEND, required=True, wide=True
            )
        )
        # The IFU response needResend is the direct same arbiter wire; retain
        # the witness field without re-reading a projection alias.
        ifu_need_resend = entries_need_resend
        pipeline_need_resend = int(
            read_dut_signal(
                active_env, _IFU_NEED_RESEND, required=True, wide=True
            )
        )
        accepted = int(
            valid == 1
            and source == 0
            and receive_valid == 1
            and entry_state == 2
        )
        if valid == 1 or receive_valid == 1 or entries_resp_valid == 1 or ifu_resp_valid == 1:
            response_handshakes.append(
                {
                    "cycle": int(cycle),
                    "valid": valid,
                    "ready": accepted,
                    "d_valid": valid,
                    "d_ready": None,
                    "grant": receive_valid,
                    "grant_valid": receive_valid,
                    "state": entry_state,
                    "entry_state": entry_state,
                    "source": source,
                    "d_source": source,
                    "address": entry_address,
                    "address_word": entry_address_word,
                    "internal_receive_valid": receive_valid,
                    "handshake": accepted,
                    "entries_resp_valid": entries_resp_valid,
                    "ifu_resp_valid": ifu_resp_valid,
                    "downstream_witness": int(
                        entries_resp_valid == 1 or ifu_resp_valid == 1
                    ),
                    "entries_need_resend": entries_need_resend,
                    "ifu_need_resend": ifu_need_resend,
                    "pipeline_need_resend": pipeline_need_resend,
                    "need_resend": int(
                        entries_need_resend == 1
                        or ifu_need_resend == 1
                        or pipeline_need_resend == 1
                    ),
                }
            )

    env.register_pre_drive_cycle_observer(capture_uncache_response)
    samples = uncache._register_prev_half_rvi_observer(env)
    env.backend_model.set_can_accept(1)
    uncache._force_redirect_to(env, plan.cross_page_pc)
    assert uncache._wait_for_request_addr(
        env, plan.first_beat_pa, max_cycles=6000
    ), env.uncache_agent.get_stats()
    assert uncache._wait_for_request_addr(
        env, plan.second_page_beat_pa, max_cycles=6000
    ), env.uncache_agent.get_stats()

    stats = env.uncache_agent.get_stats()
    assert plan.second_page_beat_pa in stats.get("request_addrs", []), stats
    assert not any(
        item["handshake"] == 1
        and item["source"] == 0
        and item["address"] == plan.second_page_beat_pa
        for item in response_handshakes
    ), response_handshakes
    assert any(int(sample["need_resend"]) == 1 for sample in samples), {
        "reason": "first-page tail RVI never asserted needResend",
        "samples": samples[-32:],
    }
    assert any(
        int(sample["s0"]) == 1
        or (int(sample["s1"]) == 1 and int(sample["s1_pipeline_valid"]) == 1)
        or (int(sample["s2"]) == 1 and int(sample["s2_valid"]) == 1)
        for sample in samples
    ), {"reason": "saved half-RVI state was never observable", "samples": samples[-32:]}

    # The response latency lower bound is 80 cycles, so 0..6 extra cycles keep
    # cancellation deterministic and strictly before the second response.
    for _ in range(plan.cancel_delay):
        env.step(1)
    assert not any(
        item["handshake"] == 1
        and item["source"] == 0
        and item["address"] == plan.second_page_beat_pa
        for item in response_handshakes
    ), response_handshakes

    queued_cycle = int(env.current_cycle)
    uncache._force_redirect_to(env, plan.recovery_va)
    assert uncache._wait_for_observed_pc(
        env, plan.recovery_va, max_cycles=8000
    ), {
        "plan": plan.record_parameters(),
        "observations": [
            (int(item.cycle), hex(int(item.pc)), hex(int(item.instr)))
            for item in env.monitor.observations[-32:]
        ],
        "uncache": env.uncache_agent.get_stats(),
    }

    redirect_cycles = [
        int(sample["cycle"])
        for sample in samples
        if int(sample["cycle"]) > queued_cycle and int(sample["backend_redirect"]) == 1
    ]
    assert redirect_cycles, {
        "reason": "backend redirect was not observed",
        "samples": samples[-32:],
    }
    redirect_cycle = min(redirect_cycles)
    target_observation = next(
        item
        for item in env.monitor.observations
        if int(item.cycle) >= redirect_cycle and int(item.pc) == plan.recovery_va
    )
    assert int(target_observation.instr) == plan.recovery_instruction
    assert not bool(target_observation.is_rvc)

    redirect_window = [
        sample
        for sample in samples
        if redirect_cycle <= int(sample["cycle"]) <= int(target_observation.cycle)
    ]
    assert any(_half_rvi_state_is_quiescent(sample) for sample in redirect_window), {
        "reason": "backend cancellation did not clear the saved half-RVI state",
        "redirect_window": redirect_window,
    }
    first_active_s1 = next(
        (
            sample
            for sample in samples
            if int(sample["cycle"]) > redirect_cycle
            and int(sample["s1_pipeline_valid"]) == 1
        ),
        None,
    )
    assert first_active_s1 is not None, samples[-32:]
    assert int(first_active_s1["s1"]) == 0, first_active_s1
    assert not any(
        int(item.pc) == plan.cross_page_pc
        for item in env.monitor.observations
        if int(item.cycle) >= redirect_cycle
    )

    second_response_handshake = None
    response_timeout_cycles = plan.uncache_latency + 512
    for _ in range(response_timeout_cycles):
        after_redirect = [
            item
            for item in response_handshakes
            if item["cycle"] > redirect_cycle and item["valid"] == 1
        ]
        for item in after_redirect:
            assert item["source"] == 0, {
                "reason": "second-page D response used the wrong source",
                "handshake": item,
                "expected_source": 0,
            }
            assert item["grant_valid"] == 1, {
                "reason": "external d_valid was not accepted by entry 0",
                "handshake": item,
            }
            assert item["internal_receive_valid"] == 1, {
                "reason": "entry grant witness was not asserted",
                "handshake": item,
            }
            assert item["entry_state"] == 2, {
                "reason": "entry 0 was not in RefillResp when D arrived",
                "handshake": item,
                "expected_state": 2,
            }
            assert item["handshake"] == 1, {
                "reason": "D event did not satisfy the exact 625 receive predicate",
                "handshake": item,
                "required": "d_valid && source==0 && grant_valid && state==2",
            }
            assert item["address"] == plan.second_page_beat_pa, {
                "reason": "second-page D response retained the wrong request address",
                "handshake": item,
                "expected_address": plan.second_page_beat_pa,
            }
            second_response_handshake = item
            break
        if second_response_handshake is not None:
            break
        env.step(1)

    assert second_response_handshake is not None, {
        "reason": "timed out waiting for real DUT acceptance of the second-page response",
        "redirect_cycle": redirect_cycle,
        "expected_address": plan.second_page_beat_pa,
        "expected_source": 0,
        "timeout_cycles": response_timeout_cycles,
        "response_handshakes": response_handshakes[-64:],
    }

    second_response_downstream = None
    for _ in range(response_timeout_cycles):
        downstream_rows = [
            item
            for item in response_handshakes
            if item["cycle"] > second_response_handshake["cycle"]
            and item["downstream_witness"] == 1
        ]
        for item in downstream_rows:
            assert item["address"] == plan.second_page_beat_pa, {
                "reason": "downstream response witness retained the wrong request address",
                "downstream": item,
                "expected_address": plan.second_page_beat_pa,
            }
            assert item["entries_resp_valid"] == 1 or item["ifu_resp_valid"] == 1
            second_response_downstream = item
            break
        if second_response_downstream is not None:
            break
        env.step(1)

    assert second_response_downstream is not None, {
        "reason": "timed out waiting for downstream response witness after DUT receive",
        "redirect_cycle": redirect_cycle,
        "receive_cycle": second_response_handshake["cycle"],
        "expected_address": plan.second_page_beat_pa,
        "timeout_cycles": response_timeout_cycles,
        "response_handshakes": response_handshakes[-64:],
    }
    assert not env.monitor.get_errors(), env.monitor.get_errors()
    assert not env.get_errors(), env.get_errors()

    env._emit_event(
        "ifu.page_tail_rvi_cancel_inflight",
        {
            "plan": plan.record_parameters(),
            "redirect_cycle": redirect_cycle,
            "first_active_s1": first_active_s1,
            "target_observation": {
                "cycle": int(target_observation.cycle),
                "pc": int(target_observation.pc),
                "instr": int(target_observation.instr),
            },
            "second_page_response_handshake": second_response_handshake,
            "second_page_response_downstream": second_response_downstream,
            "second_page_drain_witness": {
                **second_response_handshake,
                "entries_resp_valid": second_response_downstream[
                    "entries_resp_valid"
                ],
                "ifu_resp_valid": second_response_downstream["ifu_resp_valid"],
                "downstream_witness": second_response_downstream[
                    "downstream_witness"
                ],
                "entries_need_resend": second_response_downstream[
                    "entries_need_resend"
                ],
                "ifu_need_resend": second_response_downstream[
                    "ifu_need_resend"
                ],
                "pipeline_need_resend": second_response_downstream[
                    "pipeline_need_resend"
                ],
                "need_resend": second_response_downstream["need_resend"],
                "downstream_cycle": second_response_downstream["cycle"],
            },
            "second_response_drained": True,
        },
    )


@pytest.mark.funcov_tps(*TESTPOINTS)
@pytest.mark.funcov_bins(*BINS)
@pytest.mark.skipif(not _RUN_DUT, reason="requires real Frontend DUT")
def test_daily_random_page_tail_rvi_second_page_fault_or_cancel(env):
    """Seeded candidate for page-tail RVI second-page fault or cancellation."""
    base_seed, seed, rng = scenario_rng(_SCENARIO_LABEL)
    plan = build_plan(rng, base_seed=base_seed, seed=seed)
    record_scenario(
        env,
        _SCENARIO_LABEL,
        base_seed=base_seed,
        seed=seed,
        parameters=plan.record_parameters(),
    )
    if plan.trigger_mode == "second_page_fault":
        _run_second_page_fault(env, plan)
    else:
        _run_cancel_inflight(env, plan)
