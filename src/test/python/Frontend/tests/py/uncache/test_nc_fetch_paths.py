from __future__ import annotations

import hashlib
import json
import os
from pathlib import Path

import pytest

from env.funcov.py.ifu.mmio_nc_owner_funcov import (
    derive_nc_pending,
    read_nc_timing_runtime_snapshot,
)
from env.model.golden_trace import GoldenTrace, TraceEntry
from env.sequences import (
    TranslationPmpPmaEntry,
    TranslationPte,
    TranslationPtwResponseOverride,
    TranslationScenario,
    TranslationScenarioBuilder,
)
from env.runtime.frontend_init import (
    FrontendInitConfig,
    PrepareTranslationScenario,
    initialize_frontend,
)
from env.support import PmpPmaConfig, RandomPc, record_scenario, scenario_rng
from tests.py.support import translation_faults
from tests.py.support.cfvec import iter_valid_cfvec_slots, read_cfvec_exception_bits
from tests.py.support.instructions import encode_jal_x0 as _encode_jal_x0
from tests.py.support.dut_support import (
    _wait_for_req_count,
    _wait_for_req_delta,
    _wait_for_resp_count,
    _wait_for_resp_delta,
    read_dut_signal,
    run_until,
)
from tests.py.support import uncache_scenarios as uncache
from tests.py.uncache.support import (
    make_nc_mixed_program,
    prepare_sv39_cfi_stream,
    prepare_sv39_dual_stream,
    sv39_layout_entry,
)

_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


_NC_TIMING_SNAPSHOT_KEYS = {
    "backend_redirect": "backend_redirect",
    "ifu_flush": "ifu_flush",
    "uncache_resp_valid": "resp_valid",
    "instr_uncache_resp_valid": "instr_resp_valid",
    "uncache_state": "uncache_state",
    "to_ibuffer_valid": "to_valid",
    "to_ibuffer_ready": "to_ready",
    "to_ibuffer_enq": "to_enq",
    "exception_cross_page": "to_exception_cross_page",
    "exception_type": "to_exception",
    "prev_end_half_rvi": "prev_end_half",
    "wb_path_valid": "wb_path_valid",
    "wb_redirect": "checker_redirect",
    "tl_a_valid": "tl_a_valid",
    "s2_req_uncache": "s2_req_uncache",
    "s2_pbmt": "s2_pbmt",
}

_IFU_UNCACHE_REQ_VALID_SIGNALS = (
    "Frontend_top.Frontend.inner_ifu.uncacheUnit.io_req_valid",
    "TOP.Frontend_top.Frontend.inner_ifu.uncacheUnit.io_req_valid",
)
_NC_TIMING_DIRECT_SIGNALS = {
    "backend_redirect": ("Frontend_top.Frontend.inner_ftq.backendRedirect_valid",),
    "ifu_flush": ("Frontend_top.Frontend.inner_ifu.__Vtogcov__s2_flush",),
    "uncache_resp_valid": ("Frontend_top.Frontend.inner_ifu.uncacheUnit.__Vtogcov__io_resp_valid",),
    "wb_path_valid": ("Frontend_top.Frontend.inner_ifu.wbValid",),
    "wb_redirect": ("Frontend_top.Frontend.inner_ifu.__Vtogcov__wbRedirect_valid",),
}


def _register_nc_timing_observer(env) -> list[dict]:
    samples: list[dict] = []
    nc_active = False

    def capture(cycle, current_env) -> None:
        nonlocal nc_active
        snapshot = read_nc_timing_runtime_snapshot(None, current_env.dut)
        missing = [
            snapshot_key
            for snapshot_key in _NC_TIMING_SNAPSHOT_KEYS.values()
            if snapshot[snapshot_key] is None
        ]
        assert not missing, {"missing_runtime_semantics": missing}
        sample = {
            name: int(snapshot[snapshot_key])
            for name, snapshot_key in _NC_TIMING_SNAPSHOT_KEYS.items()
        }
        sample.update(
            {
                name: uncache._require_first_dut_signal(current_env, signal_names)
                for name, signal_names in _NC_TIMING_DIRECT_SIGNALS.items()
            }
        )
        sample["nc_pending"] = int(
            derive_nc_pending(snapshot, nc_active=bool(nc_active))
        )
        sample["cycle"] = int(cycle)
        sample["uncache_req_valid"] = uncache._require_first_dut_signal(
            current_env, _IFU_UNCACHE_REQ_VALID_SIGNALS
        )
        sample["tl_d_valid"] = int(current_env.uncache_if.d_valid.value)
        sample["backend_redirect_drive"] = int(
            current_env.backend_to_ftq_if.redirect_valid.value
        )
        samples.append(sample)
        nc_candidate = (
            snapshot["s2_valid"] == 1
            and snapshot["s2_req_uncache"] == 1
            and snapshot["s2_pmp_mmio"] == 0
            and snapshot["s2_pbmt"] == uncache._PBMT_NC
        )
        req_fire = (
            snapshot.get("req_valid") == 1 and snapshot.get("req_ready") == 1
        )
        if snapshot["ifu_flush"] == 1 or snapshot["backend_redirect"] == 1:
            nc_active = False
        elif nc_candidate and snapshot.get("s2_use_uncache") == 1 and req_fire:
            nc_active = True
        elif snapshot["resp_valid"] == 1:
            nc_active = False

    env.register_pre_drive_cycle_observer(capture)
    return samples


def _s2_has_taken_prediction_at(env, target_pc: int) -> bool:
    for slot in range(35):
        prefix = f"Frontend_top.Frontend.inner_ifu.s2_alignedInstrVec_{slot}_"
        if uncache._require_first_dut_signal(env, (prefix + "valid",)) != 1:
            continue
        pc = uncache._require_first_dut_signal(
            env,
            (f"Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_{slot}_addr",),
        ) << 1
        if (
            int(pc) == int(target_pc)
            and uncache._require_first_dut_signal(env, (prefix + "isPredTaken",)) == 1
        ):
            return True
    return False


def _register_cfvec_exception_observer(env) -> list[dict]:
    records: list[dict] = []

    def capture(cycle, current_env) -> None:
        observe = current_env.backend_cfvec_if
        for slot in iter_valid_cfvec_slots(observe):
            bits = read_cfvec_exception_bits(observe, slot, nonzero=True)
            if bits:
                records.append(
                    {
                        "cycle": int(cycle),
                        "slot": int(slot),
                        "pc": current_env.observed_cfvec_pc(slot),
                        "foldpc": int(observe.cfvec_foldpc[slot].value),
                        "cross_page": int(
                            observe.cfvec_cross_page_ipf_fix[slot].value
                        ),
                        "bits": bits,
                    }
                )

    env.register_cycle_observer(capture)
    return records


def _configure_exec_attrs_for_pages(env, pages: tuple[int, ...]) -> None:
    for index, page in enumerate(pages):
        uncache._configure_exec_pmp(
            env, base_addr=page, size=uncache._SV39_PAGE_SIZE, index=index,
        )
        uncache._configure_exec_cacheable_pma(
            env, base_addr=page, size=uncache._SV39_PAGE_SIZE, index=index,
        )


def _record_nc_scenario(
    env,
    scenario_label: str,
    *,
    base_seed: int,
    seed: int,
    mapping,
    ordinal: int = 0,
    payload: bytes | bytearray | None = None,
    parameters: dict | None = None,
) -> None:
    details = {
        "vaddr": int(mapping.vaddr),
        "paddr": int(mapping.paddr),
        "paddr_pages": [int(page) for page in mapping.paddr_pages],
        **(parameters or {}),
    }
    if payload is not None:
        details["payload_sha256"] = hashlib.sha256(bytes(payload)).hexdigest()
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        ordinal=ordinal,
        parameters=details,
    )


def _nc_cross_page_fault_scenario(
    *,
    entry: RandomPc,
    s2xlate: int,
    response_field: str,
    expected_result: str,
    scenario_index: int = 0,
) -> tuple[TranslationScenario, int, int]:
    # End on PTE sector lane 7 so the second page requires a new PTW response.
    page_pair_offset = 2 * int(scenario_index) * uncache._SV39_PAGE_SIZE
    cross_page_va = (
        entry.va
        + (8 + 8 * int(scenario_index)) * uncache._SV39_PAGE_SIZE
        - 2
    )
    cross_page_pa = (
        entry.pa
        + page_pair_offset
        + uncache._SV39_PAGE_SIZE
        - 2
    )
    first_page_pa = cross_page_pa & ~(uncache._SV39_PAGE_SIZE - 1)
    payload = int(uncache._ADDI_X0_X0_0).to_bytes(4, "little")
    payload += int(uncache._CNOP).to_bytes(2, "little") * 64
    pmp_entries = tuple(
        TranslationPmpPmaEntry(
            kind="pmp",
            index=page,
            config=PmpPmaConfig(match="napot", read=True, write=True, execute=True),
            addr=first_page_pa + page * uncache._SV39_PAGE_SIZE,
            size=uncache._SV39_PAGE_SIZE,
        )
        for page in range(2)
    )
    pma_entries = tuple(
        TranslationPmpPmaEntry(
            kind="pma",
            index=page,
            config=PmpPmaConfig(
                match="napot",
                read=True,
                write=True,
                execute=True,
                cacheable=True,
                atomic=True,
            ),
            addr=first_page_pa + page * uncache._SV39_PAGE_SIZE,
            size=uncache._SV39_PAGE_SIZE,
        )
        for page in range(2)
    )
    translation = {
        "mode": "bare" if s2xlate == 2 else "sv39",
        "s2xlate": s2xlate,
        "priv_virt": int(s2xlate != 0),
    }
    if s2xlate == 2:
        translation.update(
            {
                "s2_pte": TranslationPte(vmid=7, pbmt=uncache._PBMT_NC),
                "hgatp_vmid": 7,
            }
        )
    elif s2xlate == 3:
        gpa = (
            entry.pa
            + 0x20000
            + page_pair_offset
            + uncache._SV39_PAGE_SIZE
            - 2
        )
        translation.update(
            {
                "gpa": gpa,
                "s1_pte": TranslationPte(
                    asid=5,
                    vmid=7,
                    pbmt=uncache._PBMT_NC,
                ),
                "s2_pte": TranslationPte(vmid=7),
                "vsatp_asid": 5,
                "hgatp_vmid": 7,
            }
        )
    else:
        translation["s1_pte"] = TranslationPte(
            pbmt=uncache._PBMT_NC,
        )
    response_patch = ((response_field, 1),)
    ptw_response_overrides = (
        TranslationPtwResponseOverride(
            vpn=(cross_page_va >> 12) + 1,
            s2xlate=s2xlate,
            patch=response_patch,
        ),
    )
    if s2xlate == 3 and response_field == "s2_gpf":
        ptw_response_overrides += (
            TranslationPtwResponseOverride(
                vpn=(cross_page_va >> 12) + 1,
                s2xlate=s2xlate,
                get_gpa=1,
                patch=response_patch,
            ),
        )
    scenario = TranslationScenario(
        scenario_id=(
            f"nc-cross-page-second-s2xlate-{s2xlate}-{response_field}-"
            f"{scenario_index}"
        ),
        va=cross_page_va,
        pa=cross_page_pa,
        payload=payload,
        page_count=2,
        ptw_response_overrides=ptw_response_overrides,
        expected_path="fault",
        expected_result=expected_result,
        pmp_entries=pmp_entries,
        pma_entries=pma_entries,
        **translation,
    )
    return scenario, cross_page_va, cross_page_pa


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_tl_a_backpressure_holds_payload_until_fire(env):
    """Exercise NC TL-A stall/stability/release with a non-MMIO PBMT.NC page."""
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    _expected_block, mapping = uncache._prepare_sv39_mapped_pbmt_nc_cfi_stream(
        env,
        pbmt=uncache._PBMT_NC,
        instr_count=64,
        map_seed=seed,
    )
    stall_cycles = rng.randint(4, 16)
    _record_nc_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        mapping=mapping,
        parameters={
            "stall_cycles": stall_cycles,
            "expected_path": "a_stall_hold_then_release",
        },
    )
    uncache._initialize_sv39_fetch(env, reset_vector=mapping.vaddr)
    uncache._configure_exec_attrs_for_mapping(env, mapping)
    env.uncache_agent.set_a_ready(0)
    uncache._force_redirect_to(env, mapping.vaddr)

    assert _wait_for_resp_delta(env, env.ptw_agent, max_cycles=6000), env.ptw_agent.get_stats()
    assert uncache._wait_for_uncache_a_valid_addr(
        env, mapping.paddr, max_cycles=6000
    ), {
        "mapping": mapping,
        "ptw": env.ptw_agent.get_stats(),
        "uncache": env.uncache_agent.get_stats(),
    }

    stalled_addr = int(env.uncache_if.a_bits_address.value)
    req_before = int(env.uncache_agent.get_stats().get("req_count", 0))
    assert int(env.uncache_if.a_valid.value) == 1
    assert int(env.uncache_if.a_ready.value) == 0
    assert stalled_addr == int(mapping.paddr)

    env.step(stall_cycles)
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) == req_before
    assert int(env.uncache_if.a_valid.value) == 1
    assert int(env.uncache_if.a_bits_address.value) == stalled_addr

    env.uncache_agent.set_a_ready(None)
    assert _wait_for_req_delta(env, env.uncache_agent, max_cycles=6000) > req_before
    assert _wait_for_resp_delta(env, env.uncache_agent, max_cycles=6000) > 0
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) > req_before
    assert int(env.uncache_agent.get_stats().get("resp_count", 0)) > 0
    assert not env.memory.is_mmio(mapping.paddr)
    assert mapping.paddr in env.uncache_agent.get_stats().get("request_addrs", [])
    assert uncache._wait_for_observed_pc(env, mapping.vaddr, max_cycles=12000)
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "fault,expected_exception_bit",
    [
        pytest.param({"corrupt": 1}, 19, id="corrupt-hwe"),
        pytest.param({"corrupt": 1, "denied": 1}, 1, id="denied-iaf"),
    ],
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_d_response_fault_reports_exception(env, fault, expected_exception_bit):
    """Exercise NC D corrupt/denied responses and require an exception-marked cfVec."""
    scenario_label = "stimulus"
    ordinal = int(bool(fault.get("denied")))
    base_seed, seed, rng = scenario_rng(scenario_label, ordinal=ordinal)
    _expected_block, mapping = uncache._prepare_sv39_mapped_pbmt_nc_cfi_stream(
        env,
        pbmt=uncache._PBMT_NC,
        instr_count=64,
        map_seed=seed,
    )
    latency = rng.randint(1, 16)
    env.uncache_agent.configure(latency=latency, mmio_latency=latency)
    _record_nc_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        ordinal=ordinal,
        mapping=mapping,
        parameters={
            "fault": fault,
            "expected_exception_bit": expected_exception_bit,
            "latency": latency,
        },
    )
    uncache._initialize_sv39_fetch(env, reset_vector=mapping.vaddr)
    uncache._configure_exec_attrs_for_mapping(env, mapping)
    env.uncache_agent.inject_response_fault_at(mapping.paddr, **fault)
    exception_records = _register_cfvec_exception_observer(env)
    uncache._force_redirect_to(env, mapping.vaddr)

    assert _wait_for_resp_delta(env, env.ptw_agent, max_cycles=6000), env.ptw_agent.get_stats()
    assert uncache._wait_for_request_addr(env, mapping.paddr, max_cycles=6000), {
        "mapping": mapping,
        "uncache": env.uncache_agent.get_stats(),
    }
    assert _wait_for_resp_delta(env, env.uncache_agent, max_cycles=6000) > 0
    assert uncache._wait_for_monitor_exception(env, max_cycles=6000)

    stats = env.uncache_agent.get_stats()
    assert not env.memory.is_mmio(mapping.paddr)
    assert int(stats.get("req_count", 0)) > 0
    assert int(stats.get("resp_count", 0)) > 0
    assert int(stats.get("corrupt_resp_count", 0)) == int(fault.get("corrupt", 0))
    assert int(stats.get("denied_resp_count", 0)) == int(fault.get("denied", 0))
    assert env.monitor.exception_mark_count > 0
    assert any(
        record["pc"] == int(mapping.vaddr)
        and record["bits"] == (int(expected_exception_bit),)
        for record in exception_records
    ), {
        "expected_pc": hex(int(mapping.vaddr)),
        "expected_exception_bit": int(expected_exception_bit),
        "exception_records": exception_records,
    }
    assert all(record["pc"] != 0 for record in exception_records), exception_records
    assert not env.monitor.get_errors()


@pytest.mark.parametrize("is_rvc", [pytest.param(False, id="rvi"), pytest.param(True, id="rvc")])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_8b_tail_delivery_uses_correct_second_beat_policy(env, tmp_path, is_rvc):
    """Exercise NC 8B-tail RVI resend and RVC no-resend at physical offset ...e."""
    scenario_label = "stimulus"
    ordinal = int(bool(is_rvc))
    base_seed, seed, rng = scenario_rng(scenario_label, ordinal=ordinal)
    payload = bytearray(int(uncache._CNOP).to_bytes(2, "little") * 7)
    if is_rvc:
        payload.extend(int(uncache._CNOP).to_bytes(2, "little"))
    else:
        payload.extend(int(uncache._ADDI_X0_X0_0).to_bytes(4, "little"))
    payload.extend(int(uncache._CNOP).to_bytes(2, "little") * 128)
    bin_path = tmp_path / ("nc_8b_tail_rvc.bin" if is_rvc else "nc_8b_tail_rvi.bin")
    bin_path.write_bytes(bytes(payload))

    _expected_block, mapping = uncache._prepare_sv39_mapped_pbmt_nc_cfi_stream(
        env,
        pbmt=uncache._PBMT_NC,
        bin_path=bin_path,
        map_seed=seed,
    )
    latency = rng.randint(1, 16)
    env.uncache_agent.configure(latency=latency, mmio_latency=latency)
    _record_nc_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        ordinal=ordinal,
        mapping=mapping,
        payload=payload,
        parameters={
            "is_rvc": bool(is_rvc),
            "latency": latency,
            "expected_path": "no_resend" if is_rvc else "second_beat_resend",
        },
    )
    uncache._initialize_sv39_fetch(env, reset_vector=mapping.vaddr + 0xE)
    uncache._configure_exec_attrs_for_mapping(env, mapping)
    uncache._force_redirect_to(env, mapping.vaddr + 0xE)

    first_beat = mapping.paddr + 0x8
    second_beat = mapping.paddr + 0x10
    assert _wait_for_resp_delta(env, env.ptw_agent, max_cycles=6000), env.ptw_agent.get_stats()
    assert uncache._wait_for_request_addr(env, first_beat, max_cycles=6000), {
        "mapping": mapping,
        "uncache": env.uncache_agent.get_stats(),
    }
    assert uncache._wait_for_observed_pc(env, mapping.vaddr + 0xE, max_cycles=12000), {
        "mapping": mapping,
        "observed": [(int(obs.pc), int(obs.instr), bool(obs.is_rvc)) for obs in env.monitor.observations[-16:]],
        "uncache": env.uncache_agent.get_stats(),
    }

    observed = next(
        obs for obs in env.monitor.observations if int(obs.pc) == int(mapping.vaddr + 0xE)
    )
    assert bool(observed.is_rvc) is bool(is_rvc)
    if is_rvc:
        stats_at_delivery = env.uncache_agent.get_stats()
        assert stats_at_delivery.get("request_addrs", []).count(first_beat) == 1
        assert second_beat not in stats_at_delivery.get("request_addrs", [])
    else:
        assert uncache._wait_for_request_addr(env, second_beat, max_cycles=6000), {
            "mapping": mapping,
            "uncache": env.uncache_agent.get_stats(),
        }
        assert env.uncache_agent.get_stats().get("request_addrs", []).count(first_beat) == 1
        assert env.uncache_agent.get_stats().get("request_addrs", []).count(second_beat) == 1
        assert int(observed.instr) == int(uncache._ADDI_X0_X0_0)
        assert not bool(observed.is_rvc)
    assert not env.memory.is_mmio(mapping.paddr)
    assert not env.monitor.get_errors()


@pytest.mark.parametrize(
    "instruction,branch_kind",
    [
        pytest.param(0x00001063, "branch", id="branch"),  # BNE x0, x0, +0 (not taken)
        pytest.param(uncache._JAL_X0_PLUS_4, "jump", id="jump"),
    ],
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_cfi_instruction_is_delivered_with_control_flow_type(env, tmp_path, instruction, branch_kind):
    """Follow an NC fallthrough with a taken CFI and verify the recovered instruction."""
    scenario_label = "stimulus"
    ordinal = {"branch": 0, "jump": 1}[branch_kind]
    base_seed, seed, rng = scenario_rng(scenario_label, ordinal=ordinal)
    distance = rng.choice((8, 12, 16, 20, 24, 28))
    # BEQ x0,x0 uses only imm[4:1] for these short forward branches.
    taken = 0x63 | ((distance >> 1) << 8) if branch_kind == "branch" else _encode_jal_x0(distance)
    marker = (rng.randint(1, 2047) << 20) | uncache._ADDI_X0_X0_0
    payload = bytearray(uncache._ADDI_X0_X0_0.to_bytes(4, "little") * 64)
    payload[:4] = instruction.to_bytes(4, "little")
    payload[4:8] = taken.to_bytes(4, "little")
    payload[4 + distance:8 + distance] = marker.to_bytes(4, "little")
    bin_path = tmp_path / f"nc_{branch_kind}.bin"
    bin_path.write_bytes(bytes(payload))

    _expected_block, mapping = uncache._prepare_sv39_mapped_pbmt_nc_cfi_stream(
        env,
        pbmt=uncache._PBMT_NC,
        bin_path=bin_path,
        map_seed=seed,
    )
    latency = rng.randint(1, 16)
    env.uncache_agent.configure(latency=latency, mmio_latency=latency)
    _record_nc_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        ordinal=ordinal,
        mapping=mapping,
        payload=payload,
        parameters={
            "branch_kind": branch_kind,
            "instruction": int(instruction),
            "taken_instruction": taken,
            "target_offset": 4 + distance,
            "marker": marker,
            "latency": latency,
        },
    )
    pc = mapping.vaddr
    source = pc + 4
    target = source + distance
    uncache._initialize_sv39_fetch(env, reset_vector=pc)
    uncache._configure_exec_attrs_for_mapping(env, mapping)
    env.backend_model.set_golden_trace(GoldenTrace([
        TraceEntry(0, pc, instruction, 4, branch_kind, branch_kind == "jump", source),
        TraceEntry(1, source, taken, 4, branch_kind, True, target),
        TraceEntry(2, target, marker, 4),
        TraceEntry(3, target + 4, uncache._ADDI_X0_X0_0, 4),
    ]))
    accepted = translation_faults._capture_cfvec_deliveries(env, accepted_only=True)
    feedback = []
    redirects = []

    def observe(cycle, active):
        port = active.backend_to_ftq_if
        for i, valid in enumerate(port.resolve_valid):
            if valid.value:
                feedback.append((
                    port.resolve_bits_ftq_idx_flag[i].value, port.resolve_bits_ftq_idx_value[i].value,
                    port.resolve_bits_ftq_offset[i].value, port.resolve_bits_target_addr[i].value << 1,
                    port.resolve_bits_taken[i].value, port.resolve_bits_mispredict[i].value,
                ))
        if port.redirect_valid.value:
            redirects.append((
                cycle, port.redirect_bits_ftq_idx_flag.value, port.redirect_bits_ftq_idx_value.value,
                port.redirect_bits_ftq_offset.value, port.redirect_bits_pc.value, port.redirect_bits_target.value,
            ))

    env.register_cycle_observer(observe)

    assert _wait_for_resp_delta(env, env.ptw_agent, max_cycles=6000), env.ptw_agent.get_stats()
    assert uncache._wait_for_request_addr(env, mapping.paddr, max_cycles=6000), {
        "mapping": mapping,
        "uncache": env.uncache_agent.get_stats(),
    }
    assert uncache._wait_for_observed_pc(env, mapping.vaddr, max_cycles=12000), {
        "mapping": mapping,
        "observed": [
            (int(obs.pc), int(obs.instr), bool(obs.is_rvc))
            for obs in env.monitor.observations[-16:]
        ],
        "uncache": env.uncache_agent.get_stats(),
    }
    observed = next(obs for obs in env.monitor.observations if int(obs.pc) == int(mapping.vaddr))
    assert int(observed.instr) == int(instruction)
    assert not bool(observed.is_rvc)
    assert run_until(env, lambda: redirects and accepted and accepted[-1]["cycle"] > redirects[0][0], max_cycles=2000), (
        accepted[-8:], feedback, redirects,
    )
    assert env.branch_checker.get_stats()["by_type"][branch_kind] >= 2
    assert [(item["pc"], item["instr"]) for item in accepted[:2]] == [(pc, instruction), (source, taken)]
    first, second = accepted[:2]
    owner = (second["ftq_flag"], second["ftq_value"], second["ftq_offset"])
    assert len(feedback) == 2, feedback
    # NC starts with a not-taken prediction. JAL +4 changes direction but not the next PC.
    first_taken = branch_kind == "jump"
    assert (first["ftq_flag"], first["ftq_value"], first["ftq_offset"], source, first_taken, first_taken) in feedback
    assert (*owner, target, 1, 1) in feedback, feedback
    assert [event[1:] for event in redirects] == [(*owner, source, target)], redirects
    recovered = next(item for item in accepted if item["cycle"] > redirects[0][0])
    assert (recovered["pc"], recovered["instr"]) == (target, marker), recovered
    wrap, index = divmod(owner[1] + 1, env.backend_model.ftq_size)
    assert (recovered["ftq_flag"], recovered["ftq_value"]) == (owner[0] ^ wrap, index), recovered
    assert all(not item["exception_bits"] and not item["is_rvc"] for item in (first, second, recovered))
    assert not env.memory.is_mmio(mapping.paddr)
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_mixed_beat_types_preserve_delivery_order_and_pc_progress(env, tmp_path):
    """Check a randomized NC stream containing mixed RVI and RVC instructions."""
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    payload, expected = make_nc_mixed_program(rng)
    bin_path = tmp_path / "nc_mixed_beat_types.bin"
    bin_path.write_bytes(bytes(payload))

    _expected_block, mapping = uncache._prepare_sv39_mapped_pbmt_nc_cfi_stream(
        env,
        pbmt=uncache._PBMT_NC,
        bin_path=bin_path,
        map_seed=seed,
    )
    uncache._initialize_sv39_fetch(env, reset_vector=mapping.vaddr)
    _configure_exec_attrs_for_pages(env, mapping.paddr_pages)
    rounds = []
    target = 0
    while target < len(expected):
        target = min(len(expected), target + rng.randint(64, 96))
        rounds.append({"target": target, "latency": rng.randint(1, 16), "hold_cycles": rng.randint(0, 8)})
    env.uncache_agent.configure(latency=rounds[0]["latency"])
    _record_nc_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        mapping=mapping,
        payload=payload,
        parameters={
            "rounds": rounds,
            "instruction_count": len(expected),
        },
    )
    accepted = translation_faults._capture_cfvec_deliveries(env, accepted_only=True)
    uncache._force_redirect_to(env, mapping.vaddr)

    assert _wait_for_resp_delta(env, env.ptw_agent, max_cycles=6000), env.ptw_agent.get_stats()
    assert _wait_for_req_count(env, env.uncache_agent, 1, max_cycles=12000), {
        "mapping": mapping,
        "uncache": env.uncache_agent.get_stats(),
    }
    expected_observations = [
        (mapping.vaddr + offset, instruction, is_rvc)
        for offset, instruction, is_rvc in expected
    ]
    for parameters in rounds:
        env.uncache_agent.configure(latency=parameters["latency"])
        env.backend_model.set_can_accept(0)
        env.step(parameters["hold_cycles"])
        env.backend_model.set_can_accept(1)
        assert run_until(
            env, lambda: len(accepted) >= parameters["target"] or bool(env.get_errors()), max_cycles=8000,
        ), {"parameters": parameters, "accepted": len(accepted), "uncache": env.uncache_agent.get_stats()}
        delivered = accepted[:parameters["target"]]
        assert [(item["pc"], item["instr"], item["is_rvc"]) for item in delivered] == (
            expected_observations[:parameters["target"]]
        ), {"parameters": parameters, "tail": delivered[-16:]}
        assert all(not item["exception_bits"] for item in delivered)
        assert not env.get_errors()

    expected_requests = []
    for offset, _, is_rvc in expected:
        for byte_offset in (offset, offset + 2) if not is_rvc and offset % 8 == 6 else (offset,):
            page, within_page = divmod(byte_offset, uncache._SV39_PAGE_SIZE)
            expected_requests.append(mapping.paddr_pages[page] + (within_page & ~7))
    stats = env.uncache_agent.get_stats()
    assert stats["request_addrs"][:len(expected_requests)] == expected_requests, stats
    assert stats["response_addrs"][:len(expected_requests)] == expected_requests, stats
    assert all(record["mem_page_type_nc"] == 1 for record in stats["request_records"]), stats
    assert all(record["mem_back_type_mm"] == 1 for record in stats["request_records"]), stats
    assert stats["response_addrs"] == stats["request_addrs"][: len(stats["response_addrs"])], stats
    assert all(not env.memory.is_mmio(page) for page in mapping.paddr_pages)
    assert not env.monitor.get_errors()
    assert not env.get_errors()
    env.logger.info(
        "NC mixed stream: checked_instructions=%d checked_requests=%d rounds=%d",
        len(expected), len(expected_requests), len(rounds),
    )


@pytest.mark.parametrize("is_rvc", [pytest.param(False, id="rvi"), pytest.param(True, id="rvc")])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_page_tail_delivery_uses_correct_next_page_policy(env, tmp_path, is_rvc):
    """Exercise a real NC page tail at the sampler-compatible physical ...ffe offset."""
    scenario_label = "stimulus"
    ordinal = int(bool(is_rvc))
    base_seed, seed, rng = scenario_rng(scenario_label, ordinal=ordinal)
    payload = bytearray(
        int(uncache._CNOP).to_bytes(2, "little")
        * (uncache._SV39_PAGE_SIZE // 2 + 128)
    )
    instruction = uncache._CNOP
    if not is_rvc:
        # A nonzero upper half distinguishes a real stitch from a dropped second response.
        instruction = (rng.randint(1, 2047) << 20) | uncache._ADDI_X0_X0_0
        payload[uncache._SV39_PAGE_SIZE - 2 : uncache._SV39_PAGE_SIZE + 2] = instruction.to_bytes(4, "little")
    bin_path = tmp_path / ("nc_page_tail_rvc.bin" if is_rvc else "nc_page_tail_rvi.bin")
    bin_path.write_bytes(bytes(payload))

    _expected_block, mapping = uncache._prepare_sv39_mapped_pbmt_nc_cfi_stream(
        env,
        pbmt=uncache._PBMT_NC,
        bin_path=bin_path,
        map_seed=seed,
    )
    if is_rvc:
        env.page_table.map_page(
            (mapping.vaddr >> 12) + 1,
            mapping.paddr_pages[1] >> 12,
            v=1,
            r=1,
            x=1,
            pbmt=uncache._PBMT_PMA,
        )
    tail_vaddr = mapping.vaddr + uncache._SV39_PAGE_SIZE - 2
    tail_paddr = mapping.paddr + uncache._SV39_PAGE_SIZE - 2
    first_beat = tail_paddr & ~(uncache._UNCACHE_BEAT_BYTES - 1)
    next_page = mapping.paddr_pages[1]

    latency = rng.randint(8, 24)
    env.uncache_agent.configure(latency=latency, mmio_latency=latency)
    _record_nc_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        ordinal=ordinal,
        mapping=mapping,
        payload=payload,
        parameters={
            "is_rvc": bool(is_rvc),
            "latency": latency,
            "expected_path": "next_page_cacheable" if is_rvc else "cross_page_resend",
            "instruction": instruction,
        },
    )
    uncache._initialize_sv39_fetch(env, reset_vector=tail_vaddr)
    _configure_exec_attrs_for_pages(env, mapping.paddr_pages)
    timing_samples = _register_nc_timing_observer(env)
    uncache._force_redirect_to(env, tail_vaddr)

    assert _wait_for_resp_delta(env, env.ptw_agent, max_cycles=6000), env.ptw_agent.get_stats()
    assert uncache._wait_for_request_addr(env, first_beat, max_cycles=6000), {
        "mapping": mapping,
        "uncache": env.uncache_agent.get_stats(),
    }
    if not is_rvc:
        assert uncache._wait_for_request_addr(env, next_page, max_cycles=12000), {
            "mapping": mapping,
            "uncache": env.uncache_agent.get_stats(),
        }
    assert uncache._wait_for_observed_pc(env, tail_vaddr, max_cycles=12000), {
        "mapping": mapping,
        "observed": [
            (int(obs.pc), int(obs.instr), bool(obs.is_rvc))
            for obs in env.monitor.observations[-16:]
        ],
        "uncache": env.uncache_agent.get_stats(),
    }

    observed = next(obs for obs in env.monitor.observations if int(obs.pc) == int(tail_vaddr))
    stats_at_delivery = env.uncache_agent.get_stats()
    assert not env.memory.is_mmio(tail_paddr)
    assert stats_at_delivery.get("request_addrs", []).count(first_beat) == 1
    assert bool(observed.is_rvc) is bool(is_rvc)
    if is_rvc:
        assert next_page not in stats_at_delivery.get("request_addrs", [])
        assert _wait_for_req_delta(env, env.icache_agent, max_cycles=6000) > 0
        assert uncache._wait_for_observed_pc(
            env, mapping.vaddr + uncache._SV39_PAGE_SIZE, max_cycles=12000
        ), {
            "mapping": mapping,
            "icache": env.icache_agent.get_stats(),
            "uncache": env.uncache_agent.get_stats(),
            "observed": [hex(int(obs.pc)) for obs in env.monitor.observations[-16:]],
        }
        next_observed = next(
            obs
            for obs in env.monitor.observations
            if int(obs.pc) == int(mapping.vaddr + uncache._SV39_PAGE_SIZE)
        )
        assert bool(next_observed.is_rvc)
        assert int(next_observed.instr) == int(uncache._ADDI_X0_X0_0)
        assert next_page not in env.uncache_agent.get_stats().get("request_addrs", [])
    else:
        assert next_page in stats_at_delivery.get("request_addrs", [])
        assert stats_at_delivery.get("request_addrs", []).count(next_page) == 1
        assert int(observed.instr) == instruction
        resumed = [
            sample
            for sample in timing_samples
            if sample["prev_end_half_rvi"] == 1
            and sample["to_ibuffer_valid"] == 1
            and sample["to_ibuffer_ready"] == 1
            and int(sample["to_ibuffer_enq"]).bit_count() == 1
        ]
        assert resumed, {
            "reason": "cross-page RVI never resumed from the saved first half",
            "tail_vaddr": hex(int(tail_vaddr)),
            "timing_tail": timing_samples[-32:],
        }
    assert not env.monitor.get_errors()


@pytest.mark.funcov_bins("BIN-1128")
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_page_tail_denied_response_reports_exact_instruction_access_fault(env, tmp_path):
    """Check both first-beat fault causes, no resend and the trap handler delivery."""
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    latency = rng.randint(8, 24)
    payload = bytearray(
        int(uncache._CNOP).to_bytes(2, "little")
        * (uncache._SV39_PAGE_SIZE // 2 + 128)
    )
    payload[uncache._SV39_PAGE_SIZE - 2 : uncache._SV39_PAGE_SIZE + 2] = int(
        uncache._ADDI_X0_X0_0
    ).to_bytes(4, "little")
    bin_path = tmp_path / "nc_page_tail_denied.bin"
    bin_path.write_bytes(bytes(payload))

    physical_pages = (
        uncache._NORMAL_PHYS_BASE,
        uncache._NORMAL_PHYS_BASE + uncache._SV39_PAGE_SIZE,
    )
    _expected_block, mapping = uncache._prepare_sv39_mapped_pbmt_nc_cfi_stream(
        env,
        vaddr=uncache._NORMAL_BASE + 7 * uncache._SV39_PAGE_SIZE,
        paddr_pages=physical_pages,
        pbmt=uncache._PBMT_NC,
        bin_path=bin_path,
    )
    tail_vaddr = mapping.vaddr + uncache._SV39_PAGE_SIZE - 2
    tail_paddr = mapping.paddr + uncache._SV39_PAGE_SIZE - 2
    first_beat = tail_paddr & ~(uncache._UNCACHE_BEAT_BYTES - 1)
    next_page = mapping.paddr_pages[1]

    agent = env.uncache_agent
    accepted = translation_faults._capture_cfvec_deliveries(env, accepted_only=True)
    for ordinal, denied in enumerate(rng.sample([0, 1], 2)):
        handler_offset = rng.randrange(0, 2048, 8)
        handler = mapping.vaddr + handler_offset
        _record_nc_scenario(
            env, scenario_label, base_seed=base_seed, seed=seed, ordinal=ordinal, mapping=mapping, payload=payload,
            parameters={
                "tail_vaddr": tail_vaddr, "tail_paddr": tail_paddr, "latency": latency, "handler": handler,
                "fault": "corrupt_and_denied" if denied else "corrupt",
                "expected_path": "page_tail_exact_instruction_access_fault" if denied else "page_tail_hardware_error",
            },
        )
        agent.configure(latency=latency, mmio_latency=latency)
        uncache._initialize_sv39_fetch(env, reset_vector=tail_vaddr)
        _configure_exec_attrs_for_pages(env, mapping.paddr_pages)
        accepted.clear()
        before = agent.get_stats()
        ptw_before = env.ptw_agent.resp_count
        agent.inject_response_fault_at(first_beat, corrupt=1, denied=denied)
        assert _wait_for_resp_count(env, env.ptw_agent, ptw_before + 1, max_cycles=6000), env.ptw_agent.get_stats()
        assert _wait_for_resp_count(env, agent, before["resp_count"] + 1, max_cycles=6000), agent.get_stats()
        assert uncache._wait_for_monitor_exception(env, max_cycles=6000)
        stats = agent.get_stats()
        assert stats["corrupt_resp_count"] - before["corrupt_resp_count"] == 1
        assert stats["denied_resp_count"] - before["denied_resp_count"] == denied
        assert stats["request_addrs"][before["req_count"]:] == [first_beat], stats
        assert next_page not in stats["request_addrs"]
        assert not env.memory.is_mmio(first_beat)
        uncache._check_page_tail_trap_recovery(
            env, accepted, pc=tail_vaddr, handler=handler, exception_bit=1 if denied else 19,
        )
        assert agent.request_addrs[before["req_count"]:] == [first_beat, mapping.paddr + handler_offset]
        assert not env.monitor.get_errors()
        assert not env.get_errors()


@pytest.mark.funcov_bins("BIN-1127")
@pytest.mark.parametrize(
    "s2xlate,response_field,expected_result,expected_fault",
    translation_faults._CROSS_PAGE_FAULT_CASES,
)
@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True,
)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_cross_page_second_page_translation_fault_has_exact_pc(
    env, frontend_init_config, s2xlate, response_field, expected_result, expected_fault,
):
    _run_nc_cross_page_fault_case(
        env, s2xlate, response_field, expected_result, expected_fault,
    )


def _run_nc_cross_page_fault_case(
    env,
    s2xlate: int,
    response_field: str,
    expected_result: str,
    expected_fault: str,
):
    """Require a PBMT.NC cross-page fault to retain its original virtual PC."""
    scenario_label = (
        f"fault/{s2xlate}/{response_field}/{expected_fault}"
    )
    scenario, cross_page_va, cross_page_pa = _nc_cross_page_fault_scenario(
        entry=sv39_layout_entry(scenario_rng(f"{scenario_label}/pc")[2]),
        s2xlate=s2xlate,
        response_field=response_field,
        expected_result=expected_result,
    )
    scenario, a_stall_cycles = translation_faults.randomize_uncache_cross_page_fault_timing(
        env, scenario, scenario_label=scenario_label, expected_fault=expected_fault,
    )
    env.uncache_agent.set_a_ready(0)
    initialize_frontend(
        env,
        FrontendInitConfig(
            reset_vector=cross_page_va,
            bare_mode=False,
            after_reset=(PrepareTranslationScenario(scenario),),
        ),
    )
    env.monitor.set_expected_pc(cross_page_va)
    exception_records = _register_cfvec_exception_observer(env)
    timing_samples = _register_nc_timing_observer(env)

    first_beat = cross_page_pa & ~(uncache._UNCACHE_BEAT_BYTES - 1)
    uncache._hold_uncache_a_request(env, first_beat, hold_cycles=a_stall_cycles)
    translation_faults.poll_for_oracle_fault(env, max_cycles=12000)

    active = env.translation_oracle.get_active()
    assert int(env.ptw_agent.get_stats().get("response_override_hit_count", 0)) >= 1, {
        "s2xlate": s2xlate,
        "response_field": response_field,
        "ptw": env.ptw_agent.get_stats(),
    }
    assert active is not None and active.get("fault_seen"), {
        "s2xlate": s2xlate,
        "response_field": response_field,
        "active": active,
        "ptw": env.ptw_agent.get_stats(),
        "uncache": env.uncache_agent.get_stats(),
    }
    second_page_vpn = (cross_page_va >> 12) + 1
    assert any(
        int(request["vpn"]) == second_page_vpn
        and int(request["s2xlate"]) == s2xlate
        for request in active["expected_ptw_requests"]
    ), active["expected_ptw_requests"]
    assert active["expected_fault"] == expected_fault
    expected_exception_bit = translation_faults._FAULT_BITS[expected_fault]
    assert uncache._wait_for_monitor_exception(env, max_cycles=12000), {
        "s2xlate": s2xlate,
        "response_field": response_field,
        "active": active,
        "observed": [int(obs.pc) for obs in env.monitor.observations[-16:]],
    }
    assert any(
        record["pc"] == int(cross_page_va)
        and record["bits"] == (expected_exception_bit,)
        and record["cross_page"] == 1
        for record in exception_records
    ), {
        "s2xlate": s2xlate,
        "response_field": response_field,
        "expected_pc": hex(int(cross_page_va)),
        "expected_exception_bit": expected_exception_bit,
        "exception_records": exception_records,
    }
    assert any(int(obs.pc) == int(cross_page_va) for obs in env.monitor.observations), {
        "s2xlate": s2xlate,
        "response_field": response_field,
        "expected_pc": hex(int(cross_page_va)),
        "observed": [hex(int(obs.pc)) for obs in env.monitor.observations[-16:]],
    }
    assert all(int(obs.pc) != 0 for obs in env.monitor.observations)
    assert env.monitor.exception_mark_count > 0
    expected_exception_type = {
        "instruction_page_fault": 1,
        "instruction_guest_page_fault": 2,
        "instruction_access_fault": 3,
    }[expected_fault]
    cross_page_samples = [
        sample
        for sample in timing_samples
        if sample["prev_end_half_rvi"] == 1
        and sample["to_ibuffer_valid"] == 1
        and sample["exception_cross_page"] == 1
        and sample["exception_type"] == expected_exception_type
    ]
    assert cross_page_samples, {
        "s2xlate": s2xlate,
        "response_field": response_field,
        "expected_exception_type": expected_exception_type,
        "timing_tail": timing_samples[-32:],
    }
    assert not env.memory.is_mmio(first_beat)
    assert first_beat in env.uncache_agent.get_stats().get("response_addrs", [])
    next_page_pa = (
        cross_page_pa & ~(uncache._SV39_PAGE_SIZE - 1)
    ) + uncache._SV39_PAGE_SIZE
    assert next_page_pa not in env.uncache_agent.get_stats().get(
        "request_addrs", []
    )
    assert env.assert_translation_scenario()["error_count"] == 0
    assert not env.monitor.get_errors()
    assert not env.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_pmp_execute_denied_reports_exact_instruction_access_fault(env):
    """Reject a PBMT.NC fetch before issuing TL-A when PMP denies execute."""
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    ptw_latency = rng.randint(1, 8)
    entry = sv39_layout_entry(scenario_rng(f"{scenario_label}/pc")[2])
    scenario = TranslationScenario(
        scenario_id="nc-pbmt-nc-pmp-execute-denied",
        va=entry.va,
        pa=entry.pa,
        payload=int(uncache._CNOP).to_bytes(2, "little") * 32,
        s1_pte=TranslationPte(pbmt=uncache._PBMT_NC),
        expected_path="fault",
        expected_result="access_fault",
        ptw_response_latency=ptw_latency,
        pmp_entries=(
            TranslationPmpPmaEntry(
                kind="pmp",
                index=0,
                config=PmpPmaConfig(
                    match="napot", read=True, write=True, execute=False
                ),
                addr=entry.pa,
                size=uncache._SV39_PAGE_SIZE,
            ),
        ),
        pma_entries=(
            TranslationPmpPmaEntry(
                kind="pma",
                index=0,
                config=PmpPmaConfig(
                    match="napot",
                    read=True,
                    write=True,
                    execute=True,
                    cacheable=True,
                    atomic=True,
                ),
                addr=entry.pa,
                size=uncache._SV39_PAGE_SIZE,
            ),
        ),
    )
    record_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        parameters={
            "va": scenario.va,
            "pa": scenario.pa,
            "ptw_latency": ptw_latency,
            "expected_fault": "instruction_access_fault",
            "expected_path": "pmp_execute_denied_before_tl_a",
        },
    )
    uncache._initialize_sv39_fetch(env, reset_vector=scenario.va)
    state = TranslationScenarioBuilder(env).build(scenario)
    env.monitor.clear()
    env.monitor.set_expected_pc(scenario.va)
    exception_records = _register_cfvec_exception_observer(env)
    env.arm_translation_scenario(state)
    uncache._force_redirect_to(env, scenario.va)

    translation_faults.poll_for_oracle_fault(env, max_cycles=6000)

    active = env.translation_oracle.get_active()
    assert active is not None and active.get("fault_seen"), {
        "active": active,
        "ptw": env.ptw_agent.get_stats(),
    }
    assert active["expected_fault"] == "instruction_access_fault"
    assert uncache._wait_for_monitor_exception(env, max_cycles=6000)
    assert any(
        record["pc"] == int(scenario.va) and record["bits"] == (1,)
        for record in exception_records
    ), {
        "expected_pc": hex(int(scenario.va)),
        "exception_records": exception_records,
    }
    assert all(record["pc"] != 0 for record in exception_records)
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) == 0
    assert env.assert_translation_scenario()["error_count"] == 0
    assert not env.monitor.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_pending_backend_can_accept_fall_holds_then_releases_response(env):
    """Exercise an NC pending response across a backend canAccept fall/rise."""
    scenario_label = "stimulus"
    base_seed, seed, rng = scenario_rng(scenario_label)
    latency = rng.randint(24, 48)
    hold_cycles = rng.randint(4, 24)
    _expected_block, mapping = prepare_sv39_cfi_stream(env, rng, instr_count=64)
    env.uncache_agent.configure(latency=latency, mmio_latency=latency)
    _record_nc_scenario(
        env,
        scenario_label,
        base_seed=base_seed,
        seed=seed,
        mapping=mapping,
        parameters={
            "latency": latency,
            "hold_cycles": hold_cycles,
            "expected_path": "pending_response_held_then_released",
        },
    )
    uncache._initialize_sv39_fetch(env, reset_vector=mapping.vaddr)
    uncache._configure_exec_attrs_for_mapping(env, mapping)
    uncache._force_redirect_to(env, mapping.vaddr)

    assert _wait_for_resp_delta(env, env.ptw_agent, max_cycles=6000), env.ptw_agent.get_stats()
    assert uncache._wait_for_request_addr(env, mapping.paddr, max_cycles=6000), {
        "mapping": mapping,
        "uncache": env.uncache_agent.get_stats(),
    }
    accepted = translation_faults._capture_cfvec_deliveries(env, accepted_only=True)
    observations_before_fall = len(env.monitor.observations)
    commits_before_fall = int(env.backend_model.commit_count)
    env.backend_model.set_can_accept(0)
    assert run_until(
        env, lambda: len(env.monitor.observations) > observations_before_fall, max_cycles=6000,
    ), env.uncache_agent.get_stats()
    first_valid = int(env.current_cycle)
    env.step(hold_cycles)
    held_observations = env.monitor.observations[observations_before_fall:]
    assert [obs.cycle for obs in held_observations] == list(range(first_valid, first_valid + hold_cycles + 1))
    assert {
        (int(obs.pc), int(obs.instr), bool(obs.is_rvc))
        for obs in held_observations
    } == {
        (
            mapping.vaddr,
            int(_expected_block[0][1]),
            bool(_expected_block[0][2]),
        )
    }, held_observations
    assert int(env.backend_model.commit_count) == commits_before_fall
    assert not accepted, accepted

    release_cycle = int(env.current_cycle)
    env.backend_model.set_can_accept(1)
    assert _wait_for_resp_delta(env, env.uncache_agent, max_cycles=6000) > 0
    assert uncache._wait_for_observed_pc(env, mapping.vaddr, max_cycles=12000), {
        "mapping": mapping,
        "observed": [(int(obs.pc), int(obs.instr), bool(obs.is_rvc)) for obs in env.monitor.observations[-16:]],
        "uncache": env.uncache_agent.get_stats(),
    }
    assert run_until(
        env, lambda: len(accepted) >= len(_expected_block) or bool(env.get_errors()), max_cycles=12000,
    ), {"mapping": mapping, "accepted": accepted, "errors": env.get_errors()}
    delivered = accepted[:len(_expected_block)]
    assert [(item["pc"], item["instr"], item["is_rvc"]) for item in delivered] == _expected_block, delivered
    assert all(item["cycle"] > release_cycle and not item["exception_bits"] for item in delivered), delivered
    stats = env.uncache_agent.get_stats()
    assert not env.memory.is_mmio(mapping.paddr)
    assert int(stats.get("req_count", 0)) > 0
    assert int(stats.get("resp_count", 0)) > 0
    assert mapping.paddr in stats.get("request_addrs", [])
    assert not env.monitor.get_errors()
    assert not env.get_errors()
    Path(env.waveform_path).with_suffix(".nc-hold-release.json").write_text(json.dumps({
        "completed": True, "checked_instructions": len(delivered),
        "release_cycle": release_cycle, "held_observations": len(held_observations),
        "accepted": delivered, "errors": env.get_errors(),
    }, indent=2) + "\n", encoding="utf-8")


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_response_and_redirect_same_cycle_recover_on_cacheable_path(env):
    """Cancel both incoming and registered NC results, then check cacheable recovery."""
    base_seed, seed, rng = scenario_rng("stimulus")
    uncache_latency = rng.randint(40, 64)
    icache_latency = rng.randint(4, 12)
    entry = sv39_layout_entry(scenario_rng("stimulus/pc")[2])
    expected, cacheable_pcs = prepare_sv39_dual_stream(env, entry)
    target = cacheable_pcs[0]
    # Registered results: single-beat RVC, split RVI within a line, split RVI across lines.
    offsets = [rng.choice((56, 58, 60)), rng.randrange(22, 55, 8), 62]
    rng.shuffle(offsets)
    env.uncache_agent.configure(latency=uncache_latency, mmio_latency=uncache_latency)
    env.icache_agent.configure(hit_latency=icache_latency, miss_latency=icache_latency, miss_rate=0.0, seed=seed)
    timing = _register_nc_timing_observer(env)
    accepted = translation_faults._capture_cfvec_deliveries(env, accepted_only=True)
    results = []

    def observe(cycle, active):
        def read(name):
            return read_dut_signal(active, f"Frontend_top.Frontend.inner_ifu.{name}", required=True, wide=True)

        if read("uncacheUnit.io_resp_valid"):
            assert not read("uncacheUnit.io_resp_bits_needResend")
            assert read("s2_flush") and not read("io_toIBuffer_valid")
            assert not read("io_toFtq_wbRedirect_valid")
            results.append((cycle, read("s2_fetchBlock_0_startVAddr_addr") << 1, read("s2_uncacheData")))

    env.register_pre_drive_cycle_observer(observe)
    for ordinal, offset in enumerate([0, *offsets]):
        registered = offset != 0
        split = offset % 8 == 6
        pc = entry.va + offset
        instr = uncache._CNOP
        if split:
            # A dropped second beat would otherwise leave an indistinguishable zero high half.
            instr = (rng.randint(1, 2047) << 20) | uncache._ADDI_X0_X0_0
            env.memory.write_u32(entry.pa + offset, instr)
        record_scenario(
            env, "stimulus", base_seed=base_seed, seed=seed, ordinal=ordinal,
            parameters={
                "source_pc": pc, "target_pc": target, "instr": instr,
                "uncache_latency": uncache_latency, "icache_latency": icache_latency,
                "redirect_delay_from_d": int(registered),
                "expected_path": "registered_result_cancel" if registered else "coincident_response_redirect_to_cacheable",
            },
        )
        # Fetch from reset_vector directly; there is no live redirect source before the first request.
        uncache._initialize_sv39_fetch(env, reset_vector=pc)
        uncache._configure_exec_attrs_16k(env, base_addr=entry.pa & ~0x3FFF)
        timing.clear()
        accepted.clear()
        results.clear()
        agent = env.uncache_agent
        req_start, resp_start = agent.req_count, agent.resp_count
        beats = [entry.pa + (offset & ~7)]
        if split:
            beats.append(beats[0] + 8)
        assert run_until(env, lambda: agent.req_count >= req_start + len(beats), max_cycles=6000), agent.get_stats()
        assert agent.request_addrs[req_start:] == beats
        assert len(agent.pending) == 1, agent.pending
        delay = int(agent.pending[0].ready_cycle) + int(registered) - int(env.current_cycle)
        assert delay > 0
        env.backend_model.inject_redirect(target, "ctrl_redirect", delay_cycles=delay)
        assert _wait_for_resp_delta(env, agent, max_cycles=6000) > 0
        env.step(2 + int(registered))

        # InstrUncacheImp ties D.ready high. Sample D.valid and redirect
        # before either agent drives the next cycle, independent of ready_cycle.
        transfers = [s["cycle"] for s in timing if s["tl_d_valid"]]
        assert len(transfers) == len(beats), transfers
        redirect_cycle = transfers[-1] + int(registered)
        window = {s["cycle"]: s for s in timing[-5:]}
        assert window[redirect_cycle]["backend_redirect_drive"], window
        assert window[transfers[-1] + 1]["instr_uncache_resp_valid"], window
        flush = window[redirect_cycle + 1]
        assert flush["backend_redirect"] and flush["ifu_flush"], window
        assert flush["uncache_resp_valid"] == int(registered), window
        assert _wait_for_req_delta(env, env.icache_agent, max_cycles=6000) > 0, (window, env.ptw_agent.get_stats())
        assert run_until(env, lambda: bool(accepted), max_cycles=12000), (window, env.monitor.observations[-4:])
        assert agent.response_addrs[resp_start:] == beats
        if registered:
            assert len(results) == 1, results
            cycle, result_pc, data = results[0]
            assert (cycle, result_pc) == (redirect_cycle + 1, pc), results
            assert data & (0xFFFFFFFF if split else 0xFFFF) == instr, results
        else:
            assert not results and not any(s["uncache_resp_valid"] for s in timing), timing[-16:]
        first = accepted[0]
        assert (first["pc"], first["instr"], first["is_rvc"]) == (target, *expected[0][1:]), first
        assert not first["exception_bits"] and all(item["pc"] != pc for item in accepted)
        assert uncache._wait_for_observed_pc(env, target, max_cycles=12000)
        observed = next(obs for obs in env.monitor.observations if int(obs.pc) == target)
        assert (int(observed.instr), bool(observed.is_rvc)) == expected[0][1:]
        assert not any(int(obs.pc) == pc for obs in env.monitor.observations)
        assert not env.monitor.get_errors()
        assert not env.get_errors()


@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_nc_request_selection_overlaps_natural_predchecker_redirect(env, tmp_path):
    """Cancel a stale prediction's PBMT.NC request before it becomes pending."""
    source_va = uncache._NORMAL_BASE
    target_va = source_va + uncache._SV39_PAGE_SIZE
    source_branch_offset = 26
    target_branch_offset = uncache._SV39_PAGE_SIZE + uncache._FETCH_BLOCK_SIZE + 26
    source_branch_pc = source_va + source_branch_offset
    target_branch_pc = source_va + target_branch_offset

    payload = bytearray(
        int(uncache._CNOP).to_bytes(2, "little") * uncache._SV39_PAGE_SIZE
    )
    payload[source_branch_offset : source_branch_offset + 4] = _encode_jal_x0(
        target_va - source_branch_pc
    ).to_bytes(4, "little")
    payload[target_branch_offset : target_branch_offset + 4] = _encode_jal_x0(
        source_va - target_branch_pc
    ).to_bytes(4, "little")
    bin_path = tmp_path / "nc_predchecker_overlap.bin"
    bin_path.write_bytes(bytes(payload))

    _expected_block, mapping = uncache._prepare_sv39_mapped_pbmt_nc_cfi_stream(
        env,
        vaddr=source_va,
        paddr_pages=(
            uncache._NORMAL_PHYS_BASE,
            uncache._NORMAL_PHYS_BASE + uncache._SV39_PAGE_SIZE,
        ),
        pbmt=uncache._PBMT_PMA,
        bin_path=bin_path,
    )
    env.icache_agent.configure(hit_latency=8, miss_latency=8, miss_rate=0.0, seed=11)
    env.uncache_agent.configure(latency=24, mmio_latency=24)
    uncache._initialize_sv39_fetch(env, reset_vector=source_va)
    _configure_exec_attrs_for_pages(env, mapping.paddr_pages)
    uncache._force_redirect_to(env, source_va)

    assert run_until(env, lambda: _s2_has_taken_prediction_at(env, source_branch_pc), max_cycles=24000), {
        "reason": "cacheable page-tail JAL did not become a taken prediction",
        "source_branch_pc": hex(int(source_branch_pc)),
        "backend": env.backend_model.get_stats(),
        "icache": env.icache_agent.get_stats(),
        "uncache": env.uncache_agent.get_stats(),
    }
    source_branch_paddr = mapping.paddr_pages[0] + source_branch_offset
    uncache._remap_sv39_page_pbmt(
        env,
        vaddr=target_va,
        paddr=mapping.paddr_pages[1],
        pbmt=uncache._PBMT_NC,
    )
    uncache._pulse_sfence(env, addr=target_va, rs1=1, rs2=0)
    env.monitor.clear()
    env.monitor.set_expected_pc(source_va)
    timing_samples = _register_nc_timing_observer(env)
    uncache_req_count_before_fault = int(
        env.uncache_agent.get_stats().get("req_count", 0)
    )
    uncache._replace_u32_after_redirect_flush(
        env,
        source_branch_paddr,
        uncache._ADDI_X0_X0_0,
        redirect_target=source_va,
        reason="nc_predchecker_overlap",
    )
    timing_samples.clear()
    observations_after_replacement = len(env.monitor.observations)

    overlap = None
    checked_sample_count = 0
    for _ in range(12000):
        for index in range(checked_sample_count, len(timing_samples)):
            current = timing_samples[index]
            if (
                current["uncache_req_valid"] == 1
                and current["s2_req_uncache"] == 1
                and current["s2_pbmt"] == uncache._PBMT_NC
                and current["wb_path_valid"] == 1
                and current["wb_redirect"] == 1
            ):
                overlap = {"current": current}
                break
        checked_sample_count = len(timing_samples)
        if overlap is not None:
            break
        env.step(1)

    assert overlap is not None, {
        "reason": "stale cacheable prediction did not cancel the selected NC request",
        "source_branch_pc": hex(int(source_branch_pc)),
        "target_va": hex(int(target_va)),
        "timing_tail": timing_samples[-64:],
        "backend": env.backend_model.get_stats(),
        "icache": env.icache_agent.get_stats(),
        "uncache": env.uncache_agent.get_stats(),
    }
    assert overlap["current"]["nc_pending"] == 1
    assert overlap["current"]["uncache_state"] == uncache._IFU_UNCACHE_INVALID
    assert overlap["current"]["tl_a_valid"] == 0
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) == uncache_req_count_before_fault
    env.step(1)
    assert timing_samples[-1]["nc_pending"] == 0
    assert timing_samples[-1]["uncache_state"] == uncache._IFU_UNCACHE_INVALID
    assert timing_samples[-1]["tl_a_valid"] == 0
    assert int(env.uncache_agent.get_stats().get("req_count", 0)) == uncache_req_count_before_fault
    assert uncache._wait_for_observed_pc(env, source_branch_pc, max_cycles=6000), {
        "source_branch_pc": hex(int(source_branch_pc)),
        "observed": [hex(int(obs.pc)) for obs in env.monitor.observations[-32:]],
    }
    post_fault_observations = list(
        env.monitor.observations[observations_after_replacement:]
    )
    assert any(int(obs.pc) == int(source_branch_pc) for obs in post_fault_observations)
    assert not any(int(obs.pc) == int(target_va) for obs in post_fault_observations)
    source_branch_obs = next(
        obs for obs in post_fault_observations if int(obs.pc) == int(source_branch_pc)
    )
    assert int(source_branch_obs.instr) == int(uncache._ADDI_X0_X0_0)
    assert not bool(source_branch_obs.is_rvc)
    assert not env.memory.is_mmio(mapping.paddr_pages[1])
    assert not env.monitor.get_errors()
