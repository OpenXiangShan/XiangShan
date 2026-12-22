"""Backend fetch-fault recovery stimulus shared by Frontend tests."""

from __future__ import annotations

from dataclasses import replace

from toffee.bundle import DummySignal

from env.core.transactions import BackendRedirectClass, RedirectTxn
from env.runtime.frontend_init import FrontendInitConfig, InitCallback, initialize_frontend
from env.sequences import (
    InjectRedirectSequence,
    TranslationPmpPmaEntry,
    TranslationPte,
    TranslationPtwResponseOverride,
    TranslationScenario,
    TranslationScenarioBuilder,
)
from env.support import PmpPmaConfig, fold_pc
from tests.py.support.cfvec import iter_valid_cfvec_slots, read_cfvec_exception_bits
from tests.py.support.dut_support import wait_until as _wait_until


_VA = 0x8020_0F00
_PA = 0x8040_0F00
_SINGLE_PAGE_VA = 0x8020_0800
_SINGLE_PAGE_PA = 0x8040_0800
_PAGE_SIZE = 0x1000
_PAYLOAD = b"\x13\x00\x00\x00" * 64
_CROSS_PAGE_PAYLOAD = b"\x13\x00\x00\x00" * 512


def _entry(
    kind: str,
    index: int,
    config: PmpPmaConfig,
    addr: int,
    size: int | None = None,
) -> TranslationPmpPmaEntry:
    return TranslationPmpPmaEntry(kind, index, config, addr, size=size)


def _scenario(
    scenario_id: str,
    *,
    pmp_entries: tuple[TranslationPmpPmaEntry, ...],
    pma_entries: tuple[TranslationPmpPmaEntry, ...],
    va: int = _SINGLE_PAGE_VA,
    pa: int = _SINGLE_PAGE_PA,
    payload: bytes = _PAYLOAD,
    page_count: int = 1,
    priv_imode: int = 1,
    expected_fault: str | None = "instruction_access_fault",
    s1_pte: TranslationPte = TranslationPte(),
    ptw_machine_pbmte: int | None = None,
) -> TranslationScenario:
    return TranslationScenario(
        scenario_id=scenario_id,
        va=va,
        pa=pa,
        payload=payload,
        page_count=page_count,
        mode="sv39",
        priv_imode=priv_imode,
        s1_pte=s1_pte,
        ptw_machine_pbmte=ptw_machine_pbmte,
        pmp_entries=pmp_entries,
        pma_entries=pma_entries,
        expected_path="fault" if expected_fault is not None else "cacheable",
        expected_result="access_fault" if expected_fault is not None else "normal",
    )


def _capture_backend_fault_recovery(env) -> dict[str, list[dict]]:
    records: dict[str, list[dict]] = {"redirects": [], "cfvec": []}

    def capture(cycle: int, active_env) -> None:
        ctrl = active_env.backend_to_ftq_if
        if int(ctrl.redirect_valid.value) == 1:
            records["redirects"].append(
                {
                    "cycle": int(cycle),
                    "pc": int(ctrl.redirect_bits_pc.value),
                    "target_pc": int(ctrl.redirect_bits_target.value),
                    "ftq_flag": int(ctrl.redirect_bits_ftq_idx_flag.value),
                    "ftq_value": int(ctrl.redirect_bits_ftq_idx_value.value),
                    "ftq_offset": int(ctrl.redirect_bits_ftq_offset.value),
                    "level": int(ctrl.redirect_bits_level.value),
                    "backend_iaf": int(ctrl.redirect_bits_backend_iaf.value),
                    "backend_ipf": int(ctrl.redirect_bits_backend_ipf.value),
                    "backend_igpf": int(ctrl.redirect_bits_backend_igpf.value),
                    **{
                        name: int(pin.value)
                        for name, pin in (
                            ("debug_is_ctrl", ctrl.redirect_bits_debug_is_ctrl),
                            ("debug_is_mem_vio", ctrl.redirect_bits_debug_is_mem_vio),
                        )
                        if not isinstance(pin, DummySignal)
                    },
                }
            )

        observe = active_env.backend_cfvec_if
        for slot in iter_valid_cfvec_slots(observe):
            backend_exception = getattr(
                active_env.dut,
                f"io_backend_cfVec_{slot}_bits_backendException",
                None,
            )
            assert backend_exception is not None
            records["cfvec"].append(
                {
                    "cycle": int(cycle),
                    "slot": int(slot),
                    "pc": active_env.observed_cfvec_pc(slot),
                    "foldpc": int(observe.cfvec_foldpc[slot].value),
                    "ftq_flag": int(observe.cfvec_ftq_ptr_flag[slot].value),
                    "ftq_value": int(observe.cfvec_ftq_ptr_value[slot].value),
                    "ftq_offset": int(observe.cfvec_ftq_offset[slot].value),
                    "is_rvc": int(observe.cfvec_is_rvc[slot].value),
                    "backend_exception": int(backend_exception.value or 0),
                    "exception_bits": read_cfvec_exception_bits(observe, slot, require_value=True),
                }
            )

    env.register_cycle_observer(capture)
    return records


def _backend_fault_recovery_scenarios(
    fault_kind: str, *, va: int = _VA, pa: int = _PA,
) -> tuple[TranslationScenario, TranslationScenario]:
    region_base = pa & ~0x3FFF
    second_page_va = (va & ~(_PAGE_SIZE - 1)) + _PAGE_SIZE
    second_page_pa = (pa & ~(_PAGE_SIZE - 1)) + _PAGE_SIZE
    normal = _scenario(
        f"backend-{fault_kind}-redirect-recovery-target",
        va=va,
        pa=pa,
        payload=_CROSS_PAGE_PAYLOAD,
        page_count=2,
        pmp_entries=(
            _entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True), region_base, 0x4000),
        ),
        pma_entries=(
            _entry("pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), region_base, 0x4000),
        ),
        expected_fault=None,
    )
    if fault_kind == "iaf":
        fault = replace(
            normal,
            scenario_id="backend-iaf-redirect-source",
            pmp_entries=(
                _entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True), pa & ~(_PAGE_SIZE - 1), _PAGE_SIZE),
                _entry("pmp", 1, PmpPmaConfig(match="napot", read=True, execute=False), second_page_pa, _PAGE_SIZE),
            ),
            expected_path="fault",
            expected_result="access_fault",
        )
    elif fault_kind == "ipf":
        fault = replace(
            normal,
            scenario_id="backend-ipf-redirect-source",
            ptw_response_overrides=(
                TranslationPtwResponseOverride(
                    vpn=second_page_va >> 12,
                    s2xlate=0,
                    patch=(("s1_pf", 1),),
                ),
            ),
            expected_path="fault",
            expected_result="page_fault",
        )
    elif fault_kind == "igpf":
        normal = replace(
            normal,
            mode="bare",
            stage2_mode="sv39",
            s2xlate=2,
            priv_virt=1,
        )
        fault = replace(
            normal,
            scenario_id="backend-igpf-redirect-source",
            ptw_response_overrides=(
                TranslationPtwResponseOverride(
                    vpn=second_page_va >> 12,
                    s2xlate=2,
                    patch=(("s2_gpf", 1),),
                ),
            ),
            expected_path="fault",
            expected_result="guest_fault",
        )
    else:
        raise ValueError(f"unsupported backend fault kind: {fault_kind}")
    return fault, normal


def _run_backend_fault_redirect_recovery(
    env,
    fault_kind: str,
    fault_bit: int,
    redirect_faults: dict[str, int],
    *,
    complete_recovery: bool = False,
    va: int = _VA,
    pa: int = _PA,
) -> None:
    fault, normal = _backend_fault_recovery_scenarios(fault_kind, va=va, pa=pa)
    fault_pc = (fault.va & ~(_PAGE_SIZE - 1)) + _PAGE_SIZE
    builder = TranslationScenarioBuilder(env)
    records = _capture_backend_fault_recovery(env)

    def prepare_fault(_env) -> None:
        fault_state = builder.build(fault)
        env.monitor.clear()
        env.monitor.set_expected_pc(fault_pc)
        env.translation_oracle.clear()
        env.arm_translation_scenario(fault_state, page_indexes=(1,))

    initialize_frontend(env, FrontendInitConfig(
        reset_vector=fault_pc, bare_mode=False, reset_cycles=20,
        after_reset=(InitCallback(prepare_fault),),
    ))
    _wait_until(
        env,
        lambda: any(
                record["pc"] == fault_pc
            and record["exception_bits"] == (fault_bit,)
            and record["backend_exception"] == 0
            for record in records["cfvec"]
        ),
        description=f"frontend {fault_kind} cfVec source",
    )
    env.assert_translation_scenario()
    source = next(
        record
        for record in records["cfvec"]
        if record["pc"] == fault_pc
        and record["exception_bits"] == (fault_bit,)
        and record["backend_exception"] == 0
    )

    reuses_source_ftq = source["ftq_offset"] == 0 or (
        source["ftq_offset"] == 1 and source["is_rvc"] == 0
    )
    assert reuses_source_ftq
    InjectRedirectSequence(
        RedirectTxn(
            source_pc=source["pc"],
            source_ftq_flag=source["ftq_flag"],
            source_ftq_value=source["ftq_value"],
            source_ftq_offset=source["ftq_offset"],
            target_pc=fault_pc,
            reason=f"backend-{fault_kind}-recovery",
            level=1,
            redirect_class=BackendRedirectClass.OTHER,
            **redirect_faults,
        )
    ).inject(env)
    builder.build(normal)
    env.translation_oracle.disarm()
    env.monitor.set_expected_pc(fault_pc)

    _wait_until(env, lambda: bool(records["redirects"]), description=f"backend {fault_kind} redirect")
    redirect = records["redirects"][-1]
    expected_fault_encoding = {
        "backend_iaf": int(fault_kind == "iaf"),
        "backend_ipf": int(fault_kind == "ipf"),
        "backend_igpf": int(fault_kind == "igpf"),
    }
    assert redirect == {
        "cycle": redirect["cycle"],
        "pc": source["pc"],
        "target_pc": fault_pc,
        "ftq_flag": source["ftq_flag"],
        "ftq_value": source["ftq_value"],
        "ftq_offset": source["ftq_offset"],
        "level": 1,
        **expected_fault_encoding,
        **{name: 0 for name in ("debug_is_ctrl", "debug_is_mem_vio") if name in redirect},
    }

    if reuses_source_ftq:
        expected_new_ftq = (source["ftq_flag"], source["ftq_value"])
    else:
        expected_new_ftq = (
            source["ftq_flag"] ^ int(source["ftq_value"] == 63),
            (source["ftq_value"] + 1) % 64,
        )
    _wait_until(
        env,
        lambda: any(
            record["cycle"] >= redirect["cycle"] + 2
            and (record["pc"] == fault_pc or record["foldpc"] == fold_pc(fault_pc))
            and (record["ftq_flag"], record["ftq_value"]) == expected_new_ftq
            and record["exception_bits"] == (fault_bit,)
            and record["backend_exception"] == 1
            for record in records["cfvec"]
        ),
        description=f"backend {fault_kind} recovery cfVec",
    )
    if complete_recovery:
        recovery = next(
            record
            for record in reversed(records["cfvec"])
            if record["pc"] == fault_pc
            and record["exception_bits"] == (fault_bit,)
            and record["backend_exception"] == 1
        )
        env.backend_model.inject_exception(
            cause=int(fault_bit),
            tval=int(recovery["pc"]),
            pc=int(normal.va),
            satp_flush=1,
        )
    assert not env.get_errors()
