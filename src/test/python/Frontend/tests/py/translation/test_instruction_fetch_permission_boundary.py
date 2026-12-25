from __future__ import annotations

import os
from dataclasses import asdict, replace

import pytest

from env.runtime.frontend_init import FrontendInitConfig
from env.sequences import (
    TranslationPmpPmaWriteAction,
    TranslationPte,
    TranslationScenario,
    TranslationScenarioBuilder,
    TranslationScenarioPhase,
    TranslationScenarioSequence,
    TranslationScenarioState,
)
from env.support import PmpPmaConfig, record_scenario, scenario_rng
from env.support.pmp_pma import (
    PMP_PMA_ENTRY_COUNT,
    csr_addresses_for_entry,
    encode_pmp_pma_addr,
    encode_pmp_pma_cfg,
)
from tests.py.support.backend_fault_recovery import (
    _PA,
    _PAGE_SIZE,
    _entry,
    _scenario,
)
from tests.py.support.dut_support import _assert_observed_instrs, read_dut_signal, wait_until
from tests.py.support.translation_faults import assert_exact_oracle_fault
from tests.py.support.translation_scenarios import _randomize_ptw_response_timing
from tests.py.translation.support import randomize_permission_entry


_RUN_DUT = os.getenv("TB_ENABLE_DUT_TESTS") == "1"


pytestmark = pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)


_PMP_ALLOW = _entry(
    "pmp",
    0,
    PmpPmaConfig(match="napot", read=True, execute=True),
    _PA & ~(_PAGE_SIZE - 1),
    0x2000,
)
_PMA_ALLOW = _entry(
    "pma",
    0,
    PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True),
    _PA & ~(_PAGE_SIZE - 1),
    0x2000,
)
_PMA_UNCACHE_ALLOW = _entry(
    "pma",
    0,
    PmpPmaConfig(match="napot", read=True, execute=True, cacheable=False),
    _PA & ~(_PAGE_SIZE - 1),
    0x2000,
)
_PMP_DENY = _entry(
    "pmp",
    0,
    PmpPmaConfig(match="napot", read=True, execute=False),
    _PA & ~(_PAGE_SIZE - 1),
    0x2000,
)
_PMA_UNCACHE_DENY = _entry(
    "pma",
    0,
    PmpPmaConfig(match="napot", read=True, execute=False, cacheable=False),
    _PA & ~(_PAGE_SIZE - 1),
    0x2000,
)
_PMA_DENY = _entry(
    "pma",
    0,
    PmpPmaConfig(match="napot", read=True, execute=False, cacheable=True),
    _PA & ~(_PAGE_SIZE - 1),
    0x2000,
)


_PERMISSION_CASES = (
    pytest.param(
        _scenario(
            "fetch-permission-pmp-napot-deny",
            pmp_entries=(
                _entry(
                    "pmp",
                    0,
                    PmpPmaConfig(match="napot", read=True, execute=False),
                    _PA & ~(_PAGE_SIZE - 1),
                    0x2000,
                ),
            ),
            pma_entries=(_PMA_ALLOW,),
        ),
        "instruction_access_fault",
        id="pmp-napot-execute-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pma-napot-deny",
            pmp_entries=(_PMP_ALLOW,),
            pma_entries=(
                _entry(
                    "pma",
                    0,
                    PmpPmaConfig(match="napot", read=True, execute=False, cacheable=True),
                    _PA & ~(_PAGE_SIZE - 1),
                    0x2000,
                ),
            ),
        ),
        "instruction_access_fault",
        id="pma-napot-execute-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pmp-overlap-first-match",
            pmp_entries=(
                _entry(
                    "pmp",
                    0,
                    PmpPmaConfig(match="napot", read=True, execute=False),
                    _PA & ~(_PAGE_SIZE - 1),
                    0x2000,
                ),
                _entry(
                    "pmp",
                    1,
                    PmpPmaConfig(match="napot", read=True, execute=True),
                    _PA & ~(_PAGE_SIZE - 1),
                    0x2000,
                ),
            ),
            pma_entries=(_PMA_ALLOW,),
        ),
        "instruction_access_fault",
        id="pmp-overlap-first-match",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pmp-locked-mmode-deny",
            pmp_entries=(
                _entry(
                    "pmp",
                    0,
                    PmpPmaConfig(match="napot", read=True, execute=False, locked=True),
                    _PA & ~(_PAGE_SIZE - 1),
                    0x2000,
                ),
            ),
            pma_entries=(_PMA_ALLOW,),
            priv_imode=2,
        ),
        "instruction_access_fault",
        id="pmp-locked-mmode-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pmp-only-uncache-deny",
            pmp_entries=(_PMP_DENY,),
            pma_entries=(_PMA_UNCACHE_ALLOW,),
            s1_pte=TranslationPte(pbmt=1),
            ptw_machine_pbmte=1,
        ),
        "instruction_access_fault",
        id="pmp-only-uncache-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pma-only-uncache-deny",
            pmp_entries=(_PMP_ALLOW,),
            pma_entries=(_PMA_UNCACHE_DENY,),
            s1_pte=TranslationPte(pbmt=1),
            ptw_machine_pbmte=1,
        ),
        "instruction_access_fault",
        id="pma-only-uncache-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-both-uncache-deny",
            pmp_entries=(_PMP_DENY,),
            pma_entries=(_PMA_UNCACHE_DENY,),
            s1_pte=TranslationPte(pbmt=1),
            ptw_machine_pbmte=1,
        ),
        "instruction_access_fault",
        id="both-uncache-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-both-cacheable-deny",
            pmp_entries=(_PMP_DENY,),
            pma_entries=(_PMA_DENY,),
        ),
        "instruction_access_fault",
        id="both-cacheable-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-napot-lower-boundary",
            va=0x8020_1000,
            pa=0x8040_1000,
            payload=b"\x13\x00\x00\x00" * 256,
            page_count=1,
            pmp_entries=(_entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=False), 0x8040_1000, 0x1000),),
            pma_entries=(_entry("pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), 0x8040_1000, 0x1000),),
        ),
        "instruction_access_fault",
        id="napot-lower-boundary-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-napot-upper-boundary",
            va=0x8020_1C00,
            pa=0x8040_1C00,
            payload=b"\x13\x00\x00\x00" * 256,
            page_count=1,
            pmp_entries=(_entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=False), 0x8040_1000, 0x1000),),
            pma_entries=(_entry("pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), 0x8040_1000, 0x1000),),
        ),
        "instruction_access_fault",
        id="napot-upper-boundary-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-tor-interior-boundary",
            pmp_entries=(_PMP_ALLOW,),
            pma_entries=(
                _entry("pma", 0, PmpPmaConfig(match="off"), _PA & ~(_PAGE_SIZE - 1)),
                _entry("pma", 1, PmpPmaConfig(match="tor", read=True, execute=False, cacheable=True), (_PA & ~(_PAGE_SIZE - 1)) + 0x2000),
            ),
        ),
        "instruction_access_fault",
        id="tor-interior-boundary-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-tor-lower-boundary",
            va=0x8020_0000,
            pa=0x8040_0000,
            payload=b"\x13\x00\x00\x00" * 256,
            page_count=1,
            pmp_entries=(_entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True), 0x8040_0000, 0x1000),),
            pma_entries=(
                _entry("pma", 0, PmpPmaConfig(match="off"), 0x8040_0000),
                _entry("pma", 1, PmpPmaConfig(match="tor", read=True, execute=False, cacheable=True), 0x8040_1000),
                _entry("pma", 2, PmpPmaConfig(match="tor", read=True, execute=False, cacheable=True), 0x8040_2000),
            ),
        ),
        "instruction_access_fault",
        id="tor-lower-boundary-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-tor-upper-boundary",
            va=0x8020_1000,
            pa=0x8040_1000,
            payload=b"\x13\x00\x00\x00" * 256,
            page_count=1,
            pmp_entries=(_entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True), 0x8040_0000, 0x4000),),
            pma_entries=(
                _entry("pma", 0, PmpPmaConfig(match="off"), 0x8040_0000),
                _entry("pma", 1, PmpPmaConfig(match="tor", read=True, execute=False, cacheable=True), 0x8040_1000),
                _entry("pma", 2, PmpPmaConfig(match="tor", read=True, execute=False, cacheable=True), 0x8040_2000),
            ),
        ),
        "instruction_access_fault",
        id="tor-upper-boundary-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pmp-tor-lower-boundary",
            va=0x8020_0000,
            pa=0x8040_0000,
            payload=b"\x13\x00\x00\x00" * 256,
            page_count=1,
            pmp_entries=(
                _entry("pmp", 0, PmpPmaConfig(match="off"), 0x8040_0000),
                _entry("pmp", 1, PmpPmaConfig(match="tor", read=True, execute=False), 0x8040_1000),
            ),
            pma_entries=(_entry("pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), 0x8040_0000, 0x1000),),
        ),
        "instruction_access_fault",
        id="pmp-tor-lower-boundary-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pmp-tor-interior-boundary",
            pmp_entries=(
                _entry("pmp", 0, PmpPmaConfig(match="off"), _PA & ~(_PAGE_SIZE - 1)),
                _entry("pmp", 1, PmpPmaConfig(match="tor", read=True, execute=False), (_PA & ~(_PAGE_SIZE - 1)) + 0x2000),
            ),
            pma_entries=(_PMA_ALLOW,),
        ),
        "instruction_access_fault",
        id="pmp-tor-interior-boundary-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pmp-tor-upper-boundary",
            va=0x8020_1000,
            pa=0x8040_1000,
            payload=b"\x13\x00\x00\x00" * 256,
            page_count=1,
            pmp_entries=(
                _entry("pmp", 0, PmpPmaConfig(match="tor", read=True, execute=False), 0x8040_1000),
                _entry("pmp", 1, PmpPmaConfig(match="tor", read=True, execute=False), 0x8040_2000),
            ),
            pma_entries=(_entry("pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), 0x8040_0000, 0x4000),),
        ),
        "instruction_access_fault",
        id="pmp-tor-upper-boundary-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-napot-upper-boundary-allow",
            va=0x8020_1C00,
            pa=0x8040_1C00,
            payload=b"\x13\x00\x00\x00" * 256,
            page_count=1,
            pmp_entries=(_entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True), 0x8040_1000, 0x1000),),
            pma_entries=(_entry("pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), 0x8040_1000, 0x1000),),
            expected_fault=None,
        ),
        None,
        id="napot-upper-boundary-allow",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-tor-lower-boundary-allow",
            va=0x8020_0000,
            pa=0x8040_0000,
            payload=b"\x13\x00\x00\x00" * 256,
            page_count=1,
            pmp_entries=(
                _entry("pmp", 0, PmpPmaConfig(match="off"), 0x8040_0000),
                _entry("pmp", 1, PmpPmaConfig(match="tor", read=True, execute=True), 0x8040_1000),
            ),
            pma_entries=(_entry("pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), 0x8040_0000, 0x1000),),
            expected_fault=None,
        ),
        None,
        id="tor-lower-boundary-allow",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-tor-upper-boundary-allow",
            va=0x8020_1000,
            pa=0x8040_1000,
            payload=b"\x13\x00\x00\x00" * 256,
            page_count=1,
            pmp_entries=(
                _entry("pmp", 0, PmpPmaConfig(match="tor", read=True, execute=False), 0x8040_1000),
                _entry("pmp", 1, PmpPmaConfig(match="tor", read=True, execute=True), 0x8040_2000),
            ),
            pma_entries=(_entry("pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), 0x8040_0000, 0x4000),),
            expected_fault=None,
        ),
        None,
        id="tor-upper-boundary-allow",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-tor-interior-boundary-allow",
            pmp_entries=(
                _entry("pmp", 0, PmpPmaConfig(match="off"), _PA & ~(_PAGE_SIZE - 1)),
                _entry("pmp", 1, PmpPmaConfig(match="tor", read=True, execute=True), (_PA & ~(_PAGE_SIZE - 1)) + 0x2000),
            ),
            pma_entries=(_PMA_ALLOW,),
            expected_fault=None,
        ),
        None,
        id="tor-interior-boundary-allow",
    ),
)


def _run_fetch_permission_phase(
    env, scenario: TranslationScenario, *, expected_fault: str | None,
) -> TranslationScenarioState:
    scenario = randomize_permission_entry(env, scenario)
    scenario = _randomize_ptw_response_timing(
        env,
        scenario,
        scenario_label=scenario.scenario_id,
        parameters={
            "page_count": scenario.page_count,
            "priv_imode": scenario.priv_imode,
            "expected_path": scenario.expected_path,
            "expected_fault": expected_fault,
        },
    )
    sequence = TranslationScenarioSequence(
        actions=(TranslationScenarioPhase(scenario=scenario, page_indexes=(0,)),)
    )
    sequence.initialize_first_phase(env)
    phases = [record for record in sequence.run(env) if record["kind"] == "phase"]
    assert len(phases) == 1
    return phases[0]["state"]


@pytest.mark.parametrize("scenario,expected_fault", _PERMISSION_CASES)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_instruction_fetch_permission_boundary(
    env,
    scenario: TranslationScenario,
    expected_fault: str,
) -> None:
    state = _run_fetch_permission_phase(env, scenario, expected_fault=expected_fault)
    scenario = state.scenario
    expected_outcome = "normal" if expected_fault is None else expected_fault
    assert state.expected_page_outcomes[0]["outcome"] == expected_outcome
    if expected_fault is None:
        assert any(int(observation.pc) == scenario.va for observation in env.monitor.observations)
    else:
        assert_exact_oracle_fault(env, pc=scenario.va, expected_fault=expected_fault)
    assert not env.get_errors()


_PMP_LOCK_MODE_CASES = (
    pytest.param(
        _scenario(
            "fetch-permission-pmp-locked-mmode-allow",
            pmp_entries=(_entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True, locked=True), _PA & ~0x1FFF, 0x2000),),
            pma_entries=(_PMA_ALLOW,),
            priv_imode=2,
            expected_fault=None,
        ),
        id="pmp-locked-mmode-allow",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pmp-locked-sumode-allow",
            pmp_entries=(_entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True, locked=True), _PA & ~0x1FFF, 0x2000),),
            pma_entries=(_PMA_ALLOW,),
            expected_fault=None,
        ),
        id="pmp-locked-sumode-allow",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pmp-locked-sumode-deny",
            pmp_entries=(_entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=False, locked=True), _PA & ~0x1FFF, 0x2000),),
            pma_entries=(_PMA_ALLOW,),
        ),
        id="pmp-locked-sumode-deny",
    ),
    pytest.param(
        _scenario(
            "fetch-permission-pmp-unlocked-mmode-bypass",
            pmp_entries=(_entry("pmp", 0, PmpPmaConfig(match="napot", read=True, execute=False), _PA & ~0x1FFF, 0x2000),),
            pma_entries=(_PMA_ALLOW,),
            priv_imode=2,
            expected_fault=None,
        ),
        id="pmp-unlocked-mmode-bypass",
    ),
)


@pytest.mark.parametrize("scenario", _PMP_LOCK_MODE_CASES)
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_pmp_lock_mode(env, scenario: TranslationScenario) -> None:
    expected_fault = (
        "instruction_access_fault" if scenario.expected_path == "fault" else None
    )
    state = _run_fetch_permission_phase(env, scenario, expected_fault=expected_fault)
    scenario = state.scenario
    if scenario.expected_path == "fault":
        assert_exact_oracle_fault(env, pc=scenario.va, expected_fault="instruction_access_fault")
    else:
        assert any(int(observation.pc) == scenario.va for observation in env.monitor.observations)
    assert not env.get_errors()


@pytest.mark.parametrize("kind", ["pmp", "pma"])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_permission_cfg_lock_rewrite(env, kind):
    """A locked entry must survive writes to its address and its shared CFG word."""
    env.initialize(bare_mode=True)
    env.backend_model.set_can_accept(0)
    prefix = f"Frontend_top.Frontend.inner_pmp.{kind}Mapping"
    label = f"{kind}-cfg-lock-rewrite"
    base_seed, seed, rng = scenario_rng(label)
    pages = rng.sample(range(0x90000000, 0xA0000000, _PAGE_SIZE), 2 * PMP_PMA_ENTRY_COUNT)
    groups = list(range(0, PMP_PMA_ENTRY_COUNT, 8))
    rng.shuffle(groups)

    writes = []
    for first in groups:
        cfg, _, _ = csr_addresses_for_entry(kind, first)
        order = rng.sample(range(8), 8)
        first_locked = rng.sample(range(8), 4)
        first_cfg = second_cfg = 0
        addresses = []
        for offset in order:
            index = first + offset
            _, csr, _ = csr_addresses_for_entry(kind, index)
            config = PmpPmaConfig(
                match="napot", read=True, write=bool(rng.getrandbits(1)), execute=bool(rng.getrandbits(1)), locked=True,
            )
            byte = encode_pmp_pma_cfg(config) << (8 * offset)
            if offset in first_locked:
                first_cfg |= byte
            else:
                second_cfg |= byte
            address = encode_pmp_pma_addr(pages[index], config, size=_PAGE_SIZE)
            rewrite = encode_pmp_pma_addr(pages[index + PMP_PMA_ENTRY_COUNT], config, size=_PAGE_SIZE)
            addresses.append((index, csr, address, rewrite, offset in first_locked))
        writes.append((first, cfg, first_cfg, second_cfg, addresses))

    record_scenario(env, label, base_seed=base_seed, seed=seed, parameters={"writes": writes})
    for first, cfg, first_cfg, second_cfg, addresses in writes:
        cfg_pin = f"{prefix}_cfgMerged_{first // 8}"
        for _, csr, address, _, _ in addresses:
            env.write_distributed_csr(csr, address)

        # Each shared CFG word exercises both locked and writable entries.
        env.write_distributed_csr(cfg, first_cfg, settle_cycles=5)
        assert read_dut_signal(env, cfg_pin, required=True, wide=True) == first_cfg
        for index, csr, address, rewrite, locked in addresses:
            pin = f"{prefix}_addr_{index}"
            assert read_dut_signal(env, pin, required=True, wide=True) == address
            env.write_distributed_csr(csr, rewrite, settle_cycles=5)
            expected = address if locked else rewrite
            assert read_dut_signal(env, pin, required=True, wide=True) == expected

        env.write_distributed_csr(cfg, second_cfg, settle_cycles=5)
        assert read_dut_signal(env, cfg_pin, required=True, wide=True) == (first_cfg | second_cfg)
        env.write_distributed_csr(cfg, 0, settle_cycles=5)
        assert read_dut_signal(env, cfg_pin, required=True, wide=True) == (first_cfg | second_cfg)
        for index, csr, address, rewrite, locked in addresses:
            if not locked:
                pin = f"{prefix}_addr_{index}"
                env.write_distributed_csr(csr, address, settle_cycles=5)
                assert read_dut_signal(env, pin, required=True, wide=True) == rewrite
    assert not env.get_errors()


@pytest.mark.parametrize("kind,execute,priv_imode", [
    pytest.param("pmp", True, 3, id="pmp-allow-m"),
    pytest.param("pmp", False, 3, id="pmp-deny-m"),
    pytest.param("pma", True, 0, id="pma-allow-u"),
    pytest.param("pma", False, 1, id="pma-deny-s"),
])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_permission_lock_fetch(env, kind, execute, priv_imode):
    """Probe the original execute permission after attempting to invert X and clear L."""
    label = f"{kind}-lock-fetch"
    base_seed, seed, rng = scenario_rng(label)
    base = rng.randrange(0x90000000, 0xA0000000, _PAGE_SIZE)
    pc = base + 0x400
    record_scenario(env, label, base_seed=base_seed, seed=seed, parameters={
        "pc": pc, "priv_imode": priv_imode, "locked": True, "execute": execute,
    })
    entries = {}
    for name in ("pmp", "pma"):
        config = PmpPmaConfig(
            match="napot", read=True, execute=execute if name == kind else True,
            locked=name == kind, cacheable=name == "pma",
        )
        entries[name] = _entry(name, 0, config, base, _PAGE_SIZE)
    scenario = TranslationScenario(
        scenario_id=label, va=pc, pa=pc, mode="bare", priv_imode=priv_imode,
        payload=b"\x13\x00\x00\x00" * 64, page_count=1,
        pmp_entries=(entries["pmp"],), pma_entries=(entries["pma"],),
        expected_path="cacheable" if execute else "fault",
        expected_result="normal" if execute else "access_fault",
    )
    entry = entries[kind]
    rewrite = replace(entry, config=replace(entry.config, locked=False, execute=not execute))
    sequence = TranslationScenarioSequence(actions=(
        TranslationScenarioPhase(scenario=scenario, wait_for_completion=False),
        TranslationPmpPmaWriteAction(rewrite, settle_cycles=5),
        TranslationScenarioPhase(reuse_previous=True),
    ))
    sequence.initialize_first_phase(env)
    state = sequence.run(env)[-1]["state"]
    cfg_pin = f"Frontend_top.Frontend.inner_pmp.{kind}Mapping_cfgMerged_0"
    assert read_dut_signal(env, cfg_pin, required=True, wide=True) == encode_pmp_pma_cfg(entries[kind].config)
    assert state.expected_outcome["outcome"] == ("normal" if execute else "instruction_access_fault")
    if execute:
        _assert_observed_instrs(env, [(pc, 0x13, False)])
    else:
        assert_exact_oracle_fault(env, pc=pc, expected_fault="instruction_access_fault")
    assert not env.get_errors()


@pytest.mark.parametrize("kind", ["pmp", "pma"])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_permission_tor_predecessor_lock(env, kind):
    env.initialize(bare_mode=True)
    env.backend_model.set_can_accept(0)
    prefix = f"Frontend_top.Frontend.inner_pmp.{kind}Mapping"
    tor = PmpPmaConfig(match="tor", read=True, execute=True)
    unlocked = encode_pmp_pma_cfg(tor)
    locked = encode_pmp_pma_cfg(replace(tor, locked=True))
    label = f"{kind}-tor-predecessor-lock"
    base_seed, seed, rng = scenario_rng(label)
    base = rng.randrange(0x90000000, 0xA0000000, _PAGE_SIZE)
    record_scenario(env, label, base_seed=base_seed, seed=seed, parameters={"base": base})
    last = PMP_PMA_ENTRY_COUNT - 1
    _, upper_csr, _ = csr_addresses_for_entry(kind, last)
    env.write_distributed_csr(upper_csr, encode_pmp_pma_addr(base + last * _PAGE_SIZE, tor))

    # Descend so the lower bound's own L bit is still zero, including across CFG words.
    for index in reversed(range(1, PMP_PMA_ENTRY_COUNT)):
        cfg, _, offset = csr_addresses_for_entry(kind, index)
        _, csr, _ = csr_addresses_for_entry(kind, index - 1)
        pin = f"{prefix}_addr_{index - 1}"
        original = encode_pmp_pma_addr(base + (index - 1) * _PAGE_SIZE, tor)
        env.write_distributed_csr(cfg, unlocked << (8 * offset), settle_cycles=5)
        env.write_distributed_csr(csr, original, settle_cycles=5)
        assert read_dut_signal(env, pin, required=True, wide=True) == original
        env.write_distributed_csr(cfg, locked << (8 * offset), settle_cycles=5)
        rewrite = encode_pmp_pma_addr(base + index * _PAGE_SIZE, tor)
        env.write_distributed_csr(csr, rewrite, settle_cycles=5)
        assert read_dut_signal(env, pin, required=True, wide=True) == original
    assert not env.get_errors()


def _mixed_permission_plan(rng, base):
    target = base + _PAGE_SIZE
    banks = {}
    writes = []
    tor_kind = rng.choice(("pmp", "pma"))
    locked_kind = rng.choice(("pmp", "pma"))
    for kind in ("pmp", "pma"):
        tor = kind == tor_kind
        allow = PmpPmaConfig(match="napot", read=True, execute=True, cacheable=kind == "pma")
        cfg = replace(
            allow, match="tor" if tor else "napot", execute=rng.choice((True, False)), locked=kind == locked_kind,
        )
        # Keep the TOR lower bound, competing entry and fallback in priority order.
        first = rng.randrange(PMP_PMA_ENTRY_COUNT - 2)
        start, moved = rng.sample((target, target + _PAGE_SIZE), 2)
        span = 2 * _PAGE_SIZE if kind == "pma" or rng.getrandbits(1) else _PAGE_SIZE
        banks[kind] = [
            _entry(kind, first, PmpPmaConfig(), start),
            _entry(kind, first + 1, cfg, target + 2 * _PAGE_SIZE if tor else start, None if tor else _PAGE_SIZE),
            _entry(kind, first + 2, allow, base, span),
        ]
        address = banks[kind][0 if tor else 1]
        entry = banks[kind][1]
        relock = cfg.locked or rng.choice((True, False))
        writes.extend((
            ("addr", replace(address, addr=moved)),
            ("cfg", replace(entry, config=replace(cfg, locked=False, execute=not cfg.execute))),
            ("cfg", replace(entry, config=replace(cfg, locked=relock, execute=rng.choice((True, False))))),
        ))
    rng.shuffle(writes)
    return banks, writes


def _cfg_word(entries, group):
    return sum(encode_pmp_pma_cfg(e.config) << (8 * (e.index % 8)) for e in entries if e.index // 8 == group)


def _apply_permission_write(env, entries, field, write):
    index = write.index - entries[0].index
    current = entries[index]
    cfg, addr, _ = csr_addresses_for_entry(write.kind, write.index)
    if field == "cfg":
        attempted = entries.copy()
        attempted[index] = write
        env.write_distributed_csr(cfg, _cfg_word(attempted, write.index // 8), settle_cycles=5)
        if not current.config.locked:
            entries[index] = replace(current, config=write.config)
    else:
        data = encode_pmp_pma_addr(write.addr, write.config, size=write.size)
        env.write_distributed_csr(addr, data, settle_cycles=5)
        successor = entries[index + 1].config
        if not current.config.locked and not (successor.locked and successor.match == "tor"):
            entries[index] = replace(current, addr=write.addr)

    prefix = f"Frontend_top.Frontend.inner_pmp.{write.kind}Mapping"
    for group in sorted({entry.index // 8 for entry in entries}):
        actual = read_dut_signal(env, f"{prefix}_cfgMerged_{group}", required=True, wide=True)
        assert actual == _cfg_word(entries, group)
    for entry in entries:
        expected = encode_pmp_pma_addr(entry.addr, entry.config, size=entry.size)
        assert read_dut_signal(env, f"{prefix}_addr_{entry.index}", required=True, wide=True) == expected


@pytest.mark.parametrize("priv_imode", [3, 1, 0], ids=["m", "s", "u"])
@pytest.mark.skipif(not _RUN_DUT, reason="set TB_ENABLE_DUT_TESTS=1 to run DUT integration")
def test_permission_mixed_rewrite_stream(env, priv_imode):
    count = int(os.getenv("TB_TRANSLATION_RANDOM_COUNT", "6"), 0)
    start = int(os.getenv("TB_TRANSLATION_RANDOM_START_ORDINAL", "0"), 0)
    if count < 1:
        raise ValueError("TB_TRANSLATION_RANDOM_COUNT must be positive")
    if start < 0:
        raise ValueError("TB_TRANSLATION_RANDOM_START_ORDINAL must be non-negative")
    for ordinal in range(start, start + count):
        _run_mixed_permission_scenario(env, priv_imode, ordinal)


def _run_mixed_permission_scenario(env, priv_imode, ordinal):
    """Change permissions during page one, then check the first instruction on page two."""
    label = "mixed-permission-rewrite"
    base_seed, seed, rng = scenario_rng(label, ordinal=ordinal)
    base = rng.randrange(0x90000000, 0xA0000000, 2 * _PAGE_SIZE)
    target = base + _PAGE_SIZE
    banks, writes = _mixed_permission_plan(rng, base)
    record_scenario(env, label, base_seed=base_seed, seed=seed, ordinal=ordinal, parameters={
        "pc": base, "priv_imode": priv_imode,
        "entries": [asdict(entry) for bank in banks.values() for entry in bank],
        "writes": [(field, asdict(entry)) for field, entry in writes],
    })
    scenario = TranslationScenario(
        scenario_id=f"{label}-{ordinal}", va=base, pa=base, mode="bare", priv_imode=priv_imode,
        payload=b"\x13\x00\x00\x00" * (_PAGE_SIZE // 4) + b"\x93\x00\x10\x00" * 16,
        page_count=2, pmp_entries=tuple(banks["pmp"]), pma_entries=tuple(banks["pma"]),
    )
    env.translation_oracle.clear()
    env.initialize(reset_vector=base, bare_mode=True, reset_cycles=20)
    request_start = len(env.icache_agent.request_records)
    builder = TranslationScenarioBuilder(env)
    state = builder.build(scenario)
    env.monitor.clear()
    env.monitor.set_expected_pc(base)
    env.arm_translation_scenario(state, page_indexes=(0,))
    wait_until(env, lambda: bool(env.monitor.observations), description="first page delivery")
    _assert_observed_instrs(env, [(base, 0x13, False)])
    for field, write in writes:
        _apply_permission_write(env, banks[write.kind], field, write)

    # Recompute the oracle only: rebuilding the scenario would overwrite the DUT's CSRs.
    requests = env.icache_agent.request_records[request_start:]
    assert not any(target <= r["address"] < target + _PAGE_SIZE for r in requests)
    assert not any(obs.pc >= target for obs in env.monitor.observations)
    assert not env.monitor.exception_mark_count
    updated = replace(scenario, pmp_entries=tuple(banks["pmp"]), pma_entries=tuple(banks["pma"]))
    outcome = builder._expected_page_outcome(updated, target)
    state = replace(state, scenario=updated, expected_page_outcomes=(state.expected_outcome, outcome))
    env.arm_translation_scenario(state, page_indexes=(1,))
    pipe = "Frontend_top.Frontend.inner_icache.prefetcher."
    wait_until(env, lambda: read_dut_signal(env, pipe + "s1_fire", required=True)
               and read_dut_signal(env, pipe + "io_pmp_req_bits_addr", required=True, wide=True) == target,
               description="second page prefetch permission check")
    assert read_dut_signal(env, pipe + "io_pmp_resp_instr", required=True) == int(not outcome["ok"])
    assert read_dut_signal(env, pipe + "io_pmp_resp_mmio", required=True) == outcome["permission"]["pma_mmio"]
    wait_until(env, lambda: env.monitor.exception_mark_count or any(
        obs.pc == target for obs in env.monitor.observations
    ), description="second page delivery or access fault")
    env.assert_translation_scenario()
    if outcome["ok"]:
        _assert_observed_instrs(env, [(target, 0x100093, False)])
    else:
        assert_exact_oracle_fault(env, pc=target, expected_fault="instruction_access_fault")
    assert not env.get_errors()
