from __future__ import annotations

import random

import pytest

from env.core.frontend_env import FrontendEnv
from env.runtime.dut_factory import FakeDUTFrontend, FakeSignal
from env.runtime.pylib import frontend_itlb_ptw_req_get_gpa_path
from env.sequences import (
    TranslationPermissionProbe,
    TranslationPmpPmaEntry,
    TranslationPte,
    TranslationPtwResponseOverride,
    TranslationScenario,
    TranslationScenarioBuilder,
    TranslationScenarioRandomizer,
    TranslationScenarioSequence,
    TranslationSectorLane,
)
from env.support import PmpPmaConfig, fold_pc


def _gpaddr_oracle(*, s2xlate: int = 3, gpf: int = 1, overrides=()):
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    scenario = TranslationScenario(
        scenario_id="gpaddr-write-contract",
        va=0x8020_0404,
        gpa=0x8060_0404 if s2xlate == 3 else None,
        pa=0x8040_0404,
        payload=b"\x13\x00\x00\x00",
        mode="sv39" if s2xlate == 3 else "bare",
        s2xlate=s2xlate,
        priv_virt=1,
        s2_gpf=gpf,
        ptw_response_overrides=overrides,
        expected_path="fault" if gpf else "cacheable",
        expected_result="guest_fault" if gpf else "normal",
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    env.arm_translation_scenario(state, expect_ptw=False)
    return env, scenario


@pytest.mark.parametrize("s2xlate,expected_gpa", [(2, 0x8020_0404), (3, 0x8060_0404)])
def test_gpaddr_write_is_checked_automatically_from_scenario(s2xlate, expected_gpa) -> None:
    env, scenario = _gpaddr_oracle(s2xlate=s2xlate)
    gp = env.backend_from_ifu_if
    gp.gpaddr_mem_wen.value = 1
    gp.gpaddr_mem_waddr.value = 7
    gp.gpaddr_mem_gpaddr.value = expected_gpa
    gp.gpaddr_mem_is_for_vs_nonleaf_pte.value = 0

    env.monitor.capture_cycle_observation(20)
    env.translation_oracle.on_clock_edge(20)
    env.translation_oracle.observe_cfvec(21, pc=scenario.va, exception_bits={20: 1}, ftq_value=7)

    assert env.assert_translation_scenario()["error_count"] == 0
    assert env.translation_oracle.active["observed_gpaddr_writes"][0]["gpaddr"] == expected_gpa


def test_gpaddr_write_wrong_gpa_fails_even_if_a_correct_write_follows() -> None:
    env, scenario = _gpaddr_oracle()
    env.translation_oracle.observe_gpaddr_write(20, wen=1, waddr=7, gpaddr=scenario.gpa + 2, nonleaf=0)
    env.translation_oracle.observe_gpaddr_write(21, wen=1, waddr=7, gpaddr=scenario.gpa, nonleaf=0)
    env.translation_oracle.observe_cfvec(22, pc=scenario.va, exception_bits={20: 1}, ftq_value=7)

    with pytest.raises(AssertionError, match="gpaddr_write_mismatch"):
        env.assert_translation_scenario()


def test_gpaddr_write_missing_or_wrong_ftq_is_reported_at_completion() -> None:
    env, scenario = _gpaddr_oracle()
    env.translation_oracle.observe_cfvec(21, pc=scenario.va, exception_bits={20: 1}, ftq_value=7)
    with pytest.raises(AssertionError, match="gpaddr_write_page_0"):
        env.assert_translation_scenario()

    env, scenario = _gpaddr_oracle()
    env.translation_oracle.observe_gpaddr_write(20, wen=1, waddr=6, gpaddr=scenario.gpa, nonleaf=0)
    env.translation_oracle.observe_cfvec(21, pc=scenario.va, exception_bits={20: 1}, ftq_value=7)
    with pytest.raises(AssertionError, match="gpaddr_write_ftq_mismatch"):
        env.assert_translation_scenario()


@pytest.mark.parametrize("respond_later", (False, True))
def test_first_fault_page_requires_gpaddr_write_but_later_speculative_page_does_not(respond_later) -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    scenario = TranslationScenarioRandomizer(0x5A390001).next(2).scenario
    state = TranslationScenarioBuilder(env).build(scenario)
    active = env.arm_translation_scenario(state)

    assert [item["page"] for item in active["expected_gpaddr_writes"]] == [0, 1]
    assert len(active["required_ptw_request_keys"]) == 1
    for cycle, request in enumerate(active["expected_ptw_requests"], start=10):
        if cycle > 10 and not respond_later:
            continue
        keys = {key: request[key] for key in ("vpn", "s2xlate", "get_gpa")}
        env.translation_oracle.observe_ptw_request(cycle * 2, **keys)
        env.translation_oracle.observe_ptw_response(
            cycle * 2 + 1, **keys, response=env.page_table.build_ptw_resp(**keys)
        )
    env.translation_oracle.observe_gpaddr_write(
        30, wen=1, waddr=7, gpaddr=active["expected_gpaddr_writes"][0]["gpaddr"], nonleaf=0,
    )
    env.translation_oracle.observe_cfvec(31, pc=scenario.va, exception_bits={20: 1}, ftq_value=7)

    assert env.assert_translation_scenario()["error_count"] == 0


@pytest.mark.parametrize("write_second,seed", [(False, 17), (True, 23)])
def test_second_page_guest_fault_requires_second_page_gpaddr_write(seed, write_second) -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    rng = random.Random(seed)
    va = rng.randrange(0x8020_0000, 0x8028_0000, 0x2000) + 0xFF8
    pa = rng.randrange(0x8040_0000, 0x8048_0000, 0x2000) + 0xFF8
    second_page_va = (va & ~0xFFF) + 0x1000
    scenario = TranslationScenario(
        scenario_id="oracle-second-page-gpf",
        va=va,
        pa=pa,
        payload=b"\x13\x00\x00\x00" * 256,
        page_count=2,
        mode="bare",
        s2xlate=2,
        priv_virt=1,
        ptw_response_overrides=(
            TranslationPtwResponseOverride(
                vpn=second_page_va >> 12, s2xlate=2, patch=(("s2_gpf", 1),),
            ),
        ),
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    active = env.arm_translation_scenario(state)
    assert state.expected_page_outcomes[0]["ok"]
    assert state.expected_page_outcomes[1]["outcome"] == "instruction_guest_page_fault"
    assert len(active["required_ptw_request_keys"]) == 2
    assert active["first_fault_page"] == 1
    assert active["expected_gpaddr_writes"][0]["gpaddr"] == second_page_va
    for cycle, request in enumerate(active["expected_ptw_requests"], start=10):
        keys = {key: request[key] for key in ("vpn", "s2xlate", "get_gpa")}
        env.translation_oracle.observe_ptw_request(cycle * 2, **keys)
        env.translation_oracle.observe_ptw_response(
            cycle * 2 + 1, **keys, response=env.page_table.build_ptw_resp(**keys)
        )
    env.translation_oracle.observe_cfvec(
        30, pc=second_page_va, exception_bits={20: 1}, ftq_value=7,
    )
    if write_second:
        env.translation_oracle.observe_gpaddr_write(
            31, wen=1, waddr=7, gpaddr=second_page_va, nonleaf=0,
        )
        assert env.assert_translation_scenario()["error_count"] == 0
    else:
        with pytest.raises(AssertionError, match="gpaddr_write_page_1"):
            env.assert_translation_scenario()


def test_non_gpf_scenario_rejects_gpaddr_write() -> None:
    env, scenario = _gpaddr_oracle(gpf=0)
    env.translation_oracle.observe_gpaddr_write(20, wen=1, waddr=0, gpaddr=scenario.gpa, nonleaf=0)
    assert env.translation_oracle.errors[-1]["reason"] == "unexpected_gpaddr_write"


@pytest.mark.parametrize(
    "table_gpa,level,response_level,valid,expected_pte_gpa",
    [(0, 2, 0, 0, 0x10), (0x8003F000, 1, 2, 1, 0x8003F008)],
)
@pytest.mark.parametrize("bad_response", (None, "ppn", "missing_location"))
def test_gpaddr_vs_pte_expectation_comes_from_scenario(
    table_gpa, level, response_level, valid, expected_pte_gpa, bad_response,
) -> None:
    vpn = 0x8020_0404 >> 12
    if bad_response == "missing_location":
        overrides = ()
    else:
        overrides = (TranslationPtwResponseOverride(
            vpn=vpn, s2xlate=3, patch=(("s2_gpf", 1),),
            vs_pte_fault=(table_gpa, level),
        ),)
    env, scenario = _gpaddr_oracle(overrides=overrides)
    checker = env.translation_oracle
    request = checker.active["expected_ptw_request"]
    checker.active["expected_ptw_requests"] = [request]
    keys = {key: request[key] for key in ("vpn", "s2xlate", "get_gpa")}
    checker.observe_ptw_request(10, **keys)
    response = env.page_table.build_ptw_resp(request["vpn"], s2xlate=3)
    response_ppn = (table_gpa >> 12) + int(bad_response == "ppn")
    response.update(
        s1_entry_level=response_level,
        s1_entry_ppn=response_ppn >> 3,
        s1_entry_v=valid,
        s1_entry_perm_a=0,
        s1_entry_perm_r=0,
        s1_entry_perm_w=0,
        s1_entry_perm_x=0,
        s1_pf=0,
        s1_af=0,
        s2_gpf=1,
    )
    lane = request["vpn"] & 7
    response["s1_ppn_low"][lane] = response_ppn & 7
    checker.observe_ptw_response(11, **keys, response=response)
    if bad_response == "missing_location":
        assert checker.errors[-1]["reason"] == "missing_vs_pte_fault_location"
        return
    expected, = checker.active["expected_gpaddr_writes"]
    assert (expected["gpaddr"], expected["nonleaf"]) == (expected_pte_gpa, 1)
    if bad_response:
        assert checker.errors[-1]["reason"] == "vs_pte_fault_response_mismatch"
    else:
        assert not checker.errors
    original_injected_gpa = (scenario.gpa & ~0xFFF) | (expected_pte_gpa & 0xFFF)
    for cycle, (gpaddr, nonleaf) in enumerate(
        ((scenario.gpa, 1), (original_injected_gpa, 1), (expected_pte_gpa, 0)), start=20,
    ):
        checker.observe_gpaddr_write(cycle, wen=1, waddr=7, gpaddr=gpaddr, nonleaf=nonleaf)
        assert checker.errors[-1]["cycle"] == cycle
        assert checker.errors[-1]["reason"] == "gpaddr_write_mismatch"
        assert not checker.active["observed_gpaddr_writes"]
    checker.observe_gpaddr_write(23, wen=1, waddr=7, gpaddr=expected_pte_gpa, nonleaf=1)
    assert checker.active["observed_gpaddr_writes"][-1]["gpaddr"] == expected_pte_gpa


class _PmpProbeDut(FakeDUTFrontend):
    _is_fake_frontend_dut = False

    def __init__(self) -> None:
        super().__init__()
        self._frontend_is_fake_dut = False
        self._internal_signals = {}

    def GetInternalSignal(self, name: str):
        return self._internal_signals.get(name)


def _state(*, scenario_id: str, va: int, pa: int, pte: TranslationPte):
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id=scenario_id,
            va=va,
            pa=pa,
            payload=b"\x13\x00\x00\x00",
            s1_pte=pte,
            expected_path="fault" if not pte.x else "cacheable",
            expected_result="page_fault" if not pte.x else "normal",
        )
    )
    env.arm_translation_scenario(state)
    return env, state


def _observe_matching_ptw(env: FrontendEnv, state, cycle: int = 10) -> None:
    request = state.expected_ptw_request
    response = env.page_table.build_ptw_resp(
        request["vpn"], s2xlate=request["s2xlate"], get_gpa=request["get_gpa"]
    )
    env.translation_oracle.observe_ptw_request(cycle, **{key: request[key] for key in ("vpn", "s2xlate", "get_gpa")})
    env.translation_oracle.observe_ptw_response(cycle + 1, **{key: request[key] for key in ("vpn", "s2xlate", "get_gpa")}, response=response)


@pytest.mark.parametrize("offset, executable", [(0x800, 1), (0xFFC, 0)])
def test_next_page_walk_requires_a_normal_page_tail(offset, executable):
    env, state = _state(
        scenario_id="strict-next-page", va=0x80200000 + offset, pa=0x80400000 + offset,
        pte=TranslationPte(x=executable),
    )
    _observe_matching_ptw(env, state)
    env.translation_checker.observe_ptw_request(12, vpn=0x80201, s2xlate=0, get_gpa=0)
    with pytest.raises(AssertionError, match="ptw_request_mismatch"):
        env.assert_translation_scenario()


@pytest.mark.parametrize("traffic, error", [
    ("next", None),
    ("mapped", "ptw_request_mismatch"),
    ("far", "ptw_request_mismatch"),
    ("wrong_context", "ptw_request_mismatch"),
    ("success", "optional_stage1_fault_ptw_response_mismatch"),
    ("physical_fetch", "translated_pa_or_path_mismatch"),
])
def test_page_tail_speculation_only_allows_unmapped_neighbor(traffic, error):
    env, state = _state(
        scenario_id="page-tail", va=0x80200FFC, pa=0x80400FFC, pte=TranslationPte(),
    )
    next_vpn = (state.scenario.va >> 12) + 1
    if traffic == "mapped":
        env.page_table.map_page(next_vpn, 0x80401)
        env.arm_translation_scenario(state)
    checker = env.translation_checker
    _observe_matching_ptw(env, state)
    checker.observe_fetch_request(12, path="icache", pa=0x80400FC0)
    request = dict(vpn=next_vpn + int(traffic == "far"), s2xlate=0, get_gpa=int(traffic == "wrong_context"))
    checker.observe_ptw_request(13, **request)
    if traffic in {"next", "success", "physical_fetch"}:
        response = env.page_table.build_ptw_resp(**request)
        if traffic == "success":
            response.update(s1_pf=0, s1_entry_v=1)
        checker.observe_ptw_response(14, **request, response=response)
    if traffic == "physical_fetch":
        checker.observe_fetch_request(15, path="icache", pa=0x80401000)
    if error:
        with pytest.raises(AssertionError, match=error):
            env.assert_translation_scenario()
    else:
        assert env.assert_translation_scenario()["error_count"] == 0


@pytest.mark.parametrize(
    "traffic, error, s2xlate",
    [
        ("none", None, 0),
        ("page_fault", None, 0),
        ("page_fault", None, 3),
        ("success", "optional_stage1_fault_ptw_response_mismatch", 3),
        ("unpaired", "ptw_response_context_mismatch", 0),
        ("wrong_context", "ptw_request_mismatch", 3),
        ("missing_target", "ptw_response", 3),
        ("squashed", None, 3),
        ("unflushed", "no_control_flow_redirect_proof", 3),
        ("committed", "same_generation_commit", 3),
    ],
)
def test_optional_third_page_fault_preserves_target_checks(traffic, error, s2xlate) -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    scenario = TranslationScenario(
        scenario_id="optional-third-page", va=0x80200F00, pa=0x80400F00,
        payload=b"\x13\x00\x00\x00" * 128, page_count=2,
        s2xlate=s2xlate, gpa=0x80600F00 if s2xlate else None, priv_virt=int(bool(s2xlate)),
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    next_vpn = (scenario.va >> 12) + scenario.page_count
    checker = env.translation_checker
    active = env.arm_translation_scenario(state, optional_stage1_fault_vpn=next_vpn)
    for expected in active["expected_ptw_requests"]:
        request = {key: expected[key] for key in ("vpn", "s2xlate", "get_gpa")}
        checker.observe_ptw_request(10, **request)
        if traffic != "missing_target" or expected["vpn"] == next_vpn - 2:
            checker.observe_ptw_response(11, **request, response=env.page_table.build_ptw_resp(**request))
    for fetch in active["expected_fetches"]:
        checker.observe_fetch_request(12, path=fetch["path"], pa=fetch["pa"])

    if traffic != "none":
        request = {"vpn": next_vpn, "s2xlate": s2xlate, "get_gpa": int(traffic == "wrong_context")}
        response = env.page_table.build_ptw_resp(**request)
        assert response["s1_pf"] == 1
        if traffic != "unpaired":
            checker.observe_ptw_request(20, **request)
        if traffic == "success":
            response.update(s1_pf=0, s1_entry_v=1)
        checker.observe_ptw_response(21, **request, response=response)
    if traffic in {"squashed", "unflushed", "committed"}:
        pc = next_vpn << 12
        checker.observe_backend_ftq_write(19, ftq_flag=0, ftq_value=7, start_pc=pc)
        checker.observe_cfvec(22, pc=pc, folded_pc=fold_pc(pc), exception_bits={12: 1},
                              ftq_flag=0, ftq_value=7, ftq_offset=1, is_rvc=False)
        if traffic == "committed":
            checker.observe_backend_commit(23, ftq_flag=0, ftq_value=7)
        if traffic != "unflushed":
            checker.observe_backend_redirect(24, dict(pc=scenario.va, target_pc=scenario.va + 4,
                                                     ftq_flag=0, ftq_value=6, branch_type=3))

    assert next_vpn not in active["requested_ptw_vpns"]
    assert next_vpn not in active["responded_ptw_vpns"]
    if error:
        with pytest.raises(AssertionError, match=error):
            env.assert_translation_scenario()
    else:
        assert env.assert_translation_scenario()["error_count"] == 0


def test_oracle_accepts_cacheable_pa_from_icache_request() -> None:
    env, state = _state(
        scenario_id="oracle-cacheable",
        va=0x8020_0004,
        pa=0x8040_0004,
        pte=TranslationPte(v=1, r=1, x=1, a=1),
    )

    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_fetch_request(12, path="icache", pa=state.expected_outcome["pa"] & ~0x3F)

    stats = env.assert_translation_scenario()
    assert stats["error_count"] == 0
    assert [record["kind"] for record in stats["records"]] == ["armed", "ptw_request", "ptw_response", "fetch_request"]
    assert all(record["scenario_id"] == "oracle-cacheable" for record in stats["records"])


def test_oracle_uses_first_normal_fetch_as_translation_evidence() -> None:
    env, state = _state(
        scenario_id="oracle-cacheable-stream",
        va=0x8020_0004,
        pa=0x8040_0004,
        pte=TranslationPte(v=1, r=1, x=1, a=1),
    )

    _observe_matching_ptw(env, state)
    first_pa = state.expected_outcome["pa"] & ~0x3F
    env.translation_oracle.observe_fetch_request(12, path="icache", pa=first_pa)
    env.translation_oracle.observe_fetch_request(13, path="icache", pa=first_pa + 0x40)

    stats = env.assert_translation_scenario()
    assert stats["error_count"] == 0
    assert [record["kind"] for record in stats["records"]] == ["armed", "ptw_request", "ptw_response", "fetch_request"]


def test_oracle_aligns_uncache_requests_to_the_eight_byte_beat() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-uncache-beat-alignment",
            va=0x8020_0FFC,
            pa=0x8040_0FFC,
            payload=b"\x13\x00\x00\x00",
            s1_pte=TranslationPte(pbmt=1),
            expected_path="uncache",
        )
    )
    active = env.arm_translation_scenario(state)

    _observe_matching_ptw(env, state)
    assert active["expected_fetches"] == [
        {"page": 0, "vpn": 0x8020_0000 >> 12, "path": "uncache", "pa": 0x8040_0FF8}
    ]
    env.translation_oracle.observe_fetch_request(12, path="uncache", pa=0x8040_0FF8)

    assert env.assert_translation_scenario()["error_count"] == 0


@pytest.mark.parametrize(
    "s1_pbmt,s2_pbmt,expected_path,expected_nc,matching_request",
    [
        pytest.param(1, 2, "uncache", 1, True, id="correct-vs-nc-over-g-io"),
        pytest.param(2, 1, "mmio", 0, True, id="correct-vs-io-over-g-nc"),
        pytest.param(0, 1, "uncache", 1, False, id="wrong-type-g-nc-fallback"),
        pytest.param(0, 2, "mmio", 0, False, id="wrong-type-g-io-fallback"),
    ],
)
def test_oracle_detects_all_stage_nc_vs_mmio_request_mismatch(
    s1_pbmt: int, s2_pbmt: int, expected_path: str, expected_nc: int, matching_request: bool
) -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-all-stage-pbmt-conflict",
            va=0x8020_0004,
            gpa=0x8030_0004,
            pa=0x8040_0004,
            payload=bytes.fromhex("13000000"),
            mode="sv39",
            s2xlate=3,
            s1_pte=TranslationPte(pbmt=s1_pbmt),
            s2_pte=TranslationPte(pbmt=s2_pbmt),
            expected_path="uncache",
        )
    )
    # Explicit expected NC/IO labels are independent of both model and checker.
    assert state.expected_outcome["fetch_path"] == expected_path
    env.arm_translation_scenario(state)
    _observe_matching_ptw(env, state)
    actual_nc = expected_nc if matching_request else 1 - expected_nc
    env.translation_oracle.observe_fetch_request(
        12, path="uncache", pa=state.expected_outcome["pa"] & ~0x7, mem_page_type_nc=actual_nc
    )
    if matching_request:
        assert env.translation_oracle.errors == []
        assert env.translation_oracle.active["fetch_seen"] is True
    else:
        error, = env.translation_oracle.errors
        assert error["reason"] == "translated_pbmt_mismatch"
        assert (error["expected_mem_page_type_nc"], error["actual_mem_page_type_nc"]) == (expected_nc, actual_nc)
        assert env.translation_oracle.active["fetch_seen"] is False


def test_oracle_requires_each_cacheable_fetch_block_covered_by_the_payload() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-two-fetch-blocks",
            va=0x8020_0040,
            pa=0x8040_0040,
            payload=b"\x13\x00\x00\x00" * 32,
        )
    )
    active = env.arm_translation_scenario(state)

    _observe_matching_ptw(env, state)
    assert len(active["expected_fetches"]) == 2
    env.translation_oracle.observe_fetch_request(12, path="icache", pa=active["expected_fetches"][0]["pa"])
    with pytest.raises(AssertionError, match="fetch_block"):
        env.assert_translation_scenario()

    env.translation_oracle.errors.clear()
    env.translation_oracle.observe_fetch_request(13, path="icache", pa=active["expected_fetches"][1]["pa"])
    assert env.assert_translation_scenario()["error_count"] == 0


def test_phase_completion_requires_normal_cfvec_from_each_selected_page() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-phase-complete-cross-page-cfvec",
            va=0x8020_0F00,
            pa=0x8040_0F00,
            payload=b"\x13\x00\x00\x00" * 512,
            page_count=2,
        )
    )
    active = env.arm_translation_scenario(state)

    for cycle, request in enumerate(active["expected_ptw_requests"], start=10):
        response = env.page_table.build_ptw_resp(
            request["vpn"], s2xlate=request["s2xlate"], get_gpa=request["get_gpa"]
        )
        env.translation_oracle.observe_ptw_request(cycle * 2, **{key: request[key] for key in ("vpn", "s2xlate", "get_gpa")})
        env.translation_oracle.observe_ptw_response(
            cycle * 2 + 1,
            **{key: request[key] for key in ("vpn", "s2xlate", "get_gpa")},
            response=response,
        )
    for cycle, fetch in enumerate(active["expected_fetches"], start=100):
        env.translation_oracle.observe_fetch_request(cycle, path=fetch["path"], pa=fetch["pa"])

    first_page_va = int(state.expected_page_outcomes[0]["va"])
    second_page_va = int(state.expected_page_outcomes[1]["va"])
    env.translation_oracle.observe_cfvec(200, pc=first_page_va, exception_bits={})
    env.translation_oracle.observe_cfvec(201, pc=first_page_va + 4, exception_bits={})

    assert not TranslationScenarioSequence._phase_complete(env)
    assert env.translation_oracle.get_active()["observed_normal_cfvec_pages"] == [0]

    env.translation_oracle.observe_cfvec(202, pc=second_page_va, exception_bits={})

    assert TranslationScenarioSequence._phase_complete(env)
    assert env.translation_oracle.get_active()["observed_normal_cfvec_pages"] == [0, 1]


def test_oracle_expects_one_ptw_for_a_superpage_covering_two_payload_pages() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-superpage-ptw-coverage",
            va=0x8020_0F00,
            pa=0x8040_0F00,
            payload=b"\x13\x00\x00\x00" * 512,
            page_count=2,
            s1_pte=TranslationPte(level=1),
        )
    )

    active = env.arm_translation_scenario(state)

    assert [request["vpn"] for request in active["expected_ptw_requests"]] == [state.expected_ptw_request["vpn"]]


def test_oracle_expects_one_ptw_for_sector_lanes_covering_two_payload_pages() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-sector-ptw-coverage",
            va=0x8020_0F00,
            pa=0x8040_0F00,
            payload=b"\x13\x00\x00\x00" * 512,
            page_count=2,
            s1_sector_lanes=(TranslationSectorLane(lane=1, ppn=(0x8040_0000 >> 12) + 1),),
        )
    )

    active = env.arm_translation_scenario(state)

    assert [request["vpn"] for request in active["expected_ptw_requests"]] == [state.expected_ptw_request["vpn"]]


def test_oracle_disarm_keeps_completed_phase_history() -> None:
    env, state = _state(
        scenario_id="oracle-disarm",
        va=0x8020_0004,
        pa=0x8040_0004,
        pte=TranslationPte(v=1, r=1, x=1, a=1),
    )

    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_fetch_request(12, path="icache", pa=state.expected_outcome["pa"] & ~0x3F)
    env.assert_translation_scenario()
    env.translation_oracle.disarm()

    stats = env.translation_oracle.get_stats()
    assert stats["active"] is None
    assert stats["records"][-1]["kind"] == "disarmed"
    assert stats["error_count"] == 0


def test_oracle_does_not_attribute_transactions_before_redirect_recovery() -> None:
    env, state = _state(
        scenario_id="oracle-pre-redirect",
        va=0x8020_1000,
        pa=0x8040_1000,
        pte=TranslationPte(v=1, r=1, x=0, a=1),
    )
    env.translation_oracle.set_fetch_observation_ready(ready=False)
    request = state.expected_ptw_request

    env.translation_oracle.observe_ptw_request(
        12,
        vpn=request["vpn"] + 1,
        s2xlate=request["s2xlate"],
        get_gpa=request["get_gpa"],
    )
    env.translation_oracle.observe_cfvec(12, pc=0, exception_bits={1: 1})

    stats = env.translation_oracle.get_stats()
    assert stats["error_count"] == 0
    assert [record["kind"] for record in stats["records"][-2:]] == [
        "pre_redirect_ptw_request",
        "pre_redirect_cfvec_exception",
    ]

    fields = {key: request[key] for key in ("vpn", "s2xlate", "get_gpa")}
    response = env.page_table.build_ptw_resp(**fields)
    env.translation_oracle.set_early_ptw_context({"satp_asid": 9})
    env.translation_oracle.observe_ptw_request(13, **fields, sequence_id=1, context={"satp_asid": 8})
    env.translation_oracle.observe_ptw_response(14, **fields, sequence_id=1, response=response)
    assert not env.translation_oracle.get_active()["response_seen"]
    env.translation_oracle.observe_ptw_request(15, **fields, sequence_id=2, context={"satp_asid": 9})
    env.translation_oracle.observe_ptw_response(16, **fields, sequence_id=2, response=response)
    assert env.translation_oracle.get_active()["response_seen"]
    assert not env.translation_oracle.get_active()["fault_seen"]
    assert not env.translation_oracle.errors


def test_oracle_does_not_attribute_old_vpn_before_the_target_request() -> None:
    env, state = _state(
        scenario_id="oracle-pre-target",
        va=0x8020_1000,
        pa=0x8040_1000,
        pte=TranslationPte(v=1, r=1, x=0, a=1),
    )
    request = state.expected_ptw_request

    env.translation_oracle.observe_ptw_request(
        12,
        vpn=request["vpn"] + 1,
        s2xlate=request["s2xlate"],
        get_gpa=request["get_gpa"],
    )
    env.translation_oracle.observe_cfvec(12, pc=state.scenario.va + 0x1000, exception_bits={1: 1})

    stats = env.translation_oracle.get_stats()
    assert stats["error_count"] == 0
    assert [record["kind"] for record in stats["records"][-2:]] == [
        "pre_target_ptw_request",
        "pre_target_cfvec_exception",
    ]


def test_oracle_maps_generated_cfvec_page_fault_bit() -> None:
    env, state = _state(
        scenario_id="oracle-page-fault",
        va=0x8020_1000,
        pa=0x8040_1000,
        pte=TranslationPte(v=1, r=1, x=0, a=1),
    )

    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_cfvec(12, pc=state.scenario.va, exception_bits={12: 1}, cross_page=False)

    assert env.assert_translation_scenario()["error_count"] == 0


def test_oracle_accepts_exception_pc_with_matching_foldpc() -> None:
    env, state = _state(
        scenario_id="oracle-foldpc-fallback",
        va=0x8020_1FFC,
        pa=0x8040_1FFC,
        pte=TranslationPte(v=1, r=1, x=0, a=1),
    )

    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_cfvec(
        12,
        pc=state.scenario.va,
        folded_pc=fold_pc(state.scenario.va),
        exception_bits={12: 1},
    )

    stats = env.assert_translation_scenario()
    assert stats["error_count"] == 0
    assert stats["records"][-1]["kind"] == "cfvec_exception"


def test_oracle_rejects_exception_pc_with_wrong_foldpc() -> None:
    env, state = _state(
        scenario_id="oracle-foldpc-mismatch",
        va=0x8020_1FFC,
        pa=0x8040_1FFC,
        pte=TranslationPte(v=1, r=1, x=0, a=1),
    )

    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_cfvec(
        12,
        pc=state.scenario.va,
        folded_pc=fold_pc(state.scenario.va) ^ 1,
        exception_bits={12: 1},
    )

    with pytest.raises(AssertionError, match="cfvec_foldpc_mismatch"):
        env.assert_translation_scenario()


def test_oracle_uses_first_expected_fault_as_exception_evidence() -> None:
    env, state = _state(
        scenario_id="oracle-page-fault-stream",
        va=0x8020_1000,
        pa=0x8040_1000,
        pte=TranslationPte(v=1, r=1, x=0, a=1),
    )

    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_cfvec(12, pc=state.scenario.va, exception_bits={12: 1})
    env.translation_oracle.observe_cfvec(13, pc=state.scenario.va + 0x40, exception_bits={12: 1})

    stats = env.assert_translation_scenario()
    assert stats["error_count"] == 0
    assert [record["kind"] for record in stats["records"]] == ["armed", "ptw_request", "ptw_response", "cfvec_exception"]


def test_oracle_allows_only_declared_first_page_fetch_before_cross_page_fault() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    scenario = TranslationScenario(
        scenario_id="oracle-cross-page-second-fault",
        va=0x8020_0FFE,
        pa=0x8040_0FFE,
        payload=b"\x13\x00\x00\x00",
        page_count=2,
        s1_pte=TranslationPte(pbmt=1),
        expected_path="fault",
        expected_result="access_fault",
        pmp_entries=(
            TranslationPmpPmaEntry(
                kind="pmp",
                index=0,
                config=PmpPmaConfig(
                    match="napot", read=True, write=True, execute=True
                ),
                addr=0x8040_0000,
                size=0x1000,
            ),
            TranslationPmpPmaEntry(
                kind="pmp",
                index=1,
                config=PmpPmaConfig(
                    match="napot", read=True, write=True, execute=False
                ),
                addr=0x8040_1000,
                size=0x1000,
            ),
        ),
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    active = env.arm_translation_scenario(state)
    for cycle, request in enumerate(active["expected_ptw_requests"], start=10):
        response = env.page_table.build_ptw_resp(
            request["vpn"],
            s2xlate=request["s2xlate"],
            get_gpa=request["get_gpa"],
        )
        request_fields = {
            key: request[key] for key in ("vpn", "s2xlate", "get_gpa")
        }
        env.translation_oracle.observe_ptw_request(cycle * 2, **request_fields)
        env.translation_oracle.observe_ptw_response(
            cycle * 2 + 1, **request_fields, response=response
        )

    assert active["expected_fetches"] == [
        {
            "page": 0,
            "vpn": 0x8020_0000 >> 12,
            "path": "uncache",
            "pa": 0x8040_0FF8,
        }
    ]
    env.translation_oracle.observe_fetch_request(
        30, path="uncache", pa=0x8040_0FF8
    )
    env.translation_oracle.observe_cfvec(
        31,
        pc=scenario.va,
        exception_bits={1: 1},
        cross_page=True,
    )
    assert env.assert_translation_scenario()["error_count"] == 0

    env.translation_oracle.observe_fetch_request(
        32, path="uncache", pa=0x8040_1000
    )
    with pytest.raises(AssertionError, match="unexpected_fetch_after_fault"):
        env.assert_translation_scenario()


@pytest.mark.parametrize("invalid_request", ("path", "pbmt", "fault-page", "after-fault"))
def test_oracle_rechecks_repeated_mmio_beat_before_later_page_fault(invalid_request: str) -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    scenario = TranslationScenario(
        scenario_id="oracle-mmio-before-page-fault",
        va=0x80200FF8, pa=0x80400FF8,
        payload=b"\x13\x00\x00\x00" * 4, page_count=2,
        s1_pte=TranslationPte(pbmt=2),
        pmp_entries=tuple(
            TranslationPmpPmaEntry(
                kind="pmp", index=page,
                config=PmpPmaConfig(match="napot", read=True, execute=page == 0),
                addr=0x80400000 + page * 0x1000, size=0x1000,
            ) for page in range(2)
        ),
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    active = env.arm_translation_scenario(state)
    assert active["first_fault_page"] == 1
    for request in active["expected_ptw_requests"]:
        fields = {key: request[key] for key in ("vpn", "s2xlate", "get_gpa")}
        env.translation_oracle.observe_ptw_request(10, **fields)
        env.translation_oracle.observe_ptw_response(
            11, **fields, response=env.page_table.build_ptw_resp(**fields),
        )
    for cycle, pc in ((20, scenario.va), (22, scenario.va + 4)):
        env.translation_oracle.observe_fetch_request(
            cycle, path="uncache", pa=scenario.pa, mem_page_type_nc=0,
        )
        env.translation_oracle.observe_cfvec(cycle + 1, pc=pc, exception_bits={})
    assert not env.translation_oracle.errors
    assert active["observed_fetch_pas"] == [scenario.pa]

    if invalid_request in ("fault-page", "after-fault"):
        env.translation_oracle.observe_cfvec(24, pc=0x80201000, exception_bits={1: 1})
        assert env.assert_translation_scenario()["error_count"] == 0
    env.translation_oracle.observe_fetch_request(
        25, path="icache" if invalid_request == "path" else "uncache",
        pa=0x80401000 if invalid_request == "fault-page" else scenario.pa,
        mem_page_type_nc=int(invalid_request == "pbmt"),
    )
    expected_error = {
        "path": "translated_pa_or_path_mismatch", "pbmt": "translated_pbmt_mismatch",
        "fault-page": "unexpected_fetch_after_fault", "after-fault": "unexpected_fetch_after_fault",
    }[invalid_request]
    assert [error["reason"] for error in env.translation_oracle.errors] == [expected_error]


def test_oracle_rejects_wrong_cfvec_fault_type_with_scenario_context() -> None:
    env, state = _state(
        scenario_id="oracle-fault-type",
        va=0x8020_2000,
        pa=0x8040_2000,
        pte=TranslationPte(v=1, r=1, x=0, a=1),
    )

    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_cfvec(12, pc=state.scenario.va, exception_bits={1: 1})

    with pytest.raises(AssertionError, match="cfvec_exception_type_mismatch"):
        env.assert_translation_scenario()
    error = env.translation_oracle.get_stats()["errors"][0]
    assert error["scenario_id"] == "oracle-fault-type"
    assert error["vpn"] == state.scenario.va >> 12


def test_oracle_rejects_followup_ptw_request_after_fault() -> None:
    env, state = _state(
        scenario_id="oracle-no-followup",
        va=0x8020_2800,
        pa=0x8040_2800,
        pte=TranslationPte(v=1, r=1, x=0, a=1),
    )

    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_cfvec(12, pc=state.scenario.va, exception_bits={12: 1})
    request = state.expected_ptw_request
    env.translation_oracle.observe_ptw_request(13, **{key: request[key] for key in ("vpn", "s2xlate", "get_gpa")})

    with pytest.raises(AssertionError, match="unexpected_followup_ptw_request"):
        env.assert_translation_scenario()


@pytest.mark.parametrize("traffic", [
    "prefetch", "no_ftq", "discontinuous", "committed", "reused", "redirect", "mapped", "wrong_context",
    "bad_response", "physical_fetch",
])
def test_after_fault_neighbor_walk_needs_live_ftq_and_unmapped_response(traffic) -> None:
    env, state = _state(
        scenario_id="fault-prefetch", va=0x8020_0B68, pa=0x8040_0B68, pte=TranslationPte(x=0),
    )
    checker = env.translation_checker
    _observe_matching_ptw(env, state)
    checker.observe_cfvec(12, pc=state.scenario.va, exception_bits={12: 1})
    neighbor = 0x8020_1000
    request = dict(vpn=neighbor >> 12, s2xlate=0, get_gpa=int(traffic == "wrong_context"))
    if traffic != "no_ftq":
        checker.observe_backend_ftq_write(13, ftq_flag=0, ftq_value=63, start_pc=neighbor - 32)
        checker.observe_backend_ftq_write(14, ftq_flag=1, ftq_value=int(traffic == "discontinuous"), start_pc=neighbor)
    if traffic == "committed":
        checker.observe_backend_commit(15, ftq_flag=1, ftq_value=0)
    if traffic == "reused":
        checker.observe_backend_ftq_write(15, ftq_flag=0, ftq_value=0, start_pc=state.scenario.va)
    if traffic == "redirect":
        env.monitor.notify_redirect(target_pc=state.scenario.va)
    if traffic == "mapped":
        env.page_table.map_page(neighbor >> 12, 0x80401)
    checker.observe_ptw_request(16, **request, sequence_id=7)
    if traffic not in ("prefetch", "bad_response", "physical_fetch"):
        with pytest.raises(AssertionError, match="unexpected_followup_ptw_request"):
            env.assert_translation_scenario()
        return
    response = env.page_table.build_ptw_resp(**request)
    if traffic == "bad_response":
        response.update(s1_pf=0, s1_entry_v=1)
    checker.observe_ptw_response(17, **request, sequence_id=7, response=response)
    if traffic == "physical_fetch":
        checker.observe_fetch_request(18, path="icache", pa=0x8040_1000)
    if traffic == "prefetch":
        assert env.assert_translation_scenario()["active"]["requested_ptw_vpns"] == [state.scenario.va >> 12]
    else:
        reason = "unexpected_fetch_after_fault" if traffic == "physical_fetch" else "optional_stage1_fault_ptw_response_mismatch"
        with pytest.raises(AssertionError, match=reason):
            env.assert_translation_scenario()


def test_oracle_marks_pre_fence_response_stale_in_new_epoch() -> None:
    env, old_state = _state(
        scenario_id="oracle-old-context",
        va=0x8020_3000,
        pa=0x8040_3000,
        pte=TranslationPte(v=1, r=1, x=1, a=1),
    )
    old_request = old_state.expected_ptw_request
    env.translation_oracle.observe_ptw_request(10, **{key: old_request[key] for key in ("vpn", "s2xlate", "get_gpa")})
    env.pulse_sfence()

    new_state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-new-context",
            va=0x8020_4000,
            pa=0x8040_4000,
            payload=b"\x13\x00\x00\x00",
        )
    )
    env.arm_translation_scenario(new_state)
    old_response = env.page_table.build_ptw_resp(old_request["vpn"])
    env.translation_oracle.observe_ptw_response(20, **{key: old_request[key] for key in ("vpn", "s2xlate", "get_gpa")}, response=old_response)
    new_request = new_state.expected_ptw_request
    new_response = env.page_table.build_ptw_resp(
        new_request["vpn"], s2xlate=new_request["s2xlate"], get_gpa=new_request["get_gpa"]
    )
    env.translation_oracle.observe_ptw_request(21, **{key: new_request[key] for key in ("vpn", "s2xlate", "get_gpa")})
    env.translation_oracle.observe_ptw_response(22, **{key: new_request[key] for key in ("vpn", "s2xlate", "get_gpa")}, response=new_response)

    stale_record = next(record for record in env.translation_oracle.get_stats()["records"] if record["kind"] == "stale_ptw_response")
    assert stale_record["response_epoch"] != env.translation_epoch
    assert env.translation_oracle.get_active()["response_seen"] is True


def test_oracle_discards_sfence_dropped_response_before_same_key_refill() -> None:
    env, old_state = _state(
        scenario_id="oracle-sfence-old",
        va=0x8020_3000,
        pa=0x8040_3000,
        pte=TranslationPte(v=1, r=1, x=1, a=1),
    )
    old_request = old_state.expected_ptw_request
    env.translation_oracle.observe_ptw_request(10, **{key: old_request[key] for key in ("vpn", "s2xlate", "get_gpa")})
    env.pulse_sfence()
    env.translation_oracle.discard_pending_ptw_responses(env.current_cycle, agent_dropped=1)

    new_state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-sfence-new",
            va=old_state.scenario.va,
            pa=0x8060_3000,
            payload=b"\x13\x00\x00\x00",
        )
    )
    env.arm_translation_scenario(new_state)
    new_request = new_state.expected_ptw_request
    new_response = env.page_table.build_ptw_resp(
        new_request["vpn"], s2xlate=new_request["s2xlate"], get_gpa=new_request["get_gpa"]
    )
    env.translation_oracle.observe_ptw_request(20, **{key: new_request[key] for key in ("vpn", "s2xlate", "get_gpa")})
    env.translation_oracle.observe_ptw_response(
        21,
        **{key: new_request[key] for key in ("vpn", "s2xlate", "get_gpa")},
        response=new_response,
    )

    assert env.translation_oracle.get_active()["response_seen"] is True
    assert any(record["kind"] == "sfence_dropped_ptw_requests" for record in env.translation_oracle.get_stats()["records"])


def test_oracle_accepts_the_second_page_ptw_transaction_after_the_first_fetch() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-cross-page",
            va=0x8020_0FFE,
            pa=0x8040_0FFE,
            payload=b"\x13\x00\x00\x00",
            page_count=2,
        )
    )
    env.arm_translation_scenario(state)
    first = state.expected_ptw_request
    first_response = env.page_table.build_ptw_resp(first["vpn"])
    env.translation_oracle.observe_ptw_request(10, **{key: first[key] for key in ("vpn", "s2xlate", "get_gpa")})
    env.translation_oracle.observe_ptw_response(11, **{key: first[key] for key in ("vpn", "s2xlate", "get_gpa")}, response=first_response)
    env.translation_oracle.observe_fetch_request(12, path="icache", pa=state.expected_outcome["pa"] & ~0x3F)

    second = {**first, "vpn": first["vpn"] + 1}
    second_response = env.page_table.build_ptw_resp(second["vpn"])
    env.translation_oracle.observe_ptw_request(13, **{key: second[key] for key in ("vpn", "s2xlate", "get_gpa")})
    env.translation_oracle.observe_ptw_response(14, **{key: second[key] for key in ("vpn", "s2xlate", "get_gpa")}, response=second_response)
    env.translation_oracle.observe_fetch_request(15, path="icache", pa=state.expected_page_outcomes[1]["pa"] & ~0x3F)

    stats = env.assert_translation_scenario()
    assert stats["error_count"] == 0
    assert stats["active"]["responded_ptw_vpns"] == [first["vpn"], second["vpn"]]
    assert stats["active"]["fetched_pages"] == [0, 1]


def test_oracle_can_verify_a_selected_page_without_a_new_ptw_request() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-selected-page-hit",
            va=0x8020_0000,
            pa=0x8040_0000,
            payload=b"\x13\x00\x00\x00" * 1025,
            page_count=2,
        )
    )

    active = env.arm_translation_scenario(state, page_indexes=(1,), expect_ptw=False)
    second = state.expected_page_outcomes[1]
    env.translation_oracle.observe_fetch_request(10, path="icache", pa=int(second["pa"]) & ~0x3F)

    stats = env.assert_translation_scenario()
    assert active["expected_ptw_requests"] == []
    assert active["selected_pages"] == [1]
    assert stats["active"]["fetched_pages"] == [1]


@pytest.mark.parametrize("first_page_exec", (True, False))
def test_oracle_accepts_known_fetch_from_unselected_page(first_page_exec: bool) -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    state = TranslationScenarioBuilder(env).build(
        TranslationScenario(
            scenario_id="oracle-selected-page-stale-fetch",
            va=0x8020_0F00,
            pa=0x8040_0F00,
            payload=b"\x13\x00\x00\x00" * 512,
            page_count=2,
            pmp_entries=tuple(
                TranslationPmpPmaEntry(
                    "pmp", page,
                    PmpPmaConfig(match="napot", read=True, execute=bool(page) or first_page_exec),
                    0x8040_0000 + page * 0x1000, 0x1000,
                )
                for page in range(2)
            ),
        )
    )

    active = env.arm_translation_scenario(state, page_indexes=(0,))
    assert (active["expected_fault"] is None) == first_page_exec
    _observe_matching_ptw(env, state)
    if not first_page_exec:
        request = dict(vpn=(state.scenario.va >> 12) + 1, s2xlate=0, get_gpa=0)
        env.translation_oracle.observe_ptw_request(12, **request)
        env.translation_oracle.observe_ptw_response(13, **request, response=env.page_table.build_ptw_resp(**request))
        assert active["selected_pages"] == [0]
        assert len(active["required_ptw_request_keys"]) == 1
    second_page = state.expected_page_outcomes[1]
    second_page_line = int(second_page["pa"]) & ~0x3F
    env.translation_oracle.observe_fetch_request(14, path="icache", pa=second_page_line)

    assert active["allowed_out_of_scope_fetches"]
    assert env.translation_oracle.errors == []
    assert env.translation_oracle.get_active()["observed_out_of_scope_fetch_pas"] == [second_page_line]
    if not first_page_exec:
        env.translation_oracle.observe_cfvec(15, pc=state.scenario.va, exception_bits={1: 1})
        assert env.assert_translation_scenario()["error_count"] == 0
        env.translation_oracle.observe_ptw_request(16, **request)
        with pytest.raises(AssertionError, match="unexpected_followup_ptw_request"):
            env.assert_translation_scenario()


def test_oracle_rejects_second_page_fetch_with_the_wrong_pma_path() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    scenario = TranslationScenario(
        scenario_id="oracle-cross-page-pma-path",
        va=0x8020_0FFE,
        pa=0x8040_0FFE,
        payload=b"\x13\x00\x00\x00",
        page_count=2,
        pma_entries=(
            TranslationPmpPmaEntry(
                "pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), 0x8040_0000, size=0x1000
            ),
            TranslationPmpPmaEntry(
                "pma", 1, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=False), 0x8040_1000, size=0x1000
            ),
        ),
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    env.arm_translation_scenario(state)
    first = state.expected_ptw_request
    first_response = env.page_table.build_ptw_resp(first["vpn"])
    env.translation_oracle.observe_ptw_request(10, **{key: first[key] for key in ("vpn", "s2xlate", "get_gpa")})
    env.translation_oracle.observe_ptw_response(11, **{key: first[key] for key in ("vpn", "s2xlate", "get_gpa")}, response=first_response)
    env.translation_oracle.observe_fetch_request(12, path="icache", pa=state.expected_page_outcomes[0]["pa"] & ~0x3F)
    second = {**first, "vpn": first["vpn"] + 1}
    second_response = env.page_table.build_ptw_resp(second["vpn"])
    env.translation_oracle.observe_ptw_request(13, **{key: second[key] for key in ("vpn", "s2xlate", "get_gpa")})
    env.translation_oracle.observe_ptw_response(14, **{key: second[key] for key in ("vpn", "s2xlate", "get_gpa")}, response=second_response)
    env.translation_oracle.observe_fetch_request(15, path="icache", pa=state.expected_page_outcomes[1]["pa"] & ~0x3F)

    with pytest.raises(AssertionError, match="translated_pa_or_path_mismatch"):
        env.assert_translation_scenario()


def test_oracle_accepts_pmp_configured_fetch_without_internal_permission_sampling() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    scenario = TranslationScenario(
        scenario_id="oracle-pmp-configured-fetch",
        va=0x8020_0000,
        pa=0x8040_0000,
        payload=b"\x13" * 16,
        pmp_entries=(
            TranslationPmpPmaEntry(
                "pmp", 0, PmpPmaConfig(match="napot", read=True, execute=True), 0x8040_0000, size=0x1000
            ),
        ),
        pma_entries=(
            TranslationPmpPmaEntry(
                "pma", 0, PmpPmaConfig(match="napot", read=True, execute=True, cacheable=True), 0x8040_0000, size=0x1000
            ),
        ),
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    env.arm_translation_scenario(state)
    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_fetch_request(13, path="icache", pa=scenario.pa & ~0x3F)
    assert env.assert_translation_scenario()["error_count"] == 0


def test_oracle_uses_monitored_internal_itlb_get_gpa_when_the_top_level_ptw_field_is_absent() -> None:
    dut = _PmpProbeDut()
    env = FrontendEnv(dut, register_callbacks=False)
    scenario = TranslationScenario(
        scenario_id="oracle-internal-get-gpa",
        va=0x8020_0404,
        gpa=0x8040_0404,
        pa=0x8060_0404,
        payload=b"\x13\x00\x00\x00",
        s2xlate=3,
        get_gpa=1,
        hgatp_vmid=3,
        s1_pte=TranslationPte(vmid=3),
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    env.arm_translation_scenario(state)
    dut.io_ptw_req_0_valid.value = 1
    dut.io_ptw_req_0_ready.value = 1
    dut.io_ptw_req_0_bits_vpn.value = state.expected_ptw_request["vpn"]
    dut.io_ptw_req_0_bits_s2xlate.value = state.expected_ptw_request["s2xlate"]
    dut.io_ptw_req_0_bits_getGpa.value = 0
    dut._internal_signals[frontend_itlb_ptw_req_get_gpa_path()] = FakeSignal(1)

    env.ptw_agent.on_clock_edge(12, env.monitor.capture_ptw_agent_inputs(12))
    env.monitor.capture_cycle_observation(12)
    env.translation_oracle.on_clock_edge(12)

    request = next(record for record in env.translation_oracle.get_stats()["records"] if record["kind"] == "ptw_request")
    assert request["actual"] == {
        "vpn": state.expected_ptw_request["vpn"],
        "s2xlate": state.expected_ptw_request["s2xlate"],
        "get_gpa": 1,
    }


@pytest.mark.parametrize("snapshot_cycle", [None, 11])
def test_oracle_requires_current_monitor_snapshot(snapshot_cycle: int | None) -> None:
    env, _ = _state(
        scenario_id="oracle-snapshot-required",
        va=0x8020_0004,
        pa=0x8040_0004,
        pte=TranslationPte(v=1, r=1, x=1, a=1),
    )
    if snapshot_cycle is not None:
        env.monitor.capture_cycle_observation(snapshot_cycle)

    with pytest.raises(AssertionError, match="current FrontendMonitor snapshot"):
        env.translation_oracle.on_clock_edge(12)


def test_oracle_requires_the_guest_fault_gpa_followup_ptw_transaction() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    scenario = TranslationScenario(
        scenario_id="oracle-guest-fault-gpa-followup",
        va=0x8020_0404,
        gpa=0x8040_0404,
        pa=0x8060_0404,
        payload=b"\x13\x00\x00\x00",
        s2xlate=3,
        hgatp_vmid=3,
        s1_pte=TranslationPte(vmid=3),
        s2_gpf=1,
        expected_path="fault",
        expected_result="guest_fault",
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    env.arm_translation_scenario(state)
    first = state.expected_ptw_request
    followup = {**first, "get_gpa": 1}

    for cycle, request in ((10, first), (12, followup)):
        response = env.page_table.build_ptw_resp(
            request["vpn"], s2xlate=request["s2xlate"], get_gpa=request["get_gpa"]
        )
        env.translation_oracle.observe_ptw_request(cycle, **{key: request[key] for key in ("vpn", "s2xlate", "get_gpa")})
        env.translation_oracle.observe_ptw_response(cycle + 1, **{key: request[key] for key in ("vpn", "s2xlate", "get_gpa")}, response=response)
    env.translation_oracle.observe_gpaddr_write(
        13, wen=1, waddr=7, gpaddr=scenario.gpa, nonleaf=0,
    )
    env.translation_oracle.observe_cfvec(14, pc=scenario.va, exception_bits={20: 1})

    stats = env.assert_translation_scenario()
    assert stats["active"]["requested_ptw_request_keys"] == [
        (first["vpn"], first["s2xlate"], 0),
        (followup["vpn"], followup["s2xlate"], 1),
    ]


def test_oracle_requires_guest_fault_gpa_followup_only_for_faulting_cross_page() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    va = 0x8020_0FFE
    scenario = TranslationScenario(
        scenario_id="oracle-cross-page-second-guest-fault",
        va=va,
        gpa=0x8040_0FFE,
        pa=0x8060_0FFE,
        payload=b"\x13\x00\x00\x00",
        page_count=2,
        s2xlate=3,
        hgatp_vmid=3,
        s1_pte=TranslationPte(vmid=3),
        ptw_response_overrides=(
            TranslationPtwResponseOverride(
                vpn=(va >> 12) + 1,
                s2xlate=3,
                patch=(("s2_gpf", 1),),
            ),
            TranslationPtwResponseOverride(
                vpn=(va >> 12) + 1,
                s2xlate=3,
                get_gpa=1,
                patch=(("s2_gpf", 1),),
            ),
        ),
        expected_path="fault",
        expected_result="guest_fault",
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    active = env.arm_translation_scenario(state)

    assert [
        (request["vpn"], request["s2xlate"], request["get_gpa"])
        for request in active["expected_ptw_requests"]
    ] == [
        (va >> 12, 3, 0),
        ((va >> 12) + 1, 3, 0),
        ((va >> 12) + 1, 3, 1),
    ]


@pytest.mark.parametrize(
    "traffic", ["followup", "no_walk", "no_response", "overlap", "retry", "limited", "ordinary", "wrong_page", "new_epoch"],
)
def test_only_inflight_later_guest_fault_can_request_gpa_after_first_fault(traffic) -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    va = 0x8020_0FF8
    scenario = TranslationScenario(
        scenario_id="first-access-fault-later-guest-fault",
        va=va, gpa=0x8040_0FF8, pa=0x8060_0FF8, payload=b"\x13\x00\x00\x00" * 4,
        page_count=2, s2xlate=3, priv_virt=1, s2_pte=TranslationPte(u=1, a=0),
        max_ptw_requests_per_key=1 if traffic == "limited" else None,
        ptw_response_overrides=(
            TranslationPtwResponseOverride(vpn=va >> 12, s2xlate=3, patch=(("s2_gaf", 1),)),
        ),
        expected_path="fault", expected_result="access_fault",
    )
    state = TranslationScenarioBuilder(env).build(scenario)
    env.arm_translation_scenario(state)
    checker = env.translation_checker
    _observe_matching_ptw(env, state)
    second = dict(vpn=(va >> 12) + 1, s2xlate=3, get_gpa=0)
    if traffic != "no_walk":
        checker.observe_ptw_request(12, **second)
    checker.observe_cfvec(13, pc=va, exception_bits={1: 1})
    assert env.assert_translation_scenario()["error_count"] == 0
    if traffic not in ("no_walk", "no_response"):
        checker.observe_ptw_response(14, **second, response=env.page_table.build_ptw_resp(**second))
    followup = {**second, "get_gpa": int(traffic != "ordinary")}
    if traffic == "wrong_page":
        followup["vpn"] = va >> 12
    if traffic == "new_epoch":
        env.translation_epoch += 1
    checker.observe_ptw_request(15, **followup)
    if traffic == "overlap":
        checker.observe_ptw_request(16, **followup)
    if traffic in ("followup", "retry", "limited"):
        checker.observe_ptw_response(16, **followup, response=env.page_table.build_ptw_resp(**followup))
        assert env.assert_translation_scenario()["error_count"] == 0
        if traffic == "followup":
            return
        checker.observe_ptw_request(17, **followup)
        if traffic == "limited":
            with pytest.raises(AssertionError, match="ptw_request_limit_exceeded"):
                env.assert_translation_scenario()
            return
        checker.observe_ptw_response(18, **followup, response=env.page_table.build_ptw_resp(**followup))
        assert env.assert_translation_scenario()["error_count"] == 0
        return
    with pytest.raises(AssertionError, match="unexpected_followup_ptw_request"):
        env.assert_translation_scenario()


def test_oracle_does_not_require_untranslated_permission_probe() -> None:
    env = FrontendEnv(FakeDUTFrontend(), register_callbacks=False)
    scenario = TranslationScenario(
        scenario_id="oracle-untranslated-probe",
        va=0x8020_0000,
        pa=0x8040_0000,
        payload=b"\x13\x00\x00\x00\x13\x00\x00\x00",
        s1_pf=1,
        permission_probes=(TranslationPermissionProbe(va=0x8020_0000, size=8),),
    )

    state = TranslationScenarioBuilder(env).build(scenario)
    env.arm_translation_scenario(state)
    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_cfvec(12, pc=scenario.va, exception_bits={12: 1})

    assert env.assert_translation_scenario()["error_count"] == 0


def test_unattributed_cfvec_exceptions_are_aggregated_and_fail_closed() -> None:
    env, state = _state(
        scenario_id="oracle-unattributed-cfvec",
        va=0x8020_5000,
        pa=0x8040_5000,
        pte=TranslationPte(v=1, r=1, x=1, a=1),
    )
    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_fetch_request(
        12, path="icache", pa=state.expected_outcome["pa"] & ~0x3F
    )
    for index in range(81):
        env.translation_oracle.observe_cfvec(
            20 + index,
            pc=0,
            folded_pc=0,
            exception_bits={12: 1},
            ftq_flag=1,
            ftq_value=3 if index < 40 else 4,
            ftq_offset=2,
            pc_attribution="outside_selected_translation_pages",
        )

    with pytest.raises(AssertionError, match="unattributed_cfvec_exception"):
        env.assert_translation_scenario()

    errors = env.translation_oracle.get_stats()["errors"]
    assert [error["reason"] for error in errors] == ["unattributed_cfvec_exception"]
    assert errors[0]["count"] == 81
    identities = errors[0]["identities"]
    assert len(identities) == 2
    assert all(item["identity"]["ftq_flag"] == 1 for item in identities)
    assert sorted(item["count"] for item in identities) == [40, 41]
    assert all(item["identity"]["raw_resolved_pc"] == 0 for item in identities)
    assert all(item["identity"]["folded_pc"] == 0 for item in identities)


def test_unresolved_ftq_pc_is_unattributed_not_a_fake_zero_pc() -> None:
    env, state = _state(
        scenario_id="oracle-unresolved-cfvec",
        va=0x8020_6000,
        pa=0x8040_6000,
        pte=TranslationPte(v=1, r=1, x=1, a=1),
    )
    _observe_matching_ptw(env, state)
    env.translation_oracle.observe_fetch_request(
        12, path="icache", pa=state.expected_outcome["pa"] & ~0x3F
    )
    env.translation_oracle.observe_cfvec(
        20,
        pc=None,
        folded_pc=37,
        exception_bits={12: 1},
        ftq_flag=1,
        ftq_value=7,
        ftq_offset=4,
        pc_attribution="unresolved_ftq_start_pc",
        resolver_error="cfVec references an FTQ entry without an observed start PC",
    )

    with pytest.raises(AssertionError, match="unattributed_cfvec_exception"):
        env.assert_translation_scenario()

    error = env.translation_oracle.get_stats()["errors"][0]
    identity = error["identities"][0]["identity"]
    assert error["reason"] == "unattributed_cfvec_exception"
    assert identity["raw_resolved_pc"] is None
    assert identity["pc_attribution"] == "unresolved_ftq_start_pc"
    assert identity["folded_pc"] == 37
    assert (identity["ftq_flag"], identity["ftq_value"], identity["ftq_offset"]) == (1, 7, 4)
    assert "without an observed start PC" in identity["resolver_error"]
