"""Corrupt real SRAM parity; refetch through FTQ and require actual ECC coverage."""

from Frontend_api import api_Frontend_inject_icache_ecc_sram
from env.runtime.frontend_init import (
    FrontendInitConfig,
    LoadProgram,
    ProgramImage,
    run_initialization_steps,
    initialize_frontend,
)


import os

import pytest

from tests.py.icache.directed_dut.programs import build_nop_program
from tests.py.icache.directed_dut.support import (
    drive_soft_prefetch as _drive_soft_prefetch,
    read_dut_signal,
    make_cacheable_init_config,
)


pytestmark = pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1",
    reason="requires compiled DUT",
)


@pytest.mark.parametrize(
    "frontend_init_config", [FrontendInitConfig(defer=True)], indirect=True
)
@pytest.mark.parametrize(
    "kind,bin_name",
    [
        pytest.param(
            "meta",
            "meta_code_mismatch_single_way",
            marks=pytest.mark.funcov_bins("BIN-641"),
        ),
        pytest.param(
            "data",
            "data_ecc_selected_valid_sram_bank",
            marks=pytest.mark.funcov_bins("BIN-642"),
        ),
        pytest.param(
            "multiway", "meta_multiway_hit", marks=pytest.mark.funcov_bins("BIN-770")
        ),
        pytest.param(
            "unselected",
            "data_ecc_unselected_bank_ignored",
            marks=pytest.mark.funcov_bins("BIN-773"),
        ),
    ],
)
def test_icache_sram_ecc_refetch(env, kind, bin_name):
    base = 0x80040000
    target = base + 0x30 if kind == "unselected" else base
    fault_line = base + 0x40 if kind == "unselected" else target
    initialize_frontend(env, make_cacheable_init_config(env.config, base, latency=8))
    run_initialization_steps(
        env,
        (
            LoadProgram(
                ProgramImage(
                    payload=build_nop_program(1024), base_addr=base
                )
            ),
        ),
    )
    env.backend_model.set_can_accept(0)
    agent = env.icache_ecc_agent
    beu_samples = []

    def observe_error(cycle, active_env):
        beu_valid = read_dut_signal(
            active_env, ("io_error_ecc_error_valid",), required=True
        )
        beu_addr = read_dut_signal(
            active_env, ("io_error_ecc_error_bits",), required=True
        )
        if int(beu_valid) == 1:
            beu_samples.append({
                "cycle": cycle,
                "paddr": int(beu_addr),
            })

    env.register_cycle_observer(observe_error)
    try:
        # Fetch the target once so tag/valid/data are written by the real refill path.
        agent.wait_resident(target, max_cycles=4096)
        env.step(16)
        if kind == "unselected":
            # Bank 1 comes from the second line of the cross-line read. It is
            # unselected by port 0, but selected by port 1: check both results.
            _drive_soft_prefetch(env, [fault_line])
            agent.wait_resident(fault_line)
        if kind == "multiway":
            second = target + 0x4000
            run_initialization_steps(
                env,
                (
                    LoadProgram(
                        ProgramImage(
                            payload=build_nop_program(16), base_addr=second
                        )
                    ),
                ),
            )
            _drive_soft_prefetch(env, [second])
            dest_way = agent.wait_resident(second)
            env.step(8)
            mutation = agent.clone_meta_to_second_way(target, dest_way=dest_way)
        elif kind == "meta":
            mutation = api_Frontend_inject_icache_ecc_sram(env, target, target="meta")
        else:
            mutation = api_Frontend_inject_icache_ecc_sram(
                env, fault_line, target="data", bank=1 if kind == "unselected" else 0,
            )
        env.step(2)
        agent.verify_persisted(mutation)
        injection_cycle = int(env.current_cycle)
        bin_id = {
            "meta": "BIN-641",
            "data": "BIN-642",
            "multiway": "BIN-770",
            "unselected": "BIN-773",
        }[kind]
        hits_before = env.functional_coverage.hit_count_by_bin_id(bin_id)
        # Redirect flushes cached WayLookup metadata but preserves the SRAM fault.
        assert not env.monitor.get_errors()
        env.monitor.clear()
        env.monitor.set_expected_pc(target)
        env.backend_model.inject_redirect(target, "ctrl_redirect", delay_cycles=0)
        env.backend_model.set_can_accept(1)
        for _ in range(2048):
            if env.functional_coverage.hit_count_by_bin_id(bin_id) > hits_before:
                break
            env.step(1)
        else:
            raise AssertionError(
                {"missing_new_ecc_hit": bin_name, "hits_before": hits_before}
            )
        detail = env.functional_coverage.hit_detail_by_bin_id(bin_id)
        assert detail is not None and detail["evidence"], {"missing_ecc_evidence": bin_id}
        s2_evidence = detail["evidence"][-1]
        if kind == "unselected":
            assert (0, 0, 1) in s2_evidence["s2_matching_req_line_banks"], s2_evidence
            assert s2_evidence["s2_offsets"][0] == 0x30, s2_evidence
            assert s2_evidence["s2_cross_lines"][0] == 1, s2_evidence
            assert tuple(s2_evidence["s2_corrupt"][:2]) == (0, 1), s2_evidence
            assert s2_evidence["error_valid"] == 1, s2_evidence
            # Error addresses preserve the selected port's start offset.
            expected_beu_addr = target + 0x40
            for _ in range(12):
                if any(s["cycle"] >= injection_cycle and s["paddr"] == expected_beu_addr
                       for s in beu_samples):
                    break
                env.step(1)
            else:
                raise AssertionError({"missing_selected_port_beu_error": expected_beu_addr,
                                      "beu_errors": beu_samples, "coverage": detail})
            assert not [s for s in beu_samples
                        if s["cycle"] >= injection_cycle and s["paddr"] == target], beu_samples
            assert not env.get_errors()
            return
        assert s2_evidence["s2_corrupt"][0] == 1, s2_evidence
        assert s2_evidence["error_valid"] == 1, s2_evidence
        for _ in range(12):
            if any(s["cycle"] >= injection_cycle and s["paddr"] == target for s in beu_samples):
                break
            env.step(1)
        else:
            raise AssertionError(
                {
                    "reason": "ECC error did not propagate from MainPipe to BEU",
                    "beu_errors": beu_samples[-8:],
                    "coverage": detail,
                }
            )
        assert not env.monitor.get_errors()
    finally:
        agent.restore_all()
        env.backend_model.set_can_accept(1)
