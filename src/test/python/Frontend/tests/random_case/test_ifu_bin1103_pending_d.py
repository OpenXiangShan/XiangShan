"""Grant-gated BIN-1103 pending-D redirect pair."""
from __future__ import annotations

from dataclasses import asdict, is_dataclass
import json
import os
from pathlib import Path

import pytest

from env.runtime.fixtures import env, frontend_init_config
from env.support import record_scenario, require_sig, scenario_rng
from tests.py.mmio.support import (
    capture_accepted_mmio_instructions,
    capture_mmio_snapshots,
    complete_mmio_redirect_recovery,
    prepare_mmio_redirect_stream,
)
from tests.py.support import uncache_scenarios as uncache
from tests.py.support.dut_support import run_until

from .ifu_bin1103 import ENTRY_INVALID, check_pending_d_redirect


SCENARIO_KEY = "zhaoxinran/mmio/handoff/pending-response-redirect-stream"
VARIANTS = ((False, "straight"), (True, "split"))


def _json_default(value):
    if is_dataclass(value):
        return asdict(value)
    if isinstance(value, bytes):
        return value.hex()
    raise TypeError(f"cannot serialize {type(value).__name__}")


def _write_evidence(path, case, status, error, **payload):
    with path.open("x") as stream:
        json.dump(
            {"case": case, "status": status, "error": error, **payload},
            stream,
            indent=2,
            default=_json_default,
        )


def _owner_capture(samples, source_pc):
    def has_source(sample):
        return source_pc in {
            None if sample["s2_pc"] is None else sample["s2_pc"] << 1,
            None if sample["s2_instr_pc"] is None else sample["s2_instr_pc"] << 1,
        }

    candidates = [
        sample for sample in samples
        if sample["s2_valid"] == 1
        and sample["s2_ftq_flag"] is not None
        and sample["s2_ftq_value"] is not None
        and has_source(sample)
    ]
    assert candidates, "old MMIO source PC was never bound to an active S2 FTQ owner"
    return candidates[-1]


@pytest.mark.funcov_bins("BIN-1103")
@pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1" or os.getenv("TB_IFU_BIN1103") != "1",
    reason="requires a BIN-1103 DUT grant",
)
@pytest.mark.parametrize(("split_recovery", "variant"), VARIANTS, ids=[item[1] for item in VARIANTS])
def test_native_pending_d_redirect(env, split_recovery, variant):
    snapshots = capture_mmio_snapshots(env)
    accepted = capture_accepted_mmio_instructions(env)
    redirect_owners = []
    parameters = proof = None
    source_owner = redirect_owner = pre_redirect = owner_capture = None
    request_before = response_before = observation_cursor = tl_a_observed_cycle = None
    status, error = "RUNTIME_ERROR", None

    def capture_redirect_owner(cycle, active_env):
        if require_sig(active_env.dut, "Frontend_top.Frontend.inner_ftq.backendRedirect_valid"):
            assert require_sig(active_env.dut, "Frontend_top.Frontend.inner_ftq.aheadIdxMatch") == 0, (
                "registered backend redirect owner was replaced by ftqIdxAhead"
            )
            redirect_owners.append({
                "cycle": int(cycle),
                "owner": (
                    require_sig(
                        active_env.dut,
                        "Frontend_top.Frontend.inner_ftq.redirectReg_bits_ftqIdx_flag",
                    ),
                    require_sig(
                        active_env.dut,
                        "Frontend_top.Frontend.inner_ftq.redirectReg_bits_ftqIdx_value",
                    ),
                ),
            })

    env.register_pre_drive_cycle_observer(capture_redirect_owner)
    try:
        base_seed, seed, rng = scenario_rng(SCENARIO_KEY)
        rounds = prepare_mmio_redirect_stream(env, rng, modes=("before_d",))
        candidates = [item for item in rounds if bool(item["recovery_cross_8b"]) == split_recovery]
        assert candidates, "before-D scenario generation lost requested recovery shape"
        parameters = min(candidates, key=lambda item: (item["latency"], item["source_pc"]))
        record_scenario(
            env,
            f"{SCENARIO_KEY}/bin1103/{variant}",
            base_seed=base_seed,
            seed=seed,
            parameters={
                "mode": "before_d",
                "round": parameters,
                "expected_path": "old D completes after redirect without old IFU delivery",
                "canonical_hit_contribution": 0,
            },
        )

        agent = env.uncache_agent
        source_pc = parameters["source_pc"]
        assert agent.req_count == agent.resp_count and not agent.pending
        agent.set_a_ready(0)
        agent.configure(latency=parameters["latency"])
        uncache._initialize_mmio_fetch(env, reset_vector=source_pc)
        request_before = agent.req_count
        response_before = agent.resp_count
        observation_cursor = len(env.monitor.observations)
        agent.set_a_ready(None)
        assert run_until(env, lambda: agent.req_count == request_before + 1, max_cycles=8000)
        assert agent.request_addrs[-1] == parameters["first_beat"]
        assert snapshots[-1]["uncache_state"] == uncache._IFU_UNCACHE_WAIT_RESP
        assert agent.pending and agent.pending[0].addr == parameters["first_beat"]

        # req_count advances on TL-A completion. IFU can be in WAIT_RESP on that
        # same edge while the InstrUncache entry is still finishing REFILL_REQ.
        # Wait for the registered REFILL_RESP phase before treating D as pending.
        assert run_until(
            env,
            lambda: snapshots[-1]["entry_state"] == uncache._INSTR_UNCACHE_REFILL_RESP
            and snapshots[-1]["tl_a_valid"] == 0
            and snapshots[-1]["tl_d_valid"] == 0,
            max_cycles=16,
        ), snapshots[-16:]
        tl_a_observed_cycle = int(env.current_cycle)
        assert agent.req_count == request_before + 1
        assert agent.resp_count == response_before
        assert agent.pending and agent.pending[0].addr == parameters["first_beat"]

        response_cycle = int(agent.pending[0].ready_cycle)
        redirect_cycle = response_cycle - int(parameters["redirect_lead_cycles"])
        assert int(env.current_cycle) < redirect_cycle
        env.step(redirect_cycle - int(env.current_cycle))
        assert snapshots[-1]["uncache_state"] == uncache._IFU_UNCACHE_WAIT_RESP
        assert snapshots[-1]["entry_state"] == uncache._INSTR_UNCACHE_REFILL_RESP
        assert snapshots[-1]["tl_d_valid"] == 0
        assert agent.pending and agent.resp_count == response_before
        pre_redirect = dict(snapshots[-1])
        owner_capture = dict(_owner_capture(snapshots, source_pc))
        source_owner = (owner_capture["s2_ftq_flag"], owner_capture["s2_ftq_value"])
        assert source_owner != (0, 0)

        agent.set_a_ready(0)
        redirect_cursor = len(snapshots)
        uncache._force_redirect_to(env, parameters["recovery"][0][0])
        assert run_until(env, lambda: snapshots[-1]["backend_redirect"] == 1, max_cycles=16), (
            snapshots[-16:]
        )
        assert run_until(
            env,
            lambda: any(sample["ifu_flush"] == 1 for sample in snapshots[redirect_cursor:]),
            max_cycles=8,
        ), snapshots[-16:]
        assert len(redirect_owners) == 1, redirect_owners
        redirect_owner = tuple(redirect_owners[0]["owner"])

        assert run_until(
            env,
            lambda: agent.resp_count == response_before + 1,
            max_cycles=max(128, int(parameters["latency"]) + 64),
        ), {"parameters": parameters, "stats": agent.get_stats(), "snapshots": snapshots[-32:]}
        assert run_until(
            env,
            lambda: snapshots[-1]["entry_state"] == ENTRY_INVALID,
            max_cycles=16,
        ), snapshots[-16:]
        assert snapshots[-1]["uncache_state"] == uncache._IFU_UNCACHE_INVALID
        assert not snapshots[-1]["finish"]
        assert not snapshots[-1]["to_valid"]

        evidence = [
            sample for sample in snapshots[redirect_cursor:]
            if sample["cycle"] <= snapshots[-1]["cycle"]
        ]
        proof = check_pending_d_redirect(
            source_pc=source_pc,
            recovery_pc=parameters["recovery"][0][0],
            source_owner=source_owner,
            redirect_owner=redirect_owner,
            owner_capture=owner_capture,
            pre_redirect=pre_redirect,
            samples=evidence,
            response_before=response_before,
            response_after=agent.resp_count,
            source_observed_after_redirect=any(
                int(item.pc) == source_pc
                for item in env.monitor.observations[observation_cursor:]
            ),
        )
        assert agent.resp_count == agent.req_count and not agent.pending
        assert agent.response_addrs[response_before] == parameters["first_beat"]

        expected = []
        complete_mmio_redirect_recovery(env, parameters, accepted, expected)
        assert accepted == expected
        assert not any(
            int(item.pc) == source_pc
            for item in env.monitor.observations[observation_cursor:]
        )
        assert not env.monitor.get_errors()
        assert not env.get_errors()
        record_scenario(
            env,
            f"{SCENARIO_KEY}/bin1103/{variant}/proof",
            base_seed=base_seed,
            seed=seed,
            parameters={"proof": proof, "canonical_hit_contribution": 0},
        )
        status = "PASS"
    except (AssertionError, ValueError) as exc:
        status, error = "CHECKER_ERROR", str(exc)
        raise
    except Exception as exc:
        status, error = "RUNTIME_ERROR", repr(exc)
        raise
    finally:
        root = Path(os.environ["TB_ARTIFACT_DIR"])
        case = {
            "id": f"bin1103-pending-d-{variant}",
            "seed": None if parameters is None else parameters["payload_sha256"],
            "variant": variant,
            "mode": "before_d",
            "split_recovery": split_recovery,
            "source_pc": None if parameters is None else hex(parameters["source_pc"]),
            "first_beat": None if parameters is None else hex(parameters["first_beat"]),
            "latency": None if parameters is None else parameters["latency"],
            "redirect_lead_cycles": None if parameters is None else parameters["redirect_lead_cycles"],
            "canonical_hit_contribution": 0,
        }
        _write_evidence(
            root / f"bin1103-pending-d-{variant}.json",
            case,
            status,
            error,
            parameters=parameters,
            source_owner=None if source_owner is None else list(source_owner),
            redirect_owner=None if redirect_owner is None else list(redirect_owner),
            redirect_cycles=redirect_owners,
            pre_redirect=pre_redirect,
            owner_capture=owner_capture,
            request_count_before=request_before,
            response_count_before=response_before,
            tl_a_observed_cycle=tl_a_observed_cycle,
            accepted=accepted,
            observations=[
                asdict(item) for item in env.monitor.observations[observation_cursor or 0:]
            ],
            monitor_errors=env.monitor.get_errors(),
            environment_errors=env.get_errors(),
            proof=proof,
            canonical_hit_contribution=0,
        )
    if status != "PASS":
        pytest.fail(status)
