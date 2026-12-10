"""Grant-gated BIN-1103 pending-D redirect pair."""
from __future__ import annotations

from dataclasses import asdict, is_dataclass
import json
import os
from pathlib import Path

import pytest

from env.core.transactions import ProgramImage
from env.model.backend_state import PATH_STATE_CORRECT
from env.runtime.fixtures import env, frontend_init_config
from env.sequences import LoadProgramSequence
from env.support import PmpPmaConfig, record_scenario, scenario_rng
from tests.py.mmio.support import (
    capture_accepted_mmio_instructions,
    capture_mmio_snapshots,
    complete_mmio_redirect_recovery,
    prepare_mmio_redirect_stream,
)
from tests.py.support import uncache_scenarios as uncache
from tests.py.support.dut_support import run_until
from tests.py.support.instructions import encode_jal_x0

from .ifu_bin1103 import (
    ENTRY_INVALID,
    admission_transition,
    cacheable_preamble_images,
    cacheable_preamble_trace,
    check_pending_d_redirect,
    check_preamble_canary,
    PostStepObserverEnv,
    pointer_distance,
    recovery_suffix_trace,
    require_uncache_finish,
    RuntimeSignalPicker,
)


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


def _target_s2_sample(samples, target_pc, start=0):
    for sample in reversed(samples[start:]):
        if sample["s2_valid"] != 1:
            continue
        pcs = {
            None if sample["s2_pc"] is None else sample["s2_pc"] << 1,
            None if sample["s2_instr_pc"] is None else sample["s2_instr_pc"] << 1,
        }
        if int(target_pc) in pcs:
            return sample
    return None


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


def _load_cacheable_preamble(env, target_pc):
    """Install two default-cacheable JALR chains whose owners precede MMIO."""
    pages, cfi_pcs, payloads, _hashes = cacheable_preamble_images(target_pc)
    for page, payload in zip(pages, payloads, strict=True):
        LoadProgramSequence(
            image=ProgramImage(payload=payload, base_addr=page),
            step_cycles=0,
        ).run(env)
    return pages, cfi_pcs


def _configure_preamble_attributes(env, *, preamble_pcs, mmio_pc):
    exec_config = PmpPmaConfig(match="napot", read=True, write=True, execute=True)
    cacheable = PmpPmaConfig(
        match="napot", read=True, write=True, execute=True,
        cacheable=True, atomic=True,
    )
    mmio = PmpPmaConfig(match="napot", read=True, write=True, execute=True)
    for index, pc in enumerate(preamble_pcs):
        env.write_pmp_entry(index, exec_config, pc, size=0x1000, settle_cycles=4)
        env.write_pma_entry(index, cacheable, pc, size=0x1000, settle_cycles=4)
    env.write_pmp_entry(2, exec_config, mmio_pc & ~0xFFF, size=0x1000, settle_cycles=4)
    env.write_pma_entry(2, mmio, mmio_pc & ~0xFFF, size=0x1000, settle_cycles=4)


def _older_preamble_cfi(env, *, target_owner, preamble_pcs, observations):
    candidates = [
        entry for entry in env.backend_model._cfvec_queue
        if int(entry.pc) in preamble_pcs
        and bool(entry.is_cfi)
        and entry.path_state == PATH_STATE_CORRECT
        and 1 <= pointer_distance((entry.ftq_flag, entry.ftq_value), target_owner) < 64
        and any(int(item.pc) == int(entry.pc) for item in observations)
    ]
    assert candidates, {
        "reason": "no delivered cacheable preamble CFI is older than the pending MMIO owner",
        "target_owner": target_owner,
        "preamble_pcs": sorted(hex(pc) for pc in preamble_pcs),
        "cfvec": [
            {
                "pc": hex(int(entry.pc)),
                "owner": [int(entry.ftq_flag), int(entry.ftq_value)],
                "is_cfi": bool(entry.is_cfi),
                "path_state": entry.path_state,
            }
            for entry in env.backend_model._cfvec_queue
        ],
    }
    return min(
        candidates,
        key=lambda entry: pointer_distance((entry.ftq_flag, entry.ftq_value), target_owner),
    )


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
    gate_samples = []
    last_ibuffer_empty = None
    parameters = proof = None
    source_owner = redirect_owner = pre_redirect = owner_capture = None
    request_before = response_before = observation_cursor = tl_a_observed_cycle = None
    recovery_accept_start = None
    preamble_pcs = preamble_cfi_pcs = older_cfi = redirect_source_owner = canary = admission = None
    status, error = "RUNTIME_ERROR", None
    runtime_probe = RuntimeSignalPicker(env.dut).preload()

    def observe_admission_gate(cycle):
        nonlocal last_ibuffer_empty
        if runtime_probe.read("Frontend_top.Frontend._resetGen_o_reset"):
            last_ibuffer_empty = None
            return
        state_value = runtime_probe.read(
            "Frontend_top.Frontend.inner_ifu.uncacheUnit.uncacheState"
        )
        ibuffer_empty = runtime_probe.read("Frontend_top.Frontend.inner_ibuffer.io_empty")
        if state_value in (uncache._IFU_UNCACHE_WAIT_LAST_COMMIT, uncache._IFU_UNCACHE_SEND_REQ):
            gate = {
                "cycle": int(cycle),
                "state": int(state_value),
                "is_first_mmio": runtime_probe.read(
                    "Frontend_top.Frontend.inner_ifu.isFirstInstr"
                ),
                "ibuffer_empty_current": int(ibuffer_empty),
                "ibuffer_empty_delayed": (
                    0 if last_ibuffer_empty is None else int(last_ibuffer_empty)
                ),
                "backend_empty": runtime_probe.read(
                    "Frontend_top.io_backend_backendEmpty"
                ),
                "pipeline_empty": runtime_probe.read(
                    "Frontend_top.Frontend.inner_ifu.uncacheUnit.io_pipelineEmpty"
                ),
                "pipeline_empty_reg": runtime_probe.read(
                    "Frontend_top.Frontend.inner_ifu_io_pipelineEmpty_REG"
                ),
                "backend_accept": runtime_probe.read(
                    "Frontend_top.io_backend_toIBuf_decodeCanAccept"
                ),
                "source_owner": (
                    runtime_probe.read("Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_flag"),
                    runtime_probe.read("Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_ftqIdx_value"),
                ),
                "s2_pc": runtime_probe.read(
                    "Frontend_top.Frontend.inner_ifu.s2_fetchBlock_0_startVAddr_addr"
                ),
                "s2_instr_pc": runtime_probe.read(
                    "Frontend_top.Frontend.inner_ifu.s2_alignedInstrPcVec_0_addr"
                ),
                "sample_phase": "post_step_refresh_comb",
            }
            gate_samples.append(gate)
        last_ibuffer_empty = int(ibuffer_empty)

    def capture_redirect_owner(cycle, active_env):
        if runtime_probe.read("Frontend_top.Frontend.inner_ftq.backendRedirect_valid"):
            assert runtime_probe.read("Frontend_top.Frontend.inner_ftq.aheadIdxMatch") == 0, (
                "registered backend redirect owner was replaced by ftqIdxAhead"
            )
            redirect_owners.append({
                "cycle": int(cycle),
                "owner": (
                    runtime_probe.read(
                        "Frontend_top.Frontend.inner_ftq.redirectReg_bits_ftqIdx_flag"
                    ),
                    runtime_probe.read(
                        "Frontend_top.Frontend.inner_ftq.redirectReg_bits_ftqIdx_value"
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
        preamble_pcs, preamble_cfi_pcs = _load_cacheable_preamble(env, source_pc)
        preamble_pc, preamble_next_pc = preamble_pcs
        assert agent.req_count == agent.resp_count and not agent.pending
        agent.set_a_ready(0)
        agent.configure(latency=parameters["latency"])
        env.icache_agent.configure(hit_latency=8, miss_latency=8, miss_rate=0.0, seed=17)
        env.backend_model.commit_min_delay = 4096
        env.backend_model.commit_max_delay = 4096
        env.backend_model.set_can_accept(1)
        env.backend_model.backend_empty_for_dut = lambda: 1
        env.backend_model.set_golden_trace(cacheable_preamble_trace(source_pc))

        def before_release():
            _configure_preamble_attributes(
                env, preamble_pcs=preamble_pcs, mmio_pc=source_pc,
            )
            env.monitor.clear()
            env.monitor.set_expected_pc(preamble_pc)

        request_before = agent.req_count
        response_before = agent.resp_count
        agent.set_a_ready(None)
        env.initialize(
            reset_vector=preamble_pc, bare_mode=True, reset_cycles=20,
            before_release=before_release,
        )
        observation_cursor = 0
        observed_env = PostStepObserverEnv(env, observe_admission_gate)
        assert run_until(
            observed_env,
            lambda: _target_s2_sample(snapshots, source_pc, observation_cursor) is not None,
            max_cycles=2048,
        ), {
            "reason": "auto_bin cacheable preamble did not enter target S2",
            "preamble_pcs": [hex(pc) for pc in preamble_pcs],
            "preamble_cfi_pcs": [hex(pc) for pc in preamble_cfi_pcs],
            "target_pc": hex(source_pc),
            "observations": [(item.cycle, hex(item.pc)) for item in env.monitor.observations[-64:]],
        }
        owner_capture = dict(_target_s2_sample(snapshots, source_pc, observation_cursor))
        source_owner = (owner_capture["s2_ftq_flag"], owner_capture["s2_ftq_value"])
        observed_pcs = {int(item.pc) for item in env.monitor.observations[observation_cursor:]}
        canary = check_preamble_canary(
            target_pc=source_pc,
            preamble_cfi_pcs=preamble_cfi_pcs,
            fallthrough_pcs=(preamble_pc + 8, preamble_next_pc + 8),
            observed_pcs=observed_pcs,
            target_sample=owner_capture,
        )
        assert run_until(observed_env, lambda: agent.req_count == request_before + 1, max_cycles=2048), {
            "reason": "target S2 was reached but MMIO TL-A did not fire",
            "canary": canary,
            "preamble_pcs": [hex(pc) for pc in preamble_pcs],
            "target_pc": hex(source_pc),
        }
        admission = admission_transition(
            gate_samples, source_pc, expected_source_owner=source_owner,
        )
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
        observed_env.step(redirect_cycle - int(env.current_cycle))
        assert snapshots[-1]["uncache_state"] == uncache._IFU_UNCACHE_WAIT_RESP
        assert snapshots[-1]["entry_state"] == uncache._INSTR_UNCACHE_REFILL_RESP
        assert snapshots[-1]["tl_d_valid"] == 0
        assert agent.pending and agent.resp_count == response_before
        pre_redirect = dict(snapshots[-1])
        older_cfi = _older_preamble_cfi(
            env,
            target_owner=source_owner,
            preamble_pcs=preamble_cfi_pcs,
            observations=env.monitor.observations[observation_cursor:],
        )
        redirect_source_owner = (older_cfi.ftq_flag, older_cfi.ftq_value)

        agent.set_a_ready(0)
        redirect_owners.clear()
        redirect_cursor = len(snapshots)
        env.backend_model.set_backend_mode("auto_python")
        env.backend_model.inject_redirect_from_cfvec(
            source_pc=int(older_cfi.pc),
            source_ftq_flag=int(older_cfi.ftq_flag),
            source_ftq_value=int(older_cfi.ftq_value),
            source_ftq_offset=int(older_cfi.ftq_offset),
            target_pc=parameters["recovery"][0][0],
            reason="bin1103_older_cacheable_preamble",
            taken=1,
            level=0,
            delay_cycles=3,
        )
        assert run_until(observed_env, lambda: snapshots[-1]["backend_redirect"] == 1, max_cycles=24), (
            snapshots[-24:]
        )
        assert run_until(
            observed_env,
            lambda: any(sample["ifu_flush"] == 1 for sample in snapshots[redirect_cursor:]),
            max_cycles=8,
        ), snapshots[-16:]
        assert len(redirect_owners) == 1, redirect_owners
        redirect_owner = tuple(redirect_owners[0]["owner"])
        assert redirect_owner == redirect_source_owner
        recovery_accept_start = len(accepted)
        env.backend_model.set_golden_trace(recovery_suffix_trace(parameters["recovery"]))

        assert run_until(
            observed_env,
            lambda: agent.resp_count == response_before + 1,
            max_cycles=max(128, int(parameters["latency"]) + 64),
        ), {"parameters": parameters, "stats": agent.get_stats(), "snapshots": snapshots[-32:]}
        assert run_until(
            observed_env,
            lambda: snapshots[-1]["entry_state"] == ENTRY_INVALID,
            max_cycles=16,
        ), snapshots[-16:]
        assert not require_uncache_finish(snapshots[-1])
        assert (
            snapshots[-1]["to_ftq_flag"],
            snapshots[-1]["to_ftq_value"],
        ) != source_owner or not snapshots[-1]["to_valid"]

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
        complete_mmio_redirect_recovery(
            env, parameters, accepted, expected,
            recovery_accept_start=recovery_accept_start,
            drain_backend=True,
        )
        assert len(redirect_owners) == 1, redirect_owners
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
            preamble_pcs=None if preamble_pcs is None else [hex(pc) for pc in preamble_pcs],
            preamble_cfi_pcs=None if preamble_cfi_pcs is None else [hex(pc) for pc in preamble_cfi_pcs],
            redirect_source_pc=None if older_cfi is None else hex(int(older_cfi.pc)),
            redirect_source_owner=None if older_cfi is None else [
                int(older_cfi.ftq_flag), int(older_cfi.ftq_value)
            ],
            redirect_source_offset=None if older_cfi is None else int(older_cfi.ftq_offset),
            canary=canary,
            admission=admission,
            tb_external_inputs={
                "commit_min_delay_during_old_d_proof": 4096,
                "commit_max_delay_during_old_d_proof": 4096,
                "recovery_commit_min_delay": 0,
                "recovery_commit_max_delay": 0,
                "backend_empty_for_dut": 1,
                "qualification": "explicit frontend TB input; not whole-core reachability",
            },
            recovery_accept_start=recovery_accept_start,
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
