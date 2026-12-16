"""Seeded clean cacheable half-RVI flush. Requires an explicit Coord slot."""
from dataclasses import asdict
import json
import os
from pathlib import Path

import pytest

from env.core.transactions import ProgramImage
from env.runtime.fixtures import dut, env, frontend_init_config
from env.sequences import LoadProgramSequence
from env.support import record_scenario
from env.support.signal_utils import read_first_signal

from .ifu_half_redirect import BASE, DELAYS, SEEDS, NoTargetWindow, check_edges, make_case
from .ifu_priority_batch import Outcome


CASES = tuple(make_case(seed, phase) for seed in SEEDS for phase in DELAYS)
IFU = "Frontend_top.Frontend.inner_ifu."
IBUF = "Frontend_top.Frontend.inner_ibuffer."
TOP = "Frontend_top.io_backend_"
STATE = (
    "reset", "s0_fire", "s1_fire", "s2_fire", "s1_valid", "s2_valid_valid",
    "s0_flush", "s1_flush", "s2_flush", "s0_prevEndIsHalfRvi", "s1_totalEndIsHalfRvi",
    "s1_totalEndHalfRvi_bits_pc_addr", "s1_totalEndHalfRvi_bits_data",
    "s1_prevEndHalfRviInfo_valid", "s1_prevEndHalfRviInfo_bits_pc_addr",
    "s1_prevEndHalfRviInfo_bits_data", "s1_prevIBufEnqPtrDup_dup_0_value",
    "s1_firstICacheData",
    *(field for i in range(4) for field in (
        f"s1_alignedInstrPcVec_{i}_addr", f"s1_alignedInstrVec_{i}_data",
    )),
    "s2_prevEndIsHalfRviInfo_valid", "s2_totalEndHalfRvi_valid",
    "s2_totalEndHalfRvi_bits_pc_addr", "s2_totalEndHalfRvi_bits_data",
    "s1_icacheMetaIn_0_itlbPbmt", "s1_icacheMetaIn_0_pmpMmio",
    "s1_icacheMeta_0_exception_value", "s2_useUncacheFetch",
    "io_fromFtq_redirect_valid", "wbRedirect_valid", "io_toFtq_wbRedirect_valid",
    "io_fromICache_req_valid", "io_fromICache_req_ready",
    "io_toIBuffer_valid", "io_toIBuffer_ready", "io_toIBuffer_bits_valid",
    "io_toIBuffer_bits_enqEnable", "io_toIBuffer_bits_exceptionType_value",
    "io_toIBuffer_bits_exceptionMask",
    *(f"s{stage}_fetchBlock_{field}" for stage in range(3) for field in (
        "0_valid", "0_startVAddr_addr", "0_size", "0_ftqIdx_flag", "0_ftqIdx_value",
        "0_takenCfiOffset_valid", "1_valid",
    )),
)
PROBES = {
    **{name: IFU + name for name in STATE},
    "ibuf_flush": IBUF + "io_flush", "count": IBUF + "numValid",
    "decode": TOP + "toIBuf_decodeCanAccept", "resuming": TOP + "toIBuf_resumingVType",
    "redirect": TOP + "toFtq_redirect_valid",
    **{key: TOP + "toFtq_redirect_bits_" + field for key, field in (
        ("control", "debugIsCtrl"), ("taken", "taken"), ("level", "level"),
        ("redirect_pc", "pc"), ("redirect_target", "target"), ("redirect_offset", "ftqOffset"),
        ("redirect_flag", "ftqIdx_flag"), ("redirect_value", "ftqIdx_value"),
    )},
    **{f"cf{i}_{key}": TOP + f"cfVec_{i}_" + field for i in range(8) for key, field in (
        ("valid", "valid"), ("instr", "bits_instr"), ("owner_flag", "bits_ftqPtr_flag"),
        ("owner_value", "bits_ftqPtr_value"), ("offset", "bits_ftqOffset"),
        ("fold", "bits_foldpc"), ("rvc", "bits_isRvc"),
    )},
}
LANES = tuple(field for i in range(32) for field in (
    f"s2_alignedInstrPcVec_{i}_addr", f"io_toIBuffer_bits_instrs_{i}",
    f"io_toIBuffer_bits_ftqPtr_{i}_flag", f"io_toIBuffer_bits_ftqPtr_{i}_value",
    f"io_toIBuffer_bits_isRvc_{i}", f"io_toIBuffer_bits_instrEndOffset_{i}_offset",
))


def aliases(path):
    if path == IFU + "reset":
        return ("Frontend_top.Frontend._resetGen_o_reset",)
    if path == "Frontend_top.Frontend.inner_ftq.io_toBpu_redirect_bits_target_addr":
        return ("Frontend_top.Frontend._inner_ftq_io_toBpu_redirect_bits_target_addr",)
    if path.startswith(IFU):
        stem = path[len(IFU):]
        return path, "Frontend_top.Frontend._inner_ifu_" + stem, "inner_ifu." + stem
    if path.startswith(IBUF):
        return path, "inner_ibuffer." + path[len(IBUF):]
    return (path,)


def attach(env, case, rows, paths, probes=PROBES):
    handles = {}

    def read(path):
        for alias in (paths[path],) if path in paths else aliases(path):
            value = read_first_signal(env.dut, (alias,), wide=True, cache=handles)
            if value is not None:
                paths[path] = alias
                return value
        raise AssertionError(f"missing physical half-RVI probe {path}")

    def sample(cycle):
        assert cycle == env.current_cycle + 1, "unpaired low phase"
        if not rows and not read(IFU + "s0_fire") and not read(PROBES["redirect"]):
            return
        row = {key: read(path) for key, path in probes.items()}
        row["cycle"] = cycle
        if row["s2_valid_valid"] and row["s2_fetchBlock_0_startVAddr_addr"] << 1 == case.target:
            row.update({stem: read(IFU + stem) for stem in LANES})
        rows.append(row)

    env.dut.StepFal(sample)


@pytest.mark.skipif(
    os.getenv("TB_ENABLE_DUT_TESTS") != "1" or os.getenv("TB_IFU_HALF_REDIRECT") != "1",
    reason="requires a Coord half-RVI redirect grant",
)
@pytest.mark.parametrize("case", CASES, ids=lambda case: case.name)
def test_native_half_redirect(env, case):
    run_half_case(env, case, "cacheable/half-redirect", DELAYS[case.phase], PROBES, check_edges)


def run_half_case(env, case, scenario, delay, probes, check):
    root = Path(os.environ["TB_ARTIFACT_DIR"])
    rows, paths = [], {}
    proof, error, status = None, None, Outcome.RUNTIME_ERROR
    trace = None
    try:
        record_scenario(env, scenario, base_seed=case.seed, seed=case.seed,
                        parameters=case.manifest())
        LoadProgramSequence(image=ProgramImage(case.image, BASE), step_cycles=0).run(env)
        env.initialize(reset_vector=BASE, bare_mode=True, reset_cycles=20)
        env.monitor.clear()
        env.monitor.set_expected_pc(BASE)
        trace = case.trace()
        env.backend_model.set_golden_trace(trace)
        env.backend_model.redirect_min_delay = env.backend_model.redirect_max_delay = delay
        attach(env, case, rows, paths, probes)
        for _ in range(1024):
            env.step(1)
            if trace.cursor >= 18:
                break
        assert not env.monitor.get_errors() and not env.get_errors(), "frontend monitor or checker error"
        assert rows and rows[-1]["cycle"] <= env.current_cycle, "low sample lacks completed rise"
        proof = check(case, rows)
        assert trace.cursor >= 18, "incomplete golden recovery"
        observed = [o for o in env.monitor.observations if o.cycle > proof["flush"]]
        expected = trace.entries[2:2 + len(observed)]
        assert len(observed) >= 16 and [(o.pc, o.instr, bool(o.is_rvc)) for o in observed] == [
            (e.pc, 0x13 if e.size == 2 else e.instr, e.size == 2) for e in expected
        ], "recovery monitor sequence"
        status = Outcome.PASS
    except NoTargetWindow as exc:
        status, error = Outcome.NO_TARGET_WINDOW, str(exc)
        raise
    except (AssertionError, KeyError, ValueError) as exc:
        status, error = Outcome.CHECKER_ERROR, repr(exc)
        raise
    except Exception as exc:
        error = repr(exc)
        raise
    finally:
        with (root / f"{case.name}.json").open("x") as stream:
            json.dump(dict(case=case.manifest(), status=status.value, error=error,
                           golden_cursor=trace.cursor if trace is not None else None,
                           observations=[asdict(o) for o in env.monitor.observations],
                           proof=proof, rows=rows, paths=paths, monitor_errors=env.monitor.get_errors(),
                           environment_errors=env.get_errors()), stream, indent=2)
